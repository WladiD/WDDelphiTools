// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.FormatALinker;

// Format-A linker: walks the RSM byte buffer for $2A type-registry
// entries and $2C field records (both Format A encodings), populates
// the type-id-to-class index, and patches each class member's TypeIdx
// / PrimitiveTypeId. Counterpart to the scanner's Format-B field walk
// (offset-only, in TRsmStructDiscoverer); both encodings sit in the
// same byte stream and together give the reader full member-name +
// member-type information.
//
// Outputs (mutated in place):
//   - ARsmTypeIdToClassIdx : 2-byte RSM type id -> Classes index.
//   - ATypeIdByName        : lowercased type name -> 2-byte RSM id.
//   - AClasses             : each member's TypeIdx / PrimitiveTypeId
//                            patched in-place; spurious members from
//                            the Format-B over-collection are pruned.

interface

uses
  System.SysUtils,

  mormot.core.base,
  mormot.core.collections,

  DPT.Rsm.Model;

type

  /// <summary>
  ///   Outcome of resolving a field record's ($2C) owner type number in the
  ///   unit the record stands in.
  /// </summary>
  TRsmFieldOwnerKind = (
    /// Unit unknown or its type-import table is incomplete.
    fokUnknown,
    /// Unit known, but the owner number has no $2A entry in it (e.g. a
    /// compiler-generated helper or generic instantiation without its own
    /// registry head).
    fokUnnamed,
    /// The owner number has a $2A name in the unit, but no discovered
    /// struct in that unit matches it.
    fokNamedNoStruct,
    /// Resolved to the discovered struct <c>AClassIdx</c> in that unit.
    fokResolved
  );

  /// <summary>
  ///   Asked for each field record ($2C): resolves the record's owner type
  ///   number <c>AOwnerNumber</c> in the unit the record at
  ///   <c>ARecordPos</c> stands in. Returns that unit in
  ///   <c>ASourceFileIdx</c> (-1 when unknown) and, on
  ///   <c>fokResolved</c>, the index into <c>Classes</c> in
  ///   <c>AClassIdx</c>. Passing <c>AOwnerNumber = 0</c> queries only
  ///   <c>ASourceFileIdx</c> for <c>ARecordPos</c>.
  /// </summary>
  TRsmFieldOwnerFunc = function(ARecordPos: NativeUInt; AOwnerNumber: UInt32;
    out ASourceFileIdx, AClassIdx: Integer): TRsmFieldOwnerKind of object;

  /// <summary>
  ///   Asked for a field whose record carries the type index
  ///   <c>AUnitTypeIdx</c> of the unit <c>ASourceFileIdx</c>: follows the
  ///   index to the declaration of the type. True when the declaration was
  ///   located; then <c>ATypeName</c> is the type's name in its declaring
  ///   unit (empty for a type without one) and <c>AStructIdx</c> the index
  ///   into <c>Classes</c> of the class or record that declaration is, -1
  ///   when it is no discovered struct. <c>ADefTag</c> is the tag of the
  ///   type's definition (<c>TRsmTypeDefTag</c>), 0 when the definition
  ///   was not read; for a pointer type <c>APointerTargetIdx</c> is the
  ///   index into <c>Classes</c> of the record it points to, -1 when it
  ///   points to something else. False leaves the type undecided.
  /// </summary>
  TRsmFieldTypeFunc = function(ASourceFileIdx: Integer; AUnitTypeIdx: UInt32;
    out AStructIdx: Integer; out ATypeName: String; out ADefTag: Byte;
    out APointerTargetIdx: Integer): Boolean of object;

  /// <summary>
  ///   Second-pass linker that walks the RSM byte stream for Format-A
  ///   records ($2A type-registry + $2C field) and joins the parsed
  ///   data against the already-discovered <c>Classes</c> / member
  ///   lists. Stateless across runs apart from the (buf, sz) and the
  ///   per-run "confirmed members" scratch set cached at the start
  ///   of each <see cref="Run"/>.
  /// </summary>
  TRsmFormatALinker = class
  private
    type
      TRawId = record Lo, Hi: Byte; end;
    var
      FBuf                : PByte;
      FSz                 : NativeInt;
      FClasses            : IList<TRsmClassInfo>;
      FClassByName        : IKeyValue<String, Integer>;
      FRsmTypeIdToClassIdx: IKeyValue<UInt32, Integer>;
      FTypeIdByName       : IKeyValue<String, UInt32>;
      FOnFieldOwner       : TRsmFieldOwnerFunc;
      FOnFieldType        : TRsmFieldTypeFunc;
      /// Maps the raw 2-byte id of a Delphi pointer alias (e.g.
      /// <c>PMixedRec</c>, <c>PAd</c>) to the <c>TRsmClassInfo.TypeIdx</c>
      /// of the record it points at. Built by <see cref="ScanTypeRegistry"/>
      /// via the strict <c>P&lt;X&gt; = ^T&lt;X&gt;</c> naming
      /// convention (alias starts with 'P' + uppercase letter; target
      /// derived as <c>T</c> + alias.Substring(1)). Consumed by
      /// <see cref="LinkFieldsFromFormatA"/> to populate
      /// <c>Member.PointerTargetTypeIdx</c> for pointer-to-record
      /// fields whose <c>FieldId</c> resolves to a P-alias instead of
      /// a class. The §6.19 closure depends on this -- without it the
      /// dotted-walk evaluator falls back to the §6.18 name-based
      /// record search, which bails on ambiguous member names.
      FAliasToTargetTypeIdx: IKeyValue<UInt32, UInt32>;
      /// Format-A-confirmed (classIdx, field-name) pairs. The backward
      /// Format-B scan over-collects field candidates from neighbouring
      /// class declarations because its window is fixed, so we keep an
      /// authoritative ownership map here and use it to prune Members
      /// before downstream code (parent derivation, evaluator) sees them.
      /// Stored as a key/value set keyed on "<classIdx>:<lower-field-name>"
      /// so lookups are O(1) instead of O(N): on large binaries the
      /// earlier linear scan turned PruneSpuriousMembers into the single
      /// biggest hot spot, blowing past 30 seconds for 800MB+ files.
      FConfirmed          : IKeyValue<String, Boolean>;
      /// Sorted byte offsets of every skRecord's $0E name marker
      /// + parallel array of Classes indices. Used by the
      /// build-map walker to translate a $0E sentinel position
      /// back to a class index in O(log N).
      FRecordOffsets      : TArray<UInt32>;
      FOffsetToClsIdx     : TArray<Integer>;
      /// Per-block ownership bridge: each $2C block's starting
      /// byte offset paired with the FClasses index of the
      /// record that owns the block's fields. Built by
      /// <see cref="BuildBlockOwnerIndex"/> by pairing each unit's
      /// contiguous $2C field-blocks with its $0E record
      /// declarations in source-declaration order. A linear /
      /// binary lookup over <c>FBlockStarts</c> resolves any
      /// $2C record's owner without needing the unit-local
      /// parent id at all, which is what the TFW
      /// UserKonsOutlook fields need (their unit-local ids
      /// collide across other units, so a global id->record
      /// map would last-wins to the wrong class).
      FBlockStarts        : TArray<UInt32>;
      FBlockOwners        : TArray<Integer>;
    function  ByteAt(AOffset: NativeInt): Byte; inline;
    /// True when the 4 bytes at AOffset equal AB0..AB3 in stream order
    /// (one 32-bit load; the call spells out the anchor bytes — see
    /// RsmDwordAtEquals).
    function  DwordAtEquals(AOffset: NativeInt;
      AB0, AB1, AB2, AB3: Byte): Boolean; inline;
    function  ReadIdentifier(AOffset: NativeInt; out AName: String): Boolean; inline;
    function  RawIdKey(const ARaw: TRawId): UInt32; inline;
    function  ConfirmedKey(AClsIdx: Integer; const AFieldName: String): String;
    procedure ConfirmedAdd(AClsIdx: Integer; const AFieldName: String);
    function  IsConfirmed(AClsIdx: Integer; const AFieldName: String): Boolean;
    function  FindClassIdxByName(const AName: String): Integer;
    function  FindClassIdxForRawId(const ARaw: TRawId): Integer;
    procedure BuildRecordOffsetIndex;
    function  FindRecordAtOffset(AOffset: NativeInt): Integer;
    procedure BuildBlockOwnerIndex;
    procedure ScanTypeRegistry;
    procedure LinkFieldsFromFormatA;
    procedure PruneSpuriousMembers;
    /// <summary>
    ///   §6.19 pass for members no field record (<c>$2C</c>) was read
    ///   for: they come from the field-table scan alone and carry no
    ///   type. Uses the <c>F&lt;X&gt;: P&lt;X&gt;</c> naming convention with
    ///   the $2A registry as ground truth: for every member where
    ///   <c>TypeIdx</c>, <c>PrimitiveTypeId</c>,
    ///   <c>PointerTargetTypeIdx</c> and <c>UnitTypeIdx</c> are all 0 and
    ///   the name is <c>F</c> + upper-case letter, look up
    ///   <c>P&lt;X&gt;</c> in <c>FTypeIdByName</c>. A hit that is bound to
    ///   <c>T&lt;X&gt;</c> gives the member's
    ///   <c>PointerTargetTypeIdx</c>. The combined F-name + P-alias-exists
    ///   condition keeps this from over-binding (FName: AnsiString,
    ///   FCount: Integer have no matching P-alias in the registry).
    ///   A member with a field record is typed by its declared type in
    ///   <see cref="LinkFieldsFromFormatA"/> and not touched here.
    /// </summary>
    procedure BindPointerAliasMembersByNameConvention;
    /// <summary>
    ///   §6.33-C. Attributes a contiguous block of field records ($2C)
    ///   to the discovered struct whose member-name SET uniquely matches
    ///   the block's field names, but only when that struct has no typed
    ///   member yet. This is for blocks whose owner no other rule could
    ///   name. The member-name set is the disambiguator; a set shared by
    ///   several structs is skipped. A matching member gets the record's
    ///   type index (struct and block in the same unit) and the
    ///   PrimitiveTypeId of the unambiguous body shapes. Runs after
    ///   <see cref="PruneSpuriousMembers"/> so link state from the normal
    ///   path is final.
    /// </summary>
    procedure BindUnresolvedWideBlocksByMemberNameSet;
    function  SourceFileIdxAt(AOffset: NativeUInt): Integer;
    procedure StampMemberUnitTypeIndex(AClsIdx, ASourceFileIdx: Integer;
      const AFieldName: String; AUnitTypeIdx: UInt32; AFieldOffset: UInt64; AMatchOffset: Boolean);
    function  TryReadFieldRecord(ATagOff: Integer; AReadName: Boolean;
      out AName: String; out AAfter, ATypeOff, AEndOff, ANextPos, AOwnerOff: Integer;
      out AUnitTypeIdx, AOwnerNumber: UInt32; out AFieldOffset: UInt64): Boolean;
    procedure AddMemberFromFieldRecord(AClsIdx: Integer; const AFieldName: String; AFieldOffset: UInt64;
      AMatchOffset: Boolean);
    procedure DeriveMemberSizes(AClsIdx: Integer);
  public
    constructor Create(
      AClasses             : IList<TRsmClassInfo>;
      AClassByName         : IKeyValue<String, Integer>;
      ARsmTypeIdToClassIdx : IKeyValue<UInt32, Integer>;
      ATypeIdByName        : IKeyValue<String, UInt32>);

    /// <summary>
    ///   Run the three Format-A passes (type-registry scan, field
    ///   linking, spurious-member prune) over the supplied buffer.
    ///   Caller is responsible for clearing the output containers
    ///   beforehand if needed (typically already done by the reader's
    ///   <c>RunPostProcess</c> at the start of every load).
    /// </summary>
    procedure Run(ABuf: PByte; ASz: NativeInt);
    /// <summary>
    ///   Returns the FClasses index of the class that owns the
    ///   $2C / $31 block containing the byte at <paramref name="AOffset"/>,
    ///   or -1 when no block is registered for that offset.
    ///   Built during <see cref="Run"/> via the source-order
    ///   block-to-class pairing. Made public so adjacent post-process
    ///   passes (the §4.16 property linker) can attribute records to
    ///   the same class as the surrounding $2C field block.
    /// </summary>
    function  FindBlockOwnerAt(AOffset: UInt32): Integer;
    /// Names the owner of a field record; see TRsmFieldOwnerFunc. While
    /// it is not assigned, no member gets a UnitTypeIdx.
    property OnFieldOwner: TRsmFieldOwnerFunc read FOnFieldOwner write FOnFieldOwner;
    property OnFieldType: TRsmFieldTypeFunc read FOnFieldType write FOnFieldType;
  end;

implementation

uses
  System.Classes,

  DPT.Rsm.BufferIO,
  DPT.Rsm.TypeDefs;

{ TRsmFormatALinker }

constructor TRsmFormatALinker.Create(
  AClasses             : IList<TRsmClassInfo>;
  AClassByName         : IKeyValue<String, Integer>;
  ARsmTypeIdToClassIdx : IKeyValue<UInt32, Integer>;
  ATypeIdByName        : IKeyValue<String, UInt32>);
begin
  inherited Create;
  FClasses             := AClasses;
  FClassByName         := AClassByName;
  FRsmTypeIdToClassIdx := ARsmTypeIdToClassIdx;
  FTypeIdByName        := ATypeIdByName;
end;

function TRsmFormatALinker.ByteAt(AOffset: NativeInt): Byte;
begin
  Result := RsmByteAt(FBuf, AOffset);
end;

function TRsmFormatALinker.DwordAtEquals(AOffset: NativeInt;
  AB0, AB1, AB2, AB3: Byte): Boolean;
begin
  Result := RsmDwordAtEquals(FBuf, AOffset, AB0, AB1, AB2, AB3);
end;

function TRsmFormatALinker.ReadIdentifier(AOffset: NativeInt;
  out AName: String): Boolean;
begin
  Result := RsmReadIdentifier(FBuf, FSz, AOffset, AName);
end;

function TRsmFormatALinker.RawIdKey(const ARaw: TRawId): UInt32;
begin
  Result := UInt32(ARaw.Lo) or (UInt32(ARaw.Hi) shl 8);
end;

function TRsmFormatALinker.ConfirmedKey(AClsIdx: Integer;
  const AFieldName: String): String;
begin
  Result := IntToStr(AClsIdx) + ':' + LowerCase(AFieldName);
end;

procedure TRsmFormatALinker.ConfirmedAdd(AClsIdx: Integer;
  const AFieldName: String);
begin
  FConfirmed[ConfirmedKey(AClsIdx, AFieldName)] := True;
end;

function TRsmFormatALinker.IsConfirmed(AClsIdx: Integer;
  const AFieldName: String): Boolean;
begin
  Result := FConfirmed.ContainsKey(ConfirmedKey(AClsIdx, AFieldName));
end;

function TRsmFormatALinker.FindClassIdxByName(const AName: String): Integer;
begin
  if not FClassByName.TryGetValue(LowerCase(AName), Result) then
    Result := -1;
end;

function TRsmFormatALinker.FindClassIdxForRawId(const ARaw: TRawId): Integer;
begin
  // Direct O(1) lookup via the registry-built hashmap. Returns
  // -1 if the raw id is unknown (built-in types or types we
  // didn't parse). Replaces the prior O(N^2) scan.
  if not FRsmTypeIdToClassIdx.TryGetValue(RawIdKey(ARaw), Result) then
    Result := -1;
end;

procedure TRsmFormatALinker.BuildRecordOffsetIndex;
var
  I, N, J: Integer;
begin
  N := 0;
  SetLength(FRecordOffsets,  FClasses.Count);
  SetLength(FOffsetToClsIdx, FClasses.Count);
  for I := 0 to FClasses.Count - 1 do
    if FClasses[I].Kind = skRecord then
    begin
      FRecordOffsets[N]  := FClasses[I].TypeIdx;
      FOffsetToClsIdx[N] := I;
      Inc(N);
    end;
  SetLength(FRecordOffsets,  N);
  SetLength(FOffsetToClsIdx, N);
  // Insertion sort -- the structural discoverer adds records in
  // byte-stream order so the input is virtually always already
  // sorted; the loop costs O(N) in the common path.
  for I := 1 to N - 1 do
  begin
    if FRecordOffsets[I] >= FRecordOffsets[I - 1] then Continue;
    var Off: UInt32  := FRecordOffsets[I];
    var Cls: Integer := FOffsetToClsIdx[I];
    J := I - 1;
    while (J >= 0) and (FRecordOffsets[J] > Off) do
    begin
      FRecordOffsets[J + 1]  := FRecordOffsets[J];
      FOffsetToClsIdx[J + 1] := FOffsetToClsIdx[J];
      Dec(J);
    end;
    FRecordOffsets[J + 1]  := Off;
    FOffsetToClsIdx[J + 1] := Cls;
  end;
end;

function TRsmFormatALinker.FindRecordAtOffset(AOffset: NativeInt): Integer;
// Returns the FClasses index whose record name marker sits at the
// supplied byte offset, or -1 if no record starts there.
var
  Lo, Hi, Mid: Integer;
begin
  Result := -1;
  Lo := 0;
  Hi := Length(FRecordOffsets) - 1;
  while Lo <= Hi do
  begin
    Mid := (Lo + Hi) shr 1;
    if FRecordOffsets[Mid] = UInt32(AOffset) then
      Exit(FOffsetToClsIdx[Mid]);
    if FRecordOffsets[Mid] < UInt32(AOffset) then
      Lo := Mid + 1
    else
      Hi := Mid - 1;
  end;
end;

procedure TRsmFormatALinker.BuildBlockOwnerIndex;
// Single pass over the RSM that pairs each $2C block's start
// offset with the FClasses index of the owning record. The
// Delphi compiler emits a unit's contents in this order:
//
//   1. All $2C field-record blocks for the unit's records,
//      grouped by parent local id, in source declaration order.
//   2. The unit's type table (enum defs, pointer types, etc.).
//   3. All $0E record name markers for the unit's records, in
//      the same source declaration order.
//
// So within a single unit, the i-th $2C block in the byte
// stream maps to the i-th $0E record we see after the block
// stream ends. A new $2C block (no $FF prefix) after $0E
// records have started means we crossed into the next unit;
// flush the pending pairings and start fresh.
//
// We record (BlockStartOffset, OwningClassIdx) for each
// successfully paired block, then sort by offset so the linker
// can binary-search the block any $2C record belongs to
// without needing the unit-local parent id at all -- which
// matters because those local ids collide across units (TFW's
// "$44" is TUserKonsOutlook in one unit and a totally different
// class elsewhere; a global LocalId->ClassIdx map last-wins to
// the wrong record).
const
  STATE_NEUTRAL = 0;
  STATE_FIELDS  = 1;
  STATE_RECORDS = 2;
var
  P             : NativeInt;
  BlockStarts   : IList<UInt32>;
  RecordClsIdxs : IList<Integer>;
  AllStarts     : IList<UInt32>;
  AllOwners     : IList<Integer>;
  LastLocalId   : Integer;
  State         : Integer;
  I, J          : Integer;

  procedure FlushPairings;
  var
    Lim, K: Integer;
  begin
    Lim := BlockStarts.Count;
    if RecordClsIdxs.Count < Lim then Lim := RecordClsIdxs.Count;
    for K := 0 to Lim - 1 do
    begin
      AllStarts.Add(BlockStarts[K]);
      AllOwners.Add(RecordClsIdxs[K]);
    end;
    BlockStarts.Clear;
    RecordClsIdxs.Clear;
    LastLocalId := -1;
  end;

begin
  FBlockStarts := nil;
  FBlockOwners := nil;
  if (FBuf = nil) or (FSz < 16) then Exit;
  BlockStarts   := Collections.NewPlainList<UInt32>;
  RecordClsIdxs := Collections.NewPlainList<Integer>;
  AllStarts     := Collections.NewPlainList<UInt32>;
  AllOwners     := Collections.NewPlainList<Integer>;
  LastLocalId := -1;
  State := STATE_NEUTRAL;
  P := 1;
  while P + 32 < FSz do
  begin
    var B: Byte := ByteAt(P);
    if (B = $2C) and (ByteAt(P - 1) <> $FF) then
    begin
      // Candidate new $2C block start. Validate against the full $2C
      // grammar so 1-character and >40-character field names (e.g.
      // TUefShort.N, TUefLong) start their block properly while binary
      // noise is still rejected without heap allocation.
      var DummyName: String;
      var After, TypeOff, EndOff, NextPos, OwnerOff: Integer;
      var DummyTypeIdx, DummyOwner: UInt32;
      var DummyOffset: UInt64;
      if not TryReadFieldRecord(P, False, DummyName, After, TypeOff, EndOff, NextPos,
               OwnerOff, DummyTypeIdx, DummyOwner, DummyOffset) then
      begin
        Inc(P);
        Continue;
      end;
      if (ByteAt(After) <> $00) or
         ((ByteAt(After + 1) <> $02) and (ByteAt(After + 1) <> $00)) then
      begin
        Inc(P);
        Continue;
      end;
      var Lo: Byte := ByteAt(OwnerOff);
      var Hi: Byte := ByteAt(OwnerOff + 1);
      // Only the narrow encoding (Hi==$FF as next-record
      // continuation marker, parent id is just the byte Lo)
      // needs the block-owner fallback. The wide encoding's
      // parent id is in the $2A registry and the linker's
      // primary path handles it; tracking it here would
      // pollute the block-by-block pairing with class-typed
      // blocks (DebugTarget) whose ids overlap with our
      // narrow id space.
      if Hi <> $FF then
      begin
        P := NextPos;
        Continue;
      end;
      var LocalId: Integer := Lo;
      if LocalId <> LastLocalId then
      begin
        // New block. If we'd been collecting $0E records, the
        // new block crosses into the next unit; pair what we
        // have and reset.
        if State = STATE_RECORDS then FlushPairings;
        BlockStarts.Add(UInt32(P));
        LastLocalId := LocalId;
        State := STATE_FIELDS;
      end;
      P := NextPos;
      Continue;
    end;
    if (B = TRsmTag.RECORD_SENTINEL) or (B = TRsmTag.MANAGED_RECORD_SENTINEL) then
    begin
      // TRsmClassInfo.TypeIdx stores the NAME-LENGTH byte
      // position (one past the $0E sentinel itself, where the
      // discoverer parses the identifier from). Match that by
      // probing P+1 instead of P.
      var ClsIdx: Integer := FindRecordAtOffset(P + 1);
      // Only pair records that ACTUALLY have fields. Records without
      // fields produce no $2C block, so counting them here would skew
      // the pairing -- every empty record we accumulate steals a slot
      // from a real one. A record whose type information lists no
      // fields but has a size does have fields, and a block.
      if (ClsIdx >= 0) and
         ((FClasses[ClsIdx].Members.Count > 0) or (FClasses[ClsIdx].Size > 0)) then
      begin
        RecordClsIdxs.Add(ClsIdx);
        State := STATE_RECORDS;
        var NL: Integer := ByteAt(P + 1);
        if (NL > 0) and (P + 2 + NL < FSz) then
          P := P + 2 + NL
        else
          Inc(P);
        Continue;
      end;
    end;
    Inc(P);
  end;
  FlushPairings;
  // Materialise the parallel sorted arrays. AllStarts is built
  // in byte-stream order so it's already sorted in the common
  // path; insertion sort handles any out-of-order entries (which
  // shouldn't happen but the cost is O(N) when sorted).
  SetLength(FBlockStarts, AllStarts.Count);
  SetLength(FBlockOwners, AllStarts.Count);
  for I := 0 to AllStarts.Count - 1 do
  begin
    FBlockStarts[I] := AllStarts[I];
    FBlockOwners[I] := AllOwners[I];
  end;
  for I := 1 to Length(FBlockStarts) - 1 do
  begin
    if FBlockStarts[I] >= FBlockStarts[I - 1] then Continue;
    var Off: UInt32  := FBlockStarts[I];
    var Cls: Integer := FBlockOwners[I];
    J := I - 1;
    while (J >= 0) and (FBlockStarts[J] > Off) do
    begin
      FBlockStarts[J + 1] := FBlockStarts[J];
      FBlockOwners[J + 1] := FBlockOwners[J];
      Dec(J);
    end;
    FBlockStarts[J + 1] := Off;
    FBlockOwners[J + 1] := Cls;
  end;
end;

function TRsmFormatALinker.FindBlockOwnerAt(AOffset: UInt32): Integer;
// Binary search for the largest BlockStart <= AOffset. Returns
// the parallel BlockOwner. -1 if no block contains this offset
// (offset is before the first block, or no blocks were paired).
var
  Lo, Hi, Mid, Best: Integer;
begin
  Result := -1;
  Lo := 0;
  Hi := Length(FBlockStarts) - 1;
  Best := -1;
  while Lo <= Hi do
  begin
    Mid := (Lo + Hi) shr 1;
    if FBlockStarts[Mid] <= AOffset then
    begin
      Best := Mid;
      Lo := Mid + 1;
    end
    else
      Hi := Mid - 1;
  end;
  if Best >= 0 then
    Result := FBlockOwners[Best];
end;


procedure TRsmFormatALinker.ScanTypeRegistry;
var
  P, NL  : Integer;
  Skip   : PtrInt;
  Name   : String;
  Id     : TRawId;
  ClsIdx : Integer;
  // Interface ($2A I<Upper>) names collected during the walk and
  // materialized as skInterface structs after it (still within this
  // method, before the field link). Two facts make that safe:
  //   * each $2A name maps to a UNIQUE 2-byte id (distinct types never
  //     share one -- IInterface/IUnknown collide only because they ARE
  //     the same type), so a $2C field's owning-record ParentId can
  //     never equal an interface id, and LinkFieldsFromFormatA's
  //     FindClassIdxForRawId(ParentId) never resolves to an interface;
  //   * the entries are APPENDED, so every pre-existing FClasses index
  //     stays valid and the skRecord-only offset/owner indices built
  //     after this method simply skip them.
  // Parallel arrays keep it allocation-light; the count is tiny
  // (a few hundred interfaces even on TFW).
  IfaceNames  : TArray<String>;
  IfaceIdKeys : TArray<UInt32>;
  IfaceCount  : Integer;
  NewIdx      : Integer;
  IInfo       : TRsmClassInfo;
  Dummy       : Integer;
begin
  IfaceCount := 0;
  SetLength(IfaceNames, 64);
  SetLength(IfaceIdKeys, 64);
  // Walk the byte stream looking for $2A name-id records and
  // populate FRsmTypeIdToClassIdx by joining each registered name
  // against the already-built FClassByName index. The byte-walk
  // is driven by mORMot's SSE2-accelerated ByteScanIndex so we
  // jump directly to the next $2A tag instead of incrementing
  // 858M times in Pascal (a half-second tag-hunt becomes
  // microseconds). Records whose first name character isn't 'T'
  // (Delphi class/record convention) or 'P' (pointer-alias
  // convention -- §6.19 closure path) are rejected via a single
  // byte peek before we ever build a String; everything else is
  // incidental $2A noise.
  P := 0;
  while P + 12 < FSz do
  begin
    Skip := ByteScanIndex(PByteArray(FBuf + P), FSz - P - 12, TRsmTag.TYPE_REGISTRY_TAG);
    if Skip < 0 then Break;
    Inc(P, Skip);
    // The byte directly after the name is a body-shape selector
    // (NOT a kind discriminator; see Test.DPT.Rsm.Scanner.
    // Test2ATypeRegistryFlagIsBodyShapeNotKind32 and §4.8 of
    // DPT.Rsm.Format.md). It varies, so we don't constrain it.
    // The two bytes after that ARE reliably $00 $00 across every
    // entry observed in DebugTarget.rsm and TFW.rsm, which keeps
    // the false-positive rate near zero on incidental $2A bytes
    // in the file.
    NL := ByteAt(P + 1);
    if (NL >= 2) and (NL <= 40) and
       (P + 2 + NL + 5 < FSz) and
       // 'T' (class/record), 'P' (pointer-alias §6.19), or the
       // interface convention 'I'<Upper> (§6.36-A static route). The
       // body-flag after the name is shape, not kind (§4.8), so the
       // I<Upper> name is the only available interface signal -- same
       // basis as §6.25's phantom-enum drop. The Upper second char
       // keeps lowercase-second pointer-likes (none start 'I' lower
       // anyway) and stray 'I...' noise out.
       ((ByteAt(P + 2) = Byte(Ord('T'))) or (ByteAt(P + 2) = Byte(Ord('P'))) or
        ((ByteAt(P + 2) = Byte(Ord('I'))) and
         (ByteAt(P + 3) >= Byte(Ord('A'))) and (ByteAt(P + 3) <= Byte(Ord('Z'))))) and
       (ByteAt(P + 2 + NL + 1) = $00) and
       (ByteAt(P + 2 + NL + 2) = $00) and
       ReadIdentifier(P + 1, Name) then
    begin
      Id.Lo := ByteAt(P + 2 + NL + 3);
      Id.Hi := ByteAt(P + 2 + NL + 4);
      ClsIdx := FindClassIdxByName(Name);
      if ClsIdx >= 0 then
        FRsmTypeIdToClassIdx[RawIdKey(Id)] := ClsIdx
      else if (Length(Name) >= 2) and (Name[1] = 'P') and
              CharInSet(Name[2], ['A'..'Z']) then
      begin
        // §6.19 pointer-alias binding. The strict Delphi convention
        // `P<X> = ^T<X>` means the name "PAd" / "PMixedRec" /
        // "PAmbig619Target" identifies the alias and the target
        // record's name is just "T" + suffix-after-P. Look up the
        // target class and record the mapping under the alias's raw
        // id so LinkFieldsFromFormatA can populate
        // Member.PointerTargetTypeIdx for pointer-to-record fields.
        // FRsmTypeIdToClassIdx is intentionally NOT touched here --
        // a pointer-to-record field's TypeIdx must stay 0 so the
        // dotted-walk knows it has to dereference before the record-
        // hop (an inline record field, in contrast, has TypeIdx set
        // and needs no deref).
        var TargetName: String := 'T' + Copy(Name, 2, MaxInt);
        ClsIdx := FindClassIdxByName(TargetName);
        if ClsIdx >= 0 then
          FAliasToTargetTypeIdx[RawIdKey(Id)] := FClasses[ClsIdx].TypeIdx;
      end;
      // Also record the (name, typeId) pair regardless of whether
      // the name matches a class in FClasses. The name-based enum
      // resolver in AutoDetectFormatterName uses this to translate
      // a field name like FThreadPriority into a known enum's id
      // when Format-A linking did not capture the field's type --
      // the common cross-unit case in real-world binaries.
      FTypeIdByName[LowerCase(Name)] := RawIdKey(Id);
      // §6.36-A: an I<Upper> name with no discovered class is an
      // interface (the struct discoverer can't find it -- no VMT
      // trailer, no $0E sentinel). Defer its synthesis until after
      // the walk so it never disturbs field attribution.
      if (ClsIdx < 0) and (Name[1] = 'I') and CharInSet(Name[2], ['A'..'Z']) then
      begin
        if IfaceCount = Length(IfaceNames) then
        begin
          SetLength(IfaceNames, Length(IfaceNames) * 2);
          SetLength(IfaceIdKeys, Length(IfaceIdKeys) * 2);
        end;
        IfaceNames[IfaceCount]  := Name;
        IfaceIdKeys[IfaceCount] := RawIdKey(Id);
        Inc(IfaceCount);
      end;
      P := P + 2 + NL + 5;
    end
    else
      Inc(P);
  end;

  // Materialize the collected interfaces as skInterface structs. Each
  // gets a non-nil empty Members list (ClassParentDeriver reads
  // Members.Count unconditionally) and zero
  // parent id, so the Kind-gated passes downstream skip them. The
  // FClasses entry is APPENDED, so every pre-existing index stays
  // valid and the skRecord-only offset/owner indices built afterwards
  // skip it. The registry id map is filled only when the id is free,
  // so an interface never clobbers a real class/record (in practice
  // ids are unique, but the guard makes that explicit).
  for var K := 0 to IfaceCount - 1 do
  begin
    if FClassByName.TryGetValue(LowerCase(IfaceNames[K]), Dummy) then
      Continue; // already discovered or an earlier duplicate in this list
    IInfo := Default(TRsmClassInfo);
    IInfo.Name       := IfaceNames[K];
    IInfo.TypeIdx    := IfaceIdKeys[K];
    IInfo.Kind       := skInterface;
    IInfo.Members    := Collections.NewPlainList<TRsmClassMember>;
    IInfo.Properties := nil;
    IInfo.ParentName := '';
    IInfo.ParentRawId := 0;
    FClasses.Add(IInfo);
    NewIdx := FClasses.Count - 1;
    FClassByName[LowerCase(IfaceNames[K])] := NewIdx;
    if not FRsmTypeIdToClassIdx.ContainsKey(IfaceIdKeys[K]) then
      FRsmTypeIdToClassIdx[IfaceIdKeys[K]] := NewIdx;
  end;
end;

/// <summary>
///   Queries the unit index (<c>SourceFiles</c>) that owns stream offset
///   <paramref name="AOffset"/>, or -1 when unavailable.
/// </summary>
function TRsmFormatALinker.SourceFileIdxAt(AOffset: NativeUInt): Integer;
var
  DummyCls: Integer;
begin
  Result := -1;
  if Assigned(FOnFieldOwner) then
    FOnFieldOwner(AOffset, 0, Result, DummyCls);
end;

/// <summary>
///   Parses a <c>$2C</c> field record at <paramref name="ATagOff"/> by its
///   wire grammar (Format.md §4.9, §4.22):
///   <code>
///   $2C &lt;NL: 1..254&gt; &lt;Name&gt; &lt;lead&gt; &lt;type: varint&gt; &lt;offset: varint&gt;
///       $9C &lt;item&gt;... $FF
///   lead:
///     $00 &lt;flags&gt; $00        -- plain class / record field
///     $04 $00 $00             -- captured variable / parameter / Self of a closure class ($ActRec)
///     $04 $00 $01 $04         -- captured inline block variable of a closure class ($ActRec)
///   item:
///     $01 &lt;sym&gt; &lt;decl flags: varint&gt; &lt;owner: varint&gt; [message] [attribute]
///     $09 &lt;sym&gt; &lt;varint&gt;
///     $08 &lt;sym&gt; &lt;len: varint&gt; &lt;bytes&gt;
///     $17 &lt;sym&gt; ( $02 &lt;varint&gt; $00 | $14 &lt;len: varint&gt; &lt;bytes&gt; $00
///                 | $0C &lt;byte&gt; &lt;zero-terminated text&gt; )
///   </code>
///   <c>sym</c> is the field's own symbol number and is the same varint in
///   every item of one record. The declaration item <c>$01</c> carries the
///   owner: the type number of the struct in the record's unit. A message
///   (<c>len: varint</c> + bytes) follows the owner when decl-flag bit 0 is
///   set, an attribute block when bit 31 is set; the attribute block is
///   only decoded in its argument-less form <c>$02 &lt;varint&gt; $00
///   &lt;varint&gt; $00</c>. Parsing stops at the first item it cannot read;
///   the record is still accepted when the declaration item was read
///   before that point.
///   <paramref name="AAfter"/> receives the offset directly behind the name
///   (start of the lead), <paramref name="ATypeOff"/> that of the type
///   varint behind the lead, <paramref name="AEndOff"/> that of the
///   decl-flags varint, <paramref name="AOwnerOff"/> that of the owner
///   varint, <paramref name="AUnitTypeIdx"/> the raw LE bytes of the type
///   varint, <paramref name="AFieldOffset"/> the offset of the field in its
///   struct (for a class counted from the start of the instance).
///   The identifier string is only allocated when the structure is valid
///   and <paramref name="AReadName"/> is True.
/// </summary>
function TRsmFormatALinker.TryReadFieldRecord(ATagOff: Integer; AReadName: Boolean;
  out AName: String; out AAfter, ATypeOff, AEndOff, ANextPos, AOwnerOff: Integer;
  out AUnitTypeIdx, AOwnerNumber: UInt32; out AFieldOffset: UInt64): Boolean;
const
  DeclFlagBase      = UInt64($00800000); // set in every observed record
  DeclFlagMessage   = UInt64($00000001);
  DeclFlagAttribute = UInt64($80000000);
  MaxItems          = 64;
  MaxTextLen        = 4096;
var
  DeclSeen: Boolean;
  FirstSym: UInt64;
  HaveSym : Boolean;
  I       : Integer;
  Items   : Integer;
  L1, L2  : Integer;
  NL      : Integer;
  O       : Integer;
  OffLen  : Integer;
  OffVal  : UInt64;
  Q       : Integer;
  Raw     : UInt32;
  Sub     : Byte;
  SymLen  : Integer;
  SymVal  : UInt64;
  Tag     : Byte;
  TypeLen : Integer;
  TypeVal : UInt64;
  V1, V2  : UInt64;
  Z       : Integer;
begin
  Result := False;
  AName := '';
  AAfter := 0;
  ATypeOff := 0;
  AEndOff := -1;
  ANextPos := 0;
  AOwnerOff := 0;
  AUnitTypeIdx := 0;
  AOwnerNumber := 0;
  AFieldOffset := 0;
  if ATagOff + 14 >= FSz then Exit;
  NL := ByteAt(ATagOff + 1);
  if (NL < 1) or (NL = $FF) then Exit;
  AAfter := ATagOff + 2 + NL;
  if AAfter + 12 >= FSz then Exit;
  if ByteAt(AAfter) = $00 then
  begin
    if ByteAt(AAfter + 2) <> $00 then Exit;
    ATypeOff := AAfter + 3;
  end
  else if (ByteAt(AAfter) = $04) and (ByteAt(AAfter + 1) = $00) then
  begin
    if ByteAt(AAfter + 2) = $00 then
      ATypeOff := AAfter + 3
    else if (ByteAt(AAfter + 2) = $01) and (ByteAt(AAfter + 3) = $04) then
      ATypeOff := AAfter + 4
    else
      Exit;
  end
  else
    Exit;
  if not RsmReadVarUInt(FBuf, FSz, ATypeOff, TypeVal, TypeLen) then Exit;
  if (TypeVal = 0) or (TypeLen > 4) then Exit;
  if not RsmReadVarUInt(FBuf, FSz, ATypeOff + TypeLen, OffVal, OffLen) then Exit;
  Q := ATypeOff + TypeLen + OffLen;
  if (Q + 6 >= FSz) or (ByteAt(Q) <> $9C) then Exit;

  DeclSeen := False;
  HaveSym := False;
  FirstSym := 0;
  Items := 0;
  O := Q + 1;
  while True do
  begin
    // ANextPos stays at the last cleanly parsed position; a Break below
    // means "cannot read further".
    ANextPos := O;
    if (O + 8 >= FSz) or (Items >= MaxItems) then Break;
    Tag := ByteAt(O);
    if Tag = $FF then
    begin
      ANextPos := O + 1;
      Break;
    end;
    if not (Tag in [$01, $08, $09, $17]) then Break;
    if not RsmReadVarUInt(FBuf, FSz, O + 1, SymVal, SymLen) then Break;
    if HaveSym and (SymVal <> FirstSym) then Break;
    Z := O + 1 + SymLen;
    case Tag of
      $01:
        begin
          if DeclSeen then Break;
          if not RsmReadVarUInt(FBuf, FSz, Z, V1, L1) then Break;
          if (V1 and DeclFlagBase) = 0 then Break;
          if not RsmReadVarUInt(FBuf, FSz, Z + L1, V2, L2) then Break;
          if (V2 = 0) or (V2 > High(UInt32)) then Break;
          AEndOff := Z;
          AOwnerOff := Z + L1;
          AOwnerNumber := UInt32(V2);
          DeclSeen := True;
          HaveSym := True;
          FirstSym := SymVal;
          Inc(Items);
          O := Z + L1 + L2;
          ANextPos := O;
          if (V1 and DeclFlagMessage) <> 0 then
          begin
            if not RsmReadVarUInt(FBuf, FSz, O, V2, L2) or (V2 > MaxTextLen) or
               (O + L2 + Integer(V2) >= FSz) then Break;
            O := O + L2 + Integer(V2);
            ANextPos := O;
          end;
          if (V1 and DeclFlagAttribute) <> 0 then
          begin
            if ByteAt(O) <> $02 then Break;
            if not RsmReadVarUInt(FBuf, FSz, O + 1, V2, L1) or
               (O + 1 + L1 >= FSz) or (ByteAt(O + 1 + L1) <> $00) then Break;
            if not RsmReadVarUInt(FBuf, FSz, O + 2 + L1, V2, L2) or
               (O + 2 + L1 + L2 >= FSz) or (ByteAt(O + 2 + L1 + L2) <> $00) then Break;
            O := O + 3 + L1 + L2;
          end;
          Continue;
        end;
      $09:
        begin
          if not RsmReadVarUInt(FBuf, FSz, Z, V1, L1) then Break;
          O := Z + L1;
        end;
      $08:
        begin
          if not RsmReadVarUInt(FBuf, FSz, Z, V1, L1) or (V1 > MaxTextLen) or
             (Z + L1 + Integer(V1) >= FSz) then Break;
          O := Z + L1 + Integer(V1);
        end;
    else // $17
      if Z + 2 >= FSz then Break;
      Sub := ByteAt(Z);
      if Sub = $02 then
      begin
        if not RsmReadVarUInt(FBuf, FSz, Z + 1, V1, L1) or
           (Z + 1 + L1 >= FSz) or (ByteAt(Z + 1 + L1) <> $00) then Break;
        O := Z + 2 + L1;
      end
      else if Sub = $14 then
      begin
        if not RsmReadVarUInt(FBuf, FSz, Z + 1, V1, L1) or (V1 > MaxTextLen) or
           (Z + 1 + L1 + Integer(V1) >= FSz) or
           (ByteAt(Z + 1 + L1 + Integer(V1)) <> $00) then Break;
        O := Z + 2 + L1 + Integer(V1);
      end
      else if Sub = $0C then
      begin
        I := Z + 2;
        while (I < FSz) and (I - Z < MaxTextLen) and (ByteAt(I) <> $00) do
          Inc(I);
        if (I >= FSz) or (ByteAt(I) <> $00) then Break;
        O := I + 1;
      end
      else
        Break;
    end;
    HaveSym := True;
    FirstSym := SymVal;
    Inc(Items);
  end;
  if not DeclSeen then Exit;

  if AReadName then
  begin
    if not RsmReadIdentifier(FBuf, FSz, ATagOff + 1, 254, AName) then Exit;
  end
  else
  begin
    for I := 0 to NL - 1 do
      if not RsmIsPrintableAscii(ByteAt(ATagOff + 2 + I)) then Exit;
  end;
  Raw := 0;
  for I := TypeLen - 1 downto 0 do
    Raw := (Raw shl 8) or ByteAt(ATypeOff + I);
  AUnitTypeIdx := Raw;
  AFieldOffset := OffVal;
  Result := True;
end;

/// <summary>
///   Adds the field <paramref name="AFieldName"/> at
///   <paramref name="AFieldOffset"/> to <c>FClasses[AClsIdx]</c> when the
///   struct has no member of that name. Used for a struct whose type
///   information lists no fields (see <see cref="LinkFieldsFromFormatA"/>):
///   its field records are then the only description of its fields. An
///   offset outside a record of known size is not a field of it.
/// </summary>
procedure TRsmFormatALinker.AddMemberFromFieldRecord(AClsIdx: Integer; const AFieldName: String;
  AFieldOffset: UInt64; AMatchOffset: Boolean);
var
  Info  : TRsmClassInfo;
  M     : Integer;
  Member: TRsmClassMember;
begin
  Info := FClasses[AClsIdx];
  if AFieldOffset > High(UInt32) then Exit;
  if (Info.Kind = skRecord) and (AFieldOffset >= Info.Size) then Exit;
  for M := 0 to Info.Members.Count - 1 do
    if SameText(Info.Members[M].Name, AFieldName) and
       ((not AMatchOffset) or (Info.Members[M].Offset = AFieldOffset)) then Exit;
  Member := Default(TRsmClassMember);
  Member.Name := AFieldName;
  Member.Offset := UInt32(AFieldOffset);
  Info.Members.Add(Member);
end;

/// <summary>
///   Sets the size of each member of <c>FClasses[AClsIdx]</c> to the
///   distance to the next member at a higher offset, as the struct
///   discoverer does for the members of a field table; the last member of
///   a record reaches to the record's size. A member that shares its
///   offset with the next one (variant part) keeps the size 0.
/// </summary>
procedure TRsmFormatALinker.DeriveMemberSizes(AClsIdx: Integer);
var
  Info   : TRsmClassInfo;
  M      : Integer;
  Member : TRsmClassMember;
  Members: IList<TRsmClassMember>;
begin
  Info := FClasses[AClsIdx];
  Members := Info.Members;
  for M := 0 to Members.Count - 1 do
  begin
    Member := Members[M];
    if (M + 1 < Members.Count) and (Members[M + 1].Offset > Member.Offset) then
      Member.Size := Members[M + 1].Offset - Member.Offset
    else if (M + 1 = Members.Count) and (Info.Size > Member.Offset) then
      Member.Size := Info.Size - Member.Offset
    else
      Member.Size := 0;
    Members[M] := Member;
  end;
end;

/// <summary>
///   Stores <paramref name="AUnitTypeIdx"/> and
///   <paramref name="ASourceFileIdx"/> on member
///   <paramref name="AFieldName"/> of <c>FClasses[AClsIdx]</c> (if not yet
///   stamped) and marks the member as Format-A-confirmed so
///   <see cref="PruneSpuriousMembers"/> retains it. With
///   <paramref name="AMatchOffset"/> the member must also stand at
///   <paramref name="AFieldOffset"/>: a class of captured variables can
///   have two fields of one name.
/// </summary>
procedure TRsmFormatALinker.StampMemberUnitTypeIndex(AClsIdx, ASourceFileIdx: Integer;
  const AFieldName: String; AUnitTypeIdx: UInt32; AFieldOffset: UInt64; AMatchOffset: Boolean);
var
  Member : TRsmClassMember;
  Members: IList<TRsmClassMember>;
begin
  if (AClsIdx < 0) or (AClsIdx >= FClasses.Count) or (AUnitTypeIdx = 0) or
     (ASourceFileIdx < 0) then Exit;
  Members := FClasses[AClsIdx].Members;
  if Members = nil then Exit;
  for var M: Integer := 0 to Members.Count - 1 do
  begin
    Member := Members[M];
    if not SameText(Member.Name, AFieldName) then Continue;
    if AMatchOffset and (Member.Offset <> AFieldOffset) then Continue;
    if Member.UnitTypeIdx = 0 then
    begin
      Member.UnitTypeIdx := AUnitTypeIdx;
      Member.SourceFileIdx := ASourceFileIdx;
      Members[M] := Member;
    end;
    ConfirmedAdd(AClsIdx, AFieldName);
    Break;
  end;
end;

procedure TRsmFormatALinker.LinkFieldsFromFormatA;
var
  After       : Integer;
  EndOff      : Integer;
  FieldId     : TRawId;
  FieldIdx    : Integer;
  FieldOffset : UInt64;
  ClosureCls  : TArray<Boolean>;
  FromRecords : TArray<Boolean>;
  I           : Integer;
  M           : Integer;
  Member      : TRsmClassMember;
  Name        : String;
  NextPos     : Integer;
  OwnerClsIdx : Integer;
  OwnerKind   : TRsmFieldOwnerKind;
  OwnerNumber : UInt32;
  OwnerOff    : Integer;
  P           : Integer;
  ParentId    : TRawId;
  ParentIdx   : Integer;
  Skip        : PtrInt;
  SrcIdx      : Integer;
  TypeOff     : Integer;
  UnitTypeIdx : UInt32;
begin
  // A struct the discoverer found without a single field takes its
  // members from its field records: a class or record declared with the
  // type information of fields switched off ($RTTI EXPLICIT FIELDS([]))
  // has no field table, while its field records name every field with
  // type and offset. A record without fields has the size 0 and a class
  // without fields of its own has no field records, so neither gains
  // anything. Members are only added where the owner number of the field
  // record resolves to the struct by name in its unit (fokResolved).
  //
  // A class of captured variables (RsmIsClosureClassName) always takes its
  // members from its field records. It has one for every field, and what
  // the backward scan from its class trailer collected belongs to the
  // classes in front of it as often as to itself -- always so where the
  // anonymous method captures nothing. Such a class can have two fields of
  // one name (inline variables of two blocks), so its fields are told
  // apart by name and offset.
  SetLength(FromRecords, FClasses.Count);
  SetLength(ClosureCls, FClasses.Count);
  for I := 0 to FClasses.Count - 1 do
  begin
    ClosureCls[I] := (FClasses[I].Kind = skClass) and (FClasses[I].Members <> nil) and
      RsmIsClosureClassName(FClasses[I].Name);
    if ClosureCls[I] then
    begin
      FClasses[I].Members.Clear;
      FromRecords[I] := True;
    end
    else
      FromRecords[I] := (FClasses[I].Members <> nil) and (FClasses[I].Members.Count = 0) and
        ((FClasses[I].Kind = skClass) or (FClasses[I].Size > 0));
  end;

  // Same SSE2-accelerated scanning as ScanTypeRegistry, hunting for $2C
  // and validating each candidate by its full record grammar.
  P := 0;
  while P + 14 < FSz do
  begin
    Skip := ByteScanIndex(PByteArray(FBuf + P), FSz - P - 14, $2C);
    if Skip < 0 then Break;
    Inc(P, Skip);
    var TagOff: Integer := P;
    if not TryReadFieldRecord(TagOff, True, Name, After, TypeOff, EndOff, NextPos,
             OwnerOff, UnitTypeIdx, OwnerNumber, FieldOffset) then
    begin
      Inc(P);
      Continue;
    end;
    FieldId.Lo := ByteAt(TypeOff);
    FieldId.Hi := ByteAt(TypeOff + 1);
    SrcIdx := -1;
    OwnerClsIdx := -1;
    OwnerKind := fokUnknown;
    if Assigned(FOnFieldOwner) then
      OwnerKind := FOnFieldOwner(NativeUInt(TagOff), OwnerNumber, SrcIdx, OwnerClsIdx);

    if OwnerKind = fokResolved then
    begin
      if FromRecords[OwnerClsIdx] then
        AddMemberFromFieldRecord(OwnerClsIdx, Name, FieldOffset, ClosureCls[OwnerClsIdx]);
      StampMemberUnitTypeIndex(OwnerClsIdx, SrcIdx, Name, UnitTypeIdx, FieldOffset, ClosureCls[OwnerClsIdx]);
      ParentIdx := OwnerClsIdx;
    end
    else if OwnerKind = fokNamedNoStruct then
    begin
      // The field record names a type in this unit that is not one of this
      // unit's discovered structs -- do not let the file-wide id or
      // block-owner fallbacks misattribute it to a neighbour.
      P := NextPos;
      Continue;
    end
    else
    begin
      // Resolve the owning class/record when the unit has no $2A head for
      // OwnerNumber (or the unit is unknown). Guard against cross-unit
      // 2-byte id collisions by requiring the resolved struct to live in
      // the same unit when SrcIdx is known.
      var ParentLoB: Byte := ByteAt(OwnerOff);
      var ParentHiB: Byte := ByteAt(OwnerOff + 1);
      ParentIdx := -1;
      if ParentHiB <> $FF then
      begin
        ParentId.Lo := ParentLoB;
        ParentId.Hi := ParentHiB;
        ParentIdx := FindClassIdxForRawId(ParentId);
        if (ParentIdx >= 0) and (SrcIdx >= 0) and
           (SourceFileIdxAt(FClasses[ParentIdx].TypeIdx) <> SrcIdx) then
          ParentIdx := -1;
      end;
      if ParentIdx < 0 then
      begin
        ParentIdx := FindBlockOwnerAt(UInt32(TagOff));
        if (ParentIdx >= 0) and (SrcIdx >= 0) and
           (SourceFileIdxAt(FClasses[ParentIdx].TypeIdx) <> SrcIdx) then
          ParentIdx := -1;
        if ParentIdx < 0 then
        begin
          P := NextPos;
          Continue;
        end;
      end;
      if SrcIdx >= 0 then
        StampMemberUnitTypeIndex(ParentIdx, SrcIdx, Name, UnitTypeIdx, FieldOffset,
          (ParentIdx < Length(ClosureCls)) and ClosureCls[ParentIdx]);
    end;
    // Find the member by name in the parent class and type it. Also
    // record that this (class, field-name) pair was authoritatively
    // confirmed by Format A so PruneSpuriousMembers can drop members the
    // backward field scan over-eagerly attributed to this class.
    //
    // The type index of the record counts through the types of the
    // record's unit. Where the unit is known and the index can be followed
    // to the declaration of the type (OnFieldType), that declaration
    // decides: a class or record gives Member.TypeIdx, a pointer type
    // whose definition names a record gives Member.PointerTargetTypeIdx,
    // anything else is no struct. Where the definitions of the declaring
    // unit were not found, a pointer alias bound to its record by name
    // during ScanTypeRegistry gives Member.PointerTargetTypeIdx instead.
    // Only a field whose type stays undecided goes by the raw two bytes
    // of the index against the file-wide $2A registry, as before -- those
    // bytes mean another type in every unit, so that lookup can hit a
    // foreign struct.
    //
    // Member.PrimitiveTypeId is the id the fixed formatter table of the
    // evaluator is keyed by; it is taken from three body shapes:
    //   - body=9 with "$9C $01" at +5: the low byte of the type index
    //     (managed reference types of the main program: $04 string, $0C
    //     ShortString, $1C AnsiString, $1E WideString).
    //   - body=14 / body=15: the bytes at EndOff-5, the type number of the
    //     record's $17 item (Integer, Word, Byte, Int64, UnicodeString,
    //     Single, Double, Extended, Boolean, Currency).
    // The evaluator consults that table only for a field whose type index
    // could not be resolved to a name.
    var ParentIsClosure: Boolean := (ParentIdx < Length(ClosureCls)) and ClosureCls[ParentIdx];
    for M := 0 to FClasses[ParentIdx].Members.Count - 1 do
    begin
      Member := FClasses[ParentIdx].Members[M];
      if SameText(Member.Name, Name) and (Member.TypeIdx = 0) and
         (Member.PrimitiveTypeId = 0) and
         ((not ParentIsClosure) or (Member.Offset = FieldOffset)) then
      begin
        var BodyLen: Integer := EndOff - TypeOff + 3;
        var TypeDecided: Boolean := False;
        var TypeStructIdx: Integer := -1;
        var TypeName: String := '';
        var TypeDefTag: Byte := 0;
        var TypePointerTarget: Integer := -1;
        if (SrcIdx >= 0) and (UnitTypeIdx <> 0) and Assigned(FOnFieldType) then
          TypeDecided := FOnFieldType(SrcIdx, UnitTypeIdx, TypeStructIdx, TypeName,
            TypeDefTag, TypePointerTarget);
        var AliasId: UInt32;
        var AliasTarget: UInt32;
        if TypeDecided and (TypeStructIdx >= 0) then
          Member.TypeIdx := FClasses[TypeStructIdx].TypeIdx
        else if TypeDecided and (TypeDefTag = TRsmTypeDefTag.POINTER) and
                (TypePointerTarget >= 0) then
          // The definition of the field's pointer type names a record.
          // Member.TypeIdx stays 0 (so the walker still differentiates
          // pointer-to-record from inline record); PointerTargetTypeIdx
          // carries the target record.
          Member.PointerTargetTypeIdx := FClasses[TypePointerTarget].TypeIdx
        else if TypeDecided and (TypeDefTag = 0) and (TypeName <> '') and
                FTypeIdByName.TryGetValue(LowerCase(TypeName), AliasId) and
                FAliasToTargetTypeIdx.TryGetValue(AliasId, AliasTarget) then
          // §6.19: the definition of the field's type was not read, and
          // its name is that of a pointer alias bound via the
          // P<X> = ^T<X> convention.
          Member.PointerTargetTypeIdx := AliasTarget
        // §6.33: a managed-reference primitive field (body=9 with the
        // "$9C $01" marker at +5..+6) is recognised before the registry
        // lookups of an undecided type. After+3 is the type index, After+4
        // the offset varint (FAnsi@0 -> $00, FWide@4 -> $08, FShort@8 ->
        // $10); reading both as one id baked the offset into it.
        else if (BodyLen = 9) and (ByteAt(TypeOff + 2) = $9C) and
                (ByteAt(TypeOff + 3) = $01) then
          Member.PrimitiveTypeId := UInt16(ByteAt(TypeOff))
        else
        begin
          FieldIdx := -1;
          if not TypeDecided then
            FieldIdx := FindClassIdxForRawId(FieldId);
          if FieldIdx >= 0 then
            Member.TypeIdx := FClasses[FieldIdx].TypeIdx
          else if (not TypeDecided) and
                  FAliasToTargetTypeIdx.TryGetValue(RawIdKey(FieldId),
                    Member.PointerTargetTypeIdx) then
          begin
            // Undecided type whose raw id is that of a bound pointer
            // alias: PointerTargetTypeIdx is set, nothing else to do.
          end
          else if (BodyLen = 14) or (BodyLen = 15) then
            Member.PrimitiveTypeId :=
              UInt16(ByteAt(EndOff - 5)) or
              (UInt16(ByteAt(EndOff - 4)) shl 8);
        end;
        FClasses[ParentIdx].Members[M] := Member;
        ConfirmedAdd(ParentIdx, Name);
        Break;
      end;
    end;
    P := NextPos;
  end;

  for I := 0 to High(FromRecords) do
    if FromRecords[I] and (FClasses[I].Members.Count > 0) then
      DeriveMemberSizes(I);
end;

procedure TRsmFormatALinker.PruneSpuriousMembers;
var
  I, M    : Integer;
  Info    : TRsmClassInfo;
  Pruned  : IList<TRsmClassMember>;
  AnyHit  : Boolean;
begin
  for I := 0 to FClasses.Count - 1 do
  begin
    Info := FClasses[I];
    if Info.Kind <> skClass then Continue;
    // Records emit their fields forward from the record name with
    // explicit offsets, so the Format-B scan can't over-collect
    // for them; skip records to avoid touching their layout.
    AnyHit := False;
    for M := 0 to Info.Members.Count - 1 do
      if IsConfirmed(I, Info.Members[M].Name) then
      begin
        AnyHit := True;
        Break;
      end;
    // If no Format A field record confirmed ANY member, the class
    // has no Format A coverage at all (e.g. system classes without
    // user fields). Leave its Members untouched in that case so
    // we don't accidentally erase legitimate data we just haven't
    // verified yet.
    if not AnyHit then Continue;
    Pruned := Collections.NewPlainList<TRsmClassMember>;
    for M := 0 to Info.Members.Count - 1 do
      if IsConfirmed(I, Info.Members[M].Name) then
        Pruned.Add(Info.Members[M]);
    Info.Members := Pruned;
    FClasses[I]  := Info;
  end;
end;

procedure TRsmFormatALinker.BindPointerAliasMembersByNameConvention;
var
  Member  : TRsmClassMember;
  N       : String;
  Suffix  : String;
  PAliasId: UInt32;
  Aliased : UInt32;
  TargetIx: Integer;
  Ci, Mi  : Integer;
begin
  // §6.19 for members the $2C pass could not type: a member the backward
  // Format-B scan found but no field record was attributed to carries no
  // type information. This pass bridges that gap via the F<X>:P<X> Delphi
  // naming convention plus the $2A registry as ground truth. See the
  // interface declaration for the predicate details. (A field whose record
  // was read -- TFW's TFormAd.FAd: PAd among them -- is bound by the name
  // of its declared type in LinkFieldsFromFormatA instead.)
  for Ci := 0 to FClasses.Count - 1 do
    for Mi := 0 to FClasses[Ci].Members.Count - 1 do
    begin
      Member := FClasses[Ci].Members[Mi];
      if (Member.TypeIdx <> 0) or (Member.PrimitiveTypeId <> 0) or
         (Member.PointerTargetTypeIdx <> 0) then
        Continue;
      // A member with a type index of its own was typed from its field
      // record in LinkFieldsFromFormatA; its declared type decides, not
      // its name.
      if Member.UnitTypeIdx <> 0 then
        Continue;
      N := Member.Name;
      if (Length(N) < 2) or (N[1] <> 'F') or
         not CharInSet(N[2], ['A'..'Z']) then
        Continue;
      Suffix := Copy(N, 2, MaxInt);  // 'FAd' -> 'Ad'
      // The field's declared type must be the P-alias for the
      // strip-and-prepend-T mapping to be safe. Asking the $2A
      // registry directly: is there a "P<suffix>" $2A entry whose
      // raw id we captured?
      if not FTypeIdByName.TryGetValue(LowerCase('P' + Suffix), PAliasId) then
        Continue;
      // The alias must have been bound to T<suffix> during
      // ScanTypeRegistry. If not, the convention doesn't hold for
      // this entry and we leave the member alone (rather than
      // guess wrong).
      if not FAliasToTargetTypeIdx.TryGetValue(PAliasId, Aliased) then
        Continue;
      // Last sanity: the target must still exist as a class/record
      // in the current FClasses snapshot.
      TargetIx := FindRecordAtOffset(Aliased);
      if TargetIx < 0 then
      begin
        // Fall back to a direct TypeIdx scan -- FindRecordAtOffset
        // only covers skRecord entries built into the offset index,
        // and we want a class-or-record match either way.
        var Found: Boolean := False;
        for var Ti := 0 to FClasses.Count - 1 do
          if FClasses[Ti].TypeIdx = Aliased then
          begin
            Found := True;
            Break;
          end;
        if not Found then Continue;
      end;
      Member.PointerTargetTypeIdx := Aliased;
      FClasses[Ci].Members[Mi] := Member;
    end;
end;

procedure TRsmFormatALinker.BindUnresolvedWideBlocksByMemberNameSet;
var
  // Sorted member-name-set -> classIdx (last-wins) and its collision
  // count. The collision count is what makes the match SAFE: a key
  // shared by >1 class is ambiguous and skipped, so we never guess.
  KeyToIdx     : IKeyValue<String, Integer>;
  KeyCount     : IKeyValue<String, Integer>;
  UnitKeyToIdx : IKeyValue<String, Integer>;
  UnitKeyCount : IKeyValue<String, Integer>;
  SortBuf      : TStringList;
  // Current block's records, in stream order.
  RecName        : TArray<String>;
  RecTypeOff     : TArray<Integer>;
  RecEnd         : TArray<Integer>;
  RecUnitTypeIdx : TArray<UInt32>;
  RecCount       : Integer;
  BlockSrcIdx    : Integer;
  BlockOwnerKind : TRsmFieldOwnerKind;
  P              : Integer;
  Skip           : PtrInt;
  Name           : String;
  I              : Integer;

  function SortedKey(const AList: TStringList): String;
  var
    K: Integer;
  begin
    Result := '';
    for K := 0 to AList.Count - 1 do
    begin
      if K > 0 then Result := Result + '|';
      Result := Result + AList[K];
    end;
  end;

  function ClassFullyUnlinked(ACi: Integer): Boolean;
  var
    K: Integer;
    Mb: TRsmClassMember;
  begin
    Result := True;
    for K := 0 to FClasses[ACi].Members.Count - 1 do
    begin
      Mb := FClasses[ACi].Members[K];
      if (Mb.TypeIdx <> 0) or (Mb.PrimitiveTypeId <> 0) or
         (Mb.PointerTargetTypeIdx <> 0) or (Mb.UnitTypeIdx <> 0) then
        Exit(False);
    end;
  end;

  procedure FlushBlock;
  var
    K, N, Idx, Cnt, Mi, BodyLen: Integer;
    Key     : String;
    UnitKey : String;
    Matched : Boolean;
    SameUnit: Boolean;
    Member  : TRsmClassMember;
  begin
    N := RecCount;
    RecCount := 0;            // reset for the next block right away
    if (N = 0) or (BlockOwnerKind = fokNamedNoStruct) then Exit;
    SortBuf.Clear;
    for K := 0 to N - 1 do
      SortBuf.Add(RecName[K]);
    SortBuf.Sort;
    Key := SortedKey(SortBuf);
    Idx := -1;
    Matched := False;
    SameUnit := False;
    if BlockSrcIdx >= 0 then
    begin
      UnitKey := IntToStr(BlockSrcIdx) + '#' + Key;
      if UnitKeyCount.TryGetValue(UnitKey, Cnt) and (Cnt = 1) and
         UnitKeyToIdx.TryGetValue(UnitKey, Idx) then
      begin
        Matched := True;
        SameUnit := True;
      end;
    end;
    if (not Matched) and (BlockSrcIdx < 0) then
    begin
      if KeyCount.TryGetValue(Key, Cnt) and (Cnt = 1) and
         KeyToIdx.TryGetValue(Key, Idx) then
        Matched := True;
    end;
    if (not Matched) or (Idx < 0) or (not ClassFullyUnlinked(Idx)) then Exit;
    // Attribute each block record's per-unit type index (when matched
    // within the same unit) and unambiguous primitive body shape to the
    // matching member by NAME.
    for K := 0 to N - 1 do
    begin
      Mi := -1;
      for var J := 0 to FClasses[Idx].Members.Count - 1 do
        if SameText(FClasses[Idx].Members[J].Name, RecName[K]) then
        begin Mi := J; Break; end;
      if Mi < 0 then Continue;
      Member := FClasses[Idx].Members[Mi];
      var Changed: Boolean := False;
      if SameUnit and (BlockSrcIdx >= 0) and (Member.UnitTypeIdx = 0) and
         (RecUnitTypeIdx[K] <> 0) then
      begin
        Member.UnitTypeIdx := RecUnitTypeIdx[K];
        Member.SourceFileIdx := BlockSrcIdx;
        Changed := True;
      end;
      if (Member.TypeIdx = 0) and (Member.PrimitiveTypeId = 0) then
      begin
        BodyLen := RecEnd[K] - RecTypeOff[K] + 3;
        if (ByteAt(RecTypeOff[K] + 2) = $9C) and
           (((BodyLen = 9)  and (ByteAt(RecTypeOff[K] + 3) = $01)) or
            ((BodyLen = 13) and (ByteAt(RecTypeOff[K] + 3) = $09))) then
        begin
          Member.PrimitiveTypeId := UInt16(ByteAt(RecTypeOff[K]));
          Changed := True;
        end
        else if (BodyLen = 14) or (BodyLen = 15) then
        begin
          Member.PrimitiveTypeId :=
            UInt16(ByteAt(RecEnd[K] - 5)) or
            (UInt16(ByteAt(RecEnd[K] - 4)) shl 8);
          Changed := True;
        end;
      end;
      if Changed then
        FClasses[Idx].Members[Mi] := Member;
    end;
  end;

begin
  if (FClasses = nil) or (FClasses.Count = 0) or (FBuf = nil) then Exit;
  KeyToIdx     := Collections.NewPlainKeyValue<String, Integer>;
  KeyCount     := Collections.NewPlainKeyValue<String, Integer>;
  UnitKeyToIdx := Collections.NewPlainKeyValue<String, Integer>;
  UnitKeyCount := Collections.NewPlainKeyValue<String, Integer>;
  SortBuf      := TStringList.Create;
  try
    // 1. Index every discovered class/record that is still fully unlinked
    //    by its SORTED member-name set (both per-unit and file-wide).
    for I := 0 to FClasses.Count - 1 do
    begin
      if (FClasses[I].Members.Count = 0) or (not ClassFullyUnlinked(I)) then Continue;
      SortBuf.Clear;
      for var M := 0 to FClasses[I].Members.Count - 1 do
        SortBuf.Add(LowerCase(FClasses[I].Members[M].Name));
      SortBuf.Sort;
      var Key: String := SortedKey(SortBuf);
      KeyToIdx[Key] := I;
      var C: Integer;
      if KeyCount.TryGetValue(Key, C) then KeyCount[Key] := C + 1
      else KeyCount[Key] := 1;
      var ClsUnit: Integer := SourceFileIdxAt(FClasses[I].TypeIdx);
      if ClsUnit >= 0 then
      begin
        var UKey: String := IntToStr(ClsUnit) + '#' + Key;
        UnitKeyToIdx[UKey] := I;
        if UnitKeyCount.TryGetValue(UKey, C) then UnitKeyCount[UKey] := C + 1
        else UnitKeyCount[UKey] := 1;
      end;
    end;

    // 2. Walk the byte stream for $2C field records, grouping them into
    //    contiguous blocks (a block starts at a $2C NOT preceded by the
    //    $FF continuation marker and runs through the $FF $2C records
    //    that follow).
    RecCount := 0;
    BlockSrcIdx := -1;
    BlockOwnerKind := fokUnknown;
    SetLength(RecName, 16);
    SetLength(RecTypeOff, 16);
    SetLength(RecEnd, 16);
    SetLength(RecUnitTypeIdx, 16);
    P := 0;
    while P + 14 < FSz do
    begin
      Skip := ByteScanIndex(PByteArray(FBuf + P), FSz - P - 14, $2C);
      if Skip < 0 then Break;
      Inc(P, Skip);
      var TagOff: Integer := P;
      var After, TypeOff, EndOff, NextPos, OwnerOff: Integer;
      var UnitTypeIdx, OwnerNumber: UInt32;
      var FieldOffset: UInt64;
      if not TryReadFieldRecord(TagOff, True, Name, After, TypeOff, EndOff, NextPos,
               OwnerOff, UnitTypeIdx, OwnerNumber, FieldOffset) then
      begin Inc(P); Continue; end;
      var IsContinuation: Boolean :=
        (TagOff > 0) and (ByteAt(TagOff - 1) = $FF);
      if not IsContinuation then
      begin
        FlushBlock;
        BlockSrcIdx := -1;
        BlockOwnerKind := fokUnknown;
        if Assigned(FOnFieldOwner) then
        begin
          var DummyCls: Integer;
          BlockOwnerKind := FOnFieldOwner(NativeUInt(TagOff), OwnerNumber,
            BlockSrcIdx, DummyCls);
        end;
      end;
      if RecCount >= Length(RecName) then
      begin
        SetLength(RecName, Length(RecName) * 2);
        SetLength(RecTypeOff, Length(RecTypeOff) * 2);
        SetLength(RecEnd, Length(RecEnd) * 2);
        SetLength(RecUnitTypeIdx, Length(RecUnitTypeIdx) * 2);
      end;
      RecName[RecCount]        := LowerCase(Name);
      RecTypeOff[RecCount]     := TypeOff;
      RecEnd[RecCount]         := EndOff;
      RecUnitTypeIdx[RecCount] := UnitTypeIdx;
      Inc(RecCount);
      P := NextPos;
    end;
    FlushBlock;
  finally
    SortBuf.Free;
  end;
end;

procedure TRsmFormatALinker.Run(ABuf: PByte; ASz: NativeInt);
begin
  FBuf := ABuf;
  FSz  := ASz;
  if (FBuf = nil) or (FSz < 8) then Exit;
  FConfirmed := Collections.NewPlainKeyValue<String, Boolean>;
  FAliasToTargetTypeIdx := Collections.NewPlainKeyValue<UInt32, UInt32>;
  ScanTypeRegistry;
  BuildRecordOffsetIndex;
  BuildBlockOwnerIndex;
  LinkFieldsFromFormatA;
  PruneSpuriousMembers;
  BindUnresolvedWideBlocksByMemberNameSet;
  BindPointerAliasMembersByNameConvention;
end;

end.
