// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.StructDiscoverer;

// Discovers class + record declarations in the RSM (CSH7) byte stream
// and parses their member fields. Pulled out of DPT.Rsm.Scanner so the
// "second pass" -- scanning the file byte-by-byte looking for the
// duplicate-name class trailer (Win32 / Win64 layouts) and the $0E /
// $16 record sentinel, then walking each struct's fields -- has a
// single home, separate from the symbol-stream walker.
//
// The scanner owns the FClasses / FClassByName containers and passes
// them in at construction; this class writes into them. Buffer access
// goes through the shared <c>DPT.Rsm.BufferIO</c> helpers so the
// discoverer never depends on the scanner type.

interface

uses

  mormot.core.collections,

  DPT.Rsm.Model;

type

  /// <summary>
  ///   Class / record discovery pass for an RSM symbol container.
  ///   Stateless across runs apart from the (buf, sz) it caches at
  ///   the start of each <see cref="Run"/>.
  /// </summary>
  TRsmStructDiscoverer = class
  private
    FBuf        : PByte;
    FSz        : NativeInt;
    FClasses    : IList<TRsmClassInfo>;
    FClassByName: IKeyValue<String, Integer>;
    function  ByteAt(AOffset: NativeInt): Byte; inline;
    function  DwordAt(AOffset: NativeInt): UInt32; inline;
    /// True when the 4 bytes at AOffset equal AB0..AB3 in stream order
    /// (one 32-bit load; the call spells out the anchor — see
    /// RsmDwordAtEquals).
    function  DwordAtEquals(AOffset: NativeInt;
      AB0, AB1, AB2, AB3: Byte): Boolean; inline;
    function  IsPrintableAscii(AB: Byte): Boolean; inline;
    function  IsStructNameChar(AB: Byte): Boolean; inline;
    function  ReadIdentifier(AOffset: NativeInt; out AName: String): Boolean; inline;
    function  ReadStructName(AOffset: NativeInt; out AName: String): Boolean;
    function  AttributeDataLength(AOffset: NativeInt): Integer;
    function  TryReadRecordFieldTable(AOffset: NativeInt; out AFields: TArray<TRsmClassMember>;
      out ARecordSize: UInt32): Boolean;
    function  FindClassIdxByName(const AName: String): Integer;
    function  ClassUnitName(ATypeInfoNameOff: NativeInt; APointerSize: Integer): String;
    procedure ScanFieldsBackwardFromClassName(AClassNameOff: NativeInt;
      AKind: TRsmStructKind; const AClassName, AUnitName: String; ATakesName: Boolean;
      AMinStartOff: NativeInt = 0);
    procedure ScanFieldsForwardFromRecordName(ARecordNameOff: NativeInt;
      const ARecordName: String);
  public
    constructor Create(AClasses: IList<TRsmClassInfo>;
      AClassByName: IKeyValue<String, Integer>);

    /// <summary>
    ///   Walk the entire RSM byte-by-byte and parse every class or
    ///   record signalled by the class-trailer / record-sentinel
    ///   patterns. Writes results into <c>AClasses</c> /
    ///   <c>AClassByName</c> in source-declaration order.
    /// </summary>
    procedure Run(ABuf: PByte; ASz: NativeInt);
  end;

implementation

uses

  System.SysUtils,

  mormot.core.base,

  DPT.Rsm.BufferIO;

{ TRsmStructDiscoverer }

constructor TRsmStructDiscoverer.Create(AClasses: IList<TRsmClassInfo>;
  AClassByName: IKeyValue<String, Integer>);
begin
  inherited Create;
  FClasses     := AClasses;
  FClassByName := AClassByName;
end;

function TRsmStructDiscoverer.ByteAt(AOffset: NativeInt): Byte;
begin
  Result := RsmByteAt(FBuf, AOffset);
end;

function TRsmStructDiscoverer.DwordAt(AOffset: NativeInt): UInt32;
begin
  Result := RsmDwordAt(FBuf, AOffset);
end;

function TRsmStructDiscoverer.DwordAtEquals(AOffset: NativeInt;
  AB0, AB1, AB2, AB3: Byte): Boolean;
begin
  Result := RsmDwordAtEquals(FBuf, AOffset, AB0, AB1, AB2, AB3);
end;

function TRsmStructDiscoverer.IsPrintableAscii(AB: Byte): Boolean;
begin
  Result := RsmIsPrintableAscii(AB);
end;

/// <summary>
///   Characters that occur in class and record names in the $07 trailer and
///   $0E sentinel streams: regular RSM identifier characters plus ':'
///   (anonymous record types such as <c>:TUefOuter.:1</c>) and '`'
///   (generic definitions).
/// </summary>
function TRsmStructDiscoverer.IsStructNameChar(AB: Byte): Boolean;
begin
  Result := RsmIsPrintableAscii(AB) or (AB = Ord(':')) or (AB = Ord('`'));
end;

function TRsmStructDiscoverer.ReadIdentifier(AOffset: NativeInt;
  out AName: String): Boolean;
begin
  Result := RsmReadIdentifier(FBuf, FSz, AOffset, AName);
end;

/// <summary>
///   Reads a length-prefixed struct name of length 2..254 validated with
///   <see cref="IsStructNameChar"/>.
/// </summary>
function TRsmStructDiscoverer.ReadStructName(AOffset: NativeInt;
  out AName: String): Boolean;
var
  Buf2: TBytes;
  I, L: Integer;
begin
  Result := False;
  AName := '';
  if (AOffset < 0) or (AOffset >= FSz) then Exit;
  L := ByteAt(AOffset);
  if (L < 2) or (L > 254) or (AOffset + 1 + L > FSz) then Exit;
  for I := 0 to L - 1 do
    if not IsStructNameChar(ByteAt(AOffset + 1 + I)) then Exit;
  SetLength(Buf2, L);
  Move((FBuf + AOffset + 1)^, Buf2[0], L);
  AName := TEncoding.ANSI.GetString(Buf2);
  Result := True;
end;

/// <summary>
///   Length of the attribute data that closes a field entry of a type's
///   field table, 0 when the bytes at <paramref name="AOffset"/> are none.
///   The data is the run-time type information's <c>TAttrData</c>: a
///   16-bit length that counts itself, then one entry per attribute --
///   two pointers (attribute type, constructor), a 16-bit argument length
///   and that many argument bytes. A field without attributes has the
///   length 2. The pointers are filled in by the linker; in the symbol
///   file they are zero, which is what a longer run is recognised by. The
///   pointer width (4 or 8 bytes) is whichever makes the entries end
///   exactly at the stated length.
/// </summary>
function TRsmStructDiscoverer.AttributeDataLength(AOffset: NativeInt): Integer;
const
  // An attribute with constructor arguments carries their bytes; a string
  // argument can be long. Far above anything seen, small enough to keep a
  // misread length from walking through the file.
  MaxLen = 8192;
var
  ArgLen : Integer;
  EndQ   : NativeInt;
  I      : Integer;
  Len    : Integer;
  Ok     : Boolean;
  PtrSize: Integer;
  Q      : NativeInt;
begin
  Result := 0;
  if (AOffset < 0) or (AOffset + 2 > FSz) then Exit;
  Len := ByteAt(AOffset) or (Integer(ByteAt(AOffset + 1)) shl 8);
  if Len = 2 then Exit(2);
  // The shortest entry: two 4-byte pointers and the argument length.
  if (Len < 12) or (Len > MaxLen) or (AOffset + Len > FSz) then Exit;
  if DwordAt(AOffset + 2) <> 0 then Exit;
  EndQ := AOffset + Len;
  PtrSize := 4;
  while PtrSize <= 8 do
  begin
    Q := AOffset + 2;
    Ok := True;
    while Ok and (Q < EndQ) do
    begin
      if Q + 2 * PtrSize + 2 > EndQ then
        Ok := False
      else
      begin
        for I := 0 to (PtrSize div 2) - 1 do
          if DwordAt(Q + 4 * I) <> 0 then
            Ok := False;
        ArgLen := ByteAt(Q + 2 * PtrSize) or (Integer(ByteAt(Q + 2 * PtrSize + 1)) shl 8);
        Inc(Q, 2 * PtrSize + 2 + ArgLen);
      end;
    end;
    if Ok and (Q = EndQ) then Exit(Len);
    PtrSize := PtrSize * 2;
  end;
end;

/// <summary>
///   Reads the field table of a record by its layout. Behind the record's
///   name the symbol file holds the record part of the run-time type
///   information (<c>TTypeData</c> of <c>tkRecord</c>):
///   <code>
///   &lt;size: u32&gt; &lt;managed count: u32&gt; { &lt;type ref: ptr&gt; &lt;offset: ptr-sized&gt; }
///   &lt;operator count: u8&gt; { &lt;operator: ptr&gt; }
///   &lt;field count: u32&gt;
///   { &lt;type ref: ptr&gt; &lt;offset: ptr-sized&gt; &lt;visibility: u8&gt; &lt;NL&gt; &lt;name&gt; &lt;attribute data&gt; }
///   &lt;attribute data of the record&gt;
///   </code>
///   <paramref name="AOffset"/> is the offset of the size. Every field has
///   its own offset and its visibility (0 private, 1 protected, 2 public,
///   3 published); the type references are pointers the linker fills in,
///   zero in the symbol file. The pointer width is not stored: 4 is tried,
///   then 8, and a width counts only if every entry of the table reads
///   cleanly with it (zero type reference, an offset inside the record, a
///   printable name, well-formed attribute data) and the attribute data
///   of the record follows the last entry.
///   <para>The field count is 0 for a record without fields and for a
///   record declared with the type information of fields switched off
///   (<c>$RTTI EXPLICIT FIELDS([])</c>); the size tells the two apart.</para>
///   <para>False when neither width fits: the bytes are no type
///   information of a record. On success <paramref name="AFields"/> holds
///   name and offset of each field in declaration order.</para>
/// </summary>
function TRsmStructDiscoverer.TryReadRecordFieldTable(AOffset: NativeInt;
  out AFields: TArray<TRsmClassMember>; out ARecordSize: UInt32): Boolean;
const
  MaxFields  = 65535;
  MaxManaged = 65535;
var
  AttrLen : Integer;
  Count   : UInt32;
  FldOff  : UInt32;
  I       : Integer;
  Managed : UInt32;
  Name    : String;
  Ok      : Boolean;
  PtrSize : Integer;
  Q       : NativeInt;
begin
  Result := False;
  AFields := nil;
  ARecordSize := 0;
  if (AOffset < 0) or (AOffset + 13 > FSz) then Exit;
  ARecordSize := DwordAt(AOffset);
  Managed := DwordAt(AOffset + 4);
  if Managed > MaxManaged then Exit;
  PtrSize := 4;
  while PtrSize <= 8 do
  begin
    Ok := False;
    Q := AOffset + 8 + NativeInt(Managed) * 2 * PtrSize;
    if Q + 5 <= FSz then
    begin
      // Operator slots: one pointer each.
      Inc(Q, 1 + NativeInt(ByteAt(Q)) * PtrSize);
      if Q + 4 <= FSz then
      begin
        Count := DwordAt(Q);
        Inc(Q, 4);
        Ok := Count <= MaxFields;
      end;
    end;
    if Ok then
    begin
      SetLength(AFields, Count);
      for I := 0 to Integer(Count) - 1 do
      begin
        if Q + 2 * PtrSize + 2 > FSz then
        begin
          Ok := False;
          Break;
        end;
        FldOff := DwordAt(Q + PtrSize);
        if (DwordAt(Q) <> 0) or (FldOff > ARecordSize) or
           ((PtrSize = 8) and ((DwordAt(Q + 4) <> 0) or (DwordAt(Q + 12) <> 0))) or
           (ByteAt(Q + 2 * PtrSize) > 3) or
           not RsmReadIdentifier(FBuf, FSz, Q + 2 * PtrSize + 1, 254, Name) then
        begin
          Ok := False;
          Break;
        end;
        Inc(Q, 2 * PtrSize + 2 + ByteAt(Q + 2 * PtrSize + 1));
        AttrLen := AttributeDataLength(Q);
        if AttrLen = 0 then
        begin
          Ok := False;
          Break;
        end;
        Inc(Q, AttrLen);
        AFields[I] := Default(TRsmClassMember);
        AFields[I].Name := Name;
        AFields[I].Offset := FldOff;
      end;
    end;
    if Ok and (AttributeDataLength(Q) <> 0) then Exit(True);
    PtrSize := PtrSize * 2;
  end;
  AFields := nil;
end;

function TRsmStructDiscoverer.FindClassIdxByName(const AName: String): Integer;
begin
  if not FClassByName.TryGetValue(LowerCase(AName), Result) then
    Result := -1;
end;

/// <summary>
///   The unit that declares a class, read from the type information the
///   class trailer is a copy of (DPT.Rsm.Format.md, class trailer):
///   <c>07 &lt;NL&gt;&lt;name&gt; &lt;ClassType: pointer&gt; &lt;ParentInfo: pointer&gt;
///   &lt;PropCount: 2 bytes&gt; &lt;UL&gt;&lt;unit&gt;</c>.
///   <paramref name="ATypeInfoNameOff"/> is the length byte of the name
///   behind the <c>07</c>, <paramref name="APointerSize"/> the pointer
///   size of the program (the first byte of the trailer marker). Empty
///   when no unit name stands there.
/// </summary>
function TRsmStructDiscoverer.ClassUnitName(ATypeInfoNameOff: NativeInt; APointerSize: Integer): String;
begin
  if not RsmReadIdentifier(FBuf, FSz,
       ATypeInfoNameOff + 1 + ByteAt(ATypeInfoNameOff) + 2 * APointerSize + 2, 255, Result) then
    Result := '';
end;

procedure TRsmStructDiscoverer.ScanFieldsBackwardFromClassName(
  AClassNameOff: NativeInt; AKind: TRsmStructKind; const AClassName, AUnitName: String;
  ATakesName: Boolean; AMinStartOff: NativeInt = 0);
// Scan a fixed window of bytes BEFORE the class-trailer position
// looking for <DWORD-offset-LE> <namelen> <name> patterns. The
// class trailer (the bytes between the last field's name and the
// class name itself) varies in length but is always small, so a
// wider window catches whatever sits between the fields and the
// class name. Each <offset, namelen, name> triple is recorded as
// a candidate; duplicates and overlaps are filtered out, and the
// surviving members are sorted by offset to give source-declaration
// order back.
//
// AMinStartOff caps the backward scan: bytes at or below this
// offset are NOT considered. This prevents a class's scan from
// reaching across the previous class's class-def region (which on
// closely-packed classes like TDerived -> TDeepDerived would
// otherwise leak the previous class's own fields into the next
// class's member list). Callers pass the previous class's TypeIdx;
// pass 0 (the default) for the very first class in the file.
//
// AUnitName is the unit that declares the class. With ATakesName the
// class becomes the one FClassByName gives for its name; without, the
// name stays with the class that has it -- the class of the same name
// that another unit declares.
const
  // Upper bound on captured fields per class. Was 128, which silently
  // truncated very large legacy VCL forms: TFW's TFormAd has ~496 real
  // fields (controls + strict-private F-fields), and at 128 every field
  // past scan position #128 — including `FAd` (offset 0x0C5C, the field
  // the live `evaluate Self.FAd.Land` repro needs) — was dropped while
  // the early published-control run filled the slots (§6.16). 2048 gives
  // ~4x headroom over the largest observed class and still bounds the
  // O(Count^2) overlap-reject and offset-sort loops below to a few
  // million ops on the worst class (negligible against the 45 s
  // DiscoverAndParseAllStructs budget). Cross-class leakage is prevented
  // by AMinStartOff (the previous class's TypeIdx), NOT by this cap, so
  // raising it does not pull in a neighbouring class's fields.
  MaxFields    = 2048;
  // Generous backward window so the scan reaches whatever
  // distance separates the class anchor from its earliest field
  // record. The AMinStartOff cap at the previous class's
  // TypeIdx keeps the window from leaking across class
  // boundaries no matter how large this constant is, so the
  // effective per-class scan is naturally bounded by class
  // packing. RTL classes such as TStrings emit ~6 KB of method
  // records between their last field and the class trailer
  // (TStringList similar), and TComponent has ~1 KB; 64 KB
  // comfortably covers all observed cases.
  ScanWindow   = 65536;
type
  TCandidate = record
    Pos    : NativeInt; // start of the offset DWORD
    Off    : UInt32;
    Name   : String;
  end;
var
  AttrLen  : Integer;
  Cands    : array[0..MaxFields - 1] of TCandidate;
  Count    : Integer;
  StartOff : NativeInt;
  P        : NativeInt;
  NameLen  : Byte;
  Name     : String;
  Off      : UInt32;
  Info     : TRsmClassInfo;
  List     : IList<TRsmClassMember>;
  I, J     : Integer;
  Tmp      : TCandidate;
  Member   : TRsmClassMember;
  Skip     : Boolean;
begin
  Count := 0;
  StartOff := AClassNameOff - ScanWindow;
  if StartOff < 0 then StartOff := 0;
  if StartOff < AMinStartOff then StartOff := AMinStartOff;

  // Walk forward across the candidate window, recording every
  // position that successfully parses as <DWORD offset> <namelen>
  // <printable-name>. The DWORD-offset gate (must be small and the
  // high two bytes must be zero) keeps random byte sequences from
  // matching.
  P := StartOff;
  while (P + 5 < AClassNameOff) and (Count < MaxFields) do
  begin
    Off := DwordAt(P);
    // Off = 0 is reserved for the VMT pointer (offset 0..3 / 0..7
    // depending on platform); real class fields always sit past
    // it. Skip Off = 0 to avoid the false-positive that fires on
    // an incidental "<4 zero bytes> 04 Self <typeinfo-anchor>"
    // sequence emitted near every method-bearing class (the
    // $21 REGVAR record for the method's implicit Self parameter
    // sits in the backward window after the class trailer).
    if (Off > $FFFF) or (Off = 0) then
    begin
      Inc(P);
      Continue;
    end;
    NameLen := ByteAt(P + 4);
    if (NameLen < 1) or (NameLen > 254) then
    begin
      Inc(P);
      Continue;
    end;
    // Structural anchor: every real class-field record is followed
    // immediately by a 4-byte typeinfo prefix `$02 $00 <section-flag>
    // $00`. Check the anchor BEFORE allocating a String via
    // RsmReadIdentifier so random offsets in the 64 KB window never
    // pay heap allocations.
    // The marker is the visibility byte of the NEXT entry of the field
    // table (pinned by TestVisibilityMarkerTaxonomy32): 0 private, 1
    // protected, 2 public, 3 published, strict or not; behind the last
    // field it is what follows the table.
    // The walker accepts marker in [$00..$0F]; the predicate is
    // intentionally looser than the observed set because the linker
    // may introduce additional markers for visibilities we haven't
    // probed yet (interface fields, class-helper-added members),
    // and the surrounding bytes 0/1/3 of the anchor still pin the
    // shape tightly.
    //
    // This anchor is far more selective than the previous Name[1]='F'
    // heuristic and admits classes whose fields don't follow the
    // conventional F-prefix (e.g. DebugTarget's TNoFPrefixHost, or
    // real-world TFW-style CamelCase fields). The 6-byte anchor
    // RsmIsValidFieldTypeinfoPrefix (the attribute data of an entry plus
    // the type reference of the next one) would be tighter but breaks on
    // the terminal field of a class
    // that declares methods (e.g. TDerived.FDerivedLabel), where
    // byte +4 of the typeinfo is non-zero.
    //
    // What the anchor is: the entries are those of the class's extended
    // field table (run-time type information, TVmtFieldExEntry):
    //   <visibility: u8> <type ref: ptr> <offset: u32> <NL> <name> <attribute data>
    // "$02 $00" is the attribute data of a field without attributes (a
    // 16-bit length that counts itself), the marker is the visibility of
    // the NEXT entry and the zero behind it the first byte of that entry's
    // type reference, a pointer the linker fills in. A field WITH
    // attributes has longer attribute data (AttributeDataLength); the
    // same two bytes follow it.
    if P + 4 + 1 + NameLen + 3 >= FSz then
    begin
      Inc(P);
      Continue;
    end;
    AttrLen := 2;
    if (ByteAt(P + 4 + 1 + NameLen) <> $02) or (ByteAt(P + 4 + 1 + NameLen + 1) <> $00) then
      AttrLen := AttributeDataLength(P + 4 + 1 + NameLen);
    if (AttrLen = 0) or (P + 4 + 1 + NameLen + AttrLen + 1 >= FSz) or
       (ByteAt(P + 4 + 1 + NameLen + AttrLen) > $0F) or
       (ByteAt(P + 4 + 1 + NameLen + AttrLen + 1) <> $00) then
    begin
      Inc(P);
      Continue;
    end;
    if not RsmReadIdentifier(FBuf, FSz, P + 4, 254, Name) then
    begin
      Inc(P);
      Continue;
    end;
    // Reject when this match overlaps an earlier-recorded one
    // (e.g. when the same span produces both <off, name> and
    // <off+1, name>-shifted). Earlier wins.
    Skip := False;
    for I := 0 to Count - 1 do
      if Cands[I].Pos + 5 + Length(Cands[I].Name) > P then
      begin
        Skip := True;
        Break;
      end;
    if Skip then
    begin
      Inc(P);
      Continue;
    end;
    Cands[Count].Pos  := P;
    Cands[Count].Off  := Off;
    Cands[Count].Name := Name;
    Inc(Count);
    Inc(P);
  end;

  // Sort by offset (ascending) so members come out in declaration
  // order, regardless of the byte-stream order.
  for I := 0 to Count - 2 do
    for J := I + 1 to Count - 1 do
      if Cands[J].Off < Cands[I].Off then
      begin
        Tmp := Cands[I];
        Cands[I] := Cands[J];
        Cands[J] := Tmp;
      end;

  List := Collections.NewPlainList<TRsmClassMember>;
  for I := 0 to Count - 1 do
  begin
    Member := Default(TRsmClassMember);
    Member.Name    := Cands[I].Name;
    Member.Offset  := Cands[I].Off;
    Member.TypeIdx := 0;
    // Member size = gap to the next member's offset. The members
    // are already sorted by offset above, so the gap is the natural
    // proxy for sub-DWORD field widths (Byte, Word, ...). Last
    // member's size stays 0 (unknown -- caller falls back to the
    // user-requested type's width).
    if (I + 1 < Count) and (Cands[I + 1].Off > Cands[I].Off) then
      Member.Size := Cands[I + 1].Off - Cands[I].Off
    else
      Member.Size := 0;
    List.Add(Member);
  end;

  Info := Default(TRsmClassInfo);
  Info.Name     := AClassName;
  Info.UnitName := AUnitName;
  Info.TypeIdx  := UInt32(AClassNameOff);
  Info.Kind     := AKind;
  Info.Members  := List;
  if ATakesName then
    FClassByName[LowerCase(AClassName)] := FClasses.Count;
  FClasses.Add(Info);
end;

/// <summary>
///   Registers the record whose name stands at
///   <paramref name="ARecordNameOff"/> with the fields of its type
///   information (<see cref="TryReadRecordFieldTable"/>). Nothing is
///   registered when the bytes behind the name are no field table: the
///   sentinel byte in front of the name was a coincidence.
///   <para>A record whose table has the count 0 is registered with an empty
///   member list. Its fields, if it has any, are in the field records
///   only; the field linker adds them.</para>
/// </summary>
procedure TRsmStructDiscoverer.ScanFieldsForwardFromRecordName(
  ARecordNameOff: NativeInt; const ARecordName: String);
var
  Cands     : TArray<TRsmClassMember>;
  Count     : Integer;
  I         : Integer;
  Info      : TRsmClassInfo;
  List      : IList<TRsmClassMember>;
  Member    : TRsmClassMember;
  RecordSize: UInt32;
begin
  if not TryReadRecordFieldTable(ARecordNameOff + 1 + Length(ARecordName), Cands, RecordSize) then Exit;
  Count := Length(Cands);

  List := Collections.NewPlainList<TRsmClassMember>;
  for I := 0 to Count - 1 do
  begin
    Member := Default(TRsmClassMember);
    Member.Name    := Cands[I].Name;
    Member.Offset  := Cands[I].Offset;
    Member.TypeIdx := 0;
    // Member size = gap to the next member's offset. Records can
    // contain variant cases (case Byte of ...) whose siblings share
    // an overlay offset, so the next member's offset isn't strictly
    // greater than the current one's. Treat that as "unknown" (0):
    // a wrong derived size on a variant overlay would be worse than
    // letting EvaluateVariable fall back to the user-requested type
    // width.
    //
    // For the LAST member (no successor) the record's total byte size
    // gives `Size = RecordSize - Member.Offset`. This recovers the
    // terminal field's width for the common non-variant case. Variant
    // overlays still fall through to Size = 0 (they have a sibling at
    // the same offset, so the first arm doesn't take it). Only TRUE
    // terminal fields benefit; variants stay safe.
    if (I + 1 < Count) and (Cands[I + 1].Offset > Cands[I].Offset) then
      Member.Size := Cands[I + 1].Offset - Cands[I].Offset
    else if (I + 1 = Count) and (RecordSize > Cands[I].Offset) then
      Member.Size := RecordSize - Cands[I].Offset
    else
      Member.Size := 0;
    List.Add(Member);
  end;

  Info := Default(TRsmClassInfo);
  Info.Name    := ARecordName;
  Info.TypeIdx := UInt32(ARecordNameOff);
  Info.Kind    := skRecord;
  Info.Members := List;
  Info.Size    := RecordSize;
  FClassByName[LowerCase(ARecordName)] := FClasses.Count;
  FClasses.Add(Info);
end;

procedure TRsmStructDiscoverer.Run(ABuf: PByte; ASz: NativeInt);
// Walk the entire RSM byte-by-byte and parse every class or record
// whose presence is signalled by one of two distinctive markers:
//
//   * Class trailer pattern (Win32):
//       <NL> <name> 04 00 00 00 07 <NL> <name> 58 00 00 00
//   * Class trailer pattern (Win64):
//       <NL> <name> 08 00 00 00 00 00 00 00 07 <NL> <name>
//                                            C8 00 00 00 00 00 00 00
//     The constant DWORDs are upgraded to QWORDs on x64. The
//     duplicated length-prefixed name with a $07 tag between is
//     the stable part across both platforms.
//
//   * Record sentinel: $0E <NL> <name>, or $16 <NL> <name> for a record
//     that declares the operators Initialize / Finalize.
//     The byte is the type kind of the record's type information
//     (tkRecord / tkMRecord) and precedes every record name in the type
//     stream; a class has the kind $07 and is found by its trailer.
//
// Each detected struct is parsed by its field walker (backward window
// for classes, the field table of the type information for records). Duplicate names that happen
// to match more than once (e.g. the same class name copied into
// multiple sub-streams) are filtered by checking the existing
// class index before re-adding.
var
  P    : NativeInt;
  L    : Byte;
  Name : String;
  // Sorted positions of every class-trailer marker ($07-tagged) in the
  // buffer, precomputed once so FindClassTrailerWithin can fast-reject a
  // candidate whose window holds no trailer at all (see §6.31). Without
  // the 'T'-prefix name crutch the per-position name gate admits ~7x more
  // candidates; this index keeps the (rare) trailer markers the only
  // thing the expensive forward-scan ever runs against.
  TrailerStarts: array of NativeInt;
  TrailerCount : Integer;
  // Sorted positions of the length byte of every class name LONGER than
  // ShortNameMax that can pass one of the class checks of the main loop
  // (see CollectLongClassCandidates). The main loop tests a long name
  // only at these positions and behind a record sentinel.
  LongCands    : array of NativeInt;
  LongCount    : Integer;
  LongIdx      : Integer;
  // The classes listed so far, by name and declaring unit.
  ClassOfUnitSeen: IKeyValue<String, Boolean>;
const
  // Names up to this length are probed at every byte position, as before
  // the length limit was lifted to 254. Longer names (generic
  // instantiations, nested and anonymous types) go through LongCands:
  // probing them per position costs four far reads for ~84 % of all byte
  // positions and doubled the phase on TFW.
  ShortNameMax = 40;

  // Compare two length-prefixed names without materializing
  // either into a String. ASecondStart points at the second
  // name's length byte; AFirstNameStart points at the first
  // name's character bytes (i.e. the byte AFTER its length
  // prefix). Used in the hot path so we never allocate the
  // first-name String before the class/record trailer matches.
  function SecondNameMatchesBytes(ASecondStart, AFirstNameStart: NativeInt;
    ANL: Byte): Boolean;
  var
    K: Integer;
  begin
    Result := False;
    if ByteAt(ASecondStart) <> ANL then Exit;
    for K := 0 to Integer(ANL) - 1 do
      if ByteAt(ASecondStart + 1 + K) <> ByteAt(AFirstNameStart + K) then Exit;
    Result := True;
  end;

  // Cheap "could this length-prefixed run be a class / record name"
  // pre-filter, without allocation. The earlier version hard-required a
  // 'T' first byte ("which every class / record name we care about starts
  // with"), which silently dropped every non-T class -- e.g. the
  // 'C'-prefixed CJwksValidator / CTestJwksValidator family, whose fields
  // then never resolved in evaluate (§6.31). Retiring that 'T' crutch is
  // the first step of removing the reader's convention-based filters.
  //
  // The naive fix -- widening the first byte to all letters -- is wrong:
  // the 'T' gate was load-bearing for PERFORMANCE, not just a naming
  // assumption. It kept the (per-byte-position) printable-name scan rare;
  // widening the first byte to A-Z alone blew DiscoverAndParseAllStructs
  // from ~14 s to ~96 s on TFW (any-letter ~105 s), tripping the §-perf
  // budget. So instead of gating on the NAME's first byte we gate on a
  // cheap STRUCTURAL anchor that a real def must carry near the name:
  //   * the class trailer marker $07 (Win32 NameEnd+4 / Win64 NameEnd+8),
  //   * the method-bearing-class header (three high zero bytes at
  //     NameEnd+2..4), or
  //   * the record sentinel ($0E, $16) immediately before the length byte.
  // Each anchor is ~1/256-rare, so the printable scan still runs seldom,
  // yet the gate is fully name-convention-free (any prefix, any case).
  // The caller re-validates each anchor precisely (exact trailer +
  // duplicate name / FindClassTrailerWithin / record sentinel), and the
  // String allocation still waits until that exact match -- so this
  // necessary-but-not-sufficient pre-gate cannot admit false defs, only
  // (rarely) waste a printable scan.
  function IsRecordSentinel(AB: Byte): Boolean; inline;
  begin
    Result := (AB = TRsmTag.RECORD_SENTINEL) or (AB = TRsmTag.MANAGED_RECORD_SENTINEL);
  end;

  function IsClassNameCandidate(AOff: NativeInt; AL: Byte): Boolean;
  var
    I       : Integer;
    NameEnd : NativeInt;
  begin
    Result := False;
    if (AL < 2) or (AOff + 1 + AL > FSz) then Exit;
    NameEnd := AOff + 1 + AL;
    if not (
      ((NameEnd + 4 < FSz) and (ByteAt(NameEnd + 4) = $07)) or
      ((NameEnd + 8 < FSz) and (ByteAt(NameEnd + 8) = $07)) or
      ((NameEnd + 4 < FSz) and (ByteAt(NameEnd + 2) = 0) and
       (ByteAt(NameEnd + 3) = 0) and (ByteAt(NameEnd + 4) = 0)) or
      ((AOff > 0) and IsRecordSentinel(ByteAt(AOff - 1)))
    ) then Exit;
    for I := 0 to AL - 1 do
      if not IsStructNameChar(ByteAt(AOff + 1 + I)) then Exit;
    Result := True;
  end;

  // Index of the first precomputed trailer marker at or after AOff
  // (lower bound). O(log N). Lets FindClassTrailerWithin visit only the
  // (sparse) class-trailer markers in a candidate's window instead of
  // byte-scanning it -- the key to keeping the §6.31 convention-free
  // name gate cheap.
  function LowerBoundTrailer(AOff: NativeInt): Integer;
  var
    Lo, Hi, Mid: Integer;
  begin
    Lo := 0;
    Hi := TrailerCount;
    while Lo < Hi do
    begin
      Mid := (Lo + Hi) shr 1;
      if TrailerStarts[Mid] < AOff then Lo := Mid + 1 else Hi := Mid;
    end;
    Result := Lo;
  end;

  // Locate the class trailer marker `04 00 00 00 07 <L> <name>`
  // (Win32) or `08 00 00 00 00 00 00 00 07 <L> <name>` (Win64)
  // anywhere in the next AWindow bytes after the first occurrence
  // of the class name. The tight checks above (trailer immediately
  // at NameEnd+4 / NameEnd+8) cover classes with no methods; this
  // forward-scan fallback covers classes that declare methods,
  // where the RSM emits each method record between the first
  // class-name and the trailer pattern, pushing the trailer past
  // the tight-check offsets. The exact 4/8-byte zero prefix, the
  // $07 type tag, and an exactly-matching duplicate name keep the
  // false-positive rate negligible.
  // Is there a CLOSER class-def of the same name in (ANameEnd, ALimit)?
  // §6.16: a class name recurs many times in the stream, and an
  // earlier/spurious occurrence that also passes the method-header gate
  // must NOT reach forward and steal the real (closest-preceding) def's
  // trailer. So if a nearer same-name def-shaped occurrence sits between
  // this candidate and the matching trailer, defer to it. Bounded by the
  // matched trailer, so it only runs for genuine matches (rare).
  function CloserSameNameDef(ANameEnd, ALimit, ANameStart: NativeInt;
    ANL: Byte): Boolean;
  var
    Q, QEnd: NativeInt;
  begin
    Result := False;
    Q := ANameEnd;
    while Q < ALimit do
    begin
      if SecondNameMatchesBytes(Q, ANameStart, ANL) then
      begin
        QEnd := Q + 1 + Integer(ANL);
        if (QEnd + 8 < FSz) and
           ( // 4-zero method-block header
             DwordAtEquals(QEnd + 1, 0, 0, 0, 0) or
             // Win32 tight trailer  04 00 00 00 07
             (DwordAtEquals(QEnd, $04, 0, 0, 0) and (ByteAt(QEnd + 4) = $07)) or
             // Win64 tight trailer  08 00 00 00 00 00 00 00 07
             (DwordAtEquals(QEnd, $08, 0, 0, 0) and
              DwordAtEquals(QEnd + 4, 0, 0, 0, 0) and (ByteAt(QEnd + 8) = $07)) ) then
          Exit(True);
      end;
      Inc(Q);
    end;
  end;

  // ATypeInfoNameOff is the length byte of the duplicate name of the
  // matched trailer, APointerSize the first byte of its marker.
  function FindClassTrailerWithin(ANameEnd: NativeInt; AWindow: NativeInt;
    ANameStart: NativeInt; ANL: Byte; out ATypeInfoNameOff: NativeInt;
    out APointerSize: Integer): Boolean;
  var
    Stop, M: NativeInt;
    Idx    : Integer;
  begin
    Result := False;
    ATypeInfoNameOff := 0;
    APointerSize := 0;
    Stop := ANameEnd + AWindow;
    if Stop > FSz - 5 - Integer(ANL) then
      Stop := FSz - 5 - Integer(ANL);
    // §6.31: visit only the precomputed class-trailer markers inside the
    // window (sparse -- ~one per class), not every byte. This is what
    // keeps the now-convention-free name gate affordable: the old
    // per-byte 16 KB forward scan ran for every method-class candidate
    // the gate admitted, and dropping the 'T' crutch multiplied those
    // ~7x. The marker bytes were validated by the build pass, so here we
    // only re-check the duplicate name; the closest matching trailer
    // wins, deferring to a nearer same-name def per §6.16.
    Idx := LowerBoundTrailer(ANameEnd);
    while (Idx < TrailerCount) and (TrailerStarts[Idx] < Stop) do
    begin
      M := TrailerStarts[Idx];
      // Win32 marker ($04...$07): duplicate name at M+5.
      if (ByteAt(M) = $04) and SecondNameMatchesBytes(M + 5, ANameStart, ANL) then
      begin
        Result := not CloserSameNameDef(ANameEnd, M, ANameStart, ANL);
        ATypeInfoNameOff := M + 5;
        APointerSize := 4;
        Exit;
      end;
      // Win64 marker ($08...$07): duplicate name at M+9.
      if (M + 9 + Integer(ANL) < FSz) and (ByteAt(M) = $08) and
         SecondNameMatchesBytes(M + 9, ANameStart, ANL) then
      begin
        Result := not CloserSameNameDef(ANameEnd, M, ANameStart, ANL);
        ATypeInfoNameOff := M + 9;
        APointerSize := 8;
        Exit;
      end;
      Inc(Idx);
    end;
  end;

  procedure AddLongCand(APos: NativeInt);
  begin
    if LongCount = Length(LongCands) then
      SetLength(LongCands, Length(LongCands) * 2);
    LongCands[LongCount] := APos;
    Inc(LongCount);
  end;

  // Collects every position at which a class name longer than
  // ShortNameMax can satisfy one of the three class checks of the main
  // loop. All three need a $07 tag followed by the duplicate name:
  //   * tight Win32 / Win64: the $07 sits 4 / 8 bytes behind the name, so
  //     the name starts at a fixed distance before the tag;
  //   * method-bearing class: FindClassTrailerWithin only ever matches a
  //     precomputed trailer marker within 16 KB behind the name, so every
  //     occurrence of the name in the 16 KB before a marker is collected.
  // The result is a superset of the positions the checks accept; the
  // main loop still runs the unchanged checks on each of them.
  procedure CollectLongClassCandidates;
  const
    MethodWindow = 16384; // must match the FindClassTrailerWithin call
  var
    Cand   : NativeInt;
    DupOff : NativeInt;
    I, W   : Integer;
    M      : NativeInt;
    NL     : Byte;
    Q      : NativeInt;
    QEnd   : NativeInt;
    Rel    : PtrInt;
    X      : NativeInt;
  begin
    LongCount := 0;
    SetLength(LongCands, 1024);
    // Tight forms: one direct probe per $07 byte and distance.
    X := 0;
    while X + 2 < FSz do
    begin
      Rel := ByteScanIndex(mormot.core.base.PByteArray(FBuf + X), FSz - X - 2, $07);
      if Rel < 0 then Break;
      Inc(X, Rel);
      NL := ByteAt(X + 1);
      if (NL > ShortNameMax) and (NL <= 254) and (X + 2 + NL <= FSz) then
        for I := 0 to 1 do
        begin
          Cand := X - 4 * (I + 1) - NL - 1;
          if (Cand >= 1) and (ByteAt(Cand) = NL) and
             SecondNameMatchesBytes(X + 1, Cand + 1, NL) then
            AddLongCand(Cand);
        end;
      Inc(X);
    end;
    // Method-bearing form: names in the window before each marker.
    for W := 0 to TrailerCount - 1 do
    begin
      M := TrailerStarts[W];
      if ByteAt(M) = $04 then DupOff := M + 5 else DupOff := M + 9;
      if DupOff + 1 >= FSz then Continue;
      NL := ByteAt(DupOff);
      if (NL <= ShortNameMax) or (NL > 254) or (DupOff + 1 + NL > FSz) then Continue;
      QEnd := M - 1 - NL;            // last start whose name ends at M
      Q := QEnd - MethodWindow;
      if Q < 1 then Q := 1;
      while Q <= QEnd do
      begin
        Rel := ByteScanIndex(mormot.core.base.PByteArray(FBuf + Q), QEnd - Q + 1, NL);
        if Rel < 0 then Break;
        Inc(Q, Rel);
        if SecondNameMatchesBytes(DupOff, Q + 1, NL) then
          AddLongCand(Q);
        Inc(Q);
      end;
    end;
    if LongCount > 1 then
      QuickSortPtrInt(PPtrIntArray(@LongCands[0]), 0, LongCount - 1);
  end;

begin
  FBuf := ABuf;
  FSz  := ASz;
  if (ABuf = nil) or (ASz < 8) then Exit;
  // Earlier the hot loop allocated a TBytes + String for every
  // byte position where a length-prefixed run of printable chars
  // existed -- tens of millions of allocations on TFW after the
  // identifier charset was widened to accept '.', '$' and friends.
  // We now do a byte-only quick-reject ("is this a valid identifier
  // candidate", IsClassNameCandidate) plus the class/record trailer
  // pattern up front, and only allocate the actual name String once we
  // know the entry is interesting enough to be passed into ScanFields*.
  // This cuts the phase from hundreds of seconds to a few seconds on
  // TFW-sized binaries.
  //
  // First, precompute TrailerStarts: the sorted positions of every
  // class-trailer marker ($04 $00 $00 $00 $07 on Win32, or the 8-zero
  // $08 ... $07 form on Win64). This single O(N) pass (mostly one byte
  // read per position -- $04 / $08 short-circuit) lets HasTrailerInRange
  // fast-reject the method-class candidates that the convention-free name
  // gate now admits (§6.31) without each paying the 16 KB forward scan.
  // The pass jumps from $07 tag to $07 tag (ByteScanIndex) and checks
  // the bytes before each one, so the positions come out sorted:
  //   Win32 trailer  04 00 00 00 07            marker = tag - 4
  //   Win64 trailer  08 00 00 00 00 00 00 00 07  marker = tag - 8
  // No tag can match both: the Win32 form needs $04 at tag - 4, the
  // Win64 form $00.
  TrailerCount := 0;
  SetLength(TrailerStarts, 1024);
  P := 4;
  while P < FSz do
  begin
    var TagRel: PtrInt := ByteScanIndex(mormot.core.base.PByteArray(FBuf + P), FSz - P, $07);
    if TagRel < 0 then Break;
    Inc(P, TagRel);
    var Marker: NativeInt := -1;
    if DwordAtEquals(P - 4, $04, $00, $00, $00) then
      Marker := P - 4
    else if (P >= 8) and DwordAtEquals(P - 4, $00, $00, $00, $00) and
            DwordAtEquals(P - 8, $08, $00, $00, $00) then
      Marker := P - 8;
    // Same upper bound as the former per-position loop (P + 9 < FSz).
    if (Marker >= 0) and (Marker + 9 < FSz) then
    begin
      if TrailerCount = Length(TrailerStarts) then
        SetLength(TrailerStarts, Length(TrailerStarts) * 2);
      TrailerStarts[TrailerCount] := Marker;
      Inc(TrailerCount);
    end;
    Inc(P);
  end;
  CollectLongClassCandidates;

  ClassOfUnitSeen := Collections.NewPlainKeyValue<String, Boolean>;
  LongIdx := 0;
  P := 1;
  while P + 24 < FSz do
  begin
    L := ByteAt(P);
    if L > ShortNameMax then
    begin
      // Long name: only behind a record sentinel or at a collected class
      // position. Everything else cannot pass a check below.
      while (LongIdx < LongCount) and (LongCands[LongIdx] < P) do
        Inc(LongIdx);
      if (L > 254) or
         ((not IsRecordSentinel(ByteAt(P - 1))) and
          ((LongIdx >= LongCount) or (LongCands[LongIdx] <> P))) then
      begin
        Inc(P);
        Continue;
      end;
    end;
    if (L >= 2) and IsClassNameCandidate(P, L) then
    begin
      var NameStart: NativeInt := P + 1;
      var NameEnd  : NativeInt := P + 1 + L;
      var IsClass  : Boolean := False;
      // Where the name of the class's type information stands, and the
      // pointer size of the program: the unit of the class follows from
      // them (ClassUnitName).
      var TypeInfoNameOff: NativeInt := 0;
      var PointerSize    : Integer := 0;
      // Win32: $07 at NameEnd + 4, duplicate name at +5.
      if (NameEnd + 5 + L < FSz) and (ByteAt(NameEnd + 4) = $07) and
         SecondNameMatchesBytes(NameEnd + 5, NameStart, L) then
      begin
        IsClass := True;
        TypeInfoNameOff := NameEnd + 5;
        PointerSize := 4;
      end
      // Win64: $07 at NameEnd + 8, duplicate name at +9.
      else if (NameEnd + 9 + L < FSz) and (ByteAt(NameEnd + 8) = $07) and
              SecondNameMatchesBytes(NameEnd + 9, NameStart, L) then
      begin
        IsClass := True;
        TypeInfoNameOff := NameEnd + 9;
        PointerSize := 8;
      end
      // Classes that declare methods: the RSM emits a method record
      // (procedure name + signature, etc.) for each method between
      // the first class-name and the trailer marker, so the trailer
      // no longer sits at NameEnd+4 / NameEnd+8.
      //
      // Filter trigger before scanning: a class-def with methods
      // always starts with a small DWORD at NameEnd whose **three
      // high bytes are zero** (the method-records header size /
      // count -- the low byte at +1 carries the actual value and
      // varies by build). The *type-record* region's same name
      // has non-zero garbage at NameEnd+1..+4, so checking just
      // the high three bytes (+2..+4) cleanly separates the two.
      // Earlier the filter also required +1 = 0; that incidentally
      // held on the C:\MSE\TFW corpus we calibrated against but
      // breaks on builds whose TFormAd-class method blocks emit a
      // non-zero count (the live C:\MSE-26.04-Mongo build emits
      // 0x1D at +1, breaking class discovery for every method-
      // bearing class). The comment had said "three high bytes
      // zero" all along -- the code was tighter than its intent.
      else if (NameEnd + 4 < FSz) and
              (ByteAt(NameEnd + 2) = 0) and
              (ByteAt(NameEnd + 3) = 0) and
              (ByteAt(NameEnd + 4) = 0) and
              // 16 KB window. Method-heavy classes put their trailer one
              // method record per declared method past the class-def
              // name: TStrings ~5.6 KB, RTL classes like TStream/TWriter
              // and large VCL forms (TFW's TFormAd ~12.6 KB) need more
              // than the original 8 KB. Correctness at this width does
              // NOT rely on the window being tight -- FindClassTrailerWithin
              // defers to a closer same-name class-def (see §6.16), so a
              // far/spurious same-name occurrence can no longer reach and
              // steal the real class-def's trailer. 16 KB is the
              // perf/coverage balance: it discovers the large classes
              // while keeping DiscoverAndParseAllStructs well inside its
              // budget (~16 s vs 45 s; 64 KB blew it at ~54 s).
              FindClassTrailerWithin(NameEnd, 16384, NameStart, L, TypeInfoNameOff, PointerSize) then
        IsClass := True;

      if IsClass and ReadStructName(P, Name) then
      begin
        // A class is one type by its name and the unit that declares it:
        // two units can each declare a class of one name (an interposer
        // class, a helper class in an implementation section), and two
        // generic classes of one name have instances of one name. Every
        // unit that uses an instance of a generic class lists it again,
        // with the unit of the generic class -- those stay one struct.
        // The first class of a name is the one FClassByName gives for it.
        // Bytes that only look like a class trailer -- a short name twice
        // with a $07 in between, in a table of the program's data -- have
        // no unit name behind them and are no class.
        //
        // Non-generic closure frame classes (...$ActRec without type arguments)
        // are distinct per declaring routine even when two routines share a
        // closure name (e.g. implementation-only overloads both producing
        // UefOverload[0]$ActRec, or same-named routines in different units).
        // Generic closure instances (@TList`1.Pack[1]$ActRec<Args>) carry the
        // same concrete layout across instantiating units and stay singletons.
        var UnitName : String := ClassUnitName(TypeInfoNameOff, PointerSize);
        var UnitKey  : String := LowerCase(Name) + #0 + LowerCase(UnitName);
        var TakesName: Boolean := (FindClassIdxByName(Name) < 0) or
          (RsmIsClosureClassName(Name) and (Pos('<', Name) = 0));
        if (UnitName <> '') and (TakesName or not ClassOfUnitSeen.ContainsKey(UnitKey)) then
        begin
          ClassOfUnitSeen[UnitKey] := True;
          // Cap the backward field-scan at the previous class's
          // anchor position so a tightly-packed sibling (e.g.
          // TDerived immediately followed by TDeepDerived) cannot
          // leak its own fields into this class's member list.
          // FClasses is filled in source-declaration order, so the
          // last-added entry is the closest preceding class in the
          // byte stream.
          var PrevAnchor: NativeInt := 0;
          if FClasses.Count > 0 then
            PrevAnchor := NativeInt(FClasses[FClasses.Count - 1].TypeIdx);
          ScanFieldsBackwardFromClassName(P, skClass, Name, UnitName, TakesName, PrevAnchor);
        end;
      end
      else if (P > 0) and IsRecordSentinel(ByteAt(P - 1)) then
      begin
        // Record probe: $0E / $16 sentinel right before the name.
        if ReadStructName(P, Name) and (FindClassIdxByName(Name) < 0) then
          ScanFieldsForwardFromRecordName(P, Name);
      end;
    end;
    Inc(P);
  end;
end;

end.
