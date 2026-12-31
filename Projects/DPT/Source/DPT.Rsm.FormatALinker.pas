// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.FormatALinker;

// Walks the RSM byte buffer for the $2A entries of the type registry and
// joins each registered name against the structs discovered so far: the
// type-id-to-class index of the whole file, the id of a type by its
// name, and a struct for each interface, which nothing else lists.
//
// The fields of a struct, their types and their sizes are not read here
// any more: they come from the type definition of the struct
// (TRsmReader.ResolveDeclaredMembers). The pass over the $2C field
// records that once typed the members is gone with its last reader.
//
// Outputs (mutated in place):
//   - ARsmTypeIdToClassIdx : 2-byte RSM type id -> Classes index.
//   - ATypeIdByName        : lowercased type name -> 2-byte RSM id.
//   - AClasses             : an skInterface struct is appended for each
//                            interface of the registry.

interface

uses
  System.SysUtils,

  mormot.core.base,
  mormot.core.collections,

  DPT.Rsm.Model;

type

  /// <summary>
  ///   Walks the RSM byte stream for the entries of the type registry
  ///   ($2A) and joins the names against the already-discovered
  ///   <c>Classes</c>. Stateless across runs apart from the (buf, sz)
  ///   cached at the start of each <see cref="Run"/>.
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
    function  ByteAt(AOffset: NativeInt): Byte; inline;
    function  ReadIdentifier(AOffset: NativeInt; out AName: String): Boolean; inline;
    function  RawIdKey(const ARaw: TRawId): UInt32; inline;
    function  FindClassIdxByName(const AName: String): Integer;
    procedure ScanTypeRegistry;
  public
    constructor Create(
      AClasses             : IList<TRsmClassInfo>;
      AClassByName         : IKeyValue<String, Integer>;
      ARsmTypeIdToClassIdx : IKeyValue<UInt32, Integer>;
      ATypeIdByName        : IKeyValue<String, UInt32>);

    /// <summary>
    ///   Runs the scan of the type registry over the supplied buffer.
    ///   Caller is responsible for clearing the output containers
    ///   beforehand if needed (typically already done by the reader's
    ///   <c>RunPostProcess</c> at the start of every load).
    /// </summary>
    procedure Run(ABuf: PByte; ASz: NativeInt);
  end;

implementation

uses
  DPT.Identifiers,
  DPT.Rsm.BufferIO;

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

function TRsmFormatALinker.ReadIdentifier(AOffset: NativeInt;
  out AName: String): Boolean;
begin
  Result := RsmReadIdentifier(FBuf, FSz, AOffset, AName);
end;

function TRsmFormatALinker.RawIdKey(const ARaw: TRawId): UInt32;
begin
  Result := UInt32(ARaw.Lo) or (UInt32(ARaw.Hi) shl 8);
end;

function TRsmFormatALinker.FindClassIdxByName(const AName: String): Integer;
begin
  if not FClassByName.TryGetValue(IdentifierKey(AName), Result) then
    Result := -1;
end;

procedure TRsmFormatALinker.ScanTypeRegistry;
var
  P, NL  : Integer;
  Skip   : PtrInt;
  Name   : String;
  Id     : TRawId;
  ClsIdx : Integer;
  // Interface ($2A I<Upper>) names collected during the walk and
  // materialized as skInterface structs after it. The entries are
  // APPENDED, so every pre-existing FClasses index stays valid.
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
  // convention) are rejected via a single byte peek before we ever
  // build a String; everything else is incidental $2A noise.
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
       // 'T' (class/record), 'P' (pointer alias), or the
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
        FRsmTypeIdToClassIdx[RawIdKey(Id)] := ClsIdx;
      // Also record the (name, typeId) pair regardless of whether
      // the name matches a class in FClasses.
      FTypeIdByName[IdentifierKey(Name)] := RawIdKey(Id);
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
  // gets a non-nil empty Members list (consumers read Members.Count
  // unconditionally). The FClasses entry is APPENDED, so every
  // pre-existing index stays valid. The registry id map is filled only
  // when the id is free,
  // so an interface never clobbers a real class/record (in practice
  // ids are unique, but the guard makes that explicit).
  for var K := 0 to IfaceCount - 1 do
  begin
    if FClassByName.TryGetValue(IdentifierKey(IfaceNames[K]), Dummy) then
      Continue; // already discovered or an earlier duplicate in this list
    IInfo := Default(TRsmClassInfo);
    IInfo.Name       := IfaceNames[K];
    IInfo.TypeIdx    := IfaceIdKeys[K];
    IInfo.Kind       := skInterface;
    IInfo.Members    := Collections.NewPlainList<TRsmClassMember>;
    IInfo.Properties := nil;
    IInfo.ParentName := '';
    FClasses.Add(IInfo);
    NewIdx := FClasses.Count - 1;
    FClassByName[IdentifierKey(IfaceNames[K])] := NewIdx;
    if not FRsmTypeIdToClassIdx.ContainsKey(IfaceIdKeys[K]) then
      FRsmTypeIdToClassIdx[IfaceIdKeys[K]] := NewIdx;
  end;
end;

procedure TRsmFormatALinker.Run(ABuf: PByte; ASz: NativeInt);
begin
  FBuf := ABuf;
  FSz  := ASz;
  if (FBuf = nil) or (FSz < 8) then Exit;
  ScanTypeRegistry;
end;

end.
