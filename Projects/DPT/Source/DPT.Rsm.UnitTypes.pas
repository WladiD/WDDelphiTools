// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.UnitTypes;

// The types of each unit under the number the unit itself gives them
// (DPT.Rsm.Format.md, "Type index" and "Enumeration definition").
//
// A unit numbers its types on its own: 1..N are its type imports, the
// types it declares follow. Every record of the unit that names a type --
// a parameter, a field, a constant, a type-registry entry -- carries that
// number, and the same number means another type in the next unit. The
// scanner hands three kinds of records to this class, each with the unit
// it stands in:
//
//   * type-registry entries ($2A): number -> name and link token,
//   * ordinal constants ($25) of a type the unit declares,
//   * enumeration definitions ($43): number -> value range and size.
//
// Seal sorts them by unit and number and keeps only the enumeration
// definitions the constants confirm. The records are kept by their stream
// position; names are read from the buffer on demand.
//
// Behind Seal the table also takes, per unit, the positions of the unit's
// type definitions in the order of the type numbers (SetTypeDefs; found by
// DPT.Rsm.TypeDefs): number -> definition.

interface

uses

  System.SysUtils;

type

  /// <summary>
  ///   One type-registry entry ($2A) of a unit.
  /// </summary>
  TRsmUnitTypeEntry = record
    SourceFileIdx: Integer;
    /// The type's number in the unit.
    Number       : UInt32;
    /// Link token under which other units import the type; only
    /// meaningful when HasToken.
    Token        : UInt32;
    /// Stream offset of the $2A tag.
    RecordPos    : UInt32;
    /// Form byte: $80 link token; $40 (Win64 files only), $20, $10 and
    /// $08 see Format.md.
    Form         : Byte;
    /// Flags byte; not 0 for an entry that stands inside another type.
    Flags        : Byte;
    HasToken     : Boolean;
    /// The entry of an instance of a generic type (third head byte $08).
    /// Its name is the unit of the generic type in braces and the generic
    /// type with its arguments: {Unit}Name&lt;Arguments&gt;.
    IsInstance   : Boolean;
  end;

  /// <summary>
  ///   One ordinal constant ($25) whose type is declared by the unit the
  ///   constant stands in.
  /// </summary>
  TRsmUnitOrdConst = record
    SourceFileIdx: Integer;
    Number       : UInt32;
    /// Stream offset of the $25 tag.
    RecordPos    : UInt32;
    Value        : Int64;
  end;

  /// <summary>
  ///   One enumeration definition ($43).
  /// </summary>
  TRsmUnitEnumDef = record
    SourceFileIdx: Integer;
    Number       : UInt32;
    /// Stream offset of the $43 tag.
    RecordPos    : UInt32;
    /// Number of the type the enumeration is nested in, 0 for none.
    OwnerNumber  : UInt32;
    MinValue     : Int64;
    MaxValue     : Int64;
    /// Storage size in bytes: 1, 2 or 4.
    Size         : Byte;
    /// Declared under {$SCOPEDENUMS ON}.
    Scoped       : Boolean;
  end;

  /// <summary>
  ///   Called by TRsmUnitTypes.ForEachEnumConst for one element.
  /// </summary>
  TRsmUnitEnumConstProc = reference to procedure(const ADef: TRsmUnitEnumDef; AValue: Int64;
    ARecordPos: NativeUInt);

  TRsmUnitTypes = class
  private
    FBuf       : PByte;
    FSz        : NativeInt;
    FConstCount: Integer;
    FConsts    : TArray<TRsmUnitOrdConst>;
    FConstStart: TArray<Integer>;
    FDefCounts : TArray<Integer>;
    FDefFirst  : TArray<UInt32>;
    FDefPos    : TArray<UInt32>;
    FDefStart  : TArray<Integer>;
    FDefTotal  : Integer;
    FEnumCount : Integer;
    FEnums     : TArray<TRsmUnitEnumDef>;
    FEnumStart : TArray<Integer>;
    FSealed    : Boolean;
    FTokenOrder: TArray<Integer>;
    FTokenStart: TArray<Integer>;
    FTypeCount : Integer;
    FTypes     : TArray<TRsmUnitTypeEntry>;
    FTypeStart : TArray<Integer>;
    FUnitCount : Integer;
    function  ConstLess(const ALeft, ARight: TRsmUnitOrdConst): Boolean; inline;
    function  EnumLess(const ALeft, ARight: TRsmUnitEnumDef): Boolean; inline;
    function  FirstConst(ASourceFileIdx: Integer; ANumber: UInt32; out AEnd: Integer): Integer;
    function  HasConstWithValue(ASourceFileIdx: Integer; ANumber: UInt32; AValue: Int64): Boolean;
    procedure SortConsts(ALow, AHigh: Integer);
    procedure SortEnums(ALow, AHigh: Integer);
    procedure SortTokenOrder(ALow, AHigh: Integer);
    procedure SortTypes(ALow, AHigh: Integer);
    function  TokenLess(ALeft, ARight: Integer): Boolean; inline;
    function  TypeLess(const ALeft, ARight: TRsmUnitTypeEntry): Boolean; inline;
  public
    procedure AddEnumDef(const ADef: TRsmUnitEnumDef);
    procedure AddOrdConst(ASourceFileIdx: Integer; ANumber: UInt32; AValue: Int64; ARecordPos: NativeInt);
    procedure AddType(const AEntry: TRsmUnitTypeEntry);
    procedure Clear;
    function  FindEnumDef(ASourceFileIdx: Integer; ANumber: UInt32; out ADef: TRsmUnitEnumDef): Boolean;
    function  FindOrdConst(ASourceFileIdx: Integer; ANumber: UInt32; AValue: Int64;
      out ARecordPos: NativeUInt): Boolean;
    function  FindType(ASourceFileIdx: Integer; ANumber: UInt32; out AEntry: TRsmUnitTypeEntry): Boolean;
    function  FindTypeDef(ASourceFileIdx: Integer; ANumber: UInt32; out ARecordPos: NativeUInt): Boolean;
    function  FindTypeEntries(ASourceFileIdx: Integer; ANumber: UInt32; out AFirst, AEnd: Integer): Boolean;
    function  FindTypeByName(ASourceFileIdx: Integer; const AName: String;
      out AEntry: TRsmUnitTypeEntry): Boolean;
    function  FindTypeByToken(ASourceFileIdx: Integer; AToken: UInt32; const APreferredName: String;
      out AEntry: TRsmUnitTypeEntry): Boolean;
    procedure ForEachEnumConst(ASourceFileIdx: Integer; const AProc: TRsmUnitEnumConstProc);
    function  IsInternalName(ARecordPos: NativeUInt): Boolean;
    function  NameAt(ARecordPos: NativeUInt): String;
    procedure Seal(ABuf: PByte; ASz: NativeInt; AUnitCount: Integer);
    procedure SetTypeDefs(ASourceFileIdx: Integer; AFirstNumber: UInt32; const APositions: TArray<UInt32>);
    function  TypeAt(AIndex: Integer): TRsmUnitTypeEntry;
    function  TypeDefCount(ASourceFileIdx: Integer): Integer;
    function  TypeDefFirstNumber(ASourceFileIdx: Integer): UInt32;
    function  TypeRange(ASourceFileIdx: Integer; out AFirst, AEnd: Integer): Boolean;
    property ConstCount: Integer read FConstCount;
    property EnumCount: Integer read FEnumCount;
    property TypeCount: Integer read FTypeCount;
    /// Number of type definitions over all units.
    property TypeDefTotal: Integer read FDefTotal;
  end;

implementation

{ TRsmUnitTypes }

procedure TRsmUnitTypes.Clear;
begin
  FBuf := nil;
  FSz := 0;
  FTypes := nil;
  FTypeCount := 0;
  FTypeStart := nil;
  FTokenOrder := nil;
  FTokenStart := nil;
  FConsts := nil;
  FConstCount := 0;
  FConstStart := nil;
  FEnums := nil;
  FEnumCount := 0;
  FEnumStart := nil;
  FDefCounts := nil;
  FDefFirst := nil;
  FDefPos := nil;
  FDefStart := nil;
  FDefTotal := 0;
  FUnitCount := 0;
  FSealed := False;
end;

procedure TRsmUnitTypes.AddType(const AEntry: TRsmUnitTypeEntry);
begin
  if FSealed or (AEntry.SourceFileIdx < 0) then Exit;
  if FTypeCount = Length(FTypes) then
    SetLength(FTypes, FTypeCount * 2 + 1024);
  FTypes[FTypeCount] := AEntry;
  Inc(FTypeCount);
end;

procedure TRsmUnitTypes.AddOrdConst(ASourceFileIdx: Integer; ANumber: UInt32; AValue: Int64;
  ARecordPos: NativeInt);
begin
  if FSealed or (ASourceFileIdx < 0) then Exit;
  if FConstCount = Length(FConsts) then
    SetLength(FConsts, FConstCount * 2 + 1024);
  FConsts[FConstCount].SourceFileIdx := ASourceFileIdx;
  FConsts[FConstCount].Number := ANumber;
  FConsts[FConstCount].Value := AValue;
  FConsts[FConstCount].RecordPos := UInt32(ARecordPos);
  Inc(FConstCount);
end;

procedure TRsmUnitTypes.AddEnumDef(const ADef: TRsmUnitEnumDef);
begin
  if FSealed or (ADef.SourceFileIdx < 0) then Exit;
  if FEnumCount = Length(FEnums) then
    SetLength(FEnums, FEnumCount * 2 + 256);
  FEnums[FEnumCount] := ADef;
  Inc(FEnumCount);
end;

function TRsmUnitTypes.TypeLess(const ALeft, ARight: TRsmUnitTypeEntry): Boolean;
begin
  if ALeft.SourceFileIdx <> ARight.SourceFileIdx then
    Exit(ALeft.SourceFileIdx < ARight.SourceFileIdx);
  if ALeft.Number <> ARight.Number then
    Exit(ALeft.Number < ARight.Number);
  Result := ALeft.RecordPos < ARight.RecordPos;
end;

function TRsmUnitTypes.ConstLess(const ALeft, ARight: TRsmUnitOrdConst): Boolean;
begin
  if ALeft.SourceFileIdx <> ARight.SourceFileIdx then
    Exit(ALeft.SourceFileIdx < ARight.SourceFileIdx);
  if ALeft.Number <> ARight.Number then
    Exit(ALeft.Number < ARight.Number);
  if ALeft.Value <> ARight.Value then
    Exit(ALeft.Value < ARight.Value);
  Result := ALeft.RecordPos < ARight.RecordPos;
end;

function TRsmUnitTypes.EnumLess(const ALeft, ARight: TRsmUnitEnumDef): Boolean;
begin
  if ALeft.SourceFileIdx <> ARight.SourceFileIdx then
    Exit(ALeft.SourceFileIdx < ARight.SourceFileIdx);
  if ALeft.Number <> ARight.Number then
    Exit(ALeft.Number < ARight.Number);
  Result := ALeft.RecordPos < ARight.RecordPos;
end;

function TRsmUnitTypes.TokenLess(ALeft, ARight: Integer): Boolean;
begin
  if FTypes[ALeft].SourceFileIdx <> FTypes[ARight].SourceFileIdx then
    Exit(FTypes[ALeft].SourceFileIdx < FTypes[ARight].SourceFileIdx);
  if FTypes[ALeft].Token <> FTypes[ARight].Token then
    Exit(FTypes[ALeft].Token < FTypes[ARight].Token);
  Result := FTypes[ALeft].RecordPos < FTypes[ARight].RecordPos;
end;

// The four sorts below are the same quicksort (middle pivot, recursion
// into the smaller half) over four element types. The records arrive in
// stream order, i.e. already grouped by unit, so the input is close to
// sorted and the middle pivot keeps the depth logarithmic.

procedure TRsmUnitTypes.SortTypes(ALow, AHigh: Integer);
var
  I, J : Integer;
  Pivot: TRsmUnitTypeEntry;
  Tmp  : TRsmUnitTypeEntry;
begin
  while ALow < AHigh do
  begin
    I := ALow;
    J := AHigh;
    Pivot := FTypes[ALow + (AHigh - ALow) shr 1];
    repeat
      while TypeLess(FTypes[I], Pivot) do Inc(I);
      while TypeLess(Pivot, FTypes[J]) do Dec(J);
      if I <= J then
      begin
        Tmp := FTypes[I];
        FTypes[I] := FTypes[J];
        FTypes[J] := Tmp;
        Inc(I);
        Dec(J);
      end;
    until I > J;
    if J - ALow < AHigh - I then
    begin
      SortTypes(ALow, J);
      ALow := I;
    end
    else
    begin
      SortTypes(I, AHigh);
      AHigh := J;
    end;
  end;
end;

procedure TRsmUnitTypes.SortConsts(ALow, AHigh: Integer);
var
  I, J : Integer;
  Pivot: TRsmUnitOrdConst;
  Tmp  : TRsmUnitOrdConst;
begin
  while ALow < AHigh do
  begin
    I := ALow;
    J := AHigh;
    Pivot := FConsts[ALow + (AHigh - ALow) shr 1];
    repeat
      while ConstLess(FConsts[I], Pivot) do Inc(I);
      while ConstLess(Pivot, FConsts[J]) do Dec(J);
      if I <= J then
      begin
        Tmp := FConsts[I];
        FConsts[I] := FConsts[J];
        FConsts[J] := Tmp;
        Inc(I);
        Dec(J);
      end;
    until I > J;
    if J - ALow < AHigh - I then
    begin
      SortConsts(ALow, J);
      ALow := I;
    end
    else
    begin
      SortConsts(I, AHigh);
      AHigh := J;
    end;
  end;
end;

procedure TRsmUnitTypes.SortEnums(ALow, AHigh: Integer);
var
  I, J : Integer;
  Pivot: TRsmUnitEnumDef;
  Tmp  : TRsmUnitEnumDef;
begin
  while ALow < AHigh do
  begin
    I := ALow;
    J := AHigh;
    Pivot := FEnums[ALow + (AHigh - ALow) shr 1];
    repeat
      while EnumLess(FEnums[I], Pivot) do Inc(I);
      while EnumLess(Pivot, FEnums[J]) do Dec(J);
      if I <= J then
      begin
        Tmp := FEnums[I];
        FEnums[I] := FEnums[J];
        FEnums[J] := Tmp;
        Inc(I);
        Dec(J);
      end;
    until I > J;
    if J - ALow < AHigh - I then
    begin
      SortEnums(ALow, J);
      ALow := I;
    end
    else
    begin
      SortEnums(I, AHigh);
      AHigh := J;
    end;
  end;
end;

procedure TRsmUnitTypes.SortTokenOrder(ALow, AHigh: Integer);
var
  I, J : Integer;
  Pivot: Integer;
  Tmp  : Integer;
begin
  while ALow < AHigh do
  begin
    I := ALow;
    J := AHigh;
    Pivot := FTokenOrder[ALow + (AHigh - ALow) shr 1];
    repeat
      while TokenLess(FTokenOrder[I], Pivot) do Inc(I);
      while TokenLess(Pivot, FTokenOrder[J]) do Dec(J);
      if I <= J then
      begin
        Tmp := FTokenOrder[I];
        FTokenOrder[I] := FTokenOrder[J];
        FTokenOrder[J] := Tmp;
        Inc(I);
        Dec(J);
      end;
    until I > J;
    if J - ALow < AHigh - I then
    begin
      SortTokenOrder(ALow, J);
      ALow := I;
    end
    else
    begin
      SortTokenOrder(I, AHigh);
      AHigh := J;
    end;
  end;
end;

/// <summary>
///   Ends the collection: sorts the three tables by unit and number, builds
///   the per-unit start indices and the token order, and drops every
///   enumeration definition the constants do not confirm. A definition is
///   kept when the unit has a constant of that type with the definition's
///   lowest value and one with its highest -- the first and the last
///   element. The $43 tag has no name behind it and no other anchor than
///   its field layout, so most candidates the scanner hands over are
///   coincidences; this check is what tells them apart. Of several
///   confirmed definitions for one type the first in the stream is kept.
/// </summary>
procedure TRsmUnitTypes.Seal(ABuf: PByte; ASz: NativeInt; AUnitCount: Integer);

  procedure BuildStarts(ACount: Integer; var AStarts: TArray<Integer>; const AUnitOf: TFunc<Integer, Integer>);
  var
    Idx : Integer;
    Unit_: Integer;
  begin
    SetLength(AStarts, FUnitCount + 1);
    Idx := 0;
    for Unit_ := 0 to FUnitCount - 1 do
    begin
      AStarts[Unit_] := Idx;
      while (Idx < ACount) and (AUnitOf(Idx) <= Unit_) do
        Inc(Idx);
    end;
    AStarts[FUnitCount] := ACount;
  end;

var
  Kept     : Integer;
  TokenCnt : Integer;
begin
  if FSealed then Exit;
  FBuf := ABuf;
  FSz := ASz;
  FUnitCount := AUnitCount;
  if FUnitCount < 0 then
    FUnitCount := 0;
  SetLength(FTypes, FTypeCount);
  SetLength(FConsts, FConstCount);

  SortTypes(0, FTypeCount - 1);
  SortConsts(0, FConstCount - 1);
  BuildStarts(FTypeCount, FTypeStart,
    function(AIdx: Integer): Integer
    begin
      Result := FTypes[AIdx].SourceFileIdx;
    end);
  BuildStarts(FConstCount, FConstStart,
    function(AIdx: Integer): Integer
    begin
      Result := FConsts[AIdx].SourceFileIdx;
    end);

  // Token order: the entries that carry a token, by unit and token.
  SetLength(FTokenOrder, FTypeCount);
  TokenCnt := 0;
  for var I: Integer := 0 to FTypeCount - 1 do
    if FTypes[I].HasToken then
    begin
      FTokenOrder[TokenCnt] := I;
      Inc(TokenCnt);
    end;
  SetLength(FTokenOrder, TokenCnt);
  SortTokenOrder(0, TokenCnt - 1);
  BuildStarts(TokenCnt, FTokenStart,
    function(AIdx: Integer): Integer
    begin
      Result := FTypes[FTokenOrder[AIdx]].SourceFileIdx;
    end);

  // Enumeration definitions: confirmed by the constants, one per type.
  SortEnums(0, FEnumCount - 1);
  Kept := 0;
  for var I: Integer := 0 to FEnumCount - 1 do
  begin
    if (Kept > 0) and (FEnums[Kept - 1].SourceFileIdx = FEnums[I].SourceFileIdx) and
       (FEnums[Kept - 1].Number = FEnums[I].Number) then
      Continue;
    if (FEnums[I].SourceFileIdx >= FUnitCount) or
       not HasConstWithValue(FEnums[I].SourceFileIdx, FEnums[I].Number, FEnums[I].MinValue) or
       not HasConstWithValue(FEnums[I].SourceFileIdx, FEnums[I].Number, FEnums[I].MaxValue) then
      Continue;
    FEnums[Kept] := FEnums[I];
    Inc(Kept);
  end;
  FEnumCount := Kept;
  SetLength(FEnums, FEnumCount);
  BuildStarts(FEnumCount, FEnumStart,
    function(AIdx: Integer): Integer
    begin
      Result := FEnums[AIdx].SourceFileIdx;
    end);
  SetLength(FDefCounts, FUnitCount);
  SetLength(FDefFirst, FUnitCount);
  SetLength(FDefStart, FUnitCount);
  FSealed := True;
end;

/// <summary>
///   Takes the type definitions of the unit ASourceFileIdx: APositions are
///   the stream offsets of their tag bytes in the order of the type
///   numbers, the first one being the type AFirstNumber. Called behind
///   Seal, once per unit.
/// </summary>
procedure TRsmUnitTypes.SetTypeDefs(ASourceFileIdx: Integer; AFirstNumber: UInt32;
  const APositions: TArray<UInt32>);
var
  Count: Integer;
begin
  Count := Length(APositions);
  if (not FSealed) or (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (Count = 0) or
     (FDefCounts[ASourceFileIdx] <> 0) then Exit;
  if FDefTotal + Count > Length(FDefPos) then
    SetLength(FDefPos, (FDefTotal + Count) * 2 + 4096);
  Move(APositions[0], FDefPos[FDefTotal], Count * SizeOf(UInt32));
  FDefStart[ASourceFileIdx] := FDefTotal;
  FDefCounts[ASourceFileIdx] := Count;
  FDefFirst[ASourceFileIdx] := AFirstNumber;
  Inc(FDefTotal, Count);
end;

/// <summary>
///   Stream offset of the definition of the type ANumber of the unit.
///   False for an imported type (its definition stands in the unit that
///   declares it) and for a unit whose definitions were not found.
/// </summary>
function TRsmUnitTypes.FindTypeDef(ASourceFileIdx: Integer; ANumber: UInt32;
  out ARecordPos: NativeUInt): Boolean;
var
  First: UInt32;
begin
  ARecordPos := 0;
  Result := False;
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FDefCounts = nil) or
     (FDefCounts[ASourceFileIdx] = 0) then Exit;
  First := FDefFirst[ASourceFileIdx];
  if (ANumber < First) or (ANumber - First >= UInt32(FDefCounts[ASourceFileIdx])) then Exit;
  ARecordPos := FDefPos[FDefStart[ASourceFileIdx] + Integer(ANumber - First)];
  Result := True;
end;

/// <summary>
///   Number of type definitions known for the unit; 0 when its run of
///   definitions was not found.
/// </summary>
function TRsmUnitTypes.TypeDefCount(ASourceFileIdx: Integer): Integer;
begin
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FDefCounts = nil) then
    Exit(0);
  Result := FDefCounts[ASourceFileIdx];
end;

/// <summary>
///   Type number of the unit's first definition, 0 when TypeDefCount is 0.
/// </summary>
function TRsmUnitTypes.TypeDefFirstNumber(ASourceFileIdx: Integer): UInt32;
begin
  if TypeDefCount(ASourceFileIdx) = 0 then
    Exit(0);
  Result := FDefFirst[ASourceFileIdx];
end;

/// <summary>
///   The index range [AFirst, AEnd) of the unit's registry entries for
///   TypeAt, ordered by type number. False when the unit has none.
/// </summary>
function TRsmUnitTypes.TypeRange(ASourceFileIdx: Integer; out AFirst, AEnd: Integer): Boolean;
begin
  AFirst := 0;
  AEnd := 0;
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FTypeStart = nil) then
    Exit(False);
  AFirst := FTypeStart[ASourceFileIdx];
  AEnd := FTypeStart[ASourceFileIdx + 1];
  Result := AFirst < AEnd;
end;

/// <summary>
///   The index range [AFirst, AEnd) for TypeAt of the registry entries
///   that carry the type number ANumber in the unit. A number has more
///   than one entry when the unit gives the type further names
///   (<c>TAlias = TOriginal</c>). False when no entry carries the number.
/// </summary>
function TRsmUnitTypes.FindTypeEntries(ASourceFileIdx: Integer; ANumber: UInt32;
  out AFirst, AEnd: Integer): Boolean;
var
  EndIdx: Integer;
  Hi, Lo, Mid: Integer;
begin
  AFirst := 0;
  AEnd := 0;
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FTypeStart = nil) then
    Exit(False);
  Lo := FTypeStart[ASourceFileIdx];
  EndIdx := FTypeStart[ASourceFileIdx + 1];
  Hi := EndIdx;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if FTypes[Mid].Number < ANumber then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  AFirst := Lo;
  AEnd := Lo;
  while (AEnd < EndIdx) and (FTypes[AEnd].Number = ANumber) do
    Inc(AEnd);
  Result := AFirst < AEnd;
end;

function TRsmUnitTypes.TypeAt(AIndex: Integer): TRsmUnitTypeEntry;
begin
  Result := FTypes[AIndex];
end;

/// <summary>
///   True when the name of the record at ARecordPos starts with a colon:
///   a name the compiler made up (":1" for a type without one).
/// </summary>
function TRsmUnitTypes.IsInternalName(ARecordPos: NativeUInt): Boolean;
var
  P: NativeInt;
begin
  Result := False;
  P := NativeInt(ARecordPos) + 1;
  if (FBuf = nil) or (P < 1) or (P + 6 >= FSz) then Exit;
  if (FBuf + P)^ = $FF then
    Inc(P, 5)
  else
    Inc(P);
  Result := (FBuf + P)^ = Ord(':');
end;

/// <summary>
///   Calls AProc for every constant of every enumeration the unit
///   ASourceFileIdx declares: the enumerations by number, the constants of
///   one by value, equal values by stream position.
/// </summary>
procedure TRsmUnitTypes.ForEachEnumConst(ASourceFileIdx: Integer; const AProc: TRsmUnitEnumConstProc);
var
  ConstEnd: Integer;
  ConstIdx: Integer;
  Def     : TRsmUnitEnumDef;
begin
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FEnumStart = nil) then Exit;
  for var E: Integer := FEnumStart[ASourceFileIdx] to FEnumStart[ASourceFileIdx + 1] - 1 do
  begin
    Def := FEnums[E];
    ConstIdx := FirstConst(ASourceFileIdx, Def.Number, ConstEnd);
    if ConstIdx < 0 then Continue;
    while (ConstIdx < ConstEnd) and (FConsts[ConstIdx].Number = Def.Number) do
    begin
      AProc(Def, FConsts[ConstIdx].Value, FConsts[ConstIdx].RecordPos);
      Inc(ConstIdx);
    end;
  end;
end;

/// <summary>
///   Index of the first constant of the type ANumber of the unit; AEnd is
///   the index behind the unit's last constant. -1 when the type has none.
///   The constants of one type follow each other by value, equal values by
///   stream position.
/// </summary>
function TRsmUnitTypes.FirstConst(ASourceFileIdx: Integer; ANumber: UInt32; out AEnd: Integer): Integer;
var
  Hi, Lo, Mid: Integer;
begin
  Result := -1;
  AEnd := 0;
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FConstStart = nil) then Exit;
  Lo := FConstStart[ASourceFileIdx];
  AEnd := FConstStart[ASourceFileIdx + 1];
  Hi := AEnd;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if FConsts[Mid].Number < ANumber then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  if (Lo < AEnd) and (FConsts[Lo].Number = ANumber) then
    Result := Lo;
end;

function TRsmUnitTypes.HasConstWithValue(ASourceFileIdx: Integer; ANumber: UInt32; AValue: Int64): Boolean;
var
  Pos: NativeUInt;
begin
  Result := FindOrdConst(ASourceFileIdx, ANumber, AValue, Pos);
end;

/// <summary>
///   The constant with the value AValue of the type ANumber of the unit --
///   of several the one declared first, which for an enumeration is the
///   element (a later constant of the same value is another name for it).
/// </summary>
function TRsmUnitTypes.FindOrdConst(ASourceFileIdx: Integer; ANumber: UInt32; AValue: Int64;
  out ARecordPos: NativeUInt): Boolean;
var
  EndIdx     : Integer;
  Hi, Lo, Mid: Integer;
begin
  Result := False;
  ARecordPos := 0;
  Lo := FirstConst(ASourceFileIdx, ANumber, EndIdx);
  if Lo < 0 then Exit;
  Hi := EndIdx;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if (FConsts[Mid].Number < ANumber) or
       ((FConsts[Mid].Number = ANumber) and (FConsts[Mid].Value < AValue)) then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  if (Lo < EndIdx) and (FConsts[Lo].Number = ANumber) and (FConsts[Lo].Value = AValue) then
  begin
    ARecordPos := FConsts[Lo].RecordPos;
    Result := True;
  end;
end;

function TRsmUnitTypes.FindEnumDef(ASourceFileIdx: Integer; ANumber: UInt32;
  out ADef: TRsmUnitEnumDef): Boolean;
var
  EndIdx     : Integer;
  Hi, Lo, Mid: Integer;
begin
  Result := False;
  ADef := Default(TRsmUnitEnumDef);
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FEnumStart = nil) then Exit;
  Lo := FEnumStart[ASourceFileIdx];
  EndIdx := FEnumStart[ASourceFileIdx + 1];
  Hi := EndIdx;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if FEnums[Mid].Number < ANumber then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  if (Lo < EndIdx) and (FEnums[Lo].Number = ANumber) then
  begin
    ADef := FEnums[Lo];
    Result := True;
  end;
end;

/// <summary>
///   The registry entry that names the type ANumber of the unit. Several
///   entries can carry one number: a nested type has a second, short-named
///   entry inside its owner (flags not 0), and an alias declared in the
///   unit repeats the number of the type it stands for. The entry without
///   flags wins, of several the first in the stream.
/// </summary>
function TRsmUnitTypes.FindType(ASourceFileIdx: Integer; ANumber: UInt32;
  out AEntry: TRsmUnitTypeEntry): Boolean;
var
  EndIdx     : Integer;
  Hi, Lo, Mid: Integer;
begin
  Result := False;
  AEntry := Default(TRsmUnitTypeEntry);
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FTypeStart = nil) then Exit;
  Lo := FTypeStart[ASourceFileIdx];
  EndIdx := FTypeStart[ASourceFileIdx + 1];
  Hi := EndIdx;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if FTypes[Mid].Number < ANumber then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  if (Lo >= EndIdx) or (FTypes[Lo].Number <> ANumber) then Exit;
  AEntry := FTypes[Lo];
  Result := True;
  if AEntry.Flags = 0 then Exit;
  Inc(Lo);
  while (Lo < EndIdx) and (FTypes[Lo].Number = ANumber) do
  begin
    if FTypes[Lo].Flags = 0 then
    begin
      AEntry := FTypes[Lo];
      Exit;
    end;
    Inc(Lo);
  end;
end;

/// <summary>
///   The registry entry of the unit that carries the link token AToken --
///   the entry another unit's import of the type points at. Of several
///   entries with the token the one named APreferredName wins, otherwise
///   the first in the stream.
/// </summary>
function TRsmUnitTypes.FindTypeByToken(ASourceFileIdx: Integer; AToken: UInt32;
  const APreferredName: String; out AEntry: TRsmUnitTypeEntry): Boolean;
var
  EndIdx     : Integer;
  Hi, Lo, Mid: Integer;
begin
  Result := False;
  AEntry := Default(TRsmUnitTypeEntry);
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FTokenStart = nil) then Exit;
  Lo := FTokenStart[ASourceFileIdx];
  EndIdx := FTokenStart[ASourceFileIdx + 1];
  Hi := EndIdx;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if FTypes[FTokenOrder[Mid]].Token < AToken then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  if (Lo >= EndIdx) or (FTypes[FTokenOrder[Lo]].Token <> AToken) then Exit;
  AEntry := FTypes[FTokenOrder[Lo]];
  Result := True;
  if (APreferredName = '') or (NameAt(AEntry.RecordPos) = APreferredName) then Exit;
  Inc(Lo);
  while (Lo < EndIdx) and (FTypes[FTokenOrder[Lo]].Token = AToken) do
  begin
    if NameAt(FTypes[FTokenOrder[Lo]].RecordPos) = APreferredName then
    begin
      AEntry := FTypes[FTokenOrder[Lo]];
      Exit;
    end;
    Inc(Lo);
  end;
end;

/// <summary>
///   The registry entry of the unit with the name AName (case as written
///   in the source) -- a walk over the unit's entries, for the imports
///   whose token no entry carries. The entry without flags wins.
/// </summary>
function TRsmUnitTypes.FindTypeByName(ASourceFileIdx: Integer; const AName: String;
  out AEntry: TRsmUnitTypeEntry): Boolean;
var
  NameUtf8: RawByteString;
  Len     : Integer;
  P       : NativeInt;
begin
  Result := False;
  AEntry := Default(TRsmUnitTypeEntry);
  if (ASourceFileIdx < 0) or (ASourceFileIdx >= FUnitCount) or (FTypeStart = nil) or (AName = '') then Exit;
  NameUtf8 := UTF8Encode(AName);
  Len := Length(NameUtf8);
  if (Len < 1) or (Len > 4096) then Exit;
  for var I: Integer := FTypeStart[ASourceFileIdx] to FTypeStart[ASourceFileIdx + 1] - 1 do
  begin
    P := FTypes[I].RecordPos;
    if Len <= 254 then
    begin
      if (P + 2 + Len > FSz) or ((FBuf + P + 1)^ <> Len) then Continue;
      if not CompareMem(FBuf + P + 2, Pointer(NameUtf8), Len) then Continue;
    end
    else
    begin
      if (P + 6 + Len > FSz) or ((FBuf + P + 1)^ <> $FF) or
         (PCardinal(FBuf + P + 2)^ <> Cardinal(Len)) then Continue;
      if not CompareMem(FBuf + P + 6, Pointer(NameUtf8), Len) then Continue;
    end;
    if not Result or (FTypes[I].Flags = 0) then
    begin
      AEntry := FTypes[I];
      Result := True;
      if AEntry.Flags = 0 then Exit;
    end;
  end;
end;

/// <summary>
///   The name of the record whose tag byte stands at ARecordPos: a length
///   byte and that many bytes of UTF-8, or $FF and a 32-bit length for a
///   name longer than 254 bytes.
/// </summary>
function TRsmUnitTypes.NameAt(ARecordPos: NativeUInt): String;
var
  Len: NativeInt;
  P  : NativeInt;
  Raw: RawByteString;
begin
  Result := '';
  P := NativeInt(ARecordPos) + 1;
  if (FBuf = nil) or (P < 1) or (P >= FSz) then Exit;
  Len := (FBuf + P)^;
  Inc(P);
  if Len = $FF then
  begin
    if P + 4 > FSz then Exit;
    Len := NativeInt(PCardinal(FBuf + P)^);
    Inc(P, 4);
  end;
  if (Len < 1) or (Len > 4096) or (P + Len > FSz) then Exit;
  SetString(Raw, PAnsiChar(FBuf + P), Len);
  Result := UTF8ToString(Raw);
end;

end.
