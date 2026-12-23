// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.FieldTypes;

// What a field, a unit variable or a local IS stands in the definition of
// its type (DPT.Rsm.Format.md, type definitions of a unit): an integer of
// which width and signed or not, a Boolean of how many bytes, a string of
// which kind, a floating-point number of which format, and how many bytes
// a value takes. Neither the name of the type nor the distance to the
// next field says that:
//
//   * a type of the program's own has a name no table knows;
//   * a type can be named like a built-in one and be something else
//     (DebugTarget.FieldTypes.Other: TDate is a record, AnsiString a
//     string of UTF-16);
//   * Extended is ten bytes in a 32-bit program and a Double in a 64-bit
//     one;
//   * the distance to the next field includes the padding in front of it,
//     and the last field of a class has no next one.
//
// The size a definition gives also tells a definition from bytes that
// only follow the grammar of one: a class reference is as wide as a
// pointer, a Boolean no wider than four bytes. Nothing in the file says
// where the type definitions of a unit begin, and the bytes in front of
// the first one can follow the grammar as well: read from there the first
// definition has another size, or one definition too many is counted and
// every type number of the unit is off by one
// (TRsmTypeDefWalker.SettleStart, fixture DebugTarget.UnitConsts.pas).
// The base of an ordinal type ties the definitions to their numbers.
//
// The reader tests compare TRsmClassMember.Size with the definitions. The
// live tests read the fields, unit variables and locals of the fixture
// DebugTarget.FieldTypes.pas at the lines that carry a "// FT-BP: <name>"
// marker comment; the values follow from the seed DebugTarget.dpr passes
// to FieldTypesProbe.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.TypeDefs;

type

  [TestFixture]
  TRsmFieldTypeTests = class
  private
    FMismatches: TStringList;
    FReader32  : TRsmReader;
    FReader64  : TRsmReader;
    FUse64Bit  : Boolean;
    function  DefOf(AReader: TRsmReader; const AMember: TRsmClassMember): TRsmTypeDef;
    function  Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
    function  ExePath(AUse64Bit: Boolean): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectDeclined(ADebugger: TDebugger; const AName: String);
    procedure ExpectNoMismatch(const AWhere: String);
    procedure ExpectSize(AReader: TRsmReader; const AStruct, AField: String; ASize: UInt32);
    procedure ExpectType(AReader: TRsmReader; const AField: String; ATag: Byte; ASize: UInt64; ASigned: Boolean);
    function  FieldOf(AReader: TRsmReader; const AStruct, AField: String): TRsmClassMember;
    function  MarkerLine(const AMarker: String): Integer;
    function  Reader(AUse64Bit: Boolean): TRsmReader;
    function  StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
    procedure DoTestSizesOfTheFields(AUse64Bit: Boolean);
    procedure DoTestEveryFieldHasTheSizeOfItsType(AUse64Bit: Boolean);
    procedure DoTestEveryDefinitionHasASizeOfItsTag(AUse64Bit: Boolean);
    procedure DoTestBasesOfTheOrdinalTypes(AUse64Bit: Boolean);
    procedure DoTestTypesOfAUnitOfConstants(AUse64Bit: Boolean);
    procedure DoTestDefinitionsOfTheFieldTypes(AUse64Bit: Boolean);
    procedure DoTestFieldsByTheirDefinition(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestUnitVariablesByTheirDefinition(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestLocalsByTheirDefinition(AUse64Bit, AUseTd32: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestSizesOfTheFields32;
    [Test]
    procedure TestEveryFieldHasTheSizeOfItsType32;
    [Test]
    procedure TestEveryDefinitionHasASizeOfItsTag32;
    [Test]
    procedure TestBasesOfTheOrdinalTypes32;
    [Test]
    procedure TestTypesOfAUnitOfConstants32;
    [Test]
    procedure TestSizesATagCanHave;
    [Test]
    procedure TestStartOfTheFirstDefinition;
    [Test]
    procedure TestDefinitionsOfTheFieldTypes32;
    [Test]
    procedure TestFieldsByTheirDefinition32;
    [Test]
    procedure TestFieldsByTheirDefinitionRsmOnly32;
    [Test]
    procedure TestUnitVariablesByTheirDefinition32;
    [Test]
    procedure TestUnitVariablesByTheirDefinitionRsmOnly32;
    [Test]
    procedure TestLocalsByTheirDefinition32;
    [Test]
    procedure TestLocalsByTheirDefinitionRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestSizesOfTheFields64;
    [Test]
    procedure TestEveryFieldHasTheSizeOfItsType64;
    [Test]
    procedure TestEveryDefinitionHasASizeOfItsTag64;
    [Test]
    procedure TestBasesOfTheOrdinalTypes64;
    [Test]
    procedure TestTypesOfAUnitOfConstants64;
    [Test]
    procedure TestDefinitionsOfTheFieldTypes64;
    [Test]
    procedure TestFieldsByTheirDefinition64;
    [Test]
    procedure TestFieldsByTheirDefinitionRsmOnly64;
    [Test]
    procedure TestUnitVariablesByTheirDefinition64;
    [Test]
    procedure TestUnitVariablesByTheirDefinitionRsmOnly64;
    [Test]
    procedure TestLocalsByTheirDefinition64;
    [Test]
    procedure TestLocalsByTheirDefinitionRsmOnly64;
{$ENDIF}
  end;

/// <summary>
///   Compares the size of every field of <paramref name="AReader"/> with
///   the size the definition of its type gives. A mismatch is a field
///   whose type has no definition, a field with another size than its
///   type, and a field of a record that reaches beyond the record.
///   <paramref name="AMismatches"/> gets at most
///   <paramref name="AMaxMismatches"/> lines. <paramref name="AFields"/>
///   counts the fields compared, <paramref name="AEmpty"/> those whose
///   type has no bytes, <paramref name="APadded"/> those that end before
///   the next field starts, <paramref name="ALastOfClass"/> the fields at
///   the highest offset of a class -- there the distance to a next field
///   says nothing.
/// </summary>
procedure RsmCompareFieldSizesWithDefinitions(AReader: TRsmReader; AMismatches: TStrings; AMaxMismatches: Integer;
  out AFields, AEmpty, APadded, ALastOfClass: Integer);

/// <summary>
///   Reads every type definition of every unit of AReader and lists in
///   AUnfit, up to AMaxUnfit lines, those whose size is none a type of
///   their tag can have (TRsmTypeDef.HasSizeOfItsTag). ADefinitions is the
///   number of definitions read, AUnfitCount that of the listed kind,
///   AUnfitBehindFirst how many of them are not the first definition of
///   their unit's run.
/// </summary>
procedure RsmListUnfitDefinitions(AReader: TRsmReader; AUnfit: TStrings; AMaxUnfit: Integer;
  out ADefinitions, AUnfitCount, AUnfitBehindFirst: Integer);

/// <summary>
///   Checks the base of every ordinal type of AReader that names another
///   definition of its own unit as its base: the base is an ordinal type
///   or an enumeration, and at least as wide. The check depends on the
///   type numbers: with a numbering that is off by one, a base is some
///   neighbour of the type that was meant. AMismatches gets at most
///   AMaxMismatches lines; AOrdinals counts the types checked.
/// </summary>
procedure RsmListOrdinalBaseMismatches(AReader: TRsmReader; AMismatches: TStrings; AMaxMismatches: Integer;
  out AOrdinals: Integer);

implementation

const
  FixtureFile    = 'DebugTarget.FieldTypes.pas';
  FixtureUnit    = 'DebugTarget.FieldTypes';
  Holder         = 'TFtHolder';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to FieldTypesProbe; every value
  // below is what the fixture makes of it.
  Seed          = 770;
  HolderFlag    = Seed mod 200 + 1;
  HolderHandle  = Seed * 3;
  HolderCount   = -Seed;
  HolderTiny    = -(Seed mod 90) - 1;
  HolderMonth   = Seed mod 12 + 1;
  HolderLevel   = Seed mod 6;
  HolderOther   = (Seed + 3) mod 6;
  HolderComp    = Seed * 1000;
  HolderYear    = 2000 + Seed mod 50;
  HolderPointY  = Seed + 2;
  HolderWide    = Int64(Seed) * 1000000007;
  HolderLow     = HolderWide and $FFFFFFFF;
  HolderHigh    = HolderWide shr 32;
  HolderLast    = Seed mod 100 + 7;
  HolderLetter  = Ord('A') + Seed mod 26;
  UnitHandle    = Seed * 5;
  UnitTiny      = -(Seed mod 80) - 2;
  UnitYear      = 1980 + Seed mod 30;
  LocalHandle   = Seed * 7;
  LocalTiny     = -(Seed mod 70) - 3;
  LocalYear     = 1990 + Seed mod 40;
  RecordOfOther = 'record TDate';

/// <summary>
///   What the fixture's FtGuidOf gives for ASeed, as evaluate shows a
///   TGUID.
/// </summary>
function GuidOfSeed(ASeed: Integer): String;
var
  Guid: TGUID;
begin
  Guid.D1 := Cardinal(ASeed) * 65537;
  Guid.D2 := Word(ASeed);
  Guid.D3 := Word(ASeed * 3);
  for var I: Integer := 0 to 7 do
    Guid.D4[I] := Byte(ASeed + I);
  Result := GUIDToString(Guid);
end;

/// <summary>
///   The bytes around the start of a definition, for the reader of a
///   failure: twelve in front of it, a bar, and its first twenty.
/// </summary>
function BytesAround(AReader: TRsmReader; APos: NativeInt): String;
begin
  Result := '';
  for var B: NativeInt := APos - 12 to APos + 19 do
  begin
    if B = APos then
      Result := Result + '| ';
    if (B >= 0) and (B < AReader.Scanner.Sz) then
      Result := Result + IntToHex(AReader.Scanner.ByteAt(B), 2) + ' ';
  end;
  Result := Result.Trim;
end;

procedure RsmCompareFieldSizesWithDefinitions(AReader: TRsmReader; AMismatches: TStrings; AMaxMismatches: Integer;
  out AFields, AEmpty, APadded, ALastOfClass: Integer);
var
  Def    : TRsmTypeDef;
  DefUnit: Integer;
  Highest: UInt32;
  Info   : TRsmClassInfo;
  M      : TRsmClassMember;
  Next   : UInt32;

  procedure Mismatch(const AText: String);
  begin
    if AMismatches.Count < AMaxMismatches then
      AMismatches.Add(Format('%s.%s (%s): %s [type index $%x in %s; definition with the tag $%.2x in %s, bytes %s]',
        [Info.Name, M.Name, Info.UnitName, AText, M.UnitTypeIdx, AReader.SourceFiles[M.SourceFileIdx].UnitName, Def.Tag,
        AReader.SourceFiles[DefUnit].UnitName, BytesAround(AReader, NativeInt(Def.RecordPos))]));
  end;

begin
  AFields := 0;
  AEmpty := 0;
  APadded := 0;
  ALastOfClass := 0;
  for var C: Integer := 0 to AReader.Classes.Count - 1 do
  begin
    Info := AReader.Classes[C];
    if (Info.Kind = skInterface) or (Info.Members = nil) then Continue;
    Highest := 0;
    for var I: Integer := 0 to Info.Members.Count - 1 do
      if Info.Members[I].Offset > Highest then
        Highest := Info.Members[I].Offset;
    for var I: Integer := 0 to Info.Members.Count - 1 do
    begin
      M := Info.Members[I];
      if M.UnitTypeIdx = 0 then Continue;
      Inc(AFields);
      if not AReader.TryGetTypeDef(M.SourceFileIdx, M.UnitTypeIdx, DefUnit, Def) then
      begin
        if AMismatches.Count < AMaxMismatches then
          AMismatches.Add(Format('%s.%s (%s): its type has no definition', [Info.Name, M.Name, Info.UnitName]));
        Continue;
      end;
      if UInt64(M.Size) <> Def.Size then
        Mismatch(Format('size %d, its type has %d', [M.Size, Def.Size]));
      if Def.Size = 0 then
        Inc(AEmpty);
      if (Info.Kind = skRecord) and (Info.Size > 0) and (UInt64(M.Offset) + Def.Size > Info.Size) then
        Mismatch(Format('offset %d + size %d reaches beyond the record of %d bytes', [M.Offset, Def.Size, Info.Size]));
      // The next field: the lowest offset above this one.
      Next := High(UInt32);
      for var N: Integer := 0 to Info.Members.Count - 1 do
        if (Info.Members[N].Offset > M.Offset) and (Info.Members[N].Offset < Next) then
          Next := Info.Members[N].Offset;
      if (Next <> High(UInt32)) and (UInt64(M.Offset) + Def.Size < Next) then
        Inc(APadded);
      // A class has no variant part: no field reaches into the next one.
      if (Info.Kind = skClass) and (Next <> High(UInt32)) and (UInt64(M.Offset) + Def.Size > Next) then
        Mismatch(Format('offset %d + size %d reaches into the next field at %d', [M.Offset, Def.Size, Next]));
      if (Info.Kind = skClass) and (M.Offset = Highest) then
        Inc(ALastOfClass);
    end;
  end;
end;

procedure RsmListUnfitDefinitions(AReader: TRsmReader; AUnfit: TStrings; AMaxUnfit: Integer;
  out ADefinitions, AUnfitCount, AUnfitBehindFirst: Integer);
var
  Count: Integer;
  Def  : TRsmTypeDef;
  First: UInt32;
begin
  ADefinitions := 0;
  AUnfitCount := 0;
  AUnfitBehindFirst := 0;
  for var U: Integer := 0 to AReader.SourceFiles.Count - 1 do
  begin
    Count := AReader.Scanner.UnitTypes.TypeDefCount(U);
    First := AReader.Scanner.UnitTypes.TypeDefFirstNumber(U);
    for var D: Integer := 0 to Count - 1 do
    begin
      if not AReader.Scanner.ReadTypeDef(U, First + UInt32(D), Def) then Continue;
      Inc(ADefinitions);
      if Def.HasSizeOfItsTag then Continue;
      Inc(AUnfitCount);
      if D > 0 then
        Inc(AUnfitBehindFirst);
      if AUnfit.Count < AMaxUnfit then
        AUnfit.Add(Format('%s: definition %d of %d, tag $%.2x, size %d, bytes %s', [AReader.SourceFiles[U].UnitName, D + 1,
          Count, Def.Tag, Def.Size, BytesAround(AReader, NativeInt(Def.RecordPos))]));
    end;
  end;
end;

procedure RsmListOrdinalBaseMismatches(AReader: TRsmReader; AMismatches: TStrings; AMaxMismatches: Integer;
  out AOrdinals: Integer);
var
  Base  : TRsmTypeDef;
  Count : Integer;
  Def   : TRsmTypeDef;
  First : UInt32;
  Number: UInt32;
  Why   : String;
begin
  AOrdinals := 0;
  for var U: Integer := 0 to AReader.SourceFiles.Count - 1 do
  begin
    Count := AReader.Scanner.UnitTypes.TypeDefCount(U);
    First := AReader.Scanner.UnitTypes.TypeDefFirstNumber(U);
    for var D: Integer := 0 to Count - 1 do
    begin
      Number := First + UInt32(D);
      if (not AReader.Scanner.ReadTypeDef(U, Number, Def)) or not Def.IsOrdinalRange then Continue;
      if (Def.RefNumber < First) or (Def.RefNumber >= First + UInt32(Count)) or (Def.RefNumber = Number) then Continue;
      Inc(AOrdinals);
      Why := '';
      if not AReader.Scanner.ReadTypeDef(U, Def.RefNumber, Base) then
        Why := 'has no definition'
      else if not (Base.IsOrdinalRange or (Base.Tag = TRsmTypeDefTag.ENUMERATION)) then
        Why := Format('has the tag $%.2x', [Base.Tag])
      else if Base.Size < Def.Size then
        Why := Format('is %d bytes wide', [Base.Size]);
      if (Why <> '') and (AMismatches.Count < AMaxMismatches) then
        AMismatches.Add(Format('%s: type %d (tag $%.2x, %d bytes) has the base %d, which %s',
          [AReader.SourceFiles[U].UnitName, Number, Def.Tag, Def.Size, Def.RefNumber, Why]));
    end;
  end;
end;

{ TRsmFieldTypeTests }

procedure TRsmFieldTypeTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TRsmFieldTypeTests.TearDownFixture;
begin
  FreeAndNil(FReader32);
  FreeAndNil(FReader64);
  FreeAndNil(FMismatches);
end;

function TRsmFieldTypeTests.ExePath(AUse64Bit: Boolean): String;
var
  Dir: String;
begin
  if AUse64Bit then
    Dir := 'Win64\'
  else
    Dir := 'Win32\';
  Result := ExpandFileName('Projects\DPT\Test\' + Dir + 'DebugTarget.exe');
  if not FileExists(Result) then
    Result := ExpandFileName(Dir + 'DebugTarget.exe');
end;

/// <summary>
///   The reader of the fixture program, loaded once per platform.
/// </summary>
function TRsmFieldTypeTests.Reader(AUse64Bit: Boolean): TRsmReader;
begin
  if AUse64Bit then
  begin
    if FReader64 = nil then
    begin
      FReader64 := TRsmReader.Create;
      FReader64.LoadFromFile(ExePath(True));
    end;
    Result := FReader64;
  end
  else
  begin
    if FReader32 = nil then
    begin
      FReader32 := TRsmReader.Create;
      FReader32.LoadFromFile(ExePath(False));
    end;
    Result := FReader32;
  end;
  Assert.IsTrue(Result.Classes.Count > 0, 'no structs in ' + ExePath(AUse64Bit));
end;

/// <summary>
///   The field AField of the struct AStruct of the fixture unit. A record
///   is listed without its unit and is found by its name alone.
/// </summary>
function TRsmFieldTypeTests.FieldOf(AReader: TRsmReader; const AStruct, AField: String): TRsmClassMember;
var
  Idx: Integer;
begin
  Result := Default(TRsmClassMember);
  Idx := AReader.FindClassByName(AStruct, FixtureUnit);
  if Idx < 0 then
    Idx := AReader.FindClassByName(AStruct);
  Assert.IsTrue(Idx >= 0, AStruct + ' of ' + FixtureUnit + ' not found');
  for var I: Integer := 0 to AReader.Classes[Idx].Members.Count - 1 do
    if AReader.Classes[Idx].Members[I].Name = AField then
      Exit(AReader.Classes[Idx].Members[I]);
  Assert.Fail(AStruct + ' has no field ' + AField);
end;

/// <summary>
///   The definition of the type of AMember.
/// </summary>
function TRsmFieldTypeTests.DefOf(AReader: TRsmReader; const AMember: TRsmClassMember): TRsmTypeDef;
var
  DefUnit: Integer;
begin
  Assert.IsTrue(AReader.TryGetTypeDef(AMember.SourceFileIdx, AMember.UnitTypeIdx, DefUnit, Result),
    'the type of ' + AMember.Name + ' has no definition');
end;

procedure TRsmFieldTypeTests.ExpectSize(AReader: TRsmReader; const AStruct, AField: String; ASize: UInt32);
var
  Actual: UInt32;
begin
  Actual := FieldOf(AReader, AStruct, AField).Size;
  if Actual <> ASize then
    FMismatches.Add(Format('%s.%s: expected the size %d, got %d', [AStruct, AField, ASize, Actual]));
end;

/// <summary>
///   Notes a mismatch unless the definition of the type of the field
///   AField of the holder has the tag ATag and the size ASize, and its
///   lowest value is negative exactly when ASigned says so.
/// </summary>
procedure TRsmFieldTypeTests.ExpectType(AReader: TRsmReader; const AField: String; ATag: Byte; ASize: UInt64;
  ASigned: Boolean);
var
  Def: TRsmTypeDef;
begin
  Def := DefOf(AReader, FieldOf(AReader, Holder, AField));
  if (Def.Tag <> ATag) or (Def.Size <> ASize) or ((Def.MinValue < 0) <> ASigned) then
    FMismatches.Add(Format('%s: expected the tag $%.2x, the size %d and signed %s; got $%.2x, %d and a lowest value of %d',
      [AField, ATag, ASize, BoolToStr(ASigned, True), Def.Tag, Def.Size, Def.MinValue]));
end;

procedure TRsmFieldTypeTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   The line of the fixture that ends in the marker comment of AMarker.
/// </summary>
function TRsmFieldTypeTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// FT-BP: ' + AMarker;
  Source := ExpandFileName(ExtractFilePath(ExePath(FUse64Bit)) + '..\' + FixtureFile);
  Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Source);
    for var I: Integer := 0 to Lines.Count - 1 do
      if Lines[I].TrimRight.EndsWith(Suffix) then
      begin
        Assert.AreEqual(0, Result, 'Marker is not unique in the fixture: ' + AMarker);
        Result := I + 1;
      end;
  finally
    Lines.Free;
  end;
  Assert.IsTrue(Result > 0, 'Marker not found in the fixture: ' + AMarker);
end;

/// <summary>
///   Starts the fixture under a fresh debugger with a breakpoint on the
///   line of each of AMarkers and resumes it from the entry point. The
///   caller owns the debugger. AUseTd32 False makes the session ignore the
///   TD32 information of the fixture, as for an executable built without
///   it.
/// </summary>
function TRsmFieldTypeTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
var
  Marker: String;
  Path  : String;
begin
  Path := ExePath(FUse64Bit);
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(Path, '.map'));
    Result.LoadDebugInfoFromExe(Path);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    for Marker in AMarkers do
      Assert.IsTrue(Result.SetBreakpoint(FixtureFile, MarkerLine(Marker)),
        'Could not set the breakpoint for marker ' + Marker);
    TDebuggerThread.Create(Result, Path);
    Result.WaitForReady(5000);
    Result.ResumeExecution;
  except
    Result.Free;
    raise;
  end;
end;

/// <summary>
///   Blocks until the target pauses and checks that it stopped on the line
///   of AMarker.
/// </summary>
procedure TRsmFieldTypeTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AMarker), Stack[0].LineNumber, 'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   What evaluate AName yields without a type argument; empty, with the
///   hint in AHint, when it declines the name.
/// </summary>
function TRsmFieldTypeTests.Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
var
  EvalType : String;
  EvalValue: String;
begin
  Result := '';
  AHint := '';
  EvalType := '';
  try
    if ADebugger.EvaluateVariable(AName, EvalType, EvalValue, AHint) then
    begin
      Result := EvalValue;
      AHint := '';
    end
    else if AHint = '' then
      AHint := '(declined without a hint)';
  except
    on E: Exception do
      AHint := E.ClassName + ': ' + E.Message;
  end;
end;

/// <summary>
///   Notes a mismatch unless evaluate AName yields AExpected, alone or
///   followed by a blank and more (the integer formatter appends the
///   hexadecimal form).
/// </summary>
procedure TRsmFieldTypeTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint + '>';
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
end;

/// <summary>
///   Notes a mismatch unless evaluate declines AName: a value no
///   formatter reads is not to be shown as something else.
/// </summary>
procedure TRsmFieldTypeTests.ExpectDeclined(ADebugger: TDebugger; const AName: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s: expected to be declined, got "%s"', [AName, Actual]));
end;

/// <summary>
///   The size of a field is that of its type. FtFlagByte is one byte
///   although the next field starts further on; FtLast, the last field of
///   the class, has a size at all; the fields of the variant part of
///   TFtVariant, which share their offset, have each its own; Extended is
///   as wide as the platform has it.
/// </summary>
procedure TRsmFieldTypeTests.DoTestSizesOfTheFields(AUse64Bit: Boolean);
var
  Flag     : TRsmClassMember;
  Handle   : TRsmClassMember;
  PtrSize  : UInt32;
  R        : TRsmReader;
  WideFloat: UInt32;
begin
  R := Reader(AUse64Bit);
  if AUse64Bit then
  begin
    PtrSize := 8;
    WideFloat := 8;
  end
  else
  begin
    PtrSize := 4;
    WideFloat := 10;
  end;
  Flag := FieldOf(R, Holder, 'FtFlagByte');
  Handle := FieldOf(R, Holder, 'FtHandle');
  Assert.IsTrue(Handle.Offset - Flag.Offset > 1, 'FtFlagByte is expected to stand in front of padding');
  ExpectSize(R, Holder, 'FtFlagByte', 1);
  ExpectSize(R, Holder, 'FtHandle', 4);
  ExpectSize(R, Holder, 'FtCount', 4);
  ExpectSize(R, Holder, 'FtTiny', 1);
  ExpectSize(R, Holder, 'FtMonth', 1);
  ExpectSize(R, Holder, 'FtLevel', 1);
  ExpectSize(R, Holder, 'FtOtherLevel', 1);
  ExpectSize(R, Holder, 'FtFlag', 1);
  ExpectSize(R, Holder, 'FtLong', 4);
  ExpectSize(R, Holder, 'FtWordFlag', 2);
  ExpectSize(R, Holder, 'FtName', PtrSize);
  ExpectSize(R, Holder, 'FtRaw', PtrSize);
  ExpectSize(R, Holder, 'FtAlias', PtrSize);
  ExpectSize(R, Holder, 'FtCode', 8);
  ExpectSize(R, Holder, 'FtShort', 4);
  ExpectSize(R, Holder, 'FtRatio', 8);
  ExpectSize(R, Holder, 'FtExtended', WideFloat);
  ExpectSize(R, Holder, 'FtComp', 8);
  ExpectSize(R, Holder, 'FtMoney', 8);
  ExpectSize(R, Holder, 'FtLetter', 2);
  ExpectSize(R, Holder, 'FtDate', 4);
  ExpectSize(R, Holder, 'FtPoint', 8);
  ExpectSize(R, Holder, 'FtVariant', 16);
  ExpectSize(R, Holder, 'FtSingle', 4);
  ExpectSize(R, Holder, 'FtReal48', 6);
  ExpectSize(R, Holder, 'FtGuid', 16);
  ExpectSize(R, Holder, 'FtLast', 1);
  ExpectSize(R, 'TFtVariant', 'FtKind', 1);
  ExpectSize(R, 'TFtVariant', 'FtWide', 8);
  ExpectSize(R, 'TFtVariant', 'FtLow', 4);
  ExpectSize(R, 'TFtVariant', 'FtHigh', 4);
  ExpectSize(R, 'TFtVariant', 'FtBytes', 8);
  ExpectNoMismatch('the sizes of the fields');
end;

/// <summary>
///   Over the whole fixture program: the type of every field has a
///   definition, the field has the size of that definition, and no field
///   of a record reaches beyond the record. Fields in front of padding and
///   last fields of a class exist in numbers, so the distance to the next
///   field could not have given these sizes.
/// </summary>
procedure TRsmFieldTypeTests.DoTestEveryFieldHasTheSizeOfItsType(AUse64Bit: Boolean);
var
  Empty      : Integer;
  Fields     : Integer;
  LastOfClass: Integer;
  Padded     : Integer;
begin
  RsmCompareFieldSizesWithDefinitions(Reader(AUse64Bit), FMismatches, 40, Fields, Empty, Padded, LastOfClass);
  Writeln(Format('  [%s] %d fields have the size of their type; %d of a type without bytes, %d in front of padding, ' +
    '%d last of a class', [ExtractFileName(ExtractFileDir(ExePath(AUse64Bit))), Fields, Empty, Padded, LastOfClass]));
  ExpectNoMismatch('the fields of the fixture program');
  Assert.IsTrue(Fields > 6000, Format('only %d fields compared', [Fields]));
  Assert.IsTrue(Padded > 100, Format('only %d fields in front of padding', [Padded]));
  Assert.IsTrue(LastOfClass > 300, Format('only %d last fields of a class', [LastOfClass]));
end;

/// <summary>
///   Every definition of the fixture program has a size its tag allows:
///   the rule that tells a definition from bytes that only follow the
///   grammar of one (TRsmTypeDef.HasSizeOfItsTag) fits every type of a
///   program of some 16,000 definitions.
/// </summary>
procedure TRsmFieldTypeTests.DoTestEveryDefinitionHasASizeOfItsTag(AUse64Bit: Boolean);
var
  BehindFirst: Integer;
  Definitions: Integer;
  Unfit      : Integer;
begin
  RsmListUnfitDefinitions(Reader(AUse64Bit), FMismatches, 40, Definitions, Unfit, BehindFirst);
  Writeln(Format('  [%s] %d definitions, %d with a size their tag does not allow',
    [ExtractFileName(ExtractFileDir(ExePath(AUse64Bit))), Definitions, Unfit]));
  ExpectNoMismatch('the definitions of the fixture program');
  Assert.IsTrue(Definitions > 10000, Format('only %d definitions read', [Definitions]));
end;

/// <summary>
///   An ordinal type names its base by the type number, and the base is an
///   ordinal type at least as wide: a subrange of Integer is no wider than
///   Integer. That ties the definitions of a unit to their numbers where
///   no class or record does.
/// </summary>
procedure TRsmFieldTypeTests.DoTestBasesOfTheOrdinalTypes(AUse64Bit: Boolean);
var
  Ordinals: Integer;
begin
  RsmListOrdinalBaseMismatches(Reader(AUse64Bit), FMismatches, 40, Ordinals);
  Writeln(Format('  [%s] %d ordinal types name another definition of their unit as their base',
    [ExtractFileName(ExtractFileDir(ExePath(AUse64Bit))), Ordinals]));
  ExpectNoMismatch('the ordinal types of the fixture program');
  Assert.IsTrue(Ordinals > 100, Format('only %d ordinal types checked', [Ordinals]));
end;

/// <summary>
///   The type definitions of DebugTarget.UnitConsts, a unit that declares
///   constants and no type. Its first definition is a subrange of one
///   byte, whose base is the definition behind it: the integer type of
///   four bytes, which is its own base. Every definition of the unit has a
///   size of its tag.
///   <para>In the 64-bit program the record of the unit's unwind data
///   stands in front of the definitions, and its last eleven bytes follow
///   the grammar of the definition of a pointer that is 20 bytes wide.
///   Counted as the first definition it moves every type number of the
///   unit by one: the subrange is then its own base, which is what a
///   numbering is accepted by, and the base of the integer type is the
///   subrange of one byte.</para>
/// </summary>
procedure TRsmFieldTypeTests.DoTestTypesOfAUnitOfConstants(AUse64Bit: Boolean);
const
  UnitOfConstants = 'DebugTarget.UnitConsts';
var
  Base : TRsmTypeDef;
  Count: Integer;
  Def  : TRsmTypeDef;
  First: UInt32;
  R    : TRsmReader;
  U    : Integer;
begin
  R := Reader(AUse64Bit);
  U := R.Scanner.FindSourceFileByUnitName(UnitOfConstants);
  Assert.IsTrue(U >= 0, UnitOfConstants + ' is a unit of the fixture program');
  Count := R.Scanner.UnitTypes.TypeDefCount(U);
  First := R.Scanner.UnitTypes.TypeDefFirstNumber(U);
  Assert.IsTrue(Count >= 2, Format('%d type definitions found', [Count]));
  for var D: Integer := 0 to Count - 1 do
  begin
    Assert.IsTrue(R.Scanner.ReadTypeDef(U, First + UInt32(D), Def), Format('definition %d is read', [D + 1]));
    if not Def.HasSizeOfItsTag then
      FMismatches.Add(Format('definition %d of %d: tag $%.2x, size %d', [D + 1, Count, Def.Tag, Def.Size]));
  end;
  ExpectNoMismatch('the sizes of the definitions of ' + UnitOfConstants);
  Assert.IsTrue(R.Scanner.ReadTypeDef(U, First, Def), 'the first definition');
  Assert.AreEqual<Byte>(TRsmTypeDefTag.INTEGER_RANGE, Def.Tag, 'tag of the first definition');
  Assert.AreEqual<UInt64>(1, Def.Size, 'size of the first definition');
  Assert.AreEqual<UInt32>(First + 1, Def.RefNumber, 'the base of the subrange is the definition behind it');
  Assert.IsTrue(R.Scanner.ReadTypeDef(U, Def.RefNumber, Base), 'the base of the subrange');
  Assert.AreEqual<Byte>(TRsmTypeDefTag.INTEGER_RANGE, Base.Tag, 'tag of the base');
  Assert.AreEqual<UInt64>(4, Base.Size, 'size of the base');
  Assert.AreEqual<UInt32>(First + 1, Base.RefNumber, 'the integer type is its own base');
end;

/// <summary>
///   The sizes a type of each tag can have (TRsmTypeDef.HasSizeOfItsTag),
///   as every definition of the fixture program and of TFW has them
///   (DoTestEveryDefinitionHasASizeOfItsTag): a reference is as wide as a
///   pointer, an ordinal type one, two or four bytes -- one with 64-bit
///   bounds four or eight --, a floating-point type four, six, eight or
///   ten, a set at most 32, a Variant 16 or 24. A record, an array and a
///   short string have whatever size they are declared with.
/// </summary>
procedure TRsmFieldTypeTests.TestSizesATagCanHave;

  procedure Expect(const ATags: array of Byte; const AFit, AUnfit: array of UInt64);
  var
    Def: TRsmTypeDef;
  begin
    Def := Default(TRsmTypeDef);
    for var Tag: Byte in ATags do
    begin
      Def.Tag := Tag;
      for var Size: UInt64 in AFit do
      begin
        Def.Size := Size;
        if not Def.HasSizeOfItsTag then
          FMismatches.Add(Format('tag $%.2x: %d bytes is a size of it', [Tag, Size]));
      end;
      for var Size: UInt64 in AUnfit do
      begin
        Def.Size := Size;
        if Def.HasSizeOfItsTag then
          FMismatches.Add(Format('tag $%.2x: %d bytes is no size of it', [Tag, Size]));
      end;
    end;
  end;

begin
  Expect([TRsmTypeDefTag.BOOLEAN_RANGE, TRsmTypeDefTag.ENUMERATION, TRsmTypeDefTag.INTEGER_RANGE], [1, 2, 4], [0, 3, 8]);
  Expect([TRsmTypeDefTag.INT64_RANGE], [4, 8], [1, 2, 16]);
  Expect([TRsmTypeDefTag.CHAR_RANGE, TRsmTypeDefTag.GENERIC_PARAM], [1], [0, 2, 4]);
  Expect([TRsmTypeDefTag.WIDECHAR_RANGE], [2], [1, 4]);
  Expect([TRsmTypeDefTag.POINTER, TRsmTypeDefTag.CLASS_TYPE, TRsmTypeDefTag.METACLASS, TRsmTypeDefTag.INTERFACE_TYPE,
    TRsmTypeDefTag.HELPER, TRsmTypeDefTag.DYNAMIC_ARRAY, TRsmTypeDefTag.ANSI_STRING, TRsmTypeDefTag.WIDE_STRING,
    TRsmTypeDefTag.UNICODE_STRING], [4, 8], [0, 2, 16, 20, 391, 404224]);
  Expect([TRsmTypeDefTag.FLOAT], [4, 6, 8, 10], [0, 2, 16]);
  Expect([TRsmTypeDefTag.SET_TYPE], [1, 4, 32], [0, 33]);
  Expect([TRsmTypeDefTag.VARIANT], [16, 24], [8, 32]);
  Expect([TRsmTypeDefTag.RECORD_TYPE, TRsmTypeDefTag.OBJECT_TYPE, TRsmTypeDefTag.ARRAY_TYPE, TRsmTypeDefTag.SHORT_STRING,
    TRsmTypeDefTag.PROCEDURAL, TRsmTypeDefTag.UNTYPED], [0, 1, 9, 16, 1152, 404224], []);
  ExpectNoMismatch('the sizes of the tags');
end;

/// <summary>
///   The first definition of a unit, read from a start in front of it.
///   The bytes are those of Business.UI.Db.Migration.Base of TFW (Win32):
///   five bytes of the record in front, then the definition of a dynamic
///   array of four bytes. Read from the first byte they follow the
///   grammar of a WideString that is 404,224 bytes wide and ends where the
///   array ends. SettleStart finds the array; a definition whose size
///   fits stays where it is.
///   <para>The other way round, with the bytes of Spring.Collections.Base
///   of TFW (Win32): the definition of a static array of 16 bytes, whose
///   last seven bytes follow the grammar of a floating-point type of no
///   bytes. A walk from further in front arrives there; SettleStart finds
///   the array in front of it, and does not look in front of the position
///   it is told to start from.</para>
///   <para>Two readings whose sizes both fit, with the bytes of
///   Base.Db.Dict.FieldCheck of TFW (Win64): a record that registers a
///   type number ($A9 and the number, here in two bytes), then the
///   definition of a record of 9 bytes with two fields. The second byte of
///   the number is $4D, the tag of a record; read from there the bytes are
///   a record of 1152 bytes with the same two fields. The definition is
///   the one that starts behind the complete number.</para>
///   <para>Leakage guard: bytes with a size their tag does not allow and
///   no other start inside stay where they are, and SettleStart says that
///   they are no definition. The sample is the end of the record of a
///   unit's unwind data in a 64-bit program, which reads as a pointer of
///   20 bytes (DoTestTypesOfAUnitOfConstants).</para>
/// </summary>
procedure TRsmFieldTypeTests.TestStartOfTheFirstDefinition;
const
  FalseStart: array[0..15] of Byte = ($55, $03, $A9, $59, $03, $58, $31, $01, $08, $D9, $07, $55, $02, $5D, $03, $00);
  NoOtherStart: array[0..10] of Byte = ($45, $76, $28, $00, $10, $12, $0F, $E4, $7D, $CA, $08);
  LateStart: array[0..12] of Byte = ($A9, $55, $17, $4C, $50, $20, $49, $06, $00, $02, $59, $17, $0E);
  InsideNumber: array[0..65] of Byte = ($A9, $01, $4D,
    $4D, $A1, $01, $12, $15, $0E, $00, $00, $00, $00, $20, $25, $3F, $00, $00,
    $2C, $04, $4E, $61, $6D, $65, $00, $02, $00, $02, $00, $9C, $09, $2D, $D8, $64, $01, $2D, $D8, $07, $00, $00, $08, $B5,
    $02, $FF,
    $2C, $03, $54, $79, $70, $00, $02, $00, $A4, $10, $9C, $01, $31, $D8, $07, $00, $00, $08, $B5, $02, $FF,
    $63);
  Guard = 32;
var
  Buf    : TBytes;
  Def    : TRsmTypeDef;
  EndFar : NativeInt;
  EndNear: NativeInt;
  Fits   : Boolean;
  Walker : TRsmTypeDefWalker;
begin
  Walker := TRsmTypeDefWalker.Create;
  try
    SetLength(Buf, Length(FalseStart) + Guard);
    Move(FalseStart[0], Buf[0], Length(FalseStart));
    Walker.Init(@Buf[0], Length(Buf));
    Assert.IsTrue(Walker.ReadDefinition(0, Def, EndFar), 'the bytes follow the grammar from the false start');
    Assert.AreEqual<Byte>(TRsmTypeDefTag.WIDE_STRING, Def.Tag, 'tag read from the false start');
    Assert.AreEqual<UInt64>(404224, Def.Size, 'size read from the false start');
    Assert.IsFalse(Def.HasSizeOfItsTag, 'no WideString is 404,224 bytes wide');
    Assert.IsTrue(Walker.ReadDefinition(5, Def, EndNear), 'the definition itself');
    Assert.AreEqual<Byte>(TRsmTypeDefTag.DYNAMIC_ARRAY, Def.Tag, 'tag of the definition');
    Assert.AreEqual<UInt64>(4, Def.Size, 'size of the definition');
    Assert.IsTrue(Def.HasSizeOfItsTag, 'a dynamic array is as wide as a pointer');
    Assert.AreEqual<NativeInt>(EndFar, EndNear, 'both readings end at the same byte');
    Assert.AreEqual<NativeInt>(Length(FalseStart), EndNear, 'and that is the end of the sample');
    Assert.AreEqual<NativeInt>(5, Walker.SettleStart(0, 0, Fits), 'the start of the definition');
    Assert.IsTrue(Fits, 'the definition found has a size of its tag');
    Assert.AreEqual<NativeInt>(5, Walker.SettleStart(5, 0, Fits), 'a definition whose size fits stays');
    Assert.IsTrue(Fits, 'and still has a size of its tag');

    SetLength(Buf, 0);
    SetLength(Buf, Length(LateStart) + Guard);
    Move(LateStart[0], Buf[0], Length(LateStart));
    Walker.Init(@Buf[0], Length(Buf));
    Assert.IsTrue(Walker.ReadDefinition(6, Def, EndNear), 'the last bytes of the array follow the grammar');
    Assert.AreEqual<Byte>(TRsmTypeDefTag.FLOAT, Def.Tag, 'tag read from the late start');
    Assert.AreEqual<UInt64>(0, Def.Size, 'size read from the late start');
    Assert.IsFalse(Def.HasSizeOfItsTag, 'no floating-point type has no bytes');
    Assert.IsTrue(Walker.ReadDefinition(3, Def, EndFar), 'the array itself');
    Assert.AreEqual<Byte>(TRsmTypeDefTag.ARRAY_TYPE, Def.Tag, 'tag of the array');
    Assert.AreEqual<UInt64>(16, Def.Size, 'size of the array');
    Assert.AreEqual<NativeInt>(EndFar, EndNear, 'the two readings of the array end at the same byte');
    Assert.AreEqual<NativeInt>(Length(LateStart), EndFar, 'and that is the end of the third sample');
    Assert.AreEqual<NativeInt>(3, Walker.SettleStart(6, 0, Fits), 'the start of the array');
    Assert.IsTrue(Fits, 'an array can have any size');
    Assert.AreEqual<NativeInt>(6, Walker.SettleStart(6, 4, Fits), 'nothing in front of the given position is tried');
    Assert.IsFalse(Fits, 'and what stays there is no definition');

    SetLength(Buf, 0);
    SetLength(Buf, Length(InsideNumber) + Guard);
    Move(InsideNumber[0], Buf[0], Length(InsideNumber));
    Walker.Init(@Buf[0], Length(Buf));
    Assert.IsTrue(Walker.ReadDefinition(2, Def, EndFar), 'read from the second byte of the number');
    Assert.AreEqual<Byte>(TRsmTypeDefTag.RECORD_TYPE, Def.Tag, 'tag read from inside the number');
    Assert.AreEqual<UInt64>(1152, Def.Size, 'size read from inside the number');
    Assert.IsTrue(Def.HasSizeOfItsTag, 'a record can have any size');
    Assert.IsTrue(Walker.ReadDefinition(3, Def, EndNear), 'the record itself');
    Assert.AreEqual<Byte>(TRsmTypeDefTag.RECORD_TYPE, Def.Tag, 'tag of the record');
    Assert.AreEqual<UInt64>(9, Def.Size, 'size of the record');
    Assert.AreEqual<NativeInt>(EndFar, EndNear, 'the two readings of the record end at the same byte');
    Assert.AreEqual<NativeInt>(Length(InsideNumber), EndNear, 'and that is the end of the fourth sample');
    Assert.AreEqual<NativeInt>(3, Walker.SettleStart(2, 2, Fits), 'the start behind the complete number');
    Assert.IsTrue(Fits, 'the record has a size of its tag');
    Assert.AreEqual<NativeInt>(3, Walker.SettleStart(3, 2, Fits), 'and it stays there');

    SetLength(Buf, 0);
    SetLength(Buf, Length(NoOtherStart) + Guard);
    Move(NoOtherStart[0], Buf[0], Length(NoOtherStart));
    Walker.Init(@Buf[0], Length(Buf));
    Assert.IsTrue(Walker.ReadDefinition(0, Def, EndFar), 'the second sample follows the grammar');
    Assert.AreEqual<Byte>(TRsmTypeDefTag.POINTER, Def.Tag, 'tag of the second sample');
    Assert.AreEqual<UInt64>(20, Def.Size, 'size of the second sample');
    Assert.IsFalse(Def.HasSizeOfItsTag, 'no pointer is 20 bytes wide');
    Assert.AreEqual<NativeInt>(Length(NoOtherStart), EndFar, 'the second sample ends at its last byte');
    Assert.AreEqual<NativeInt>(0, Walker.SettleStart(0, 0, Fits), 'without another start the position stays');
    Assert.IsFalse(Fits, 'and the caller is told that it is no definition');
  finally
    Walker.Free;
  end;
end;

/// <summary>
///   What the definitions say about the types of the holder's fields --
///   the facts the evaluator reads a value by. A type of the unit's own
///   has the definition of what it is; AnsiString and TDate of
///   DebugTarget.FieldTypes.Other are a UnicodeString and a record;
///   Extended is a ten-byte number in the 32-bit program and a Double in
///   the 64-bit one; each floating-point type names its format.
/// </summary>
procedure TRsmFieldTypeTests.DoTestDefinitionsOfTheFieldTypes(AUse64Bit: Boolean);
var
  PtrSize: UInt64;
  R      : TRsmReader;

  procedure ExpectFloat(const AField: String; AKind: Byte; ASize: UInt64);
  var
    Def: TRsmTypeDef;
  begin
    Def := DefOf(R, FieldOf(R, Holder, AField));
    if (Def.Tag <> TRsmTypeDefTag.FLOAT) or (Def.FloatKind <> AKind) or (Def.Size <> ASize) then
      FMismatches.Add(Format('%s: expected a floating-point type of the format %d and %d bytes; got the tag $%.2x, the ' +
        'format %d and %d bytes', [AField, AKind, ASize, Def.Tag, Def.FloatKind, Def.Size]));
  end;

begin
  R := Reader(AUse64Bit);
  if AUse64Bit then
    PtrSize := 8
  else
    PtrSize := 4;
  ExpectType(R, 'FtFlagByte', TRsmTypeDefTag.INTEGER_RANGE, 1, False);
  ExpectType(R, 'FtHandle', TRsmTypeDefTag.INTEGER_RANGE, 4, False);
  ExpectType(R, 'FtCount', TRsmTypeDefTag.INTEGER_RANGE, 4, True);
  ExpectType(R, 'FtTiny', TRsmTypeDefTag.INTEGER_RANGE, 1, True);
  ExpectType(R, 'FtMonth', TRsmTypeDefTag.INTEGER_RANGE, 1, False);
  ExpectType(R, 'FtLevel', TRsmTypeDefTag.INTEGER_RANGE, 1, False);
  ExpectType(R, 'FtOtherLevel', TRsmTypeDefTag.INTEGER_RANGE, 1, False);
  ExpectType(R, 'FtFlag', TRsmTypeDefTag.BOOLEAN_RANGE, 1, False);
  ExpectType(R, 'FtLong', TRsmTypeDefTag.BOOLEAN_RANGE, 4, True);
  ExpectType(R, 'FtWordFlag', TRsmTypeDefTag.BOOLEAN_RANGE, 2, True);
  ExpectType(R, 'FtName', TRsmTypeDefTag.UNICODE_STRING, PtrSize, False);
  ExpectType(R, 'FtRaw', TRsmTypeDefTag.ANSI_STRING, PtrSize, False);
  ExpectType(R, 'FtAlias', TRsmTypeDefTag.UNICODE_STRING, PtrSize, False);
  ExpectType(R, 'FtCode', TRsmTypeDefTag.SHORT_STRING, 8, False);
  ExpectType(R, 'FtShort', TRsmTypeDefTag.SHORT_STRING, 4, False);
  ExpectType(R, 'FtLetter', TRsmTypeDefTag.WIDECHAR_RANGE, 2, False);
  ExpectType(R, 'FtDate', TRsmTypeDefTag.RECORD_TYPE, 4, False);
  // A TGUID and a record of the unit are the same to their definitions:
  // a record of 16 bytes.
  ExpectType(R, 'FtGuid', TRsmTypeDefTag.RECORD_TYPE, 16, False);
  ExpectType(R, 'FtVariant', TRsmTypeDefTag.RECORD_TYPE, 16, False);
  ExpectFloat('FtSingle', TRsmFloatKind.SINGLE, 4);
  ExpectFloat('FtRatio', TRsmFloatKind.DOUBLE, 8);
  if AUse64Bit then
    ExpectFloat('FtExtended', TRsmFloatKind.DOUBLE, 8)
  else
    ExpectFloat('FtExtended', TRsmFloatKind.EXTENDED, 10);
  ExpectFloat('FtComp', TRsmFloatKind.COMP, 8);
  ExpectFloat('FtMoney', TRsmFloatKind.CURRENCY, 8);
  ExpectFloat('FtReal48', TRsmFloatKind.REAL48, 6);
  ExpectNoMismatch('the definitions of the field types');
end;

/// <summary>
///   evaluate reads each field of the holder as the definition of its type
///   has it, with and without Self: integers of a type of the unit's own
///   in their width and with their sign, a Boolean of four and one of two
///   bytes whose low byte is zero, strings of the three kinds and a short
///   string under names of the unit, the floating-point formats -- with
///   Extended as the platform has it --, a character, and a TGUID, the
///   one record that is shown as a value. Leakage guards: AnsiString of
///   the other unit is read as the UTF-16 string it is, and its TDate as a
///   record and not as a Double; TFtVariant, a record as wide as a TGUID,
///   stays a record; Real48, which no formatter reads, is declined.
/// </summary>
procedure TRsmFieldTypeTests.DoTestFieldsByTheirDefinition(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Check']);
  try
    WaitForMarker(Debugger, 'Check');
    Expect(Debugger, 'Self.FtFlagByte', IntToStr(HolderFlag));
    Expect(Debugger, 'Self.FtHandle', IntToStr(HolderHandle));
    Expect(Debugger, 'Self.FtCount', IntToStr(HolderCount));
    Expect(Debugger, 'Self.FtTiny', IntToStr(HolderTiny));
    Expect(Debugger, 'Self.FtMonth', IntToStr(HolderMonth));
    Expect(Debugger, 'Self.FtLevel', IntToStr(HolderLevel));
    Expect(Debugger, 'Self.FtOtherLevel', IntToStr(HolderOther));
    Expect(Debugger, 'Self.FtFlag', 'True');
    Expect(Debugger, 'Self.FtLong', 'True');
    Expect(Debugger, 'Self.FtWordFlag', 'True');
    Expect(Debugger, 'Self.FtName', 'FtName' + IntToStr(Seed));
    Expect(Debugger, 'Self.FtRaw', 'FtRaw' + IntToStr(Seed));
    Expect(Debugger, 'Self.FtAlias', 'FtAlias' + IntToStr(Seed));
    Expect(Debugger, 'Self.FtCode', 'C' + IntToStr(Seed));
    Expect(Debugger, 'Self.FtShort', 'abc');
    Expect(Debugger, 'Self.FtRatio', IntToStr(Seed) + '.5');
    Expect(Debugger, 'Self.FtExtended', IntToStr(Seed) + '.25');
    Expect(Debugger, 'Self.FtComp', IntToStr(HolderComp));
    Expect(Debugger, 'Self.FtMoney', IntToStr(Seed) + '.7500');
    Expect(Debugger, 'Self.FtLetter', Format('''%s'' (#%d)', [Chr(HolderLetter), HolderLetter]));
    Expect(Debugger, 'Self.FtSingle', IntToStr(Seed) + '.5');
    Expect(Debugger, 'Self.FtDate', RecordOfOther);
    Expect(Debugger, 'Self.FtDate.FtoYear', IntToStr(HolderYear));
    Expect(Debugger, 'Self.FtPoint.FtY', IntToStr(HolderPointY));
    Expect(Debugger, 'Self.FtVariant.FtWide', IntToStr(HolderWide));
    Expect(Debugger, 'Self.FtVariant.FtLow', IntToStr(HolderLow));
    Expect(Debugger, 'Self.FtVariant.FtHigh', IntToStr(HolderHigh));
    Expect(Debugger, 'Self.FtGuid', GuidOfSeed(Seed));
    Expect(Debugger, 'Self.FtVariant', 'record TFtVariant');
    Expect(Debugger, 'Self.FtLast', IntToStr(HolderLast));
    ExpectDeclined(Debugger, 'Self.FtReal48');
    Expect(Debugger, 'FtTiny', IntToStr(HolderTiny));
    Expect(Debugger, 'FtLong', 'True');
    Expect(Debugger, 'FtCode', 'C' + IntToStr(Seed));
    Expect(Debugger, 'FtExtended', IntToStr(Seed) + '.25');
    Expect(Debugger, 'FtDate', RecordOfOther);
    Expect(Debugger, 'FtGuid', GuidOfSeed(Seed));
    ExpectNoMismatch('TFtHolder.Check');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The same for unit variables: their types are those of the unit that
///   declares them, read by their definitions.
/// </summary>
procedure TRsmFieldTypeTests.DoTestUnitVariablesByTheirDefinition(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Check']);
  try
    WaitForMarker(Debugger, 'Check');
    Expect(Debugger, 'GFtHandle', IntToStr(UnitHandle));
    Expect(Debugger, 'GFtTiny', IntToStr(UnitTiny));
    Expect(Debugger, 'GFtLong', 'True');
    Expect(Debugger, 'GFtName', 'GFtName' + IntToStr(Seed));
    Expect(Debugger, 'GFtAlias', 'GFtAlias' + IntToStr(Seed));
    Expect(Debugger, 'GFtCode', 'G' + IntToStr(Seed));
    Expect(Debugger, 'GFtExtended', IntToStr(Seed) + '.125');
    Expect(Debugger, 'GFtDate', RecordOfOther);
    Expect(Debugger, 'GFtGuid', GuidOfSeed(Seed + 1));
    Expect(Debugger, 'GFtDate.FtoYear', IntToStr(UnitYear));
    ExpectNoMismatch('the unit variables at TFtHolder.Check');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The same for the locals of a routine.
/// </summary>
procedure TRsmFieldTypeTests.DoTestLocalsByTheirDefinition(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Locals']);
  try
    WaitForMarker(Debugger, 'Locals');
    Expect(Debugger, 'LHandle', IntToStr(LocalHandle));
    Expect(Debugger, 'LTiny', IntToStr(LocalTiny));
    Expect(Debugger, 'LLong', 'True');
    Expect(Debugger, 'LName', 'LName' + IntToStr(Seed));
    Expect(Debugger, 'LAlias', 'LAlias' + IntToStr(Seed));
    Expect(Debugger, 'LCode', 'L' + IntToStr(Seed));
    Expect(Debugger, 'LExtended', IntToStr(Seed) + '.625');
    Expect(Debugger, 'LDate', RecordOfOther);
    Expect(Debugger, 'LGuid', GuidOfSeed(Seed + 2));
    Expect(Debugger, 'LDate.FtoYear', IntToStr(LocalYear));
    ExpectNoMismatch('FtLocals');
  finally
    Debugger.Free;
  end;
end;

procedure TRsmFieldTypeTests.TestEveryDefinitionHasASizeOfItsTag32;
begin
  DoTestEveryDefinitionHasASizeOfItsTag(False);
end;

procedure TRsmFieldTypeTests.TestBasesOfTheOrdinalTypes32;
begin
  DoTestBasesOfTheOrdinalTypes(False);
end;

procedure TRsmFieldTypeTests.TestTypesOfAUnitOfConstants32;
begin
  DoTestTypesOfAUnitOfConstants(False);
end;

procedure TRsmFieldTypeTests.TestSizesOfTheFields32;
begin
  DoTestSizesOfTheFields(False);
end;

procedure TRsmFieldTypeTests.TestEveryFieldHasTheSizeOfItsType32;
begin
  DoTestEveryFieldHasTheSizeOfItsType(False);
end;

procedure TRsmFieldTypeTests.TestDefinitionsOfTheFieldTypes32;
begin
  DoTestDefinitionsOfTheFieldTypes(False);
end;

procedure TRsmFieldTypeTests.TestFieldsByTheirDefinition32;
begin
  DoTestFieldsByTheirDefinition(False, True);
end;

procedure TRsmFieldTypeTests.TestFieldsByTheirDefinitionRsmOnly32;
begin
  DoTestFieldsByTheirDefinition(False, False);
end;

procedure TRsmFieldTypeTests.TestUnitVariablesByTheirDefinition32;
begin
  DoTestUnitVariablesByTheirDefinition(False, True);
end;

procedure TRsmFieldTypeTests.TestUnitVariablesByTheirDefinitionRsmOnly32;
begin
  DoTestUnitVariablesByTheirDefinition(False, False);
end;

procedure TRsmFieldTypeTests.TestLocalsByTheirDefinition32;
begin
  DoTestLocalsByTheirDefinition(False, True);
end;

procedure TRsmFieldTypeTests.TestLocalsByTheirDefinitionRsmOnly32;
begin
  DoTestLocalsByTheirDefinition(False, False);
end;

{$IFDEF CPUX64}
procedure TRsmFieldTypeTests.TestEveryDefinitionHasASizeOfItsTag64;
begin
  DoTestEveryDefinitionHasASizeOfItsTag(True);
end;

procedure TRsmFieldTypeTests.TestBasesOfTheOrdinalTypes64;
begin
  DoTestBasesOfTheOrdinalTypes(True);
end;

procedure TRsmFieldTypeTests.TestTypesOfAUnitOfConstants64;
begin
  DoTestTypesOfAUnitOfConstants(True);
end;

procedure TRsmFieldTypeTests.TestSizesOfTheFields64;
begin
  DoTestSizesOfTheFields(True);
end;

procedure TRsmFieldTypeTests.TestEveryFieldHasTheSizeOfItsType64;
begin
  DoTestEveryFieldHasTheSizeOfItsType(True);
end;

procedure TRsmFieldTypeTests.TestDefinitionsOfTheFieldTypes64;
begin
  DoTestDefinitionsOfTheFieldTypes(True);
end;

procedure TRsmFieldTypeTests.TestFieldsByTheirDefinition64;
begin
  DoTestFieldsByTheirDefinition(True, True);
end;

procedure TRsmFieldTypeTests.TestFieldsByTheirDefinitionRsmOnly64;
begin
  DoTestFieldsByTheirDefinition(True, False);
end;

procedure TRsmFieldTypeTests.TestUnitVariablesByTheirDefinition64;
begin
  DoTestUnitVariablesByTheirDefinition(True, True);
end;

procedure TRsmFieldTypeTests.TestUnitVariablesByTheirDefinitionRsmOnly64;
begin
  DoTestUnitVariablesByTheirDefinition(True, False);
end;

procedure TRsmFieldTypeTests.TestLocalsByTheirDefinition64;
begin
  DoTestLocalsByTheirDefinition(True, True);
end;

procedure TRsmFieldTypeTests.TestLocalsByTheirDefinitionRsmOnly64;
begin
  DoTestLocalsByTheirDefinition(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmFieldTypeTests);

end.
