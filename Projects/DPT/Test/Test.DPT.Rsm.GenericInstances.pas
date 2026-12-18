// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.GenericInstances;

// Pins for the instances of generic types (DPT.Rsm.Format.md, type
// definitions of a unit, "Instances of generic types").
//
// An instance is a type of the unit that instantiates it. It has a type
// number of that unit, a registry entry named
// "{Unit of the generic type}Name<Arguments>", a definition of its own
// that lists its fields at the offsets this instance has, and a second
// definition that says which generic type it was made from, with which
// arguments. Variables and fields carry the number of the instance, so
// the layout a debugger reads is the layout of that instance and of no
// other.
//
// The fixtures DebugTarget.GenericInstances.pas and
// DebugTarget.GenericInstances.Other.pas declare a generic class whose
// field offsets depend on the type argument, and instantiate it in two
// units. Breakpoint lines are looked up through the "// GI-BP: <name>"
// marker comments; the expected values follow from the seeds
// DebugTarget.dpr passes to the two probes.

interface

uses

  System.Classes,
  System.StrUtils,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.MapFileParser,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.TypeDefs,
  DPT.Rsm.UnitTypes;

type

  /// What AuditRoutineNames found among the routines whose name holds a
  /// character beyond those of an identifier. The arrays count per
  /// character of RoutineNameSpecials: all routines with it, and those
  /// with an address.
  TRoutineNameAudit = record
    All        : array[0..5] of Integer;
    Checked    : Integer;
    FirstWrong : String;
    WithAddress: array[0..5] of Integer;
    Wrong      : Integer;
    function Summary: String;
  end;

  [TestFixture]
  TRsmGenericInstanceTests = class
  private
    FMismatches: TStringList;
    FReader    : TRsmReader;
    FUnitIdx   : Integer;
    function  DefOf(const AName: String; out ADef: TRsmTypeDef; out ANumber: UInt32): Boolean;
    function  DescribeLocal(const AProc, AVariable: String): TRsmTypeDescription;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectDef(const AName: String; ATag: Byte);
    procedure ExpectNoMismatch(const AWhere: String);
    function  ImportCount: UInt32;
    function  InstanceDefCount(const AInstanceName: String; out ADef: TRsmTypeDef): Integer;
    function  InstanceDefOf(const AInstanceName: String; out ADef: TRsmTypeDef): Boolean;
    procedure LoadFixtureUnit(AUse64Bit: Boolean; const AUnitName: String);
    function  MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
    function  MemberOf(const AStruct, AField: String; out AMember: TRsmClassMember): Boolean;
    function  NameOfNumber(ANumber: UInt32): String;
    function  NumberOf(const AName: String): UInt32;
    function  ResolveExePath(AUse64Bit: Boolean): String;
    function  StartSession(AUse64Bit, AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    function  TryEvaluate(ADebugger: TDebugger; const AName: String): String;
    procedure WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
    procedure DoTestInstanceIsATypeOfItsUnit(AUse64Bit: Boolean);
    procedure DoTestInstanceDefinitionNamesGenericAndArguments(AUse64Bit: Boolean);
    procedure DoTestInstanceFieldLayout(AUse64Bit: Boolean);
    procedure DoTestInstanceFieldTypes(AUse64Bit: Boolean);
    procedure DoTestVariablesOfInstanceTypes(AUse64Bit: Boolean);
    procedure DoTestInstancesLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestGenericMethodLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestRoutinesOfInstancesAndOperators(AUse64Bit: Boolean);
    procedure DoTestRoutineNamesMatchMap(AUse64Bit: Boolean);
    procedure DoTestOperatorLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestInstanceLeakageGuards(AUse64Bit: Boolean);
    procedure DoTestBreakpointRoutinesOfGenericMethod(AUse64Bit: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestInstanceIsATypeOfItsUnit32;
    [Test]
    procedure TestInstanceDefinitionNamesGenericAndArguments32;
    [Test]
    procedure TestInstanceFieldLayout32;
    [Test]
    procedure TestInstanceFieldTypes32;
    [Test]
    procedure TestVariablesOfInstanceTypes32;
    [Test]
    procedure TestInstancesLive32;
    [Test]
    procedure TestInstancesLiveRsmOnly32;
    [Test]
    procedure TestGenericMethodLive32;
    [Test]
    procedure TestGenericMethodLiveRsmOnly32;
    [Test]
    procedure TestRoutinesOfInstancesAndOperators32;
    [Test]
    procedure TestRoutineNamesMatchMap32;
    [Test]
    procedure TestOperatorLive32;
    [Test]
    procedure TestOperatorLiveRsmOnly32;
    [Test]
    procedure TestInstanceLeakageGuards32;
    [Test]
    procedure TestBreakpointRoutinesOfGenericMethod32;
{$IFDEF CPUX64}
    [Test]
    procedure TestInstanceIsATypeOfItsUnit64;
    [Test]
    procedure TestInstanceDefinitionNamesGenericAndArguments64;
    [Test]
    procedure TestInstanceFieldLayout64;
    [Test]
    procedure TestInstanceFieldTypes64;
    [Test]
    procedure TestVariablesOfInstanceTypes64;
    [Test]
    procedure TestInstancesLive64;
    [Test]
    procedure TestInstancesLiveRsmOnly64;
    [Test]
    procedure TestGenericMethodLive64;
    [Test]
    procedure TestGenericMethodLiveRsmOnly64;
    [Test]
    procedure TestRoutinesOfInstancesAndOperators64;
    [Test]
    procedure TestRoutineNamesMatchMap64;
    [Test]
    procedure TestOperatorLive64;
    [Test]
    procedure TestOperatorLiveRsmOnly64;
    [Test]
    procedure TestInstanceLeakageGuards64;
    [Test]
    procedure TestBreakpointRoutinesOfGenericMethod64;
{$ENDIF}
  end;

const
  RoutineNameSpecials: array[0..5] of Char = ('{', '}', '`', '&', '(', ')');

function AuditRoutineNames(AReader: TRsmReader; AMap: TMapFileParser): TRoutineNameAudit;

implementation

const
  FixtureUnitFile  = 'DebugTarget.GenericInstances.pas';
  FixtureOtherFile = 'DebugTarget.GenericInstances.Other.pas';
  FixtureUnitName  = 'DebugTarget.GenericInstances';
  FixtureOtherName = 'DebugTarget.GenericInstances.Other';
  PauseTimeoutMs   = 10000;
  // The arguments DebugTarget.dpr passes.
  Seed      = 50;   // GenericInstancesProbe
  OtherSeed = 80;   // GenericInstancesOtherProbe
  // Names of the instances, as the registry of the instantiating unit
  // has them, and as the classes and records are listed.
  Prefix       = '{DebugTarget.GenericInstances}';
  BoxOfByte    = 'TGiBox<System.Byte>';
  BoxOfWord    = 'TGiBox<System.Word>';
  BoxOfInt64   = 'TGiBox<System.Int64>';
  BoxOfPoint   = 'TGiBox<DebugTarget.GenericInstances.TGiPoint>';
  PairOfByte64 = 'TGiPair<System.Byte,System.Int64>';
  PairOfWords  = 'TGiPair<System.Word,System.Word>';
  BareOfWord   = 'TGiBare<System.Word>';
  SameOfByte   = 'TGiSameName<System.Byte>';
  OtherPrefix  = '{DebugTarget.GenericInstances.Other}';
  ListOfInt    = 'TList<System.Integer>';
  ListPrefix   = '{System.Generics.Collections}';

{ TRsmGenericInstanceTests }

procedure TRsmGenericInstanceTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TRsmGenericInstanceTests.TearDown;
begin
  FreeAndNil(FReader);
  FreeAndNil(FMismatches);
end;

/// <summary>
///   Loads the fixture's .rsm into FReader (once per test) and makes
///   AUnitName the unit the helpers below look types up in.
/// </summary>
procedure TRsmGenericInstanceTests.LoadFixtureUnit(AUse64Bit: Boolean; const AUnitName: String);
begin
  if FReader = nil then
  begin
    FReader := TRsmReader.Create;
    FReader.LoadFromFile(ResolveExePath(AUse64Bit));
  end;
  FUnitIdx := FReader.Scanner.FindSourceFileByUnitName(AUnitName);
  Assert.IsTrue(FUnitIdx >= 0, 'Unit ' + AUnitName + ' not in the reader');
  Assert.IsTrue(FReader.Scanner.SourceFiles[FUnitIdx].TypeImportsComplete,
    'The type imports of ' + AUnitName + ' were not read to the end');
end;

/// <summary>
///   Number of types the current fixture unit imports; its own types
///   count on from there.
/// </summary>
function TRsmGenericInstanceTests.ImportCount: UInt32;
begin
  Result := UInt32(Length(FReader.Scanner.SourceFiles[FUnitIdx].TypeImportOffsets));
end;

/// <summary>
///   The type number the current fixture unit gives the type it registers
///   as AName; 0, with a mismatch noted, when it registers none.
/// </summary>
function TRsmGenericInstanceTests.NumberOf(const AName: String): UInt32;
var
  Entry: TRsmUnitTypeEntry;
begin
  Result := 0;
  if FReader.Scanner.UnitTypes.FindTypeByName(FUnitIdx, AName, Entry) then
    Result := Entry.Number
  else
    FMismatches.Add(AName + ': the unit registers no such type');
end;

/// <summary>
///   The name of the type number ANumber of the current fixture unit: the
///   name it imports the type under, or the name of its registry entry;
///   a text in brackets for a number without either.
/// </summary>
function TRsmGenericInstanceTests.NameOfNumber(ANumber: UInt32): String;
var
  Entry: TRsmUnitTypeEntry;
begin
  if (ANumber >= 1) and (ANumber <= ImportCount) then
    Exit(FReader.Scanner.TypeImportName(
      FReader.Scanner.SourceFiles[FUnitIdx].TypeImportOffsets[Integer(ANumber) - 1]));
  if FReader.Scanner.UnitTypes.FindType(FUnitIdx, ANumber, Entry) then
    Exit(FReader.Scanner.UnitTypes.NameAt(Entry.RecordPos));
  Result := Format('(no name: %d)', [ANumber]);
end;

/// <summary>
///   The definition of the type the current fixture unit registers as
///   AName, found through nothing but the type's number. False, with a
///   mismatch noted, when the type has none.
/// </summary>
function TRsmGenericInstanceTests.DefOf(const AName: String; out ADef: TRsmTypeDef; out ANumber: UInt32): Boolean;
begin
  ADef := Default(TRsmTypeDef);
  ANumber := NumberOf(AName);
  if ANumber = 0 then Exit(False);
  Result := FReader.Scanner.ReadTypeDef(FUnitIdx, ANumber, ADef);
  if not Result then
    FMismatches.Add(Format('%s: no definition for type number %d', [AName, ANumber]));
end;

/// <summary>
///   Notes a mismatch unless AName is an own type of the current fixture
///   unit whose definition has the tag ATag.
/// </summary>
procedure TRsmGenericInstanceTests.ExpectDef(const AName: String; ATag: Byte);
var
  Def   : TRsmTypeDef;
  Number: UInt32;
begin
  if not DefOf(AName, Def, Number) then Exit;
  if Number <= ImportCount then
    FMismatches.Add(Format('%s: number %d is an import, not a type of the unit', [AName, Number]));
  if Def.Tag <> ATag then
    FMismatches.Add(Format('%s: tag $%.2x, expected $%.2x', [AName, Def.Tag, ATag]));
end;

/// <summary>
///   How many generic-instance definitions ($5A) of the current fixture
///   unit name the type registered as AInstanceName as their instance,
///   found by going through the unit's own definitions; ADef is the last
///   of them. -1, with a mismatch noted, when the unit registers no such
///   type.
/// </summary>
function TRsmGenericInstanceTests.InstanceDefCount(const AInstanceName: String; out ADef: TRsmTypeDef): Integer;
var
  Count : Integer;
  Def   : TRsmTypeDef;
  First : UInt32;
  Number: UInt32;
begin
  ADef := Default(TRsmTypeDef);
  Number := NumberOf(AInstanceName);
  if Number = 0 then Exit(-1);
  First := FReader.Scanner.UnitTypes.TypeDefFirstNumber(FUnitIdx);
  Count := FReader.Scanner.UnitTypes.TypeDefCount(FUnitIdx);
  Result := 0;
  for var I: Integer := 0 to Count - 1 do
    if FReader.Scanner.ReadTypeDef(FUnitIdx, First + UInt32(I), Def) and
       (Def.Tag = TRsmTypeDefTag.GENERIC_INSTANCE) and (Def.InstanceNumber = Number) then
    begin
      Inc(Result);
      ADef := Def;
    end;
end;

/// <summary>
///   The one generic-instance definition of the current fixture unit
///   whose instance is the type registered as AInstanceName. False, with
///   a mismatch noted, when there is none or more than one.
/// </summary>
function TRsmGenericInstanceTests.InstanceDefOf(const AInstanceName: String; out ADef: TRsmTypeDef): Boolean;
var
  Found: Integer;
begin
  Found := InstanceDefCount(AInstanceName, ADef);
  Result := Found = 1;
  if not Result and (Found >= 0) then
    FMismatches.Add(Format('%s: %d generic-instance definitions name it as their instance, expected 1',
      [AInstanceName, Found]));
end;

/// <summary>
///   The member AField of the class or record listed as AStruct. False,
///   with a mismatch noted, when the struct or the member is not listed.
/// </summary>
function TRsmGenericInstanceTests.MemberOf(const AStruct, AField: String; out AMember: TRsmClassMember): Boolean;
begin
  AMember := Default(TRsmClassMember);
  if FReader.FindClassByName(AStruct) < 0 then
  begin
    FMismatches.Add(AStruct + ': not listed as a class or record');
    Exit(False);
  end;
  Result := FReader.FindClassMember(AStruct, AField, AMember);
  if not Result then
    FMismatches.Add(AStruct + '.' + AField + ': not listed as a member');
end;

/// <summary>
///   What the type index of the local or parameter AVariable of the
///   routine AProc stands for.
/// </summary>
function TRsmGenericInstanceTests.DescribeLocal(const AProc, AVariable: String): TRsmTypeDescription;
var
  Proc   : TRsmProc;
  ProcIdx: Integer;
begin
  Result := Default(TRsmTypeDescription);
  Result.StructIdx := -1;
  ProcIdx := FReader.FindProcByName(AProc);
  Assert.IsTrue(ProcIdx >= 0, 'Routine ' + AProc + ' not in the reader');
  Proc := FReader.Procs[ProcIdx];
  for var I: Integer := 0 to Proc.Locals.Count - 1 do
    if SameText(Proc.Locals[I].Name, AVariable) then
      Exit(FReader.DescribeUnitType(Proc.SourceFileIdx, Proc.Locals[I].TypeIdx));
  Assert.Fail(AProc + ' has no local ' + AVariable);
end;

function TRsmGenericInstanceTests.ResolveExePath(AUse64Bit: Boolean): String;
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
///   Source line of the fixture statement that carries the trailing
///   "// GI-BP: AMarker" comment, and the fixture unit it stands in.
/// </summary>
function TRsmGenericInstanceTests.MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
const
  Files: array[0..1] of String = (FixtureUnitFile, FixtureOtherFile);
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  AUnitFile := '';
  Suffix := '// GI-BP: ' + AMarker;
  Lines := TStringList.Create;
  try
    for var F: Integer := Low(Files) to High(Files) do
    begin
      Source := ExpandFileName(ExtractFilePath(ResolveExePath(AUse64Bit)) + '..\' + Files[F]);
      Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
      Lines.LoadFromFile(Source);
      for var I: Integer := 0 to Lines.Count - 1 do
        if Lines[I].TrimRight.EndsWith(Suffix) then
        begin
          Assert.AreEqual(0, Result, 'Marker is not unique in the fixtures: ' + AMarker);
          Result := I + 1;
          AUnitFile := Files[F];
        end;
    end;
  finally
    Lines.Free;
  end;
  Assert.IsTrue(Result > 0, 'Marker not found in the fixtures: ' + AMarker);
end;

/// <summary>
///   Starts the fixture under a fresh debugger with one breakpoint per
///   marker and resumes it from the entry point. The caller owns the
///   debugger. AUseTd32 False makes the session ignore the TD32
///   information of the fixture, so that every name resolves through the
///   .rsm alone, as it does for an executable built without TD32.
/// </summary>
function TRsmGenericInstanceTests.StartSession(AUse64Bit, AUseTd32: Boolean;
  const AMarkers: array of String): TDebugger;
var
  ExePath : String;
  Line    : Integer;
  Marker  : String;
  UnitFile: String;
begin
  ExePath := ResolveExePath(AUse64Bit);
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Result.LoadDebugInfoFromExe(ExePath);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    for Marker in AMarkers do
    begin
      Line := MarkerLine(AUse64Bit, Marker, UnitFile);
      Assert.IsTrue(Result.SetBreakpoint(UnitFile, Line), 'Could not set the breakpoint for marker ' + Marker);
    end;
    TDebuggerThread.Create(Result, ExePath);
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
procedure TRsmGenericInstanceTests.WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
var
  Stack   : TArray<TStackFrame>;
  UnitFile: String;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AUse64Bit, AMarker, UnitFile), Stack[0].LineNumber,
    'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   evaluate without a type argument; the value, or a text in angle
///   brackets when the call fails.
/// </summary>
function TRsmGenericInstanceTests.TryEvaluate(ADebugger: TDebugger; const AName: String): String;
var
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
begin
  EvalType := '';
  try
    if ADebugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint) then
      Result := EvalValue
    else
      Result := '<failed: ' + EvalHint + '>';
  except
    on E: Exception do
      Result := '<' + E.ClassName + ': ' + E.Message + '>';
  end;
end;

/// <summary>
///   Notes a mismatch unless evaluate AName yields AExpected, alone or
///   followed by a blank and more (the integer formatter appends the
///   hexadecimal form).
/// </summary>
procedure TRsmGenericInstanceTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
begin
  Actual := TryEvaluate(ADebugger, AName);
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
end;

/// <summary>
///   Fails with every mismatch noted since the last call.
/// </summary>
procedure TRsmGenericInstanceTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   An instance of a generic type is registered by the unit that
///   instantiates it, under the name of the generic type's unit in braces
///   and the generic type with its arguments, with a type number of that
///   unit and a definition of the kind the generic type has. An instance
///   that two units have is a type of each, an instance of a type of the
///   run-time library is one of the unit that uses it. Guards: the generic
///   type itself and its form with the parameter still open are types of
///   their own, and no two instances share a number.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestInstanceIsATypeOfItsUnit(AUse64Bit: Boolean);
var
  Def   : TRsmTypeDef;
  Number: UInt32;
  Owner : UInt32;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectDef(Prefix + BoxOfByte, TRsmTypeDefTag.CLASS_TYPE);
  ExpectDef(Prefix + BoxOfPoint, TRsmTypeDefTag.CLASS_TYPE);
  ExpectDef(Prefix + BoxOfInt64, TRsmTypeDefTag.CLASS_TYPE);
  ExpectDef(Prefix + PairOfByte64, TRsmTypeDefTag.RECORD_TYPE);
  ExpectDef(ListPrefix + ListOfInt, TRsmTypeDefTag.CLASS_TYPE);
  // The nested record of an instance is an instance too, declared inside
  // the instance of the class.
  Owner := NumberOf(Prefix + BoxOfByte);
  if DefOf(Prefix + BoxOfByte + '.TGiSlot', Def, Number) then
  begin
    if Def.Tag <> TRsmTypeDefTag.RECORD_TYPE then
      FMismatches.Add(Format('TGiSlot of the Byte instance: tag $%.2x', [Def.Tag]));
    if Def.OwnerNumber <> Owner then
      FMismatches.Add(Format('TGiSlot of the Byte instance: declared inside type %d, expected %d',
        [Def.OwnerNumber, Owner]));
  end;
  // The record instance has the size its arguments give it: a Byte, an
  // Int64 on its eight-byte boundary and an Integer.
  if DefOf(Prefix + PairOfByte64, Def, Number) and (Def.Size <> 24) then
    FMismatches.Add(Format('%s: size %d, expected 24', [PairOfByte64, Def.Size]));
  // Guards.
  ExpectDef('TGiBox`1', TRsmTypeDefTag.CLASS_TYPE);
  ExpectDef(Prefix + 'TGiBox<T>', TRsmTypeDefTag.CLASS_TYPE);
  if NumberOf(Prefix + BoxOfByte) = NumberOf(Prefix + BoxOfPoint) then
    FMismatches.Add('Two instances share a type number');
  if NumberOf(Prefix + BoxOfByte) = NumberOf('TGiBox`1') then
    FMismatches.Add('An instance shares the number of its generic type');
  ExpectNoMismatch(FixtureUnitName);

  LoadFixtureUnit(AUse64Bit, FixtureOtherName);
  ExpectDef(Prefix + BoxOfWord, TRsmTypeDefTag.CLASS_TYPE);
  ExpectDef(Prefix + BoxOfByte, TRsmTypeDefTag.CLASS_TYPE);
  ExpectNoMismatch(FixtureOtherName);
end;

/// <summary>
///   Beside its own definition the instance of a generic type that has
///   routines has a generic-instance definition ($5A). It names the
///   generic type, the type arguments in their order and the number of the
///   instance -- all as type numbers of the instantiating unit, so that in
///   a unit that only uses the generic type the generic type is an import.
///   Whether a statement names the instance or only declarations do makes
///   no difference. Guard: the instance of a generic record without any
///   routine has its own definition and no $5A; nothing leads from the
///   generic type to it.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestInstanceDefinitionNamesGenericAndArguments(AUse64Bit: Boolean);

  procedure ExpectInstance(const AInstanceName, AGeneric: String; const AArgs: array of String);
  var
    Def: TRsmTypeDef;
  begin
    if not InstanceDefOf(AInstanceName, Def) then Exit;
    if NameOfNumber(Def.RefNumber) <> AGeneric then
      FMismatches.Add(Format('%s: made from "%s", expected "%s"', [AInstanceName, NameOfNumber(Def.RefNumber), AGeneric]));
    if Def.ArgCount <> Length(AArgs) then
    begin
      FMismatches.Add(Format('%s: %d type arguments, expected %d', [AInstanceName, Def.ArgCount, Length(AArgs)]));
      Exit;
    end;
    for var I: Integer := 0 to High(AArgs) do
      if NameOfNumber(Def.Args[I]) <> AArgs[I] then
        FMismatches.Add(Format('%s: argument %d is "%s", expected "%s"',
          [AInstanceName, I + 1, NameOfNumber(Def.Args[I]), AArgs[I]]));
  end;

var
  Unused: TRsmTypeDef;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectInstance(Prefix + BoxOfByte, 'TGiBox`1', ['Byte']);
  ExpectInstance(Prefix + BoxOfInt64, 'TGiBox`1', ['Int64']);
  ExpectInstance(Prefix + BoxOfPoint, 'TGiBox`1', ['TGiPoint']);
  ExpectInstance(ListPrefix + ListOfInt, 'TList`1', ['Integer']);
  ExpectInstance(Prefix + PairOfWords, 'TGiPair`2', ['Word', 'Word']);
  ExpectInstance(Prefix + PairOfByte64, 'TGiPair`2', ['Byte', 'Int64']);
  ExpectDef(Prefix + BareOfWord, TRsmTypeDefTag.RECORD_TYPE);
  if InstanceDefCount(Prefix + BareOfWord, Unused) <> 0 then
    FMismatches.Add(BareOfWord + ': has a generic-instance definition although its generic type has no routine');
  ExpectNoMismatch(FixtureUnitName);

  LoadFixtureUnit(AUse64Bit, FixtureOtherName);
  Assert.IsTrue(ImportCount > 0, 'The other unit imports types');
  ExpectInstance(Prefix + BoxOfWord, 'TGiBox`1', ['Word']);
  ExpectInstance(Prefix + BoxOfByte, 'TGiBox`1', ['Byte']);
  ExpectNoMismatch(FixtureOtherName);
end;

/// <summary>
///   The classes and records listed for the instances have the fields of
///   the generic type at the offsets of each instance: what follows the
///   field of the type parameter stands one byte behind it in the Byte
///   instance, two in the Word instance and eight in the instances over an
///   Int64 and over a record of two Integers. Guards: an instance lists
///   its own four fields and not those of its nested record, and the
///   nested record not those of the class.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestInstanceFieldLayout(AUse64Bit: Boolean);

  procedure ExpectBox(const AStruct: String; AArgSize: UInt32);
  var
    Color: TRsmClassMember;
    Count: TRsmClassMember;
    Other: TRsmClassMember;
    Slot : TRsmClassMember;
    Value: TRsmClassMember;
  begin
    if not (MemberOf(AStruct, 'FGiCount', Count) and MemberOf(AStruct, 'FGiValue', Value) and
            MemberOf(AStruct, 'FGiColor', Color) and MemberOf(AStruct, 'FGiSlot', Slot)) then Exit;
    if Value.Offset <= Count.Offset then
      FMismatches.Add(Format('%s: FGiValue at %d is not behind FGiCount at %d', [AStruct, Value.Offset, Count.Offset]));
    if Color.Offset <> Value.Offset + AArgSize then
      FMismatches.Add(Format('%s: FGiColor at %d, expected %d behind FGiValue at %d',
        [AStruct, Color.Offset, AArgSize, Value.Offset]));
    if Slot.Offset <= Color.Offset then
      FMismatches.Add(Format('%s: FGiSlot at %d is not behind FGiColor at %d', [AStruct, Slot.Offset, Color.Offset]));
    if FReader.Classes[FReader.FindClassByName(AStruct)].Members.Count <> 4 then
      FMismatches.Add(Format('%s: %d members listed, expected its 4 fields',
        [AStruct, FReader.Classes[FReader.FindClassByName(AStruct)].Members.Count]));
    if FReader.FindClassMember(AStruct, 'GiTag', Other) then
      FMismatches.Add(AStruct + ': lists GiTag, a field of its nested record');
    if FReader.FindClassMember(AStruct + '.TGiSlot', 'FGiCount', Other) then
      FMismatches.Add(AStruct + '.TGiSlot: lists FGiCount, a field of the class');
  end;

var
  Item: TRsmClassMember;
  Tag : TRsmClassMember;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectBox(BoxOfByte, 1);
  ExpectBox(BoxOfWord, 2);
  ExpectBox(BoxOfInt64, 8);
  ExpectBox(BoxOfPoint, 8);
  // The nested record of an instance: an Integer and the argument on its
  // own boundary.
  if MemberOf(BoxOfByte + '.TGiSlot', 'GiTag', Tag) and MemberOf(BoxOfByte + '.TGiSlot', 'GiItem', Item) and
     (Item.Offset <> Tag.Offset + 4) then
    FMismatches.Add(Format('TGiSlot over Byte: GiItem at %d', [Item.Offset]));
  if MemberOf(BoxOfInt64 + '.TGiSlot', 'GiTag', Tag) and MemberOf(BoxOfInt64 + '.TGiSlot', 'GiItem', Item) and
     (Item.Offset <> Tag.Offset + 8) then
    FMismatches.Add(Format('TGiSlot over Int64: GiItem at %d', [Item.Offset]));
  ExpectNoMismatch('layout');
end;

/// <summary>
///   A field of an instance has the type the argument gives it, read from
///   the type index of the unit that instantiates: the field of the type
///   parameter is a Byte in one instance and a record in another, the
///   nested record is that of the same instance, the enumeration keeps its
///   elements. A field whose type is an instance leads to the class or
///   record listed for that instance -- in the unit that declares the
///   generic type and in one that only uses it.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestInstanceFieldTypes(AUse64Bit: Boolean);

  function Describe(const AStruct, AField: String; out ADesc: TRsmTypeDescription): Boolean;
  var
    Member: TRsmClassMember;
  begin
    ADesc := Default(TRsmTypeDescription);
    ADesc.StructIdx := -1;
    Result := MemberOf(AStruct, AField, Member);
    if not Result then Exit;
    if Member.UnitTypeIdx = 0 then
    begin
      FMismatches.Add(AStruct + '.' + AField + ': no type index of its unit');
      Exit(False);
    end;
    ADesc := FReader.DescribeUnitType(Member.SourceFileIdx, Member.UnitTypeIdx);
  end;

  procedure ExpectStruct(const AStruct, AField, ATypeStruct: String; AKind: TRsmStructKind);
  var
    Desc: TRsmTypeDescription;
  begin
    if not Describe(AStruct, AField, Desc) then Exit;
    if Desc.StructIdx < 0 then
      FMismatches.Add(Format('%s.%s: type "%s" is no listed struct', [AStruct, AField, Desc.TypeName]))
    else if (FReader.Classes[Desc.StructIdx].Name <> ATypeStruct) or (FReader.Classes[Desc.StructIdx].Kind <> AKind) then
      FMismatches.Add(Format('%s.%s: struct "%s", expected "%s"',
        [AStruct, AField, FReader.Classes[Desc.StructIdx].Name, ATypeStruct]));
  end;

  procedure ExpectPlain(const AStruct, AField, ATypeName: String);
  var
    Desc: TRsmTypeDescription;
  begin
    if not Describe(AStruct, AField, Desc) then Exit;
    if (Desc.TypeName <> ATypeName) or (Desc.StructIdx >= 0) then
      FMismatches.Add(Format('%s.%s: type "%s" (struct %d), expected the plain type "%s"',
        [AStruct, AField, Desc.TypeName, Desc.StructIdx, ATypeName]));
  end;

  procedure ExpectColor(const AStruct: String);
  var
    Element: String;
    Member : TRsmClassMember;
  begin
    if not MemberOf(AStruct, 'FGiColor', Member) then Exit;
    if FReader.ClassifyEnumTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx) <> eaEnum then
      FMismatches.Add(AStruct + '.FGiColor: not known as an enumerated type')
    else if not FReader.TryGetEnumElementName(Member.SourceFileIdx, Member.UnitTypeIdx, 2, Element) or
            (Element <> 'gicBlue') then
      FMismatches.Add(AStruct + '.FGiColor: element 2 is "' + Element + '"');
  end;

begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectPlain(BoxOfByte, 'FGiCount', 'Integer');
  ExpectPlain(BoxOfByte, 'FGiValue', 'Byte');
  ExpectPlain(BoxOfWord, 'FGiValue', 'Word');
  ExpectPlain(BoxOfInt64, 'FGiValue', 'Int64');
  ExpectStruct(BoxOfPoint, 'FGiValue', 'TGiPoint', skRecord);
  ExpectStruct(BoxOfByte, 'FGiSlot', BoxOfByte + '.TGiSlot', skRecord);
  ExpectStruct(BoxOfPoint, 'FGiSlot', BoxOfPoint + '.TGiSlot', skRecord);
  ExpectStruct(BoxOfPoint + '.TGiSlot', 'GiItem', 'TGiPoint', skRecord);
  ExpectColor(BoxOfByte);
  ExpectColor(BoxOfPoint);
  ExpectColor(BoxOfWord);
  ExpectPlain(PairOfByte64, 'GiKey', 'Byte');
  ExpectPlain(PairOfByte64, 'GiValue', 'Int64');
  // FCount is a NativeInt, which the unit lists as the integer type of the
  // platform's width.
  if AUse64Bit then
    ExpectPlain(ListOfInt, 'FCount', 'Int64')
  else
    ExpectPlain(ListOfInt, 'FCount', 'Integer');
  // Fields whose type is an instance.
  ExpectStruct('TGiHolder', 'FGiBytes', BoxOfByte, skClass);
  ExpectStruct('TGiHolder', 'FGiPoints', BoxOfPoint, skClass);
  ExpectStruct('TGiHolder', 'FGiPair', PairOfByte64, skRecord);
  ExpectStruct('TGiHolder', 'FGiList', ListOfInt, skClass);
  ExpectStruct('TGioHost', 'FGioBytes', BoxOfByte, skClass);
  ExpectStruct('TGioHost', 'FGioWords', BoxOfWord, skClass);
  ExpectNoMismatch('field types');
end;

/// <summary>
///   A local of an instance type carries the number of the instance; the
///   reader leads it to the class or record listed for that instance, in
///   the unit of the generic type and in the other one.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestVariablesOfInstanceTypes(AUse64Bit: Boolean);

  procedure ExpectStruct(const AProc, AVariable, ARegistered, AStruct: String; AKind: TRsmStructKind);
  var
    Desc : TRsmTypeDescription;
    Where: String;
  begin
    Where := AProc + ' ' + AVariable;
    Desc := DescribeLocal(AProc, AVariable);
    if not Desc.Located then
      FMismatches.Add(Where + ': declaration not located')
    else if Desc.TypeName <> ARegistered then
      FMismatches.Add(Format('%s: type "%s", expected "%s"', [Where, Desc.TypeName, ARegistered]))
    else if Desc.DefTag = TRsmTypeDefTag.GENERIC_INSTANCE then
      FMismatches.Add(Where + ': carries the generic-instance definition, not the instance')
    else if Desc.StructIdx < 0 then
      FMismatches.Add(Where + ': no struct')
    else if (FReader.Classes[Desc.StructIdx].Name <> AStruct) or (FReader.Classes[Desc.StructIdx].Kind <> AKind) then
      FMismatches.Add(Format('%s: struct "%s", expected "%s"', [Where, FReader.Classes[Desc.StructIdx].Name, AStruct]));
  end;

begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectStruct('GiLocals', 'LGiBytes', Prefix + BoxOfByte, BoxOfByte, skClass);
  ExpectStruct('GiLocals', 'LGiPoints', Prefix + BoxOfPoint, BoxOfPoint, skClass);
  ExpectStruct('GiLocals', 'LGiLongs', Prefix + BoxOfInt64, BoxOfInt64, skClass);
  ExpectStruct('GiLocals', 'LGiPair', Prefix + PairOfByte64, PairOfByte64, skRecord);
  ExpectStruct('GiLocals', 'LGiList', ListPrefix + ListOfInt, ListOfInt, skClass);
  ExpectStruct('GiLocals', 'LGiBare', Prefix + BareOfWord, BareOfWord, skRecord);
  ExpectStruct('GenericInstancesOtherProbe', 'LGioBytes', Prefix + BoxOfByte, BoxOfByte, skClass);
  ExpectStruct('GenericInstancesOtherProbe', 'LGioWords', Prefix + BoxOfWord, BoxOfWord, skClass);
  // Guard: a local of a plain record of the unit is not touched by this.
  ExpectStruct('GiLocals', 'LGiPoint', 'TGiPoint', 'TGiPoint', skRecord);
  ExpectNoMismatch('variables');
end;

/// <summary>
///   The values behind locals and fields of instance types in a paused
///   program. FGiColor stands at another offset in every instance, so
///   each value is right only when the layout of that very instance is
///   read. With and without the TD32 information of the fixture.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestInstancesLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['locals', 'fields', 'other locals', 'other fields']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'locals');
    Expect(Debugger, 'LGiBytes.FGiCount', IntToStr(Seed + 4));
    Expect(Debugger, 'LGiBytes.FGiValue', IntToStr(Seed + 3));
    Expect(Debugger, 'LGiBytes.FGiColor', 'gicGreen (1)');
    Expect(Debugger, 'LGiBytes.FGiSlot.GiTag', IntToStr(Seed + 104));
    Expect(Debugger, 'LGiBytes.FGiSlot.GiItem', IntToStr(Seed + 3));
    Expect(Debugger, 'LGiPoints.FGiCount', IntToStr(Seed + 5));
    Expect(Debugger, 'LGiPoints.FGiValue.GiX', IntToStr(Seed + 1));
    Expect(Debugger, 'LGiPoints.FGiValue.GiY', IntToStr(Seed + 2));
    Expect(Debugger, 'LGiPoints.FGiColor', 'gicBlue (2)');
    Expect(Debugger, 'LGiPoints.FGiSlot.GiTag', IntToStr(Seed + 105));
    Expect(Debugger, 'LGiPoints.FGiSlot.GiItem.GiY', IntToStr(Seed + 2));
    Expect(Debugger, 'LGiLongs.FGiValue', IntToStr(Seed + 6));
    Expect(Debugger, 'LGiLongs.FGiColor', 'gicGreen (1)');
    Expect(Debugger, 'LGiLongs.FGiSlot.GiItem', IntToStr(Seed + 6));
    Expect(Debugger, 'LGiPair.GiKey', IntToStr(Seed + 8));
    Expect(Debugger, 'LGiPair.GiValue', IntToStr(Seed + 9));
    Expect(Debugger, 'LGiPair.GiStamp', IntToStr(Seed + 10));
    Expect(Debugger, 'LGiList.FCount', '3');
    Expect(Debugger, 'LGiBare.GiPad', IntToStr(Seed + 14));
    Expect(Debugger, 'LGiBare.GiOnly', IntToStr(Seed + 15));
    // Narrow fields in front of alignment padding; the bytes behind each
    // are those of a neighbour set to -1.
    Expect(Debugger, 'LGiPadded.GiByte', IntToStr(Seed + 31));
    Expect(Debugger, 'LGiPadded.GiShort', IntToStr(-Seed - 32));
    Expect(Debugger, 'LGiPadded.GiSmall', IntToStr(-Seed - 33));
    ExpectNoMismatch('locals');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'fields');
    Expect(Debugger, 'Self.FGiBytes.FGiValue', IntToStr(Seed + 23));
    Expect(Debugger, 'Self.FGiBytes.FGiColor', 'gicBlue (2)');
    Expect(Debugger, 'Self.FGiPoints.FGiValue.GiY', IntToStr(Seed + 22));
    Expect(Debugger, 'Self.FGiPoints.FGiColor', 'gicGreen (1)');
    Expect(Debugger, 'Self.FGiPoints.FGiSlot.GiItem.GiX', IntToStr(Seed + 21));
    Expect(Debugger, 'Self.FGiPair.GiKey', IntToStr(Seed + 26));
    Expect(Debugger, 'Self.FGiPair.GiValue', IntToStr(Seed + 27));
    Expect(Debugger, 'Self.FGiPair.GiStamp', IntToStr(Seed + 28));
    Expect(Debugger, 'Self.FGiList.FCount', '2');
    ExpectNoMismatch('fields');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'other locals');
    Expect(Debugger, 'LGioBytes.FGiValue', IntToStr(OtherSeed + 5));
    Expect(Debugger, 'LGioBytes.FGiColor', 'gicGreen (1)');
    Expect(Debugger, 'LGioWords.FGiValue', IntToStr(OtherSeed + 7));
    Expect(Debugger, 'LGioWords.FGiColor', 'gicBlue (2)');
    Expect(Debugger, 'LGioWords.FGiSlot.GiItem', IntToStr(OtherSeed + 7));
    Expect(Debugger, 'LGioHost.FGioWords.FGiColor', 'gicGreen (1)');
    ExpectNoMismatch('other locals');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'other fields');
    Expect(Debugger, 'Self.FGioBytes.FGiValue', IntToStr(OtherSeed + 1));
    Expect(Debugger, 'Self.FGioBytes.FGiColor', 'gicBlue (2)');
    Expect(Debugger, 'Self.FGioWords.FGiValue', IntToStr(OtherSeed + 3));
    Expect(Debugger, 'Self.FGioWords.FGiColor', 'gicGreen (1)');
    ExpectNoMismatch('other fields');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   At a stop in a generic method Self is the instance the method belongs
///   to: its fields are read with the layout of that instance. The line of
///   the method has code in one routine per instance, and the breakpoint
///   holds all of them, so the target stops in each instance the fixture
///   calls: first in the Byte instance, then in the record instance, with
///   different values. Before, the breakpoint had the address of the first
///   routine only.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestGenericMethodLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Routine : String;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['method']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'method');
    Routine := Debugger.GetCurrentProcedureName(Debugger.LastThreadHit);
    Assert.IsTrue(Routine.Contains(BoxOfByte + '.GiCount'), 'The first stop is in the Byte instance, got: ' + Routine);
    Expect(Debugger, 'Self.FGiCount', IntToStr(Seed + 44));
    Expect(Debugger, 'Self.FGiValue', IntToStr(Seed + 43));
    Expect(Debugger, 'Self.FGiColor', 'gicGreen (1)');
    Expect(Debugger, 'Self.FGiSlot.GiTag', IntToStr(Seed + 144));
    Expect(Debugger, 'Self.FGiSlot.GiItem', IntToStr(Seed + 43));
    ExpectNoMismatch('method of the Byte instance');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'method');
    Routine := Debugger.GetCurrentProcedureName(Debugger.LastThreadHit);
    Assert.IsTrue(Routine.Contains(BoxOfPoint + '.GiCount'), 'The second stop is in the record instance, got: ' + Routine);
    Expect(Debugger, 'Self.FGiCount', IntToStr(Seed + 45));
    Expect(Debugger, 'Self.FGiValue.GiX', IntToStr(Seed + 41));
    Expect(Debugger, 'Self.FGiColor', 'gicBlue (2)');
    Expect(Debugger, 'Self.FGiSlot.GiTag', IntToStr(Seed + 145));
    Expect(Debugger, 'Self.FGiSlot.GiItem.GiY', IntToStr(Seed + 42));
    ExpectNoMismatch('method of the record instance');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The line of the generic method has code in the routine of each
///   instance of TGiBox: the three of the fixture unit and the Word
///   instance, which the other unit compiles into a section of its own
///   that names the source file of the generic type. These four routines
///   are what a breakpoint on the line holds, and the debugger takes them
///   from the .map as they are. Set before the process exists, the
///   breakpoint keeps the .map address of each routine; slots kept free
///   for later breakpoints limit the routines armed, but one is armed in
///   any case. A line without code has no routine: with the .map loaded a
///   breakpoint that needs an address is refused, one that does not stays
///   without address.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestBreakpointRoutinesOfGenericMethod(AUse64Bit: Boolean);
var
  Armed   : Integer;
  Debugger: TDebugger;
  Expected: TStringList;
  Found   : TStringList;
  Line    : Integer;
  Map     : TMapFileParser;
  Offset  : Integer;
  Routines: TArray<TMapLineRoutine>;
  UnitFile: String;
begin
  Line := MarkerLine(AUse64Bit, 'method', UnitFile);
  Assert.AreEqual(FixtureUnitFile, UnitFile, 'The method is in the unit of the generic type');
  Expected := TStringList.Create;
  Found := TStringList.Create;
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  Debugger := TDebugger.Create;
  try
    Expected.Sorted := True;
    Found.Sorted := True;
    Expected.Add(FixtureUnitName + '.' + Prefix + BoxOfByte + '.GiCount');
    Expected.Add(FixtureUnitName + '.' + Prefix + BoxOfPoint + '.GiCount');
    Expected.Add(FixtureUnitName + '.' + Prefix + BoxOfInt64 + '.GiCount');
    Expected.Add(FixtureOtherName + '.' + Prefix + BoxOfWord + '.GiCount');

    Routines := Map.RoutinesOfSourceLine(UnitFile, Line);
    for var R: TMapLineRoutine in Routines do
    begin
      Found.Add(R.Name);
      Map.ProcNameFromAddr(R.VA, Offset);
      Assert.IsTrue(Offset > 0, 'The line is behind the start of ' + R.Name);
    end;
    Assert.AreEqual(Expected.CommaText, Found.CommaText, 'Routines of the method line');

    Debugger.LoadMapFile(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
    Routines := Debugger.RoutinesOfLine(UnitFile, Line);
    Found.Clear;
    for var R: TMapLineRoutine in Routines do
      Found.Add(R.Name);
    Assert.AreEqual(Expected.CommaText, Found.CommaText, 'Routines of the method line from the debugger');

    Assert.IsTrue(Debugger.SetBreakpoint(UnitFile, Line, False, 1, Armed), 'Breakpoint on the method line');
    Assert.AreEqual(3, Armed, 'One slot stays free');
    Assert.AreEqual(3, Integer(Debugger.Breakpoints.Count), 'One breakpoint per routine armed');
    for var I: Integer := 0 to 2 do
    begin
      Assert.IsNull(Debugger.Breakpoints[I].Address, 'No address before the process exists');
      Assert.IsTrue(Debugger.Breakpoints[I].MapVA = Routines[I].VA, 'The .map address of routine ' + Routines[I].Name);
      Assert.AreEqual(Routines[I].Name, Debugger.Breakpoints[I].RoutineName, 'Routine of breakpoint ' + IntToStr(I));
    end;
    Assert.IsTrue(Debugger.SetBreakpoint(UnitFile, Line, False, 3, Armed), 'The last slot');
    Assert.AreEqual(1, Armed, 'One routine is armed in any case');
    Assert.IsFalse(Debugger.SetBreakpoint(UnitFile, Line, False, 0, Armed), 'All four slots are taken');
    Debugger.ClearAllBreakpoints;

    Assert.AreEqual(0, Integer(Length(Debugger.RoutinesOfLine(UnitFile, 1))), 'Line 1 has no code');
    Assert.IsFalse(Debugger.SetBreakpoint(UnitFile, 1, True, 0, Armed), 'A line without code, the address required');
    Assert.IsTrue(Debugger.SetBreakpoint(UnitFile, 1, False, 0, Armed), 'A line without code, pending');
    Assert.AreEqual(0, Armed, 'No routine armed');
    Assert.AreEqual(1, Integer(Debugger.Breakpoints.Count), 'The breakpoint without address');
    Assert.IsTrue(Debugger.Breakpoints[0].MapVA = 0, 'No .map address');
  finally
    Debugger.Free;
    Map.Free;
    Found.Free;
    Expected.Free;
  end;
end;

/// <summary>
///   The routines of an instance and an operator are routines of the
///   reader. The name of the first starts with the unit of the generic type
///   in braces, that of the second with an ampersand, and neither character
///   used to count as part of a name, so the records were skipped: a stop
///   in such a routine had no locals. Expected are the routines the .map
///   gives for the marker lines, at its start addresses; the line of the
///   generic method belongs to one routine per instance. Self of each is
///   typed as the instance the routine belongs to.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestRoutinesOfInstancesAndOperators(AUse64Bit: Boolean);

  function HasLocal(const AProc: TRsmProc; const AName: String; out ALocal: TRsmLocal): Boolean;
  begin
    for var I: Integer := 0 to AProc.Locals.Count - 1 do
      if SameText(AProc.Locals[I].Name, AName) then
      begin
        ALocal := AProc.Locals[I];
        Exit(True);
      end;
    Result := False;
  end;

  // The reader's routine for every routine the .map lists AMarker's line
  // in; AExpectedCount is the number of such routines.
  function RoutinesOfMarker(AMap: TMapFileParser; const AMarker: String; AExpectedCount: Integer): TArray<Integer>;
  var
    Line    : Integer;
    LineInfo: TMapLineNumber;
    MapName : String;
    Offset  : Integer;
    ProcIdx : Integer;
    RsmName : String;
    Seen    : String;
    Start   : UInt64;
    UnitFile: String;
  begin
    Result := nil;
    Seen := ';';
    Line := MarkerLine(AUse64Bit, AMarker, UnitFile);
    for var J: Integer := 0 to AMap.LineNumbersCnt - 1 do
    begin
      LineInfo := AMap.LineNumberByIndex[J];
      if (LineInfo.LineNumber <> Line) or not SameText(LineInfo.UnitName, FixtureUnitName) then Continue;
      MapName := AMap.ProcNameFromAddr(LineInfo.VA, Offset);
      Start := LineInfo.VA - UInt64(Offset);
      if Pos(Format(';%x;', [Start]), Seen) > 0 then Continue;
      Seen := Seen + Format('%x;', [Start]);
      if not MapName.StartsWith(FixtureUnitName + '.') then
      begin
        FMismatches.Add(Format('%s: the .map names "%s" for the line', [AMarker, MapName]));
        Continue;
      end;
      RsmName := MapName.Substring(Length(FixtureUnitName) + 1);
      ProcIdx := FReader.FindProcByNameAt(RsmName, NativeUInt(Start));
      if ProcIdx < 0 then
        FMismatches.Add(Format('%s: no routine "%s" at the .map address $%x', [AMarker, RsmName, Start]))
      else
        Result := Result + [ProcIdx];
    end;
    if Pos(';', Seen.Substring(1)) = 0 then
      FMismatches.Add(AMarker + ': the .map has no line record for the marker')
    else if Length(Seen.Split([';'], TStringSplitOptions.ExcludeEmpty)) <> AExpectedCount then
      FMismatches.Add(Format('%s: the .map lists the line in %d routine(s), expected %d',
        [AMarker, Length(Seen.Split([';'], TStringSplitOptions.ExcludeEmpty)), AExpectedCount]));
  end;

var
  Desc  : TRsmTypeDescription;
  Local : TRsmLocal;
  Map   : TMapFileParser;
  Proc  : TRsmProc;
  Struct: String;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    // The generic method: the fixture has three instances of the class.
    for var ProcIdx: Integer in RoutinesOfMarker(Map, 'method', 3) do
    begin
      Proc := FReader.Procs[ProcIdx];
      if not Proc.Name.StartsWith(Prefix) then
        FMismatches.Add(Proc.Name + ': does not start with the unit of the generic type in braces');
      if not HasLocal(Proc, 'Self', Local) then
      begin
        FMismatches.Add(Proc.Name + ': no Self');
        Continue;
      end;
      Desc := FReader.DescribeUnitType(Proc.SourceFileIdx, Local.TypeIdx);
      Struct := '';
      if Desc.StructIdx >= 0 then
        Struct := FReader.Classes[Desc.StructIdx].Name;
      // The routine is named after the instance it belongs to.
      if (Struct = '') or (Proc.Name <> Prefix + Struct + '.GiCount') then
        FMismatches.Add(Format('%s: Self is "%s" (struct "%s")', [Proc.Name, Desc.TypeName, Struct]));
      // The name without the braces finds the routine as well.
      if FReader.FindProcByName(Struct + '.GiCount') <> ProcIdx then
        FMismatches.Add(Proc.Name + ': not found under the name without the braces');
    end;
    // The operator.
    for var ProcIdx: Integer in RoutinesOfMarker(Map, 'operator', 1) do
    begin
      Proc := FReader.Procs[ProcIdx];
      if Proc.Name <> 'TGiPoint.&op_Addition' then
        FMismatches.Add('operator: the routine is named "' + Proc.Name + '"');
      for var Name: String in TArray<String>.Create('ALeft', 'ARight', 'LGiSum') do
        if not HasLocal(Proc, Name, Local) then
          FMismatches.Add(Proc.Name + ': no ' + Name);
    end;
    ExpectNoMismatch('routines');
  finally
    Map.Free;
  end;
end;

function TRoutineNameAudit.Summary: String;
begin
  Result := Format('routines with a name beyond an identifier and an address: %d, not in the .map: %d; ' +
    'with brace %d, backtick %d, ampersand %d, parenthesis %d; with parenthesis and no address %d',
    [Checked, Wrong, WithAddress[0], WithAddress[2], WithAddress[3], WithAddress[4], All[4] - WithAddress[4]]);
end;

/// <summary>
///   Compares every routine of the reader whose name holds a character
///   beyond those of an identifier (RoutineNameSpecials) and that has an
///   address with the .map: the .map must list a routine at exactly this
///   address, under this name behind its unit. Routines without an
///   address are counted only. The first ten that differ are kept in
///   FirstWrong.
/// </summary>
function AuditRoutineNames(AReader: TRsmReader; AMap: TMapFileParser): TRoutineNameAudit;
var
  HasAny : Boolean;
  MapName: String;
  Offset : Integer;
  Proc   : TRsmProc;
begin
  Result := Default(TRoutineNameAudit);
  for var I: Integer := 0 to AReader.Procs.Count - 1 do
  begin
    Proc := AReader.Procs[I];
    HasAny := False;
    for var C: Integer := Low(RoutineNameSpecials) to High(RoutineNameSpecials) do
      if Proc.Name.Contains(RoutineNameSpecials[C]) then
      begin
        HasAny := True;
        Inc(Result.All[C]);
        if Proc.SegmentOffset <> 0 then
          Inc(Result.WithAddress[C]);
      end;
    if not HasAny or (Proc.SegmentOffset = 0) then Continue;
    Inc(Result.Checked);
    MapName := AMap.ProcNameFromAddr(Proc.SegmentOffset, Offset);
    if (Offset <> 0) or not MapName.EndsWith('.' + Proc.Name) then
    begin
      Inc(Result.Wrong);
      if Result.Wrong <= 10 then
        Result.FirstWrong := Result.FirstWrong + sLineBreak +
          Format('    %s at $%x: the .map has "%s" + %d', [Proc.Name, Proc.SegmentOffset, MapName, Offset]);
    end;
  end;
end;

/// <summary>
///   Guard for the characters a routine name may hold besides those of an
///   identifier (braces, backtick, ampersand, parentheses): every routine
///   of the reader with such a name and an address is a routine the .map
///   lists at this address under this name behind its unit
///   (AuditRoutineNames). A byte run that only looks like a routine record
///   would have no such entry. A name with parentheses belongs to a type
///   argument that is local to a routine; the fixture has such routines as
///   references only, without an address.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestRoutineNamesMatchMap(AUse64Bit: Boolean);
var
  Audit: TRoutineNameAudit;
  Map  : TMapFileParser;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    Audit := AuditRoutineNames(FReader, Map);
    Writeln(Format('  [%s] %s', [IfThen(AUse64Bit, 'Win64', 'Win32'), Audit.Summary]));
    if Audit.Wrong > 0 then
      FMismatches.Add(Format('%d routines are not in the .map under their name:%s', [Audit.Wrong, Audit.FirstWrong]));
    for var C: Integer := Low(RoutineNameSpecials) to High(RoutineNameSpecials) do
      if (RoutineNameSpecials[C] = '(') or (RoutineNameSpecials[C] = ')') then
      begin
        if Audit.All[C] = 0 then
          FMismatches.Add('No routine has "' + RoutineNameSpecials[C] + '" in its name');
      end
      else if Audit.WithAddress[C] = 0 then
        FMismatches.Add('No routine with an address has "' + RoutineNameSpecials[C] + '" in its name');
    ExpectNoMismatch('routine names');
  finally
    Map.Free;
  end;
end;

/// <summary>
///   A stop in an operator routine shows the parameters and the local of
///   the operator, and its value.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestOperatorLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Names   : String;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['operator']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'operator');
    Names := ';';
    for var Local in Debugger.GetLocals(Debugger.LastThreadHit) do
      Names := Names + Local.Name + ';';
    for var Name: String in TArray<String>.Create('ALeft', 'ARight', 'LGiSum') do
      if not Names.Contains(';' + Name + ';') then
        FMismatches.Add(Format('The locals lack %s: %s', [Name, Names]));
    Expect(Debugger, 'LGiSum', IntToStr(2 * (Seed + 41)));
    ExpectNoMismatch('operator');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Leakage guards for the two widenings that let instances in:
///   (1) HandleUnitTypeEntry accepts third head byte $08 only when the
///       entry name opens with '{' -- every IsInstance entry across the
///       fixture has a brace-prefixed name, and a synthetic $2A entry with
///       third = $08 and a plain name is rejected while its neighbours
///       with third = $00 or a brace name are accepted.
///   (2) FindInstanceStruct checks the generic type's declaring unit in
///       braces against the unit of the listed struct. Both fixture units
///       declare a generic record TGiSameName&lt;T&gt; of their own, with
///       different fields, and instantiate it over Byte. The reader lists
///       one struct per name; the variable of the unit whose struct that
///       is leads to it, and the struct has the fields of that unit's
///       declaration and none of the other's. The variable of the other
///       unit names its own type and leads to no struct.
/// </summary>
procedure TRsmGenericInstanceTests.DoTestInstanceLeakageGuards(AUse64Bit: Boolean);

  procedure CheckSyntheticThirdByteFilter;
  var
    Buf  : TBytes;
    Entry: TRsmUnitTypeEntry;
    Pos  : Integer;
    Scan : TRsmScanner;

    procedure PutBytes(const ABytes: array of Byte);
    begin
      for var B: Byte in ABytes do
      begin
        Buf[Pos] := B;
        Inc(Pos);
      end;
    end;

    procedure PutAscii(const AText: AnsiString);
    begin
      Buf[Pos] := Byte(Length(AText));
      Inc(Pos);
      for var K: Integer := 1 to Length(AText) do
      begin
        Buf[Pos] := Byte(AText[K]);
        Inc(Pos);
      end;
    end;

  begin
    SetLength(Buf, 256);
    FillChar(Buf[0], Length(Buf), 0);
    // Minimal CSH7 header (+15 = $03 Win32).
    Buf[0] := Ord('C'); Buf[1] := Ord('S'); Buf[2] := Ord('H'); Buf[3] := Ord('7');
    Buf[$15] := $03;
    Pos := $20;
    // $70 source-file introducer followed by $00 $64 'System' $00 $00 $00 $63.
    PutBytes([TRsmTag.UNIT_USE_FILE]);
    PutAscii('UnitA.pas');
    PutBytes([$01, $02, $03, $04, $00, TRsmTag.UNIT_USE_INTRO]);
    PutAscii('System');
    PutBytes([$00, $00, $00, TRsmTag.SCOPE_END]);
    // 1. Regular own type (third = $00, number 1 -> varint $02): accepted.
    PutBytes([TRsmTag.TYPE_REGISTRY_TAG]);
    PutAscii('TPlainOk');
    PutBytes([$00, $00, $00, $02]);
    // 2. Real generic instance (third = $08, brace name, number 2 -> varint $04): accepted.
    PutBytes([TRsmTag.TYPE_REGISTRY_TAG]);
    PutAscii('{UnitB}TBox<System.Byte>');
    PutBytes([$00, $00, $08, $04]);
    // 3. Chance hit (third = $08, plain name without '{', number 3 -> varint $06): rejected.
    PutBytes([TRsmTag.TYPE_REGISTRY_TAG]);
    PutAscii('TChanceHit');
    PutBytes([$00, $00, $08, $06]);

    Scan := TRsmScanner.Create;
    try
      Scan.LoadFromBuffer(@Buf[0], Length(Buf));
      Assert.AreEqual(1, Integer(Scan.SourceFiles.Count), 'synthetic source file count');
      if not Scan.UnitTypes.FindTypeByName(0, 'TPlainOk', Entry) or Entry.IsInstance or (Entry.Number <> 1) then
        FMismatches.Add('synthetic plain $2A entry (third=$00) did not register cleanly');
      if not Scan.UnitTypes.FindTypeByName(0, '{UnitB}TBox<System.Byte>', Entry) or not Entry.IsInstance or
         (Entry.Number <> 2) then
        FMismatches.Add('synthetic brace-named $2A entry (third=$08) did not register as an instance');
      if Scan.UnitTypes.FindTypeByName(0, 'TChanceHit', Entry) or Scan.UnitTypes.FindType(0, 3, Entry) then
        FMismatches.Add('synthetic plain-named $2A entry with third=$08 leaked into UnitTypes');
    finally
      Scan.Free;
    end;
  end;

  // The struct a description leads to has the fields its own unit
  // declares and none of those the other unit declares under this name.
  procedure ExpectOwnFields(const AWhat: String; const ADesc: TRsmTypeDescription;
    const AOwn, AForeign: array of String);
  var
    Names: String;
  begin
    if ADesc.StructIdx < 0 then Exit;
    Names := ';';
    for var M: Integer := 0 to FReader.Classes[ADesc.StructIdx].Members.Count - 1 do
      Names := Names + FReader.Classes[ADesc.StructIdx].Members[M].Name + ';';
    for var Own: String in AOwn do
      if not Names.Contains(';' + Own + ';') then
        FMismatches.Add(Format('%s: its struct lacks %s, it lists %s', [AWhat, Own, Names]));
    for var Foreign: String in AForeign do
      if Names.Contains(';' + Foreign + ';') then
        FMismatches.Add(Format('%s: its struct lists %s, a field of the other unit''s type', [AWhat, Foreign]));
  end;

var
  DescFirst : TRsmTypeDescription;
  DescOther : TRsmTypeDescription;
  Entry     : TRsmUnitTypeEntry;
  First, EndIdx: Integer;
  InstanceEntries: Integer;
  Name      : String;
begin
  CheckSyntheticThirdByteFilter;

  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  InstanceEntries := 0;
  for var U: Integer := 0 to FReader.Scanner.SourceFiles.Count - 1 do
    if FReader.Scanner.UnitTypes.TypeRange(U, First, EndIdx) then
      for var I: Integer := First to EndIdx - 1 do
      begin
        Entry := FReader.Scanner.UnitTypes.TypeAt(I);
        if not Entry.IsInstance then Continue;
        Inc(InstanceEntries);
        Name := FReader.Scanner.UnitTypes.NameAt(Entry.RecordPos);
        if not Name.StartsWith('{') or (Name.IndexOf('}') <= 1) then
          FMismatches.Add(Format('unit %d type #%d marked IsInstance with non-brace name "%s"',
            [U, Entry.Number, Name]));
      end;
  if InstanceEntries = 0 then
    FMismatches.Add('no IsInstance entries found across the fixture');

  // Cross-unit same-name generic guard: both fixture units declare their
  // own TGiSameName<T> and instantiate TGiSameName<Byte>. Only one struct
  // of that bare name is listed in Classes; the other unit's variable must
  // NOT bind to the foreign unit's struct layout.
  DescFirst := DescribeLocal('GiLocals', 'LGiSame');
  DescOther := DescribeLocal('GenericInstancesOtherProbe', 'LGioSame');
  if not DescFirst.Located or (DescFirst.TypeName <> Prefix + SameOfByte) then
    FMismatches.Add('LGiSame: unexpected declared type "' + DescFirst.TypeName + '"');
  if not DescOther.Located or (DescOther.TypeName <> OtherPrefix + SameOfByte) then
    FMismatches.Add('LGioSame: unexpected declared type "' + DescOther.TypeName + '"');
  if (DescFirst.StructIdx >= 0) and (DescFirst.StructIdx = DescOther.StructIdx) then
    FMismatches.Add('Both units'' TGiSameName<Byte>, two different types, lead to one struct')
  else if (DescFirst.StructIdx < 0) and (DescOther.StructIdx < 0) then
    FMismatches.Add('Neither TGiSameName<Byte> leads to the struct listed under the name');
  ExpectOwnFields('LGiSame', DescFirst, ['GiFirstA', 'GiFirstB'], ['GioOtherOnly']);
  ExpectOwnFields('LGioSame', DescOther, ['GioOtherOnly'], ['GiFirstA', 'GiFirstB']);

  ExpectNoMismatch('leakage guards');
end;

procedure TRsmGenericInstanceTests.TestInstanceIsATypeOfItsUnit32;
begin
  DoTestInstanceIsATypeOfItsUnit(False);
end;

procedure TRsmGenericInstanceTests.TestInstanceDefinitionNamesGenericAndArguments32;
begin
  DoTestInstanceDefinitionNamesGenericAndArguments(False);
end;

procedure TRsmGenericInstanceTests.TestInstanceFieldLayout32;
begin
  DoTestInstanceFieldLayout(False);
end;

procedure TRsmGenericInstanceTests.TestInstanceFieldTypes32;
begin
  DoTestInstanceFieldTypes(False);
end;

procedure TRsmGenericInstanceTests.TestVariablesOfInstanceTypes32;
begin
  DoTestVariablesOfInstanceTypes(False);
end;

procedure TRsmGenericInstanceTests.TestInstancesLive32;
begin
  DoTestInstancesLive(False, True);
end;

procedure TRsmGenericInstanceTests.TestInstancesLiveRsmOnly32;
begin
  DoTestInstancesLive(False, False);
end;

procedure TRsmGenericInstanceTests.TestGenericMethodLive32;
begin
  DoTestGenericMethodLive(False, True);
end;

procedure TRsmGenericInstanceTests.TestGenericMethodLiveRsmOnly32;
begin
  DoTestGenericMethodLive(False, False);
end;

procedure TRsmGenericInstanceTests.TestRoutinesOfInstancesAndOperators32;
begin
  DoTestRoutinesOfInstancesAndOperators(False);
end;

procedure TRsmGenericInstanceTests.TestRoutineNamesMatchMap32;
begin
  DoTestRoutineNamesMatchMap(False);
end;

procedure TRsmGenericInstanceTests.TestOperatorLive32;
begin
  DoTestOperatorLive(False, True);
end;

procedure TRsmGenericInstanceTests.TestOperatorLiveRsmOnly32;
begin
  DoTestOperatorLive(False, False);
end;

procedure TRsmGenericInstanceTests.TestInstanceLeakageGuards32;
begin
  DoTestInstanceLeakageGuards(False);
end;

procedure TRsmGenericInstanceTests.TestBreakpointRoutinesOfGenericMethod32;
begin
  DoTestBreakpointRoutinesOfGenericMethod(False);
end;

{$IFDEF CPUX64}
procedure TRsmGenericInstanceTests.TestRoutinesOfInstancesAndOperators64;
begin
  DoTestRoutinesOfInstancesAndOperators(True);
end;

procedure TRsmGenericInstanceTests.TestRoutineNamesMatchMap64;
begin
  DoTestRoutineNamesMatchMap(True);
end;

procedure TRsmGenericInstanceTests.TestOperatorLive64;
begin
  DoTestOperatorLive(True, True);
end;

procedure TRsmGenericInstanceTests.TestOperatorLiveRsmOnly64;
begin
  DoTestOperatorLive(True, False);
end;

procedure TRsmGenericInstanceTests.TestInstanceIsATypeOfItsUnit64;
begin
  DoTestInstanceIsATypeOfItsUnit(True);
end;

procedure TRsmGenericInstanceTests.TestInstanceDefinitionNamesGenericAndArguments64;
begin
  DoTestInstanceDefinitionNamesGenericAndArguments(True);
end;

procedure TRsmGenericInstanceTests.TestInstanceFieldLayout64;
begin
  DoTestInstanceFieldLayout(True);
end;

procedure TRsmGenericInstanceTests.TestInstanceFieldTypes64;
begin
  DoTestInstanceFieldTypes(True);
end;

procedure TRsmGenericInstanceTests.TestVariablesOfInstanceTypes64;
begin
  DoTestVariablesOfInstanceTypes(True);
end;

procedure TRsmGenericInstanceTests.TestInstancesLive64;
begin
  DoTestInstancesLive(True, True);
end;

procedure TRsmGenericInstanceTests.TestInstancesLiveRsmOnly64;
begin
  DoTestInstancesLive(True, False);
end;

procedure TRsmGenericInstanceTests.TestGenericMethodLive64;
begin
  DoTestGenericMethodLive(True, True);
end;

procedure TRsmGenericInstanceTests.TestGenericMethodLiveRsmOnly64;
begin
  DoTestGenericMethodLive(True, False);
end;

procedure TRsmGenericInstanceTests.TestInstanceLeakageGuards64;
begin
  DoTestInstanceLeakageGuards(True);
end;

procedure TRsmGenericInstanceTests.TestBreakpointRoutinesOfGenericMethod64;
begin
  DoTestBreakpointRoutinesOfGenericMethod(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmGenericInstanceTests);

end.
