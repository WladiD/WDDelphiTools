// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.TypeIndex;

// Pins for what the debugger does with the type number of a variable
// beyond enums and built-in types, and for which variable a name stands
// (DPT.Rsm.Format.md, type index of a unit, and unit-level variables).
//
// The fixtures DebugTarget.TypeIndex.pas, DebugTarget.TypeIndex.Other.pas
// and DebugTarget.TypeIndex.Third.pas declare unit-level variables of the
// same name with different types, frame locals named like a unit-level
// variable of another unit, and variables of a record, a class, an enum
// and two pointer types of another unit. Breakpoint lines are looked up
// through the
// "// TI-BP: <name>" marker comments; the expected values follow from the
// arguments TypeIndexProbe passes (the *Seed constants below).

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  mormot.core.collections,

  DPT.Debugger,
  DPT.MapFileParser,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.TypeDefs;

type

  /// <summary>
  ///   What the type indices of a group of variables resolve to
  ///   (TRsmReader.DescribeUnitType).
  /// </summary>
  TTypeIndexKinds = record
    Total      : Integer;
    /// The index could not be read in the numbering of its unit.
    Unresolved : Integer;
    /// Read, but not followed to the unit that declares the type.
    NotLocated : Integer;
    /// Located: a class, record or interface discovered in that unit.
    Struct     : Integer;
    /// Located: a pointer type whose record is known.
    PointerToRecord: Integer;
    /// Located: an enumerated type.
    Enum       : Integer;
    /// Located, none of the above (built-in types, sets, arrays, ...).
    Other      : Integer;
    /// Resolved, and the index leads to no type definition
    /// (TRsmReader.TryGetTypeDef): nothing says how to read such a value.
    NoDefinition: Integer;
    /// Those of them whose type has a name at least.
    NoDefinitionNamed: Integer;
    /// The first of them: routine or unit, variable, type name.
    NoDefinitionExamples: String;
    function Summary: String;
  end;

  /// <summary>
  ///   Result of AuditTypeIndexConsumers: the variables with static
  ///   storage of a symbol file, how their names repeat, how their
  ///   addresses agree with the .map, and what the type indices of
  ///   variables and locals resolve to.
  /// </summary>
  TTypeIndexAudit = record
    /// All of them; RoutineConsts of those are typed constants local to a
    /// routine, RoutineKnown the ones whose routine the stream identified.
    UnitVars           : Integer;
    RoutineConsts      : Integer;
    RoutineKnown       : Integer;
    /// Distinct names that more than one unit declares, and the variables
    /// that carry such a name.
    NamesInSeveralUnits: Integer;
    VarsOfSuchNames    : Integer;
    /// Variables whose unit has an earlier record of the same name.
    SameUnitRepeats    : Integer;
    /// Unit-level variables whose qualified name the .map lists; of
    /// those, how many differ from the .map address by the shared
    /// constant AddressDelta.
    MapKnown           : Integer;
    MapAgree           : Integer;
    AddressDelta       : Int64;
    FirstDisagreement  : String;
    /// The same for the constants local to routines, and how many of
    /// them have a qualified name the .map lists more than once: the .map
    /// puts them under their unit's name, so it cannot tell two of one
    /// name apart, nor one named like a routine of the unit from that
    /// routine.
    ConstMapKnown      : Integer;
    ConstMapAgree      : Integer;
    ConstMapRepeated   : Integer;
    /// The first constants whose routine the stream did not identify.
    FirstUnclaimed     : String;
    UnitVarTypes       : TTypeIndexKinds;
    LocalTypes         : TTypeIndexKinds;
    function Summary: String;
  end;

function AuditTypeIndexConsumers(AReader: TRsmReader; AMap: TMapFileParser): TTypeIndexAudit;

type

  [TestFixture]
  TRsmTypeIndexTests = class
  private
    FMismatches: TStringList;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectStartsWith(ADebugger: TDebugger; const AName, APrefix: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
    function  ResolveExePath(AUse64Bit: Boolean): String;
    function  StartSession(AUse64Bit: Boolean; const AMarkers: array of String): TDebugger;
    function  TryEvaluate(ADebugger: TDebugger; const AName: String): String;
    procedure WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
    procedure DoTestSameNamedUnitVariablesLive(AUse64Bit: Boolean);
    procedure DoTestFrameLocalsOfOtherRoutinesLive(AUse64Bit: Boolean);
    procedure DoTestVariablesOfForeignTypesLive(AUse64Bit: Boolean);
    procedure DoTestRoutineLocalConstantsLive(AUse64Bit: Boolean);
    procedure DoTestUnitVariableLookup(AUse64Bit: Boolean);
    procedure DoTestRoutineLocalConstants(AUse64Bit: Boolean);
    procedure DoTestDeclaredTypeOfVariables(AUse64Bit: Boolean);
    procedure DoTestTypeIndexAudit(AUse64Bit: Boolean);
    procedure ExpectFailure(ADebugger: TDebugger; const AName: String; const AHintParts: array of String);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestSameNamedUnitVariablesLive32;
    [Test]
    procedure TestFrameLocalsOfOtherRoutinesLive32;
    [Test]
    procedure TestVariablesOfForeignTypesLive32;
    [Test]
    procedure TestRoutineLocalConstantsLive32;
    [Test]
    procedure TestUnitVariableLookup32;
    [Test]
    procedure TestRoutineLocalConstants32;
    [Test]
    procedure TestDeclaredTypeOfVariables32;
    [Test]
    procedure TestTypeIndexAudit32;
    {$IFDEF CPUX64}
    [Test]
    procedure TestUnitVariableLookup64;
    [Test]
    procedure TestRoutineLocalConstants64;
    [Test]
    procedure TestDeclaredTypeOfVariables64;
    [Test]
    procedure TestTypeIndexAudit64;
    [Test]
    procedure TestSameNamedUnitVariablesLive64;
    [Test]
    procedure TestFrameLocalsOfOtherRoutinesLive64;
    [Test]
    procedure TestVariablesOfForeignTypesLive64;
    [Test]
    procedure TestRoutineLocalConstantsLive64;
    {$ENDIF}
  end;

implementation

const
  FixtureUnitFile  = 'DebugTarget.TypeIndex.pas';
  FixtureOtherFile = 'DebugTarget.TypeIndex.Other.pas';
  FixtureThirdFile = 'DebugTarget.TypeIndex.Third.pas';
  FixtureUnit      = 'DebugTarget.TypeIndex';
  FixtureOtherUnit = 'DebugTarget.TypeIndex.Other';
  FixtureThirdUnit = 'DebugTarget.TypeIndex.Third';
  ProgramUnit      = 'DebugTarget';
  PauseTimeoutMs   = 10000;
  // The arguments TypeIndexProbe passes.
  InitSeed        = 40;   // TiInit
  OtherSeed       = 7;    // TypeIndexOtherProbe -> TioGlobals; TioShadowLocals gets OtherSeed + 2
  ThirdSeed       = 3;    // TypeIndexThirdProbe
  ShadowSeed      = 5;    // TiShadowLocals
  LocalsSeed      = 20;   // TiLocals
  ConstFirstSeed  = 8;    // TiConstFirst
  ConstSecondSeed = 9;    // TiConstSecond
  ConstOuterSeed  = 11;   // TiConstOuter; TiConstNested gets ConstOuterSeed + 1
  ColorNames: array[0..2] of String = ('tiocRed', 'tiocGreen', 'tiocBlue');

function ColorText(AOrdinal: Integer): String;
begin
  Result := Format('%s (%d)', [ColorNames[AOrdinal], AOrdinal]);
end;

{ TTypeIndexKinds }

function TTypeIndexKinds.Summary: String;
begin
  Result := Format('%d: struct %d, pointer to record %d, enum %d, other %d; ' +
    'declaration not located %d, index not resolved %d, without a type definition %d',
    [Total, Struct, PointerToRecord, Enum, Other, NotLocated, Unresolved, NoDefinition]);
  if NoDefinitionExamples <> '' then
    Result := Result + ' (' + NoDefinitionExamples.Trim + ')';
end;

{ TTypeIndexAudit }

function TTypeIndexAudit.Summary: String;
begin
  Result := Format('variables with static storage %d, of them constants local to a routine %d ' +
    '(routine identified %d); %d names in several units (%d variables), %d repeats within a unit',
    [UnitVars, RoutineConsts, RoutineKnown, NamesInSeveralUnits, VarsOfSuchNames,
     SameUnitRepeats]) + sLineBreak +
    Format('      unit-level in the .map %d, same address %d (delta $%x); routine constants in the .map %d, ' +
    'same address %d, name listed more than once %d',
    [MapKnown, MapAgree, AddressDelta, ConstMapKnown, ConstMapAgree, ConstMapRepeated]) + sLineBreak +
    '      types of unit-level variables ' + UnitVarTypes.Summary + sLineBreak +
    '      types of parameters and locals ' + LocalTypes.Summary;
end;

/// <summary>
///   Counts, over a whole symbol file, what the consumers of the type
///   index and of the unit-level variables can rely on: how many variable
///   names more than one unit declares (a bare name then needs the unit of
///   the paused routine), whether a variable's own address is the one the
///   .map lists under its qualified name (AMap may be nil), and what the
///   type indices of unit-level variables and of the parameters and locals
///   of all routines resolve to in the numbering of their unit.
/// </summary>
function AuditTypeIndexConsumers(AReader: TRsmReader; AMap: TMapFileParser): TTypeIndexAudit;
const
  KindUnresolved = 1;
  KindNotLocated = 2;
  KindStruct     = 3;
  KindPointer    = 4;
  KindEnum       = 5;
  KindOther      = 6;
  KindMask       = $0F;
  /// Set beside the kind: the index leads to no type definition.
  NoDefinitionBit = $80;
var
  Cache: IKeyValue<UInt64, Byte>;

  procedure Count(var AKinds: TTypeIndexKinds; ASourceFileIdx: Integer; ATypeIdx: UInt32;
    const AOwner, AName: String);
  var
    Def     : TRsmTypeDef;
    DefUnit : Integer;
    Desc    : TRsmTypeDescription;
    Key     : UInt64;
    Kind    : Byte;
    TypeName: String;
  begin
    if ATypeIdx = 0 then Exit;
    Inc(AKinds.Total);
    Key := (UInt64(UInt32(ASourceFileIdx + 1)) shl 32) or ATypeIdx;
    if not Cache.TryGetValue(Key, Kind) then
    begin
      Desc := AReader.DescribeUnitType(ASourceFileIdx, ATypeIdx);
      if Desc.Origin = tioUnknown then
        Kind := KindUnresolved
      else if not Desc.Located then
        Kind := KindNotLocated
      else if Desc.StructIdx >= 0 then
        Kind := KindStruct
      else if Desc.PointerTargetIdx >= 0 then
        Kind := KindPointer
      else if AReader.ClassifyEnumTypeIndex(ASourceFileIdx, ATypeIdx) = eaEnum then
        Kind := KindEnum
      else
        Kind := KindOther;
      if (Kind <> KindUnresolved) and (not AReader.TryGetTypeDef(ASourceFileIdx, ATypeIdx, DefUnit, Def)) then
        Kind := Kind or NoDefinitionBit;
      Cache.Add(Key, Kind);
    end;
    if (Kind and NoDefinitionBit) <> 0 then
    begin
      Inc(AKinds.NoDefinition);
      TypeName := AReader.DescribeUnitType(ASourceFileIdx, ATypeIdx).TypeName;
      if TypeName <> '' then
        Inc(AKinds.NoDefinitionNamed);
      if AKinds.NoDefinition <= 8 then
        AKinds.NoDefinitionExamples := AKinds.NoDefinitionExamples + Format(' %s / %s: type index $%x, "%s";',
          [AOwner, AName, ATypeIdx, TypeName]);
    end;
    case Kind and KindMask of
      KindUnresolved: Inc(AKinds.Unresolved);
      KindNotLocated: Inc(AKinds.NotLocated);
      KindStruct    : Inc(AKinds.Struct);
      KindPointer   : Inc(AKinds.PointerToRecord);
      KindEnum      : Inc(AKinds.Enum);
    else
      Inc(AKinds.Other);
    end;
  end;

var
  Agrees    : Boolean;
  DeltaKnown: Boolean;
  I         : Integer;
  MapVa     : UInt64;
  MapVas    : TArray<UInt64>;
  Prev      : Integer;
  Proc      : TRsmProc;
  SameUnit  : Boolean;
  Several   : Boolean;
  SrcFiles  : IList<TRsmSourceFile>;
  V         : TRsmUnitVariable;
  Variables : IList<TRsmUnitVariable>;
begin
  Result := Default(TTypeIndexAudit);
  Cache := Collections.NewPlainKeyValue<UInt64, Byte>;
  Variables := AReader.UnitVariables;
  SrcFiles := AReader.SourceFiles;
  DeltaKnown := False;
  for I := 0 to Variables.Count - 1 do
  begin
    V := Variables[I];
    Inc(Result.UnitVars);
    if V.OwnerNumber <> 0 then
      Inc(Result.RoutineConsts);
    if V.ScopeProcOffset <> 0 then
      Inc(Result.RoutineKnown)
    else if (V.OwnerNumber <> 0) and (Length(Result.FirstUnclaimed) < 400) and
            (V.SourceFileIdx >= 0) and (V.SourceFileIdx < SrcFiles.Count) then
      Result.FirstUnclaimed := Result.FirstUnclaimed + Format('[%s.%s inside #%d] ',
        [SrcFiles[V.SourceFileIdx].UnitName, V.Name, V.OwnerNumber]);
    // An earlier record of the same name in the same unit.
    SameUnit := False;
    Prev := V.PrevSameName;
    while Prev >= 0 do
    begin
      if Variables[Prev].SourceFileIdx = V.SourceFileIdx then
        SameUnit := True;
      Prev := Variables[Prev].PrevSameName;
    end;
    if SameUnit then
      Inc(Result.SameUnitRepeats);
    Count(Result.UnitVarTypes, V.SourceFileIdx, V.TypeIdx, 'unit variable', V.Name);
    if (AMap <> nil) and (V.SourceFileIdx >= 0) and (V.SourceFileIdx < SrcFiles.Count) then
    begin
      // The .map can list a qualified name more than once (a routine or
      // a compiler-made symbol of the same name); the variable agrees
      // with the .map when one of the entries is its address.
      MapVas := AMap.VAsFromUnitAndProcName(SrcFiles[V.SourceFileIdx].UnitName, V.Name);
      if Length(MapVas) = 0 then Continue;
      if not DeltaKnown then
      begin
        // Taken from the first unit-level variable the .map names once.
        if (V.OwnerNumber <> 0) or (Length(MapVas) <> 1) then Continue;
        Result.AddressDelta := Int64(V.Address) - Int64(MapVas[0]);
        DeltaKnown := True;
      end;
      Agrees := False;
      for MapVa in MapVas do
        if Int64(V.Address) - Int64(MapVa) = Result.AddressDelta then
          Agrees := True;
      if V.OwnerNumber = 0 then
      begin
        Inc(Result.MapKnown);
        if Agrees then
          Inc(Result.MapAgree)
        else if Length(Result.FirstDisagreement) < 600 then
          Result.FirstDisagreement := Result.FirstDisagreement + Format('[%s.%s: record $%x, .map $%x] ',
            [SrcFiles[V.SourceFileIdx].UnitName, V.Name, V.Address, MapVas[0]]);
      end
      else
      begin
        Inc(Result.ConstMapKnown);
        if Agrees then
          Inc(Result.ConstMapAgree);
        if Length(MapVas) > 1 then
          Inc(Result.ConstMapRepeated);
      end;
    end;
  end;
  // Names several units declare: walk each name's chain once, from its
  // last variable.
  for I := Variables.Count - 1 downto 0 do
  begin
    V := Variables[I];
    if AReader.Scanner.LastUnitVariableNamed(V.Name) <> I then Continue;
    Several := False;
    Prev := V.PrevSameName;
    while Prev >= 0 do
    begin
      if Variables[Prev].SourceFileIdx <> V.SourceFileIdx then
        Several := True;
      Prev := Variables[Prev].PrevSameName;
    end;
    if not Several then Continue;
    Inc(Result.NamesInSeveralUnits);
    Inc(Result.VarsOfSuchNames);
    Prev := V.PrevSameName;
    while Prev >= 0 do
    begin
      Inc(Result.VarsOfSuchNames);
      Prev := Variables[Prev].PrevSameName;
    end;
  end;
  for I := 0 to AReader.Procs.Count - 1 do
  begin
    Proc := AReader.Procs[I];
    if Proc.Locals = nil then Continue;
    for var L: Integer := 0 to Proc.Locals.Count - 1 do
      Count(Result.LocalTypes, Proc.SourceFileIdx, Proc.Locals[L].TypeIdx, Proc.Name, Proc.Locals[L].Name);
  end;
end;

{ TRsmTypeIndexTests }

procedure TRsmTypeIndexTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TRsmTypeIndexTests.TearDown;
begin
  FreeAndNil(FMismatches);
end;

function TRsmTypeIndexTests.ResolveExePath(AUse64Bit: Boolean): String;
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
///   "// TI-BP: AMarker" comment, and the fixture unit it stands in.
/// </summary>
function TRsmTypeIndexTests.MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
const
  Files: array[0..2] of String = (FixtureUnitFile, FixtureOtherFile, FixtureThirdFile);
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  AUnitFile := '';
  Suffix := '// TI-BP: ' + AMarker;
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
///   debugger.
/// </summary>
function TRsmTypeIndexTests.StartSession(AUse64Bit: Boolean; const AMarkers: array of String): TDebugger;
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
procedure TRsmTypeIndexTests.WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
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
function TRsmTypeIndexTests.TryEvaluate(ADebugger: TDebugger; const AName: String): String;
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
procedure TRsmTypeIndexTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
begin
  Actual := TryEvaluate(ADebugger, AName);
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
end;

procedure TRsmTypeIndexTests.ExpectStartsWith(ADebugger: TDebugger; const AName, APrefix: String);
var
  Actual: String;
begin
  Actual := TryEvaluate(ADebugger, AName);
  if not Actual.StartsWith(APrefix) then
    FMismatches.Add(Format('%s: expected "%s...", got "%s"', [AName, APrefix, Actual]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName fails with a hint that
///   contains every one of AHintParts.
/// </summary>
procedure TRsmTypeIndexTests.ExpectFailure(ADebugger: TDebugger; const AName: String;
  const AHintParts: array of String);
var
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
begin
  EvalType := '';
  if ADebugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint) then
  begin
    FMismatches.Add(Format('%s: expected a failure, got "%s"', [AName, EvalValue]));
    Exit;
  end;
  for var Part in AHintParts do
    if not EvalHint.Contains(Part) then
      FMismatches.Add(Format('%s: hint lacks "%s": %s', [AName, Part, EvalHint]));
end;

/// <summary>
///   Fails with every mismatch noted since the last call.
/// </summary>
procedure TRsmTypeIndexTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   GTiShared and GTiHidden are declared by both fixture units with
///   different types. A bare name stands for the variable of the unit the
///   paused routine belongs to; the unit name in front of it picks the
///   other one. GTiOnlyOther is a variable the unit only imports, TiTotal
///   and TiCounter are a unit-level variable in one unit and a frame local
///   of some routine in the other.
/// </summary>
procedure TRsmTypeIndexTests.DoTestSameNamedUnitVariablesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, ['other-globals', 'third', 'globals']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'other-globals');
    Expect(Debugger, 'GTiPicked', ColorText(OtherSeed mod 2));
    // A field chain that starts with a variable qualified by its unit.
    Expect(Debugger, FixtureUnit + '.GTiPair.TiRight', IntToStr(InitSeed + 6));
    Expect(Debugger, FixtureUnit + '.GTiPoint.TioY', IntToStr(InitSeed + 4));
    Expect(Debugger, 'GTiShared', 'shared' + IntToStr(OtherSeed));
    ExpectStartsWith(Debugger, 'GTiHidden', IntToStr(OtherSeed) + FormatSettings.Invariant.DecimalSeparator + '5');
    Expect(Debugger, 'GTiOnlyOther', ColorText(OtherSeed mod 3));
    Expect(Debugger, 'TiTotal', ColorText((OtherSeed + 1) mod 3));
    Expect(Debugger, 'TiCounter', IntToStr(InitSeed + 2));
    Expect(Debugger, FixtureUnit + '.GTiShared', IntToStr(InitSeed));
    Expect(Debugger, FixtureUnit + '.GTiHidden', IntToStr(InitSeed + 1));
    Expect(Debugger, FixtureOtherUnit + '.GTiShared', 'shared' + IntToStr(OtherSeed));
    ExpectNoMismatch('other-globals (a routine of ' + FixtureOtherUnit + ')');

    // The third unit declares GTiPicked itself and refers to nothing of
    // the other two: GTiShared, which both of them declare, cannot be
    // bound from here, GTiPair (one declaration) can. GTiOnlyOther is a
    // typed constant of the paused routine here; the unit name in front
    // of it reaches the variable of the other unit.
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'third');
    Expect(Debugger, 'GTiPicked', IntToStr(ThirdSeed * 1000));
    Expect(Debugger, 'GTiPair.TiRight', IntToStr(InitSeed + 6));
    Expect(Debugger, 'GTiOnlyOther', IntToStr(ThirdSeed + 300));
    Expect(Debugger, FixtureOtherUnit + '.GTiOnlyOther', ColorText(OtherSeed mod 3));
    ExpectFailure(Debugger, 'GTiShared', [FixtureUnit + '.GTiShared', FixtureOtherUnit + '.GTiShared']);
    ExpectFailure(Debugger, 'GTiHidden', [FixtureUnit + '.GTiHidden', FixtureOtherUnit + '.GTiHidden']);
    Expect(Debugger, FixtureUnit + '.GTiShared', IntToStr(InitSeed));
    Expect(Debugger, FixtureOtherUnit + '.GTiPicked', ColorText(OtherSeed mod 2));
    ExpectNoMismatch('third (a routine of ' + FixtureThirdUnit + ')');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'globals');
    // This unit refers to the GTiPicked of the other unit, not to the one
    // of the third unit.
    Expect(Debugger, 'GTiPicked', ColorText(OtherSeed mod 2));
    Expect(Debugger, FixtureThirdUnit + '.GTiPicked', IntToStr(ThirdSeed * 1000));
    Expect(Debugger, 'GTiShared', IntToStr(InitSeed));
    Expect(Debugger, 'GTiHidden', IntToStr(InitSeed + 1));
    Expect(Debugger, 'TiCounter', IntToStr(InitSeed + 2));
    Expect(Debugger, 'GTiOnlyOther', ColorText(OtherSeed mod 3));
    Expect(Debugger, 'TiTotal', ColorText((OtherSeed + 1) mod 3));
    Expect(Debugger, FixtureOtherUnit + '.GTiShared', 'shared' + IntToStr(OtherSeed));
    ExpectStartsWith(Debugger, FixtureOtherUnit + '.GTiHidden',
      IntToStr(OtherSeed) + FormatSettings.Invariant.DecimalSeparator + '5');
    Expect(Debugger, FixtureUnit + '.GTiShared', IntToStr(InitSeed));
    ExpectNoMismatch('globals (a routine of ' + FixtureUnit + ')');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A local of the paused routine wins over a unit-level variable of the
///   same name; a local of ANOTHER routine does not take part at all.
/// </summary>
procedure TRsmTypeIndexTests.DoTestFrameLocalsOfOtherRoutinesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, ['other-shadow', 'shadow']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'other-shadow');
    Expect(Debugger, 'TiCounter', 'other' + IntToStr(OtherSeed + 2));
    Expect(Debugger, 'TiTotal', ColorText((OtherSeed + 1) mod 3));
    Expect(Debugger, FixtureUnit + '.TiCounter', IntToStr(InitSeed + 2));
    ExpectNoMismatch('other-shadow');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'shadow');
    Expect(Debugger, 'TiTotal', IntToStr(ShadowSeed * 3));
    Expect(Debugger, 'TiCounter', IntToStr(InitSeed + 2));
    Expect(Debugger, FixtureOtherUnit + '.TiTotal', ColorText((OtherSeed + 1) mod 3));
    ExpectNoMismatch('shadow');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A typed constant local to a routine has static storage and a record
///   like a unit-level variable. Two routines of one unit each declare a
///   TiKept: the name stands for the one of the routine the thread is
///   paused in, not for the first one the unit holds. A nested routine
///   sees its own constant and the one of the routine around it.
/// </summary>
procedure TRsmTypeIndexTests.DoTestRoutineLocalConstantsLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, ['const-first', 'const-second', 'const-nested', 'const-outer']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'const-first');
    Expect(Debugger, 'TiKept', IntToStr(ConstFirstSeed + 100));
    ExpectNoMismatch('const-first');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'const-second');
    Expect(Debugger, 'TiKept', IntToStr(ConstSecondSeed + 200));
    Expect(Debugger, FixtureUnit + '.TiKept', IntToStr(ConstSecondSeed + 200));
    ExpectNoMismatch('const-second');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'const-nested');
    Expect(Debugger, 'TiNestedKept', IntToStr(ConstOuterSeed + 1 + 400));
    Expect(Debugger, 'TiOuterKept', IntToStr(ConstOuterSeed + 300));
    ExpectNoMismatch('const-nested');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'const-outer');
    Expect(Debugger, 'TiOuterKept', IntToStr(ConstOuterSeed + 300));
    Expect(Debugger, 'TiNestedKept', IntToStr(ConstOuterSeed + 1 + 400));
    ExpectNoMismatch('const-outer');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Locals and unit-level variables whose type is a record, a class, an
///   enum or a pointer type of another unit, and a record of the unit
///   itself: the whole name says what it is, a field behind it is found in
///   the declared type. TTioWide has fields of the same names as TTioPoint
///   at other offsets, so the field name does not single out the record a
///   pointer leads to. A variable of a procedural type is the counterpart:
///   its declaration is known and names nothing evaluate can format.
/// </summary>
procedure TRsmTypeIndexTests.DoTestVariablesOfForeignTypesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;

  procedure ExpectTypeName(const ALocal, ATypeName: String);
  begin
    for var I: Integer := 0 to High(Locals) do
      if SameText(Locals[I].Name, ALocal) then
      begin
        if Locals[I].TypeName <> ATypeName then
          FMismatches.Add(Format('type name of %s: expected "%s", got "%s"', [ALocal, ATypeName, Locals[I].TypeName]));
        Exit;
      end;
    FMismatches.Add(ALocal + ' missing in get_locals');
  end;

begin
  Debugger := StartSession(AUse64Bit, ['locals']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'locals');
    ExpectStartsWith(Debugger, 'LTiPoint', 'record TTioPoint ');
    ExpectStartsWith(Debugger, 'LTiPair', 'record TTiPair ');
    ExpectStartsWith(Debugger, 'LTiShape', 'TTioShape @ ');
    Expect(Debugger, 'LTiColor', ColorText(LocalsSeed mod 3));
    Expect(Debugger, 'LTiPoint.TioX', IntToStr(LocalsSeed + 3));
    Expect(Debugger, 'LTiPoint.TioY', IntToStr(LocalsSeed + 4));
    Expect(Debugger, 'LTiPair.TiRight', IntToStr(LocalsSeed + 2));
    Expect(Debugger, 'LTiPtr.TioX', IntToStr(LocalsSeed + 3));
    Expect(Debugger, 'LTiPtr.TioY', IntToStr(LocalsSeed + 4));
    Expect(Debugger, 'LTiRef.TioX', IntToStr(InitSeed + 3));
    Expect(Debugger, 'LTiRef.TioY', IntToStr(InitSeed + 4));
    Expect(Debugger, 'LTiShape.FTioSides', IntToStr(LocalsSeed + 5));
    Expect(Debugger, 'LTiShape.FTioColor', ColorText(LocalsSeed mod 3));
    ExpectStartsWith(Debugger, 'GTiPoint', 'record TTioPoint ');
    ExpectStartsWith(Debugger, 'GTiPair', 'record TTiPair ');
    ExpectStartsWith(Debugger, 'GTiShape', 'TTioShape @ ');
    Expect(Debugger, 'GTiPoint.TioY', IntToStr(InitSeed + 4));
    Expect(Debugger, 'GTiPair.TiRight', IntToStr(InitSeed + 6));
    Expect(Debugger, 'GTiShape.FTioSides', IntToStr(InitSeed + 7));
    Expect(Debugger, 'GTiShape.FTioColor', ColorText(2));
    // A record whose first field is an object reference is still a record.
    ExpectStartsWith(Debugger, 'LTiHolder', 'record TTiHolder ');
    Expect(Debugger, 'LTiHolder.TiCount', IntToStr(LocalsSeed + 6));
    Expect(Debugger, 'LTiHolder.TiShape.FTioSides', IntToStr(LocalsSeed + 5));
    // A unit-level variable of a pointer type.
    Expect(Debugger, 'GTiPtr.TioX', IntToStr(InitSeed + 3));
    Expect(Debugger, 'GTiPtr.TioY', IntToStr(InitSeed + 4));
    Expect(Debugger, FixtureUnit + '.GTiPtr.TioY', IntToStr(InitSeed + 4));
    // A declared type that is no built-in type, enumeration, record or
    // class (a procedural type) has no formatter: evaluate declines and
    // hands over the bytes, it does not guess one from the content.
    ExpectFailure(Debugger, 'GTiNoHandler', ['nil pointer', 'type=object', 'Resolved bytes']);
    ExpectFailure(Debugger, 'GTiHandler', ['could not be auto-typed', 'Resolved bytes', 'type=']);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectTypeName('LTiHolder', 'TTiHolder');
    ExpectTypeName('ASeed', 'Integer');
    ExpectTypeName('LTiColor', 'TTioColor');
    ExpectTypeName('LTiPair', 'TTiPair');
    ExpectTypeName('LTiPoint', 'TTioPoint');
    ExpectTypeName('LTiPtr', 'PTioPoint');
    ExpectTypeName('LTiRef', 'TTioPointRef');
    ExpectTypeName('LTiShape', 'TTioShape');
    ExpectNoMismatch('locals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Which declaration a variable name stands for, by the unit it is used
///   in (TRsmReader.FindUnitVariable): the unit's own variable, then the
///   one it imports, then the only one there is; several units and no such
///   tie are ambiguous. A frame local of a routine is no unit-level
///   variable. The address of each declaration comes from its own record
///   and differs from the .map's by one constant.
/// </summary>
procedure TRsmTypeIndexTests.DoTestUnitVariableLookup(AUse64Bit: Boolean);
var
  Map        : TMapFileParser;
  Reader     : TRsmReader;
  Shared     : Int64;
  SharedKnown: Boolean;

  function UnitIdx(const AUnitName: String): Integer;
  begin
    Result := Reader.Scanner.FindSourceFileByUnitName(AUnitName);
    Assert.IsTrue(Result >= 0, 'No source-file record for unit ' + AUnitName);
  end;

  procedure ExpectFound(const AName, AFromUnit, ADeclaringUnit, ATypeName: String);
  var
    Candidates: TArray<String>;
    From      : Integer;
    MapVa     : UInt64;
    TypeName  : String;
    Variable  : TRsmUnitVariable;
    Where     : String;
  begin
    From := -1;
    if AFromUnit <> '' then
      From := UnitIdx(AFromUnit);
    Where := Format('%s used in "%s"', [AName, AFromUnit]);
    Assert.AreEqual(Ord(uvmFound), Ord(Reader.FindUnitVariable(AName, From, Variable, Candidates)), Where);
    Assert.AreEqual(UnitIdx(ADeclaringUnit), Variable.SourceFileIdx, Where + ': declaring unit');
    Assert.AreNotEqual(Ord(tioUnknown),
      Ord(Reader.ResolveUnitTypeIndex(Variable.SourceFileIdx, Variable.TypeIdx, TypeName)), Where + ': type');
    Assert.AreEqual(ATypeName, TypeName, Where + ': type name');
    MapVa := Map.VAFromUnitAndProcName(ADeclaringUnit, Variable.Name);
    Assert.IsTrue(MapVa <> 0, Where + ': not in the .map as ' + ADeclaringUnit + '.' + Variable.Name);
    if not SharedKnown then
    begin
      Shared := Int64(Variable.Address) - Int64(MapVa);
      SharedKnown := True;
    end;
    Assert.AreEqual<Int64>(Shared, Int64(Variable.Address) - Int64(MapVa),
      Where + ': the record''s address must be that of ' + ADeclaringUnit + '.' + Variable.Name + ' in the .map');
  end;

  procedure ExpectAmbiguous(const AName, AFromUnit: String; const AExpected: array of String);
  var
    Candidates: TArray<String>;
    From      : Integer;
    Variable  : TRsmUnitVariable;
    Where     : String;
  begin
    From := -1;
    if AFromUnit <> '' then
      From := UnitIdx(AFromUnit);
    Where := Format('%s used in "%s"', [AName, AFromUnit]);
    Assert.AreEqual(Ord(uvmAmbiguous), Ord(Reader.FindUnitVariable(AName, From, Variable, Candidates)), Where);
    Assert.AreEqual(Length(AExpected), Length(Candidates), Where + ': candidates ' + String.Join(', ', Candidates));
    for var Expected in AExpected do
    begin
      var Listed: Boolean := False;
      for var Candidate in Candidates do
        if SameText(Candidate, Expected) then
          Listed := True;
      Assert.IsTrue(Listed, Where + ': ' + Expected + ' missing in ' + String.Join(', ', Candidates));
    end;
  end;

  procedure ExpectNone(const AName, AFromUnit: String);
  var
    Candidates: TArray<String>;
    Variable  : TRsmUnitVariable;
  begin
    Assert.AreEqual(Ord(uvmNone),
      Ord(Reader.FindUnitVariable(AName, UnitIdx(AFromUnit), Variable, Candidates)),
      Format('%s used in "%s"', [AName, AFromUnit]));
  end;

var
  Rest   : String;
  VarPart: String;
begin
  Reader := TRsmReader.Create;
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    SharedKnown := False;
    // The unit's own declaration.
    ExpectFound('GTiShared', FixtureUnit, FixtureUnit, 'Integer');
    ExpectFound('GTiShared', FixtureOtherUnit, FixtureOtherUnit, 'UnicodeString');
    ExpectFound('GTiHidden', FixtureUnit, FixtureUnit, 'Integer');
    ExpectFound('GTiHidden', FixtureOtherUnit, FixtureOtherUnit, 'Double');
    ExpectFound('gtipicked', FixtureThirdUnit, FixtureThirdUnit, 'Int64');
    // The declaration the unit imports: its import block names the
    // symbol under the unit it comes from.
    ExpectFound('GTiPicked', FixtureUnit, FixtureOtherUnit, 'TTioColor');
    Assert.AreEqual(FixtureOtherUnit, Reader.Scanner.SymbolImportUnit(UnitIdx(FixtureUnit), 'GTiPicked'),
      'unit the fixture imports GTiPicked from');
    Assert.AreEqual(FixtureThirdUnit, Reader.Scanner.SymbolImportUnit(UnitIdx(FixtureUnit), 'TypeIndexThirdProbe'),
      'unit the fixture imports TypeIndexThirdProbe from');
    Assert.AreEqual('', Reader.Scanner.SymbolImportUnit(UnitIdx(FixtureThirdUnit), 'GTiShared'),
      'the third unit imports no GTiShared');
    // The only declaration there is, from anywhere.
    ExpectFound('GTiOnlyOther', FixtureThirdUnit, FixtureOtherUnit, 'TTioColor');
    ExpectFound('GTiOnlyOther', '', FixtureOtherUnit, 'TTioColor');
    // A frame local of the same name in another routine is no candidate.
    ExpectFound('TiCounter', FixtureOtherUnit, FixtureUnit, 'Integer');
    ExpectFound('TiTotal', FixtureUnit, FixtureOtherUnit, 'TTioColor');
    ExpectNone(FixtureUnit + '.TiTotal', ProgramUnit);
    ExpectNone(FixtureOtherUnit + '.TiCounter', ProgramUnit);
    // Qualified with its unit.
    ExpectFound(FixtureOtherUnit + '.GTiHidden', FixtureUnit, FixtureOtherUnit, 'Double');
    ExpectFound(FixtureThirdUnit + '.GTiPicked', FixtureUnit, FixtureThirdUnit, 'Int64');
    ExpectNone(FixtureThirdUnit + '.GTiShared', FixtureUnit);
    ExpectNone('NoSuchUnit.GTiShared', FixtureUnit);
    ExpectNone('GTiNoSuchVariable', FixtureUnit);
    // Several declarations and nothing that ties the name to one.
    ExpectAmbiguous('GTiShared', FixtureThirdUnit, [FixtureUnit + '.GTiShared', FixtureOtherUnit + '.GTiShared']);
    ExpectAmbiguous('GTiShared', '', [FixtureUnit + '.GTiShared', FixtureOtherUnit + '.GTiShared']);
    ExpectAmbiguous('GTiPicked', ProgramUnit, [FixtureOtherUnit + '.GTiPicked', FixtureThirdUnit + '.GTiPicked']);

    // A field chain that starts with a qualified variable.
    Assert.IsTrue(Reader.SplitUnitVariablePrefix(FixtureUnit + '.GTiPair.TiRight', -1, VarPart, Rest),
      'qualified variable in front of a field');
    Assert.AreEqual(FixtureUnit + '.GTiPair', VarPart);
    Assert.AreEqual('TiRight', Rest);
    Assert.IsTrue(Reader.SplitUnitVariablePrefix(FixtureUnit + '.GTiShape.FTioSides.X', -1, VarPart, Rest),
      'qualified variable in front of two fields');
    Assert.AreEqual(FixtureUnit + '.GTiShape', VarPart);
    Assert.AreEqual('FTioSides.X', Rest);
    Assert.IsFalse(Reader.SplitUnitVariablePrefix('GTiPair.TiRight', -1, VarPart, Rest),
      'a bare variable in front of a field is no qualified one');
    Assert.IsFalse(Reader.SplitUnitVariablePrefix(FixtureOtherUnit + '.GTiShared', -1, VarPart, Rest),
      'a qualified variable without a field behind it has no prefix to split');
  finally
    Map.Free;
    Reader.Free;
  end;
end;

/// <summary>
///   A typed constant declared inside a routine: its record is followed by
///   a "declared inside" trailer and stands in front of its routine's proc
///   record, and the routine claims it (TRsmUnitVariable.ScopeProcOffset).
///   The two TiKept of the fixture unit belong to TiConstFirst and
///   TiConstSecond, the GTiOnlyOther of the third unit to
///   TypeIndexThirdProbe; the unit-level variables right in front of the
///   first routine of a unit (GTiHidden, GTiSink before TiInit) belong to
///   none. A name looked up from a routine means that routine's constant;
///   from anywhere else GTiOnlyOther stays the one unit-level variable.
///
///   The proc record behind a constant is not necessarily its routine's:
///   TiConstNested stands between TiOuterKept and TiConstOuter, and only
///   the routine number in the constant's trailer tells that TiOuterKept
///   is TiConstOuter's.
/// </summary>
procedure TRsmTypeIndexTests.DoTestRoutineLocalConstants(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  function UnitIdx(const AUnitName: String): Integer;
  begin
    Result := Reader.Scanner.FindSourceFileByUnitName(AUnitName);
    Assert.IsTrue(Result >= 0, 'No source-file record for unit ' + AUnitName);
  end;

  function ProcOffset(const AUnitName, AProc: String): NativeUInt;
  var
    Idx: Integer;
  begin
    // The fixture's routine names are unique in the program.
    Idx := Reader.FindProcByName(AProc);
    Assert.IsTrue(Idx >= 0, 'Routine ' + AProc + ' not in the reader');
    Assert.AreEqual(UnitIdx(AUnitName), Reader.Procs[Idx].SourceFileIdx, 'unit of ' + AProc);
    Result := Reader.Procs[Idx].StreamOffset;
    Assert.IsTrue(Result <> 0, AProc + ' has no stream offset');
  end;

  function Lookup(const AName, AFromUnit, AFromProc: String): TRsmUnitVariable;
  var
    Candidates: TArray<String>;
    From      : Integer;
    Offset    : NativeUInt;
  begin
    From := -1;
    Offset := 0;
    if AFromUnit <> '' then
      From := UnitIdx(AFromUnit);
    if AFromProc <> '' then
      Offset := ProcOffset(AFromUnit, AFromProc);
    Assert.AreEqual(Ord(uvmFound), Ord(Reader.FindUnitVariable(AName, From, Result, Candidates, Offset)),
      Format('%s used in %s.%s', [AName, AFromUnit, AFromProc]));
  end;

var
  First   : TRsmUnitVariable;
  Second  : TRsmUnitVariable;
  Variable: TRsmUnitVariable;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    First := Lookup('TiKept', FixtureUnit, 'TiConstFirst');
    Second := Lookup('TiKept', FixtureUnit, 'TiConstSecond');
    Assert.IsTrue(First.OwnerNumber <> 0, 'TiKept of TiConstFirst is declared inside something');
    Assert.IsTrue(Second.OwnerNumber <> 0, 'TiKept of TiConstSecond is declared inside something');
    Assert.AreEqual(UInt64(ProcOffset(FixtureUnit, 'TiConstFirst')), UInt64(First.ScopeProcOffset),
      'routine of the first TiKept');
    Assert.AreEqual(UInt64(ProcOffset(FixtureUnit, 'TiConstSecond')), UInt64(Second.ScopeProcOffset),
      'routine of the second TiKept');
    Assert.AreNotEqual(First.Address, Second.Address, 'the two TiKept are two variables');
    Assert.AreNotEqual(First.OwnerNumber, Second.OwnerNumber, 'the two TiKept have two owners');
    // Declared one after the other, each four bytes.
    Assert.AreEqual(First.Address + 4, Second.Address, 'TiKept of TiConstSecond follows the first one');
    // From another routine of the unit, and qualified from outside: the
    // first one, for want of anything that says which.
    Variable := Lookup('TiKept', FixtureUnit, 'TiLocals');
    Assert.AreEqual(First.Address, Variable.Address, 'TiKept seen from TiLocals');
    Variable := Lookup(FixtureUnit + '.TiKept', ProgramUnit, '');
    Assert.AreEqual(First.Address, Variable.Address, 'qualified TiKept seen from the program');
    Variable := Lookup(FixtureUnit + '.TiKept', FixtureUnit, 'TiConstSecond');
    Assert.AreEqual(Second.Address, Variable.Address, 'qualified TiKept seen from TiConstSecond');

    // A routine and the routine nested in it: each constant goes to the
    // routine that declares it, not to the next proc record behind it.
    Variable := Lookup('TiOuterKept', FixtureUnit, 'TiConstOuter');
    Assert.AreEqual(UInt64(ProcOffset(FixtureUnit, 'TiConstOuter')), UInt64(Variable.ScopeProcOffset),
      'routine of TiOuterKept');
    Assert.AreNotEqual(UInt64(ProcOffset(FixtureUnit, 'TiConstNested')), UInt64(Variable.ScopeProcOffset),
      'TiOuterKept is not a constant of the nested routine');
    Variable := Lookup('TiNestedKept', FixtureUnit, 'TiConstNested');
    Assert.AreEqual(UInt64(ProcOffset(FixtureUnit, 'TiConstNested')), UInt64(Variable.ScopeProcOffset),
      'routine of TiNestedKept');
    // The nested routine names the outer routine's constant too.
    Variable := Lookup('TiOuterKept', FixtureUnit, 'TiConstNested');
    Assert.AreEqual(UInt64(ProcOffset(FixtureUnit, 'TiConstOuter')), UInt64(Variable.ScopeProcOffset),
      'TiOuterKept seen from the nested routine');

    // Leakage guard: unit-level variables stay unit-level, also the ones
    // right in front of the unit's first routine.
    for var Name: String in TArray<String>.Create('GTiHidden', 'GTiSink', 'GTiPair', 'GTiShared') do
    begin
      Variable := Lookup(Name, FixtureUnit, 'TiInit');
      Assert.AreEqual(UInt32(0), Variable.OwnerNumber, Name + ' is declared at unit level');
      Assert.AreEqual(UInt64(0), UInt64(Variable.ScopeProcOffset), Name + ' belongs to no routine');
    end;

    // A constant local to a routine of the third unit, named like a
    // unit-level variable of the other unit.
    Variable := Lookup('GTiOnlyOther', FixtureThirdUnit, 'TypeIndexThirdProbe');
    Assert.AreEqual(UnitIdx(FixtureThirdUnit), Variable.SourceFileIdx, 'GTiOnlyOther inside TypeIndexThirdProbe');
    Assert.AreEqual(UInt64(ProcOffset(FixtureThirdUnit, 'TypeIndexThirdProbe')), UInt64(Variable.ScopeProcOffset),
      'routine of the local GTiOnlyOther');
    Variable := Lookup('GTiOnlyOther', FixtureUnit, 'TiGlobals');
    Assert.AreEqual(UnitIdx(FixtureOtherUnit), Variable.SourceFileIdx, 'GTiOnlyOther inside TiGlobals');
    Assert.AreEqual(UInt32(0), Variable.OwnerNumber, 'GTiOnlyOther of the other unit is declared at unit level');
    Variable := Lookup('GTiOnlyOther', '', '');
    Assert.AreEqual(UnitIdx(FixtureOtherUnit), Variable.SourceFileIdx, 'GTiOnlyOther from nowhere in particular');
    Variable := Lookup('GTiOnlyOther', ProgramUnit, '');
    Assert.AreEqual(UnitIdx(FixtureOtherUnit), Variable.SourceFileIdx, 'GTiOnlyOther from the program');
    Variable := Lookup(FixtureThirdUnit + '.GTiOnlyOther', ProgramUnit, '');
    Assert.AreEqual(UnitIdx(FixtureThirdUnit), Variable.SourceFileIdx, 'GTiOnlyOther qualified with the third unit');
    Assert.IsTrue(Variable.OwnerNumber <> 0, 'the third unit has the name only as a local constant');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   What the type index of a variable stands for (TRsmReader.
///   DescribeUnitType): the class or record the unit that declares the
///   type has, across the unit boundary, and for a pointer type the record
///   its definition names. TTioPointRef points to the same record as
///   PTioPoint but is not named after it: it has that target all the same
///   (DPT.Rsm.Format.md, type definitions of a unit). No type that is no
///   pointer may get a target.
/// </summary>
procedure TRsmTypeIndexTests.DoTestDeclaredTypeOfVariables(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  function Describe(const AProc, AVariable: String): TRsmTypeDescription;
  var
    Candidates: TArray<String>;
    Proc      : TRsmProc;
    ProcIdx   : Integer;
    Variable  : TRsmUnitVariable;
  begin
    Result := Default(TRsmTypeDescription);
    if AProc = '' then
    begin
      Assert.AreEqual(Ord(uvmFound), Ord(Reader.FindUnitVariable(AVariable, -1, Variable, Candidates)), AVariable);
      Exit(Reader.DescribeUnitType(Variable.SourceFileIdx, Variable.TypeIdx));
    end;
    ProcIdx := Reader.FindProcByName(AProc);
    Assert.IsTrue(ProcIdx >= 0, 'Routine ' + AProc + ' not in the reader');
    Proc := Reader.Procs[ProcIdx];
    for var I: Integer := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[I].Name, AVariable) then
        Exit(Reader.DescribeUnitType(Proc.SourceFileIdx, Proc.Locals[I].TypeIdx));
    Assert.Fail(AProc + ' has no local ' + AVariable);
  end;

  procedure ExpectStruct(const AProc, AVariable, ATypeName: String; AKind: TRsmStructKind);
  var
    Desc : TRsmTypeDescription;
    Where: String;
  begin
    Where := AProc + ' ' + AVariable;
    Desc := Describe(AProc, AVariable);
    Assert.IsTrue(Desc.Located, Where + ': declaration not located');
    Assert.AreEqual(ATypeName, Desc.TypeName, Where + ': type name');
    Assert.IsTrue(Desc.StructIdx >= 0, Where + ': no struct');
    Assert.AreEqual(ATypeName, Reader.Classes[Desc.StructIdx].Name, Where + ': struct');
    Assert.AreEqual(Ord(AKind), Ord(Reader.Classes[Desc.StructIdx].Kind), Where + ': kind');
    Assert.AreEqual(-1, Desc.PointerTargetIdx, Where + ': a struct is no pointer');
  end;

  procedure ExpectNoStruct(const AProc, AVariable, ATypeName: String);
  var
    Desc : TRsmTypeDescription;
    Where: String;
  begin
    Where := AProc + ' ' + AVariable;
    Desc := Describe(AProc, AVariable);
    Assert.IsTrue(Desc.Located, Where + ': declaration not located');
    Assert.AreEqual(ATypeName, Desc.TypeName, Where + ': type name');
    Assert.AreEqual(-1, Desc.StructIdx, Where + ': must be no struct');
    Assert.AreEqual(-1, Desc.PointerTargetIdx, Where + ': must have no pointer target');
  end;

  procedure ExpectPointerTo(const AProc, AVariable, ATypeName, ATarget: String);
  var
    Desc : TRsmTypeDescription;
    Where: String;
  begin
    Where := AProc + ' ' + AVariable;
    Desc := Describe(AProc, AVariable);
    Assert.IsTrue(Desc.Located, Where + ': declaration not located');
    Assert.AreEqual(ATypeName, Desc.TypeName, Where + ': type name');
    Assert.AreEqual(-1, Desc.StructIdx, Where + ': a pointer type is no struct');
    Assert.IsTrue(Desc.PointerTargetIdx >= 0, Where + ': no pointer target');
    Assert.AreEqual(ATarget, Reader.Classes[Desc.PointerTargetIdx].Name, Where + ': target');
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ExpectStruct('TiLocals', 'LTiPoint', 'TTioPoint', skRecord);
    ExpectStruct('TiLocals', 'LTiPair', 'TTiPair', skRecord);
    ExpectStruct('TiLocals', 'LTiHolder', 'TTiHolder', skRecord);
    ExpectStruct('TiLocals', 'LTiShape', 'TTioShape', skClass);
    ExpectStruct('', 'GTiPoint', 'TTioPoint', skRecord);
    ExpectStruct('', 'GTiPair', 'TTiPair', skRecord);
    ExpectStruct('', 'GTiShape', 'TTioShape', skClass);
    ExpectStruct('', 'GTioWide', 'TTioWide', skRecord);
    ExpectPointerTo('TiLocals', 'LTiPtr', 'PTioPoint', 'TTioPoint');
    ExpectPointerTo('', 'GTiPtr', 'PTioPoint', 'TTioPoint');
    ExpectPointerTo('TiLocals', 'LTiRef', 'TTioPointRef', 'TTioPoint');
    // Guards: an enum or a built-in type is no struct and has no target.
    ExpectNoStruct('TiLocals', 'LTiColor', 'TTioColor');
    ExpectNoStruct('TiLocals', 'ASeed', 'Integer');
    ExpectNoStruct('', 'GTiOnlyOther', 'TTioColor');
    ExpectNoStruct('', 'TiCounter', 'Integer');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   The audit over the fixture (the same one the TFW test prints): every
///   unit-level variable that the .map lists under its qualified name sits
///   at the .map's address, and the names the three fixture units share
///   are counted as declared by several units. The .map lists a constant
///   local to a routine under its unit's name as well, so two of one name
///   (TiKept) are two entries of one name there; a variable agrees with
///   the .map when one of the entries of its name is its address.
/// </summary>
procedure TRsmTypeIndexTests.DoTestTypeIndexAudit(AUse64Bit: Boolean);
var
  Audit : TTypeIndexAudit;
  Map   : TMapFileParser;
  Reader: TRsmReader;
  Tag   : String;
begin
  if AUse64Bit then
    Tag := 'DebugTarget Win64'
  else
    Tag := 'DebugTarget Win32';
  Reader := TRsmReader.Create;
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Audit := AuditTypeIndexConsumers(Reader, Map);
    Writeln(Format('  [%s] %s', [Tag, Audit.Summary]));
    Assert.IsTrue(Audit.UnitVars > 100, Format('%s: only %d unit-level variables', [Tag, Audit.UnitVars]));
    Assert.IsTrue(Audit.MapKnown > 100, Format('%s: only %d variables found in the .map', [Tag, Audit.MapKnown]));
    // The evaluator reads a value by the definition of its type and by
    // nothing else, so every type index must lead to one. The ones that
    // do not are no variables of their routine: a unit-level variable
    // the linker removed, standing behind a routine without locals, is
    // listed as a local of that routine (DPT.Rsm.Format.md §6.100), and
    // its type number means nothing in the unit of the routine. None of
    // them has a type name a list of built-in names could have read.
    Assert.AreEqual(0, Audit.UnitVarTypes.NoDefinition,
      Tag + ': unit-level variables whose type index leads to no type definition:' +
      Audit.UnitVarTypes.NoDefinitionExamples);
    Assert.IsTrue(Audit.LocalTypes.NoDefinition <= 3,
      Format('%s: %d parameters and locals whose type index leads to no type definition:%s',
        [Tag, Audit.LocalTypes.NoDefinition, Audit.LocalTypes.NoDefinitionExamples]));
    Assert.AreEqual(0, Audit.LocalTypes.NoDefinitionNamed,
      Tag + ': a local whose type has a name and no definition:' + Audit.LocalTypes.NoDefinitionExamples);
    Assert.AreEqual(Audit.MapKnown, Audit.MapAgree,
      Tag + ': a variable''s own address differs from the .map: ' + Audit.FirstDisagreement);
    // GTiShared, GTiHidden and GTiPicked at least.
    Assert.IsTrue(Audit.NamesInSeveralUnits >= 3,
      Format('%s: %d names declared by several units', [Tag, Audit.NamesInSeveralUnits]));
    // The two TiKept and the GTiOnlyOther of the third unit at least.
    Assert.IsTrue(Audit.RoutineConsts >= 3,
      Format('%s: %d constants local to a routine', [Tag, Audit.RoutineConsts]));
    Assert.AreEqual(Audit.RoutineConsts, Audit.RoutineKnown,
      Tag + ': local constants whose routine was not identified: ' + Audit.FirstUnclaimed);
    Assert.AreEqual(Audit.ConstMapKnown, Audit.ConstMapAgree,
      Tag + ': a routine constant sits at none of the addresses the .map lists for its name');
    // The two TiKept at least.
    Assert.IsTrue(Audit.ConstMapRepeated >= 2,
      Format('%s: %d routine constants whose name the .map lists more than once', [Tag, Audit.ConstMapRepeated]));
  finally
    Map.Free;
    Reader.Free;
  end;
end;

procedure TRsmTypeIndexTests.TestRoutineLocalConstants32;
begin
  DoTestRoutineLocalConstants(False);
end;

procedure TRsmTypeIndexTests.TestUnitVariableLookup32;
begin
  DoTestUnitVariableLookup(False);
end;

procedure TRsmTypeIndexTests.TestDeclaredTypeOfVariables32;
begin
  DoTestDeclaredTypeOfVariables(False);
end;

procedure TRsmTypeIndexTests.TestTypeIndexAudit32;
begin
  DoTestTypeIndexAudit(False);
end;

procedure TRsmTypeIndexTests.TestSameNamedUnitVariablesLive32;
begin
  DoTestSameNamedUnitVariablesLive(False);
end;

procedure TRsmTypeIndexTests.TestFrameLocalsOfOtherRoutinesLive32;
begin
  DoTestFrameLocalsOfOtherRoutinesLive(False);
end;

procedure TRsmTypeIndexTests.TestRoutineLocalConstantsLive32;
begin
  DoTestRoutineLocalConstantsLive(False);
end;

procedure TRsmTypeIndexTests.TestVariablesOfForeignTypesLive32;
begin
  DoTestVariablesOfForeignTypesLive(False);
end;

{$IFDEF CPUX64}
procedure TRsmTypeIndexTests.TestSameNamedUnitVariablesLive64;
begin
  DoTestSameNamedUnitVariablesLive(True);
end;

procedure TRsmTypeIndexTests.TestFrameLocalsOfOtherRoutinesLive64;
begin
  DoTestFrameLocalsOfOtherRoutinesLive(True);
end;

procedure TRsmTypeIndexTests.TestRoutineLocalConstantsLive64;
begin
  DoTestRoutineLocalConstantsLive(True);
end;

procedure TRsmTypeIndexTests.TestVariablesOfForeignTypesLive64;
begin
  DoTestVariablesOfForeignTypesLive(True);
end;

procedure TRsmTypeIndexTests.TestRoutineLocalConstants64;
begin
  DoTestRoutineLocalConstants(True);
end;

procedure TRsmTypeIndexTests.TestUnitVariableLookup64;
begin
  DoTestUnitVariableLookup(True);
end;

procedure TRsmTypeIndexTests.TestDeclaredTypeOfVariables64;
begin
  DoTestDeclaredTypeOfVariables(True);
end;

procedure TRsmTypeIndexTests.TestTypeIndexAudit64;
begin
  DoTestTypeIndexAudit(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmTypeIndexTests);

end.
