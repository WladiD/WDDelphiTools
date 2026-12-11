// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.UnitEnums;

// Pins for enumerated types by unit (DPT.Rsm.Format.md, type index of a
// unit, and the constant record $25).
//
// The type number a variable, a field or a constant record carries counts
// through the types of ITS unit: the imports first, the unit's own types
// behind them. An element of an enum is a constant record with the enum's
// number in the declaring unit. The reader used to keep the elements under
// that number as if it were one id for the whole file, and it accepted the
// form without a link token only for the numbers 2944..3007 -- where the
// own types of one particular program happen to lie.
//
//   * The named tests use the fixtures DebugTarget.UnitEnums.pas and
//     DebugTarget.UnitEnums.Types.pas: enums of a small unit (1-byte type
//     numbers) -- exported, not exported, local to a routine, nested in a
//     class, with explicit and negative values -- and variables of enums
//     the unit imports. Breakpoint lines are looked up through the
//     "// UE-BP: <name>" marker comments, expected values follow from the
//     arguments UnitEnumsProbe passes.
//   * AuditEnumVariables checks a whole symbol file against the enum
//     definition records ($03) it holds: every parameter and local whose
//     type name has one such record must resolve each ordinal to the
//     element name the record lists. It needs no expected constants.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  mormot.core.collections,

  DPT.Debugger,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.UnitTypes;

type

  /// <summary>
  ///   Result of AuditEnumVariables.
  /// </summary>
  TEnumVariableAudit = record
    /// Parameters and locals whose type name has one enum definition record.
    Variables      : Integer;
    /// Distinct (unit, type index) pairs among them.
    Types          : Integer;
    /// Types whose elements all resolve to the names of the definition.
    Resolved       : Integer;
    /// Types with an element that resolves to another name.
    Wrong          : Integer;
    /// Types with an element that does not resolve.
    Missing        : Integer;
    /// Types left out because the definition record with their name
    /// belongs to another type: one of another unit (two units may declare
    /// a type of the same name), or a second type of that name in the same
    /// unit.
    Elsewhere      : Integer;
    /// Types left out because the unit that declares them has no
    /// enumeration definition ($43) for them, although a record of the
    /// other kind ($03) lists elements under their name. Expected for the
    /// Boolean types: they have the run-time type information of an
    /// enumeration, but are no enumeration to the compiler.
    NoDefinition   : Integer;
    /// Their distinct names, comma-separated, without the Boolean types
    /// (Boolean, ByteBool, WordBool, LongBool).
    NoDefinitionOther: String;
    /// Definition records left out because their unit has no source-file
    /// record.
    DefsWithoutUnit: Integer;
    Examples       : String;
  end;

  [TestFixture]
  TRsmUnitEnumTests = class
  private
    FReader: TRsmReader;
    function  Evaluate(ADebugger: TDebugger; const AName: String): String;
    procedure ExpectElements(const AProcName, ALocalName: String; const AOrdinals: array of Integer;
      const ANames: array of String);
    procedure ExpectNoElement(const AProcName, ALocalName: String; AOrdinal: Integer);
    function  FindLiveLocal(const ALocals: TArray<TLocalVar>; const AName: String): TLocalVar;
    function  FindScannedLocal(const AProcName, ALocalName: String; out AProcIdx: Integer): TRsmLocal;
    procedure LoadReader(AUse64Bit: Boolean);
    function  MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
    function  ResolveExePath(AUse64Bit: Boolean): String;
    function  StartSession(AUse64Bit: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
    procedure DoTestOwnEnumVariablesResolve(AUse64Bit: Boolean);
    procedure DoTestImportedEnumVariablesResolve(AUse64Bit: Boolean);
    procedure DoTestNonEnumsAreNotEnums(AUse64Bit: Boolean);
    procedure DoTestTypeNamesAndDefinitions(AUse64Bit: Boolean);
    procedure DoTestUnitVariablesResolve(AUse64Bit: Boolean);
    procedure DoTestEnumFieldsResolve(AUse64Bit: Boolean);
    procedure DoTestEnumDefinitionRecordsAgree(AUse64Bit: Boolean);
    procedure DoTestElementNamesUnshortened(AUse64Bit: Boolean);
    procedure DoTestDerivedEnumTypes(AUse64Bit: Boolean);
    procedure DoTestEnumVariablesLive(AUse64Bit: Boolean);
    procedure DoTestDerivedEnumVariablesLive(AUse64Bit: Boolean);
    procedure DoTestWin64FormBitKeepsEntryHead(AUse64Bit: Boolean);
    procedure DoTestScopedEnumFlag(AUse64Bit: Boolean);
  public
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestOwnEnumVariablesResolve32;
    [Test]
    procedure TestImportedEnumVariablesResolve32;
    [Test]
    procedure TestNonEnumsAreNotEnums32;
    [Test]
    procedure TestTypeNamesAndDefinitions32;
    [Test]
    procedure TestUnitVariablesResolve32;
    [Test]
    procedure TestEnumFieldsResolve32;
    [Test]
    procedure TestEnumDefinitionRecordsAgree32;
    [Test]
    procedure TestElementNamesUnshortened32;
    [Test]
    procedure TestDerivedEnumTypes32;
    [Test]
    procedure TestEnumVariablesLive32;
    [Test]
    procedure TestDerivedEnumVariablesLive32;
    [Test]
    procedure TestWin64FormBitKeepsEntryHead32;
    [Test]
    procedure TestScopedEnumFlag32;
    {$IFDEF CPUX64}
    [Test]
    procedure TestOwnEnumVariablesResolve64;
    [Test]
    procedure TestImportedEnumVariablesResolve64;
    [Test]
    procedure TestNonEnumsAreNotEnums64;
    [Test]
    procedure TestTypeNamesAndDefinitions64;
    [Test]
    procedure TestUnitVariablesResolve64;
    [Test]
    procedure TestEnumFieldsResolve64;
    [Test]
    procedure TestEnumDefinitionRecordsAgree64;
    [Test]
    procedure TestElementNamesUnshortened64;
    [Test]
    procedure TestDerivedEnumTypes64;
    [Test]
    procedure TestEnumVariablesLive64;
    [Test]
    procedure TestDerivedEnumVariablesLive64;
    [Test]
    procedure TestWin64FormBitKeepsEntryHead64;
    [Test]
    procedure TestScopedEnumFlag64;
    {$ENDIF}
  end;

function AuditEnumVariables(AReader: TRsmReader; AMaxExamples: Integer = 10): TEnumVariableAudit;

implementation

const
  FixtureUnitFile  = 'DebugTarget.UnitEnums.pas';
  FixtureTypesFile = 'DebugTarget.UnitEnums.Types.pas';
  FixtureUnit      = 'DebugTarget.UnitEnums';
  FixtureTypesUnit = 'DebugTarget.UnitEnums.Types';
  PauseTimeoutMs   = 10000;

/// <summary>
///   Checks every parameter and local of the loaded file whose type has
///   an enum definition record ($03): each ordinal of the definition must
///   resolve, through the type index of the variable and the unit of its
///   routine, to the element name the definition lists. Each (unit, type
///   index) pair is checked once.
///   A definition record is found by the type's name and the unit that
///   declares the type. Where the declaring unit cannot be told, the name
///   alone decides -- then only when one record has that name (several
///   count as one when they list the same elements).
/// </summary>
function AuditEnumVariables(AReader: TRsmReader; AMaxExamples: Integer): TEnumVariableAudit;
const
  Ambiguous = -2;
  NotAnEnum = -1;
var
  Def      : TRsmEnumDef;
  DefByName: IKeyValue<String, Integer>;
  DefByUnit: IKeyValue<String, Integer>;
  DefName  : String;
  DefNumber: UInt32;
  DefSrc   : Integer;
  Entry    : TRsmUnitTypeEntry;
  Located  : Boolean;
  Others   : IKeyValue<String, Boolean>;
  DefIdx   : Integer;
  Defs     : IList<TRsmEnumDef>;
  Examples : Integer;
  Got      : String;
  Key      : String;
  Local    : TRsmLocal;
  Prev     : Integer;
  Proc     : TRsmProc;
  Procs    : IList<TRsmProc>;
  Seen     : IKeyValue<UInt64, Integer>;
  SeenKey  : UInt64;
  SrcFiles : IList<TRsmSourceFile>;
  TypeName : String;
  UnitNames: IKeyValue<String, Boolean>;
  Verdict  : Integer;   // 0 resolved, 1 wrong, 2 missing

  function SameElements(const ALeft, ARight: TRsmEnumDef): Boolean;
  begin
    Result := ALeft.Elements.Count = ARight.Elements.Count;
    if Result then
      for var I: Integer := 0 to ALeft.Elements.Count - 1 do
        if (ALeft.Elements[I].Ordinal <> ARight.Elements[I].Ordinal) or
           (ALeft.Elements[I].Name <> ARight.Elements[I].Name) then
          Exit(False);
  end;

begin
  Result := Default(TEnumVariableAudit);
  Examples := 0;
  Others := Collections.NewPlainKeyValue<String, Boolean>;
  SrcFiles := AReader.SourceFiles;
  UnitNames := Collections.NewPlainKeyValue<String, Boolean>;
  for var I: Integer := 0 to SrcFiles.Count - 1 do
    UnitNames[LowerCase(SrcFiles[I].UnitName)] := True;

  Defs := AReader.EnumDefs;
  DefByName := Collections.NewPlainKeyValue<String, Integer>;
  DefByUnit := Collections.NewPlainKeyValue<String, Integer>;
  for var I: Integer := 0 to Defs.Count - 1 do
  begin
    Def := Defs[I];
    if Def.Synthesized or (Def.Elements = nil) or (Def.Elements.Count = 0) then Continue;
    if not UnitNames.ContainsKey(LowerCase(Def.UnitName)) then
    begin
      Inc(Result.DefsWithoutUnit);
      Continue;
    end;
    Key := LowerCase(Def.UnitName + '|' + Def.TypeName);
    if not DefByUnit.TryGetValue(Key, Prev) then
      DefByUnit[Key] := I
    else if (Prev <> Ambiguous) and not SameElements(Defs[Prev], Def) then
      DefByUnit[Key] := Ambiguous;
    Key := LowerCase(Def.TypeName);
    if not DefByName.TryGetValue(Key, Prev) then
      DefByName[Key] := I
    else if (Prev <> Ambiguous) and not SameElements(Defs[Prev], Def) then
      DefByName[Key] := Ambiguous;
  end;

  Procs := AReader.Procs;
  Seen := Collections.NewPlainKeyValue<UInt64, Integer>;
  for var P: Integer := 0 to Procs.Count - 1 do
  begin
    Proc := Procs[P];
    if (Proc.Locals = nil) or (Proc.SourceFileIdx < 0) then Continue;
    for var L: Integer := 0 to Proc.Locals.Count - 1 do
    begin
      Local := Proc.Locals[L];
      if Local.TypeIdx = 0 then Continue;
      SeenKey := (UInt64(Proc.SourceFileIdx) shl 32) or Local.TypeIdx;
      if Seen.TryGetValue(SeenKey, DefIdx) then
      begin
        if DefIdx >= 0 then
          Inc(Result.Variables);
        Continue;
      end;
      AReader.ResolveProcTypeIndex(P, Local.TypeIdx, TypeName);
      DefIdx := NotAnEnum;
      Located := False;
      if TypeName <> '' then
      begin
        Located := AReader.ResolveTypeDefinition(Proc.SourceFileIdx, Local.TypeIdx, DefSrc, DefNumber, DefName);
        if Located then
        begin
          if not DefByUnit.TryGetValue(LowerCase(SrcFiles[DefSrc].UnitName + '|' + TypeName), DefIdx) then
          begin
            DefIdx := NotAnEnum;
            if DefByName.ContainsKey(LowerCase(TypeName)) then
              Inc(Result.Elsewhere);
          end;
        end
        else if not DefByName.TryGetValue(LowerCase(TypeName), DefIdx) then
          DefIdx := NotAnEnum;
      end;
      if DefIdx < 0 then
      begin
        Seen[SeenKey] := NotAnEnum;
        Continue;
      end;
      // The unit that declares the type has two types of that name (one
      // of them local to a routine, say) and the variable's is not the one
      // the name leads to: the definition record cannot be told to be its.
      if Located and AReader.Scanner.UnitTypes.FindTypeByName(DefSrc, TypeName, Entry) and
         (Entry.Number <> DefNumber) then
      begin
        Seen[SeenKey] := NotAnEnum;
        Inc(Result.Elsewhere);
        Continue;
      end;
      if AReader.ClassifyEnumTypeIndex(Proc.SourceFileIdx, Local.TypeIdx) = eaNotEnum then
      begin
        Seen[SeenKey] := NotAnEnum;
        Inc(Result.NoDefinition);
        if not (SameText(TypeName, 'Boolean') or SameText(TypeName, 'ByteBool') or
                SameText(TypeName, 'WordBool') or SameText(TypeName, 'LongBool')) and
           not Others.ContainsKey(TypeName) then
        begin
          Others[TypeName] := True;
          if Result.NoDefinitionOther <> '' then
            Result.NoDefinitionOther := Result.NoDefinitionOther + ', ';
          Result.NoDefinitionOther := Result.NoDefinitionOther + TypeName;
        end;
        Continue;
      end;
      Seen[SeenKey] := DefIdx;
      Inc(Result.Variables);
      Inc(Result.Types);
      Def := Defs[DefIdx];
      Verdict := 0;
      for var E: Integer := 0 to Def.Elements.Count - 1 do
      begin
        Got := '';
        if not AReader.TryGetEnumElementName(Proc.SourceFileIdx, Local.TypeIdx, Def.Elements[E].Ordinal, Got) then
          Verdict := 2
        else if Got <> Def.Elements[E].Name then
          Verdict := 1;
        if Verdict <> 0 then
        begin
          if Examples < AMaxExamples then
          begin
            Inc(Examples);
            Result.Examples := Result.Examples + Format('%s  %s.%s: %s (type index $%x) ordinal %d is %s, got "%s"',
              [sLineBreak, Proc.Name, Local.Name, TypeName, Local.TypeIdx, Def.Elements[E].Ordinal,
               Def.Elements[E].Name, Got]);
          end;
          Break;
        end;
      end;
      case Verdict of
        0: Inc(Result.Resolved);
        1: Inc(Result.Wrong);
        2: Inc(Result.Missing);
      end;
    end;
  end;
end;

{ TRsmUnitEnumTests }

procedure TRsmUnitEnumTests.TearDown;
begin
  FreeAndNil(FReader);
end;

function TRsmUnitEnumTests.ResolveExePath(AUse64Bit: Boolean): String;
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

procedure TRsmUnitEnumTests.LoadReader(AUse64Bit: Boolean);
begin
  FreeAndNil(FReader);
  FReader := TRsmReader.Create;
  FReader.LoadFromFile(ResolveExePath(AUse64Bit));
end;

/// <summary>
///   Source line of the fixture statement that carries the trailing
///   "// UE-BP: AMarker" comment, and the fixture unit it stands in.
/// </summary>
function TRsmUnitEnumTests.MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
const
  Files: array[0..1] of String = (FixtureUnitFile, FixtureTypesFile);
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  AUnitFile := '';
  Suffix := '// UE-BP: ' + AMarker;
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
function TRsmUnitEnumTests.StartSession(AUse64Bit: Boolean; const AMarkers: array of String): TDebugger;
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
procedure TRsmUnitEnumTests.WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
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

function TRsmUnitEnumTests.FindLiveLocal(const ALocals: TArray<TLocalVar>; const AName: String): TLocalVar;
var
  Names: String;
begin
  Names := '';
  for var I: Integer := 0 to High(ALocals) do
  begin
    if SameText(ALocals[I].Name, AName) then
      Exit(ALocals[I]);
    Names := Names + ALocals[I].Name + ' ';
  end;
  Result := Default(TLocalVar);
  Assert.Fail(AName + ' missing in get_locals: ' + Names.TrimRight);
end;

function TRsmUnitEnumTests.FindScannedLocal(const AProcName, ALocalName: String; out AProcIdx: Integer): TRsmLocal;
var
  Locals: IList<TRsmLocal>;
  Names : String;
begin
  Result := Default(TRsmLocal);
  AProcIdx := FReader.FindProcByName(AProcName);
  Assert.IsTrue(AProcIdx >= 0, AProcName + ' not found in the .rsm');
  Locals := FReader.Procs[AProcIdx].Locals;
  Names := '';
  if Locals <> nil then
    for var I: Integer := 0 to Locals.Count - 1 do
    begin
      if SameText(Locals[I].Name, ALocalName) then
        Exit(Locals[I]);
      Names := Names + Locals[I].Name + ' ';
    end;
  Assert.Fail(Format('%s has no parameter or local %s: %s', [AProcName, ALocalName, Names.TrimRight]));
end;

/// <summary>
///   The variable ALocalName of AProcName is of an enumerated type, and
///   each of AOrdinals resolves to the element name at the same position
///   of ANames.
/// </summary>
procedure TRsmUnitEnumTests.ExpectElements(const AProcName, ALocalName: String;
  const AOrdinals: array of Integer; const ANames: array of String);
var
  Local  : TRsmLocal;
  Name   : String;
  ProcIdx: Integer;
  SrcIdx : Integer;
  Where  : String;
begin
  Assert.AreEqual(Length(AOrdinals), Length(ANames), 'test setup: ordinals and names');
  Local := FindScannedLocal(AProcName, ALocalName, ProcIdx);
  SrcIdx := FReader.Procs[ProcIdx].SourceFileIdx;
  Where := Format('%s.%s (type index $%x)', [AProcName, ALocalName, Local.TypeIdx]);
  Assert.AreEqual(Ord(eaEnum), Ord(FReader.ClassifyEnumTypeIndex(SrcIdx, Local.TypeIdx)),
    Where + ' is not known as an enumerated type');
  for var I: Integer := 0 to High(AOrdinals) do
  begin
    Assert.IsTrue(FReader.TryGetEnumElementName(SrcIdx, Local.TypeIdx, AOrdinals[I], Name),
      Format('%s: no element with the value %d (expected %s)', [Where, AOrdinals[I], ANames[I]]));
    Assert.AreEqual(ANames[I], Name, Format('%s: element with the value %d', [Where, AOrdinals[I]]));
  end;
end;

procedure TRsmUnitEnumTests.ExpectNoElement(const AProcName, ALocalName: String; AOrdinal: Integer);
var
  Local  : TRsmLocal;
  Name   : String;
  ProcIdx: Integer;
begin
  Local := FindScannedLocal(AProcName, ALocalName, ProcIdx);
  Assert.IsFalse(FReader.TryGetEnumElementName(FReader.Procs[ProcIdx].SourceFileIdx, Local.TypeIdx, AOrdinal, Name),
    Format('%s.%s (type index $%x): the value %d must not have an element name, got %s',
      [AProcName, ALocalName, Local.TypeIdx, AOrdinal, Name]));
end;

function TRsmUnitEnumTests.Evaluate(ADebugger: TDebugger; const AName: String): String;
var
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
begin
  EvalType := '';
  Assert.IsTrue(ADebugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint),
    Format('evaluate %s failed: %s', [AName, EvalHint]));
  Result := EvalValue;
end;

/// <summary>
///   Enums the unit declares itself. TUeHidden stands in the implementation
///   section, so its elements are constant records without a link token;
///   its type number is one byte long, i.e. not in the range 2944..3007 the
///   scanner used to require for that form. TUeInner is declared inside a
///   routine. The enums of DebugTarget.UnitEnums.Types are exported; one of
///   them has explicit values up to 300, one a negative value, one is
///   nested in a class.
/// </summary>
procedure TRsmUnitEnumTests.DoTestOwnEnumVariablesResolve(AUse64Bit: Boolean);
var
  Local  : TRsmLocal;
  ProcIdx: Integer;
begin
  LoadReader(AUse64Bit);
  Local := FindScannedLocal('UeHidden', 'LUeHidden', ProcIdx);
  Assert.IsTrue((Local.TypeIdx > 0) and (Local.TypeIdx < $100),
    Format('fixture: the type number of TUeHidden ($%x) is not one byte long', [Local.TypeIdx]));

  ExpectElements('UeHidden', 'LUeHidden', [0, 1, 2], ['uehNone', 'uehSome', 'uehAll']);
  ExpectElements('UeHidden', 'AHidden', [0, 1, 2], ['uehNone', 'uehSome', 'uehAll']);
  ExpectNoElement('UeHidden', 'LUeHidden', 3);
  ExpectElements('UeLocalType', 'LUeInner', [0, 1, 2], ['ueiFirst', 'ueiSecond', 'ueiThird']);

  ExpectElements('TUeHost.Describe', 'AColor', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('TUeHost.Describe', 'LUeColor', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('TUeHost.Describe', 'ALevel', [3, 40, 300], ['uelLow', 'uelMid', 'uelHigh']);
  ExpectElements('TUeHost.Describe', 'LUeLevel', [3, 40, 300], ['uelLow', 'uelMid', 'uelHigh']);
  ExpectNoElement('TUeHost.Describe', 'LUeLevel', 0);
  ExpectElements('TUeHost.Describe', 'ASign', [-1, 0, 1], ['uesMinus', 'uesZero', 'uesPlus']);
  ExpectElements('TUeHost.Describe', 'LUeSign', [-1, 0, 1], ['uesMinus', 'uesZero', 'uesPlus']);
  ExpectElements('TUeHost.Describe', 'AMode', [0, 1, 2], ['umOff', 'umOn', 'umAuto']);
  ExpectElements('TUeHost.Describe', 'LUeMode', [0, 1, 2], ['umOff', 'umOn', 'umAuto']);
end;

/// <summary>
///   Enums the unit imports. LUeOne and LUeTwo are of two types that are
///   both called TStatus (DebugTarget.EnumAlpha and DebugTarget.EnumBeta);
///   nothing in the variable names tells them apart, only the type index
///   does. Leakage guard: a value that is an element of the one TStatus
///   only must not get a name through the other.
/// </summary>
procedure TRsmUnitEnumTests.DoTestImportedEnumVariablesResolve(AUse64Bit: Boolean);
begin
  LoadReader(AUse64Bit);
  ExpectElements('UeImported', 'LUeOne', [0, 1, 2], ['saReady', 'saRunning', 'saDone']);
  ExpectElements('UeImported', 'AOne', [0, 1, 2], ['saReady', 'saRunning', 'saDone']);
  ExpectElements('UeImported', 'LUeTwo', [1, 5, 10], ['sbIdle', 'sbActive', 'sbStopped']);
  ExpectElements('UeImported', 'ATwo', [1, 5, 10], ['sbIdle', 'sbActive', 'sbStopped']);
  ExpectNoElement('UeImported', 'LUeOne', 5);
  ExpectNoElement('UeImported', 'LUeOne', 10);
  ExpectNoElement('UeImported', 'LUeTwo', 0);
  ExpectNoElement('UeImported', 'LUeTwo', 2);

  ExpectElements('UeImported', 'AColor', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeImported', 'LUeColor', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeImported', 'LUeLevel', [3, 40, 300], ['uelLow', 'uelMid', 'uelHigh']);
  ExpectElements('UeImported', 'LUeSign', [-1, 0, 1], ['uesMinus', 'uesZero', 'uesPlus']);
  ExpectElements('UeImported', 'LUeMode', [0, 1, 2], ['umOff', 'umOn', 'umAuto']);
end;

/// <summary>
///   Leakage guard: what is not an enum must not become one. The unit has
///   an Integer parameter, a local of its own record type, an object
///   reference and a plain integer constant (UeLimit = 2) whose value is
///   also the ordinal of an element.
/// </summary>
procedure TRsmUnitEnumTests.DoTestNonEnumsAreNotEnums(AUse64Bit: Boolean);

  procedure ExpectNotEnum(const AProcName, ALocalName: String);
  var
    Local  : TRsmLocal;
    ProcIdx: Integer;
  begin
    Local := FindScannedLocal(AProcName, ALocalName, ProcIdx);
    Assert.AreEqual(Ord(eaNotEnum),
      Ord(FReader.ClassifyEnumTypeIndex(FReader.Procs[ProcIdx].SourceFileIdx, Local.TypeIdx)),
      Format('%s.%s (type index $%x)', [AProcName, ALocalName, Local.TypeIdx]));
    for var Ordinal: Integer := 0 to 2 do
      ExpectNoElement(AProcName, ALocalName, Ordinal);
  end;

begin
  LoadReader(AUse64Bit);
  ExpectNotEnum('UeHidden', 'ACount');
  ExpectNotEnum('UeHidden', 'LUePoint');
  ExpectNotEnum('UeLocalType', 'ASeed');
  ExpectNotEnum('UnitEnumsProbe', 'Host');
  ExpectNotEnum('TUeHost.Describe', 'Self');
end;

/// <summary>
///   A type index resolves to the type's name also when the unit declares
///   the type itself, and to the unit that declares it when it is imported
///   -- the two TStatus differ in exactly that.
/// </summary>
procedure TRsmUnitEnumTests.DoTestTypeNamesAndDefinitions(AUse64Bit: Boolean);

  procedure ExpectType(const AProcName, ALocalName: String; AOrigin: TRsmTypeIndexOrigin;
    const ATypeName, ADeclaringUnit: String);
  var
    DefNumber: UInt32;
    DefSrcIdx: Integer;
    Local    : TRsmLocal;
    ProcIdx  : Integer;
    TypeName : String;
    Where    : String;
  begin
    Local := FindScannedLocal(AProcName, ALocalName, ProcIdx);
    Where := Format('%s.%s (type index $%x)', [AProcName, ALocalName, Local.TypeIdx]);
    Assert.AreEqual(Ord(AOrigin), Ord(FReader.ResolveProcTypeIndex(ProcIdx, Local.TypeIdx, TypeName)),
      Where + ': origin');
    Assert.AreEqual(ATypeName, TypeName, Where + ': type name');
    Assert.IsTrue(FReader.ResolveTypeDefinition(FReader.Procs[ProcIdx].SourceFileIdx, Local.TypeIdx,
      DefSrcIdx, DefNumber, TypeName), Where + ': the declaration was not found');
    Assert.AreEqual(ATypeName, TypeName, Where + ': type name of the declaration');
    Assert.IsTrue((DefSrcIdx >= 0) and (DefSrcIdx < FReader.SourceFiles.Count), Where + ': declaring unit');
    Assert.AreEqual(ADeclaringUnit, FReader.SourceFiles[DefSrcIdx].UnitName, Where + ': declaring unit');
    Assert.IsTrue(DefNumber > 0, Where + ': number in the declaring unit');
  end;

begin
  LoadReader(AUse64Bit);
  ExpectType('UeHidden', 'LUeHidden', tioUnitOwn, 'TUeHidden', FixtureUnit);
  ExpectType('UeHidden', 'LUePoint', tioUnitOwn, 'TUePoint', FixtureUnit);
  ExpectType('UeLocalType', 'LUeInner', tioUnitOwn, 'TUeInner', FixtureUnit);
  ExpectType('UeImported', 'LUeOne', tioImported, 'TStatus', 'DebugTarget.EnumAlpha');
  ExpectType('UeImported', 'LUeTwo', tioImported, 'TStatus', 'DebugTarget.EnumBeta');
  ExpectType('UeImported', 'LUeColor', tioImported, 'TUeColor', FixtureTypesUnit);
  ExpectType('UeImported', 'LUeMode', tioImported, 'TUeHost.TMode', FixtureTypesUnit);
  ExpectType('TUeHost.Describe', 'LUeColor', tioUnitOwn, 'TUeColor', FixtureTypesUnit);
  ExpectType('TUeHost.Describe', 'LUeMode', tioUnitOwn, 'TUeHost.TMode', FixtureTypesUnit);
  ExpectType('TUeHost.Describe', 'Self', tioUnitOwn, 'TUeHost', FixtureTypesUnit);
end;

/// <summary>
///   Unit-level variables: GUeHidden is of an enum the unit declares,
///   GUeColor of one it imports, GUeSink is an Integer.
/// </summary>
procedure TRsmUnitEnumTests.DoTestUnitVariablesResolve(AUse64Bit: Boolean);
var
  Name    : String;
  SrcIdx  : Integer;
  TypeIdx : UInt32;
  TypeName: String;
begin
  LoadReader(AUse64Bit);
  Assert.AreEqual(Ord(tioUnitOwn), Ord(FReader.ResolveGlobalTypeIndex('GUeHidden', TypeIdx, TypeName)),
    Format('GUeHidden: origin of the type index $%x', [TypeIdx]));
  Assert.AreEqual('TUeHidden', TypeName, 'type name of GUeHidden');
  Assert.IsTrue(FReader.Scanner.GlobalSourceFileIdx.TryGetValue('guehidden', SrcIdx), 'GUeHidden has no unit');
  Assert.AreEqual(Ord(eaEnum), Ord(FReader.ClassifyEnumTypeIndex(SrcIdx, TypeIdx)), 'GUeHidden is not an enum');
  Assert.IsTrue(FReader.TryGetEnumElementName(SrcIdx, TypeIdx, 2, Name), 'GUeHidden: no element with the value 2');
  Assert.AreEqual('uehAll', Name, 'GUeHidden: element with the value 2');

  Assert.AreEqual(Ord(tioImported), Ord(FReader.ResolveGlobalTypeIndex('GUeColor', TypeIdx, TypeName)),
    Format('GUeColor: origin of the type index $%x', [TypeIdx]));
  Assert.AreEqual('TUeColor', TypeName, 'type name of GUeColor');
  Assert.IsTrue(FReader.Scanner.GlobalSourceFileIdx.TryGetValue('guecolor', SrcIdx), 'GUeColor has no unit');
  Assert.IsTrue(FReader.TryGetEnumElementName(SrcIdx, TypeIdx, 1, Name), 'GUeColor: no element with the value 1');
  Assert.AreEqual('ueGreen', Name, 'GUeColor: element with the value 1');

  Assert.AreEqual(Ord(tioImported), Ord(FReader.ResolveGlobalTypeIndex('GUeSink', TypeIdx, TypeName)),
    Format('GUeSink: origin of the type index $%x', [TypeIdx]));
  Assert.IsTrue(FReader.Scanner.GlobalSourceFileIdx.TryGetValue('guesink', SrcIdx), 'GUeSink has no unit');
  Assert.AreEqual(Ord(eaNotEnum), Ord(FReader.ClassifyEnumTypeIndex(SrcIdx, TypeIdx)), 'GUeSink (Integer) is an enum');
end;

/// <summary>
///   Fields: the field record carries the type index in the numbering of
///   the unit it stands in. FUeLevel's enum has values up to 300, FUeMode's
///   is nested in the class itself.
/// </summary>
procedure TRsmUnitEnumTests.DoTestEnumFieldsResolve(AUse64Bit: Boolean);

  procedure ExpectField(const AFieldName, ATypeName: String; AOrdinal: Integer; const AElement: String);
  var
    Member  : TRsmClassMember;
    Name    : String;
    TypeName: String;
  begin
    Assert.IsTrue(FReader.FindClassMember('TUeHost', AFieldName, Member), 'TUeHost.' + AFieldName + ' not found');
    Assert.IsTrue(Member.UnitTypeIdx <> 0, 'TUeHost.' + AFieldName + ' has no type index of its unit');
    Assert.AreEqual(FixtureTypesUnit, FReader.SourceFiles[Member.SourceFileIdx].UnitName,
      'unit of TUeHost.' + AFieldName);
    Assert.AreEqual(Ord(tioUnitOwn), Ord(FReader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx,
      TypeName)), Format('TUeHost.%s: origin of the type index $%x', [AFieldName, Member.UnitTypeIdx]));
    Assert.AreEqual(ATypeName, TypeName, 'type name of TUeHost.' + AFieldName);
    Assert.IsTrue(FReader.TryGetEnumElementName(Member.SourceFileIdx, Member.UnitTypeIdx, AOrdinal, Name),
      Format('TUeHost.%s: no element with the value %d', [AFieldName, AOrdinal]));
    Assert.AreEqual(AElement, Name, Format('TUeHost.%s: element with the value %d', [AFieldName, AOrdinal]));
  end;

begin
  LoadReader(AUse64Bit);
  ExpectField('FUeColor', 'TUeColor', 2, 'ueBlue');
  ExpectField('FUeMode', 'TUeHost.TMode', 2, 'umAuto');
  ExpectField('FUeLevel', 'TUeLevel', 300, 'uelHigh');
end;

/// <summary>
///   Whole-file audit of the fixture's symbol file against its enum
///   definition records; see AuditEnumVariables. The file holds the RTL as
///   well, so this covers the enums of many units.
/// </summary>
procedure TRsmUnitEnumTests.DoTestEnumDefinitionRecordsAgree(AUse64Bit: Boolean);
var
  Audit: TEnumVariableAudit;
begin
  LoadReader(AUse64Bit);
  Audit := AuditEnumVariables(FReader);
  Assert.IsTrue(Audit.Types > 50,
    Format('only %d enum types met in parameters and locals (%d variables)', [Audit.Types, Audit.Variables]));
  Assert.AreEqual(0, Audit.Wrong + Audit.Missing,
    Format('%d of %d enum types (%d variables) do not resolve to the elements of their definition record: ' +
      '%d with another name, %d without one; e.g.%s',
      [Audit.Wrong + Audit.Missing, Audit.Types, Audit.Variables, Audit.Wrong, Audit.Missing, Audit.Examples]));
  Assert.AreEqual('', Audit.NoDefinitionOther,
    'types with listed elements but without an enumeration definition, other than the Boolean types');
  Assert.Pass(Format('%d enum types in %d parameters and locals resolve (%d definition records without a unit, ' +
    '%d types declared in another unit than the record of their name, %d Boolean types)',
    [Audit.Types, Audit.Variables, Audit.DefsWithoutUnit, Audit.Elsewhere, Audit.NoDefinition]));
end;

/// <summary>
///   Live: evaluate without a type argument shows the element name for
///   parameters, locals, unit-level variables and fields of enum types, and
///   get_locals names the type. The values are the ones UnitEnumsProbe
///   passes. ALevel is 300 (two value bytes), ASign is -1.
/// </summary>
procedure TRsmUnitEnumTests.DoTestEnumVariablesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(AUse64Bit, ['hidden', 'local-type', 'imported', 'exported']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'hidden');
    Assert.AreEqual('uehSome (1)', Evaluate(Debugger, 'LUeHidden'), 'evaluate LUeHidden');
    Assert.AreEqual('uehSome (1)', Evaluate(Debugger, 'AHidden'), 'evaluate AHidden');
    Assert.AreEqual('uehSome (1)', Evaluate(Debugger, 'GUeHidden'), 'evaluate GUeHidden');
    Assert.AreEqual('5', Evaluate(Debugger, 'ACount').Split([' '])[0], 'evaluate ACount');
    Assert.AreEqual('2', Evaluate(Debugger, 'LUePoint.UeY').Split([' '])[0], 'evaluate LUePoint.UeY');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.AreEqual('TUeHidden', FindLiveLocal(Locals, 'LUeHidden').TypeName, 'type name of LUeHidden');
    Assert.AreEqual('TUePoint', FindLiveLocal(Locals, 'LUePoint').TypeName, 'type name of LUePoint');
    Assert.AreEqual('Integer', FindLiveLocal(Locals, 'ACount').TypeName, 'type name of ACount');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'local-type');
    Assert.AreEqual('ueiThird (2)', Evaluate(Debugger, 'LUeInner'), 'evaluate LUeInner');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'imported');
    Assert.AreEqual('saDone (2)', Evaluate(Debugger, 'LUeOne'), 'evaluate LUeOne');
    Assert.AreEqual('saDone (2)', Evaluate(Debugger, 'AOne'), 'evaluate AOne');
    Assert.AreEqual('sbActive (5)', Evaluate(Debugger, 'LUeTwo'), 'evaluate LUeTwo');
    Assert.AreEqual('sbActive (5)', Evaluate(Debugger, 'ATwo'), 'evaluate ATwo');
    Assert.AreEqual('ueBlue (2)', Evaluate(Debugger, 'LUeColor'), 'evaluate LUeColor');
    Assert.AreEqual('ueBlue (2)', Evaluate(Debugger, 'AColor'), 'evaluate AColor');
    Assert.AreEqual('ueBlue (2)', Evaluate(Debugger, 'GUeColor'), 'evaluate GUeColor');
    Assert.AreEqual('uelMid (40)', Evaluate(Debugger, 'LUeLevel'), 'evaluate LUeLevel');
    Assert.AreEqual('uesPlus (1)', Evaluate(Debugger, 'LUeSign'), 'evaluate LUeSign');
    Assert.AreEqual('umOn (1)', Evaluate(Debugger, 'LUeMode'), 'evaluate LUeMode');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.AreEqual('TStatus', FindLiveLocal(Locals, 'LUeOne').TypeName, 'type name of LUeOne');
    Assert.AreEqual('TUeHost.TMode', FindLiveLocal(Locals, 'LUeMode').TypeName, 'type name of LUeMode');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'exported');
    Assert.AreEqual('umAuto (2)', Evaluate(Debugger, 'AMode'), 'evaluate AMode');
    Assert.AreEqual('ueGreen (1)', Evaluate(Debugger, 'AColor'), 'evaluate AColor');
    Assert.AreEqual('uelHigh (300)', Evaluate(Debugger, 'ALevel'), 'evaluate ALevel');
    Assert.AreEqual('uesMinus (-1)', Evaluate(Debugger, 'ASign'), 'evaluate ASign');
    Assert.AreEqual('umAuto (2)', Evaluate(Debugger, 'LUeMode'), 'evaluate LUeMode');
    Assert.AreEqual('ueGreen (1)', Evaluate(Debugger, 'LUeColor'), 'evaluate LUeColor');
    Assert.AreEqual('uelHigh (300)', Evaluate(Debugger, 'LUeLevel'), 'evaluate LUeLevel');
    Assert.AreEqual('uesMinus (-1)', Evaluate(Debugger, 'LUeSign'), 'evaluate LUeSign');
    Assert.AreEqual('ueGreen (1)', Evaluate(Debugger, 'Self.FUeColor'), 'evaluate Self.FUeColor');
    Assert.AreEqual('umAuto (2)', Evaluate(Debugger, 'Self.FUeMode'), 'evaluate Self.FUeMode');
    Assert.AreEqual('uelHigh (300)', Evaluate(Debugger, 'Self.FUeLevel'), 'evaluate Self.FUeLevel');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.AreEqual('TUeColor', FindLiveLocal(Locals, 'LUeColor').TypeName, 'type name of LUeColor');
    Assert.AreEqual('TUeHost', FindLiveLocal(Locals, 'Self').TypeName, 'type name of Self');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   An element name reaches the reader as the constant record carries it:
///   one of 71 characters (the record's name length is a byte, not capped
///   at 64) and one with a letter outside ASCII (UTF-8 in the record).
/// </summary>
procedure TRsmUnitEnumTests.DoTestElementNamesUnshortened(AUse64Bit: Boolean);
const
  LongElement   = 'uelnAnElementNameThatIsDeliberatelyLongerThanSixtyFourCharactersInTotal';
  UmlautElement = 'ueuGr'#$00FC'n';
begin
  LoadReader(AUse64Bit);
  Assert.IsTrue(Length(LongElement) > 64, 'fixture: the long element name is not longer than 64 characters');
  ExpectElements('UeDerived', 'LUeLongName', [0, 1], ['uelnShort', LongElement]);
  ExpectElements('UeDerived', 'LUeUmlaut', [0, 1], [UmlautElement, 'ueuBlau']);
end;

/// <summary>
///   Types that are an enum only through another type resolve to the
///   elements of that type: another name for an imported enum and for an
///   enum of the unit itself, and a distinct type made from an enum
///   (type TUeColor). Another name carries the number of the type it
///   stands for; the distinct type is an import entry of its own that
///   leads to the same declaration.
/// </summary>
procedure TRsmUnitEnumTests.DoTestDerivedEnumTypes(AUse64Bit: Boolean);
var
  Local  : TRsmLocal;
  ProcIdx: Integer;
begin
  LoadReader(AUse64Bit);
  ExpectElements('UeDerived', 'LUeAlias', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeDerived', 'AAlias', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeDerived', 'LUeHiddenAlias', [0, 1, 2], ['uehNone', 'uehSome', 'uehAll']);
  ExpectElements('UeDerived', 'LUeDistinct', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeDerived', 'ADistinct', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  // A subrange of an enum is the open case (DPT.Rsm.Format.md, gap "subrange
  // of an enumeration"): its definition record names the enumeration, but
  // not the subrange's own number, so nothing ties the variable's type to
  // it. The type is located and reported as no enumeration. When this
  // assertion fails because subranges resolve, expect ueGreen / ueBlue here.
  Local := FindScannedLocal('UeDerived', 'LUeSub', ProcIdx);
  Assert.AreEqual(Ord(eaNotEnum), Ord(FReader.ClassifyEnumTypeIndex(FReader.Procs[ProcIdx].SourceFileIdx,
    Local.TypeIdx)), Format('UeDerived.LUeSub (type index $%x)', [Local.TypeIdx]));
end;

/// <summary>
///   Live values of the types of UeDerived: evaluate shows the element
///   name for another name of an enum, for a distinct type made from one,
///   for elements with a long and with a non-ASCII name, and for the
///   element of a scoped enum. A session of
///   its own, because the other live test already uses four breakpoints.
/// </summary>
procedure TRsmUnitEnumTests.DoTestDerivedEnumVariablesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, ['derived']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'derived');
    Assert.AreEqual('ueGreen (1)', Evaluate(Debugger, 'LUeAlias'), 'evaluate LUeAlias');
    Assert.AreEqual('ueGreen (1)', Evaluate(Debugger, 'AAlias'), 'evaluate AAlias');
    Assert.AreEqual('ueBlue (2)', Evaluate(Debugger, 'LUeDistinct'), 'evaluate LUeDistinct');
    Assert.AreEqual('ueBlue (2)', Evaluate(Debugger, 'ADistinct'), 'evaluate ADistinct');
    Assert.AreEqual('uehAll (2)', Evaluate(Debugger, 'LUeHiddenAlias'), 'evaluate LUeHiddenAlias');
    Assert.AreEqual('uelnAnElementNameThatIsDeliberatelyLongerThanSixtyFourCharactersInTotal (1)',
      Evaluate(Debugger, 'LUeLongName'), 'evaluate LUeLongName');
    Assert.AreEqual('ueuBlau (1)', Evaluate(Debugger, 'LUeUmlaut'), 'evaluate LUeUmlaut');
    Assert.AreEqual('uescSecond (1)', Evaluate(Debugger, 'LUeScoped'), 'evaluate LUeScoped');
  finally
    Debugger.Free;
  end;
end;

procedure TRsmUnitEnumTests.TestOwnEnumVariablesResolve32;
begin
  DoTestOwnEnumVariablesResolve(False);
end;

procedure TRsmUnitEnumTests.TestImportedEnumVariablesResolve32;
begin
  DoTestImportedEnumVariablesResolve(False);
end;

procedure TRsmUnitEnumTests.TestNonEnumsAreNotEnums32;
begin
  DoTestNonEnumsAreNotEnums(False);
end;

procedure TRsmUnitEnumTests.TestTypeNamesAndDefinitions32;
begin
  DoTestTypeNamesAndDefinitions(False);
end;

procedure TRsmUnitEnumTests.TestUnitVariablesResolve32;
begin
  DoTestUnitVariablesResolve(False);
end;

procedure TRsmUnitEnumTests.TestEnumFieldsResolve32;
begin
  DoTestEnumFieldsResolve(False);
end;

procedure TRsmUnitEnumTests.TestEnumDefinitionRecordsAgree32;
begin
  DoTestEnumDefinitionRecordsAgree(False);
end;

procedure TRsmUnitEnumTests.TestElementNamesUnshortened32;
begin
  DoTestElementNamesUnshortened(False);
end;

procedure TRsmUnitEnumTests.TestDerivedEnumTypes32;
begin
  DoTestDerivedEnumTypes(False);
end;

/// <summary>
///   Form bit $40 of a type-registry entry ($2A). A Win64 file sets it for
///   some types, a Win32 file for none. What it stands for is not known:
///   in the fixture program TMixedRec has it and TPoint3D, a record of
///   plain integers, has not -- but so has TPair, which holds a string
///   like TMixedRec, and a large program sets it on enumerations and
///   classes too. The bit does
///   not change the head of the entry: token and type number stand where
///   they always do. A reader that takes the bit for a chance hit loses the
///   type -- on the Win64 build of a large program that left 75 enumerated
///   types without a name, because the entry is the join between an import
///   and the declaration.
/// </summary>
procedure TRsmUnitEnumTests.DoTestWin64FormBitKeepsEntryHead(AUse64Bit: Boolean);
const
  FormBitWin64 = $40;
var
  Entry   : TRsmUnitTypeEntry;
  SrcIdx  : Integer;
  TypeIdx : UInt32;
  TypeName: String;
begin
  LoadReader(AUse64Bit);
  Assert.IsTrue(FReader.Scanner.GlobalSourceFileIdx.TryGetValue('gglobalmixed', SrcIdx), 'GGlobalMixed has no unit');

  Assert.IsTrue(FReader.Scanner.UnitTypes.FindTypeByName(SrcIdx, 'TMixedRec', Entry),
    'the type-registry entry of TMixedRec is not in the table of its unit');
  Assert.AreEqual(AUse64Bit, (Entry.Form and FormBitWin64) <> 0,
    Format('TMixedRec: form byte $%.2x -- the bit $40 is expected in the Win64 file and only there; ' +
      'without it this test has lost its subject', [Entry.Form]));
  Assert.AreEqual(Ord(tioUnitOwn), Ord(FReader.ResolveGlobalTypeIndex('GGlobalMixed', TypeIdx, TypeName)),
    Format('GGlobalMixed: origin of the type index $%x', [TypeIdx]));
  Assert.AreEqual('TMixedRec', TypeName, 'type name of GGlobalMixed');

  // Control: a neighbouring record without the bit.
  Assert.IsTrue(FReader.Scanner.UnitTypes.FindTypeByName(SrcIdx, 'TPoint3D', Entry),
    'the type-registry entry of TPoint3D is not in the table of its unit');
  Assert.IsTrue((Entry.Form and FormBitWin64) = 0, Format('TPoint3D: form byte $%.2x', [Entry.Form]));
end;

/// <summary>
///   The byte in front of the base type number of an enumeration
///   definition ($43) is $02 for a type declared under SCOPEDENUMS and $00
///   otherwise. The elements of a scoped enum are constant records like
///   any others.
/// </summary>
procedure TRsmUnitEnumTests.DoTestScopedEnumFlag(AUse64Bit: Boolean);

  function DefOf(const ALocalName: String): TRsmUnitEnumDef;
  var
    Local  : TRsmLocal;
    ProcIdx: Integer;
  begin
    Local := FindScannedLocal('UeDerived', ALocalName, ProcIdx);
    Assert.IsTrue(FReader.TryGetEnumTypeDef(FReader.Procs[ProcIdx].SourceFileIdx, Local.TypeIdx, Result),
      Format('UeDerived.%s (type index $%x) has no enumeration definition', [ALocalName, Local.TypeIdx]));
  end;

begin
  LoadReader(AUse64Bit);
  ExpectElements('UeDerived', 'LUeScoped', [0, 1], ['uescFirst', 'uescSecond']);
  Assert.IsTrue(DefOf('LUeScoped').Scoped, 'TUeScoped is declared under SCOPEDENUMS');
  Assert.IsFalse(DefOf('LUeHiddenAlias').Scoped, 'TUeHidden is not a scoped enum');
  Assert.IsFalse(DefOf('LUeAlias').Scoped, 'TUeColor is not a scoped enum');
end;

procedure TRsmUnitEnumTests.TestDerivedEnumVariablesLive32;
begin
  DoTestDerivedEnumVariablesLive(False);
end;

procedure TRsmUnitEnumTests.TestWin64FormBitKeepsEntryHead32;
begin
  DoTestWin64FormBitKeepsEntryHead(False);
end;

procedure TRsmUnitEnumTests.TestScopedEnumFlag32;
begin
  DoTestScopedEnumFlag(False);
end;

procedure TRsmUnitEnumTests.TestEnumVariablesLive32;
begin
  DoTestEnumVariablesLive(False);
end;

{$IFDEF CPUX64}
procedure TRsmUnitEnumTests.TestOwnEnumVariablesResolve64;
begin
  DoTestOwnEnumVariablesResolve(True);
end;

procedure TRsmUnitEnumTests.TestImportedEnumVariablesResolve64;
begin
  DoTestImportedEnumVariablesResolve(True);
end;

procedure TRsmUnitEnumTests.TestNonEnumsAreNotEnums64;
begin
  DoTestNonEnumsAreNotEnums(True);
end;

procedure TRsmUnitEnumTests.TestTypeNamesAndDefinitions64;
begin
  DoTestTypeNamesAndDefinitions(True);
end;

procedure TRsmUnitEnumTests.TestUnitVariablesResolve64;
begin
  DoTestUnitVariablesResolve(True);
end;

procedure TRsmUnitEnumTests.TestEnumFieldsResolve64;
begin
  DoTestEnumFieldsResolve(True);
end;

procedure TRsmUnitEnumTests.TestEnumDefinitionRecordsAgree64;
begin
  DoTestEnumDefinitionRecordsAgree(True);
end;

procedure TRsmUnitEnumTests.TestElementNamesUnshortened64;
begin
  DoTestElementNamesUnshortened(True);
end;

procedure TRsmUnitEnumTests.TestDerivedEnumTypes64;
begin
  DoTestDerivedEnumTypes(True);
end;

procedure TRsmUnitEnumTests.TestDerivedEnumVariablesLive64;
begin
  DoTestDerivedEnumVariablesLive(True);
end;

procedure TRsmUnitEnumTests.TestWin64FormBitKeepsEntryHead64;
begin
  DoTestWin64FormBitKeepsEntryHead(True);
end;

procedure TRsmUnitEnumTests.TestScopedEnumFlag64;
begin
  DoTestScopedEnumFlag(True);
end;

procedure TRsmUnitEnumTests.TestEnumVariablesLive64;
begin
  DoTestEnumVariablesLive(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmUnitEnumTests);

end.
