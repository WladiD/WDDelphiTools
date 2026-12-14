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
  DPT.MapFileParser,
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

  /// <summary>
  ///   Result of AuditMemberTyping: how far the members of the classes and
  ///   records of a symbol file are typed.
  /// </summary>
  TMemberTypingAudit = record
    /// Classes and records with at least one member.
    Structs        : Integer;
    Members        : Integer;
    /// Members with the type index of their field record ($2C).
    WithUnitIndex  : Integer;
    /// ... whose index resolves to a type name in the record's unit.
    Named          : Integer;
    /// Members typed with a class or record.
    StructTyped    : Integer;
    /// Members typed as a pointer to a record.
    PointerTyped   : Integer;
    /// Structs none of whose members has a type index, and their members.
    StructsWithout : Integer;
    MembersInThose : Integer;
    /// Of those structs: the records, the instantiations of a generic type
    /// (a name with '<'), those with a name of more than 40 characters and
    /// the classes of closures (a name with '$ActRec').
    WithoutRecords : Integer;
    WithoutGeneric : Integer;
    WithoutLongName: Integer;
    WithoutClosure : Integer;
    /// The generic types with the most such instantiations, with the count.
    WithoutGenericTop: String;
    /// The first of those structs that are neither generic nor long-named.
    WithoutExamples: String;
    function Summary: String;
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
    procedure DoTestEnumFieldsOfOddStructsResolve(AUse64Bit: Boolean);
    procedure DoTestEnumFieldsOfOddStructsLive(AUse64Bit: Boolean);
    procedure DoTestFieldRecordItems(AUse64Bit: Boolean);
    procedure DoTestFieldStructTypes(AUse64Bit: Boolean);
    procedure DoTestFieldItemsLive(AUse64Bit: Boolean);
    procedure DoTestBracketedClosureNames(AUse64Bit: Boolean);
    procedure DoTestMemberTypingCoverage(AUse64Bit: Boolean);
    procedure DoTestRecordFieldTables(AUse64Bit: Boolean);
    procedure DoTestRecordFieldTablesLive(AUse64Bit: Boolean);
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
    [Test]
    procedure TestEnumFieldsOfOddStructsResolve32;
    [Test]
    procedure TestEnumFieldsOfOddStructsLive32;
    [Test]
    procedure TestFieldRecordItems32;
    [Test]
    procedure TestFieldStructTypes32;
    [Test]
    procedure TestFieldItemsLive32;
    [Test]
    procedure TestBracketedClosureNames32;
    [Test]
    procedure TestMemberTypingCoverage32;
    [Test]
    procedure TestRecordFieldTables32;
    [Test]
    procedure TestRecordFieldTablesLive32;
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
    [Test]
    procedure TestEnumFieldsOfOddStructsResolve64;
    [Test]
    procedure TestEnumFieldsOfOddStructsLive64;
    [Test]
    procedure TestFieldRecordItems64;
    [Test]
    procedure TestFieldStructTypes64;
    [Test]
    procedure TestFieldItemsLive64;
    [Test]
    procedure TestBracketedClosureNames64;
    [Test]
    procedure TestMemberTypingCoverage64;
    [Test]
    procedure TestRecordFieldTables64;
    [Test]
    procedure TestRecordFieldTablesLive64;
    [Test]
    procedure TestFrameAllocatedByAddRsp64;
    {$ENDIF}
  end;

function AuditEnumVariables(AReader: TRsmReader; AMaxExamples: Integer = 10): TEnumVariableAudit;
function AuditMemberTyping(AReader: TRsmReader): TMemberTypingAudit;

implementation

const
  FixtureUnitFile  = 'DebugTarget.UnitEnums.pas';
  FixtureTypesFile = 'DebugTarget.UnitEnums.Types.pas';
  FixtureFieldsFile = 'DebugTarget.UnitEnums.Fields.pas';
  FixtureUnit      = 'DebugTarget.UnitEnums';
  FixtureTypesUnit = 'DebugTarget.UnitEnums.Types';
  PauseTimeoutMs   = 10000;
  // Floors of TestMemberTypingCoverage. Measured: 6,625 of 6,697 members
  // (Win32) and 6,831 of 6,903 (Win64) carry a type index, 94.9 % / 94.7 %
  // of the indexes resolve to a name, 956 / 988 members are typed with a
  // class or record.
  MemberIndexFloorPercent = 95;
  MemberNamedFloorPercent = 90;
  MemberStructTypedFloor  = 850;

function TMemberTypingAudit.Summary: String;
begin
  Result := Format('%d structs with %d members: %d with the type index of a field record (%d of those ' +
    'resolve to a type name), %d typed with a class or record, %d as a pointer to a record; ' +
    '%d structs (%d members) without any type index -- %d of them records, %d instantiations of a ' +
    'generic type (most often:%s), %d classes of closures, %d with a name over 40 characters; others e.g.%s',
    [Structs, Members, WithUnitIndex, Named, StructTyped, PointerTyped, StructsWithout, MembersInThose,
     WithoutRecords, WithoutGeneric, WithoutGenericTop, WithoutClosure, WithoutLongName, WithoutExamples]);
end;

/// <summary>
///   Counts how far the members of the loaded file's classes and records
///   are typed: by the type index of their field record, by a type name
///   that index resolves to, by a class or record, by a pointer target.
/// </summary>
function AuditMemberTyping(AReader: TRsmReader): TMemberTypingAudit;
var
  Any       : Boolean;
  Base      : String;
  BaseCounts: TArray<Integer>;
  BaseIdx   : Integer;
  BaseIndex : IKeyValue<String, Integer>;
  BaseNames : TArray<String>;
  Best      : Integer;
  I         : Integer;
  M         : Integer;
  Member    : TRsmClassMember;
  Members   : IList<TRsmClassMember>;
  Name      : String;
  Plain     : Integer;
  Structs   : IKeyValue<UInt32, Boolean>;
  TypeName  : String;
begin
  Result := Default(TMemberTypingAudit);
  Plain := 0;
  BaseIndex := Collections.NewPlainKeyValue<String, Integer>;
  // The reader finds a struct by its TypeIdx with a linear search; asked
  // for every member of a large file that is quadratic.
  Structs := Collections.NewPlainKeyValue<UInt32, Boolean>;
  for I := 0 to AReader.Classes.Count - 1 do
    Structs[AReader.Classes[I].TypeIdx] := True;
  for I := 0 to AReader.Classes.Count - 1 do
  begin
    Members := AReader.Classes[I].Members;
    if (Members = nil) or (Members.Count = 0) then Continue;
    Inc(Result.Structs);
    Inc(Result.Members, Members.Count);
    Any := False;
    for M := 0 to Members.Count - 1 do
    begin
      Member := Members[M];
      if Member.UnitTypeIdx <> 0 then
      begin
        Any := True;
        Inc(Result.WithUnitIndex);
        if (AReader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx, TypeName) <> tioUnknown) and
           (TypeName <> '') then
          Inc(Result.Named);
      end;
      if (Member.TypeIdx <> 0) and Structs.ContainsKey(Member.TypeIdx) then
        Inc(Result.StructTyped);
      if Member.PointerTargetTypeIdx <> 0 then
        Inc(Result.PointerTyped);
    end;
    if not Any then
    begin
      Inc(Result.StructsWithout);
      Inc(Result.MembersInThose, Members.Count);
      Name := AReader.Classes[I].Name;
      if AReader.Classes[I].Kind = skRecord then
        Inc(Result.WithoutRecords);
      if Name.Contains('$ActRec') then
        Inc(Result.WithoutClosure)
      else if Name.Contains('<') then
      begin
        Inc(Result.WithoutGeneric);
        Base := Name.Substring(0, Name.IndexOf('<'));
        if not BaseIndex.TryGetValue(Base, BaseIdx) then
        begin
          BaseIdx := Length(BaseNames);
          BaseIndex[Base] := BaseIdx;
          SetLength(BaseNames, BaseIdx + 1);
          SetLength(BaseCounts, BaseIdx + 1);
          BaseNames[BaseIdx] := Base;
        end;
        Inc(BaseCounts[BaseIdx]);
      end;
      if Length(Name) > 40 then
        Inc(Result.WithoutLongName);
      if (not Name.Contains('<')) and (not Name.Contains('$ActRec')) and (Length(Name) <= 40) then
      begin
        Inc(Plain);
        if Plain <= 16 then
          Result.WithoutExamples := Result.WithoutExamples + Format(' %s (%d)', [Name, Members.Count]);
      end;
    end;
  end;
  for I := 1 to 10 do
  begin
    Best := -1;
    for M := 0 to High(BaseCounts) do
      if (BaseCounts[M] > 0) and ((Best < 0) or (BaseCounts[M] > BaseCounts[Best])) then
        Best := M;
    if Best < 0 then Break;
    Result.WithoutGenericTop := Result.WithoutGenericTop + Format(' %s (%d)', [BaseNames[Best], BaseCounts[Best]]);
    BaseCounts[Best] := 0;
  end;
end;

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
  Files: array[0..2] of String = (FixtureUnitFile, FixtureTypesFile, FixtureFieldsFile);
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
///   leads to the same declaration. A subrange of an enum resolves to the
///   elements of the enum as well.
/// </summary>
procedure TRsmUnitEnumTests.DoTestDerivedEnumTypes(AUse64Bit: Boolean);
begin
  LoadReader(AUse64Bit);
  ExpectElements('UeDerived', 'LUeAlias', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeDerived', 'AAlias', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeDerived', 'LUeHiddenAlias', [0, 1, 2], ['uehNone', 'uehSome', 'uehAll']);
  ExpectElements('UeDerived', 'LUeDistinct', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  ExpectElements('UeDerived', 'ADistinct', [0, 1, 2], ['ueRed', 'ueGreen', 'ueBlue']);
  // A subrange of an enum (TUeSub = ueGreen..ueBlue, the enumeration
  // imported): its definition names the enumeration but not the subrange's
  // own number -- that is the definition's place among the definitions of
  // the unit (DPT.Rsm.Format.md, type definitions of a unit).
  ExpectElements('UeDerived', 'LUeSub', [1, 2], ['ueGreen', 'ueBlue']);
  ExpectElements('UeDerived', 'ASub', [1, 2], ['ueGreen', 'ueBlue']);
end;

/// <summary>
///   Live values of the types of UeDerived: evaluate shows the element
///   name for another name of an enum, for a distinct type made from one,
///   for elements with a long and with a non-ASCII name, for the element
///   of a scoped enum and for a subrange of an enum. A session of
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
    Assert.AreEqual('ueBlue (2)', Evaluate(Debugger, 'LUeSub'), 'evaluate LUeSub');
    Assert.AreEqual('ueBlue (2)', Evaluate(Debugger, 'ASub'), 'evaluate ASub');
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

/// <summary>
///   Fields of enumerated types in structs the field linker used to leave
///   without the type index of their field record
///   (DebugTarget.UnitEnums.Fields): a field name of one character and one
///   of more than 40, a variant part, a class of the implementation
///   section, a record nested in a class. The member must carry the type
///   index of its unit, and that index must give the element name.
/// </summary>
procedure TRsmUnitEnumTests.DoTestEnumFieldsOfOddStructsResolve(AUse64Bit: Boolean);
var
  Failures: String;

  procedure ExpectMember(const AStructNames: array of String; const AFieldName: String; AOrdinal: Integer;
    const AElement: String);
  var
    Found  : Boolean;
    Member : TRsmClassMember;
    Name   : String;
    Struct : String;
  begin
    Found := False;
    for Struct in AStructNames do
      if FReader.FindClassMember(Struct, AFieldName, Member) then
      begin
        Found := True;
        Break;
      end;
    if not Found then
      Failures := Failures + Format(' %s.%s: no such member;', [AStructNames[0], AFieldName])
    else if Member.UnitTypeIdx = 0 then
      Failures := Failures + Format(' %s.%s: no type index of its unit;', [Struct, AFieldName])
    else if not FReader.TryGetEnumElementName(Member.SourceFileIdx, Member.UnitTypeIdx, AOrdinal, Name) then
      Failures := Failures + Format(' %s.%s: type index $%x of unit %d has no element %d;',
        [Struct, AFieldName, Member.UnitTypeIdx, Member.SourceFileIdx, AOrdinal])
    else if Name <> AElement then
      Failures := Failures + Format(' %s.%s: element %d is %s, expected %s;',
        [Struct, AFieldName, AOrdinal, Name, AElement]);
  end;

begin
  LoadReader(AUse64Bit);
  Failures := '';
  ExpectMember(['TUefShort'], 'C', 1, 'ueGreen');
  ExpectMember(['TUefLong'], 'UefAFieldNameThatIsLongerThanFortyCharactersInTotal', 2, 'ueBlue');
  ExpectMember(['TUefOuter'], 'UefAsColor', 2, 'ueBlue');
  ExpectMember(['TUefPlain'], 'FUefKind', 2, 'uefkTwo');
  ExpectMember(['TUefNested.TItem', 'TItem'], 'UefItemLevel', 40, 'uelMid');
  Assert.AreEqual('', Failures, 'fields without a resolving type index:' + Failures);
end;

/// <summary>
///   The same fields, and those of an anonymous record type and of generic
///   instantiations, evaluated in a running fixture.
/// </summary>
procedure TRsmUnitEnumTests.DoTestEnumFieldsOfOddStructsLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Failures: String;

  procedure Expect(const AName, AExpected: String);
  var
    EvalHint : String;
    EvalType : String;
    EvalValue: String;
  begin
    EvalType := '';
    if not Debugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint) then
      Failures := Failures + Format(' %s: failed (%s);', [AName, EvalHint])
    else if EvalValue <> AExpected then
      Failures := Failures + Format(' %s: %s, expected %s;', [AName, EvalValue, AExpected]);
  end;

begin
  Failures := '';
  Debugger := StartSession(AUse64Bit, ['fields']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'fields');
    Expect('LUefShort.C', 'ueGreen (1)');
    Expect('GUefShort.C', 'ueGreen (1)');
    Expect('LUefLong.UefAFieldNameThatIsLongerThanFortyCharactersInTotal', 'ueBlue (2)');
    Expect('LUefOuter.UefAsColor', 'ueBlue (2)');
    Expect('LUefOuter.UefInner.UefInnerColor', 'ueGreen (1)');
    Expect('LUefItem.UefItemLevel', 'uelMid (40)');
    Expect('LUefPlain.FUefKind', 'uefkTwo (2)');
    Expect('LUefNested.FUefItem.UefItemLevel', 'uelMid (40)');
    Expect('LUefBox.UefBoxColor', 'ueBlue (2)');
    Expect('LUefHolder.FUefHolderKind', 'uefkOne (1)');
  finally
    Debugger.Free;
  end;
  Assert.AreEqual('', Failures, 'fields that do not show their element:' + Failures);
end;

/// <summary>
///   A field record is a list of items behind its head (Format.md §4.9):
///   the declaration item, and optionally an attribute, a hint directive
///   with or without a message, a documentation comment, the declared
///   alias type and a type named in text. A reader that expects the
///   record to end right behind the declaration item loses every such
///   field -- and with it, because unconfirmed members of a class are
///   pruned, real members. TUefItems declares one field of each kind, each
///   followed by a field of an enum type.
///   <para>The members themselves come from the field table of the type
///   (Format.md §4.13 / §4.14), where an attribute makes the entry longer
///   and the visibility of a field is a byte in front of its name:
///   TUefGuarded is a record with a private field, a field with an
///   attribute and a method.</para>
///   <para>Leakage guard: each struct has exactly its declared members, in
///   the declared order, and the non-enum fields are no enumerations.</para>
/// </summary>
procedure TRsmUnitEnumTests.DoTestFieldRecordItems(AUse64Bit: Boolean);
type
  TExpectedField = record
    Name    : String;
    TypeName: String;
    Ordinal : Integer;
    Element : String;
  end;
const
  Guarded: array [0..3] of TExpectedField = (
    (Name: 'UefHidden';  TypeName: 'TUeColor'; Ordinal: 2;  Element: 'ueBlue'),
    (Name: 'UefShown';   TypeName: 'Integer';  Ordinal: -1; Element: ''),
    (Name: 'UefWatched'; TypeName: 'Integer';  Ordinal: -1; Element: ''),
    (Name: 'UefAfter';   TypeName: 'TUefKind'; Ordinal: 2;  Element: 'uefkTwo'));
  Items: array [0..9] of TExpectedField = (
    (Name: 'FUefVolatile';   TypeName: 'Integer';   Ordinal: -1; Element: ''),
    (Name: 'FUefAfterAttr';  TypeName: 'TUefKind';  Ordinal: 2;  Element: 'uefkTwo'),
    (Name: 'FUefOld';        TypeName: 'TUeColor';  Ordinal: 1;  Element: 'ueGreen'),
    (Name: 'FUefAfterOld';   TypeName: 'TUefKind';  Ordinal: 1;  Element: 'uefkOne'),
    (Name: 'FUefPlatform';   TypeName: 'TUeColor';  Ordinal: 2;  Element: 'ueBlue'),
    (Name: 'FUefAlias';      TypeName: 'Integer';   Ordinal: -1; Element: ''),
    (Name: 'FUefDocumented'; TypeName: 'TUeLevel';  Ordinal: 40; Element: 'uelMid'),
    (Name: 'FUefBytes';      TypeName: 'TBytes';    Ordinal: -1; Element: ''),
    (Name: 'FUefText';       TypeName: 'PAnsiChar'; Ordinal: -1; Element: ''),
    (Name: 'FUefLast';       TypeName: 'TUefKind';  Ordinal: 0;  Element: 'uefkNone'));
var
  Failures: String;

  procedure Check(const AStruct: String; const AFields: array of TExpectedField);
  var
    ClsIdx    : Integer;
    Element   : String;
    I         : Integer;
    LastOffset: Integer;
    Member    : TRsmClassMember;
    TypeName  : String;
  begin
    ClsIdx := FReader.FindClassByName(AStruct);
    Assert.IsTrue(ClsIdx >= 0, AStruct + ' not discovered');
    LastOffset := -1;
    for I := Low(AFields) to High(AFields) do
    begin
      if not FReader.FindClassMember(AStruct, AFields[I].Name, Member) then
      begin
        Failures := Failures + Format(' %s.%s: no such member;', [AStruct, AFields[I].Name]);
        Continue;
      end;
      if Integer(Member.Offset) <= LastOffset then
        Failures := Failures + Format(' %s.%s: offset %d not behind %d;',
          [AStruct, AFields[I].Name, Member.Offset, LastOffset]);
      LastOffset := Member.Offset;
      if Member.UnitTypeIdx = 0 then
      begin
        Failures := Failures + Format(' %s.%s: no type index of its unit;', [AStruct, AFields[I].Name]);
        Continue;
      end;
      TypeName := '';
      FReader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx, TypeName);
      if TypeName <> AFields[I].TypeName then
        Failures := Failures + Format(' %s.%s: type %s, expected %s;',
          [AStruct, AFields[I].Name, TypeName, AFields[I].TypeName]);
      if AFields[I].Element = '' then
      begin
        if FReader.ClassifyEnumTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx) = eaEnum then
          Failures := Failures + Format(' %s.%s: taken for an enumeration;', [AStruct, AFields[I].Name]);
      end
      else if not FReader.TryGetEnumElementName(Member.SourceFileIdx, Member.UnitTypeIdx, AFields[I].Ordinal,
                Element) then
        Failures := Failures + Format(' %s.%s: no element %d;', [AStruct, AFields[I].Name, AFields[I].Ordinal])
      else if Element <> AFields[I].Element then
        Failures := Failures + Format(' %s.%s: element %d is %s, expected %s;',
          [AStruct, AFields[I].Name, AFields[I].Ordinal, Element, AFields[I].Element]);
    end;
    if FReader.Classes[ClsIdx].Members.Count <> Length(AFields) then
      Failures := Failures + Format(' %s: %d members, declared %d;',
        [AStruct, FReader.Classes[ClsIdx].Members.Count, Length(AFields)]);
  end;

begin
  LoadReader(AUse64Bit);
  Failures := '';
  Check('TUefItems', Items);
  Check('TUefGuarded', Guarded);
  Assert.AreEqual('', Failures, 'fields and their records:' + Failures);
end;

/// <summary>
///   The type of a field is the type number of its field record, followed
///   from the unit of the record to the declaration of the type (Format.md
///   §4.9): a record by value, a record through a pointer alias -- found
///   by the NAME OF THE TYPE, the field is not named after it --, and a
///   class.
///   <para>Leakage guard: the Integer field next to them names no struct.</para>
/// </summary>
procedure TRsmUnitEnumTests.DoTestFieldStructTypes(AUse64Bit: Boolean);
var
  Member: TRsmClassMember;
  Target: Integer;
begin
  LoadReader(AUse64Bit);

  Assert.IsTrue(FReader.FindClassMember('TUefTyped', 'UefHead', Member), 'TUefTyped.UefHead');
  Target := FReader.FindStructByTypeIdx(Member.TypeIdx);
  Assert.IsTrue(Target >= 0, 'TUefTyped.UefHead must be typed with a struct');
  Assert.AreEqual('TUefShort', FReader.Classes[Target].Name, 'type of TUefTyped.UefHead');
  Assert.AreEqual<UInt32>(0, Member.PointerTargetTypeIdx, 'UefHead is no pointer');

  Assert.IsTrue(FReader.FindClassMember('TUefTyped', 'UefLink', Member), 'TUefTyped.UefLink');
  Assert.AreEqual<UInt32>(0, Member.TypeIdx, 'UefLink holds a pointer, not the record');
  Target := FReader.FindStructByTypeIdx(Member.PointerTargetTypeIdx);
  Assert.IsTrue(Target >= 0, 'TUefTyped.UefLink must name the record it points to');
  Assert.AreEqual('TUefShort', FReader.Classes[Target].Name, 'target of TUefTyped.UefLink');

  Assert.IsTrue(FReader.FindClassMember('TUefTyped', 'UefOwner', Member), 'TUefTyped.UefOwner');
  Target := FReader.FindStructByTypeIdx(Member.TypeIdx);
  Assert.IsTrue(Target >= 0, 'TUefTyped.UefOwner must be typed with a struct');
  Assert.AreEqual('TUefPlain', FReader.Classes[Target].Name, 'type of TUefTyped.UefOwner');
  Assert.IsTrue(FReader.Classes[Target].Kind = skClass, 'TUefPlain is a class');

  Assert.IsTrue(FReader.FindClassMember('TUefTyped', 'UefCount', Member), 'TUefTyped.UefCount');
  Assert.AreEqual<UInt32>(0, Member.TypeIdx, 'UefCount is an Integer, no struct');
  Assert.AreEqual<UInt32>(0, Member.PointerTargetTypeIdx, 'UefCount is an Integer, no pointer to a struct');
end;

/// <summary>
///   The fields of TUefItems and TUefTyped, evaluated in a running fixture.
/// </summary>
procedure TRsmUnitEnumTests.DoTestFieldItemsLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Failures: String;

  procedure Expect(const AName, AExpected: String);
  var
    EvalHint : String;
    EvalType : String;
    EvalValue: String;
  begin
    EvalType := '';
    if not Debugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint) then
      Failures := Failures + Format(' %s: failed (%s);', [AName, EvalHint])
    else if (EvalValue <> AExpected) and (EvalValue.Split([' '])[0] <> AExpected) then
      Failures := Failures + Format(' %s: %s, expected %s;', [AName, EvalValue, AExpected]);
  end;

begin
  Failures := '';
  Debugger := StartSession(AUse64Bit, ['items']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'items');
    Expect('LUefItems.FUefVolatile', '20');
    Expect('LUefItems.FUefAfterAttr', 'uefkOne (1)');
    Expect('LUefItems.FUefOld', 'ueGreen (1)');
    Expect('LUefItems.FUefAfterOld', 'uefkTwo (2)');
    Expect('LUefItems.FUefPlatform', 'ueBlue (2)');
    Expect('LUefItems.FUefAlias', '21');
    Expect('LUefItems.FUefDocumented', 'uelMid (40)');
    Expect('LUefItems.FUefLast', 'uefkOne (1)');
    Expect('LUefTyped.UefHead.C', 'ueGreen (1)');
    Expect('LUefTyped.UefLink.C', 'ueBlue (2)');
    Expect('LUefTyped.UefOwner.FUefKind', 'uefkTwo (2)');
    Expect('LUefTyped.UefCount', '23');
    Expect('LUefGuarded.UefHidden', 'ueBlue (2)');
    Expect('LUefGuarded.UefShown', '24');
    Expect('LUefGuarded.UefWatched', '25');
    Expect('LUefGuarded.UefAfter', 'uefkTwo (2)');
  finally
    Debugger.Free;
  end;
  Assert.AreEqual('', Failures, 'fields that do not show their value:' + Failures);
end;

/// <summary>
///   The compiler writes a number in square brackets into the names of
///   the closures of a routine: the anonymous methods of the two
///   UefOverload routines are both the routine
///   <c>UefOverload[0]$ActRec.$0$Body</c> (the run-time library has other
///   numbers, e.g. <c>TVirtualInterface.Create[1]$ActRec</c>). A name
///   alphabet without the brackets drops these routines, and a stop inside
///   one has no routine to belong to.
///   <para>Checked against the .map: at the address of each body the map
///   names the same routine. Leakage guard: the two bodies are distinct
///   routines of the fixture unit.</para>
/// </summary>
procedure TRsmUnitEnumTests.DoTestBracketedClosureNames(AUse64Bit: Boolean);
const
  BodyName = 'UefOverload[0]$ActRec.$0$Body';
  UnitName = 'DebugTarget.UnitEnums.Fields';
var
  Anchor: Integer;
  Bodies: TArray<Integer>;
  Delta : Int64;
  I     : Integer;
  Map   : TMapFileParser;
  MapVa : UInt64;
begin
  LoadReader(AUse64Bit);
  Bodies := nil;
  for I := 0 to FReader.Procs.Count - 1 do
    if FReader.Procs[I].Name = BodyName then
      Bodies := Bodies + [I];
  Assert.AreEqual(2, Integer(Length(Bodies)), 'closure bodies of the two UefOverload routines');
  Assert.AreNotEqual<NativeUInt>(FReader.Procs[Bodies[0]].SegmentOffset, FReader.Procs[Bodies[1]].SegmentOffset,
    'the two bodies are two routines');

  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    // The shared distance between the reader's addresses and the map's,
    // taken from a routine of the same unit whose name is unique.
    Anchor := FReader.FindProcByName('UnitEnumFieldsProbe');
    Assert.IsTrue(Anchor >= 0, 'UnitEnumFieldsProbe not found');
    MapVa := Map.VAFromUnitAndProcName(UnitName, 'UnitEnumFieldsProbe');
    Assert.IsTrue(MapVa <> 0, 'UnitEnumFieldsProbe not found in the .map');
    Delta := Int64(MapVa) - Int64(FReader.Procs[Anchor].SegmentOffset);
    for I in Bodies do
    begin
      Assert.AreEqual(UnitName, FReader.DeclaringUnitOfProc(I), 'unit of the closure body');
      Assert.AreEqual(UnitName + '.' + BodyName,
        Map.ProcNameFromAddr(UInt64(Int64(FReader.Procs[I].SegmentOffset) + Delta)),
        'the .map must name the closure body at the address the reader gives it');
    end;
  finally
    Map.Free;
  end;
end;

{$IFDEF CPUX64}
/// <summary>
///   dcc64 allocates a frame of exactly 128 bytes with
///   <c>add rsp,-128</c> (<c>48 83 C4 80</c>): 128 does not fit the signed
///   byte of <c>sub rsp,imm8</c>, -128 does. The frame logic has to read
///   that form like the <c>sub</c> it stands for. UefFields has such a
///   frame; the first assertion says so, so that a fixture change which
///   moves the frame size shows up here and not as a silent loss of the
///   case.
/// </summary>
procedure TRsmUnitEnumTests.TestFrameAllocatedByAddRsp64;
var
  Code    : TBytes;
  Debugger: TDebugger;
  Found   : Boolean;
  I       : Integer;
  Info    : TStackFrameInfo;
begin
  Debugger := StartSession(True, ['fields']);
  try
    WaitForMarker(Debugger, True, 'fields');
    Info := Debugger.GetStackFrameInfo(Debugger.LastThreadHit);
    Assert.IsTrue(Info.ProcedureName.Contains('UefFields'), 'stopped in ' + Info.ProcedureName);
    Code := Debugger.ReadProcessMemory(Info.StartAddress, 24);
    Found := False;
    for I := 0 to Length(Code) - 4 do
      if (Code[I] = $48) and (Code[I + 1] = $83) and (Code[I + 2] = $C4) and (Code[I + 3] = $80) then
        Found := True;
    Assert.IsTrue(Found,
      'fixture precondition: the prologue of UefFields no longer holds "add rsp,-128"; ' +
      'give the routine a 128-byte frame again');
    Assert.AreEqual(128, Info.LocalSize, 'frame size read from "add rsp,-128"');
    Assert.AreEqual('10', Evaluate(Debugger, 'ASeed').Split([' '])[0], 'parameter of a routine with that frame');
    Assert.AreEqual('ueGreen (1)', Evaluate(Debugger, 'LUefShort.C'), 'local of a routine with that frame');
  finally
    Debugger.Free;
  end;
end;
{$ENDIF}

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

procedure TRsmUnitEnumTests.TestEnumFieldsOfOddStructsResolve32;
begin
  DoTestEnumFieldsOfOddStructsResolve(False);
end;

procedure TRsmUnitEnumTests.TestEnumFieldsOfOddStructsLive32;
begin
  DoTestEnumFieldsOfOddStructsLive(False);
end;

procedure TRsmUnitEnumTests.TestFieldRecordItems32;
begin
  DoTestFieldRecordItems(False);
end;

procedure TRsmUnitEnumTests.TestFieldStructTypes32;
begin
  DoTestFieldStructTypes(False);
end;

procedure TRsmUnitEnumTests.TestFieldItemsLive32;
begin
  DoTestFieldItemsLive(False);
end;

procedure TRsmUnitEnumTests.TestBracketedClosureNames32;
begin
  DoTestBracketedClosureNames(False);
end;

/// <summary>
///   How far the members of the whole fixture file are typed. The numbers
///   are printed; the floors are a tripwire against losing the field
///   records of a struct kind again (a reader that demanded the closing
///   byte directly behind the owner number lost every record with a
///   message, an attribute or a further item, and with them the members).
/// </summary>
procedure TRsmUnitEnumTests.DoTestMemberTypingCoverage(AUse64Bit: Boolean);
var
  Audit: TMemberTypingAudit;
begin
  LoadReader(AUse64Bit);
  Audit := AuditMemberTyping(FReader);
  Writeln('  ' + Audit.Summary);
  Assert.IsTrue(Audit.Members > 3000, Format('only %d members', [Audit.Members]));
  Assert.IsTrue(Audit.WithUnitIndex * 100 >= Audit.Members * MemberIndexFloorPercent,
    Format('%d of %d members carry the type index of a field record, expected at least %d %%',
      [Audit.WithUnitIndex, Audit.Members, MemberIndexFloorPercent]));
  Assert.IsTrue(Audit.Named * 100 >= Audit.WithUnitIndex * MemberNamedFloorPercent,
    Format('%d of %d type indexes resolve to a name, expected at least %d %%',
      [Audit.Named, Audit.WithUnitIndex, MemberNamedFloorPercent]));
  Assert.IsTrue(Audit.StructTyped >= MemberStructTypedFloor,
    Format('%d members typed with a class or record, expected at least %d',
      [Audit.StructTyped, MemberStructTypedFloor]));
end;

procedure TRsmUnitEnumTests.TestMemberTypingCoverage32;
begin
  DoTestMemberTypingCoverage(False);
end;

/// <summary>
///   The members of a record come from the field table of its type
///   information when there is one, and from its field records when there
///   is none (Format.md §4.13):
///   <para>TUefEmpty has no fields. Its table has the count 0; the fields
///   of TUefAfterEmpty, whose type information follows directly, are not
///   its fields.</para>
///   <para>TUefManaged declares the operators Initialize and Finalize. Its
///   type information has the kind of a managed record instead of that of
///   a record and is read the same way.</para>
///   <para>TUefBare and TUefBareClass are declared with the type
///   information of fields switched off: the table of the record has the
///   count 0 although it has three fields, the class has none. Their
///   members are taken from the field records, with the offsets a record
///   of the same layout with type information has (TUefBareTwin).
///   TUefAfterBare, which follows TUefBare, keeps exactly its own.</para>
///   <para>The run-time library writes the type name of a System type
///   that begins with an underscore with an at-sign instead
///   (<c>@CACHE_DESCRIPTOR</c>); the field records of such a record still
///   belong to it, and a field of that type is typed with it.</para>
/// </summary>
procedure TRsmUnitEnumTests.DoTestRecordFieldTables(AUse64Bit: Boolean);
var
  Failures: String;

  function MemberNames(const AStruct: String): String;
  var
    Idx: Integer;
    M  : Integer;
  begin
    Idx := FReader.FindClassByName(AStruct);
    if Idx < 0 then Exit('<no struct>');
    Result := '';
    for M := 0 to FReader.Classes[Idx].Members.Count - 1 do
    begin
      if Result <> '' then
        Result := Result + ',';
      Result := Result + FReader.Classes[Idx].Members[M].Name;
    end;
  end;

  procedure ExpectMembers(const AStruct, AExpected: String);
  var
    Actual: String;
  begin
    Actual := MemberNames(AStruct);
    if Actual <> AExpected then
      Failures := Failures + Format(' %s: members "%s", expected "%s";', [AStruct, Actual, AExpected]);
  end;

  procedure ExpectEnum(const AStruct, AFieldName: String; AOrdinal: Integer; const AElement: String);
  var
    Member: TRsmClassMember;
    Name  : String;
  begin
    if not FReader.FindClassMember(AStruct, AFieldName, Member) then
      Failures := Failures + Format(' %s.%s: no such member;', [AStruct, AFieldName])
    else if Member.UnitTypeIdx = 0 then
      Failures := Failures + Format(' %s.%s: no type index of its unit;', [AStruct, AFieldName])
    else if not FReader.TryGetEnumElementName(Member.SourceFileIdx, Member.UnitTypeIdx, AOrdinal, Name) or
            (Name <> AElement) then
      Failures := Failures + Format(' %s.%s: element %d is "%s", expected %s;',
        [AStruct, AFieldName, AOrdinal, Name, AElement]);
  end;

  procedure ExpectStruct(const AStruct, AFieldName, ATypeName: String);
  var
    Member: TRsmClassMember;
    Target: Integer;
  begin
    if not FReader.FindClassMember(AStruct, AFieldName, Member) then
    begin
      Failures := Failures + Format(' %s.%s: no such member;', [AStruct, AFieldName]);
      Exit;
    end;
    Target := FReader.FindStructByTypeIdx(Member.TypeIdx);
    if Target < 0 then
      Failures := Failures + Format(' %s.%s: not typed with a struct, expected %s;',
        [AStruct, AFieldName, ATypeName])
    else if FReader.Classes[Target].Name <> ATypeName then
      Failures := Failures + Format(' %s.%s: typed with %s, expected %s;',
        [AStruct, AFieldName, FReader.Classes[Target].Name, ATypeName]);
  end;

  procedure ExpectOffsetOfTwin(const AStruct, ATwin, AFieldName: String);
  var
    Member: TRsmClassMember;
    Twin  : TRsmClassMember;
  begin
    if not FReader.FindClassMember(ATwin, AFieldName, Twin) then
      Failures := Failures + Format(' %s.%s: no such member;', [ATwin, AFieldName])
    else if not FReader.FindClassMember(AStruct, AFieldName, Member) then
      Failures := Failures + Format(' %s.%s: no such member;', [AStruct, AFieldName])
    else if Member.Offset <> Twin.Offset then
      Failures := Failures + Format(' %s.%s: offset %d, %s has it at %d;',
        [AStruct, AFieldName, Member.Offset, ATwin, Twin.Offset]);
  end;

var
  Idx: Integer;
begin
  LoadReader(AUse64Bit);
  Failures := '';

  ExpectMembers('TUefEmpty', '');
  ExpectMembers('TUefAfterEmpty', 'UefAeColor,UefAeCount');

  ExpectMembers('TUefManaged', 'UefMgColor,UefMgCount');
  ExpectEnum('TUefManaged', 'UefMgColor', 2, 'ueBlue');
  Idx := FReader.FindClassByName('TUefManaged');
  if (Idx >= 0) and (FReader.Classes[Idx].Kind <> skRecord) then
    Failures := Failures + ' TUefManaged: not a record;';

  ExpectMembers('TUefBareTwin', 'UefBareColor,UefBareCount,UefBareHead');
  ExpectMembers('TUefBare', 'UefBareColor,UefBareCount,UefBareHead');
  ExpectOffsetOfTwin('TUefBare', 'TUefBareTwin', 'UefBareColor');
  ExpectOffsetOfTwin('TUefBare', 'TUefBareTwin', 'UefBareCount');
  ExpectOffsetOfTwin('TUefBare', 'TUefBareTwin', 'UefBareHead');
  ExpectEnum('TUefBare', 'UefBareColor', 2, 'ueBlue');
  ExpectStruct('TUefBare', 'UefBareHead', 'TUefShort');
  ExpectMembers('TUefAfterBare', 'UefAbColor,UefAbCount');

  ExpectMembers('TUefBareClass', 'FUefBareKind,FUefBareCount');
  ExpectEnum('TUefBareClass', 'FUefBareKind', 2, 'uefkTwo');

  ExpectEnum('_CACHE_DESCRIPTOR', '_Type', 2, 'CacheData');
  ExpectStruct('_SYSTEM_LOGICAL_PROCESSOR_INFORMATION', 'Cache', '_CACHE_DESCRIPTOR');

  Assert.AreEqual('', Failures, 'record field tables:' + Failures);
end;

/// <summary>
///   The fields of the UefTables locals, evaluated in a running fixture:
///   the values prove the offsets the members got.
/// </summary>
procedure TRsmUnitEnumTests.DoTestRecordFieldTablesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Failures: String;

  procedure Expect(const AName, AExpected: String);
  var
    EvalHint : String;
    EvalType : String;
    EvalValue: String;
  begin
    EvalType := '';
    if not Debugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint) then
      Failures := Failures + Format(' %s: failed (%s);', [AName, EvalHint])
    else if (EvalValue <> AExpected) and (EvalValue.Split([' '])[0] <> AExpected) then
      Failures := Failures + Format(' %s: %s, expected %s;', [AName, EvalValue, AExpected]);
  end;

begin
  Failures := '';
  Debugger := StartSession(AUse64Bit, ['tables']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'tables');
    Expect('LUefAfterEmpty.UefAeColor', 'ueGreen (1)');
    Expect('LUefAfterEmpty.UefAeCount', '30');
    Expect('LUefManaged.UefMgColor', 'ueBlue (2)');
    Expect('LUefManaged.UefMgCount', '34');
    Expect('LUefBare.UefBareColor', 'ueBlue (2)');
    Expect('LUefBare.UefBareCount', '31');
    Expect('LUefBare.UefBareHead.N', '32');
    Expect('LUefBare.UefBareHead.C', 'ueGreen (1)');
    Expect('LUefAfterBare.UefAbCount', '33');
    Expect('LUefBareClass.FUefBareKind', 'uefkTwo (2)');
    Expect('LUefBareClass.FUefBareCount', '35');
  finally
    Debugger.Free;
  end;
  Assert.AreEqual('', Failures, 'fields that do not show their value:' + Failures);
end;

procedure TRsmUnitEnumTests.TestRecordFieldTables32;
begin
  DoTestRecordFieldTables(False);
end;

procedure TRsmUnitEnumTests.TestRecordFieldTablesLive32;
begin
  DoTestRecordFieldTablesLive(False);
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

procedure TRsmUnitEnumTests.TestEnumFieldsOfOddStructsResolve64;
begin
  DoTestEnumFieldsOfOddStructsResolve(True);
end;

procedure TRsmUnitEnumTests.TestEnumFieldsOfOddStructsLive64;
begin
  DoTestEnumFieldsOfOddStructsLive(True);
end;

procedure TRsmUnitEnumTests.TestFieldRecordItems64;
begin
  DoTestFieldRecordItems(True);
end;

procedure TRsmUnitEnumTests.TestFieldStructTypes64;
begin
  DoTestFieldStructTypes(True);
end;

procedure TRsmUnitEnumTests.TestFieldItemsLive64;
begin
  DoTestFieldItemsLive(True);
end;

procedure TRsmUnitEnumTests.TestBracketedClosureNames64;
begin
  DoTestBracketedClosureNames(True);
end;

procedure TRsmUnitEnumTests.TestMemberTypingCoverage64;
begin
  DoTestMemberTypingCoverage(True);
end;

procedure TRsmUnitEnumTests.TestRecordFieldTables64;
begin
  DoTestRecordFieldTables(True);
end;

procedure TRsmUnitEnumTests.TestRecordFieldTablesLive64;
begin
  DoTestRecordFieldTablesLive(True);
end;

procedure TRsmUnitEnumTests.TestEnumVariablesLive64;
begin
  DoTestEnumVariablesLive(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmUnitEnumTests);

end.
