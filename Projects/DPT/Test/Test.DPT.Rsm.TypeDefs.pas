// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.TypeDefs;

// Pins for the type definitions of a unit (DPT.Rsm.Format.md, type
// definitions of a unit), the pointer type first: a pointer type names
// the type it points to by number, and that number decides which record a
// pointer variable or a pointer field leads to -- not the name of the
// pointer type. The further tests pin what the definitions say and where
// they stand: one definition per type the unit declares, in the order of
// the type numbers, every reference a type number of the unit.
//
// The fixtures DebugTarget.TypeDefs.pas and DebugTarget.TypeDefs.Other.pas
// declare pointer types whose name suggests another record, none at all,
// or a record of another unit, and three records with fields of the same
// names at different offsets. Breakpoint lines are looked up through the
// "// TD-BP: <name>" marker comments; the expected values follow from the
// arguments TypeDefsProbe passes (the *Seed constants below).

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
  DPT.Rsm.TypeDefs,
  DPT.Rsm.UnitTypes;

type

  /// <summary>
  ///   Result of AuditTypeDefinitions: how far the type definitions of a
  ///   symbol file are found, and what the pointer types among them say.
  /// </summary>
  TTypeDefAudit = record
    /// Units whose type imports were read to the end, and those of them
    /// whose run of definitions was found.
    UnitsComplete    : Integer;
    UnitsWithRun     : Integer;
    /// The first units without a run, each with the number of types it
    /// registers by name under a number of its own; and how many of the
    /// units without a run register such a type at all. A unit that
    /// declares no type has no definitions to find.
    MissingUnits     : String;
    MissingWithTypes : Integer;
    /// Definitions of all runs, and those that cannot be read again from
    /// their stored position.
    Definitions      : Int64;
    Unreadable       : Int64;
    /// Per definition tag ($40 + index) the number of definitions.
    TagCounts        : array[0..31] of Integer;
    /// Types a unit registers by name whose number lies behind the unit's
    /// last definition, and the first few of them.
    NamedBehindRun   : Integer;
    FirstBehindRun   : String;
    /// Pointer types with a name: all, and those whose definition leads to
    /// a discovered record.
    NamedPointers    : Integer;
    PointToRecord    : Integer;
    /// What the naming rule "PX points to the record TX" would have said
    /// for those with a record: the same record, another one, or nothing.
    RuleAgrees       : Integer;
    RuleDiffers      : Integer;
    RuleSilent       : Integer;
    FirstRuleDiffers : String;
    /// Pointer types named PX that lead to no record although a record TX
    /// exists: the rule would have bound them.
    RuleOverreaches  : Integer;
    FirstOverreach   : String;
    /// Set types: all; those that name no element type, and how many of
    /// them are not 32 bytes from the first one on and without a symbol;
    /// and those whose element type was followed to an ordinal
    /// definition. Of these: the ones with a symbol of their own
    /// (declared under a name), and how many of them do not have exactly
    /// the bytes from that of the lowest to that of the highest value of
    /// their element type, filled up to a size the processor has a
    /// register for (three bytes are stored in four, and in a 64-bit
    /// program five to seven in eight); the ones with fewer bytes than
    /// their element type spans -- a set constant has a type of its own
    /// with only the bytes its elements need (Test.DPT.Sets) --; the
    /// ones of three bytes, which a set with a symbol never is; and the
    /// ones with a byte outside those of their element type that filling
    /// up does not explain.
    Sets             : Integer;
    SetsNoElement    : Integer;
    SetsNoElementOdd : Integer;
    SetsFollowed     : Integer;
    SetsNamed        : Integer;
    SetsNamedOffRule : Integer;
    SetsShort        : Integer;
    SetsOfThreeBytes : Integer;
    SetsOutside      : Integer;
    FirstSetOffRule  : String;
    function Summary: String;
  end;

function AuditTypeDefinitions(AReader: TRsmReader): TTypeDefAudit;
function EncodeTypeIndex(ANumber: UInt32): UInt32;

type

  [TestFixture]
  TRsmTypeDefsTests = class
  private
    FMismatches: TStringList;
    FReader    : TRsmReader;
    FUnitIdx   : Integer;
    function  DefOf(const AName: String; out ADef: TRsmTypeDef; out ANumber: UInt32): Boolean;
    procedure ExpectDef(const AName: String; ATag: Byte; ASize: UInt64);
    function  ImportCount: UInt32;
    function  ImportName(ANumber: UInt32): String;
    procedure LoadFixtureUnit(AUse64Bit: Boolean; const AUnitName: String);
    function  NumberOf(const AName: String): UInt32;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
    function  ResolveExePath(AUse64Bit: Boolean): String;
    function  StartSession(AUse64Bit, AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    function  TryEvaluate(ADebugger: TDebugger; const AName: String): String;
    procedure WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
    procedure DoTestPointerTypeTargets(AUse64Bit: Boolean);
    procedure DoTestPointerFieldTargets(AUse64Bit: Boolean);
    procedure DoTestPointerVariablesLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestPointerFieldsLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestDefinitionRunOfEveryUnit(AUse64Bit: Boolean);
    procedure DoTestDefinitionsFollowTypeNumbers(AUse64Bit: Boolean);
    procedure DoTestPointerDefinitionNamesTarget(AUse64Bit: Boolean);
    procedure DoTestDefinitionOwners(AUse64Bit: Boolean);
    procedure DoTestOrdinalDefinitions(AUse64Bit: Boolean);
    procedure DoTestCompositeDefinitions(AUse64Bit: Boolean);
    procedure DoTestRunEndsAtCodeBlock(AUse64Bit: Boolean);
    procedure DoTestMemberForms(AUse64Bit: Boolean);
    procedure DoTestAttributesInLargeNumbers(AUse64Bit: Boolean);
    procedure DoTestUnitWithLongFileName(AUse64Bit: Boolean);
    procedure DoTestEnumSubranges(AUse64Bit: Boolean);
    procedure DoTestEnumSubrangesLive(AUse64Bit: Boolean);
    procedure ExpectRunLeadsToCodeBlock;
    procedure DoTestSystemIntrinsicDefinitions(AUse64Bit: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestPointerTypeTargets32;
    [Test]
    procedure TestPointerFieldTargets32;
    [Test]
    procedure TestPointerVariablesLive32;
    [Test]
    procedure TestPointerVariablesLiveRsmOnly32;
    [Test]
    procedure TestPointerFieldsLive32;
    [Test]
    procedure TestPointerFieldsLiveRsmOnly32;
    [Test]
    procedure TestDefinitionRunOfEveryUnit32;
    [Test]
    procedure TestDefinitionsFollowTypeNumbers32;
    [Test]
    procedure TestPointerDefinitionNamesTarget32;
    [Test]
    procedure TestDefinitionOwners32;
    [Test]
    procedure TestOrdinalDefinitions32;
    [Test]
    procedure TestCompositeDefinitions32;
    [Test]
    procedure TestRunEndsAtCodeBlock32;
    [Test]
    procedure TestMemberForms32;
    [Test]
    procedure TestAttributesInLargeNumbers32;
    [Test]
    procedure TestSystemIntrinsicDefinitions32;
    [Test]
    procedure TestUnitWithLongFileName32;
    [Test]
    procedure TestEnumSubranges32;
    [Test]
    procedure TestEnumSubrangesLive32;
    {$IFDEF CPUX64}
    [Test]
    procedure TestPointerTypeTargets64;
    [Test]
    procedure TestPointerFieldTargets64;
    [Test]
    procedure TestPointerVariablesLive64;
    [Test]
    procedure TestPointerVariablesLiveRsmOnly64;
    [Test]
    procedure TestPointerFieldsLive64;
    [Test]
    procedure TestPointerFieldsLiveRsmOnly64;
    [Test]
    procedure TestDefinitionRunOfEveryUnit64;
    [Test]
    procedure TestDefinitionsFollowTypeNumbers64;
    [Test]
    procedure TestPointerDefinitionNamesTarget64;
    [Test]
    procedure TestDefinitionOwners64;
    [Test]
    procedure TestOrdinalDefinitions64;
    [Test]
    procedure TestCompositeDefinitions64;
    [Test]
    procedure TestRunEndsAtCodeBlock64;
    [Test]
    procedure TestMemberForms64;
    [Test]
    procedure TestAttributesInLargeNumbers64;
    [Test]
    procedure TestSystemIntrinsicDefinitions64;
    [Test]
    procedure TestUnitWithLongFileName64;
    [Test]
    procedure TestEnumSubranges64;
    [Test]
    procedure TestEnumSubrangesLive64;
    {$ENDIF}
  end;

implementation

const
  FixtureUnitFile  = 'DebugTarget.TypeDefs.pas';
  FixtureOtherFile = 'DebugTarget.TypeDefs.Other.pas';
  FixtureMembersFile = 'DebugTarget.TypeDefs.Members.pas';
  FixtureUnitName  = 'DebugTarget.TypeDefs';
  FixtureOtherName = 'DebugTarget.TypeDefs.Other';
  FixtureMembersName = 'DebugTarget.TypeDefs.Members';
  FixtureAttributesName = 'DebugTarget.Attributes';
  FixtureLongName  = 'DebugTarget.TypeDefs.LongUnitNameBeyondSixtyFourCharactersInTheFileName';
  PauseTimeoutMs   = 10000;
  // The arguments TypeDefsProbe passes.
  OtherSeed  = 30;   // TypeDefsOtherProbe
  InitSeed   = 60;   // TdInit
  LocalsSeed = 4;    // TdLocals; TTdHost.Create gets LocalsSeed + 1

/// <summary>
///   TdX of GTdoPoints[AIndex]; TdY is one more.
/// </summary>
function PointX(AIndex: Integer): Integer;
begin
  Result := OtherSeed + 10 * AIndex + 1;
end;

/// <summary>
///   TdTag of GTdPairs[AIndex]; TdX is one more, TdY two.
/// </summary>
function PairTag(AIndex: Integer): Integer;
begin
  Result := InitSeed + 100 + 10 * AIndex;
end;

/// <summary>
///   TdValue of GTdNodes[AIndex].
/// </summary>
function NodeValue(AIndex: Integer): Integer;
begin
  Result := InitSeed + 200 + AIndex;
end;

/// <summary>
///   The bytes a record carries for the type number ANumber: the prefix
///   varint, least significant byte first (DPT.Rsm.Format.md, prefix
///   varint).
/// </summary>
function EncodeTypeIndex(ANumber: UInt32): UInt32;
begin
  if ANumber < (1 shl 7) then
    Result := ANumber shl 1
  else if ANumber < (1 shl 14) then
    Result := (ANumber shl 2) or $01
  else if ANumber < (1 shl 21) then
    Result := (ANumber shl 3) or $03
  else
    Result := (ANumber shl 4) or $07;
end;

{ TTypeDefAudit }

function TTypeDefAudit.Summary: String;
var
  Tags: String;
begin
  Tags := '';
  for var I: Integer := Low(TagCounts) to High(TagCounts) do
    if TagCounts[I] > 0 then
      Tags := Tags + Format(' %.2x:%d', [$40 + I, TagCounts[I]]);
  Result := Format('type definitions: runs found for %d of %d units, %d definitions (%d unreadable), ' +
    '%d named types behind their run; by tag%s; pointer types with a name: %d, to a record: %d ' +
    '(naming rule: same record %d, another %d, none %d), %d named after a record they do not point to; ' +
    'sets: %d, %d without an element type, element type followed for %d: %d with a symbol (%d of them not ' +
    'from the byte of the lowest to ' +
    'that of the highest element), %d with fewer bytes than their element type spans, %d of three bytes, ' +
    '%d with a byte outside',
    [UnitsWithRun, UnitsComplete, Definitions, Unreadable, NamedBehindRun, Tags, NamedPointers, PointToRecord,
     RuleAgrees, RuleDiffers, RuleSilent, RuleOverreaches, Sets, SetsNoElement, SetsFollowed, SetsNamed,
     SetsNamedOffRule,
     SetsShort, SetsOfThreeBytes, SetsOutside]);
end;

/// <summary>
///   Counts, over a whole symbol file, the units whose run of type
///   definitions was found and what the definitions hold, and compares the
///   record each named pointer type leads to (its definition names the
///   target) with what the name of the pointer type alone would suggest.
///   Of every set type it checks the bytes the definition gives it
///   against the value range of its element type.
/// </summary>
function AuditTypeDefinitions(AReader: TRsmReader): TTypeDefAudit;
var
  Def     : TRsmTypeDef;
  Desc    : TRsmTypeDescription;
  Element : TRsmTypeDef;
  ElemUnit: Integer;
  Entry   : TRsmUnitTypeEntry;
  First   : Integer;
  FirstNo : UInt32;
  HighByte: Int64;
  Is64Bit : Boolean;
  Last    : Integer;
  LowByte : Int64;
  Missing : Integer;
  Name    : String;
  OffRule : Boolean;
  OwnTypes: Integer;
  Padded  : Int64;
  RuleIdx : Integer;
  Scanner : TRsmScanner;
  SrcFiles: IList<TRsmSourceFile>;
  Types   : TRsmUnitTypes;
begin
  Result := Default(TTypeDefAudit);
  Scanner := AReader.Scanner;
  SrcFiles := Scanner.SourceFiles;
  Types := Scanner.UnitTypes;
  Is64Bit := Scanner.Is64Bit;
  Missing := 0;
  for var U: Integer := 0 to SrcFiles.Count - 1 do
  begin
    if not SrcFiles[U].TypeImportsComplete then Continue;
    Inc(Result.UnitsComplete);
    if Types.TypeDefCount(U) = 0 then
    begin
      Inc(Missing);
      OwnTypes := 0;
      if Types.TypeRange(U, First, Last) then
        for var E: Integer := First to Last - 1 do
        begin
          Entry := Types.TypeAt(E);
          if (Entry.Flags = 0) and (Entry.Number > UInt32(Length(SrcFiles[U].TypeImportOffsets))) and
             not Types.IsInternalName(Entry.RecordPos) then
            Inc(OwnTypes);
        end;
      if OwnTypes > 0 then
        Inc(Result.MissingWithTypes);
      if Missing <= 12 then
        Result.MissingUnits := Result.MissingUnits + Format(' %s (%d types)', [SrcFiles[U].UnitName, OwnTypes]);
      Continue;
    end;
    Inc(Result.UnitsWithRun);
    FirstNo := Types.TypeDefFirstNumber(U);
    Inc(Result.Definitions, Types.TypeDefCount(U));
    for var N: Integer := 0 to Types.TypeDefCount(U) - 1 do
      if Scanner.ReadTypeDef(U, FirstNo + UInt32(N), Def) and (Def.Tag >= $40) and (Def.Tag < $60) then
      begin
        Inc(Result.TagCounts[Def.Tag - $40]);
        if Def.Tag <> TRsmTypeDefTag.SET_TYPE then Continue;
        Inc(Result.Sets);
        if Def.RefNumber = 0 then
        begin
          Inc(Result.SetsNoElement);
          if (Def.Size <> 32) or (Def.FirstByte <> 0) or (Def.Symbol <> 0) then
            Inc(Result.SetsNoElementOdd);
          Continue;
        end;
        if not AReader.TryGetTypeDef(U, EncodeTypeIndex(Def.RefNumber), ElemUnit, Element) or
           not (Element.IsOrdinalRange or (Element.Tag = TRsmTypeDefTag.ENUMERATION)) then Continue;
        Inc(Result.SetsFollowed);
        // The bytes the values of the element type span, counted from the
        // value 0; the set's own are FirstByte .. FirstByte + Size - 1.
        LowByte := Element.MinValue div 8;
        HighByte := Element.MaxValue div 8;
        // A set filled up to four or eight bytes reaches further than its
        // elements: by one byte, or by up to three.
        OffRule := (Def.FirstByte < LowByte) or
          ((Def.FirstByte + Int64(Def.Size) - 1 > HighByte) and
           not ((Def.Size = 4) and (Def.FirstByte + 2 <= HighByte)) and
           not (Is64Bit and (Def.Size = 8) and (Def.FirstByte + 4 <= HighByte)));
        if OffRule then
          Inc(Result.SetsOutside);
        if Int64(Def.Size) < HighByte - LowByte + 1 then
          Inc(Result.SetsShort);
        if Def.Size = 3 then
          Inc(Result.SetsOfThreeBytes);
        if Def.Symbol <> 0 then
        begin
          Inc(Result.SetsNamed);
          Padded := HighByte - LowByte + 1;
          if Padded = 3 then
            Padded := 4
          else if Is64Bit and (Padded >= 5) and (Padded <= 7) then
            Padded := 8;
          if (Def.FirstByte <> LowByte) or (Int64(Def.Size) <> Padded) then
            OffRule := True;
          if OffRule then
            Inc(Result.SetsNamedOffRule);
        end;
        if OffRule and (Length(Result.FirstSetOffRule) < 1500) then
          Result.FirstSetOffRule := Result.FirstSetOffRule + Format(' %s number %u (%d bytes from byte %d, ' +
            'elements %d..%d of the tag $%.2x, symbol %u);', [SrcFiles[U].UnitName, FirstNo + UInt32(N), Def.Size,
            Def.FirstByte, Element.MinValue, Element.MaxValue, Element.Tag, Def.Symbol]);
      end
      else
        Inc(Result.Unreadable);
    if not Types.TypeRange(U, First, Last) then Continue;
    for var E: Integer := First to Last - 1 do
    begin
      Entry := Types.TypeAt(E);
      if (Entry.Flags <> 0) or (Entry.Number < FirstNo) or Types.IsInternalName(Entry.RecordPos) then Continue;
      Name := Types.NameAt(Entry.RecordPos);
      if Entry.Number >= FirstNo + UInt32(Types.TypeDefCount(U)) then
      begin
        Inc(Result.NamedBehindRun);
        if Result.NamedBehindRun <= 5 then
          Result.FirstBehindRun := Result.FirstBehindRun + Format(' %s.%s (number %u, %d definitions from %u);',
            [SrcFiles[U].UnitName, Name, Entry.Number, Types.TypeDefCount(U), FirstNo]);
        Continue;
      end;
      if Scanner.TypeDefTagOf(U, Entry.Number) <> TRsmTypeDefTag.POINTER then Continue;
      Inc(Result.NamedPointers);
      Desc := AReader.DescribeUnitType(U, EncodeTypeIndex(Entry.Number));
      // What the name alone would say: PX points to the record TX.
      RuleIdx := -1;
      if (Length(Name) >= 2) and (Name[1] = 'P') and CharInSet(Name[2], ['A'..'Z']) then
      begin
        RuleIdx := AReader.FindClassByName('T' + Name.Substring(1));
        if (RuleIdx >= 0) and (AReader.Classes[RuleIdx].Kind <> skRecord) then
          RuleIdx := -1;
      end;
      if Desc.PointerTargetIdx >= 0 then
      begin
        Inc(Result.PointToRecord);
        if RuleIdx = Desc.PointerTargetIdx then
          Inc(Result.RuleAgrees)
        else if RuleIdx >= 0 then
        begin
          Inc(Result.RuleDiffers);
          if Result.FirstRuleDiffers = '' then
            Result.FirstRuleDiffers := Format('%s.%s points to %s, not %s',
              [SrcFiles[U].UnitName, Name, AReader.Classes[Desc.PointerTargetIdx].Name,
               AReader.Classes[RuleIdx].Name]);
        end
        else
          Inc(Result.RuleSilent);
      end
      else if RuleIdx >= 0 then
      begin
        Inc(Result.RuleOverreaches);
        if Result.FirstOverreach = '' then
          Result.FirstOverreach := Format('%s.%s does not point to %s',
            [SrcFiles[U].UnitName, Name, AReader.Classes[RuleIdx].Name]);
      end;
    end;
  end;
end;

{ TRsmTypeDefsTests }

procedure TRsmTypeDefsTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TRsmTypeDefsTests.TearDown;
begin
  FreeAndNil(FReader);
  FreeAndNil(FMismatches);
end;

/// <summary>
///   Loads the fixture's .rsm into FReader and makes AUnitName the unit
///   the helpers below look types up in.
/// </summary>
procedure TRsmTypeDefsTests.LoadFixtureUnit(AUse64Bit: Boolean; const AUnitName: String);
begin
  FreeAndNil(FReader);
  FReader := TRsmReader.Create;
  FReader.LoadFromFile(ResolveExePath(AUse64Bit));
  FUnitIdx := FReader.Scanner.FindSourceFileByUnitName(AUnitName);
  Assert.IsTrue(FUnitIdx >= 0, 'Unit ' + AUnitName + ' not in the reader');
  Assert.IsTrue(FReader.Scanner.SourceFiles[FUnitIdx].TypeImportsComplete,
    'The type imports of ' + AUnitName + ' were not read to the end');
end;

/// <summary>
///   Number of types the fixture unit imports; its own types count on
///   from there.
/// </summary>
function TRsmTypeDefsTests.ImportCount: UInt32;
begin
  Result := UInt32(Length(FReader.Scanner.SourceFiles[FUnitIdx].TypeImportOffsets));
end;

/// <summary>
///   The name under which the fixture unit imports the type ANumber;
///   a text in brackets when the number is none of its imports.
/// </summary>
function TRsmTypeDefsTests.ImportName(ANumber: UInt32): String;
begin
  if (ANumber = 0) or (ANumber > ImportCount) then
    Exit(Format('(no import: %d)', [ANumber]));
  Result := FReader.Scanner.TypeImportName(
    FReader.Scanner.SourceFiles[FUnitIdx].TypeImportOffsets[Integer(ANumber) - 1]);
end;

/// <summary>
///   The type number the fixture unit gives the type it declares as
///   AName; 0, with a mismatch noted, when it declares none.
/// </summary>
function TRsmTypeDefsTests.NumberOf(const AName: String): UInt32;
var
  Entry: TRsmUnitTypeEntry;
begin
  Result := 0;
  if FReader.Scanner.UnitTypes.FindTypeByName(FUnitIdx, AName, Entry) then
    Result := Entry.Number
  else
    FMismatches.Add(AName + ': the unit declares no such type');
end;

/// <summary>
///   The definition of the type the fixture unit declares as AName, found
///   through nothing but the type's number. False, with a mismatch noted,
///   when the type has none.
/// </summary>
function TRsmTypeDefsTests.DefOf(const AName: String; out ADef: TRsmTypeDef; out ANumber: UInt32): Boolean;
begin
  ADef := Default(TRsmTypeDef);
  ANumber := NumberOf(AName);
  if ANumber = 0 then Exit(False);
  Result := FReader.Scanner.ReadTypeDef(FUnitIdx, ANumber, ADef);
  if not Result then
    FMismatches.Add(Format('%s: no definition for type number %d', [AName, ANumber]));
end;

/// <summary>
///   Notes a mismatch unless the definition of AName has the tag ATag and
///   says that a value of the type takes ASize bytes.
/// </summary>
procedure TRsmTypeDefsTests.ExpectDef(const AName: String; ATag: Byte; ASize: UInt64);
var
  Def   : TRsmTypeDef;
  Number: UInt32;
begin
  if not DefOf(AName, Def, Number) then Exit;
  if Def.Tag <> ATag then
    FMismatches.Add(Format('%s: tag $%.2x, expected $%.2x', [AName, Def.Tag, ATag]));
  if Def.Size <> ASize then
    FMismatches.Add(Format('%s: size %d, expected %d', [AName, Def.Size, ASize]));
end;

function TRsmTypeDefsTests.ResolveExePath(AUse64Bit: Boolean): String;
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
///   "// TD-BP: AMarker" comment, and the fixture unit it stands in.
/// </summary>
function TRsmTypeDefsTests.MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
const
  Files: array[0..2] of String = (FixtureUnitFile, FixtureOtherFile, FixtureMembersFile);
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  AUnitFile := '';
  Suffix := '// TD-BP: ' + AMarker;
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
///   debugger. The fixture carries TD32 information, which the evaluator
///   prefers for a name behind a local; AUseTd32 False switches that off,
///   so that the name resolves through the .rsm alone, as it does for an
///   executable built without TD32.
/// </summary>
function TRsmTypeDefsTests.StartSession(AUse64Bit, AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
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
procedure TRsmTypeDefsTests.WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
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
function TRsmTypeDefsTests.TryEvaluate(ADebugger: TDebugger; const AName: String): String;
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
procedure TRsmTypeDefsTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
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
procedure TRsmTypeDefsTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   The record a variable of a pointer type leads to
///   (TRsmReader.DescribeUnitType) is the one the definition of the
///   pointer type names: for a pointer type named after another record,
///   named after no record, pointing to a record of another unit, sharing
///   its name with a pointer type of another unit, declared in front of
///   its record or having no name at all. A pointer to an Integer and a
///   pointer to a pointer lead to no record, whatever they are called.
/// </summary>
procedure TRsmTypeDefsTests.DoTestPointerTypeTargets(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  function Describe(const AProc, AVariable: String; out ADesc: TRsmTypeDescription): Boolean;
  var
    Candidates: TArray<String>;
    Proc      : TRsmProc;
    ProcIdx   : Integer;
    Variable  : TRsmUnitVariable;
  begin
    ADesc := Default(TRsmTypeDescription);
    if AProc = '' then
    begin
      Result := Reader.FindUnitVariable(AVariable, -1, Variable, Candidates) = uvmFound;
      if Result then
        ADesc := Reader.DescribeUnitType(Variable.SourceFileIdx, Variable.TypeIdx)
      else
        FMismatches.Add(AVariable + ': unit-level variable not found');
      Exit;
    end;
    ProcIdx := Reader.FindProcByName(AProc);
    Assert.IsTrue(ProcIdx >= 0, 'Routine ' + AProc + ' not in the reader');
    Proc := Reader.Procs[ProcIdx];
    for var I: Integer := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[I].Name, AVariable) then
      begin
        ADesc := Reader.DescribeUnitType(Proc.SourceFileIdx, Proc.Locals[I].TypeIdx);
        Exit(True);
      end;
    FMismatches.Add(AProc + ' has no local ' + AVariable);
    Result := False;
  end;

  // ATypeName '*' leaves the name of the pointer type open.
  procedure ExpectPointerTo(const AProc, AVariable, ATypeName, ATarget: String);
  var
    Desc  : TRsmTypeDescription;
    Target: String;
    Where : String;
  begin
    Where := (AProc + ' ' + AVariable).Trim;
    if not Describe(AProc, AVariable, Desc) then Exit;
    if not Desc.Located then
      FMismatches.Add(Where + ': declaration not located');
    if (ATypeName <> '*') and (Desc.TypeName <> ATypeName) then
      FMismatches.Add(Format('%s: type name "%s", expected "%s"', [Where, Desc.TypeName, ATypeName]));
    if Desc.StructIdx >= 0 then
      FMismatches.Add(Where + ': a pointer type is no struct, got ' + Reader.Classes[Desc.StructIdx].Name);
    if Desc.PointerTargetIdx >= 0 then
      Target := Reader.Classes[Desc.PointerTargetIdx].Name
    else
      Target := '(none)';
    if Target <> ATarget then
      FMismatches.Add(Format('%s: points to %s, expected %s', [Where, Target, ATarget]));
  end;

  procedure ExpectNoTarget(const AProc, AVariable, ATypeName: String);
  var
    Desc : TRsmTypeDescription;
    Where: String;
  begin
    Where := (AProc + ' ' + AVariable).Trim;
    if not Describe(AProc, AVariable, Desc) then Exit;
    if not Desc.Located then
      FMismatches.Add(Where + ': declaration not located');
    if Desc.TypeName <> ATypeName then
      FMismatches.Add(Format('%s: type name "%s", expected "%s"', [Where, Desc.TypeName, ATypeName]));
    if Desc.StructIdx >= 0 then
      FMismatches.Add(Where + ': must be no struct, got ' + Reader.Classes[Desc.StructIdx].Name);
    if Desc.PointerTargetIdx >= 0 then
      FMismatches.Add(Where + ': must point to no record, got ' + Reader.Classes[Desc.PointerTargetIdx].Name);
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    // Named after TTdoTrap, pointing to TTdoPoint.
    ExpectPointerTo('TdLocals', 'LTdTrap', 'PTdoTrap', 'TTdoPoint');
    ExpectPointerTo('TdoLocals', 'LTdoTrap', 'PTdoTrap', 'TTdoPoint');
    ExpectPointerTo('', 'GTdTrap', 'PTdoTrap', 'TTdoPoint');
    // Named after no record.
    ExpectPointerTo('TdLocals', 'LTdRef', 'TTdoRef', 'TTdoPoint');
    ExpectPointerTo('', 'GTdRef', 'TTdoRef', 'TTdoPoint');
    // The record is declared by another unit than the pointer type.
    ExpectPointerTo('TdLocals', 'LTdFar', '*', 'TTdoPoint');
    ExpectPointerTo('TdLocals', 'LTdFarAl', '*', 'TTdoPoint');
    ExpectPointerTo('TdLocals', 'LTdVia', 'PTdVia', 'TTdoPoint');
    // One name, two pointer types.
    ExpectPointerTo('TdLocals', 'LTdShared', 'PTdShared', 'TTdPair');
    ExpectPointerTo('TdLocals', 'LTdOther', 'PTdShared', 'TTdoPoint');
    ExpectPointerTo('TdoLocals', 'LTdoShared', 'PTdShared', 'TTdoPoint');
    // Declared in front of its record, and without a name.
    ExpectPointerTo('TdLocals', 'LTdNode', 'PTdNode', 'TTdNode');
    ExpectPointerTo('TdLocals', 'LTdAnon', '', 'TTdPair');
    // Guards: a pointer to something that is no record has no target, a
    // record named like the pointer type notwithstanding.
    ExpectNoTarget('TdLocals', 'LTdInt', 'PTdInt');
    ExpectNoTarget('TdLocals', 'LTdNested', 'PPTdShared');
    ExpectNoMismatch('pointer types');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   The record a field of a pointer type leads to
///   (TRsmClassMember.PointerTargetTypeIdx) is the one the definition of
///   the pointer type names, for the same pointer types as above; the
///   name of the field plays no part (TdLink has no F prefix, FTdTrap is
///   named like a field of a PTdTrap).
/// </summary>
procedure TRsmTypeDefsTests.DoTestPointerFieldTargets(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  procedure ExpectFieldTarget(const AStruct, AField, ATarget: String);
  var
    Member   : TRsmClassMember;
    Target   : String;
    TargetIdx: Integer;
  begin
    if not Reader.FindClassMember(AStruct, AField, Member) then
    begin
      FMismatches.Add(AStruct + '.' + AField + ': field not found');
      Exit;
    end;
    Target := '(none)';
    if Member.PointerTargetTypeIdx <> 0 then
    begin
      TargetIdx := Reader.FindStructByTypeIdx(Member.PointerTargetTypeIdx);
      if TargetIdx >= 0 then
        Target := Reader.Classes[TargetIdx].Name
      else
        Target := '(unknown struct)';
    end;
    if Target <> ATarget then
      FMismatches.Add(Format('%s.%s: points to %s, expected %s', [AStruct, AField, Target, ATarget]));
    if Member.TypeIdx <> 0 then
      FMismatches.Add(Format('%s.%s: a pointer field is no inline struct', [AStruct, AField]));
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ExpectFieldTarget('TTdHost', 'FTdTrap', 'TTdoPoint');
    ExpectFieldTarget('TTdHost', 'FTdRef', 'TTdoPoint');
    ExpectFieldTarget('TTdHost', 'TdLink', 'TTdoPoint');
    ExpectFieldTarget('TTdHost', 'FTdShared', 'TTdPair');
    ExpectFieldTarget('TTdHost', 'FTdOther', 'TTdoPoint');
    ExpectFieldTarget('TTdHost', 'FTdAnon', 'TTdPair');
    ExpectFieldTarget('TTdNode', 'TdNext', 'TTdNode');
    // Guard: a field of a built-in type points to nothing.
    ExpectFieldTarget('TTdHost', 'FTdCount', '(none)');
    ExpectFieldTarget('TTdNode', 'TdValue', '(none)');
    ExpectNoMismatch('pointer fields');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   evaluate reads a field behind a pointer variable with the layout of
///   the record the pointer type points to. TdX and TdY sit at other
///   offsets in each of the three records, and every pointer leads into
///   an array of known values, so the layout of a wrong record yields
///   another value. With and without the TD32 information of the fixture.
/// </summary>
procedure TRsmTypeDefsTests.DoTestPointerVariablesLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['other-locals', 'locals']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'other-locals');
    Expect(Debugger, 'LTdoShared.TdX', IntToStr(PointX(1)));
    Expect(Debugger, 'LTdoShared.TdY', IntToStr(PointX(1) + 1));
    Expect(Debugger, 'LTdoTrap.TdX', IntToStr(PointX(0)));
    Expect(Debugger, 'LTdoTrap.TdY', IntToStr(PointX(0) + 1));
    ExpectNoMismatch('other-locals');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'locals');
    Expect(Debugger, 'LTdTrap.TdX', IntToStr(PointX(0)));
    Expect(Debugger, 'LTdTrap.TdY', IntToStr(PointX(0) + 1));
    Expect(Debugger, 'LTdRef.TdX', IntToStr(PointX(3)));
    Expect(Debugger, 'LTdRef.TdY', IntToStr(PointX(3) + 1));
    Expect(Debugger, 'LTdFar.TdX', IntToStr(PointX(0)));
    Expect(Debugger, 'LTdFar.TdY', IntToStr(PointX(0) + 1));
    Expect(Debugger, 'LTdFarAl.TdX', IntToStr(PointX(1)));
    Expect(Debugger, 'LTdFarAl.TdY', IntToStr(PointX(1) + 1));
    Expect(Debugger, 'LTdVia.TdX', IntToStr(PointX(2)));
    Expect(Debugger, 'LTdVia.TdY', IntToStr(PointX(2) + 1));
    Expect(Debugger, 'LTdOther.TdX', IntToStr(PointX(2)));
    Expect(Debugger, 'LTdOther.TdY', IntToStr(PointX(2) + 1));
    Expect(Debugger, 'LTdShared.TdTag', IntToStr(PairTag(0)));
    Expect(Debugger, 'LTdShared.TdX', IntToStr(PairTag(0) + 1));
    Expect(Debugger, 'LTdShared.TdY', IntToStr(PairTag(0) + 2));
    Expect(Debugger, 'LTdAnon.TdX', IntToStr(PairTag(1) + 1));
    Expect(Debugger, 'LTdAnon.TdY', IntToStr(PairTag(1) + 2));
    Expect(Debugger, 'LTdNode.TdValue', IntToStr(NodeValue(0)));
    Expect(Debugger, 'LTdNode.TdNext.TdValue', IntToStr(NodeValue(1)));
    Expect(Debugger, 'LTdNode.TdNext.TdNext.TdValue', IntToStr(NodeValue(2)));
    // Unit-level variables of a pointer type.
    Expect(Debugger, 'GTdRef.TdX', IntToStr(PointX(1)));
    Expect(Debugger, 'GTdRef.TdY', IntToStr(PointX(1) + 1));
    Expect(Debugger, 'GTdTrap.TdX', IntToStr(PointX(2)));
    Expect(Debugger, 'GTdTrap.TdY', IntToStr(PointX(2) + 1));
    ExpectNoMismatch('locals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The same for a field of a pointer type, behind a local object and
///   behind Self, with and without the TD32 information of the fixture.
/// </summary>
procedure TRsmTypeDefsTests.DoTestPointerFieldsLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;

  procedure ExpectFields(const AHost: String);
  begin
    Expect(Debugger, AHost + '.FTdCount', IntToStr(LocalsSeed + 1));
    Expect(Debugger, AHost + '.FTdTrap.TdX', IntToStr(PointX(1)));
    Expect(Debugger, AHost + '.FTdTrap.TdY', IntToStr(PointX(1) + 1));
    Expect(Debugger, AHost + '.FTdRef.TdX', IntToStr(PointX(2)));
    Expect(Debugger, AHost + '.FTdRef.TdY', IntToStr(PointX(2) + 1));
    Expect(Debugger, AHost + '.TdLink.TdX', IntToStr(PointX(0)));
    Expect(Debugger, AHost + '.TdLink.TdY', IntToStr(PointX(0) + 1));
    Expect(Debugger, AHost + '.FTdOther.TdX', IntToStr(PointX(3)));
    Expect(Debugger, AHost + '.FTdOther.TdY', IntToStr(PointX(3) + 1));
    Expect(Debugger, AHost + '.FTdShared.TdTag', IntToStr(PairTag(0)));
    Expect(Debugger, AHost + '.FTdShared.TdX', IntToStr(PairTag(0) + 1));
    Expect(Debugger, AHost + '.FTdShared.TdY', IntToStr(PairTag(0) + 2));
    Expect(Debugger, AHost + '.FTdAnon.TdX', IntToStr(PairTag(1) + 1));
    Expect(Debugger, AHost + '.FTdAnon.TdY', IntToStr(PairTag(1) + 2));
  end;

begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['locals', 'host']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'locals');
    ExpectFields('LTdHost');
    ExpectNoMismatch('locals');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'host');
    ExpectFields('Self');
    ExpectNoMismatch('host');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Every unit whose type imports were read to the end -- only then is
///   the number of its first own type known -- has its run of definitions
///   found, the fixture units among them, each with as many definitions as
///   it has own type numbers at least.
/// </summary>
procedure TRsmTypeDefsTests.DoTestDefinitionRunOfEveryUnit(AUse64Bit: Boolean);
var
  Complete: Integer;
  Entry   : TRsmUnitTypeEntry;
  First   : Integer;
  Last    : Integer;
  Missing : String;
  Scanner : TRsmTypeDefScanner;
  SrcFiles: IList<TRsmSourceFile>;
  Types   : TRsmUnitTypes;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  Scanner := FReader.Scanner.TypeDefScanner;
  SrcFiles := FReader.Scanner.SourceFiles;
  Types := FReader.Scanner.UnitTypes;
  Complete := 0;
  Missing := '';
  for var I: Integer := 0 to SrcFiles.Count - 1 do
  begin
    if not SrcFiles[I].TypeImportsComplete then Continue;
    Inc(Complete);
    if Types.TypeDefCount(I) = 0 then
    begin
      Missing := Missing + ' ' + SrcFiles[I].UnitName;
      Continue;
    end;
    if Types.TypeDefFirstNumber(I) <> UInt32(Length(SrcFiles[I].TypeImportOffsets)) + 1 then
      FMismatches.Add(SrcFiles[I].UnitName + ': the first definition is not the type behind the imports');
    // No type the unit registers by name carries a number behind its last
    // definition. (An entry with flags stands inside another type; a name
    // that starts with a colon was made up by the compiler.)
    if Types.TypeRange(I, First, Last) then
      for var E: Integer := First to Last - 1 do
      begin
        Entry := Types.TypeAt(E);
        if (Entry.Flags = 0) and (not Types.IsInternalName(Entry.RecordPos)) and
           (Entry.Number >= Types.TypeDefFirstNumber(I) + UInt32(Types.TypeDefCount(I))) then
        begin
          FMismatches.Add(Format('%s: type %s with number %d has no definition (%d definitions from %d)',
            [SrcFiles[I].UnitName, Types.NameAt(Entry.RecordPos), Entry.Number, Types.TypeDefCount(I),
             Types.TypeDefFirstNumber(I)]));
          Break;
        end;
      end;
  end;
  Assert.IsTrue(Complete > 20, 'The fixture is expected to have more than 20 units with complete imports');
  Assert.AreEqual(Complete, Scanner.UnitsTried, 'Units asked for');
  Assert.AreEqual('', Missing.Trim, 'Units without a run of definitions');
  Assert.AreEqual(Scanner.UnitsTried, Scanner.UnitsFound, 'Units with a run of definitions');
  Assert.IsTrue(Types.TypeDefCount(FUnitIdx) > 0, FixtureUnitName + ' has definitions');
  Assert.IsTrue(Types.TypeDefCount(FReader.Scanner.FindSourceFileByUnitName(FixtureOtherName)) > 0,
    FixtureOtherName + ' has definitions');
  ExpectNoMismatch('runs');
end;

/// <summary>
///   A definition carries neither a name nor a number: the n-th definition
///   of a unit is the type with the n-th number behind the unit's imports.
///   Looked up through nothing but the number its registry entry carries,
///   every type of the fixture unit has the definition of its kind -- in
///   particular TTdEnum, which the unit declares behind TTdHost but
///   numbers in front of TTdPair, and PTdNode, declared in front of its
///   record.
/// </summary>
procedure TRsmTypeDefsTests.DoTestDefinitionsFollowTypeNumbers(AUse64Bit: Boolean);
var
  PtrSize: UInt64;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  if AUse64Bit then
    PtrSize := 8
  else
    PtrSize := 4;
  ExpectDef('TTdPair', TRsmTypeDefTag.RECORD_TYPE, 12);
  ExpectDef('PTdShared', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('PTdFar', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('PTdVia', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('TTdInt', TRsmTypeDefTag.RECORD_TYPE, 8);
  ExpectDef('PTdInt', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('PPTdShared', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('PTdNode', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('TTdNode', TRsmTypeDefTag.RECORD_TYPE, 2 * PtrSize);
  ExpectDef('TTdHost', TRsmTypeDefTag.CLASS_TYPE, PtrSize);
  ExpectDef('TTdEnum', TRsmTypeDefTag.ENUMERATION, 1);
  ExpectDef('TTdSub', TRsmTypeDefTag.ENUMERATION, 1);
  ExpectDef('TTdSet', TRsmTypeDefTag.SET_TYPE, 1);
  ExpectDef('TTdRange', TRsmTypeDefTag.INTEGER_RANGE, 1);
  ExpectDef('TTdBig', TRsmTypeDefTag.INT64_RANGE, 8);
  ExpectDef('TTdArr', TRsmTypeDefTag.ARRAY_TYPE, 16);
  ExpectDef('TTdDyn', TRsmTypeDefTag.DYNAMIC_ARRAY, PtrSize);
  ExpectDef('TTdShort', TRsmTypeDefTag.SHORT_STRING, 21);
  ExpectDef('TTdProc', TRsmTypeDefTag.PROCEDURAL, PtrSize);
  ExpectDef('TTdMethod', TRsmTypeDefTag.PROCEDURAL, 2 * PtrSize);
  ExpectDef('TTdFunc', TRsmTypeDefTag.INTERFACE_TYPE, PtrSize);
  ExpectDef('ITdIntf', TRsmTypeDefTag.INTERFACE_TYPE, PtrSize);
  ExpectDef('TTdHostClass', TRsmTypeDefTag.METACLASS, PtrSize);
  // The numbers do not follow the order of the declarations.
  if NumberOf('TTdEnum') >= NumberOf('TTdPair') then
    FMismatches.Add('TTdEnum is expected to be numbered in front of TTdPair');
  if NumberOf('PTdNode') >= NumberOf('TTdNode') then
    FMismatches.Add('PTdNode is expected to be numbered in front of TTdNode');
  // A further name for a type is no type of its own: it has the number
  // of the type, be that one of the unit ...
  if NumberOf('TTdFarAlias') <> NumberOf('PTdFar') then
    FMismatches.Add('TTdFarAlias = PTdFar: the alias is expected to carry the number of PTdFar');
  // ... or one it imports, which has no definition here.
  if ImportName(NumberOf('TTdPointAlias')) <> 'TTdoPoint' then
    FMismatches.Add('TTdPointAlias = TTdoPoint: carries ' + ImportName(NumberOf('TTdPointAlias')));
  if ImportName(NumberOf('TTdFloat')) <> 'Double' then
    FMismatches.Add('TTdFloat = type Double: carries ' + ImportName(NumberOf('TTdFloat')));
  if ImportName(NumberOf('TTdWord')) <> 'Word' then
    FMismatches.Add('TTdWord = type Word: carries ' + ImportName(NumberOf('TTdWord')));
  ExpectNoMismatch('kinds');
end;

/// <summary>
///   The definition of a pointer type names the type it points to as a
///   type number of its unit: one of the unit's own types, in front of or
///   behind the pointer type, or one of its imports.
/// </summary>
procedure TRsmTypeDefsTests.DoTestPointerDefinitionNamesTarget(AUse64Bit: Boolean);

  procedure ExpectOwnTarget(const APointer, ATarget: String);
  var
    Def   : TRsmTypeDef;
    Number: UInt32;
  begin
    if not DefOf(APointer, Def, Number) then Exit;
    if (Def.RefNumber <> NumberOf(ATarget)) or (Def.RefNumber <= ImportCount) then
      FMismatches.Add(Format('%s: points to type number %d, expected %d (%s)',
        [APointer, Def.RefNumber, NumberOf(ATarget), ATarget]));
  end;

  procedure ExpectImportedTarget(const APointer, ATarget: String);
  var
    Def   : TRsmTypeDef;
    Number: UInt32;
  begin
    if not DefOf(APointer, Def, Number) then Exit;
    if ImportName(Def.RefNumber) <> ATarget then
      FMismatches.Add(Format('%s: points to %s, expected the import %s',
        [APointer, ImportName(Def.RefNumber), ATarget]));
  end;

var
  Def   : TRsmTypeDef;
  Number: UInt32;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectOwnTarget('PTdShared', 'TTdPair');
  ExpectOwnTarget('PTdNode', 'TTdNode');
  ExpectOwnTarget('PPTdShared', 'PTdShared');
  ExpectImportedTarget('PTdFar', 'TTdoPoint');
  ExpectImportedTarget('PTdVia', 'TTdoPoint');
  ExpectImportedTarget('PTdInt', 'Integer');
  // A target declared behind the pointer type has the higher number.
  if DefOf('PTdNode', Def, Number) and (Def.RefNumber <= Number) then
    FMismatches.Add('PTdNode: the target is expected to have a higher number than the pointer type');
  ExpectNoMismatch('pointer definitions');

  // The other unit: three pointer types, all to its own TTdoPoint.
  LoadFixtureUnit(AUse64Bit, FixtureOtherName);
  ExpectOwnTarget('PTdoTrap', 'TTdoPoint');
  ExpectOwnTarget('TTdoRef', 'TTdoPoint');
  ExpectOwnTarget('PTdShared', 'TTdoPoint');
  ExpectNoMismatch('pointer definitions of the other unit');
end;

/// <summary>
///   What a definition says about its place: the members of a record or a
///   class name the type they belong to, and that is the definition's own
///   type number -- the anchor that ties the run to the numbering. A type
///   with a name has a declaration number; a type without one has none,
///   and when it is declared inside another type it names that type.
/// </summary>
procedure TRsmTypeDefsTests.DoTestDefinitionOwners(AUse64Bit: Boolean);

  procedure ExpectNamed(const AName: String; AHasMembers: Boolean);
  var
    Def   : TRsmTypeDef;
    Number: UInt32;
  begin
    if not DefOf(AName, Def, Number) then Exit;
    if Def.Symbol = 0 then
      FMismatches.Add(AName + ': a declared type is expected to have a declaration number');
    if Def.OwnerNumber <> 0 then
      FMismatches.Add(Format('%s: stands inside type %d, expected none', [AName, Def.OwnerNumber]));
    if AHasMembers and (Def.MemberOwner <> Number) then
      FMismatches.Add(Format('%s: its members belong to type %d, expected its own number %d',
        [AName, Def.MemberOwner, Number]));
    if (not AHasMembers) and (Def.MemberOwner <> 0) then
      FMismatches.Add(Format('%s: has no members, but one belongs to type %d', [AName, Def.MemberOwner]));
    if Def.OwnerClash then
      FMismatches.Add(AName + ': the members name more than one type');
  end;

var
  Def    : TRsmTypeDef;
  DefUnit: Integer;
  Member : TRsmClassMember;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectNamed('TTdPair', True);
  ExpectNamed('TTdInt', True);
  ExpectNamed('TTdNode', True);
  ExpectNamed('TTdHost', True);
  ExpectNamed('ITdIntf', True);
  ExpectNamed('PTdShared', False);
  ExpectNamed('TTdEnum', False);
  ExpectNamed('TTdSet', False);
  ExpectNamed('TTdArr', False);

  // FTdAnon: ^TTdPair -- the pointer type has no name. Its definition is
  // reached through the type number of the field.
  Assert.IsTrue(FReader.FindClassMember('TTdHost', 'FTdAnon', Member), 'TTdHost.FTdAnon not found');
  Assert.IsTrue(FReader.TryGetTypeDef(Member.SourceFileIdx, Member.UnitTypeIdx, DefUnit, Def),
    'No definition for the type of TTdHost.FTdAnon');
  Assert.AreEqual(FUnitIdx, DefUnit, 'The type of FTdAnon is declared in the fixture unit');
  Assert.AreEqual(Integer(TRsmTypeDefTag.POINTER), Integer(Def.Tag), 'The type of FTdAnon is a pointer type');
  if Def.Symbol <> 0 then
    FMismatches.Add('FTdAnon: a type without a name is expected to have no declaration number');
  if Def.OwnerNumber <> NumberOf('TTdHost') then
    FMismatches.Add(Format('FTdAnon: its type stands inside type %d, expected TTdHost (%d)',
      [Def.OwnerNumber, NumberOf('TTdHost')]));
  if Def.RefNumber <> NumberOf('TTdPair') then
    FMismatches.Add(Format('FTdAnon: points to type %d, expected TTdPair (%d)',
      [Def.RefNumber, NumberOf('TTdPair')]));
  ExpectNoMismatch('owners');
end;

/// <summary>
///   Ordinal types: an enumeration names its first element and is its own
///   base; a subrange of it names no element and the enumeration as its
///   base; both carry their value range. An integer subrange carries its
///   bounds, also one beyond 32 bits, which the file writes as a marker
///   byte and eight plain bytes (DPT.Rsm.Format.md, prefix varint).
/// </summary>
procedure TRsmTypeDefsTests.DoTestOrdinalDefinitions(AUse64Bit: Boolean);

  procedure ExpectRange(const AName: String; AMin, AMax: Int64);
  var
    Def   : TRsmTypeDef;
    Number: UInt32;
  begin
    if not DefOf(AName, Def, Number) then Exit;
    if (Def.MinValue <> AMin) or (Def.MaxValue <> AMax) then
      FMismatches.Add(Format('%s: range %d..%d, expected %d..%d',
        [AName, Def.MinValue, Def.MaxValue, AMin, AMax]));
  end;

var
  Def     : TRsmTypeDef;
  Number  : UInt32;
  SysEntry: TRsmUnitTypeEntry;
  SysIdx  : Integer;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectRange('TTdEnum', 0, 2);
  ExpectRange('TTdSub', 1, 2);
  ExpectRange('TTdRange', 10, 20);
  ExpectRange('TTdBig', 0, $7FFFFFFFFFFF);
  if DefOf('TTdEnum', Def, Number) then
  begin
    if Def.FirstElement = 0 then
      FMismatches.Add('TTdEnum: an enumeration is expected to name its first element');
    if Def.RefNumber <> Number then
      FMismatches.Add(Format('TTdEnum: base type %d, expected its own number %d', [Def.RefNumber, Number]));
  end;
  if DefOf('TTdSub', Def, Number) then
  begin
    if Def.FirstElement <> 0 then
      FMismatches.Add('TTdSub: a subrange is expected to name no element');
    if Def.RefNumber <> NumberOf('TTdEnum') then
      FMismatches.Add(Format('TTdSub: base type %d, expected TTdEnum (%d)', [Def.RefNumber, NumberOf('TTdEnum')]));
  end;
  if DefOf('TTdRange', Def, Number) and not Def.IsOrdinalRange then
    FMismatches.Add('TTdRange: expected an ordinal range');
  ExpectNoMismatch('ordinal types');

  // The 64-bit bounds of System.Int64, both signs.
  SysIdx := FReader.Scanner.FindSourceFileByUnitName('System');
  Assert.IsTrue(SysIdx >= 0, 'Unit System not in the reader');
  Assert.IsTrue(FReader.Scanner.UnitTypes.FindTypeByName(SysIdx, 'Int64', SysEntry), 'System declares no Int64');
  Assert.IsTrue(FReader.Scanner.ReadTypeDef(SysIdx, SysEntry.Number, Def), 'No definition for System.Int64');
  Assert.AreEqual(Integer(TRsmTypeDefTag.INT64_RANGE), Integer(Def.Tag), 'Tag of System.Int64');
  Assert.AreEqual(Low(Int64), Def.MinValue, 'Lowest value of System.Int64');
  Assert.AreEqual(High(Int64), Def.MaxValue, 'Highest value of System.Int64');
end;

/// <summary>
///   Types made of other types name them by number: a set its element
///   type, an array its element and index type, a dynamic array the array
///   it stands for, a metaclass its class, a class its parent.
/// </summary>
procedure TRsmTypeDefsTests.DoTestCompositeDefinitions(AUse64Bit: Boolean);
var
  Def   : TRsmTypeDef;
  Inner : TRsmTypeDef;
  Number: UInt32;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  if DefOf('TTdSet', Def, Number) and (Def.RefNumber <> NumberOf('TTdEnum')) then
    FMismatches.Add(Format('TTdSet: element type %d, expected TTdEnum (%d)', [Def.RefNumber, NumberOf('TTdEnum')]));
  if DefOf('TTdHostClass', Def, Number) and (Def.RefNumber <> NumberOf('TTdHost')) then
    FMismatches.Add(Format('TTdHostClass: class %d, expected TTdHost (%d)', [Def.RefNumber, NumberOf('TTdHost')]));
  if DefOf('TTdHost', Def, Number) and (ImportName(Def.RefNumber) <> 'TObject') then
    FMismatches.Add('TTdHost: parent ' + ImportName(Def.RefNumber) + ', expected the import TObject');
  if DefOf('TTdArr', Def, Number) then
  begin
    if ImportName(Def.RefNumber) <> 'Integer' then
      FMismatches.Add('TTdArr: element type ' + ImportName(Def.RefNumber) + ', expected the import Integer');
    // The index type 0..3 has no name; it is a definition of the unit.
    if not FReader.Scanner.ReadTypeDef(FUnitIdx, Def.IndexNumber, Inner) then
      FMismatches.Add(Format('TTdArr: no definition for the index type %d', [Def.IndexNumber]))
    else if (not Inner.IsOrdinalRange) or (Inner.MinValue <> 0) or (Inner.MaxValue <> 3) then
      FMismatches.Add(Format('TTdArr: index type tag $%.2x range %d..%d, expected an ordinal range 0..3',
        [Inner.Tag, Inner.MinValue, Inner.MaxValue]));
  end;
  if DefOf('TTdDyn', Def, Number) then
  begin
    if not FReader.Scanner.ReadTypeDef(FUnitIdx, Def.RefNumber, Inner) then
      FMismatches.Add(Format('TTdDyn: no definition for type %d', [Def.RefNumber]))
    else if (Inner.Tag <> TRsmTypeDefTag.ARRAY_TYPE) or (ImportName(Inner.RefNumber) <> 'Integer') then
      FMismatches.Add(Format('TTdDyn: stands for a type with tag $%.2x and element %s, expected an array of Integer',
        [Inner.Tag, ImportName(Inner.RefNumber)]));
  end;
  ExpectNoMismatch('composite types');
end;

/// <summary>
///   The run of definitions ends where the unit's code block begins: read
///   one after the other from the unit's first definition, with what the
///   file puts between them, the definitions lead to the block tag, and
///   there are exactly as many as the unit was given. The block carries
///   its length, and the byte behind it is the block's closing tag.
/// </summary>
procedure TRsmTypeDefsTests.DoTestRunEndsAtCodeBlock(AUse64Bit: Boolean);
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnitName);
  ExpectRunLeadsToCodeBlock;
end;

/// <summary>
///   Reads the definitions of the loaded fixture unit one after the other
///   from its first one, with what the file puts between them, and
///   asserts that each stands where the unit's table says, that the walk
///   arrives at the block tag and that there are exactly as many as the
///   unit was given.
/// </summary>
procedure TRsmTypeDefsTests.ExpectRunLeadsToCodeBlock;
const
  CodeBlockTag = $6C;
var
  Count : Integer;
  Def   : TRsmTypeDef;
  Next  : NativeInt;
  P     : NativeInt;
  Pos   : NativeUInt;
  Tag   : Byte;
  Types : TRsmUnitTypes;
  Walker: TRsmTypeDefWalker;
begin
  Types := FReader.Scanner.UnitTypes;
  Walker := FReader.Scanner.TypeDefScanner.Walker;
  Assert.IsTrue(Types.FindTypeDef(FUnitIdx, Types.TypeDefFirstNumber(FUnitIdx), Pos), 'First definition');
  P := NativeInt(Pos);
  Count := 0;
  while True do
  begin
    Tag := FReader.Scanner.ByteAt(P);
    if Tag = CodeBlockTag then Break;
    if (Tag >= TRsmTypeDefTag.FIRST) and (Tag <= TRsmTypeDefTag.LAST) then
    begin
      Assert.IsTrue(Types.FindTypeDef(FUnitIdx, Types.TypeDefFirstNumber(FUnitIdx) + UInt32(Count), Pos) and
        (NativeInt(Pos) = P), Format('Definition %d does not stand where the walk arrives', [Count]));
      Assert.IsTrue(Walker.ReadDefinition(P, Def, Next), Format('Definition %d cannot be read', [Count]));
      Inc(Count);
    end
    else
      Assert.IsTrue(Walker.ReadFiller(P, Next), Format('Byte $%.2x behind definition %d is no filler', [Tag, Count]));
    Assert.IsTrue(Next > P, 'The walk does not advance');
    P := Next;
  end;
  Assert.AreEqual(Types.TypeDefCount(FUnitIdx), Count, 'Definitions between the first one and the code block');
  Assert.IsTrue(Walker.IsCodeBlockAt(P), 'The run does not end at a code block');
end;

/// <summary>
///   Forms inside a definition that only large programs showed, each in a
///   type of DebugTarget.TypeDefs.Members:
///   <list type="bullet">
///     <item>a type declared with <c>object</c> has a tag of its own and
///       names its parent;</item>
///     <item>the methods of an interface carry a dispatch id, the members
///       of a dispinterface nothing but one;</item>
///     <item>a class lists an interface under another name of it;</item>
///     <item>a member carries two attributes, an attribute with a text
///       argument, the parameters of a procedural type carry
///       attributes;</item>
///     <item>a property reads a field of a field and an element of an
///       array field;</item>
///     <item>a generic type has class variables, and typed constants
///       whose value the file keeps as a template;</item>
///     <item>the parameters of a procedural type have default values;</item>
///     <item>the frame of an anonymous method holds a variable declared
///       inside a block.</item>
///   </list>
///   Nothing marks the end of a definition, so one that is read wrongly
///   ends early or late: then the types behind it do not stand at their
///   numbers, a member does not name its type, or the walk does not
///   arrive at the code block. All three are asserted.
/// </summary>
procedure TRsmTypeDefsTests.DoTestMemberForms(AUse64Bit: Boolean);
const
  // Types with members. Every member names the type it belongs to.
  WithMembers: array[0..13] of String = ('TTdmPair', 'TTdmObject', 'TTdmObjectChild', 'ITdmBase', 'ITdmDual',
    'ITdmEvents', 'TTdmAliased', 'TTdmAttributed', 'TTdmGeneric`1', 'TTdmThunks`1', 'TTdmProps', 'TTdmVariantRec',
    'TTdmMoney', 'TdmClosure$ActRec');
var
  Def    : TRsmTypeDef;
  Number : UInt32;
  PtrSize: UInt64;

  procedure ExpectTag(const AName: String; ATag: Byte);
  begin
    if DefOf(AName, Def, Number) and (Def.Tag <> ATag) then
      FMismatches.Add(Format('%s: tag $%.2x, expected $%.2x', [AName, Def.Tag, ATag]));
  end;

begin
  LoadFixtureUnit(AUse64Bit, FixtureMembersName);
  if AUse64Bit then
    PtrSize := 8
  else
    PtrSize := 4;
  ExpectDef('TTdmColor', TRsmTypeDefTag.ENUMERATION, 1);
  ExpectDef('TTdmColors', TRsmTypeDefTag.SET_TYPE, 1);
  ExpectDef('TTdmPair', TRsmTypeDefTag.RECORD_TYPE, 8);
  ExpectDef('TTdmObject', TRsmTypeDefTag.OBJECT_TYPE, 8);
  ExpectDef('TTdmObjectChild', TRsmTypeDefTag.OBJECT_TYPE, 12);
  ExpectDef('ITdmBase', TRsmTypeDefTag.INTERFACE_TYPE, PtrSize);
  ExpectDef('ITdmDual', TRsmTypeDefTag.INTERFACE_TYPE, PtrSize);
  ExpectDef('ITdmEvents', TRsmTypeDefTag.INTERFACE_TYPE, PtrSize);
  ExpectDef('TTdmAliased', TRsmTypeDefTag.CLASS_TYPE, PtrSize);
  ExpectDef('TdmMarkAttribute', TRsmTypeDefTag.CLASS_TYPE, PtrSize);
  ExpectDef('TTdmAttributed', TRsmTypeDefTag.CLASS_TYPE, PtrSize);
  ExpectTag('TTdmGeneric`1', TRsmTypeDefTag.CLASS_TYPE);
  ExpectTag('TTdmThunks`1', TRsmTypeDefTag.RECORD_TYPE);
  ExpectDef('TTdmDefaults', TRsmTypeDefTag.PROCEDURAL, PtrSize);
  ExpectDef('TTdmDefaultsOfObject', TRsmTypeDefTag.PROCEDURAL, 2 * PtrSize);
  ExpectDef('TTdmDefaultsRef', TRsmTypeDefTag.INTERFACE_TYPE, PtrSize);
  ExpectDef('TTdmIntFunc', TRsmTypeDefTag.INTERFACE_TYPE, PtrSize);
  ExpectDef('TTdmAttrProc', TRsmTypeDefTag.PROCEDURAL, PtrSize);
  ExpectDef('TTdmProps', TRsmTypeDefTag.CLASS_TYPE, PtrSize);
  ExpectTag('TTdmPropsHelper', TRsmTypeDefTag.HELPER);
  ExpectDef('TTdmVariantRec', TRsmTypeDefTag.RECORD_TYPE, 5);
  ExpectDef('TTdmMoney', TRsmTypeDefTag.RECORD_TYPE, 8);
  ExpectTag('TTdmMoneyHelper', TRsmTypeDefTag.HELPER);
  ExpectDef('TdmClosure$ActRec', TRsmTypeDefTag.CLASS_TYPE, PtrSize);

  for var Name: String in WithMembers do
    if DefOf(Name, Def, Number) then
    begin
      if Def.MemberOwner <> Number then
        FMismatches.Add(Format('%s: its members belong to type %d, expected its own number %d',
          [Name, Def.MemberOwner, Number]));
      if Def.OwnerClash then
        FMismatches.Add(Name + ': the members name more than one type');
    end;

  if DefOf('TTdmObject', Def, Number) and (Def.RefNumber <> 0) then
    FMismatches.Add(Format('TTdmObject: parent %d, expected none', [Def.RefNumber]));
  if DefOf('TTdmObjectChild', Def, Number) and (Def.RefNumber <> NumberOf('TTdmObject')) then
    FMismatches.Add(Format('TTdmObjectChild: parent %d, expected TTdmObject (%d)',
      [Def.RefNumber, NumberOf('TTdmObject')]));
  if DefOf('ITdmDual', Def, Number) and (ImportName(Def.RefNumber) <> 'IDispatch') then
    FMismatches.Add('ITdmDual: parent ' + ImportName(Def.RefNumber) + ', expected the import IDispatch');
  if DefOf('TTdmAliased', Def, Number) and (ImportName(Def.RefNumber) <> 'TInterfacedObject') then
    FMismatches.Add('TTdmAliased: parent ' + ImportName(Def.RefNumber) + ', expected the import TInterfacedObject');
  if DefOf('TdmChildAttribute', Def, Number) and (Def.RefNumber <> NumberOf('TdmMarkAttribute')) then
    FMismatches.Add(Format('TdmChildAttribute: parent %d, expected TdmMarkAttribute (%d)',
      [Def.RefNumber, NumberOf('TdmMarkAttribute')]));
  ExpectNoMismatch('member forms');
  ExpectRunLeadsToCodeBlock;
end;

/// <summary>
///   Attributes in the numbers a unit-test framework produces, in
///   DebugTarget.Attributes: the method TAtCases.Check carries twenty
///   attributes, the attribute on TAtWide.Run has twenty arguments. The
///   definition of a class lists the attributes of a member behind it,
///   with their count in front and per attribute the count of its
///   arguments. Neither count has a bound the format would give: a reader
///   that takes one above sixteen for a chance hit ends the walk there
///   and loses every definition of the unit, as it did for nine units of
///   Test.Lib whose test methods carry up to 155 cases.
///   <para>Asserted: both classes and both attribute classes have their
///   definition, the members of each name its own type, the method stands
///   among the members with the fields declared beside it, and the run
///   leads to the code block of the unit.</para>
/// </summary>
procedure TRsmTypeDefsTests.DoTestAttributesInLargeNumbers(AUse64Bit: Boolean);
const
  Classes: array[0..3] of String = ('AtCaseAttribute', 'AtWideAttribute', 'TAtCases', 'TAtWide');
var
  Def    : TRsmTypeDef;
  Number : UInt32;
  PtrSize: UInt64;

  procedure ExpectMembers(const AType: String; const ANames: array of String; const ATags: array of Byte);
  var
    Found  : Boolean;
    Members: TArray<TRsmTypeDefMember>;
    TypeNo : UInt32;
  begin
    TypeNo := NumberOf(AType);
    if TypeNo = 0 then Exit;
    if not FReader.Scanner.ReadTypeDefMembers(FUnitIdx, TypeNo, Def, Members) then
    begin
      FMismatches.Add(AType + ': the members of its definition cannot be read');
      Exit;
    end;
    for var I: Integer := Low(ANames) to High(ANames) do
    begin
      Found := False;
      for var M: Integer := 0 to High(Members) do
        if (Members[M].Tag = ATags[I]) and (FReader.Scanner.TypeDefMemberName(Members[M]) = ANames[I]) then
          Found := True;
      if not Found then
        FMismatches.Add(Format('%s: no member %s with the tag $%.2x', [AType, ANames[I], ATags[I]]));
    end;
  end;

begin
  LoadFixtureUnit(AUse64Bit, FixtureAttributesName);
  if AUse64Bit then
    PtrSize := 8
  else
    PtrSize := 4;
  Assert.IsTrue(FReader.Scanner.UnitTypes.TypeDefCount(FUnitIdx) > 0,
    FixtureAttributesName + ' has no definitions: the walk over them did not arrive at the code block');
  for var Name: String in Classes do
  begin
    ExpectDef(Name, TRsmTypeDefTag.CLASS_TYPE, PtrSize);
    if DefOf(Name, Def, Number) and (Def.MemberOwner <> Number) then
      FMismatches.Add(Format('%s: its members belong to type %d, expected its own number %d',
        [Name, Def.MemberOwner, Number]));
  end;
  ExpectMembers('TAtCases', ['FChecked', 'FLast', 'Check'],
    [TRsmTypeDefMemberTag.FIELD, TRsmTypeDefMemberTag.FIELD, TRsmTypeDefMemberTag.METHOD]);
  ExpectMembers('TAtWide', ['FRuns', 'Run'], [TRsmTypeDefMemberTag.FIELD, TRsmTypeDefMemberTag.METHOD]);
  ExpectNoMismatch('attributes in large numbers');
  ExpectRunLeadsToCodeBlock;
end;

/// <summary>
///   A unit is a unit whatever the length of its name. The record that
///   introduces a unit holds the name of its source file behind one length
///   byte; the fixture unit's file name is longer than 64 characters. A
///   reader that does not take the record leaves the unit out: its types,
///   its routines and its run of definitions then count as part of the
///   unit in front of it. So the unit is found by name, its types have
///   definitions at their numbers, no other unit declares its record, its
///   routine belongs to it, and its run leads to its code block.
/// </summary>
procedure TRsmTypeDefsTests.DoTestUnitWithLongFileName(AUse64Bit: Boolean);
var
  Def     : TRsmTypeDef;
  Entry   : TRsmUnitTypeEntry;
  Number  : UInt32;
  Procs   : IList<TRsmProc>;
  PtrSize : UInt64;
  Routines: Integer;
  SrcFiles: IList<TRsmSourceFile>;
begin
  Assert.IsTrue(Length(FixtureLongName + '.pas') > 64, 'The file name of the fixture unit is not long');
  LoadFixtureUnit(AUse64Bit, FixtureLongName);
  if AUse64Bit then
    PtrSize := 8
  else
    PtrSize := 4;
  ExpectDef('TTdlPoint', TRsmTypeDefTag.RECORD_TYPE, 8);
  ExpectDef('PTdlPoint', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('TTdlHost', TRsmTypeDefTag.CLASS_TYPE, PtrSize);
  if DefOf('PTdlPoint', Def, Number) and (Def.RefNumber <> NumberOf('TTdlPoint')) then
    FMismatches.Add(Format('PTdlPoint: target %d, expected TTdlPoint (%d)', [Def.RefNumber, NumberOf('TTdlPoint')]));

  SrcFiles := FReader.Scanner.SourceFiles;
  for var I: Integer := 0 to SrcFiles.Count - 1 do
    if (I <> FUnitIdx) and FReader.Scanner.UnitTypes.FindTypeByName(I, 'TTdlPoint', Entry) then
      FMismatches.Add('TTdlPoint counts as a type of ' + SrcFiles[I].UnitName);

  Procs := FReader.Procs;
  Routines := 0;
  for var I: Integer := 0 to Procs.Count - 1 do
    if SameText(Procs[I].Name, 'TypeDefsLongNameProbe') or
       SameText(Procs[I].Name, FixtureLongName + '.TypeDefsLongNameProbe') then
    begin
      Inc(Routines);
      if Procs[I].SourceFileIdx <> FUnitIdx then
        FMismatches.Add(Format('TypeDefsLongNameProbe belongs to unit %d, expected %d',
          [Procs[I].SourceFileIdx, FUnitIdx]));
    end;
  if Routines = 0 then
    FMismatches.Add('TypeDefsLongNameProbe is not among the routines');
  ExpectNoMismatch('unit with a long file name');
  ExpectRunLeadsToCodeBlock;
end;

/// <summary>
///   A subrange of an enumeration (TTdmLevelSub = tdmLow..tdmMid) has a
///   definition of its own: the tag of an enumeration, no first element,
///   the enumeration as base type, its own value range and its own storage
///   size. The number of the subrange is not in the definition; it is the
///   definition's place in the run. So a variable of the subrange type is
///   an enumeration to the reader: the elements are those of the base
///   type, range and size those of the subrange -- TTdmLevel takes two
///   bytes, the subrange one, and a value read with the size of the base
///   type would take a byte of the neighbour along.
/// </summary>
procedure TRsmTypeDefsTests.DoTestEnumSubranges(AUse64Bit: Boolean);
var
  Def    : TRsmTypeDef;
  Number : UInt32;
  ProcIdx: Integer;
  SrcIdx : Integer;

  procedure ExpectEnum(const ALocal: String; ASize: Byte; AMin, AMax: Int64;
    const AOrdinals: array of Integer; const ANames: array of String);
  var
    EnumDef: TRsmUnitEnumDef;
    Locals : IList<TRsmLocal>;
    Name   : String;
  begin
    Locals := FReader.Procs[ProcIdx].Locals;
    for var L: Integer := 0 to Locals.Count - 1 do
      if SameText(Locals[L].Name, ALocal) then
      begin
        if FReader.ClassifyEnumTypeIndex(SrcIdx, Locals[L].TypeIdx) <> eaEnum then
        begin
          FMismatches.Add(ALocal + ': not known as an enumerated type');
          Exit;
        end;
        if not FReader.TryGetEnumTypeDef(SrcIdx, Locals[L].TypeIdx, EnumDef) then
        begin
          FMismatches.Add(ALocal + ': no definition');
          Exit;
        end;
        if (EnumDef.Size <> ASize) or (EnumDef.MinValue <> AMin) or (EnumDef.MaxValue <> AMax) then
          FMismatches.Add(Format('%s: %d bytes, %d .. %d; expected %d bytes, %d .. %d',
            [ALocal, EnumDef.Size, EnumDef.MinValue, EnumDef.MaxValue, ASize, AMin, AMax]));
        for var I: Integer := 0 to High(AOrdinals) do
          if not FReader.TryGetEnumElementName(SrcIdx, Locals[L].TypeIdx, AOrdinals[I], Name) then
            FMismatches.Add(Format('%s: no element with the value %d', [ALocal, AOrdinals[I]]))
          else if Name <> ANames[I] then
            FMismatches.Add(Format('%s: value %d is %s, expected %s', [ALocal, AOrdinals[I], Name, ANames[I]]));
        Exit;
      end;
    FMismatches.Add('TdmSubranges has no variable ' + ALocal);
  end;

begin
  LoadFixtureUnit(AUse64Bit, FixtureMembersName);
  ExpectDef('TTdmLevel', TRsmTypeDefTag.ENUMERATION, 2);
  ExpectDef('TTdmLevelSub', TRsmTypeDefTag.ENUMERATION, 1);
  if DefOf('TTdmLevel', Def, Number) then
  begin
    if Def.FirstElement = 0 then
      FMismatches.Add('TTdmLevel: no first element');
    if Def.RefNumber <> Number then
      FMismatches.Add(Format('TTdmLevel: base type %d, expected its own number %d', [Def.RefNumber, Number]));
  end;
  if DefOf('TTdmLevelSub', Def, Number) then
  begin
    if Def.FirstElement <> 0 then
      FMismatches.Add(Format('TTdmLevelSub: first element %d, expected none', [Def.FirstElement]));
    if Def.RefNumber <> NumberOf('TTdmLevel') then
      FMismatches.Add(Format('TTdmLevelSub: base type %d, expected TTdmLevel (%d)',
        [Def.RefNumber, NumberOf('TTdmLevel')]));
    if (Def.MinValue <> 3) or (Def.MaxValue <> 40) then
      FMismatches.Add(Format('TTdmLevelSub: %d .. %d, expected 3 .. 40', [Def.MinValue, Def.MaxValue]));
  end;

  ProcIdx := FReader.FindProcByName('TdmSubranges');
  Assert.IsTrue(ProcIdx >= 0, 'Routine TdmSubranges not found');
  SrcIdx := FReader.Procs[ProcIdx].SourceFileIdx;
  Assert.AreEqual(FUnitIdx, SrcIdx, 'Unit of TdmSubranges');
  ExpectEnum('LTdmLevel', 2, 3, 300, [3, 40, 300], ['tdmLow', 'tdmMid', 'tdmHigh']);
  ExpectEnum('ALevel', 2, 3, 300, [3, 40, 300], ['tdmLow', 'tdmMid', 'tdmHigh']);
  ExpectEnum('LTdmLevelSub', 1, 3, 40, [3, 40], ['tdmLow', 'tdmMid']);
  ExpectEnum('ALevelSub', 1, 3, 40, [3, 40], ['tdmLow', 'tdmMid']);
  ExpectNoMismatch('subranges of an enumeration');
end;

/// <summary>
///   Live values of TdmSubranges: a variable of the subrange type is shown
///   with the name of its element, like one of the enumeration. The
///   arguments are those TypeDefsMembersProbe passes (tdmHigh, tdmMid).
/// </summary>
procedure TRsmTypeDefsTests.DoTestEnumSubrangesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, True, ['subranges']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'subranges');
    Expect(Debugger, 'LTdmLevel', 'tdmHigh (300)');
    Expect(Debugger, 'ALevel', 'tdmHigh (300)');
    Expect(Debugger, 'LTdmLevelSub', 'tdmMid (40)');
    Expect(Debugger, 'ALevelSub', 'tdmMid (40)');
    ExpectNoMismatch('subranges');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The unit System imports no type and defines the built-in ones, so its
///   numbering starts at 1 with Boolean. Its run holds definition tags no
///   other unit has: the string types, the variants and the file types.
///   An AnsiString type carries its code page.
/// </summary>
procedure TRsmTypeDefsTests.DoTestSystemIntrinsicDefinitions(AUse64Bit: Boolean);
var
  Def    : TRsmTypeDef;
  Number : UInt32;
  PtrSize: UInt64;

  procedure ExpectCodePage(const AName: String; ACodePage: UInt32);
  begin
    if DefOf(AName, Def, Number) and (Def.CodePage <> ACodePage) then
      FMismatches.Add(Format('%s: code page %d, expected %d', [AName, Def.CodePage, ACodePage]));
  end;

begin
  LoadFixtureUnit(AUse64Bit, 'System');
  if AUse64Bit then
    PtrSize := 8
  else
    PtrSize := 4;
  Assert.AreEqual(UInt32(0), ImportCount, 'System imports no type');
  Assert.AreEqual(UInt32(1), FReader.Scanner.UnitTypes.TypeDefFirstNumber(FUnitIdx),
    'Type number of the first definition of System');
  Assert.AreEqual(UInt32(1), NumberOf('Boolean'), 'Type number of Boolean');
  ExpectDef('Boolean', TRsmTypeDefTag.BOOLEAN_RANGE, 1);
  ExpectDef('Integer', TRsmTypeDefTag.INTEGER_RANGE, 4);
  ExpectDef('Pointer', TRsmTypeDefTag.POINTER, PtrSize);
  ExpectDef('Double', TRsmTypeDefTag.FLOAT, 8);
  ExpectDef('ShortString', TRsmTypeDefTag.SHORT_STRING, 256);
  ExpectDef('string', TRsmTypeDefTag.UNICODE_STRING, PtrSize);
  ExpectDef('WideString', TRsmTypeDefTag.WIDE_STRING, PtrSize);
  ExpectDef('AnsiString', TRsmTypeDefTag.ANSI_STRING, PtrSize);
  ExpectDef('UTF8String', TRsmTypeDefTag.ANSI_STRING, PtrSize);
  ExpectDef('RawByteString', TRsmTypeDefTag.ANSI_STRING, PtrSize);
  ExpectDef('Variant', TRsmTypeDefTag.VARIANT, 2 * PtrSize + 8);
  ExpectDef('OleVariant', TRsmTypeDefTag.VARIANT, 2 * PtrSize + 8);
  if DefOf('Text', Def, Number) and (Def.Tag <> TRsmTypeDefTag.TEXT_FILE) then
    FMismatches.Add(Format('Text: tag $%.2x, expected $%.2x', [Def.Tag, TRsmTypeDefTag.TEXT_FILE]));
  if DefOf('file', Def, Number) and (Def.Tag <> TRsmTypeDefTag.FILE_TYPE) then
    FMismatches.Add(Format('file: tag $%.2x, expected $%.2x', [Def.Tag, TRsmTypeDefTag.FILE_TYPE]));
  ExpectCodePage('AnsiString', 0);
  ExpectCodePage('UTF8String', 65001);
  ExpectCodePage('RawByteString', 65535);
  // The element type of a string type is a character type of the unit.
  if DefOf('string', Def, Number) and (Def.RefNumber <> NumberOf('Char')) then
    FMismatches.Add(Format('string: element type %d, expected Char (%d)', [Def.RefNumber, NumberOf('Char')]));
  if DefOf('AnsiString', Def, Number) and (Def.RefNumber <> NumberOf('AnsiChar')) then
    FMismatches.Add(Format('AnsiString: element type %d, expected AnsiChar (%d)', [Def.RefNumber, NumberOf('AnsiChar')]));
  if DefOf('PAnsiChar', Def, Number) and (Def.RefNumber <> NumberOf('AnsiChar')) then
    FMismatches.Add(Format('PAnsiChar: points to %d, expected AnsiChar (%d)', [Def.RefNumber, NumberOf('AnsiChar')]));
  ExpectNoMismatch('System');
end;

procedure TRsmTypeDefsTests.TestSystemIntrinsicDefinitions32;
begin
  DoTestSystemIntrinsicDefinitions(False);
end;

procedure TRsmTypeDefsTests.TestPointerTypeTargets32;
begin
  DoTestPointerTypeTargets(False);
end;

procedure TRsmTypeDefsTests.TestDefinitionRunOfEveryUnit32;
begin
  DoTestDefinitionRunOfEveryUnit(False);
end;

procedure TRsmTypeDefsTests.TestDefinitionsFollowTypeNumbers32;
begin
  DoTestDefinitionsFollowTypeNumbers(False);
end;

procedure TRsmTypeDefsTests.TestPointerDefinitionNamesTarget32;
begin
  DoTestPointerDefinitionNamesTarget(False);
end;

procedure TRsmTypeDefsTests.TestDefinitionOwners32;
begin
  DoTestDefinitionOwners(False);
end;

procedure TRsmTypeDefsTests.TestOrdinalDefinitions32;
begin
  DoTestOrdinalDefinitions(False);
end;

procedure TRsmTypeDefsTests.TestCompositeDefinitions32;
begin
  DoTestCompositeDefinitions(False);
end;

procedure TRsmTypeDefsTests.TestRunEndsAtCodeBlock32;
begin
  DoTestRunEndsAtCodeBlock(False);
end;

procedure TRsmTypeDefsTests.TestUnitWithLongFileName32;
begin
  DoTestUnitWithLongFileName(False);
end;

procedure TRsmTypeDefsTests.TestEnumSubranges32;
begin
  DoTestEnumSubranges(False);
end;

procedure TRsmTypeDefsTests.TestEnumSubrangesLive32;
begin
  DoTestEnumSubrangesLive(False);
end;

procedure TRsmTypeDefsTests.TestMemberForms32;
begin
  DoTestMemberForms(False);
end;

procedure TRsmTypeDefsTests.TestAttributesInLargeNumbers32;
begin
  DoTestAttributesInLargeNumbers(False);
end;

procedure TRsmTypeDefsTests.TestPointerFieldTargets32;
begin
  DoTestPointerFieldTargets(False);
end;

procedure TRsmTypeDefsTests.TestPointerVariablesLive32;
begin
  DoTestPointerVariablesLive(False, True);
end;

procedure TRsmTypeDefsTests.TestPointerVariablesLiveRsmOnly32;
begin
  DoTestPointerVariablesLive(False, False);
end;

procedure TRsmTypeDefsTests.TestPointerFieldsLive32;
begin
  DoTestPointerFieldsLive(False, True);
end;

procedure TRsmTypeDefsTests.TestPointerFieldsLiveRsmOnly32;
begin
  DoTestPointerFieldsLive(False, False);
end;

{$IFDEF CPUX64}
procedure TRsmTypeDefsTests.TestPointerTypeTargets64;
begin
  DoTestPointerTypeTargets(True);
end;

procedure TRsmTypeDefsTests.TestPointerFieldTargets64;
begin
  DoTestPointerFieldTargets(True);
end;

procedure TRsmTypeDefsTests.TestPointerVariablesLive64;
begin
  DoTestPointerVariablesLive(True, True);
end;

procedure TRsmTypeDefsTests.TestPointerVariablesLiveRsmOnly64;
begin
  DoTestPointerVariablesLive(True, False);
end;

procedure TRsmTypeDefsTests.TestPointerFieldsLive64;
begin
  DoTestPointerFieldsLive(True, True);
end;

procedure TRsmTypeDefsTests.TestPointerFieldsLiveRsmOnly64;
begin
  DoTestPointerFieldsLive(True, False);
end;

procedure TRsmTypeDefsTests.TestDefinitionRunOfEveryUnit64;
begin
  DoTestDefinitionRunOfEveryUnit(True);
end;

procedure TRsmTypeDefsTests.TestDefinitionsFollowTypeNumbers64;
begin
  DoTestDefinitionsFollowTypeNumbers(True);
end;

procedure TRsmTypeDefsTests.TestPointerDefinitionNamesTarget64;
begin
  DoTestPointerDefinitionNamesTarget(True);
end;

procedure TRsmTypeDefsTests.TestDefinitionOwners64;
begin
  DoTestDefinitionOwners(True);
end;

procedure TRsmTypeDefsTests.TestOrdinalDefinitions64;
begin
  DoTestOrdinalDefinitions(True);
end;

procedure TRsmTypeDefsTests.TestCompositeDefinitions64;
begin
  DoTestCompositeDefinitions(True);
end;

procedure TRsmTypeDefsTests.TestRunEndsAtCodeBlock64;
begin
  DoTestRunEndsAtCodeBlock(True);
end;

procedure TRsmTypeDefsTests.TestMemberForms64;
begin
  DoTestMemberForms(True);
end;

procedure TRsmTypeDefsTests.TestAttributesInLargeNumbers64;
begin
  DoTestAttributesInLargeNumbers(True);
end;

procedure TRsmTypeDefsTests.TestSystemIntrinsicDefinitions64;
begin
  DoTestSystemIntrinsicDefinitions(True);
end;

procedure TRsmTypeDefsTests.TestUnitWithLongFileName64;
begin
  DoTestUnitWithLongFileName(True);
end;

procedure TRsmTypeDefsTests.TestEnumSubranges64;
begin
  DoTestEnumSubranges(True);
end;

procedure TRsmTypeDefsTests.TestEnumSubrangesLive64;
begin
  DoTestEnumSubrangesLive(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmTypeDefsTests);

end.
