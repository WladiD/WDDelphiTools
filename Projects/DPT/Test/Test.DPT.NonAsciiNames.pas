// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.NonAsciiNames;

// Names with letters outside ASCII (DPT.Rsm.Format.md §4.2 "Names"): the
// compiler writes them as UTF-8, and they have to be read wherever a
// name is read -- parameters and locals, routines, types, the constants
// of an enumeration, fields and unit variables.
//
// The fixture is DebugTarget.NonAscii.pas. Every value follows from the
// argument DebugTarget.dpr calls NonAsciiProbe with, by the rules of
// the fixture, which are repeated here.

interface

uses

  Winapi.Windows,

  System.Character,
  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.MapFileParser,
  DPT.Rsm.BufferIO,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Td32.Reader,
  Test.DPT.RefParams,
  Test.DPT.SharedDebugInfo;

type

  /// <summary>
  ///   The names with a character beyond ASCII among what a reader holds,
  ///   by what they name. <c>Odd</c> counts the ones in which such a
  ///   character is no letter: the compiler takes those too, but a program
  ///   has few, and bytes that are no name look like that.
  /// </summary>
  TNamesBeyondAscii = record
    Routines     : Integer;
    Variables    : Integer;
    Structs      : Integer;
    Members      : Integer;
    Properties   : Integer;
    EnumTypes    : Integer;
    EnumConstants: Integer;
    UnitVariables: Integer;
    Odd          : Integer;
    Examples     : String;
    OddExamples  : String;
    function Summary: String;
  end;

  [TestFixture]
  TNonAsciiNameTests = class(TReferenceTests)
  private
    function  DeclaredNames(AReader: TRsmReader; const AProcName: String): String;
    function  ProcOf(AReader: TRsmReader; const AProcName: String): TRsmProc;
    procedure DoTestParamsAndLocals(AUse64Bit: Boolean);
    procedure DoTestRoutineWithSuchAName(AUse64Bit: Boolean);
    procedure DoTestTypesAndVariables(AUse64Bit: Boolean);
    procedure DoTestMapFile(AUse64Bit: Boolean);
    procedure DoTestLive(AUse64Bit, AUseTd32: Boolean);
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestParamsAndLocals32;
    [Test]
    procedure TestRoutineWithSuchAName32;
    [Test]
    procedure TestTypesAndVariables32;
    [Test]
    procedure TestMapFile32;
    [Test]
    procedure TestLive32;
    [Test]
    procedure TestLiveRsmOnly32;
    [Test]
    procedure TestTd32Names32;
    [Test]
    procedure TestBytesOfAName;
    {$IFDEF CPUX64}
    [Test]
    procedure TestParamsAndLocals64;
    [Test]
    procedure TestRoutineWithSuchAName64;
    [Test]
    procedure TestTypesAndVariables64;
    [Test]
    procedure TestMapFile64;
    [Test]
    procedure TestLive64;
    [Test]
    procedure TestLiveRsmOnly64;
    {$ENDIF}
  end;

/// <summary>
///   Counts the names with a character beyond ASCII that AReader read,
///   with at most AMaxExamples examples of each kind.
/// </summary>
function NamesBeyondAscii(AReader: TRsmReader; AMaxExamples: Integer = 3): TNamesBeyondAscii;

implementation

const

  // The argument DebugTarget.dpr calls NonAsciiProbe with.
  Seed = 310;

  FixtureUnit = 'DebugTarget.NonAscii';

function IntBytes(AValue: Int64; ASize: Integer): TBytes;
begin
  SetLength(Result, ASize);
  Move(AValue, Result[0], ASize);
end;

{ TNamesBeyondAscii }

function TNamesBeyondAscii.Summary: String;
begin
  Result := Format('%d routines, %d parameters and locals, %d classes and records, %d fields, %d properties, ' +
    '%d enumerations, %d of their constants, %d unit variables; %d with a character that is no letter',
    [Routines, Variables, Structs, Members, Properties, EnumTypes, EnumConstants, UnitVariables, Odd]);
end;

function NamesBeyondAscii(AReader: TRsmReader; AMaxExamples: Integer): TNamesBeyondAscii;
var
  Audit: TNamesBeyondAscii;

  procedure Count(const AName, AWhere: String; var ACounter: Integer);
  var
    Beyond: Boolean;
    IsOdd : Boolean;
  begin
    Beyond := False;
    IsOdd := False;
    for var C: Char in AName do
      if Ord(C) >= $80 then
      begin
        Beyond := True;
        if not C.IsLetter then
          IsOdd := True;
      end;
    if not Beyond then Exit;
    Inc(ACounter);
    if ACounter <= AMaxExamples then
      Audit.Examples := Audit.Examples + sLineBreak + '    ' + AWhere + AName;
    if IsOdd then
    begin
      Inc(Audit.Odd);
      if Audit.Odd <= 4 * AMaxExamples then
        Audit.OddExamples := Audit.OddExamples + sLineBreak + '    ' + AWhere + AName;
    end;
  end;

begin
  Audit := Default(TNamesBeyondAscii);
  for var Proc: TRsmProc in AReader.Procs do
  begin
    Count(Proc.Name, 'routine ', Audit.Routines);
    if Assigned(Proc.Locals) then
      for var Local: TRsmLocal in Proc.Locals do
        Count(Local.Name, Proc.Name + ': ', Audit.Variables);
  end;
  for var Info: TRsmClassInfo in AReader.Classes do
  begin
    Count(Info.Name, 'type ', Audit.Structs);
    if Assigned(Info.Members) then
      for var Member: TRsmClassMember in Info.Members do
        Count(Member.Name, Info.Name + '.', Audit.Members);
    if Assigned(Info.Properties) then
      for var Prop: TRsmClassProperty in Info.Properties do
        Count(Prop.Name, Info.Name + ' property ', Audit.Properties);
  end;
  for var Enum: TRsmEnumDef in AReader.EnumDefs do
  begin
    Count(Enum.TypeName, 'enumeration ', Audit.EnumTypes);
    if Assigned(Enum.Elements) then
      for var Element: TRsmEnumElement in Enum.Elements do
        Count(Element.Name, Enum.TypeName + ' constant ', Audit.EnumConstants);
  end;
  for var Variable: TRsmUnitVariable in AReader.UnitVariables do
    Count(Variable.Name, 'unit variable ', Audit.UnitVariables);
  Result := Audit;
end;

{ TNonAsciiNameTests }

procedure TNonAsciiNameTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TNonAsciiNameTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

function TNonAsciiNameTests.FixtureFile: String;
begin
  Result := 'DebugTarget.NonAscii.pas';
end;

function TNonAsciiNameTests.MarkerPrefix: String;
begin
  Result := 'NA-BP';
end;

/// <summary>
///   The routine AProcName of the fixture unit.
/// </summary>
function TNonAsciiNameTests.ProcOf(AReader: TRsmReader; const AProcName: String): TRsmProc;
var
  Found: Integer;
begin
  Found := -1;
  for var I: Integer := 0 to AReader.Procs.Count - 1 do
    if (AReader.Procs[I].Name = AProcName) and SameText(AReader.DeclaringUnitOfProc(I), FixtureUnit) then
    begin
      Assert.AreEqual(-1, Found, 'More than one routine ' + AProcName + ' in the fixture unit');
      Found := I;
    end;
  Assert.IsTrue(Found >= 0, 'No routine ' + AProcName + ' in the fixture unit');
  Result := AReader.Procs[Found];
end;

/// <summary>
///   The names of the parameters and locals of the routine AProcName in
///   the order of their records, without what the compiler adds under a
///   name of its own (a name that starts with a dot).
/// </summary>
function TNonAsciiNameTests.DeclaredNames(AReader: TRsmReader; const AProcName: String): String;
var
  Proc: TRsmProc;
begin
  Result := '';
  Proc := ProcOf(AReader, AProcName);
  if Assigned(Proc.Locals) then
    for var Local: TRsmLocal in Proc.Locals do
      if not Local.Name.StartsWith('.') then
      begin
        if Result <> '' then
          Result := Result + ', ';
        Result := Result + Local.Name;
      end;
end;

/// <summary>
///   A routine has exactly the parameters and locals it declares, with
///   their names as they are written in the source: the ones with a
///   letter outside ASCII, of two and of three bytes, and the plain ones
///   between and behind them. The list is complete, so nothing that is
///   no record came in with the wider alphabet either.
/// </summary>
procedure TNonAsciiNameTests.DoTestParamsAndLocals(AUse64Bit: Boolean);
var
  Reader: TRsmReader;
  Summe : TRsmProc;
begin
  Reader := SharedRsmReader(ExePath(AUse64Bit));
  Assert.AreEqual(
    'AAufmaßbeleg, ARaumbücher, AGröße, AMaß, ALetzter, Result, LÜbertrag, LStraße, Lλ, L数, LDanach, LÄußeres',
    DeclaredNames(Reader, 'NaSumme'));
  Assert.AreEqual('AÖffnung, AZweiter, Result, LÖl', DeclaredNames(Reader, 'NaSchnell'),
    'The records of a routine compiled with optimisation');
  Assert.AreEqual('ASeed, LBeleg, LMaß, LÄnderung', DeclaredNames(Reader, 'NonAsciiProbe'));
  Assert.AreEqual('A€, Result, L☺', DeclaredNames(Reader, 'NaZeichen'));

  Summe := ProcOf(Reader, 'NaSumme');
  for var Local: TRsmLocal in Summe.Locals do
    if Local.Name = 'LÄußeres' then
      Assert.IsTrue(Local.BlockScoped, 'The inline variable is marked as one')
    else if Local.Name = 'ARaumbücher' then
      Assert.IsTrue((Local.Form and TRsmLocalForm.ASSIGNABLE) = 0, 'A const parameter is not assignable')
    else if Local.Name = 'AAufmaßbeleg' then
      Assert.IsTrue((Local.Form and TRsmLocalForm.ASSIGNABLE) <> 0, 'A value parameter is assignable');
end;

/// <summary>
///   A routine whose own name has such a letter is read like any other:
///   it is found by its name, has its parameters and locals, and has its
///   address. The routine in front of it ends where it begins -- while
///   the routine was not read, its code counted as code of that one, and
///   a pause in it showed the locals of the wrong routine.
/// </summary>
procedure TNonAsciiNameTests.DoTestRoutineWithSuchAName(AUse64Bit: Boolean);
var
  Before : TRsmProc;
  Index  : Integer;
  Reader : TRsmReader;
  Routine: TRsmProc;
begin
  Reader := SharedRsmReader(ExePath(AUse64Bit));
  Assert.AreEqual('Self, AAufmaß, AÄnderung, Result, LGeprüft', DeclaredNames(Reader, 'TNaBeleg.Prüfe'));
  Routine := ProcOf(Reader, 'TNaBeleg.Prüfe');
  Assert.IsTrue(Routine.SegmentOffset <> 0, 'The routine has an address');
  Index := Reader.FindProcContaining(Routine.SegmentOffset);
  Assert.IsTrue(Index >= 0, 'The address of the routine belongs to a routine');
  Assert.AreEqual('TNaBeleg.Prüfe', Reader.Procs[Index].Name, 'The routine at its own address');
  Assert.AreEqual(Index, Reader.FindMethodProc('TNaBeleg', FixtureUnit, 'Prüfe'), 'Found as a method of its class');
  Assert.AreEqual(Index, Reader.FindMethodProc('tnabeleg', FixtureUnit, 'PRÜFE'),
    'Found in another case of the letters, as the compiler finds it');
  Assert.AreEqual(Index, Reader.FindProcByName('tnabeleg.prüfe'), 'Found by its whole name in another case');

  Before := ProcOf(Reader, 'NaSumme');
  Assert.IsTrue(Before.SegmentOffset + Before.Size <= Routine.SegmentOffset,
    Format('NaSumme (%x, %d bytes) reaches into the routine behind it (%x)',
      [Before.SegmentOffset, Before.Size, Routine.SegmentOffset]));

  for var Local: TRsmLocal in Routine.Locals do
    if Local.Name = 'AÄnderung' then
      Assert.IsTrue(Local.ByReference, 'The var parameter is passed by reference');
end;

/// <summary>
///   Types, their parts and a unit variable with such names: a record
///   and its fields, an enumeration and its constants, the fields and
///   the property of a class.
/// </summary>
procedure TNonAsciiNameTests.DoTestTypesAndVariables(AUse64Bit: Boolean);
var
  ClassIdx  : Integer;
  DerivedIdx: Integer;
  Enum     : TRsmEnumDef;
  Found    : Integer;
  Member   : TRsmClassMember;
  Names    : String;
  Reader   : TRsmReader;
  RecordIdx: Integer;
begin
  Reader := SharedRsmReader(ExePath(AUse64Bit));

  // A record is found by its name alone: it is not listed with a unit.
  RecordIdx := Reader.FindClassByName('TNaMaß');
  Assert.IsTrue(RecordIdx >= 0, 'The record TNaMaß is known');
  Assert.AreEqual(Ord(skRecord), Ord(Reader.Classes[RecordIdx].Kind));
  Assert.IsTrue(Reader.FindClassMember(RecordIdx, 'NaLänge', Member), 'TNaMaß.NaLänge');
  Assert.AreEqual(0, Integer(Member.Offset));
  Assert.IsTrue(Reader.FindClassMember(RecordIdx, 'NaBreite', Member), 'TNaMaß.NaBreite');
  Assert.AreEqual(4, Integer(Member.Offset));
  // In another case of the letters.
  Assert.AreEqual(RecordIdx, Reader.FindClassByName('TNAMAß'), 'TNAMAß');
  Assert.IsTrue(Reader.FindClassMember(RecordIdx, 'NALÄNGE', Member), 'TNaMaß.NALÄNGE');
  Assert.AreEqual(0, Integer(Member.Offset));

  ClassIdx := Reader.FindClassByName('TNaBeleg', FixtureUnit);
  Assert.IsTrue(ClassIdx >= 0, 'The class TNaBeleg is known');
  Names := '';
  for var Field: TRsmClassMember in Reader.Classes[ClassIdx].Members do
    Names := Names + Field.Name + ' ';
  Assert.AreEqual('FNaMenge FNaStraße FNaGröße FNaPrüfer ', Names, 'The fields of TNaBeleg');
  Names := '';
  for var Prop: TRsmClassProperty in Reader.Classes[ClassIdx].Properties do
    Names := Names + Prop.Name + ' ';
  Assert.AreEqual('NaStraße ', Names, 'The property of TNaBeleg');

  DerivedIdx := Reader.FindClassByName('TNaÄnderung', FixtureUnit);
  Assert.IsTrue(DerivedIdx >= 0, 'The class TNaÄnderung is known');
  Assert.AreEqual(ClassIdx, Reader.ParentOf(DerivedIdx), 'TNaÄnderung descends from TNaBeleg');
  Assert.IsTrue(Reader.FindClassMember(DerivedIdx, 'FNaZusatz', Member), 'TNaÄnderung.FNaZusatz');
  Assert.IsTrue(Reader.FindClassByName('TNaPrüfer', FixtureUnit) >= 0, 'The class TNaPrüfer is known');
  // The id of its registry entry, under the name in either case.
  Assert.IsTrue(Reader.FindTypeIdByName('TNaÄnderung') <> 0, 'The registry entry of TNaÄnderung');
  Assert.AreEqual(Reader.FindTypeIdByName('TNaÄnderung'), Reader.FindTypeIdByName('tnaänderung'),
    'The registry entry in another case of the letters');
  Assert.IsTrue(Reader.FindClassByName('INaPrüfer') >= 0, 'The interface INaPrüfer is known');
  Assert.AreEqual(Reader.FindClassByName('INaPrüfer'), Reader.FindClassByName('inaPRÜFER'),
    'The interface in another case of the letters');

  Found := 0;
  for var Candidate: TRsmEnumDef in Reader.EnumDefs do
    if Candidate.TypeName = 'TNaGröße' then
    begin
      Inc(Found);
      Enum := Candidate;
    end;
  Assert.AreEqual(1, Found, 'The enumeration TNaGröße is known, once');
  Names := '';
  for var Element: TRsmEnumElement in Enum.Elements do
    Names := Names + Format('%s=%d ', [Element.Name, Element.Ordinal]);
  Assert.AreEqual('ngKlein=0 ngGroß=1 ngRiesig=2 ', Names, 'The constants of TNaGröße');

  Found := 0;
  for var Variable: TRsmUnitVariable in Reader.UnitVariables do
    if Variable.Name = 'GNaZähler' then
    begin
      Inc(Found);
      Assert.IsTrue(Variable.Address <> 0, 'The unit variable has an address');
    end;
  Assert.AreEqual(1, Found, 'The unit variable GNaZähler is known, once');
end;

/// <summary>
///   The .map file is written as UTF-8 as well: a routine with such a
///   name is found in it by that name, at the address the .rsm file
///   gives it, and an address in the routine is named with it.
/// </summary>
procedure TNonAsciiNameTests.DoTestMapFile(AUse64Bit: Boolean);
var
  Address: UInt64;
  Map    : TMapFileParser;
  Reader : TRsmReader;
begin
  Reader := SharedRsmReader(ExePath(AUse64Bit));
  Map := TMapFileParser.Create(ChangeFileExt(ExePath(AUse64Bit), '.map'));
  try
    Address := Map.VAFromUnitAndProcName(FixtureUnit, 'TNaBeleg.Prüfe');
    Assert.IsTrue(Address <> 0, 'The .map file knows the routine by its name');
    Assert.AreEqual(UInt64(ProcOf(Reader, 'TNaBeleg.Prüfe').SegmentOffset), Address,
      'The .rsm file and the .map file agree on its address');
    Assert.IsTrue(Map.ProcNameFromAddr(Address + 1).EndsWith('TNaBeleg.Prüfe'),
      'An address in the routine is named: ' + Map.ProcNameFromAddr(Address + 1));
    Assert.AreEqual(Address, Map.VAFromUnitAndProcName(FixtureUnit, 'tnabeleg.PRÜFE'),
      'Found in another case of the letters');
  finally
    Map.Free;
  end;
end;

/// <summary>
///   At a pause the names are what the user types: every parameter and
///   local is listed and evaluated under its name, in any case of the
///   letters -- as the compiler takes them --, through a record and
///   through Self, and the routine of the pause is named by its name.
/// </summary>
procedure TNonAsciiNameTests.DoTestLive(AUse64Bit, AUseTd32: Boolean);
const
  RaiseSwitch = 'DPT_NA_EXCEPTIONS';
var
  Debugger : TDebugger;
  Described: String;
  Hint     : String;
  Ignored  : Integer;
  Locals   : TArray<TLocalVar>;
  Picked   : String;
  Stack    : TArray<TStackFrame>;
begin
  FUse64Bit := AUse64Bit;
  // The fixture raises its two exceptions only for this test; the
  // debugged program inherits the variable.
  SetEnvironmentVariable(RaiseSwitch, '1');
  Debugger := nil;
  try
    Debugger := StartSession(AUseTd32, ['Summe', 'Methode', 'Schnell', 'Zeichen']);
    WaitForMarker(Debugger, 'Summe');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AAufmaßbeleg', False, IntBytes(Seed, 4));
    ExpectLocal(Locals, 'ARaumbücher', False, nil);
    ExpectLocal(Locals, 'AGröße', False, IntBytes(1, 1));
    ExpectLocal(Locals, 'ALetzter', False, IntBytes(Seed + 3, 4));
    ExpectLocal(Locals, 'LÜbertrag', False, IntBytes(Seed + 1, 4));
    ExpectLocal(Locals, 'Lλ', False, IntBytes((Seed + 1) * 2, 4));
    ExpectLocal(Locals, 'L数', False, IntBytes((Seed + 2) * 3, 4));
    ExpectLocal(Locals, 'LDanach', False, IntBytes(Seed + 10, 4));
    ExpectLocal(Locals, 'LÄußeres', False, IntBytes(Seed + 2, 4));
    Expect(Debugger, 'AAufmaßbeleg', IntToStr(Seed), 'int');
    Expect(Debugger, 'ARaumbücher', 'Raumbücher', 'string');
    Expect(Debugger, 'AGröße', 'ngGroß (1)', 'enum');
    Expect(Debugger, 'AMaß.NaLänge', IntToStr(Seed + 1), 'int');
    Expect(Debugger, 'AMaß.NaBreite', IntToStr(Seed + 2), 'int');
    Expect(Debugger, 'ALetzter', IntToStr(Seed + 3), 'int');
    Expect(Debugger, 'LÜbertrag', IntToStr(Seed + 1), 'int');
    Expect(Debugger, 'LStraße', 'Raumbücherß', 'string');
    Expect(Debugger, 'Lλ', IntToStr((Seed + 1) * 2), 'int');
    Expect(Debugger, 'L数', IntToStr((Seed + 2) * 3), 'int');
    Expect(Debugger, 'LDanach', IntToStr(Seed + 10), 'int');
    Expect(Debugger, 'LÄußeres', IntToStr(Seed + 2), 'int');
    Expect(Debugger, 'GNaZähler', IntToStr(Seed + 4), 'int');
    // The compiler does not tell the case of letters apart, of these
    // neither.
    Expect(Debugger, 'lübertrag', IntToStr(Seed + 1), 'int');
    Expect(Debugger, 'läußeres', IntToStr(Seed + 2), 'int');
    Expect(Debugger, 'LΛ', IntToStr((Seed + 1) * 2), 'int');
    Expect(Debugger, 'amaß.nalänge', IntToStr(Seed + 1), 'int');
    Expect(Debugger, 'gnaZÄHLER', IntToStr(Seed + 4), 'int');
    ExpectNoMismatch('NaSumme');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Methode');
    Stack := Debugger.GetStackTrace(Debugger.LastThreadHit);
    if not Stack[0].ProcedureName.EndsWith('TNaBeleg.Prüfe') then
      FMismatches.Add('The routine of the pause is named ' + Stack[0].ProcedureName);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AAufmaß', False, IntBytes(Seed + 7, 4));
    ExpectLocal(Locals, 'AÄnderung', True, IntBytes(Seed + 6 + Seed + 7 + Seed + 5, 4));
    ExpectLocal(Locals, 'LGeprüft', False, IntBytes(Seed + 7 + Seed + 5, 4));
    Expect(Debugger, 'AAufmaß', IntToStr(Seed + 7), 'int');
    Expect(Debugger, 'AÄnderung', IntToStr(Seed + 6 + Seed + 7 + Seed + 5), 'int');
    Expect(Debugger, 'LGeprüft', IntToStr(Seed + 7 + Seed + 5), 'int');
    Expect(Debugger, 'Self.FNaMenge', IntToStr(Seed + 5), 'int');
    Expect(Debugger, 'Self.FNaStraße', 'Hauptstraße', 'string');
    Expect(Debugger, 'Self.NaStraße', 'Hauptstraße', 'string');
    Expect(Debugger, 'Self.FNaGröße', 'ngRiesig (2)', 'enum');
    Expect(Debugger, 'FNaStraße', 'Hauptstraße', 'string');
    Expect(Debugger, 'self.fnastraße', 'Hauptstraße', 'string');
    Expect(Debugger, 'self.nastraße', 'Hauptstraße', 'string');
    Expect(Debugger, 'aänderung', IntToStr(Seed + 6 + Seed + 7 + Seed + 5), 'int');
    // The instance is a TNaÄnderung, declared as a TNaBeleg: the name of
    // its class comes from the running program, and with it the field
    // only that class has.
    ExpectStart(Debugger, 'Self', 'TNaÄnderung @ ');
    Expect(Debugger, 'Self.FNaZusatz', IntToStr(Seed + 10), 'int');
    // A property of that class is in no declaration the routine knows.
    Expect(Debugger, 'Self.NaZusätzlich', IntToStr(Seed + 10), 'int');
    Expect(Debugger, 'self.naZUSÄTZLICH', IntToStr(Seed + 10), 'int');
    // An interface reference, read as an object, is named by the class
    // behind it.
    Picked := 'object';
    Described := Evaluated(Debugger, 'Self.FNaPrüfer', Picked, Hint);
    if not Described.Contains('implemented by TNaPrüfer @ ') then
      FMismatches.Add(Format('Self.FNaPrüfer: expected the class TNaPrüfer in "%s" (as %s) %s',
        [Described, Picked, Hint]));
    ExpectNoMismatch('TNaBeleg.Prüfe');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Schnell');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AÖffnung', False, nil);
    ExpectLocal(Locals, 'LÖl', False, nil);
    Expect(Debugger, 'LÖl', IntToStr((Seed + 8) * 3 + Seed + 9), 'int');
    Expect(Debugger, 'AÖffnung', IntToStr(Seed + 8), 'int');
    Expect(Debugger, 'löl', IntToStr((Seed + 8) * 3 + Seed + 9), 'int');
    ExpectNoMismatch('NaSchnell');

    // The fixture raises ENaGrößer and then ENaÜberlauf before the next
    // pause. The second one is ignored, named in another case of the
    // letters; the first one is ignored and taken off the list again.
    // So the last exception the debugger saw is the first one.
    Ignored := Length(Debugger.GetIgnoredExceptions);
    Debugger.IgnoreException('enaüberlauf');
    Debugger.IgnoreException('ENAÜBERLAUF');
    Assert.AreEqual(Ignored + 1, Integer(Length(Debugger.GetIgnoredExceptions)), 'One class, named twice');
    Debugger.IgnoreException('ENaGrößer');
    Debugger.UnignoreException('ENAGRÖßER');
    Assert.AreEqual(Ignored + 1, Integer(Length(Debugger.GetIgnoredExceptions)), 'Taken off the list in another case');

    // A character that is no letter: the compiler takes it as part of a
    // name, so it is read as one.
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Zeichen');
    Assert.AreEqual('ENaGrößer', Debugger.LastExceptionClassName, 'The last exception that was not ignored');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'A€', False, IntBytes(Seed, 4));
    ExpectLocal(Locals, 'L☺', False, IntBytes(Seed + 1, 4));
    Expect(Debugger, 'A€', IntToStr(Seed), 'int');
    Expect(Debugger, 'L☺', IntToStr(Seed + 1), 'int');
    ExpectNoMismatch('NaZeichen');
  finally
    SetEnvironmentVariable(RaiseSwitch, nil);
    Debugger.Free;
  end;
end;

/// <summary>
///   The TD32 information of the 32-bit program spells names as UTF-8
///   too: its reader gives the parameters and locals, the record and its
///   field under the names of the source.
/// </summary>
procedure TNonAsciiNameTests.TestTd32Names32;
var
  Member: TTd32ClassMember;
  Names : String;
  Proc  : Integer;
  Td32  : TTd32Reader;
begin
  Td32 := TTd32Reader.Create;
  try
    Td32.LoadFromFile(ExePath(False));
    Proc := Td32.FindProcContaining(ProcOf(SharedRsmReader(ExePath(False)), 'NaSumme').SegmentOffset);
    Assert.IsTrue(Proc >= 0, 'The TD32 information knows the routine');
    Names := ' ';
    for var Local: TTd32Local in Td32.Procs[Proc].Locals do
      Names := Names + Local.Name + ' ';
    for var Name: String in TArray<String>.Create('AAufmaßbeleg', 'ARaumbücher', 'LÜbertrag', 'Lλ', 'L数', 'LDanach') do
      Assert.IsTrue(Names.Contains(' ' + Name + ' '), Name + ' is missing in:' + Names);
    Assert.IsTrue(Td32.FindClassMember('TNaMaß', 'NaLänge', Member), 'TNaMaß.NaLänge');
    Assert.IsTrue(Td32.FindClassMember('tnamaß', 'NALÄNGE', Member), 'In another case of the letters');
  finally
    Td32.Free;
  end;
end;

/// <summary>
///   What counts as a character of a name beyond ASCII: a well-formed
///   UTF-8 sequence of two or three bytes. The compiler takes no character
///   outside the Basic Multilingual Plane into a name (error E2038), so a
///   sequence of four bytes is none; nor is a longer form of a shorter
///   character, half of a surrogate pair, or a sequence the name ends in.
///   The length byte of a name counts bytes, and so does the cap.
/// </summary>
procedure TNonAsciiNameTests.TestBytesOfAName;

  function CharLen(const ABytes: array of Byte; ALimit: Integer = -1): Integer;
  begin
    if ALimit < 0 then
      ALimit := Length(ABytes);
    Result := RsmNameCharLen(@ABytes[0], ALimit, 0);
  end;

  function Identifier(const ABytes: array of Byte; AMaxLen: Integer; out AName: String): Boolean;
  begin
    Result := RsmReadIdentifier(@ABytes[0], Length(ABytes), 0, AMaxLen, AName);
  end;

var
  Name: String;
begin
  Assert.AreEqual(2, CharLen([$C3, $BC, $00]), 'U+00FC');
  Assert.AreEqual(2, CharLen([$CE, $BB, $00]), 'U+03BB');
  Assert.AreEqual(3, CharLen([$E6, $95, $B0, $00]), 'U+6570');
  Assert.AreEqual(3, CharLen([$E2, $82, $AC, $00]), 'U+20AC, no letter');
  Assert.AreEqual(0, CharLen([$E6, $95, $41, $00]), 'No continuation byte at the end');
  Assert.AreEqual(0, CharLen([$41, $42, $00]), 'ASCII is not counted here');
  Assert.AreEqual(0, CharLen([$BC, $BC, $00]), 'A continuation byte alone');
  Assert.AreEqual(0, CharLen([$C3, $41, $00]), 'No continuation byte behind the first');
  Assert.AreEqual(0, CharLen([$C0, $80, $00]), 'A longer form of U+0000');
  Assert.AreEqual(0, CharLen([$C1, $BF, $00]), 'A longer form of U+007F');
  Assert.AreEqual(0, CharLen([$E0, $9F, $BF, $00]), 'A longer form of U+07FF');
  Assert.AreEqual(3, CharLen([$E0, $A0, $80, $00]), 'U+0800, the first of three bytes');
  Assert.AreEqual(3, CharLen([$ED, $9F, $BF, $00]), 'U+D7FF, the last in front of the surrogates');
  Assert.AreEqual(0, CharLen([$ED, $A0, $80, $00]), 'U+D800, half of a surrogate pair');
  Assert.AreEqual(3, CharLen([$EF, $BF, $BD, $00]), 'U+FFFD');
  Assert.AreEqual(0, CharLen([$F0, $90, $90, $80, $00]), 'U+10400, a letter outside the plane');
  Assert.AreEqual(0, CharLen([$C3, $BC, $00], 1), 'The name ends in the sequence');
  Assert.AreEqual(0, CharLen([$E6, $95, $B0, $00], 2), 'The name ends in the sequence');

  Assert.IsTrue(Identifier([7, $54, $4E, $61, $4D, $61, $C3, $9F, $66], 254, Name));
  Assert.AreEqual('TNaMaß', Name, 'Seven bytes, six characters');
  Assert.IsTrue(Identifier([4, $4C, $E6, $95, $B0, $66], 254, Name));
  Assert.AreEqual('L数', Name);
  Assert.IsFalse(Identifier([5, $4C, $F0, $90, $90, $80, $66], 254, Name), 'A character of four bytes');
  Assert.IsFalse(Identifier([3, $4C, $C3, $41, $66], 254, Name), 'Half a character');
  Assert.IsFalse(Identifier([2, $4C, $C3, $BC, $66], 254, Name), 'The length cuts a character in two');
  Assert.IsFalse(Identifier([7, $54, $4E, $61, $4D, $61, $C3, $9F, $66], 6, Name), 'The cap counts bytes');
  Assert.IsTrue(Identifier([7, $54, $4E, $61, $4D, $61, $C3, $9F, $66], 7, Name));
end;

procedure TNonAsciiNameTests.TestParamsAndLocals32;
begin
  DoTestParamsAndLocals(False);
end;

procedure TNonAsciiNameTests.TestRoutineWithSuchAName32;
begin
  DoTestRoutineWithSuchAName(False);
end;

procedure TNonAsciiNameTests.TestTypesAndVariables32;
begin
  DoTestTypesAndVariables(False);
end;

procedure TNonAsciiNameTests.TestMapFile32;
begin
  DoTestMapFile(False);
end;

procedure TNonAsciiNameTests.TestLive32;
begin
  DoTestLive(False, True);
end;

procedure TNonAsciiNameTests.TestLiveRsmOnly32;
begin
  DoTestLive(False, False);
end;

{$IFDEF CPUX64}
procedure TNonAsciiNameTests.TestParamsAndLocals64;
begin
  DoTestParamsAndLocals(True);
end;

procedure TNonAsciiNameTests.TestRoutineWithSuchAName64;
begin
  DoTestRoutineWithSuchAName(True);
end;

procedure TNonAsciiNameTests.TestTypesAndVariables64;
begin
  DoTestTypesAndVariables(True);
end;

procedure TNonAsciiNameTests.TestMapFile64;
begin
  DoTestMapFile(True);
end;

procedure TNonAsciiNameTests.TestLive64;
begin
  DoTestLive(True, True);
end;

procedure TNonAsciiNameTests.TestLiveRsmOnly64;
begin
  DoTestLive(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TNonAsciiNameTests);

end.
