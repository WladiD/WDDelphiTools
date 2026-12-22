// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.Parents;

// The parent of a class (TRsmClassInfo.ParentName, TRsmReader.ParentOf).
// It is the parent the definition of the class names (DPT.Rsm.Format.md,
// type definitions of a unit), followed to the unit that declares it --
// not a class whose fields happen to end where the fields of the class
// begin.
//
// What the parents must be is read from the source of the fixture
// program: every "TName = class(TParent)" of DebugTarget.dpr and of the
// units it uses is compared with the symbol file. Classes of the
// run-time library, generic classes, classes of captured variables and
// old-style objects are pinned by name.
//
// The fixture units DebugTarget.Parents and DebugTarget.Parents.Other
// declare classes of one name with different parents. Each is a struct
// of its own, told apart by the unit that declares it
// (TRsmClassInfo.UnitName). Their breakpoint lines carry a
// "// PA-BP: <name>" marker comment; the values follow from the seeds
// DebugTarget.dpr passes to the two probes.

interface

uses

  System.Classes,
  System.Generics.Collections,
  System.RegularExpressions,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader;

type

  [TestFixture]
  TRsmParentTests = class
  private
    FMismatches: TStringList;
    FReader32  : TRsmReader;
    FReader64  : TRsmReader;
    FUse64Bit  : Boolean;
    function  Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
    function  ExePath(AUse64Bit: Boolean): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectDeclined(ADebugger: TDebugger; const AName: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(const AFile, AMarker: String): Integer;
    function  Reader(AUse64Bit: Boolean): TRsmReader;
    function  StructsNamed(AReader: TRsmReader; const AName: String): Integer;
    procedure WaitForMarker(ADebugger: TDebugger; const AFile, AMarker: String);
    procedure DoTestParentsMatchTheSource(AUse64Bit: Boolean);
    procedure DoTestParentsByName(AUse64Bit: Boolean);
    procedure DoTestEveryParentIsAnAncestor(AUse64Bit: Boolean);
    procedure DoTestMembersThroughTheParents(AUse64Bit: Boolean);
    procedure DoTestPropertiesThroughTheParents(AUse64Bit: Boolean);
    procedure DoTestClassesOfOneName(AUse64Bit: Boolean);
    procedure DoTestEveryClassHasItsUnit(AUse64Bit: Boolean);
    procedure DoTestClassesOfOneNameLive(AUse64Bit, AUseTd32: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestParentsMatchTheSource32;
    [Test]
    procedure TestParentsByName32;
    [Test]
    procedure TestEveryParentIsAnAncestor32;
    [Test]
    procedure TestMembersThroughTheParents32;
    [Test]
    procedure TestPropertiesThroughTheParents32;
    [Test]
    procedure TestClassesOfOneName32;
    [Test]
    procedure TestEveryClassHasItsUnit32;
    [Test]
    procedure TestClassesOfOneNameLive32;
    [Test]
    procedure TestClassesOfOneNameLiveRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestParentsMatchTheSource64;
    [Test]
    procedure TestParentsByName64;
    [Test]
    procedure TestEveryParentIsAnAncestor64;
    [Test]
    procedure TestMembersThroughTheParents64;
    [Test]
    procedure TestPropertiesThroughTheParents64;
    [Test]
    procedure TestClassesOfOneName64;
    [Test]
    procedure TestEveryClassHasItsUnit64;
    [Test]
    procedure TestClassesOfOneNameLive64;
    [Test]
    procedure TestClassesOfOneNameLiveRsmOnly64;
{$ENDIF}
  end;

implementation

const
  ProgramFile = 'DebugTarget.dpr';
  // The declarations of the fixture sources that can be compared: at
  // least this many, so that a parser that finds nothing does not pass.
  MinCompared = 40;
  // The fixture units with the classes of one name, and the arguments
  // DebugTarget.dpr passes to ParentsProbe and ParentsOtherProbe. The
  // TPaUser is created with OtherSeed + 10.
  FirstFile      = 'DebugTarget.Parents.pas';
  OtherFile      = 'DebugTarget.Parents.Other.pas';
  FirstUnit      = 'DebugTarget.Parents';
  OtherUnit      = 'DebugTarget.Parents.Other';
  FirstSeed      = 300;
  OtherSeed      = 330;
  UserSeed       = OtherSeed + 10;
  PairName       = 'TPaPair<System.Integer>';
  PauseTimeoutMs = 10000;

{ TRsmParentTests }

procedure TRsmParentTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
  FReader32 := nil;
  FReader64 := nil;
end;

procedure TRsmParentTests.TearDownFixture;
begin
  FreeAndNil(FReader32);
  FreeAndNil(FReader64);
  FreeAndNil(FMismatches);
end;

/// <summary>
///   The line of the fixture unit <paramref name="AFile"/> that ends with
///   the marker comment "// PA-BP: <paramref name="AMarker"/>".
/// </summary>
function TRsmParentTests.MarkerLine(const AFile, AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// PA-BP: ' + AMarker;
  Source := ExpandFileName(ExtractFilePath(ExePath(FUse64Bit)) + '..\' + AFile);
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
///   Waits for the pause and checks that it is on the marker's line.
/// </summary>
procedure TRsmParentTests.WaitForMarker(ADebugger: TDebugger; const AFile, AMarker: String);
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AFile, AMarker), Stack[0].LineNumber, 'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   The value evaluate shows for <paramref name="AName"/>; an empty
///   <paramref name="AHint"/> says that it was read.
/// </summary>
function TRsmParentTests.Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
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

procedure TRsmParentTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint.Substring(0, 60) + '>';
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
end;

procedure TRsmParentTests.ExpectDeclined(ADebugger: TDebugger; const AName: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s: expected to be declined, got "%s"', [AName, Actual]));
end;

procedure TRsmParentTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

function TRsmParentTests.ExePath(AUse64Bit: Boolean): String;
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
function TRsmParentTests.Reader(AUse64Bit: Boolean): TRsmReader;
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

function TRsmParentTests.StructsNamed(AReader: TRsmReader; const AName: String): Integer;
begin
  Result := 0;
  for var I: Integer := 0 to AReader.Classes.Count - 1 do
    if SameText(AReader.Classes[I].Name, AName) then
      Inc(Result);
end;

/// <summary>
///   Every class and old-style object the fixture sources declare has a
///   struct of its own, with the unit that declares it, and that struct
///   has the declared parent. The sources are DebugTarget.dpr and the
///   DebugTarget.* units of its uses clause; a declaration is a line
///   "Name = class(Parent, ...)" or "Name = object(Parent)", and a class
///   without parentheses has TObject. A name two of the sources declare
///   is two structs.
///   Left out: forward declarations, class references and helpers,
///   generic classes and generic parents (TestParentsByName), a name one
///   source declares more than once, a class the file has no struct of
///   (a class declared inside another is named with the outer one there)
///   -- unless a second source declares the name, which is what this
///   test is about -- and a parent the file has no struct of.
/// </summary>
procedure TRsmParentTests.DoTestParentsMatchTheSource(AUse64Bit: Boolean);
var
  ClsIdx    : Integer;
  Compared  : Integer;
  Declared  : TDictionary<String, String>;
  Dir       : String;
  Key       : String;
  Line      : String;
  Lines     : TStringList;
  M         : TMatch;
  Mismatches: TStringList;
  Name      : String;
  Parent    : String;
  Parts     : TArray<String>;
  PerName   : TDictionary<String, Integer>;
  R         : TRsmReader;
  Rest      : String;
  Sources   : TStringList;
  Twice     : TDictionary<String, Boolean>;
  Twins     : Integer;
  UnitName  : String;
begin
  R := Reader(AUse64Bit);
  Dir := ExtractFilePath(ExePath(AUse64Bit)) + '..\';
  Declared := TDictionary<String, String>.Create;
  PerName := TDictionary<String, Integer>.Create;
  Twice := TDictionary<String, Boolean>.Create;
  Sources := TStringList.Create;
  Lines := TStringList.Create;
  Mismatches := TStringList.Create;
  try
    Sources.Add(ProgramFile);
    Lines.LoadFromFile(Dir + ProgramFile);
    for M in TRegEx.Matches(Lines.Text, '\bDebugTarget(\.\w+)+') do
      if FileExists(Dir + M.Value + '.pas') and (Sources.IndexOf(M.Value + '.pas') < 0) then
        Sources.Add(M.Value + '.pas');
    Assert.IsTrue(Sources.Count > 10, 'only ' + IntToStr(Sources.Count) + ' fixture sources found');

    for var S: String in Sources do
    begin
      UnitName := ChangeFileExt(S, '');
      Lines.LoadFromFile(Dir + S);
      for var L: Integer := 0 to Lines.Count - 1 do
      begin
        Line := Lines[L];
        if Line.IndexOf('//') >= 0 then
          Line := Line.Substring(0, Line.IndexOf('//'));
        M := TRegEx.Match(Line,
          '^\s*(\w+)\s*=\s*(class|object)\b\s*(?:abstract\b|sealed\b)?\s*(\(([^)]*)\))?\s*(.*)$', [roIgnoreCase]);
        if not M.Success then Continue;
        Name := M.Groups[1].Value;
        Rest := M.Groups[5].Value.Trim;
        if Rest.StartsWith('of ', True) or Rest.StartsWith('helper', True) then Continue;
        if M.Groups[3].Value = '' then
        begin
          if Rest.StartsWith(';') then Continue; // forward declaration
          if SameText(M.Groups[2].Value, 'class') then
            Parent := 'TObject'
          else
            Parent := '';
        end
        else
        begin
          Parent := M.Groups[4].Value.Split([','])[0].Trim;
          if Parent.Contains('<') then Continue;
          if Parent.LastIndexOf('.') >= 0 then
            Parent := Parent.Substring(Parent.LastIndexOf('.') + 1);
        end;
        Key := LowerCase(UnitName + '|' + Name);
        if Declared.ContainsKey(Key) then
          Twice.AddOrSetValue(Key, True)
        else
        begin
          Declared.Add(Key, UnitName + '|' + Name + '|' + Parent);
          if PerName.ContainsKey(LowerCase(Name)) then
            PerName[LowerCase(Name)] := PerName[LowerCase(Name)] + 1
          else
            PerName.Add(LowerCase(Name), 1);
        end;
      end;
    end;

    Compared := 0;
    Twins := 0;
    for var Pair: TPair<String, String> in Declared do
    begin
      if Twice.ContainsKey(Pair.Key) then Continue;
      Parts := Pair.Value.Split(['|']);
      UnitName := Parts[0];
      Name := Parts[1];
      Parent := Parts[2];
      ClsIdx := R.FindClassByName(Name, UnitName);
      if PerName[LowerCase(Name)] > 1 then
      begin
        Inc(Twins);
        if ClsIdx < 0 then
        begin
          Mismatches.Add(Format('%s of %s: no struct', [Name, UnitName]));
          Continue;
        end;
        if StructsNamed(R, Name) <> PerName[LowerCase(Name)] then
          Mismatches.Add(Format('%s: declared in %d sources, %d structs',
            [Name, PerName[LowerCase(Name)], StructsNamed(R, Name)]));
      end;
      if ClsIdx < 0 then Continue;
      if not SameText(R.Classes[ClsIdx].UnitName, UnitName) then
        Mismatches.Add(Format('%s of %s: the struct has the unit "%s"', [Name, UnitName, R.Classes[ClsIdx].UnitName]));
      if (Parent <> '') and (StructsNamed(R, Parent) = 0) then Continue;
      Inc(Compared);
      if not SameText(R.Classes[ClsIdx].ParentName, Parent) then
        Mismatches.Add(Format('%s of %s: declared with "%s", the file says "%s"',
          [Name, UnitName, Parent, R.Classes[ClsIdx].ParentName]));
    end;
    Mismatches.Sort;
    Assert.IsTrue(Compared >= MinCompared,
      Format('only %d declarations of the fixture sources could be compared', [Compared]));
    Assert.IsTrue(Twins >= 2, 'the fixture sources declare no name in two units');
    Assert.AreEqual(0, Mismatches.Count,
      Format('%d of %d differ from the source: %s', [Mismatches.Count, Compared, Mismatches.CommaText]));
  finally
    Mismatches.Free;
    Lines.Free;
    Sources.Free;
    Twice.Free;
    PerName.Free;
    Declared.Free;
  end;
end;

/// <summary>
///   Parents the source comparison leaves out, by name: classes of the
///   run-time library, whose parent is declared in another unit; a class
///   whose parent is an instance of a generic class, and that instance; a
///   class declared inside another; old-style objects; and the classes of
///   captured variables, which all derive from TInterfacedObject.
/// </summary>
procedure TRsmParentTests.DoTestParentsByName(AUse64Bit: Boolean);
const
  Expected: array[0..19, 0..1] of String = (
    ('TObject', ''),
    ('TPersistent', 'TObject'),
    ('TComponent', 'TPersistent'),
    ('TStrings', 'TPersistent'),
    ('TStringList', 'TStrings'),
    ('TInterfacedObject', 'TObject'),
    ('Exception', 'TObject'),
    ('TIsComp', 'TComponent'),
    // Descendants of TComponent in the program file, one without a
    // field of its own.
    ('TMyComp', 'TComponent'),
    ('TEmptyChild', 'TComponent'),
    ('TIsGenChild', 'TIsGen<System.Integer>'),
    ('TIsGen<System.Integer>', 'TObject'),
    ('TIsOuter.TIsInner', 'TObject'),
    ('TIsOld', 'TIsOldBase'),
    ('TIsOldBase', ''),
    ('TPaBase', 'TObject'),
    ('TPaTwin', 'TPaBase'),
    ('TPaFirstChild', 'TPaTwin'),
    ('TPaOtherBase', 'TObject'),
    ('TPaUser', 'TObject'));
var
  Closures  : Integer;
  ClsIdx    : Integer;
  Mismatches: TStringList;
  R         : TRsmReader;
begin
  R := Reader(AUse64Bit);
  Mismatches := TStringList.Create;
  try
    for var E: Integer := Low(Expected) to High(Expected) do
    begin
      ClsIdx := R.FindClassByName(Expected[E, 0]);
      if ClsIdx < 0 then
        Mismatches.Add(Expected[E, 0] + ': no struct')
      else if not SameText(R.Classes[ClsIdx].ParentName, Expected[E, 1]) then
        Mismatches.Add(Format('%s: expected "%s", got "%s"',
          [Expected[E, 0], Expected[E, 1], R.Classes[ClsIdx].ParentName]));
    end;
    Closures := 0;
    for var I: Integer := 0 to R.Classes.Count - 1 do
      if RsmIsClosureClassName(R.Classes[I].Name) then
      begin
        Inc(Closures);
        if not SameText(R.Classes[I].ParentName, 'TInterfacedObject') then
          Mismatches.Add(Format('%s: expected "TInterfacedObject", got "%s"',
            [R.Classes[I].Name, R.Classes[I].ParentName]));
      end;
    Assert.IsTrue(Closures > 20, Format('only %d classes of captured variables', [Closures]));
    Assert.AreEqual(0, Mismatches.Count, Mismatches.CommaText);
  finally
    Mismatches.Free;
  end;
end;

/// <summary>
///   What holds for every struct of the file: the parent is a struct of
///   the same kind -- a class has a class, an old-style object, which is
///   listed as a record, has one of those -- ParentOf and ParentName say
///   the same, and following the parents ends: no struct is its own
///   ancestor. A class of captured variables is never a parent. Nearly
///   every class has a parent; only TObject and the few the file has no
///   definition of (helpers, which are no classes) have none.
/// </summary>
procedure TRsmParentTests.DoTestEveryParentIsAnAncestor(AUse64Bit: Boolean);
const
  MaxDepth          = 64;
  MinPercentParents = 90;
var
  Classes   : Integer;
  Cur       : Integer;
  Depth     : Integer;
  Mismatches: TStringList;
  ParentIdx : Integer;
  R         : TRsmReader;
  WithParent: Integer;
begin
  R := Reader(AUse64Bit);
  Mismatches := TStringList.Create;
  try
    Classes := 0;
    WithParent := 0;
    for var I: Integer := 0 to R.Classes.Count - 1 do
    begin
      ParentIdx := R.ParentOf(I);
      if R.Classes[I].Kind = skClass then
      begin
        Inc(Classes);
        if ParentIdx >= 0 then
          Inc(WithParent);
      end;
      if ParentIdx < 0 then
      begin
        if ParentIdx <> -1 then
          Mismatches.Add(Format('%s: ParentOf is %d', [R.Classes[I].Name, ParentIdx]));
        if R.Classes[I].ParentName <> '' then
          Mismatches.Add(Format('%s: ParentName "%s" without a parent struct',
            [R.Classes[I].Name, R.Classes[I].ParentName]));
        Continue;
      end;
      if R.Classes[ParentIdx].Name <> R.Classes[I].ParentName then
        Mismatches.Add(Format('%s: ParentName "%s", parent struct "%s"',
          [R.Classes[I].Name, R.Classes[I].ParentName, R.Classes[ParentIdx].Name]));
      if R.Classes[ParentIdx].Kind <> R.Classes[I].Kind then
        Mismatches.Add(Format('%s: the parent %s is of another kind', [R.Classes[I].Name, R.Classes[ParentIdx].Name]));
      if RsmIsClosureClassName(R.Classes[ParentIdx].Name) then
        Mismatches.Add(Format('%s: the parent %s is a class of captured variables',
          [R.Classes[I].Name, R.Classes[ParentIdx].Name]));
      Cur := I;
      Depth := 0;
      while (Cur >= 0) and (Depth <= MaxDepth) do
      begin
        Cur := R.ParentOf(Cur);
        Inc(Depth);
      end;
      if Cur >= 0 then
        Mismatches.Add(R.Classes[I].Name + ': the parents do not end');
    end;
    Assert.IsTrue(Int64(WithParent) * 100 >= Int64(Classes) * MinPercentParents,
      Format('only %d of %d classes have a parent', [WithParent, Classes]));
    Assert.AreEqual(0, Mismatches.Count, Mismatches.CommaText);
    Assert.AreEqual(-1, R.ParentOf(-1), 'ParentOf of no struct');
    Assert.AreEqual(-1, R.ParentOf(R.Classes.Count), 'ParentOf behind the last struct');
  finally
    Mismatches.Free;
  end;
end;

/// <summary>
///   FindClassMember follows these parents. A field of TComponent is
///   found from a descendant declared in the fixture, at the offset it
///   has in TComponent. A field of a class that only ends where the
///   fields of the descendant begin is not found from it: FGiList of
///   TGiHolder and FCount of TStringList, which the layout of TIsComp
///   once made its parents (Win32 / Win64). The field of the parent of
///   an old-style object is found from the object.
/// </summary>
procedure TRsmParentTests.DoTestMembersThroughTheParents(AUse64Bit: Boolean);
var
  Inherited_: TRsmClassMember;
  Member    : TRsmClassMember;
  R         : TRsmReader;
begin
  R := Reader(AUse64Bit);
  Assert.IsTrue(R.FindClassMember('TComponent', 'FTag', Inherited_), 'TComponent.FTag not found');
  Assert.IsTrue(R.FindClassMember('TIsComp', 'FTag', Member), 'FTag not found from TIsComp');
  Assert.AreEqual(Inherited_.Offset, Member.Offset, 'offset of FTag from TIsComp');
  Assert.IsTrue(R.FindClassMember('TIsBare', 'FName', Member), 'FName not found from TIsBare');
  Assert.IsTrue(R.FindClassMember('TIsComp', 'FIsOwn', Member), 'own field FIsOwn not found');
  // The classes exist, with these fields -- and are no ancestors.
  Assert.IsTrue(R.FindClassMember('TGiHolder', 'FGiList', Member), 'TGiHolder.FGiList not found');
  Assert.IsTrue(R.FindClassMember('TStringList', 'FCount', Member), 'TStringList.FCount not found');
  Assert.IsFalse(R.FindClassMember('TIsComp', 'FGiList', Member), 'FGiList found from TIsComp');
  Assert.IsFalse(R.FindClassMember('TIsComp', 'FCount', Member), 'FCount found from TIsComp');
  Assert.IsFalse(R.FindClassMember('TIsBare', 'FGiList', Member), 'FGiList found from TIsBare');
  Assert.IsFalse(R.FindClassMember('TIsBare', 'FCount', Member), 'FCount found from TIsBare');
  Assert.IsTrue(R.FindClassMember('TIsOld', 'IsOldBase', Member), 'IsOldBase not found from TIsOld');
  Assert.IsTrue(R.FindClassMember('TIsGenChild', 'FIsGen', Member), 'FIsGen not found from TIsGenChild');
end;

/// <summary>
///   FindClassProperty follows the parents as FindClassMember does. Which
///   classes have a property the file lists is read from the file: for
///   every class whose parent has properties, each property of the parent
///   the class does not declare again is found from the class, with the
///   parent as the class it belongs to.
/// </summary>
procedure TRsmParentTests.DoTestPropertiesThroughTheParents(AUse64Bit: Boolean);
var
  Checked   : Integer;
  Cls       : TRsmClassInfo;
  Mismatches: TStringList;
  Owner     : String;
  ParentCls : TRsmClassInfo;
  ParentIdx : Integer;
  Prop      : TRsmClassProperty;
  R         : TRsmReader;
  Redeclared: Boolean;
begin
  R := Reader(AUse64Bit);
  Checked := 0;
  Mismatches := TStringList.Create;
  try
    for var I: Integer := 0 to R.Classes.Count - 1 do
    begin
      ParentIdx := R.ParentOf(I);
      if ParentIdx < 0 then Continue;
      Cls := R.Classes[I];
      ParentCls := R.Classes[ParentIdx];
      if (ParentCls.Properties = nil) or (ParentCls.Properties.Count = 0) then Continue;
      // The lookup is by name: only where the names say which structs.
      if (R.FindClassByName(Cls.Name) <> I) or (StructsNamed(R, ParentCls.Name) <> 1) then Continue;
      for var P: Integer := 0 to ParentCls.Properties.Count - 1 do
      begin
        Redeclared := False;
        if Cls.Properties <> nil then
          for var Q: Integer := 0 to Cls.Properties.Count - 1 do
            if SameText(Cls.Properties[Q].Name, ParentCls.Properties[P].Name) then
              Redeclared := True;
        if Redeclared then Continue;
        Inc(Checked);
        if not R.FindClassProperty(Cls.Name, ParentCls.Properties[P].Name, Prop, Owner) then
          Mismatches.Add(Format('%s.%s: not found', [Cls.Name, ParentCls.Properties[P].Name]))
        else if Owner <> ParentCls.Name then
          Mismatches.Add(Format('%s.%s: found in %s, expected %s',
            [Cls.Name, ParentCls.Properties[P].Name, Owner, ParentCls.Name]));
      end;
    end;
    Assert.IsTrue(Checked > 0, 'no class of the fixture inherits a property the file lists');
    Assert.AreEqual(0, Mismatches.Count, Format('%d of %d: %s', [Mismatches.Count, Checked, Mismatches.CommaText]));
  finally
    Mismatches.Free;
  end;
end;

/// <summary>
///   Classes of one name in two units, with different parents and fields
///   (Format.md, class trailer). Each is a struct of its own, with the
///   unit that declares it.
///   TPaTwin: two structs, each with the field and the parent of its
///   class. TPaFirstChild has the one of DebugTarget.Parents as its
///   parent, TPaSecondChild the one of DebugTarget.Parents.Other, and
///   each finds the fields of its own ancestors and none of the other's.
///   TPaPair&lt;Integer&gt;: two structs as well. The two fields of TPaUser,
///   one of each class, lead to them -- both instances are types of
///   DebugTarget.Parents.Other, and the unit of the generic class in the
///   name of the type says which is which.
///   The name alone gives the class that is listed first, the TPaTwin of
///   DebugTarget.Parents. TPaHolder.TPaNested, declared inside a class of
///   DebugTarget.Parents.Other, descends from the TPaTwin of that unit.
/// </summary>
procedure TRsmParentTests.DoTestClassesOfOneName(AUse64Bit: Boolean);
var
  R: TRsmReader;

  function Fields(AClsIdx: Integer): String;
  begin
    Result := '';
    for var M: Integer := 0 to R.Classes[AClsIdx].Members.Count - 1 do
      Result := Result + ' ' + R.Classes[AClsIdx].Members[M].Name;
    Result := Result.Trim;
  end;

  function ChainOf(const AField: String; out AStructIdx: Integer): String;
  var
    Member: TRsmClassMember;
  begin
    Result := '';
    Assert.IsTrue(R.FindClassMember('TPaUser', AField, Member), AField + ' not found');
    AStructIdx := R.DescribeUnitType(Member.SourceFileIdx, Member.UnitTypeIdx).StructIdx;
    for var Idx: Integer in R.DeclaredClassChain(Member.SourceFileIdx, Member.UnitTypeIdx) do
      Result := Result + ' ' + R.Classes[Idx].Name;
    Result := Result.Trim;
  end;

var
  First   : Integer;
  Member  : TRsmClassMember;
  Nested  : Integer;
  Other   : Integer;
  Ours    : Integer;
  OwnPad  : TRsmClassMember;
  Theirs  : Integer;
begin
  R := Reader(AUse64Bit);
  Assert.AreEqual(2, StructsNamed(R, 'TPaTwin'), 'structs named TPaTwin');
  First := R.FindClassByName('TPaTwin', FirstUnit);
  Other := R.FindClassByName('TPaTwin', OtherUnit);
  Assert.IsTrue((First >= 0) and (Other >= 0) and (First <> Other), 'a struct for the TPaTwin of each unit');
  Assert.AreEqual(-1, R.FindClassByName('TPaTwin', 'DebugTarget.NoSuchUnit'), 'TPaTwin of a unit that declares none');
  Assert.AreEqual(FirstUnit, R.Classes[First].UnitName, 'unit of the first TPaTwin');
  Assert.AreEqual(OtherUnit, R.Classes[Other].UnitName, 'unit of the second TPaTwin');
  Assert.AreEqual('FPaFirst', Fields(First), 'fields of the first TPaTwin');
  Assert.AreEqual('FPaSecond', Fields(Other), 'fields of the second TPaTwin');
  Assert.AreEqual('TPaBase', R.Classes[First].ParentName, 'parent of the first TPaTwin');
  Assert.AreEqual('TPaOtherBase', R.Classes[Other].ParentName, 'parent of the second TPaTwin');
  Assert.AreEqual(First, R.ParentOf(R.FindClassByName('TPaFirstChild')), 'parent of TPaFirstChild');
  Assert.AreEqual(Other, R.ParentOf(R.FindClassByName('TPaSecondChild')), 'parent of TPaSecondChild');
  Assert.IsTrue(First < Other, 'the TPaTwin of ' + FirstUnit + ' is listed first');
  Assert.AreEqual(First, R.FindClassByName('TPaTwin'), 'the name alone gives the class listed first');
  Nested := R.FindClassByName('TPaHolder.TPaNested', OtherUnit);
  Assert.IsTrue(Nested >= 0, 'TPaHolder.TPaNested of ' + OtherUnit);
  Assert.AreEqual(Other, R.ParentOf(Nested), 'parent of TPaHolder.TPaNested');
  Assert.IsTrue(R.FindClassMember(Nested, 'FPaSecond', Member), 'FPaSecond not found from TPaHolder.TPaNested');
  Assert.IsFalse(R.FindClassMember(Nested, 'FPaFirst', Member), 'FPaFirst found from TPaHolder.TPaNested');

  Assert.IsTrue(R.FindClassMember('TPaFirstChild', 'FPaFirst', Member), 'FPaFirst not found from TPaFirstChild');
  Assert.IsTrue(R.FindClassMember('TPaFirstChild', 'FPaBase', Member), 'FPaBase not found from TPaFirstChild');
  Assert.IsFalse(R.FindClassMember('TPaFirstChild', 'FPaSecond', Member), 'FPaSecond found from TPaFirstChild');
  Assert.IsFalse(R.FindClassMember('TPaFirstChild', 'FPaOtherBase', Member), 'FPaOtherBase found from TPaFirstChild');
  Assert.IsTrue(R.FindClassMember('TPaSecondChild', 'FPaOtherBase', Member), 'FPaOtherBase not found from TPaSecondChild');
  Assert.IsTrue(R.FindClassMember('TPaSecondChild', 'FPaOtherPad', OwnPad), 'FPaOtherPad not found from TPaSecondChild');
  Assert.IsTrue(R.FindClassMember('TPaSecondChild', 'FPaSecond', Member), 'FPaSecond not found from TPaSecondChild');
  Assert.IsTrue(Member.Offset > OwnPad.Offset, 'FPaSecond stands behind the fields of TPaOtherBase');
  Assert.IsFalse(R.FindClassMember('TPaSecondChild', 'FPaFirst', Member), 'FPaFirst found from TPaSecondChild');
  Assert.IsFalse(R.FindClassMember('TPaSecondChild', 'FPaBase', Member), 'FPaBase found from TPaSecondChild');

  Assert.AreEqual(2, StructsNamed(R, PairName), 'structs named ' + PairName);
  Assert.AreEqual(PairName + ' TPaOtherBase TObject', ChainOf('FPaOurs', Ours), 'classes of FPaOurs');
  Assert.AreEqual(PairName + ' TPaBase TObject', ChainOf('FPaTheirs', Theirs), 'classes of FPaTheirs');
  Assert.IsTrue((Ours >= 0) and (Theirs >= 0) and (Ours <> Theirs), 'a struct for the TPaPair of each unit');
  Assert.AreEqual(R.FindClassByName(PairName, OtherUnit), Ours, 'the struct of FPaOurs');
  Assert.AreEqual(R.FindClassByName(PairName, FirstUnit), Theirs, 'the struct of FPaTheirs');
  Assert.AreEqual('FPaPairSecond', Fields(Ours), 'fields of the TPaPair of ' + OtherUnit);
  Assert.AreEqual('FPaPairFirst', Fields(Theirs), 'fields of the TPaPair of ' + FirstUnit);
  Assert.AreEqual('TPaOtherBase', R.Classes[Ours].ParentName, 'parent of the TPaPair of ' + OtherUnit);
  Assert.AreEqual('TPaBase', R.Classes[Theirs].ParentName, 'parent of the TPaPair of ' + FirstUnit);
end;

/// <summary>
///   What holds for every struct of the file. A class has the unit that
///   declares it, and that unit is one of the file. Name and unit make
///   one struct -- the exception is the class of captured variables of a
///   routine: overloads give two of one name in one unit. FindClassByName
///   with the unit finds the struct, and no struct for a unit that has no
///   class of the name. A record and an interface have no unit.
///   By name: the run-time library declares TMultiWaitEventImpl in
///   System.SyncObjs and in System.Classes.
/// </summary>
procedure TRsmParentTests.DoTestEveryClassHasItsUnit(AUse64Bit: Boolean);
var
  Classes   : Integer;
  Cls       : TRsmClassInfo;
  Found     : Integer;
  Key       : String;
  Mismatches: TStringList;
  R         : TRsmReader;
  Seen      : TDictionary<String, Integer>;
  SeveralUnits: Integer;
  Units     : TDictionary<String, Boolean>;
begin
  R := Reader(AUse64Bit);
  Classes := 0;
  SeveralUnits := 0;
  Mismatches := TStringList.Create;
  Seen := TDictionary<String, Integer>.Create;
  Units := TDictionary<String, Boolean>.Create;
  try
    for var U: Integer := 0 to R.SourceFiles.Count - 1 do
      Units.AddOrSetValue(LowerCase(R.SourceFiles[U].UnitName), True);
    for var I: Integer := 0 to R.Classes.Count - 1 do
    begin
      Cls := R.Classes[I];
      if Cls.Kind <> skClass then
      begin
        if Cls.UnitName <> '' then
          Mismatches.Add(Format('%s: no class, unit "%s"', [Cls.Name, Cls.UnitName]));
        if R.FindClassByName(Cls.Name, 'DebugTarget.NoSuchUnit') >= 0 then
          Mismatches.Add(Cls.Name + ': found as a class of a unit that does not exist');
        Continue;
      end;
      Inc(Classes);
      if Cls.UnitName = '' then
      begin
        Mismatches.Add(Cls.Name + ': no unit');
        Continue;
      end;
      if not Units.ContainsKey(LowerCase(Cls.UnitName)) then
        Mismatches.Add(Format('%s: "%s" is no unit of the file', [Cls.Name, Cls.UnitName]));
      Key := LowerCase(Cls.Name + '|' + Cls.UnitName);
      if Seen.ContainsKey(Key) then
      begin
        if not (RsmIsClosureClassName(Cls.Name) and not Cls.Name.Contains('<')) then
          Mismatches.Add(Format('%s of %s: listed twice', [Cls.Name, Cls.UnitName]));
        Continue;
      end;
      Seen.Add(Key, I);
      Found := R.FindClassByName(Cls.Name, Cls.UnitName);
      if Found <> I then
        Mismatches.Add(Format('%s of %s: struct %d, found %d', [Cls.Name, Cls.UnitName, I, Found]));
      if R.FindClassByName(Cls.Name) <> I then
        Inc(SeveralUnits);
    end;
    Assert.IsTrue(Classes > 500, Format('only %d classes', [Classes]));
    Assert.IsTrue(SeveralUnits >= 3, Format('only %d classes share their name with a class listed before', [SeveralUnits]));
    Assert.AreEqual(0, Mismatches.Count, Format('%d of %d: %s', [Mismatches.Count, Classes, Mismatches.CommaText]));
    Assert.AreEqual(2, StructsNamed(R, 'TMultiWaitEventImpl'), 'structs named TMultiWaitEventImpl');
    Assert.IsTrue(R.FindClassByName('TMultiWaitEventImpl', 'System.SyncObjs') >= 0, 'TMultiWaitEventImpl of System.SyncObjs');
    Assert.IsTrue(R.FindClassByName('TMultiWaitEventImpl', 'System.Classes') >= 0, 'TMultiWaitEventImpl of System.Classes');
    Assert.AreNotEqual(R.FindClassByName('TMultiWaitEventImpl', 'System.SyncObjs'),
      R.FindClassByName('TMultiWaitEventImpl', 'System.Classes'), 'the two TMultiWaitEventImpl');
  finally
    Units.Free;
    Seen.Free;
    Mismatches.Free;
  end;
end;

/// <summary>
///   The same, live: in a method of each child the fields of its own
///   ancestors are read behind Self and without it, with the values the
///   probe stored, and a field of the classes of the other unit is
///   declined -- the class of the running object is looked up with the
///   unit its type information names, and so are its ancestors. Through
///   the fields of TPaUser each generic class shows its own fields and
///   those of its own parent.
///   In ParentsOtherProbe two locals are declared with TPaOtherBase.
///   LPaoBase holds a TPaTwin of DebugTarget.Parents.Other, the second
///   class of the name in the file: its field FPaSecond is read, and the
///   fields of the first TPaTwin are declined. LPaoNested holds a
///   TPaHolder.TPaNested, a class declared inside another: it shows its
///   own field and those of the TPaTwin of its unit.
/// </summary>
procedure TRsmParentTests.DoTestClassesOfOneNameLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Path    : String;
begin
  FUse64Bit := AUse64Bit;
  FMismatches.Clear;
  Path := ExePath(AUse64Bit);
  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(Path, '.map'));
    Debugger.LoadDebugInfoFromExe(Path);
    Assert.IsNotNull(Debugger.Td32Reader, 'The fixture is expected to carry TD32 information');
    Debugger.UseTd32 := AUseTd32;
    Assert.IsTrue(Debugger.SetBreakpoint(FirstFile, MarkerLine(FirstFile, 'first child')), 'breakpoint first child');
    Assert.IsTrue(Debugger.SetBreakpoint(OtherFile, MarkerLine(OtherFile, 'second child')), 'breakpoint second child');
    Assert.IsTrue(Debugger.SetBreakpoint(OtherFile, MarkerLine(OtherFile, 'user')), 'breakpoint user');
    Assert.IsTrue(Debugger.SetBreakpoint(OtherFile, MarkerLine(OtherFile, 'locals')), 'breakpoint locals');
    TDebuggerThread.Create(Debugger, Path);
    Debugger.WaitForReady(5000);
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'first child');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 4));
    Expect(Debugger, 'Self.FPaBase', IntToStr(FirstSeed + 1));
    Expect(Debugger, 'Self.FPaFirst', IntToStr(FirstSeed + 2));
    Expect(Debugger, 'Self.FPaFirstChild', IntToStr(FirstSeed + 3));
    Expect(Debugger, 'FPaBase', IntToStr(FirstSeed + 1));
    Expect(Debugger, 'FPaFirst', IntToStr(FirstSeed + 2));
    ExpectDeclined(Debugger, 'Self.FPaSecond');
    ExpectDeclined(Debugger, 'Self.FPaOtherBase');
    ExpectDeclined(Debugger, 'FPaOtherPad');
    ExpectNoMismatch('first child');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, OtherFile, 'second child');
    Expect(Debugger, 'AAdd', IntToStr(OtherSeed + 5));
    Expect(Debugger, 'Self.FPaOtherBase', IntToStr(OtherSeed + 1));
    Expect(Debugger, 'Self.FPaOtherPad', IntToStr(OtherSeed + 2));
    Expect(Debugger, 'Self.FPaSecondChild', IntToStr(OtherSeed + 4));
    Expect(Debugger, 'FPaOtherBase', IntToStr(OtherSeed + 1));
    Expect(Debugger, 'FPaOtherPad', IntToStr(OtherSeed + 2));
    Expect(Debugger, 'Self.FPaSecond', IntToStr(OtherSeed + 3));
    Expect(Debugger, 'FPaSecond', IntToStr(OtherSeed + 3));
    ExpectDeclined(Debugger, 'FPaFirst');
    ExpectDeclined(Debugger, 'FPaBase');
    ExpectDeclined(Debugger, 'Self.FPaFirst');
    ExpectDeclined(Debugger, 'Self.FPaBase');
    ExpectNoMismatch('second child');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, OtherFile, 'user');
    Expect(Debugger, 'AAdd', IntToStr(OtherSeed + 20));
    Expect(Debugger, 'Self.FPaOurs.FPaPairSecond', IntToStr(UserSeed + 3));
    Expect(Debugger, 'Self.FPaOurs.FPaOtherBase', IntToStr(UserSeed + 1));
    Expect(Debugger, 'Self.FPaOurs.FPaOtherPad', IntToStr(UserSeed + 2));
    Expect(Debugger, 'Self.FPaTheirs.FPaBase', IntToStr(UserSeed + 4));
    ExpectDeclined(Debugger, 'Self.FPaOurs.FPaBase');
    ExpectDeclined(Debugger, 'Self.FPaOurs.FPaPairFirst');
    ExpectDeclined(Debugger, 'Self.FPaTheirs.FPaOtherBase');
    Expect(Debugger, 'Self.FPaTheirs.FPaPairFirst', IntToStr(UserSeed + 5));
    ExpectDeclined(Debugger, 'Self.FPaTheirs.FPaPairSecond');
    ExpectNoMismatch('user');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, OtherFile, 'locals');
    Expect(Debugger, 'LPaoBase.FPaOtherBase', IntToStr(OtherSeed + 21));
    Expect(Debugger, 'LPaoBase.FPaSecond', IntToStr(OtherSeed + 22));
    ExpectDeclined(Debugger, 'LPaoBase.FPaFirst');
    ExpectDeclined(Debugger, 'LPaoBase.FPaBase');
    Expect(Debugger, 'LPaoNested.FPaOtherBase', IntToStr(OtherSeed + 23));
    Expect(Debugger, 'LPaoNested.FPaSecond', IntToStr(OtherSeed + 24));
    Expect(Debugger, 'LPaoNested.FPaNested', IntToStr(OtherSeed + 25));
    ExpectDeclined(Debugger, 'LPaoNested.FPaFirst');
    ExpectDeclined(Debugger, 'LPaoNested.FPaBase');
    ExpectNoMismatch('locals');
  finally
    Debugger.Free;
  end;
end;

procedure TRsmParentTests.TestParentsMatchTheSource32;
begin
  DoTestParentsMatchTheSource(False);
end;

procedure TRsmParentTests.TestParentsByName32;
begin
  DoTestParentsByName(False);
end;

procedure TRsmParentTests.TestEveryParentIsAnAncestor32;
begin
  DoTestEveryParentIsAnAncestor(False);
end;

procedure TRsmParentTests.TestMembersThroughTheParents32;
begin
  DoTestMembersThroughTheParents(False);
end;

procedure TRsmParentTests.TestPropertiesThroughTheParents32;
begin
  DoTestPropertiesThroughTheParents(False);
end;

procedure TRsmParentTests.TestClassesOfOneName32;
begin
  DoTestClassesOfOneName(False);
end;

procedure TRsmParentTests.TestEveryClassHasItsUnit32;
begin
  DoTestEveryClassHasItsUnit(False);
end;

procedure TRsmParentTests.TestClassesOfOneNameLive32;
begin
  DoTestClassesOfOneNameLive(False, True);
end;

procedure TRsmParentTests.TestClassesOfOneNameLiveRsmOnly32;
begin
  DoTestClassesOfOneNameLive(False, False);
end;

{$IFDEF CPUX64}
procedure TRsmParentTests.TestParentsMatchTheSource64;
begin
  DoTestParentsMatchTheSource(True);
end;

procedure TRsmParentTests.TestParentsByName64;
begin
  DoTestParentsByName(True);
end;

procedure TRsmParentTests.TestEveryParentIsAnAncestor64;
begin
  DoTestEveryParentIsAnAncestor(True);
end;

procedure TRsmParentTests.TestMembersThroughTheParents64;
begin
  DoTestMembersThroughTheParents(True);
end;

procedure TRsmParentTests.TestPropertiesThroughTheParents64;
begin
  DoTestPropertiesThroughTheParents(True);
end;

procedure TRsmParentTests.TestClassesOfOneName64;
begin
  DoTestClassesOfOneName(True);
end;

procedure TRsmParentTests.TestEveryClassHasItsUnit64;
begin
  DoTestEveryClassHasItsUnit(True);
end;

procedure TRsmParentTests.TestClassesOfOneNameLive64;
begin
  DoTestClassesOfOneNameLive(True, True);
end;

procedure TRsmParentTests.TestClassesOfOneNameLiveRsmOnly64;
begin
  DoTestClassesOfOneNameLive(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmParentTests);

end.
