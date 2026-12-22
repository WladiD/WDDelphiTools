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
// declare classes of one name with different parents. Their breakpoint
// lines carry a "// PA-BP: <name>" marker comment; the values follow from
// the seeds DebugTarget.dpr passes to the two probes.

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
    procedure ExpectRead(ADebugger: TDebugger; const AName: String);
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

/// <summary>
///   Expects that <paramref name="AName"/> is read, whatever the value:
///   for a name that should be declined and is not yet.
/// </summary>
procedure TRsmParentTests.ExpectRead(ADebugger: TDebugger; const AName: String);
var
  Hint: String;
begin
  Evaluated(ADebugger, AName, Hint);
  if Hint <> '' then
    FMismatches.Add(Format('%s: expected to be read, declined with "%s"', [AName, Hint.Substring(0, 60)]));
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
///   Every class and old-style object the fixture sources declare with a
///   parent has that parent in the symbol file. The sources are
///   DebugTarget.dpr and the DebugTarget.* units of its uses clause; a
///   declaration is a line "Name = class(Parent, ...)" or
///   "Name = object(Parent)", and a class without parentheses has TObject.
///   Left out: forward declarations, class references and helpers,
///   generic classes and generic parents (TestParentsByName), a name the
///   sources declare more than once or the file has more than one struct
///   of, a class the file has no struct of (a class declared inside
///   another is named with the outer one there), and a parent the file
///   has no struct of or the sources declare more than once
///   (TestClassesOfOneName).
/// </summary>
procedure TRsmParentTests.DoTestParentsMatchTheSource(AUse64Bit: Boolean);
var
  ClsIdx    : Integer;
  Compared  : Integer;
  Declared  : TDictionary<String, String>;
  Dir       : String;
  Line      : String;
  Lines     : TStringList;
  M         : TMatch;
  Mismatches: TStringList;
  Name      : String;
  Parent    : String;
  R         : TRsmReader;
  Rest      : String;
  Sources   : TStringList;
  Twice     : TDictionary<String, Boolean>;
begin
  R := Reader(AUse64Bit);
  Dir := ExtractFilePath(ExePath(AUse64Bit)) + '..\';
  Declared := TDictionary<String, String>.Create;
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
        if Declared.ContainsKey(LowerCase(Name)) then
          Twice.AddOrSetValue(LowerCase(Name), True)
        else
          Declared.Add(LowerCase(Name), Name + '=' + Parent);
      end;
    end;

    Compared := 0;
    for var Pair: TPair<String, String> in Declared do
    begin
      if Twice.ContainsKey(Pair.Key) then Continue;
      Name := Pair.Value.Substring(0, Pair.Value.IndexOf('='));
      Parent := Pair.Value.Substring(Pair.Value.IndexOf('=') + 1);
      if StructsNamed(R, Name) <> 1 then Continue;
      ClsIdx := R.FindClassByName(Name);
      if ClsIdx < 0 then Continue;
      if (Parent <> '') and (StructsNamed(R, Parent) <> 1) then Continue;
      if Twice.ContainsKey(LowerCase(Parent)) then Continue;
      Inc(Compared);
      if not SameText(R.Classes[ClsIdx].ParentName, Parent) then
        Mismatches.Add(Format('%s: declared with "%s", the file says "%s"',
          [Name, Parent, R.Classes[ClsIdx].ParentName]));
    end;
    Mismatches.Sort;
    Assert.IsTrue(Compared >= MinCompared,
      Format('only %d declarations of the fixture sources could be compared', [Compared]));
    Assert.AreEqual(0, Mismatches.Count,
      Format('%d of %d parents differ from the source: %s', [Mismatches.Count, Compared, Mismatches.CommaText]));
  finally
    Mismatches.Free;
    Lines.Free;
    Sources.Free;
    Twice.Free;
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
///   Classes of one name in two units, with different parents. A parent
///   looked up by its name would give the descendants of the one the
///   fields of the other.
///   TPaTwin: the file has one struct of the name, the class of
///   DebugTarget.Parents (Format.md §6.91). TPaFirstChild has it as its
///   parent. The TPaTwin of DebugTarget.Parents.Other has no struct, and
///   the definition of TPaSecondChild does not lead to the other one:
///   its parent is the nearest ancestor that has a struct, TPaOtherBase,
///   and no field of the other TPaTwin or of TPaBase is found from it.
///   TPaPair&lt;Integer&gt;: one struct for the two generic classes as well.
///   TPaUser has a field of each, and both lead to it. Their definitions
///   name different parents -- DeclaredClassChain of the two fields shows
///   them -- so the struct has none.
/// </summary>
procedure TRsmParentTests.DoTestClassesOfOneName(AUse64Bit: Boolean);

  function ChainOf(AReader: TRsmReader; const AField: String): String;
  var
    Member: TRsmClassMember;
  begin
    Result := '';
    Assert.IsTrue(AReader.FindClassMember('TPaUser', AField, Member), AField + ' not found');
    for var Idx: Integer in AReader.DeclaredClassChain(Member.SourceFileIdx, Member.UnitTypeIdx) do
      Result := Result + ' ' + AReader.Classes[Idx].Name;
    Result := Result.Trim;
  end;

var
  Member: TRsmClassMember;
  Pair  : Integer;
  R     : TRsmReader;
  Second: Integer;
begin
  R := Reader(AUse64Bit);
  Assert.IsTrue(R.FindClassMember('TPaFirstChild', 'FPaFirst', Member), 'FPaFirst not found from TPaFirstChild');
  Assert.IsTrue(R.FindClassMember('TPaFirstChild', 'FPaBase', Member), 'FPaBase not found from TPaFirstChild');
  Assert.IsFalse(R.FindClassMember('TPaFirstChild', 'FPaSecond', Member), 'FPaSecond found from TPaFirstChild');
  Assert.IsFalse(R.FindClassMember('TPaFirstChild', 'FPaOtherBase', Member), 'FPaOtherBase found from TPaFirstChild');

  Assert.AreEqual(1, StructsNamed(R, 'TPaTwin'), 'structs named TPaTwin');
  Second := R.FindClassByName('TPaSecondChild');
  Assert.IsTrue(Second >= 0, 'TPaSecondChild has no struct');
  Assert.AreEqual('TPaOtherBase', R.Classes[Second].ParentName, 'parent of TPaSecondChild');
  Assert.IsTrue(R.FindClassMember('TPaSecondChild', 'FPaOtherBase', Member), 'FPaOtherBase not found from TPaSecondChild');
  Assert.IsTrue(R.FindClassMember('TPaSecondChild', 'FPaOtherPad', Member), 'FPaOtherPad not found from TPaSecondChild');
  Assert.IsFalse(R.FindClassMember('TPaSecondChild', 'FPaFirst', Member), 'FPaFirst found from TPaSecondChild');
  Assert.IsFalse(R.FindClassMember('TPaSecondChild', 'FPaBase', Member), 'FPaBase found from TPaSecondChild');
  // The field of its real parent, which has no struct.
  Assert.IsFalse(R.FindClassMember('TPaSecondChild', 'FPaSecond', Member), 'FPaSecond found from TPaSecondChild');

  Assert.AreEqual(1, StructsNamed(R, PairName), 'structs named ' + PairName);
  Pair := R.FindClassByName(PairName);
  Assert.AreEqual(PairName + ' TPaOtherBase TObject', ChainOf(R, 'FPaOurs'), 'classes of FPaOurs');
  Assert.AreEqual(PairName + ' TPaBase TObject', ChainOf(R, 'FPaTheirs'), 'classes of FPaTheirs');
  Assert.AreEqual(-1, R.ParentOf(Pair), 'parent of the struct two classes share');
  Assert.AreEqual('', R.Classes[Pair].ParentName, 'ParentName of the struct two classes share');
end;

/// <summary>
///   The same, live: in a method of each child the fields of its own
///   ancestors are read behind Self and without it, with the values the
///   probe stored, and a field of the classes of the other unit is
///   declined. Through the fields of TPaUser the inherited fields of each
///   generic class are read: the struct the two share has no parent, and
///   the ancestors of the running object give them.
///   Five checks hold today's state of Format.md §6.91 and are to be
///   turned when it is closed. In the method of TPaSecondChild its field
///   FPaSecond is declined, because its TPaTwin has no struct; and behind
///   Self the fields FPaFirst and FPaBase of the other TPaTwin are read
///   from the object, at the offsets they have there: the ancestors of
///   the running object are asked by name, and the name TPaTwin finds the
///   struct of the other unit. Without Self both are declined -- that
///   lookup follows the definitions. Of the TPaPair of
///   DebugTarget.Parents the own field is declined and the field of the
///   other TPaPair is read, because the one struct has the fields of the
///   class of DebugTarget.Parents.Other.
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
    ExpectDeclined(Debugger, 'FPaFirst');
    ExpectDeclined(Debugger, 'FPaBase');
    // Today's state (Format.md §6.91): the object's own field is not
    // known, and the fields of the other TPaTwin are read from the
    // object.
    ExpectDeclined(Debugger, 'Self.FPaSecond');
    ExpectRead(Debugger, 'Self.FPaFirst');
    ExpectRead(Debugger, 'Self.FPaBase');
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
    // Today's state (Format.md §6.91): the one struct has the fields of
    // the TPaPair of this unit.
    ExpectDeclined(Debugger, 'Self.FPaTheirs.FPaPairFirst');
    ExpectRead(Debugger, 'Self.FPaTheirs.FPaPairSecond');
    ExpectNoMismatch('user');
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
