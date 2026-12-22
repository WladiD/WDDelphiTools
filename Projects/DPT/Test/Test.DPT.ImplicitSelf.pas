// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.ImplicitSelf;

// A member of the object written without Self. In a method the source
// lets a name be a member of the object: FIsBase for Self.FIsBase.
// evaluate reads a name that way when it is neither a local, a parameter
// nor a captured variable of the paused routine and the class the routine
// has its Self declared with -- or, in the body of an anonymous method,
// the class the captured object is declared with -- has a member of that
// name, itself or through its ancestors. The ancestors are those the
// definitions of the classes name (TRsmReader.DeclaredClassChain). The
// member comes before a variable of a unit, as in the source; a local of
// the name comes before the member. A routine without an object has no
// such names: a procedure, a class method, and an anonymous method that
// captured no object. A record with methods has: its fields.
//
// The fixture DebugTarget.ImplicitSelf.pas declares the routines.
// Breakpoint lines are looked up through the "// IS-BP: <name>" marker
// comments; the expected values follow from the seed DebugTarget.dpr
// passes to the probe.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types;

type

  [TestFixture]
  TImplicitSelfTests = class
  private
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
    function  Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectChain(ADebugger: TDebugger; const AExpected: String);
    procedure ExpectDeclined(ADebugger: TDebugger; const AName, AHintPart: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(const AMarker: String): Integer;
    function  ResolveExePath: String;
    function  StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
    procedure DoTestMembersOfTheObject(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestRoutinesWithoutAnObject(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestInheritedMembers(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestSelfThatIsNoObject(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestGenericAndNestedClass(AUse64Bit, AUseTd32: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestMembersOfTheObject32;
    [Test]
    procedure TestMembersOfTheObjectRsmOnly32;
    [Test]
    procedure TestRoutinesWithoutAnObject32;
    [Test]
    procedure TestRoutinesWithoutAnObjectRsmOnly32;
    [Test]
    procedure TestInheritedMembers32;
    [Test]
    procedure TestInheritedMembersRsmOnly32;
    [Test]
    procedure TestSelfThatIsNoObject32;
    [Test]
    procedure TestSelfThatIsNoObjectRsmOnly32;
    [Test]
    procedure TestGenericAndNestedClass32;
    [Test]
    procedure TestGenericAndNestedClassRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestMembersOfTheObject64;
    [Test]
    procedure TestMembersOfTheObjectRsmOnly64;
    [Test]
    procedure TestRoutinesWithoutAnObject64;
    [Test]
    procedure TestRoutinesWithoutAnObjectRsmOnly64;
    [Test]
    procedure TestInheritedMembers64;
    [Test]
    procedure TestInheritedMembersRsmOnly64;
    [Test]
    procedure TestSelfThatIsNoObject64;
    [Test]
    procedure TestSelfThatIsNoObjectRsmOnly64;
    [Test]
    procedure TestGenericAndNestedClass64;
    [Test]
    procedure TestGenericAndNestedClassRsmOnly64;
{$ENDIF}
  end;

implementation

const
  FixtureFile    = 'DebugTarget.ImplicitSelf.pas';
  FixtureUnit    = 'DebugTarget.ImplicitSelf';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to ImplicitSelfProbe. The object
  // is created with Seed + 1, the object in its field FIsNext with
  // Seed + 11 (TIsHost.Create).
  Seed        = 260;
  HostBase    = Seed + 1;
  HostPointX  = HostBase + 1;
  HostPointY  = HostBase + 2;
  HostRoot    = HostBase + 3;
  HostHidden  = HostBase + 4;
  HostTwin    = HostBase + 5;
  HostName    = 'IsHost';
  HostColor   = 'iscBlue (2)';
  NextBase    = Seed + 11;
  UnitTwin    = Seed + 20;
  UnitPlain   = Seed + 21;
  UnknownName = 'Unknown variable';

{ TImplicitSelfTests }

procedure TImplicitSelfTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TImplicitSelfTests.TearDown;
begin
  FreeAndNil(FMismatches);
end;

function TImplicitSelfTests.ResolveExePath: String;
var
  Dir: String;
begin
  if FUse64Bit then
    Dir := 'Win64\'
  else
    Dir := 'Win32\';
  Result := ExpandFileName('Projects\DPT\Test\' + Dir + 'DebugTarget.exe');
  if not FileExists(Result) then
    Result := ExpandFileName(Dir + 'DebugTarget.exe');
end;

/// <summary>
///   The line of the fixture that ends in the marker comment of AMarker.
/// </summary>
function TImplicitSelfTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// IS-BP: ' + AMarker;
  Source := ExpandFileName(ExtractFilePath(ResolveExePath) + '..\' + FixtureFile);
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
function TImplicitSelfTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
var
  ExePath: String;
  Marker : String;
begin
  ExePath := ResolveExePath;
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Result.LoadDebugInfoFromExe(ExePath);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    for Marker in AMarkers do
      Assert.IsTrue(Result.SetBreakpoint(FixtureFile, MarkerLine(Marker)),
        'Could not set the breakpoint for marker ' + Marker);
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
procedure TImplicitSelfTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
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
function TImplicitSelfTests.Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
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
procedure TImplicitSelfTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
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
///   Notes a mismatch unless evaluate declines AName with a hint that
///   contains AHintPart; with AHintPart empty any hint counts.
/// </summary>
procedure TImplicitSelfTests.ExpectDeclined(ADebugger: TDebugger; const AName, AHintPart: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s: expected to be declined, got "%s"', [AName, Actual]))
  else if (AHintPart <> '') and not Hint.Contains(AHintPart) then
    FMismatches.Add(Format('%s: declined with "%s", expected a hint with "%s"', [AName, Hint, AHintPart]));
end;

/// <summary>
///   Notes a mismatch unless the classes the paused routine's Self is
///   declared from (TRsmReader.DeclaredClassChain) are those AExpected
///   names, separated by blanks: the class first, then its ancestors.
/// </summary>
procedure TImplicitSelfTests.ExpectChain(ADebugger: TDebugger; const AExpected: String);
var
  Actual: String;
begin
  Actual := '(no Self)';
  for var Local: TLocalVar in ADebugger.GetLocals(ADebugger.LastThreadHit) do
    if SameText(Local.Name, 'Self') then
    begin
      Actual := '';
      for var Idx: Integer in ADebugger.LocalsReader.DeclaredClassChain(Local.TypeSourceFileIdx, Local.TypeIdx) do
        Actual := Actual + ' ' + ADebugger.LocalsReader.Classes[Idx].Name;
      Actual := Actual.Trim;
      Break;
    end;
  if Actual <> AExpected then
    FMismatches.Add(Format('classes of Self: expected "%s", got "%s"', [AExpected, Actual]));
end;

procedure TImplicitSelfTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   In a method and in the body of an anonymous method that uses the
///   object, a name that is a member of the object is read without Self:
///   a field, a field of a record field, a string, an enum, a private
///   field, a field of the ancestor, a property, and a chain through an
///   object field. A local of the name of a field is the local, and the
///   field is still read behind Self. A field with the name of a unit
///   variable is the field; the unit variable is read by its qualified
///   name, and a unit variable no member is called like is read as
///   before. A name nothing has is declined as unknown.
/// </summary>
procedure TImplicitSelfTests.DoTestMembersOfTheObject(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUseTd32, ['method', 'make', 'body']);
  try
    WaitForMarker(Debugger, 'method');
    Expect(Debugger, 'FIsBase', IntToStr(HostBase));
    Expect(Debugger, 'FIsPoint.IsY', IntToStr(HostPointY));
    Expect(Debugger, 'FIsName', HostName);
    Expect(Debugger, 'FIsColor', HostColor);
    Expect(Debugger, 'FIsHidden', IntToStr(HostHidden));
    Expect(Debugger, 'IsBase', IntToStr(HostBase));
    Expect(Debugger, 'IsPub', IntToStr(HostBase));
    Expect(Debugger, 'FIsNext.FIsBase', IntToStr(NextBase));
    ExpectChain(Debugger, 'TIsHost TIsRoot TObject');
    // A protected property is not in the runtime type information, and
    // evaluate has no other source for it: neither form is read.
    ExpectDeclined(Debugger, 'Self.IsHidden', 'Could not navigate');
    ExpectDeclined(Debugger, 'IsHidden', UnknownName);
    // A local of the name of the ancestor's field
    Expect(Debugger, 'FIsRoot', IntToStr(Seed + 31));
    Expect(Debugger, 'Self.FIsRoot', IntToStr(HostRoot));
    Expect(Debugger, 'AIsArg', IntToStr(Seed + 30));
    Expect(Debugger, 'LIsLocal', IntToStr(Seed + 32));
    // A field of the name of a unit variable
    Expect(Debugger, 'GIsTwin', IntToStr(HostTwin));
    Expect(Debugger, 'Self.GIsTwin', IntToStr(HostTwin));
    Expect(Debugger, FixtureUnit + '.GIsTwin', IntToStr(UnitTwin));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    ExpectDeclined(Debugger, 'FIsNope', UnknownName);
    ExpectDeclined(Debugger, 'FIsNope.IsX', '');
    ExpectNoMismatch('method');
    Debugger.ResumeExecution;
    // The method that creates the anonymous method: its Self is a
    // captured parameter.
    WaitForMarker(Debugger, 'make');
    Expect(Debugger, 'FIsBase', IntToStr(HostBase));
    Expect(Debugger, 'FIsPoint.IsY', IntToStr(HostPointY));
    Expect(Debugger, 'LIsCap', IntToStr(HostBase + 100));
    // A captured local of the name of a field of the object
    Expect(Debugger, 'FIsHidden', IntToStr(HostBase + 200));
    Expect(Debugger, 'Self.FIsHidden', IntToStr(HostHidden));
    Expect(Debugger, 'GIsTwin', IntToStr(HostTwin));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    ExpectDeclined(Debugger, 'FIsNope', UnknownName);
    ExpectNoMismatch('make');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'body');
    Expect(Debugger, 'FIsBase', IntToStr(HostBase));
    Expect(Debugger, 'FIsPoint.IsX', IntToStr(HostPointX));
    Expect(Debugger, 'FIsRoot', IntToStr(HostRoot));
    Expect(Debugger, 'IsBase', IntToStr(HostBase));
    Expect(Debugger, 'FIsNext.FIsBase', IntToStr(NextBase));
    Expect(Debugger, 'LIsCap', IntToStr(HostBase + 100));
    Expect(Debugger, 'FIsHidden', IntToStr(HostBase + 200));
    Expect(Debugger, 'Self.FIsHidden', IntToStr(HostHidden));
    Expect(Debugger, 'GIsTwin', IntToStr(HostTwin));
    Expect(Debugger, FixtureUnit + '.GIsTwin', IntToStr(UnitTwin));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    ExpectDeclined(Debugger, 'FIsNope', UnknownName);
    ExpectNoMismatch('body');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Routines without an object. In the body of an anonymous method that
///   captured no object and in a class method, whose Self is the class, a
///   field of the class is no name; parameters and unit variables are read
///   as before. In a procedure a name that a class has as a field and a
///   unit as a variable is the unit variable.
/// </summary>
procedure TImplicitSelfTests.DoTestRoutinesWithoutAnObject(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUseTd32, ['free body', 'class method', 'probe']);
  try
    WaitForMarker(Debugger, 'free body');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 40));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    ExpectDeclined(Debugger, 'FIsBase', UnknownName);
    ExpectNoMismatch('free body');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'class method');
    Expect(Debugger, 'AValue', IntToStr(Seed + 50));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    ExpectChain(Debugger, '');
    ExpectDeclined(Debugger, 'FIsBase', UnknownName);
    ExpectNoMismatch('class method');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'probe');
    Expect(Debugger, 'GIsTwin', IntToStr(UnitTwin));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    Expect(Debugger, 'LIsRec.IsOther', IntToStr(Seed + 61));
    // A local old-style object: its own field and the one it inherits.
    Expect(Debugger, 'LIsOld.IsOldValue', IntToStr(Seed + 65));
    Expect(Debugger, 'LIsOld.IsOldBase', IntToStr(Seed + 64));
    ExpectDeclined(Debugger, 'FIsBase', UnknownName);
    ExpectNoMismatch('probe');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A Self that is no instance of a class. A method of a record has the
///   record as its Self, one of an old-style object the object: their
///   fields are read without Self. A method of a helper for an ordinal
///   type has the number: there are no members, and a name is a
///   parameter, a unit variable or unknown.
/// </summary>
procedure TImplicitSelfTests.DoTestSelfThatIsNoObject(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUseTd32, ['record method', 'object method', 'helper method']);
  try
    WaitForMarker(Debugger, 'record method');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 62));
    Expect(Debugger, 'Self.IsValue', IntToStr(Seed + 60));
    Expect(Debugger, 'IsValue', IntToStr(Seed + 60));
    Expect(Debugger, 'IsOther', IntToStr(Seed + 61));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    ExpectChain(Debugger, 'TIsRec');
    ExpectDeclined(Debugger, 'FIsBase', UnknownName);
    ExpectNoMismatch('record method');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'object method');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 67));
    Expect(Debugger, 'Self.IsOldValue', IntToStr(Seed + 65));
    Expect(Debugger, 'IsOldValue', IntToStr(Seed + 65));
    Expect(Debugger, 'IsOldOther', IntToStr(Seed + 66));
    Expect(Debugger, 'Self.IsOldBase', IntToStr(Seed + 64));
    Expect(Debugger, 'IsOldBase', IntToStr(Seed + 64));
    ExpectChain(Debugger, 'TIsOld TIsOldBase');
    ExpectDeclined(Debugger, 'FIsBase', UnknownName);
    ExpectNoMismatch('object method');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'helper method');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 91));
    Expect(Debugger, 'GIsPlain', IntToStr(UnitPlain));
    ExpectChain(Debugger, '');
    ExpectDeclined(Debugger, 'FIsBase', UnknownName);
    ExpectNoMismatch('helper method');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The class the method belongs to decides, with its ancestors. In a
///   method of the ancestor that runs for an object of a descendant, a
///   name only the descendant has as a field or as a property is not a
///   member: it is the unit variable of the name, or unknown; written
///   behind Self the member of the object is read as before. In a method
///   of a class that inherits from a class of another unit (TComponent),
///   the fields and properties of that class are read without Self --
///   also where the class declares no field of its own -- and in one of a
///   class whose parent is an instance of a generic class, the fields of
///   that instance.
///   The ancestors are those the definitions of the classes name. The
///   parent the reader derives from the layouts is another class for
///   TIsComp (TGiHolder in the Win32 file, TStringList in the Win64 file):
///   a field of those is no name in its method.
/// </summary>
procedure TImplicitSelfTests.DoTestInheritedMembers(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUseTd32, ['root method', 'comp method', 'bare method', 'gen method']);
  try
    WaitForMarker(Debugger, 'root method');
    Expect(Debugger, 'FIsRoot', IntToStr(HostRoot));
    Expect(Debugger, 'AAdd', IntToStr(Seed + 80));
    Expect(Debugger, 'GIsTwin', IntToStr(UnitTwin));
    Expect(Debugger, 'Self.GIsTwin', IntToStr(HostTwin));
    Expect(Debugger, 'Self.FIsBase', IntToStr(HostBase));
    ExpectDeclined(Debugger, 'FIsBase', UnknownName);
    Expect(Debugger, 'Self.IsBase', IntToStr(HostBase));
    ExpectDeclined(Debugger, 'IsBase', UnknownName);
    Expect(Debugger, 'Self.IsPub', IntToStr(HostBase));
    ExpectDeclined(Debugger, 'IsPub', UnknownName);
    ExpectChain(Debugger, 'TIsRoot TObject');
    ExpectNoMismatch('root method');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'comp method');
    Expect(Debugger, 'FIsOwn', IntToStr(Seed + 71));
    Expect(Debugger, 'Self.FTag', IntToStr(Seed + 70));
    Expect(Debugger, 'FTag', IntToStr(Seed + 70));
    Expect(Debugger, 'Self.Tag', IntToStr(Seed + 70));
    Expect(Debugger, 'Tag', IntToStr(Seed + 70));
    Expect(Debugger, 'Self.FName', 'IsComp');
    Expect(Debugger, 'FName', 'IsComp');
    Expect(Debugger, 'Name', 'IsComp');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 72));
    ExpectChain(Debugger, 'TIsComp TComponent TPersistent TObject');
    // Fields of classes that end where the fields of TIsComp begin and
    // are no ancestors of it: no names, and not read behind Self either.
    ExpectDeclined(Debugger, 'FGiList', UnknownName);
    ExpectDeclined(Debugger, 'FCount', UnknownName);
    ExpectDeclined(Debugger, 'Self.FGiList', 'Could not navigate');
    ExpectDeclined(Debugger, 'Self.FCount', 'Could not navigate');
    ExpectDeclined(Debugger, 'FIsNope', UnknownName);
    ExpectNoMismatch('comp method');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'bare method');
    Expect(Debugger, 'Self.FTag', IntToStr(Seed + 75));
    Expect(Debugger, 'FTag', IntToStr(Seed + 75));
    Expect(Debugger, 'Self.Tag', IntToStr(Seed + 75));
    Expect(Debugger, 'Tag', IntToStr(Seed + 75));
    Expect(Debugger, 'Self.FName', 'IsBare');
    Expect(Debugger, 'FName', 'IsBare');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 76));
    ExpectChain(Debugger, 'TIsBare TComponent TPersistent TObject');
    ExpectDeclined(Debugger, 'FIsNope', UnknownName);
    ExpectNoMismatch('bare method');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'gen method');
    Expect(Debugger, 'FIsGen', IntToStr(Seed + 85));
    Expect(Debugger, 'FIsChild', IntToStr(Seed + 86));
    Expect(Debugger, 'IsGenProp', IntToStr(Seed + 85));
    Expect(Debugger, 'AAdd', IntToStr(Seed + 87));
    ExpectChain(Debugger, 'TIsGenChild TIsGen<System.Integer> TObject');
    ExpectDeclined(Debugger, 'FIsNope', UnknownName);
    ExpectNoMismatch('gen method');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A method of a generic class and one of a class declared inside
///   another class. The class the method belongs to is found under the
///   name the instance has -- TIsGen&lt;System.Integer&gt; -- and under the
///   nested name, for the fields and for a property, which the runtime
///   type information names the class of. A field only the descendant
///   has is no name in the method of the generic class.
/// </summary>
procedure TImplicitSelfTests.DoTestGenericAndNestedClass(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUseTd32, ['gen base method', 'inner method']);
  try
    WaitForMarker(Debugger, 'gen base method');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 88));
    Expect(Debugger, 'FIsGen', IntToStr(Seed + 85));
    Expect(Debugger, 'IsGenProp', IntToStr(Seed + 85));
    Expect(Debugger, 'Self.FIsChild', IntToStr(Seed + 86));
    ExpectDeclined(Debugger, 'FIsChild', UnknownName);
    ExpectChain(Debugger, 'TIsGen<System.Integer> TObject');
    ExpectNoMismatch('gen base method');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'inner method');
    Expect(Debugger, 'AAdd', IntToStr(Seed + 96));
    Expect(Debugger, 'FIsIn', IntToStr(Seed + 95));
    Expect(Debugger, 'IsIn', IntToStr(Seed + 95));
    ExpectChain(Debugger, 'TIsOuter.TIsInner TObject');
    ExpectDeclined(Debugger, 'FIsNope', UnknownName);
    ExpectNoMismatch('inner method');
  finally
    Debugger.Free;
  end;
end;

procedure TImplicitSelfTests.TestGenericAndNestedClass32;
begin
  DoTestGenericAndNestedClass(False, True);
end;

procedure TImplicitSelfTests.TestGenericAndNestedClassRsmOnly32;
begin
  DoTestGenericAndNestedClass(False, False);
end;

procedure TImplicitSelfTests.TestMembersOfTheObject32;
begin
  DoTestMembersOfTheObject(False, True);
end;

procedure TImplicitSelfTests.TestMembersOfTheObjectRsmOnly32;
begin
  DoTestMembersOfTheObject(False, False);
end;

procedure TImplicitSelfTests.TestRoutinesWithoutAnObject32;
begin
  DoTestRoutinesWithoutAnObject(False, True);
end;

procedure TImplicitSelfTests.TestRoutinesWithoutAnObjectRsmOnly32;
begin
  DoTestRoutinesWithoutAnObject(False, False);
end;

procedure TImplicitSelfTests.TestInheritedMembers32;
begin
  DoTestInheritedMembers(False, True);
end;

procedure TImplicitSelfTests.TestInheritedMembersRsmOnly32;
begin
  DoTestInheritedMembers(False, False);
end;

procedure TImplicitSelfTests.TestSelfThatIsNoObject32;
begin
  DoTestSelfThatIsNoObject(False, True);
end;

procedure TImplicitSelfTests.TestSelfThatIsNoObjectRsmOnly32;
begin
  DoTestSelfThatIsNoObject(False, False);
end;

{$IFDEF CPUX64}
procedure TImplicitSelfTests.TestMembersOfTheObject64;
begin
  DoTestMembersOfTheObject(True, True);
end;

procedure TImplicitSelfTests.TestMembersOfTheObjectRsmOnly64;
begin
  DoTestMembersOfTheObject(True, False);
end;

procedure TImplicitSelfTests.TestRoutinesWithoutAnObject64;
begin
  DoTestRoutinesWithoutAnObject(True, True);
end;

procedure TImplicitSelfTests.TestRoutinesWithoutAnObjectRsmOnly64;
begin
  DoTestRoutinesWithoutAnObject(True, False);
end;

procedure TImplicitSelfTests.TestInheritedMembers64;
begin
  DoTestInheritedMembers(True, True);
end;

procedure TImplicitSelfTests.TestInheritedMembersRsmOnly64;
begin
  DoTestInheritedMembers(True, False);
end;

procedure TImplicitSelfTests.TestSelfThatIsNoObject64;
begin
  DoTestSelfThatIsNoObject(True, True);
end;

procedure TImplicitSelfTests.TestSelfThatIsNoObjectRsmOnly64;
begin
  DoTestSelfThatIsNoObject(True, False);
end;

procedure TImplicitSelfTests.TestGenericAndNestedClass64;
begin
  DoTestGenericAndNestedClass(True, True);
end;

procedure TImplicitSelfTests.TestGenericAndNestedClassRsmOnly64;
begin
  DoTestGenericAndNestedClass(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TImplicitSelfTests);

end.
