// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.ClosureSelf;

// Self in the body of an anonymous method. The body's own Self parameter
// is the instance of the class of captured variables; the object of the
// method the anonymous method is declared in is a captured variable of
// the name Self -- a field of that instance, or of the instance of an
// enclosing body. evaluate takes Self there the way the source does: as
// the object. Self.X is a member of the object, and Self alone is the
// object. Only a field that the class of captured variables has and the
// class of the object does not have is read from the instance, so the
// chain written out by the symbol file (Self.Self.X, Self.LCsLocal) stays
// what it was. An anonymous method that does not use the object captures
// none: there Self stays the instance, and a field it does not have is
// declined with a hint that says so.
//
// The fixture DebugTarget.ClosureSelf.pas declares the methods. Breakpoint
// lines are looked up through the "// CS-BP: <name>" marker comments; the
// expected values follow from the seed DebugTarget.dpr passes to the probe.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types;

type

  [TestFixture]
  TClosureSelfTests = class
  private
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
    function  Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectCapturedObject(ADebugger: TDebugger; const ACapturedIn: String);
    procedure ExpectDeclined(ADebugger: TDebugger; const AName, AHintPart: String);
    procedure ExpectNoMismatch(const AWhere: String);
    procedure ExpectObject(ADebugger: TDebugger; const AName, AClassName, ASameAs: String);
    function  MarkerLine(const AMarker: String): Integer;
    function  ResolveExePath: String;
    function  StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
    procedure DoTestObjectOfBody(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestNoObjectAndNamesake(AUse64Bit, AUseTd32: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestObjectOfBody32;
    [Test]
    procedure TestObjectOfBodyRsmOnly32;
    [Test]
    procedure TestNoObjectAndNamesake32;
    [Test]
    procedure TestNoObjectAndNamesakeRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestObjectOfBody64;
    [Test]
    procedure TestObjectOfBodyRsmOnly64;
    [Test]
    procedure TestNoObjectAndNamesake64;
    [Test]
    procedure TestNoObjectAndNamesakeRsmOnly64;
{$ENDIF}
  end;

implementation

const
  FixtureFile    = 'DebugTarget.ClosureSelf.pas';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to ClosureSelfProbe. The object is
  // created with Seed + 1 (TCsHost.Create).
  Seed          = 230;
  HostBase      = Seed + 1;
  HostPointX    = HostBase + 1;
  HostPointY    = HostBase + 2;
  HostRoot      = HostBase + 3;
  HostName      = 'CsHost';
  HostClass     = 'TCsHost';
  ClosureMarker = '$ActRec';

{ TClosureSelfTests }

procedure TClosureSelfTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TClosureSelfTests.TearDown;
begin
  FreeAndNil(FMismatches);
end;

function TClosureSelfTests.ResolveExePath: String;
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
function TClosureSelfTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// CS-BP: ' + AMarker;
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
function TClosureSelfTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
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
procedure TClosureSelfTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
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
function TClosureSelfTests.Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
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
procedure TClosureSelfTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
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
///   Notes a mismatch unless the list of the paused routine's variables has
///   the object as one captured variable Self of the type TCsHost, a field
///   of the instance ACapturedIn stands for -- or, with ACapturedIn empty,
///   no captured variable of that name.
/// </summary>
procedure TClosureSelfTests.ExpectCapturedObject(ADebugger: TDebugger; const ACapturedIn: String);
var
  Found: String;
  Hits : Integer;
begin
  Hits := 0;
  Found := '';
  for var Entry: TLocalVar in ADebugger.GetLocalsAndCaptured(ADebugger.LastThreadHit) do
    if Entry.Captured and SameText(Entry.Name, 'Self') then
    begin
      Inc(Hits);
      Found := Entry.CapturedIn + ': ' + Entry.TypeName;
    end;
  if ACapturedIn = '' then
  begin
    if Hits <> 0 then
      FMismatches.Add(Format('captured Self: %d listed (%s), expected none', [Hits, Found]));
  end
  else if (Hits <> 1) or (Found <> ACapturedIn + ': ' + HostClass) then
    FMismatches.Add(Format('captured Self: %d listed (%s), expected one (%s: %s)', [Hits, Found, ACapturedIn,
      HostClass]));
end;

/// <summary>
///   Notes a mismatch unless evaluate declines AName with a hint that
///   contains AHintPart.
/// </summary>
procedure TClosureSelfTests.ExpectDeclined(ADebugger: TDebugger; const AName, AHintPart: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s: expected to be declined, got "%s"', [AName, Actual]))
  else if not Hint.Contains(AHintPart) then
    FMismatches.Add(Format('%s: declined with "%s", expected a hint with "%s"', [AName, Hint, AHintPart]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName yields an object of the class
///   AClassName; an AClassName that begins with "$" is the end of the
///   class name instead (a class of captured variables is named after its
///   routine, and so begins with the name of the object's class). With
///   ASameAs given, the name ASameAs has to yield the same object.
/// </summary>
procedure TClosureSelfTests.ExpectObject(ADebugger: TDebugger; const AName, AClassName, ASameAs: String);
var
  Actual : String;
  At     : Integer;
  Hint   : String;
  Matches: Boolean;
  Other  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint <> '' then
  begin
    FMismatches.Add(Format('%s: expected an object, got <failed: %s>', [AName, Hint]));
    Exit;
  end;
  At := Actual.IndexOf(' @ ');
  Matches := At > 0;
  if Matches and AClassName.StartsWith('$') then
    Matches := Actual.Substring(0, At).EndsWith(AClassName)
  else if Matches then
    Matches := Actual.Substring(0, At) = AClassName;
  if not Matches then
    FMismatches.Add(Format('%s: expected an object of the class "%s", got "%s"', [AName, AClassName, Actual]));
  if ASameAs = '' then Exit;
  Other := Evaluated(ADebugger, ASameAs, Hint);
  if Hint <> '' then
    Other := '<failed: ' + Hint + '>';
  if Other <> Actual then
    FMismatches.Add(Format('%s is "%s", %s is "%s": expected the same object', [AName, Actual, ASameAs, Other]));
end;

procedure TClosureSelfTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   The body of an anonymous method that uses the object of its method.
///   Self.X reads a member of the object: a field, a field of a record
///   field, a string, a field of the ancestor, a property. Self alone is
///   the object. A captured variable is read by its name, and behind Self
///   as well, because only the class of captured variables has a field of
///   that name; the same holds for the field Self of that class, so the
///   chain written out (Self.Self.X) reads what it read before.
///   In the body of an anonymous method inside an anonymous method the
///   object is reached through the instances of the enclosing bodies.
///   On the first line of a body nothing of this applies yet: Self does
///   not hold the instance there.
/// </summary>
procedure TClosureSelfTests.DoTestObjectOfBody(AUse64Bit, AUseTd32: Boolean);
var
  Debugger     : TDebugger;
  FirstLine    : String;
  FirstLineHint: String;
begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them: the line of the middle body
  // calls the inner one.
  Debugger := StartSession(AUseTd32, ['make begin', 'make body', 'nested middle', 'nested inner']);
  try
    WaitForMarker(Debugger, 'make begin');
    // On the first line of the body its parameter Self is not stored in
    // its home yet (the open point 6.53 of the format reference): the
    // local holds no instance, so nothing is listed as captured and no
    // name is rewritten.
    ExpectCapturedObject(Debugger, '');
    ExpectDeclined(Debugger, 'Self.FCsBase', 'Could not navigate "Self.FCsBase"');
    ExpectDeclined(Debugger, 'LCsLocal', 'Unknown variable');
    ExpectDeclined(Debugger, 'FCsBase', 'Unknown variable');
    // Self alone is still the local as it is -- whatever its home holds --
    // and not a chain through it.
    FirstLine := Evaluated(Debugger, 'Self', FirstLineHint);
    if (FirstLineHint <> '') or FirstLine.StartsWith(HostClass + ' @ ') then
      FMismatches.Add(Format('Self: expected the local as it is, got "%s" (%s)', [FirstLine, FirstLineHint]));
    ExpectNoMismatch('make begin');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'make body');
    ExpectCapturedObject(Debugger, 'Self');
    Expect(Debugger, 'Self.FCsBase', IntToStr(HostBase));
    Expect(Debugger, 'Self.FCsPoint.CsY', IntToStr(HostPointY));
    Expect(Debugger, 'Self.FCsName', HostName);
    Expect(Debugger, 'Self.FCsRoot', IntToStr(HostRoot));
    Expect(Debugger, 'Self.CsBase', IntToStr(HostBase));
    ExpectObject(Debugger, 'Self', HostClass, 'Self.Self');
    Expect(Debugger, 'LCsLocal', IntToStr(Seed + 11));
    Expect(Debugger, 'Self.LCsLocal', IntToStr(Seed + 11));
    Expect(Debugger, 'Self.Self.FCsBase', IntToStr(HostBase));
    Expect(Debugger, 'Self.Self.FCsPoint.CsX', IntToStr(HostPointX));
    // A member written without Self is the member of the captured object
    // (Test.DPT.ImplicitSelf has the cases).
    Expect(Debugger, 'FCsRoot', IntToStr(HostRoot));
    ExpectNoMismatch('make body');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'nested middle');
    ExpectCapturedObject(Debugger, 'Self');
    Expect(Debugger, 'Self.FCsBase', IntToStr(HostBase));
    Expect(Debugger, 'Self.FCsPoint.CsX', IntToStr(HostPointX));
    ExpectObject(Debugger, 'Self', HostClass, '');
    Expect(Debugger, 'LCsOuter', IntToStr(Seed + 22));
    Expect(Debugger, 'LCsMiddle', IntToStr(Seed + 23));
    ExpectNoMismatch('nested middle');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'nested inner');
    ExpectCapturedObject(Debugger, 'Self.___Parent');
    Expect(Debugger, 'Self.FCsBase', IntToStr(HostBase));
    Expect(Debugger, 'Self.FCsPoint.CsY', IntToStr(HostPointY));
    Expect(Debugger, 'Self.FCsRoot', IntToStr(HostRoot));
    ExpectObject(Debugger, 'Self', HostClass, '');
    Expect(Debugger, 'LCsOuter', IntToStr(Seed + 22));
    Expect(Debugger, 'LCsMiddle', IntToStr(Seed + 23));
    // Members without Self: the object is reached through the enclosing
    // body, for a field and for a property.
    Expect(Debugger, 'FCsRoot', IntToStr(HostRoot));
    Expect(Debugger, 'CsBase', IntToStr(HostBase));
    ExpectNoMismatch('nested inner');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   An anonymous method that does not use the object captures none: Self
///   stays the instance of the class of captured variables, its fields are
///   read behind it, and a field of the object's class is declined with a
///   hint that names the reason.
///   A captured local with the name of a field of the object's class: the
///   name alone is the local, behind Self it is the field of the object --
///   in the method that creates the anonymous method and in its body.
/// </summary>
procedure TClosureSelfTests.DoTestNoObjectAndNamesake(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUseTd32, ['no self', 'shadow outer', 'shadow']);
  try
    WaitForMarker(Debugger, 'no self');
    ExpectCapturedObject(Debugger, '');
    Expect(Debugger, 'LCsFree', IntToStr(Seed + 34));
    Expect(Debugger, 'Self.LCsFree', IntToStr(Seed + 34));
    ExpectObject(Debugger, 'Self', ClosureMarker, '');
    ExpectDeclined(Debugger, 'Self.FCsBase', 'captured no object');
    ExpectNoMismatch('no self');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'shadow outer');
    ExpectCapturedObject(Debugger, '__frame');
    Expect(Debugger, 'FCsBase', IntToStr(Seed + 45));
    Expect(Debugger, 'Self.FCsBase', IntToStr(HostBase));
    Expect(Debugger, 'Self.FCsPoint.CsY', IntToStr(HostPointY));
    ExpectObject(Debugger, 'Self', HostClass, '');
    // A member written without Self, in a method whose Self is a
    // captured parameter.
    Expect(Debugger, 'FCsRoot', IntToStr(HostRoot));
    ExpectNoMismatch('shadow outer');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'shadow');
    ExpectCapturedObject(Debugger, 'Self');
    Expect(Debugger, 'FCsBase', IntToStr(Seed + 45));
    Expect(Debugger, 'Self.FCsBase', IntToStr(HostBase));
    Expect(Debugger, 'Self.Self.FCsBase', IntToStr(HostBase));
    Expect(Debugger, 'Self.FCsPoint.CsY', IntToStr(HostPointY));
    ExpectObject(Debugger, 'Self', HostClass, 'Self.Self');
    ExpectNoMismatch('shadow');
  finally
    Debugger.Free;
  end;
end;

procedure TClosureSelfTests.TestObjectOfBody32;
begin
  DoTestObjectOfBody(False, True);
end;

procedure TClosureSelfTests.TestObjectOfBodyRsmOnly32;
begin
  DoTestObjectOfBody(False, False);
end;

procedure TClosureSelfTests.TestNoObjectAndNamesake32;
begin
  DoTestNoObjectAndNamesake(False, True);
end;

procedure TClosureSelfTests.TestNoObjectAndNamesakeRsmOnly32;
begin
  DoTestNoObjectAndNamesake(False, False);
end;

{$IFDEF CPUX64}
procedure TClosureSelfTests.TestObjectOfBody64;
begin
  DoTestObjectOfBody(True, True);
end;

procedure TClosureSelfTests.TestObjectOfBodyRsmOnly64;
begin
  DoTestObjectOfBody(True, False);
end;

procedure TClosureSelfTests.TestNoObjectAndNamesake64;
begin
  DoTestNoObjectAndNamesake(True, True);
end;

procedure TClosureSelfTests.TestNoObjectAndNamesakeRsmOnly64;
begin
  DoTestNoObjectAndNamesake(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TClosureSelfTests);

end.
