// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.CharTypes;

// Variables of the character types in evaluate. The symbol file names the
// declared type of a local, a field and a unit variable (Char, WideChar,
// AnsiChar), and that name picks the formatter and the width of the read:
// two bytes for Char and WideChar, one for AnsiChar. The value is shown as
// the quoted character with its code in parentheses, or as the code alone
// for a character that does not print (FormatCharCode).
//
// The fixture DebugTarget.CharTypes.pas declares the variables. Breakpoint
// lines are looked up through the "// CT-BP: <name>" marker comments; the
// expected values follow from the seed DebugTarget.dpr passes to the probe.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Td32.Reader;

type

  [TestFixture]
  TCharTypeTests = class
  private
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String; const AType: String = '');
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(const AMarker: String): Integer;
    function  ResolveExePath: String;
    function  StartSession(AUseTd32: Boolean; const AMarker: String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
    procedure DoTestLocals(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestFields(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestTd32Types(AUse64Bit: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestFormatCharCode;
    [Test]
    procedure TestLocals32;
    [Test]
    procedure TestLocalsRsmOnly32;
    [Test]
    procedure TestFields32;
    [Test]
    procedure TestFieldsRsmOnly32;
    [Test]
    procedure TestTd32Types32;
{$IFDEF CPUX64}
    [Test]
    procedure TestLocals64;
    [Test]
    procedure TestLocalsRsmOnly64;
    [Test]
    procedure TestFields64;
    [Test]
    procedure TestFieldsRsmOnly64;
    [Test]
    procedure TestTd32Types64;
{$ENDIF}
  end;

implementation

const
  FixtureFile    = 'DebugTarget.CharTypes.pas';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to CharTypesProbe, and what the
  // fixture makes of it (CtLetter .. CtAnsiHigh).
  Seed         = 200;
  CtLetter     = '''A'' (#65)';
  CtUmlaut     = '''' + #228 + ''' (#228)';
  CtEuro       = '''' + #8364 + ''' (#8364)';
  CtTab        = '#9';
  CtApostrophe = ''''''''' (#39)';
  CtAnsiLetter = '''a'' (#97)';
  CtAnsiHigh   = '#200';

{ TCharTypeTests }

procedure TCharTypeTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TCharTypeTests.TearDown;
begin
  FreeAndNil(FMismatches);
end;

function TCharTypeTests.ResolveExePath: String;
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
function TCharTypeTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// CT-BP: ' + AMarker;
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
///   line of AMarker and resumes it from the entry point. The caller owns
///   the debugger. AUseTd32 False makes the session ignore the TD32
///   information of the fixture, as for an executable built without it.
/// </summary>
function TCharTypeTests.StartSession(AUseTd32: Boolean; const AMarker: String): TDebugger;
var
  ExePath: String;
begin
  ExePath := ResolveExePath;
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Result.LoadDebugInfoFromExe(ExePath);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    Assert.IsTrue(Result.SetBreakpoint(FixtureFile, MarkerLine(AMarker)),
      'Could not set the breakpoint for marker ' + AMarker);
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
procedure TCharTypeTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AMarker), Stack[0].LineNumber, 'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   Notes a mismatch unless evaluate AName, with the type argument AType
///   or without one, yields AExpected, alone or followed by a blank and
///   more (the integer formatter appends the hexadecimal form).
/// </summary>
procedure TCharTypeTests.Expect(ADebugger: TDebugger; const AName, AExpected: String; const AType: String);
var
  Actual   : String;
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
begin
  EvalType := AType;
  try
    if ADebugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint) then
      Actual := EvalValue
    else
      Actual := '<failed: ' + EvalHint + '>';
  except
    on E: Exception do
      Actual := '<' + E.ClassName + ': ' + E.Message + '>';
  end;
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
  begin
    if AType <> '' then
      Actual := Actual + '" as ' + AType + ' "';
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
  end;
end;

procedure TCharTypeTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   How a character is shown: quoted, with its code, when it prints; the
///   code alone otherwise. An apostrophe is doubled inside the quotes.
///   Control characters, the surrogates and the two noncharacters at the
///   end of the plane do not print, and no AnsiChar beyond 126 does: what
///   it stands for depends on a code page the value does not carry.
/// </summary>
procedure TCharTypeTests.TestFormatCharCode;
begin
  Assert.AreEqual('''A'' (#65)', FormatCharCode(65, False));
  Assert.AreEqual('''A'' (#65)', FormatCharCode(65, True));
  Assert.AreEqual(''' '' (#32)', FormatCharCode(32, False));
  Assert.AreEqual('''~'' (#126)', FormatCharCode(126, True));
  Assert.AreEqual(''''''''' (#39)', FormatCharCode(39, False));
  Assert.AreEqual('#0', FormatCharCode(0, False));
  Assert.AreEqual('#31', FormatCharCode(31, True));
  Assert.AreEqual('#127', FormatCharCode(127, False));
  Assert.AreEqual('#159', FormatCharCode(159, False));
  Assert.AreEqual('''' + #160 + ''' (#160)', FormatCharCode(160, False));
  Assert.AreEqual('#160', FormatCharCode(160, True));
  Assert.AreEqual('#255', FormatCharCode(255, True));
  Assert.AreEqual('''' + #255 + ''' (#255)', FormatCharCode(255, False));
  Assert.AreEqual('''' + #$D7FF + ''' (#55295)', FormatCharCode($D7FF, False));
  Assert.AreEqual('#55296', FormatCharCode($D800, False));
  Assert.AreEqual('#57343', FormatCharCode($DFFF, False));
  Assert.AreEqual('''' + #$E000 + ''' (#57344)', FormatCharCode($E000, False));
  Assert.AreEqual('#65534', FormatCharCode($FFFE, False));
  Assert.AreEqual('#65535', FormatCharCode($FFFF, False));
end;

/// <summary>
///   Locals, parameters and unit variables of the character types, alone
///   and as fields of a record, at a stop in CtLocals. Each is typed by
///   the name of its declared type and read at its width: the neighbours
///   on both sides keep their values, and an AnsiChar is not read with the
///   byte behind it. With a type argument the same formatters apply.
/// </summary>
procedure TCharTypeTests.DoTestLocals(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, 'locals');
  try
    WaitForMarker(Debugger, 'locals');
    Expect(Debugger, 'LCtWide', CtLetter);
    Expect(Debugger, 'LCtAnsi', CtAnsiLetter);
    Expect(Debugger, 'LCtWChar', CtEuro);
    Expect(Debugger, 'LCtTab', CtTab);
    Expect(Debugger, 'LCtQuote', CtApostrophe);
    Expect(Debugger, 'ACtParam', CtUmlaut);
    Expect(Debugger, 'ACtAnsiParam', CtAnsiHigh);
    Expect(Debugger, 'LCtBefore', IntToStr(Seed + 5));
    Expect(Debugger, 'LCtAfter', IntToStr(Seed + 8));
    Expect(Debugger, 'LCtRec.CtTag', IntToStr(Seed + 6));
    Expect(Debugger, 'LCtRec.CtWide', CtUmlaut);
    Expect(Debugger, 'LCtRec.CtAnsi', CtAnsiHigh);
    Expect(Debugger, 'LCtRec.CtAfter', IntToStr(Seed + 7));
    Expect(Debugger, 'GCtWide', CtEuro);
    Expect(Debugger, 'GCtAnsi', CtAnsiLetter);
    Expect(Debugger, 'GCtRec.CtTag', IntToStr(Seed + 9));
    Expect(Debugger, 'GCtRec.CtWide', CtTab);
    Expect(Debugger, 'GCtRec.CtAnsi', CtAnsiHigh);
    Expect(Debugger, 'GCtRec.CtAfter', IntToStr(Seed + 10));
    // With a type argument
    Expect(Debugger, 'LCtWChar', CtEuro, 'char');
    Expect(Debugger, 'LCtWChar', CtEuro, 'widechar');
    Expect(Debugger, 'LCtAnsi', CtAnsiLetter, 'ansichar');
    Expect(Debugger, 'LCtRec.CtAnsi', CtAnsiHigh, 'ansichar');
    Expect(Debugger, 'GCtRec.CtWide', CtTab, 'char');
    ExpectNoMismatch('locals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Fields of the character types of a class, and of a record in it, at a
///   stop in a method.
/// </summary>
procedure TCharTypeTests.DoTestFields(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, 'fields');
  try
    WaitForMarker(Debugger, 'fields');
    Expect(Debugger, 'Self.FCtBefore', IntToStr(Seed + 1));
    Expect(Debugger, 'Self.FCtWide', CtUmlaut);
    Expect(Debugger, 'Self.FCtAnsi', CtAnsiHigh);
    Expect(Debugger, 'Self.FCtWChar', CtEuro);
    Expect(Debugger, 'Self.FCtRec.CtTag', IntToStr(Seed + 2));
    Expect(Debugger, 'Self.FCtRec.CtWide', CtLetter);
    Expect(Debugger, 'Self.FCtRec.CtAnsi', CtAnsiLetter);
    Expect(Debugger, 'Self.FCtRec.CtAfter', IntToStr(Seed + 3));
    Expect(Debugger, 'Self.FCtAfter', IntToStr(Seed + 4));
    ExpectNoMismatch('fields');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   What TD32 says about the character types: a Char and a WideChar have
///   the type Td32WideChar, an AnsiChar Td32AnsiChar, as fields of the
///   record and as locals. With these the walk through TD32 types a field
///   it reaches by itself: the dotted name of a character field in a
///   record is resolved by that walk, not handed on to the one through the
///   symbol file.
/// </summary>
procedure TCharTypeTests.DoTestTd32Types(AUse64Bit: Boolean);
const
  Td32AnsiChar = $61;   // CodeView "Pascal char"
  Td32WideChar = $71;   // CodeView wide character
var
  Debugger: TDebugger;
  Phases  : TStringList;

  function MemberType(const AStruct, AMember: String): UInt32;
  begin
    Result := 0;
    for var I: Integer := 0 to Debugger.Td32Reader.Classes.Count - 1 do
      if SameText(Debugger.Td32Reader.Classes[I].Name, AStruct) then
        for var M: Integer := 0 to Debugger.Td32Reader.Classes[I].Members.Count - 1 do
          if SameText(Debugger.Td32Reader.Classes[I].Members[M].Name, AMember) then
            Result := Debugger.Td32Reader.Classes[I].Members[M].TypeIdx;
  end;

  function LocalType(const AProc, ALocal: String): UInt32;
  begin
    Result := 0;
    for var I: Integer := 0 to Debugger.Td32Reader.Procs.Count - 1 do
      if Debugger.Td32Reader.Procs[I].Name.EndsWith(AProc) then
        for var L: Integer := 0 to Debugger.Td32Reader.Procs[I].Locals.Count - 1 do
          if SameText(Debugger.Td32Reader.Procs[I].Locals[L].Name, ALocal) then
            Result := Debugger.Td32Reader.Procs[I].Locals[L].TypeIdx;
  end;

  procedure ExpectByTd32(const AName, AExpected: String);
  var
    EvalHint : String;
    EvalType : String;
    EvalValue: String;
  begin
    Phases.Clear;
    EvalType := '';
    if not Debugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint,
         procedure(APhase: String)
         begin
           Phases.Add(APhase);
         end) then
      FMismatches.Add(AName + ': ' + EvalHint)
    else if EvalValue <> AExpected then
      FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, EvalValue]))
    else if Phases.IndexOf('td32 dotted-walk resolved') < 0 then
      FMismatches.Add(AName + ': not resolved by the walk through TD32');
  end;

begin
  FUse64Bit := AUse64Bit;
  Phases := TStringList.Create;
  Debugger := StartSession(True, 'locals');
  try
    Assert.AreEqual(UInt32(Td32WideChar), MemberType('TCtRecord', 'CtWide'), 'TCtRecord.CtWide');
    Assert.AreEqual(UInt32(Td32AnsiChar), MemberType('TCtRecord', 'CtAnsi'), 'TCtRecord.CtAnsi');
    Assert.AreEqual(UInt32(Td32WideChar), MemberType('TCtHolder', 'FCtWChar'), 'TCtHolder.FCtWChar');
    Assert.AreEqual(UInt32(Td32WideChar), LocalType('CtLocals', 'LCtWide'), 'LCtWide');
    Assert.AreEqual(UInt32(Td32WideChar), LocalType('CtLocals', 'LCtWChar'), 'LCtWChar');
    Assert.AreEqual(UInt32(Td32AnsiChar), LocalType('CtLocals', 'LCtAnsi'), 'LCtAnsi');

    WaitForMarker(Debugger, 'locals');
    ExpectByTd32('LCtRec.CtWide', CtUmlaut);
    ExpectByTd32('LCtRec.CtAnsi', CtAnsiHigh);
    ExpectNoMismatch('locals');
  finally
    Debugger.Free;
    Phases.Free;
  end;
end;

procedure TCharTypeTests.TestTd32Types32;
begin
  DoTestTd32Types(False);
end;

{$IFDEF CPUX64}
procedure TCharTypeTests.TestTd32Types64;
begin
  DoTestTd32Types(True);
end;
{$ENDIF}

procedure TCharTypeTests.TestLocals32;
begin
  DoTestLocals(False, True);
end;

procedure TCharTypeTests.TestLocalsRsmOnly32;
begin
  DoTestLocals(False, False);
end;

procedure TCharTypeTests.TestFields32;
begin
  DoTestFields(False, True);
end;

procedure TCharTypeTests.TestFieldsRsmOnly32;
begin
  DoTestFields(False, False);
end;

{$IFDEF CPUX64}
procedure TCharTypeTests.TestLocals64;
begin
  DoTestLocals(True, True);
end;

procedure TCharTypeTests.TestLocalsRsmOnly64;
begin
  DoTestLocals(True, False);
end;

procedure TCharTypeTests.TestFields64;
begin
  DoTestFields(True, True);
end;

procedure TCharTypeTests.TestFieldsRsmOnly64;
begin
  DoTestFields(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TCharTypeTests);

end.
