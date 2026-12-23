unit Test.DPT.PauseSignals;

interface

uses
  Winapi.Windows,
  System.Classes,
  System.SysUtils,
  DUnitX.TestFramework,
  DPT.Debugger;

type
  /// <summary>
  ///   The debug loop tells its caller that the target has paused and then
  ///   waits for the signal to go on. What the caller asks for right after
  ///   being told -- to continue, to step, to call a getter in the target --
  ///   must not be lost, however soon it comes. It was: the loop cleared
  ///   the signal only after it had announced the pause, so a request that
  ///   arrived in between was wiped out and the target stayed frozen.
  ///
  ///   "At once" is a matter of luck on an idle machine (about one live
  ///   test in a hundred lost its continue). Each test here makes it
  ///   certain: the process is held on one processor and the test thread
  ///   gets the highest priority, so it runs the very moment the debug loop
  ///   signals it, and the loop only goes on when the test thread waits
  ///   again.
  /// </summary>
  [TestFixture]
  TPauseSignalTests = class
  private
    FAhead          : Boolean;
    FExceptionPauses: Integer;
    FOldAffinity    : NativeUInt;
    FOldPriority    : Integer;
    FUse64Bit       : Boolean;
    function  ExePath: String;
    function  LeadingNumber(ADebugger: TDebugger; const AName: String): Integer;
    function  MarkerLine(const AMarker: String): Integer;
    procedure OnException(Sender: TObject; const AExceptionRecord: TExceptionRecord; const AFirstChance: Boolean;
      var AHandled: Boolean);
    procedure PausedAt(ADebugger: TDebugger; const AMarker: String; ATimeoutMs: Cardinal; const AAfter: String);
    procedure RunAheadOfTheDebugLoop;
    procedure RunAsUsual;
    function  StartSession(AUse64Bit: Boolean; const AMarkers: array of String; APauseOnExceptions: Boolean): TDebugger;
    procedure SteppedOnce(ADebugger: TDebugger; var ALine: Integer; const AAfter: String);
    procedure DoTestContinueAfterBreakpoint(AUse64Bit: Boolean);
    procedure DoTestContinueAfterCall(AUse64Bit: Boolean);
    procedure DoTestContinueAfterException(AUse64Bit: Boolean);
    procedure DoTestStepAfterStep(AUse64Bit: Boolean);
  public
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestContinueAfterBreakpoint32;
    [Test]
    procedure TestContinueAfterCall32;
    [Test]
    procedure TestContinueAfterException32;
    [Test]
    procedure TestStepAfterStep32;
{$IFDEF CPUX64}
    [Test]
    procedure TestContinueAfterBreakpoint64;
    [Test]
    procedure TestContinueAfterCall64;
    [Test]
    procedure TestContinueAfterException64;
    [Test]
    procedure TestStepAfterStep64;
{$ENDIF}
  end;

implementation

const
  FixtureFile     = 'DebugTarget.Properties.pas';
  // The first pause of a session: the target has to start and run there.
  PauseTimeoutMs  = 10000;
  // A pause that follows a request. A lost request never ends, so this is
  // how long a red test waits; a green one takes milliseconds.
  FollowTimeoutMs = 5000;

{ TPauseSignalTests }

procedure TPauseSignalTests.TearDown;
begin
  RunAsUsual;
end;

function TPauseSignalTests.ExePath: String;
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
function TPauseSignalTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// PR-BP: ' + AMarker;
  Source := ExpandFileName(ExtractFilePath(ExePath) + '..\' + FixtureFile);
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
///   Lets the calling thread run ahead of every other thread of the
///   process: one processor for the whole process, the highest priority for
///   this thread. A thread that signals this one is then set aside on the
///   spot and only goes on when this one waits. RunAsUsual undoes it.
/// </summary>
procedure TPauseSignalTests.RunAheadOfTheDebugLoop;
var
  ProcessMask: NativeUInt;
  SystemMask : NativeUInt;
begin
  if FAhead then
    Exit;
  Assert.IsTrue(GetProcessAffinityMask(GetCurrentProcess, ProcessMask, SystemMask), 'Could not read the affinity');
  FOldAffinity := ProcessMask;
  FOldPriority := GetThreadPriority(GetCurrentThread);
  // The lowest processor the process may use.
  Assert.IsTrue(SetProcessAffinityMask(GetCurrentProcess, ProcessMask and ((not ProcessMask) + 1)),
    'Could not hold the process on one processor');
  FAhead := True;
  Assert.IsTrue(SetThreadPriority(GetCurrentThread, THREAD_PRIORITY_TIME_CRITICAL), 'Could not raise the priority');
end;

procedure TPauseSignalTests.RunAsUsual;
begin
  if not FAhead then
    Exit;
  FAhead := False;
  SetThreadPriority(GetCurrentThread, FOldPriority);
  SetProcessAffinityMask(GetCurrentProcess, FOldAffinity);
end;

/// <summary>
///   Pauses the session on every exception of the target it is asked
///   about and counts those pauses. It does not continue: that is the
///   test's part.
/// </summary>
procedure TPauseSignalTests.OnException(Sender: TObject; const AExceptionRecord: TExceptionRecord;
  const AFirstChance: Boolean; var AHandled: Boolean);
begin
  Inc(FExceptionPauses);
  AHandled := True;
end;

/// <summary>
///   Starts the fixture under a fresh debugger with a breakpoint on the
///   line of each of AMarkers and resumes it from the entry point, with
///   the calling thread running ahead of the debug loop from before that
///   loop exists. The caller owns the debugger.
/// </summary>
function TPauseSignalTests.StartSession(AUse64Bit: Boolean; const AMarkers: array of String;
  APauseOnExceptions: Boolean): TDebugger;
var
  Marker: String;
  Path  : String;
begin
  FUse64Bit := AUse64Bit;
  FExceptionPauses := 0;
  Path := ExePath;
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(Path, '.map'));
    Result.LoadDebugInfoFromExe(Path);
    for Marker in AMarkers do
      Assert.IsTrue(Result.SetBreakpoint(FixtureFile, MarkerLine(Marker)),
        'Could not set the breakpoint for marker ' + Marker);
    if APauseOnExceptions then
      Result.OnException := OnException;
    RunAheadOfTheDebugLoop;
    TDebuggerThread.Create(Result, Path);
    Result.WaitForReady(5000);
    Result.ResumeExecution;
  except
    Result.Free;
    raise;
  end;
end;

/// <summary>
///   Waits for the pause on the line of AMarker. AAfter names what was
///   asked for right before, for the message of a pause that never came.
///   The line is looked up before the wait: reading the fixture after it
///   would make this thread wait for the disk, and the debug loop would
///   get the time the tests are there to deny it.
/// </summary>
procedure TPauseSignalTests.PausedAt(ADebugger: TDebugger; const AMarker: String; ATimeoutMs: Cardinal;
  const AAfter: String);
var
  Hit : TBreakpoint;
  Line: Integer;
begin
  Line := MarkerLine(AMarker);
  Hit := ADebugger.WaitForBreakpoint(ATimeoutMs);
  Assert.IsNotNull(Hit, Format('The target did not reach marker "%s": %s was lost.', [AMarker, AAfter]));
  Assert.AreEqual(Line, Hit.LineNumber, 'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   Steps over one line and waits for the pause of that step, which has
///   to be on another line than ALine; ALine is then that line.
/// </summary>
procedure TPauseSignalTests.SteppedOnce(ADebugger: TDebugger; var ALine: Integer; const AAfter: String);
var
  Hit: TBreakpoint;
begin
  ADebugger.StepOver;
  Hit := ADebugger.WaitForBreakpoint(FollowTimeoutMs);
  Assert.IsNotNull(Hit, Format('The step from line %d did not end: the step asked for right after %s was lost.',
    [ALine, AAfter]));
  Assert.IsTrue(ADebugger.LastPauseWasStep, 'The pause after a step is expected to be that of the step');
  Assert.AreNotEqual(ALine, Hit.LineNumber, 'A step is expected to end on another line');
  ALine := Hit.LineNumber;
end;

/// <summary>
///   The number evaluate shows for AName, which may be followed by more
///   text.
/// </summary>
function TPauseSignalTests.LeadingNumber(ADebugger: TDebugger; const AName: String): Integer;
var
  EvalType : String;
  EvalValue: String;
  Hint     : String;
begin
  EvalType := '';
  Assert.IsTrue(ADebugger.EvaluateVariable(AName, EvalType, EvalValue, Hint),
    Format('evaluate did not read %s: %s', [AName, Hint]));
  Assert.IsTrue(TryStrToInt((EvalValue + ' ').Split([' '])[0], Result),
    Format('evaluate of %s is expected to show a number, got "%s"', [AName, EvalValue]));
end;

/// <summary>
///   A continue that follows the pause on a breakpoint at once takes the
///   target to the next breakpoint, twice in a row.
/// </summary>
procedure TPauseSignalTests.DoTestContinueAfterBreakpoint(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, ['generic child', 'far child', 'locals'], False);
  try
    PausedAt(Debugger, 'generic child', PauseTimeoutMs, 'the start');
    Debugger.ResumeExecution;
    PausedAt(Debugger, 'far child', FollowTimeoutMs, 'the continue right after the pause on a breakpoint');
    Debugger.ResumeExecution;
    PausedAt(Debugger, 'locals', FollowTimeoutMs, 'the continue right after the pause on a breakpoint');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A getter is called in the target while it is paused. The call that
///   follows the return of the first at once is served, and so is the
///   continue that follows the return of the second. PrGcVirt is read by a
///   virtual getter that adds 7000 to the field PrGcField reads, so the
///   value shows that the getter ran.
/// </summary>
procedure TPauseSignalTests.DoTestContinueAfterCall(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Field   : Integer;
begin
  Debugger := StartSession(AUse64Bit, ['generic child', 'far child'], False);
  try
    PausedAt(Debugger, 'generic child', PauseTimeoutMs, 'the start');
    Field := LeadingNumber(Debugger, 'Self.PrGcField');
    Assert.AreEqual(Field + 7000, LeadingNumber(Debugger, 'Self.PrGcVirt'), 'The first call of the getter');
    Assert.AreEqual(Field + 7000, LeadingNumber(Debugger, 'Self.PrGcVirt'),
      'The call asked for right after the return of the first');
    Debugger.ResumeExecution;
    PausedAt(Debugger, 'far child', FollowTimeoutMs, 'the continue right after the return of a call in the target');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A session that pauses on the exceptions of the target: the continue
///   that follows such a pause at once takes the target on, up to the
///   breakpoint behind the exception the fixture program raises at its
///   start.
/// </summary>
procedure TPauseSignalTests.DoTestContinueAfterException(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Hit     : TBreakpoint;
  HostLine: Integer;
  Seen    : Integer;
begin
  HostLine := MarkerLine('host');
  Debugger := StartSession(AUse64Bit, ['host'], True);
  try
    Seen := 0;
    repeat
      // A pause on an exception has no breakpoint; the count tells it from
      // a pause that never came.
      Hit := Debugger.WaitForBreakpoint(PauseTimeoutMs);
      if Hit <> nil then
        Break;
      Assert.IsTrue(FExceptionPauses > Seen, Format('The target did not go on after the pause on exception %d: ' +
        'the continue right after that pause was lost.', [Seen]));
      Seen := FExceptionPauses;
      Debugger.ResumeExecution;
    until False;
    Assert.IsTrue(Seen > 0, 'The fixture is expected to raise an exception before the marker');
    Assert.AreEqual(HostLine, Hit.LineNumber, 'Paused on another line than marker host');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A step that follows the pause of the step before at once is carried
///   out, and so is a continue. From the marker "host" the steps end by
///   single-stepping onto the next line, from the marker "locals" by
///   running a called routine to its return: the two places where the
///   debug loop pauses after a step.
/// </summary>
procedure TPauseSignalTests.DoTestStepAfterStep(AUse64Bit: Boolean);
var
  Debugger  : TDebugger;
  HostLine  : Integer;
  Line      : Integer;
  LocalsLine: Integer;
begin
  HostLine := MarkerLine('host');
  LocalsLine := MarkerLine('locals');
  Debugger := StartSession(AUse64Bit, ['host', 'locals'], False);
  try
    PausedAt(Debugger, 'host', PauseTimeoutMs, 'the start');
    Line := HostLine;
    SteppedOnce(Debugger, Line, 'the pause on a breakpoint');
    SteppedOnce(Debugger, Line, 'the pause of a step');
    SteppedOnce(Debugger, Line, 'the pause of a step');
    Debugger.ResumeExecution;
    PausedAt(Debugger, 'locals', FollowTimeoutMs, 'the continue right after the pause of a step');
    Line := LocalsLine;
    SteppedOnce(Debugger, Line, 'the pause on a breakpoint');
    SteppedOnce(Debugger, Line, 'the pause of a step');
    SteppedOnce(Debugger, Line, 'the pause of a step');
    SteppedOnce(Debugger, Line, 'the pause of a step');
  finally
    Debugger.Free;
  end;
end;

procedure TPauseSignalTests.TestContinueAfterBreakpoint32;
begin
  DoTestContinueAfterBreakpoint(False);
end;

procedure TPauseSignalTests.TestContinueAfterCall32;
begin
  DoTestContinueAfterCall(False);
end;

procedure TPauseSignalTests.TestContinueAfterException32;
begin
  DoTestContinueAfterException(False);
end;

procedure TPauseSignalTests.TestStepAfterStep32;
begin
  DoTestStepAfterStep(False);
end;

{$IFDEF CPUX64}
procedure TPauseSignalTests.TestContinueAfterBreakpoint64;
begin
  DoTestContinueAfterBreakpoint(True);
end;

procedure TPauseSignalTests.TestContinueAfterCall64;
begin
  DoTestContinueAfterCall(True);
end;

procedure TPauseSignalTests.TestContinueAfterException64;
begin
  DoTestContinueAfterException(True);
end;

procedure TPauseSignalTests.TestStepAfterStep64;
begin
  DoTestStepAfterStep(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TPauseSignalTests);

end.
