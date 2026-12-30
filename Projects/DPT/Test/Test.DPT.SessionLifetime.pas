// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.SessionLifetime;

// How long a debugger takes to end: Terminate and the destructor wait
// for the debug loop, and only for one that exists. A debugger that never
// ran a loop, one whose loop could not start, and one that was ended
// before its loop began all have nothing to wait for.

interface

uses

  Winapi.Windows,

  System.Classes,
  System.Diagnostics,
  System.SyncObjs,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger;

type

  [TestFixture]
  TSessionLifetimeTests = class
  private
    const
      /// <summary>
      ///   What ending a debugger may take when there is no loop to wait
      ///   for. The wait it must not run into is five seconds long.
      /// </summary>
      PromptMs = 2000;
    var
      FExitSeen: Boolean;
    procedure OnProcessExit(Sender: TObject; ExitCode: Cardinal);
    function  ResolveExePath: String;
  public
    [Test]
    procedure TestFreeWithoutSessionIsPrompt;
    [Test]
    procedure TestFreeAfterFailedStartIsPrompt;
    [Test]
    procedure TestStartAfterTerminateLaunchesNothing;
    [Test]
    procedure TestTerminateWaitsForTheDebugLoop;
  end;

implementation

{ TSessionLifetimeTests }

procedure TSessionLifetimeTests.OnProcessExit(Sender: TObject; ExitCode: Cardinal);
begin
  FExitSeen := True;
end;

function TSessionLifetimeTests.ResolveExePath: String;
begin
  Result := ExpandFileName('Projects\DPT\Test\Win32\DebugTarget.exe');
  if not FileExists(Result) then
    Result := ExpandFileName('Win32\DebugTarget.exe');
end;

/// <summary>
///   A debugger that never started a debug loop has none to wait for when
///   it is freed.
/// </summary>
procedure TSessionLifetimeTests.TestFreeWithoutSessionIsPrompt;
var
  Debugger: TDebugger;
  Watch   : TStopwatch;
begin
  Debugger := TDebugger.Create;
  Watch := TStopwatch.StartNew;
  Debugger.Free;
  Assert.IsTrue(Watch.ElapsedMilliseconds < PromptMs,
    Format('Freeing a debugger without a session took %d ms', [Watch.ElapsedMilliseconds]));
end;

/// <summary>
///   A debug loop that could not start its process has ended, although by
///   an exception: whoever waits for a breakpoint of that session hears
///   of it at once, and freeing the debugger does not wait for the loop
///   any longer.
/// </summary>
procedure TSessionLifetimeTests.TestFreeAfterFailedStartIsPrompt;
var
  Debugger: TDebugger;
  Missing : String;
  Watch   : TStopwatch;
begin
  Missing := ChangeFileExt(ResolveExePath, '.NoSuchProgram.exe');
  Assert.IsFalse(FileExists(Missing), 'The program to fail on must not exist: ' + Missing);

  Debugger := TDebugger.Create;
  try
    TDebuggerThread.Create(Debugger, Missing);
    // Waiting here also makes sure that the start was tried and failed
    // before the debugger is freed; freed earlier, the loop never begins.
    Watch := TStopwatch.StartNew;
    Assert.IsNull(Debugger.WaitForBreakpoint(5000), 'No breakpoint without a process');
    Assert.IsTrue(Watch.ElapsedMilliseconds < PromptMs,
      Format('Waiting for a breakpoint of a process that could not start took %d ms', [Watch.ElapsedMilliseconds]));
    Watch := TStopwatch.StartNew;
  finally
    Debugger.Free;
  end;
  Assert.IsTrue(Watch.ElapsedMilliseconds < PromptMs,
    Format('Freeing a debugger whose process could not start took %d ms', [Watch.ElapsedMilliseconds]));
end;

/// <summary>
///   A debugger that was ended before its debug loop began must not start
///   the process after all: the loop returns at once and reports no exit.
///   The loop runs on a thread of its own so that a debugger that does
///   start the process fails this test instead of blocking it.
/// </summary>
procedure TSessionLifetimeTests.TestStartAfterTerminateLaunchesNothing;
var
  Debugger: TDebugger;
  Done    : TEvent;
  ExePath : String;
  Returned: Boolean;
begin
  ExePath := ResolveExePath;
  Assert.IsTrue(FileExists(ExePath), 'Fixture missing: ' + ExePath);

  FExitSeen := False;
  Done := TEvent.Create(nil, True, False, '');
  Debugger := TDebugger.Create;
  Debugger.OnProcessExit := OnProcessExit;
  Debugger.Terminate;
  TThread.CreateAnonymousThread(
    procedure
    begin
      try
        Debugger.StartDebugging(ExePath);
      finally
        Done.SetEvent;
      end;
    end).Start;
  Returned := Done.WaitFor(PromptMs) = wrSignaled;
  // A loop that is still running holds the debugger and the event; both
  // are left to it then.
  if not Returned then
    Assert.Fail('The debug loop of an ended debugger did not return at once');
  Debugger.Free;
  Done.Free;
  Assert.IsFalse(FExitSeen, 'An ended debugger must not run the process');
end;

/// <summary>
///   Terminate returns only when the debug loop has ended: the exit of the
///   process has been reported by then.
/// </summary>
procedure TSessionLifetimeTests.TestTerminateWaitsForTheDebugLoop;
var
  Debugger: TDebugger;
  ExePath : String;
begin
  ExePath := ResolveExePath;
  Assert.IsTrue(FileExists(ExePath), 'Fixture missing: ' + ExePath);

  FExitSeen := False;
  Debugger := TDebugger.Create;
  try
    Debugger.OnProcessExit := OnProcessExit;
    TDebuggerThread.Create(Debugger, ExePath);
    Debugger.WaitForReady(5000);
    Debugger.Terminate;
    Assert.IsTrue(FExitSeen, 'Terminate returned before the debug loop saw the process end');
  finally
    Debugger.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSessionLifetimeTests);

end.
