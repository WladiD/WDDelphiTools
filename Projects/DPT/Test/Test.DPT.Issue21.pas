// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Issue21;

// Regression pins for GitHub issue #21
// (https://github.com/WladiD/WDDelphiTools/issues/21):
//
//   1. start_debug_session must build with DCC_ForceExecute=true so the dcc
//      search paths travel in a .cmds file, not on the command line.
//   2. get_locals must never hand out the locals of a DIFFERENT routine than
//      the one the .map places the PC in (the "last nested routine instead
//      of the enclosing method" symptom). Four independent causes are pinned:
//      a $28 byte in front of a proc record swallowing that record, proc
//      names longer than 64 characters, several routines sharing one name
//      (same-named nested routines, overloads), and the consumer accepting
//      a neighbouring routine when the .rsm has no record for the PC.
//   3. Locals declared after a proc-local constant must survive the scan.
//   4. step_over must run a called routine and stop on the caller's next
//      line, reporting the pause as a step.
//
// The fixture lives in DebugTarget.Issue21.pas. Breakpoint lines are looked
// up at run time through its "// I21-BP: <name>" marker comments, and
// expected values are derived from the fixture's own arithmetic, so neither
// has to be re-pinned when the fixture grows.

interface

uses

  Winapi.Windows,

  System.Classes,
  System.IOUtils,
  System.JSON,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Build.Task,
  DPT.Debugger,
  DPT.Logger,
  DPT.MapFileParser,
  DPT.MCP.Server,
  DPT.Rsm.BufferIO,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,

  Test.DPT.McpFixture;

type

  [TestFixture]
  TIssue21Tests = class
  private
    function  FindLocal(const ALocals: TArray<TLocalVar>; const AName: String;
      out ALocal: TLocalVar): Boolean;
    function  LocalNames(const ALocals: TArray<TLocalVar>): String;
    function  MarkerLine(AUse64Bit: Boolean; const AMarker: String): Integer;
    function  ResolveExePath(AUse64Bit: Boolean): String;
    function  StartSession(const AExePath: String; AUse64Bit: Boolean;
      const AMarkers: array of String): TDebugger;
    function  WaitForPause(ADebugger: TDebugger; const AContext: String): TStackFrame;
    procedure DoTestLocalsAfterProcLocalConstAreKept(AUse64Bit: Boolean);
    procedure DoTestInlineVarsAfterProcLocalConstLive(AUse64Bit: Boolean);
    procedure DoTestSameNamedNestedRoutinesAreBothRegistered(AUse64Bit: Boolean);
    procedure DoTestSameNamedNestedRoutinesLive(AUse64Bit: Boolean);
    procedure DoTestLongQualifiedProcNameIsRegistered(AUse64Bit: Boolean);
    procedure DoTestLongQualifiedProcNameLive(AUse64Bit: Boolean);
    procedure DoTestProcMissingFromRsmYieldsNoForeignLocals(AUse64Bit: Boolean);
    procedure DoTestStepOverRunsCalledRoutines(AUse64Bit: Boolean);
    procedure DoTestStepOverWithAllBreakpointSlotsTaken(AUse64Bit: Boolean);
    procedure DoTestStepOverRecursiveCallStaysInActivation(AUse64Bit: Boolean);
    procedure DoTestOverloadsKeepTheirOwnLocals(AUse64Bit: Boolean);
    procedure DoTestProcAddressesMatchMap(AUse64Bit: Boolean);
    procedure DoTestStackTraceThroughRoutineSavingSecondRegister(AUse64Bit: Boolean);
    procedure DoTestStepIntoEntersCalledRoutine(AUse64Bit: Boolean);
    procedure DoTestStackParamBehindRegisterParamsLive(AUse64Bit: Boolean);
    procedure DoTestInlineForLoopVarLive(AUse64Bit: Boolean);
    procedure DoTestStackParamRecordsDecoded(AUse64Bit: Boolean);
    procedure DoTestStackParamsOfMethodLive(AUse64Bit: Boolean);
    procedure DoTestRegisterParamBehindStackParamLive(AUse64Bit: Boolean);
    procedure DoTestStackParamsOfOptimizedRoutineLive(AUse64Bit: Boolean);
    procedure DoTestLocalTypeIndexIsPerUnit(AUse64Bit: Boolean);
    procedure DoTestInlineVarsTypedByImportNameLive(AUse64Bit: Boolean);
  public
    [Test]
    procedure TestStartSessionForcesCmdsFileBuild;
    [Test]
    procedure TestMcpStepOverReportsStepAsPauseReason;
    [Test]
    procedure TestVarIntDecodesCapturedSamples;
    [Test]
    procedure TestVarUIntDecodesCapturedAddressSlots;
    [Test]
    procedure TestProcRecordBehindStray28ByteIsRegistered;
    [Test]
    procedure TestProcLocalConstantKindsAreConsumed;
    [Test]
    procedure TestStackParamAndBlockScopedInlineVarsDecode;
    [Test]
    procedure TestInlineVarWithTwoByteTypeIndexDecodes;
    [Test]
    procedure TestLocalsAfterProcLocalConstAreKept32;
    [Test]
    procedure TestInlineVarsAfterProcLocalConstLive32;
    [Test]
    procedure TestSameNamedNestedRoutinesAreBothRegistered32;
    [Test]
    procedure TestSameNamedNestedRoutinesLive32;
    [Test]
    procedure TestLongQualifiedProcNameIsRegistered32;
    [Test]
    procedure TestLongQualifiedProcNameLive32;
    [Test]
    procedure TestProcMissingFromRsmYieldsNoForeignLocals32;
    [Test]
    procedure TestStepOverRunsCalledRoutines32;
    [Test]
    procedure TestStepOverWithAllBreakpointSlotsTaken32;
    [Test]
    procedure TestStepOverRecursiveCallStaysInActivation32;
    [Test]
    procedure TestOverloadsKeepTheirOwnLocals32;
    [Test]
    procedure TestProcAddressesMatchMap32;
    [Test]
    procedure TestStackTraceThroughRoutineSavingSecondRegister32;
    [Test]
    procedure TestStepIntoEntersCalledRoutine32;
    [Test]
    procedure TestStackParamBehindRegisterParamsLive32;
    [Test]
    procedure TestInlineForLoopVarLive32;
    [Test]
    procedure TestStackParamRecordsDecoded32;
    [Test]
    procedure TestStackParamsOfMethodLive32;
    [Test]
    procedure TestRegisterParamBehindStackParamLive32;
    [Test]
    procedure TestStackParamsOfOptimizedRoutineLive32;
    [Test]
    procedure TestLocalTypeIndexIsPerUnit32;
    [Test]
    procedure TestInlineVarsTypedByImportNameLive32;
    {$IFDEF CPUX64}
    [Test]
    procedure TestLocalsAfterProcLocalConstAreKept64;
    [Test]
    procedure TestInlineVarsAfterProcLocalConstLive64;
    [Test]
    procedure TestSameNamedNestedRoutinesAreBothRegistered64;
    [Test]
    procedure TestSameNamedNestedRoutinesLive64;
    [Test]
    procedure TestLongQualifiedProcNameIsRegistered64;
    [Test]
    procedure TestLongQualifiedProcNameLive64;
    [Test]
    procedure TestProcMissingFromRsmYieldsNoForeignLocals64;
    [Test]
    procedure TestStepOverRunsCalledRoutines64;
    [Test]
    procedure TestStepOverWithAllBreakpointSlotsTaken64;
    [Test]
    procedure TestStepOverRecursiveCallStaysInActivation64;
    [Test]
    procedure TestOverloadsKeepTheirOwnLocals64;
    [Test]
    procedure TestProcAddressesMatchMap64;
    [Test]
    procedure TestStackTraceThroughRoutineSavingSecondRegister64;
    [Test]
    procedure TestStepIntoEntersCalledRoutine64;
    [Test]
    procedure TestStackParamBehindRegisterParamsLive64;
    [Test]
    procedure TestInlineForLoopVarLive64;
    [Test]
    procedure TestStackParamRecordsDecoded64;
    [Test]
    procedure TestStackParamsOfMethodLive64;
    [Test]
    procedure TestRegisterParamBehindStackParamLive64;
    [Test]
    procedure TestStackParamsOfOptimizedRoutineLive64;
    [Test]
    procedure TestLocalTypeIndexIsPerUnit64;
    [Test]
    procedure TestInlineVarsTypedByImportNameLive64;
    {$ENDIF}
  end;

implementation

const
  FixtureUnitFile = 'DebugTarget.Issue21.pas';
  LongProcName    = 'TI21ClassWithAnExceptionallyLongNameForTheProcRecordCap.' +
                    'ArrangeControlsInsideTheScrollableAreaOfTheForm';
  PauseTimeoutMs  = 10000;

type

  /// <summary>
  ///   Project-builder stub that skips the compile, hands back a prebuilt
  ///   executable and records the msbuild switches the MCP server forced.
  /// </summary>
  TCapturingProjectBuilder = class(TInterfacedObject, IDptProjectBuilder)
  private
    FExe      : String;
    FExtraArgs: String;
  public
    constructor Create(const AExe: String);
    function BuildProject(const AProjectFile, AConfig, APlatform, AExtraArgs: String;
      AOnlyIfChanged: Boolean; const ALogger: ILogger): TDptBuildResult;
    property ExtraArgs: String read FExtraArgs;
  end;

{ TCapturingProjectBuilder }

constructor TCapturingProjectBuilder.Create(const AExe: String);
begin
  inherited Create;
  FExe := AExe;
end;

function TCapturingProjectBuilder.BuildProject(const AProjectFile, AConfig, APlatform,
  AExtraArgs: String; AOnlyIfChanged: Boolean; const ALogger: ILogger): TDptBuildResult;
begin
  FExtraArgs := AExtraArgs;
  Result := Default(TDptBuildResult);
  Result.Skipped := True;
  Result.ExitCode := 0;
  Result.OutputExe := FExe;
end;

function DebugTargetDProj: String;
begin
  Result := ExpandFileName('Projects\DPT\Test\DebugTarget.dproj');
  if not FileExists(Result) then
    Result := ExpandFileName('DebugTarget.dproj');
end;

/// <summary>
///   Returns the response line the MCP server wrote for request
///   <paramref name="AId"/>, or '' when there is none (yet). Notifications
///   and sampling requests carry no matching numeric id and are skipped.
/// </summary>
function FindResponse(AWriter: TStringTextWriter; AId: Integer): String;
var
  I   : Integer;
  Line: String;
begin
  Result := '';
  for I := AWriter.GetCount - 1 downto 0 do
  begin
    Line := AWriter.GetLine(I);
    if Line.Contains(Format('"id":%d,', [AId])) and Line.Contains('"result"') then
      Exit(Line);
  end;
end;

/// <summary>
///   Returns the JSON document a tool call answered with (the text of its
///   first content element), or nil when the response is not JSON. The
///   caller owns the result.
/// </summary>
function ParseToolText(const AResponseLine: String): TJSONObject;
var
  Content: TJSONArray;
  Root   : TJSONObject;
  Text   : String;
begin
  Result := nil;
  Root := TJSONObject.ParseJSONValue(AResponseLine) as TJSONObject;
  if Root = nil then
    Exit;
  try
    Content := Root.FindValue('result.content') as TJSONArray;
    if (Content = nil) or (Content.Count = 0) then
      Exit;
    Text := (Content.Items[0] as TJSONObject).GetValue('text').Value;
    Result := TJSONObject.ParseJSONValue(Text) as TJSONObject;
  finally
    Root.Free;
  end;
end;

{ TIssue21Tests }

function TIssue21Tests.ResolveExePath(AUse64Bit: Boolean): String;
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
///   Looks up the source line of the fixture statement that carries the
///   trailing "// I21-BP: AMarker" comment, so the tests never hard-code a
///   line number of DebugTarget.Issue21.pas.
/// </summary>
function TIssue21Tests.MarkerLine(AUse64Bit: Boolean; const AMarker: String): Integer;
var
  I      : Integer;
  Lines  : TStringList;
  Source : String;
  Suffix : String;
begin
  Result := 0;
  Source := ExpandFileName(ExtractFilePath(ResolveExePath(AUse64Bit)) + '..\' + FixtureUnitFile);
  Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
  Suffix := '// I21-BP: ' + AMarker;
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Source);
    for I := 0 to Lines.Count - 1 do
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

function TIssue21Tests.FindLocal(const ALocals: TArray<TLocalVar>; const AName: String;
  out ALocal: TLocalVar): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(ALocals) do
    if SameText(ALocals[I].Name, AName) then
    begin
      ALocal := ALocals[I];
      Exit(True);
    end;
  ALocal := Default(TLocalVar);
  Result := False;
end;

function TIssue21Tests.LocalNames(const ALocals: TArray<TLocalVar>): String;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(ALocals) do
  begin
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + ALocals[I].Name;
  end;
end;

/// <summary>
///   Starts AExePath under a fresh debugger with one breakpoint per marker
///   and resumes it from the entry point. The caller owns the debugger.
/// </summary>
function TIssue21Tests.StartSession(const AExePath: String; AUse64Bit: Boolean;
  const AMarkers: array of String): TDebugger;
var
  Marker: String;
begin
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(AExePath, '.map'));
    Result.LoadDebugInfoFromExe(AExePath);
    for Marker in AMarkers do
      Assert.IsTrue(Result.SetBreakpoint(FixtureUnitFile, MarkerLine(AUse64Bit, Marker)),
        'Could not set the breakpoint for marker ' + Marker);
    TDebuggerThread.Create(Result, AExePath);
    Result.WaitForReady(5000);
    Result.ResumeExecution;
  except
    Result.Free;
    raise;
  end;
end;

/// <summary>
///   Blocks until the target pauses (breakpoint or finished step) and returns
///   its innermost stack frame; fails the test when it exits or times out.
/// </summary>
function TIssue21Tests.WaitForPause(ADebugger: TDebugger; const AContext: String): TStackFrame;
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs),
    'Target did not pause (' + AContext + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AContext + ')');
  Result := Stack[0];
end;

/// <summary>
///   Issue #21 part 1: the forced msbuild switches must include
///   DCC_ForceExecute=true. Only then do CodeGear.Delphi.Targets write the
///   -I/-U/-R/-O search paths into a .cmds file; without it they sit on the
///   dcc command line, which exceeds the 32,000-character limit on projects
///   with long search paths (MSB6003).
/// </summary>
procedure TIssue21Tests.TestStartSessionForcesCmdsFileBuild;
var
  Builder     : TCapturingProjectBuilder;
  BuilderRef  : IDptProjectBuilder;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  Server      : TMcpServer;
  Switch      : String;
begin
  Builder := TCapturingProjectBuilder.Create(ResolveExePath(False));
  BuilderRef := Builder;
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "' +
      StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll]) + '"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "terminate_debug_session", "arguments": {}}}');
  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  try
    Server.ProjectBuilder := BuilderRef;
    Server.RunOnce; // initialize
    Server.RunOnce; // start_debug_session (background build through the stub)
    Server.RunOnce; // wait_until_paused -> joins the build, launches the exe
    Server.RunOnce; // terminate_debug_session

    for Switch in TArray<String>.Create('/p:DCC_ForceExecute=true', '/p:DCC_MapFile=3',
      '/p:DCC_RemoteDebug=true', '/p:DCC_DebugInfoInTds=true') do
      Assert.IsTrue((' ' + Builder.ExtraArgs + ' ').Contains(' ' + Switch + ' '),
        Format('Forced msbuild switch "%s" missing from "%s"', [Switch, Builder.ExtraArgs]));
  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

/// <summary>
///   Issue #21 part 4 (MCP surface): after step_over the state must report
///   paused_reason "step" (it said "breakpoint" although no breakpoint was
///   involved) and the caller's next line, not the callee's entry.
/// </summary>
procedure TIssue21Tests.TestMcpStepOverReportsStepAsPauseReason;
var
  Debugger    : TDebugger;
  ExePath     : String;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  Server      : TMcpServer;
  State       : TJSONObject;
begin
  ExePath := ResolveExePath(False);
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [FixtureUnitFile, MarkerLine(False, 'virtual-call')]) + sLineBreak +
    // DebugTarget raises (and handles) plain Exceptions long before it
    // reaches the fixture; they must not end the first wait.
    '{"jsonrpc": "2.0", "id": 30, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 10000}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "step_over", "arguments": {}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 10000}}}');
  OutputWriter := TStringTextWriter.Create;
  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);
    Debugger.WaitForReady(5000);
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // initialize
      Server.RunOnce; // set_breakpoint
      Server.RunOnce; // ignore_exception
      Server.RunOnce; // continue
      Server.RunOnce; // wait_until_paused -> at the virtual call

      State := ParseToolText(FindResponse(OutputWriter, 4));
      Assert.IsNotNull(State, 'wait_until_paused (breakpoint) returned no JSON state');
      try
        Assert.AreEqual('breakpoint', State.GetValue<String>('paused_reason', ''),
          'A breakpoint pause must keep reporting "breakpoint"');
        Assert.AreEqual(MarkerLine(False, 'virtual-call'), State.GetValue<Integer>('line', 0));
      finally
        State.Free;
      end;

      Server.RunOnce; // step_over
      Server.RunOnce; // wait_until_paused -> step finished

      State := ParseToolText(FindResponse(OutputWriter, 6));
      Assert.IsNotNull(State, 'wait_until_paused (step) returned no JSON state');
      try
        Assert.AreEqual('step', State.GetValue<String>('paused_reason', ''),
          'A finished step must report "step": ' + State.ToJSON);
        Assert.AreEqual(MarkerLine(False, 'static-call'), State.GetValue<Integer>('line', 0),
          'step_over must stop on the caller''s next line: ' + State.ToJSON);
        Assert.IsTrue(State.GetValue<String>('procedure', '').EndsWith('I21PlaceNextTo'),
          'step_over must stay in the calling procedure: ' + State.ToJSON);
      finally
        State.Free;
      end;
    finally
      Server.Free;
    end;
  finally
    Debugger.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

/// <summary>
///   Builds a minimal CSH7 stream around a run of record bytes captured from
///   a real dcc32 37.0 .rsm, loads it and returns the reader (caller owns).
///   The header is the 16 bytes every Win32 .rsm starts with; the zero tail
///   keeps the handlers' look-ahead reads inside the buffer.
/// </summary>
function LoadCapturedRecords(const AHexRecords: String): TRsmReader;
const
  HeaderHex = '43534837200400000300000001000000';
var
  Bytes: TBytes;
  Hex  : String;
  I    : Integer;
begin
  Hex := HeaderHex + AHexRecords + StringOfChar('0', 64);
  SetLength(Bytes, Length(Hex) div 2);
  for I := 0 to High(Bytes) do
    Bytes[I] := StrToInt('$' + Copy(Hex, I * 2 + 1, 2));
  Result := TRsmReader.Create;
  try
    Result.LoadFromBytes(Bytes);
  except
    Result.Free;
    raise;
  end;
end;

function ProcLocalNames(const AProc: TRsmProc): String;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to AProc.Locals.Count - 1 do
    Result := Result + AProc.Locals[I].Name + ';';
end;

/// <summary>
///   The number an evaluate result starts with: an integer is reported as
///   "3 (0x00000003)". Empty for an empty result.
/// </summary>
function EvalNumber(const AEvalValue: String): String;
var
  SpacePos: Integer;
begin
  SpacePos := Pos(' ', AEvalValue);
  if SpacePos > 0 then
    Result := Copy(AEvalValue, 1, SpacePos - 1)
  else
    Result := AEvalValue;
end;

/// <summary>
///   Pins the prefix-coded variable-length integer (Format.md §2) against
///   the value bytes dcc32 emitted for a list of proc-local integer
///   constants: 15, 63, 64, 100, 1000, 8191, 8192, 100000, 1048576, MaxInt,
///   -1, -64, -65, -100000. The count of trailing 1-bits of the first byte
///   is the number of extra bytes; $0F introduces four raw bytes.
/// </summary>
procedure TIssue21Tests.TestVarIntDecodesCapturedSamples;

  procedure Check(const AHex: String; AExpected: Int64);
  var
    Bytes  : TBytes;
    I      : Integer;
    ByteLen: Integer;
    Value  : Int64;
  begin
    SetLength(Bytes, Length(AHex) div 2 + 4);   // spare tail: no out-of-range read
    FillChar(Bytes[0], Length(Bytes), $EE);
    for I := 0 to Length(AHex) div 2 - 1 do
      Bytes[I] := StrToInt('$' + Copy(AHex, I * 2 + 1, 2));
    Assert.IsTrue(RsmReadVarInt(@Bytes[0], Length(Bytes), 0, Value, ByteLen), 'decode failed: ' + AHex);
    Assert.AreEqual(Length(AHex) div 2, ByteLen, 'byte length of ' + AHex);
    Assert.IsTrue(Value = AExpected, Format('%s decoded to %d, expected %d', [AHex, Value, AExpected]));
  end;

var
  ByteLen: Integer;
  Probe  : TBytes;
  Value  : Int64;
begin
  Check('1E', 15);
  Check('7E', 63);
  Check('0101', 64);
  Check('9101', 100);
  Check('A10F', 1000);
  Check('FD7F', 8191);
  Check('030001', 8192);
  Check('03350C', 100000);
  Check('07000001', 1048576);
  Check('0FFFFFFF7F', MaxInt);
  Check('FE', -1);
  Check('80', -64);
  Check('FDFE', -65);
  Check('03CBF3', -100000);
  Check('00', 0);

  // Leakage guards: a first byte outside the alphabet and a value that
  // runs past the buffer must be refused, not guessed.
  Probe := TBytes.Create($1F, $00, $00, $00, $00, $00);
  Assert.IsFalse(RsmReadVarInt(@Probe[0], Length(Probe), 0, Value, ByteLen), '$1F is not a varint lead byte');
  Probe := TBytes.Create($07, $00, $00);
  Assert.IsFalse(RsmReadVarInt(@Probe[0], Length(Probe), 0, Value, ByteLen), 'truncated 4-byte varint');
end;

/// <summary>
///   Pins the UNSIGNED reading of the prefix varint (Format.md §2, "Prefix
///   varint") on the address slots of two fixture proc records: the Win64
///   RVA of the first
///   I21Scale overload (3-byte form, top bit of the last byte set -- the
///   signed reading turns it negative, which is why the address decoder
///   needs its own flavour) and the Win32 virtual address of
///   TI21Derived.SetBounds (4-byte form, formerly described as the DWORD
///   "(VA shl 4) or $07").
/// </summary>
procedure TIssue21Tests.TestVarUIntDecodesCapturedAddressSlots;
var
  ByteLen: Integer;
  Probe  : TBytes;
  Signed : Int64;
  Value  : UInt64;
begin
  Probe := TBytes.Create($83, $B8, $A5, $44, $04, $09);
  Assert.IsTrue(RsmReadVarUInt(@Probe[0], Length(Probe), 0, Value, ByteLen), 'Win64 slot');
  Assert.AreEqual(3, ByteLen, 'Win64 slot length');
  Assert.IsTrue(Value = $14B710, Format('Win64 slot decoded to $%x', [Value]));
  Assert.IsTrue(RsmReadVarInt(@Probe[0], Length(Probe), 0, Signed, ByteLen), 'Win64 slot, signed');
  Assert.IsTrue(Signed < 0, 'The signed flavour must differ on this slot (it sign-extends)');

  Probe := TBytes.Create($07, $D5, $DB, $04, $9E, $02);
  Assert.IsTrue(RsmReadVarUInt(@Probe[0], Length(Probe), 0, Value, ByteLen), 'Win32 slot');
  Assert.AreEqual(4, ByteLen, 'Win32 slot length');
  Assert.IsTrue(Value = $4DBD50, Format('Win32 slot decoded to $%x', [Value]));

  Probe := TBytes.Create($0F, $78, $56, $34, $F2, $00);
  Assert.IsTrue(RsmReadVarUInt(@Probe[0], Length(Probe), 0, Value, ByteLen), 'raw 32-bit form');
  Assert.AreEqual(5, ByteLen, 'raw 32-bit form length');
  Assert.IsTrue(Value = $F2345678, Format('raw 32-bit form decoded to $%x', [Value]));

  Probe := TBytes.Create($1F, $00, $00, $00, $00, $00);
  Assert.IsFalse(RsmReadVarUInt(@Probe[0], Length(Probe), 0, Value, ByteLen), '$1F is not a varint lead byte');
end;

/// <summary>
///   Issue #21 part 2, the reported shape itself: the records of the nested
///   routine DopasujOknoDoZawartosciScrolla and of the enclosing method
///   TfrmEdycjiObiektuDomyslne.UporzadkujKontrolkiWewn, captured from a
///   dcc32 37.0 compile in which the nested routine's scope trailer happens
///   to end in a $28 byte ("... 9E 65 28" -- the last byte of a symbol-index
///   varint). The method's record follows immediately, and its length byte
///   $31 (49) is the printable '1'. The scanner read "$28 $28 '1Tfrm...'"
///   as a proc with a 40-character name, registered that phantom and skipped
///   past the real record's tag -- the method was never registered, so a PC
///   inside it resolved to the preceding nested routine. Leakage guards:
///   exactly the two real procs exist, each with exactly its own locals.
/// </summary>
procedure TIssue21Tests.TestProcRecordBehindStray28ByteIsRegistered;
const
  NestedName = 'DopasujOknoDoZawartosciScrolla';
  MethodName = 'TfrmEdycjiObiektuDomyslne.UporzadkujKontrolkiWewn';
  Captured =
    '281E446F706173756A4F6B6E6F446F5A61776172746F7363695363726F6C6C6141021000C73D0A04' +
    '5A0210ED150020024C4266000004F8639C115D286528FF6B9E652828315466726D456479636A694F' +
    '6269656B7475446F6D79736C6E652E55706F727A61646B756A4B6F6E74726F6C6B695765776E2000' +
    '00C7400A04640298ED15E9159EFE210453656C66660000E915F820024C4166000004F0639C016528' +
    '07000008E915FF';
var
  I        : Integer;
  MethodIdx: Integer;
  NestedIdx: Integer;
  Reader   : TRsmReader;
begin
  Assert.IsTrue(Length(MethodName) = 49, 'The method name must have the printable length 49 (''1'')');
  Reader := LoadCapturedRecords(Captured);
  try
    NestedIdx := Reader.FindProcByName(NestedName);
    MethodIdx := Reader.FindProcByName(MethodName);
    Assert.IsTrue(NestedIdx >= 0, 'The nested routine is missing');
    Assert.IsTrue(MethodIdx >= 0,
      'The method behind the stray $28 byte was swallowed by a phantom proc record');
    for I := 0 to Reader.Procs.Count - 1 do
      Assert.IsTrue((I = NestedIdx) or (I = MethodIdx),
        'Phantom proc registered: ' + Reader.Procs[I].Name);
    Assert.AreEqual('LB;', ProcLocalNames(Reader.Procs[NestedIdx]), 'Locals of the nested routine');
    Assert.AreEqual('Self;LA;', ProcLocalNames(Reader.Procs[MethodIdx]), 'Locals of the method');
    // Map of the same compile: 0001:000093DC nested, 0001:0000940C method.
    Assert.IsTrue(Reader.Procs[NestedIdx].SegmentOffset = $93DC, 'Address of the nested routine');
    Assert.IsTrue(Reader.Procs[MethodIdx].SegmentOffset = $940C, 'Address of the method');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Issue #21 part 3 across every constant kind (Format.md §4.6.1). The
///   captured records are a procedure Probe(p_Arg: Integer) that declares,
///   between its parameter and its only variable pomPo, proc-local constants
///   of all shapes: integers of every varint width and sign, Int64, Boolean,
///   Char, a string containing "(", "c", "d" and "p" (tag bytes $28, $63,
///   $64, $70 in its UTF-16 text), a floating-point value, an enum element,
///   a set, nil, an empty string and a control-character string. Each must
///   be consumed as one record: pomPo must survive, and neither a phantom
///   proc nor a constant posing as a local may appear.
/// </summary>
procedure TIssue21Tests.TestProcLocalConstantKindsAreConsumed;
const
  Captured =
    '280550726F626520000047121E04D80200651C009EFE2105705F41726766000002F825026B410A00' +
    '00691C00001E25026B420A0000691C00007E25026B430A0000691C0000010125026B440A0000691C' +
    '0000910125026B450A00006D1C0000A10F25026B460A00006D1C0000FD7F25026B470A00006D1C00' +
    '0003000125026B480A0000711C000003350C25026B490A0000711C00000700000125026B4A0A0000' +
    '711C00000FFFFFFF7F25026B4B0A0000751C0000FE25026B4C0A0000751C00008025026B4D0A0000' +
    '751C0000FDFE25026B4E0A0000791C000003CBF325026B4F0A00007D1C081000F2052A0100000025' +
    '026B500A0000811C00000225026B510A0000851C0000E10125026B520A0000060A7CB0040200FFFF' +
    'FFFF18000000540065006B0073007400200028007A0020006E006100770069006100730065006D00' +
    '2900200063002000640020007000000025026B530A0000891C0614000000000000E8FD0D4025026B' +
    '540A00005D1C00000225026B550A00008D1C08020525026B570A0000911C00000025026B580A0000' +
    '7D1C0810000000000000008025026B590A0000060A1CB0040200FFFFFFFF00000000000025026B5A' +
    '0A0000060A24B0040200FFFFFFFF020000000D000A0000002005706F6D506F66000002F063';
var
  ProcIdx: Integer;
  Reader : TRsmReader;
begin
  Reader := LoadCapturedRecords(Captured);
  try
    ProcIdx := Reader.FindProcByName('Probe');
    Assert.IsTrue(ProcIdx >= 0, 'Probe is missing');
    Assert.AreEqual(1, Integer(Reader.Procs.Count), 'A constant''s bytes were taken for a proc record');
    Assert.AreEqual('p_Arg;pomPo;', ProcLocalNames(Reader.Procs[ProcIdx]),
      'Probe must list its parameter and the variable declared after the constants');
  finally
    Reader.Free;
  end;
end;

const
  // TI21Window.Arrange as the Win32 linker wrote it (DebugTarget.Issue21,
  // 188 bytes from the $28 tag through the scope trailer), split in front of
  // the type index of the inline variable LI21Size so that a test can
  // exchange it. In order: the three register parameters ($21, form $66),
  // the stack parameter AExtraRuns ($21, form $26), the three default
  // values ($25 constants named '.'), the inline variables LI21Size and
  // LI21Run (form $66 00 01 04), three $9A items, SCOPE_END.
  CapturedWindowArrangeHead =
    '28125449323157696E646F772E417272616E67652000004740DC04010602882C2A9EFE210453656C' +
    '666600002AF8210C414368616E6765576964746866000006F6210D414368616E6765486569676874' +
    '66000006F4210A41457874726152756E73260000041025012E0A00003000000025012E0A00003000' +
    '000025012E0A00000400000020084C49323153697A6566000104';
  CapturedWindowArrangeTail =
    'E020074C49323152756E6600010404D89A0D0201029A110205029A15020902639C01F4070000082A' +
    'FF';

/// <summary>
///   Issue #21 follow-up, points 1 and 2 (scanner), on the captured record
///   of TI21Window.Arrange. AExtraRuns is written with the form byte $26 and
///   the offset +8: a parameter the caller pushed, not a register parameter.
///   The inline loop variable LI21Run is the last local of the routine and
///   is followed by $9A items instead of a record tag; the old decoder
///   accepted an offset only in front of a known tag and left its
///   placeholder (-10020) there. Leakage guard: exactly the six entries of
///   the routine, the three leading parameters still register-passed in
///   EAX / EDX / ECX order.
/// </summary>
procedure TIssue21Tests.TestStackParamAndBlockScopedInlineVarsDecode;
var
  Proc   : TRsmProc;
  ProcIdx: Integer;
  Reader : TRsmReader;
begin
  Reader := LoadCapturedRecords(CapturedWindowArrangeHead + '10' + CapturedWindowArrangeTail);
  try
    Assert.AreEqual(1, Integer(Reader.Procs.Count), 'Exactly one proc must be registered');
    ProcIdx := Reader.FindProcByName('TI21Window.Arrange');
    Assert.IsTrue(ProcIdx >= 0, 'TI21Window.Arrange not found');
    Proc := Reader.Procs[ProcIdx];
    Assert.AreEqual('Self;AChangeWidth;AChangeHeight;AExtraRuns;LI21Size;LI21Run;',
      ProcLocalNames(Proc));

    Assert.AreEqual(Ord(lkRegister), Ord(Proc.Locals[0].Kind), 'Self');
    Assert.AreEqual(0, Integer(Proc.Locals[0].RegParamIdx), 'Self register index');
    Assert.AreEqual(Ord(lkRegister), Ord(Proc.Locals[1].Kind), 'AChangeWidth');
    Assert.AreEqual(1, Integer(Proc.Locals[1].RegParamIdx), 'AChangeWidth register index');
    Assert.AreEqual(Ord(lkRegister), Ord(Proc.Locals[2].Kind), 'AChangeHeight');
    Assert.AreEqual(2, Integer(Proc.Locals[2].RegParamIdx), 'AChangeHeight register index');

    Assert.AreEqual(Ord(lkStackParam), Ord(Proc.Locals[3].Kind), 'AExtraRuns must be a stack parameter');
    Assert.AreEqual(8, Proc.Locals[3].BpOffset, 'AExtraRuns offset');

    Assert.AreEqual(Ord(lkBpRel), Ord(Proc.Locals[4].Kind), 'LI21Size');
    Assert.AreEqual(-16, Proc.Locals[4].BpOffset, 'LI21Size offset');
    Assert.AreEqual(Ord(lkBpRel), Ord(Proc.Locals[5].Kind), 'LI21Run');
    Assert.AreEqual(-20, Proc.Locals[5].BpOffset, 'LI21Run offset');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Issue #21 follow-up, the "-2047" observation from the reporter's real
///   project. The captured record with ONE change: the 1-byte type index of
///   LI21Size ($10) is replaced by the 2-byte index C1 05, the form a type
///   takes in a unit with more types (the Win64 fixture has inline locals
///   with exactly these bytes, C1 05 E0). Type index and offset are prefix
///   varints; the old decoder tried "type is one byte" first, took 05 E0
///   for a wide offset and reported (SmallInt($E005) - 1) div 4 = -2047. The
///   offset must stay -16, and the neighbour LI21Run must be unaffected.
/// </summary>
procedure TIssue21Tests.TestInlineVarWithTwoByteTypeIndexDecodes;
var
  Proc  : TRsmProc;
  Reader: TRsmReader;
begin
  Reader := LoadCapturedRecords(CapturedWindowArrangeHead + 'C105' + CapturedWindowArrangeTail);
  try
    Assert.AreEqual(1, Integer(Reader.Procs.Count), 'Exactly one proc must be registered');
    Proc := Reader.Procs[0];
    Assert.AreEqual('Self;AChangeWidth;AChangeHeight;AExtraRuns;LI21Size;LI21Run;',
      ProcLocalNames(Proc));
    Assert.AreEqual(-16, Proc.Locals[4].BpOffset, 'LI21Size offset');
    Assert.IsTrue(Proc.Locals[4].TypeIdx = $05C1, 'LI21Size type index');
    Assert.AreEqual(-20, Proc.Locals[5].BpOffset, 'LI21Run offset');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Issue #21 part 3 (scanner): I21PlaceNextTo declares the constant
///   cI21Gap before two inline variables. The constant's $25 record was not
///   consumed; walking its name bytes, the 'c' ($63) was taken for SCOPE_END
///   and both variables were lost. Leakage guard: the proc must hold exactly
///   its own two parameters and two variables -- the constant is not a local
///   and no neighbouring routine's local may be pulled in.
/// </summary>
procedure TIssue21Tests.DoTestLocalsAfterProcLocalConstAreKept(AUse64Bit: Boolean);
var
  I      : Integer;
  Local  : TRsmLocal;
  Names  : String;
  Proc   : TRsmProc;
  ProcIdx: Integer;
  Reader : TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('I21PlaceNextTo');
    Assert.IsTrue(ProcIdx >= 0, 'I21PlaceNextTo not found in the .rsm');
    Proc := Reader.Procs[ProcIdx];

    Names := '';
    for I := 0 to Proc.Locals.Count - 1 do
      Names := Names + Proc.Locals[I].Name + ';';
    Assert.AreEqual('AObj;ARef;LI21Top;LI21Width;', Names,
      'I21PlaceNextTo must list its two parameters and its two inline variables');

    for I := 2 to 3 do
    begin
      Local := Proc.Locals[I];
      Assert.AreEqual(Ord(lkBpRel), Ord(Local.Kind), Local.Name + ' must be a frame local');
      Assert.IsTrue((Local.BpOffset < 0) and (Local.BpOffset > -10000),
        Format('%s must carry a decoded frame offset, got %d', [Local.Name, Local.BpOffset]));
    end;
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Issue #21 part 3 (live): at the virtual call both inline variables
///   declared after the constant must be readable with the values the
///   fixture computed (ARef.FI21Top 5 + 15, AObj.FI21Width 0 + 127).
/// </summary>
procedure TIssue21Tests.DoTestInlineVarsAfterProcLocalConstLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['virtual-call']);
  try
    Frame := WaitForPause(Debugger, 'virtual-call');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'virtual-call'), Frame.LineNumber);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);

    Assert.IsTrue(FindLocal(Locals, 'LI21Top', Local), 'LI21Top missing: ' + LocalNames(Locals));
    Assert.AreEqual(5 + 15, PInteger(@Local.RawBytes[0])^, 'LI21Top');
    Assert.IsTrue(FindLocal(Locals, 'LI21Width', Local), 'LI21Width missing: ' + LocalNames(Locals));
    Assert.AreEqual(0 + 127, PInteger(@Local.RawBytes[0])^, 'LI21Width');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Related to issue #21 part 2 (scanner): TI21LayoutA.Arrange and
///   TI21LayoutB.Arrange each declare a nested FitToScroll. Nested routines
///   are stored under their bare name; the second record used to be dropped
///   as a duplicate of the first, so a PC inside it resolved to the other
///   method's routine. Both must be registered, at different addresses, each
///   with its own locals and none of the other's.
/// </summary>
procedure TIssue21Tests.DoTestSameNamedNestedRoutinesAreBothRegistered(AUse64Bit: Boolean);

  function HasLocal(const AProc: TRsmProc; const AName: String): Boolean;
  var
    J: Integer;
  begin
    Result := False;
    for J := 0 to AProc.Locals.Count - 1 do
      if SameText(AProc.Locals[J].Name, AName) then
        Exit(True);
  end;

var
  Count : Integer;
  I     : Integer;
  IdxA  : Integer;
  IdxB  : Integer;
  Proc  : TRsmProc;
  Reader: TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Count := 0;
    IdxA := -1;
    IdxB := -1;
    for I := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[I];
      if not SameText(Proc.Name, 'FitToScroll') then
        Continue;
      Inc(Count);
      if HasLocal(Proc, 'LI21HeightA') then
        IdxA := I;
      if HasLocal(Proc, 'LI21HeightB') then
        IdxB := I;
    end;

    Assert.AreEqual(2, Count, 'Both FitToScroll routines must be registered');
    Assert.IsTrue(IdxA >= 0, 'The FitToScroll of TI21LayoutA.Arrange lost its locals');
    Assert.IsTrue(IdxB >= 0, 'The FitToScroll of TI21LayoutB.Arrange lost its locals');
    Assert.AreNotEqual(IdxA, IdxB, 'The two FitToScroll routines must be separate procs');
    Assert.IsTrue(HasLocal(Reader.Procs[IdxB], 'LI21PadB'), 'LI21PadB belongs to the second FitToScroll');
    Assert.IsFalse(HasLocal(Reader.Procs[IdxA], 'LI21PadB'), 'LI21PadB leaked into the first FitToScroll');
    Assert.IsTrue(Reader.Procs[IdxA].SegmentOffset <> 0, 'First FitToScroll has no address');
    Assert.IsTrue(Reader.Procs[IdxB].SegmentOffset <> 0, 'Second FitToScroll has no address');
    Assert.IsTrue(Reader.Procs[IdxA].SegmentOffset <> Reader.Procs[IdxB].SegmentOffset,
      'The two FitToScroll routines must sit at different addresses');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Related to issue #21 part 2 (live): inside each of the two same-named
///   nested routines, and in the method that encloses the second one,
///   get_locals must describe the routine the PC is really in.
/// </summary>
procedure TIssue21Tests.DoTestSameNamedNestedRoutinesLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['fit-a', 'fit-b', 'arrange-b']);
  try
    Frame := WaitForPause(Debugger, 'fit-a');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'fit-a'), Frame.LineNumber);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.IsTrue(FindLocal(Locals, 'LI21HeightA', Local), 'fit-a locals: ' + LocalNames(Locals));
    Assert.AreEqual(1 + 100, PInteger(@Local.RawBytes[0])^, 'LI21HeightA');
    Assert.IsFalse(FindLocal(Locals, 'LI21HeightB', Local), 'fit-a shows the other routine: ' + LocalNames(Locals));

    Debugger.ResumeExecution;
    Frame := WaitForPause(Debugger, 'fit-b');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'fit-b'), Frame.LineNumber);
    Assert.AreEqual('FitToScroll', Debugger.GetCurrentProcedureName(Debugger.LastThreadHit));
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.IsTrue(FindLocal(Locals, 'LI21HeightB', Local), 'fit-b locals: ' + LocalNames(Locals));
    Assert.AreEqual(2 + 200, PInteger(@Local.RawBytes[0])^, 'LI21HeightB');
    Assert.IsTrue(FindLocal(Locals, 'LI21PadB', Local), 'fit-b locals: ' + LocalNames(Locals));
    Assert.IsTrue(PInt64(@Local.RawBytes[0])^ = Int64($0102030405060708), 'LI21PadB');
    Assert.IsFalse(FindLocal(Locals, 'LI21HeightA', Local), 'fit-b shows the other routine: ' + LocalNames(Locals));

    Debugger.ResumeExecution;
    Frame := WaitForPause(Debugger, 'arrange-b');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'arrange-b'), Frame.LineNumber);
    Assert.AreEqual('TI21LayoutB.Arrange', Debugger.GetCurrentProcedureName(Debugger.LastThreadHit));
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.IsTrue(FindLocal(Locals, 'Self', Local), 'arrange-b locals: ' + LocalNames(Locals));
    Assert.IsTrue(FindLocal(Locals, 'LI21SizeB', Local), 'arrange-b locals: ' + LocalNames(Locals));
    Assert.AreEqual(11, PInteger(@Local.RawBytes[0])^, 'LI21SizeB');
    Assert.IsFalse(FindLocal(Locals, 'LI21HeightB', Local),
      'arrange-b shows its nested routine: ' + LocalNames(Locals));
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 part 2 (scanner): a qualified "Class.Method" name longer than
///   64 characters is stored in full by the $28 record (1-byte length), but
///   the scanner capped proc names at 64 and never registered the method.
/// </summary>
procedure TIssue21Tests.DoTestLongQualifiedProcNameIsRegistered(AUse64Bit: Boolean);
var
  I      : Integer;
  Names  : String;
  Proc   : TRsmProc;
  ProcIdx: Integer;
  Reader : TRsmReader;
begin
  Assert.IsTrue(Length(LongProcName) > 64, 'The fixture name must exceed the former 64-character cap');
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName(LongProcName);
    Assert.IsTrue(ProcIdx >= 0, 'Proc with a qualified name > 64 characters is missing: ' + LongProcName);
    Proc := Reader.Procs[ProcIdx];
    Assert.IsTrue(Proc.SegmentOffset <> 0, 'The long-named proc has no address');
    Names := '';
    for I := 0 to Proc.Locals.Count - 1 do
      Names := Names + Proc.Locals[I].Name + ';';
    Assert.AreEqual('Self;AFlag;LI21LongLocal;', Names,
      'The long-named proc must list exactly its own locals');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Issue #21 part 2 (live) -- the reported symptom: paused in the body of
///   a method that follows its nested routine, get_locals returned the
///   NESTED routine (with its locals) and "Self" was unknown, because the
///   method itself had no proc entry and the nested routine's estimated
///   extent ran across it.
/// </summary>
procedure TIssue21Tests.DoTestLongQualifiedProcNameLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['long-name']);
  try
    Frame := WaitForPause(Debugger, 'long-name');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'long-name'), Frame.LineNumber);
    Assert.AreEqual(LongProcName, Debugger.GetCurrentProcedureName(Debugger.LastThreadHit));
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.IsTrue(FindLocal(Locals, 'Self', Local), 'long-name locals: ' + LocalNames(Locals));
    Assert.IsTrue(FindLocal(Locals, 'LI21LongLocal', Local), 'long-name locals: ' + LocalNames(Locals));
    Assert.AreEqual(77, PInteger(@Local.RawBytes[0])^, 'LI21LongLocal');
    Assert.IsFalse(FindLocal(Locals, 'LI21NestedOnly', Local),
      'long-name shows its nested routine: ' + LocalNames(Locals));
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 part 2 (consumer side): whatever makes the scanner miss a
///   proc record, the debugger must not answer with another routine's
///   locals. Simulated on a copy of the fixture whose .rsm has the $28 tag
///   of TI21LayoutB.Arrange blanked: the .map still places the PC in that
///   method, the .rsm no longer knows it, and the preceding registered
///   routine (its nested FitToScroll) starts at a different address -- so
///   it is provably a different routine and must be rejected.
/// </summary>
procedure TIssue21Tests.DoTestProcMissingFromRsmYieldsNoForeignLocals(AUse64Bit: Boolean);
const
  MissingProc = 'TI21LayoutB.Arrange';
var
  CopyBase: String;
  Debugger: TDebugger;
  ExePath : String;
  Ext     : String;
  Frame   : TStackFrame;
  Locals  : TArray<TLocalVar>;
  Needle  : RawByteString;
  P       : Integer;
  Rsm     : RawByteString;
  RsmBytes: TBytes;
begin
  ExePath := ResolveExePath(AUse64Bit);
  CopyBase := ChangeFileExt(ExePath, Format('.I21NoProc.%d', [GetTickCount]));
  try
    TFile.Copy(ExePath, CopyBase + '.exe', True);
    TFile.Copy(ChangeFileExt(ExePath, '.map'), CopyBase + '.map', True);

    RsmBytes := TFile.ReadAllBytes(ChangeFileExt(ExePath, '.rsm'));
    SetString(Rsm, PAnsiChar(@RsmBytes[0]), Length(RsmBytes));
    Needle := AnsiChar($28) + AnsiChar(Length(MissingProc)) + RawByteString(MissingProc);
    P := Pos(Needle, Rsm);
    Assert.IsTrue(P > 0, 'Proc record of ' + MissingProc + ' not found in the .rsm');
    Assert.AreEqual(0, Pos(Needle, Rsm, P + 1), 'Expected exactly one proc record of ' + MissingProc);
    RsmBytes[P - 1] := $00; // blank the PROC_TAG: the scanner no longer sees the record
    TFile.WriteAllBytes(CopyBase + '.rsm', RsmBytes);

    Debugger := StartSession(CopyBase + '.exe', AUse64Bit, ['arrange-b']);
    try
      Assert.IsTrue(Debugger.LocalsReader.FindProcByName(MissingProc) < 0,
        'Test setup: the doctored .rsm must not contain ' + MissingProc);
      Assert.IsTrue(Debugger.LocalsReader.FindProcByName('FitToScroll') >= 0,
        'Test setup: the nested routine must still be registered');

      Frame := WaitForPause(Debugger, 'arrange-b (doctored .rsm)');
      Assert.AreEqual(MarkerLine(AUse64Bit, 'arrange-b'), Frame.LineNumber);
      Assert.IsTrue(Frame.ProcedureName.EndsWith(MissingProc),
        'The .map must still name the enclosing method: ' + Frame.ProcedureName);

      Assert.AreEqual('', Debugger.GetCurrentProcedureName(Debugger.LastThreadHit),
        'The .rsm has no record of the method the PC is in; no other routine may stand in');
      Locals := Debugger.GetLocals(Debugger.LastThreadHit);
      Assert.AreEqual(0, Integer(Length(Locals)),
        'Locals of a foreign routine were returned: ' + LocalNames(Locals));
    finally
      Debugger.Free;
    end;
  finally
    Sleep(100); // let the OS release the terminated target's image
    for Ext in TArray<String>.Create('.exe', '.map', '.rsm') do
      try
        if FileExists(CopyBase + Ext) then
          TFile.Delete(CopyBase + Ext);
      except
        // Best effort: the copies live in the git-ignored fixture directory.
      end;
  end;
end;

/// <summary>
///   Issue #21 part 4: step_over on a line that calls a routine must run
///   the callee and stop on the caller's next line. It stopped at the
///   callee's entry instead: before the prologue runs, the frame chain looks
///   exactly as deep as in the caller, so the "same depth, different line"
///   test fired. Covers a virtual call (through the VMT) and a plain call.
/// </summary>
procedure TIssue21Tests.DoTestStepOverRunsCalledRoutines(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['virtual-call']);
  try
    Frame := WaitForPause(Debugger, 'virtual-call');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'virtual-call'), Frame.LineNumber);
    Assert.IsFalse(Debugger.LastPauseWasStep, 'A breakpoint pause is not a step');

    Debugger.StepOver;
    Frame := WaitForPause(Debugger, 'step over the virtual call');
    Assert.IsTrue(Frame.ProcedureName.EndsWith('I21PlaceNextTo'),
      'step_over left the calling procedure: ' + Frame.ProcedureName);
    Assert.AreEqual(MarkerLine(AUse64Bit, 'static-call'), Frame.LineNumber,
      'step_over of the virtual call must stop on the next line');
    Assert.IsTrue(Debugger.LastPauseWasStep, 'The pause after step_over must be flagged as a step');

    Debugger.StepOver;
    Frame := WaitForPause(Debugger, 'step over the plain call');
    Assert.IsTrue(Frame.ProcedureName.EndsWith('I21PlaceNextTo'),
      'step_over left the calling procedure: ' + Frame.ProcedureName);
    Assert.AreEqual(MarkerLine(AUse64Bit, 'after-calls'), Frame.LineNumber,
      'step_over of the plain call must stop on the next line');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 part 4 with all four debug registers taken by user
///   breakpoints: no register is left for the temporary return breakpoint,
///   so the callee is single-stepped until control is back at the return
///   address. The result must be the same as with a return breakpoint.
/// </summary>
procedure TIssue21Tests.DoTestStepOverWithAllBreakpointSlotsTaken(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
begin
  // virtual-call is reached first; the other three only occupy registers.
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit,
    ['virtual-call', 'fit-a', 'fit-b', 'long-name']);
  try
    Frame := WaitForPause(Debugger, 'virtual-call');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'virtual-call'), Frame.LineNumber);

    Debugger.StepOver;
    Frame := WaitForPause(Debugger, 'step over the virtual call (no free register)');
    Assert.IsTrue(Frame.ProcedureName.EndsWith('I21PlaceNextTo'),
      'step_over left the calling procedure: ' + Frame.ProcedureName);
    Assert.AreEqual(MarkerLine(AUse64Bit, 'static-call'), Frame.LineNumber,
      'step_over must stop on the next line');
    Assert.IsTrue(Debugger.LastPauseWasStep, 'The pause after step_over must be flagged as a step');

    // The user breakpoints must still work afterwards.
    Debugger.ResumeExecution;
    Frame := WaitForPause(Debugger, 'fit-a after the step');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'fit-a'), Frame.LineNumber);
    Assert.IsFalse(Debugger.LastPauseWasStep, 'A breakpoint pause is not a step');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 part 4, recursion: stepping over the recursive call in
///   I21Depth must end on the next line of the SAME activation. The deeper
///   activations return through the same return address first; those
///   returns must not end the step. The activation is identified by its
///   ALevel argument, which equals ATopLevel only in the outermost call.
/// </summary>
procedure TIssue21Tests.DoTestStepOverRecursiveCallStaysInActivation(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Guard   : Integer;
  Level   : TLocalVar;
  Locals  : TArray<TLocalVar>;
  TopLevel: TLocalVar;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['recursion-top']);
  try
    Frame := WaitForPause(Debugger, 'recursion-top');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'recursion-top'), Frame.LineNumber);

    Guard := 0;
    while (Frame.LineNumber <> MarkerLine(AUse64Bit, 'recursion-call')) and (Guard < 4) do
    begin
      Inc(Guard);
      Debugger.StepOver;
      Frame := WaitForPause(Debugger, 'stepping to the recursive call');
    end;
    Assert.AreEqual(MarkerLine(AUse64Bit, 'recursion-call'), Frame.LineNumber,
      'Could not step to the recursive call');

    Debugger.StepOver;
    Frame := WaitForPause(Debugger, 'step over the recursive call');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'recursion-after'), Frame.LineNumber,
      'step_over of the recursive call must stop on the next line');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.IsTrue(FindLocal(Locals, 'ALevel', Level), 'ALevel missing: ' + LocalNames(Locals));
    Assert.IsTrue(FindLocal(Locals, 'ATopLevel', TopLevel), 'ATopLevel missing: ' + LocalNames(Locals));
    Assert.IsTrue(PInteger(@TopLevel.RawBytes[0])^ > 0, 'Test setup: the recursion must be at least one level deep');
    Assert.AreEqual(PInteger(@TopLevel.RawBytes[0])^, PInteger(@Level.RawBytes[0])^,
      'step_over ended in a deeper activation of the recursion');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Related to issue #21 part 2: the two I21Scale overloads share one $28
///   name. Only the first used to be registered; a PC inside the second
///   resolved, via the .map name, to the FIRST overload and showed its
///   parameters. Each overload must present its own locals.
/// </summary>
procedure TIssue21Tests.DoTestOverloadsKeepTheirOwnLocals(AUse64Bit: Boolean);
var
  Arg     : TLocalVar;
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['overload-int', 'overload-text']);
  try
    Frame := WaitForPause(Debugger, 'overload-int');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'overload-int'), Frame.LineNumber);
    Assert.AreEqual('I21Scale', Debugger.GetCurrentProcedureName(Debugger.LastThreadHit));
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.IsTrue(FindLocal(Locals, 'AValue', Arg), 'overload-int locals: ' + LocalNames(Locals));
    Assert.IsTrue(FindLocal(Locals, 'LI21ScaledInt', Local), 'overload-int locals: ' + LocalNames(Locals));
    Assert.AreEqual(PInteger(@Arg.RawBytes[0])^ * 2, PInteger(@Local.RawBytes[0])^, 'LI21ScaledInt');
    Assert.IsFalse(FindLocal(Locals, 'AText', Local), 'overload-int shows the other overload: ' + LocalNames(Locals));

    Debugger.ResumeExecution;
    Frame := WaitForPause(Debugger, 'overload-text');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'overload-text'), Frame.LineNumber);
    Assert.AreEqual('I21Scale', Debugger.GetCurrentProcedureName(Debugger.LastThreadHit));
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Assert.IsTrue(FindLocal(Locals, 'AText', Local), 'overload-text locals: ' + LocalNames(Locals));
    Assert.IsTrue(FindLocal(Locals, 'LI21ScaledLen', Local), 'overload-text locals: ' + LocalNames(Locals));
    Assert.IsTrue(PInteger(@Local.RawBytes[0])^ > 0, 'LI21ScaledLen must hold the computed length');
    Assert.AreEqual(0, PInteger(@Local.RawBytes[0])^ mod 3, 'LI21ScaledLen is a multiple of 3');
    Assert.IsFalse(FindLocal(Locals, 'AValue', Local), 'overload-text shows the other overload: ' + LocalNames(Locals));
    Assert.IsFalse(FindLocal(Locals, 'LI21ScaledInt', Local), 'overload-text shows the other overload: ' + LocalNames(Locals));
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The address every fixture proc record decodes to must be the start
///   address the .map gives for the routine a marker line lies in -- for
///   plain routines, methods, nested routines (the $41 form), both
///   same-named nested routines and both overloads. Expected values come
///   from the .map (line -> address -> enclosing public), not from
///   constants. On Win64 this pins the address slot of the $20 form, which
///   used to decode only when a "04 ?? ?? 2E" byte run happened to follow
///   it: most routines came out address-less and relied on the .map name
///   patch, which cannot tell same-named routines apart.
/// </summary>
procedure TIssue21Tests.DoTestProcAddressesMatchMap(AUse64Bit: Boolean);
const
  MapUnit = 'DebugTarget.Issue21';
  Probes: array[0..7, 0..1] of String = (
    ('virtual-call', 'I21PlaceNextTo'),
    ('fit-a', 'FitToScroll'),
    ('fit-b', 'FitToScroll'),
    ('arrange-b', 'TI21LayoutB.Arrange'),
    ('long-name', LongProcName),
    ('overload-int', 'I21Scale'),
    ('overload-text', 'I21Scale'),
    ('recursion-top', 'I21Depth'));
var
  I       : Integer;
  J       : Integer;
  Line    : Integer;
  LineInfo: TMapLineNumber;
  LineVA  : UInt64;
  Map     : TMapFileParser;
  MapName : String;
  Offset  : Integer;
  Reader  : TRsmReader;
  Seen    : String;
  Start   : UInt64;
begin
  Reader := nil;
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    Reader := TRsmReader.Create;
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Seen := ';';
    for I := Low(Probes) to High(Probes) do
    begin
      Line := MarkerLine(AUse64Bit, Probes[I, 0]);
      LineVA := 0;
      for J := 0 to Map.LineNumbersCnt - 1 do
      begin
        LineInfo := Map.LineNumberByIndex[J];
        if (LineInfo.LineNumber = Line) and SameText(LineInfo.UnitName, MapUnit) then
        begin
          LineVA := LineInfo.VA;
          Break;
        end;
      end;
      Assert.IsTrue(LineVA > 0, 'No .map line record for marker ' + Probes[I, 0]);
      MapName := Map.ProcNameFromAddr(LineVA, Offset);
      Assert.IsTrue(MapName.EndsWith('.' + Probes[I, 1]),
        Format('Marker %s lies in %s according to the .map', [Probes[I, 0], MapName]));
      Start := LineVA - UInt64(Offset);
      Assert.IsTrue(Reader.FindProcByNameAt(Probes[I, 1], NativeUInt(Start)) >= 0,
        Format('No .rsm proc %s at the .map start address $%x (marker %s)',
          [Probes[I, 1], Start, Probes[I, 0]]));
      // Leakage guard: every probe is a different routine, so every start
      // address must be a different one (the twins must not collapse).
      Assert.AreEqual(0, Pos(Format(';%x;', [Start]), Seen),
        'Two different routines resolved to one address: ' + Probes[I, 0]);
      Seen := Seen + Format('%x;', [Start]);
    end;
  finally
    Reader.Free;
    Map.Free;
  end;
end;

/// <summary>
///   At the virtual call inside I21PlaceNextTo the stack trace must name
///   the caller, Issue21Probe, as the second frame. On Win64 that routine
///   saves a second register (push rbp; push rbx; sub rsp,N), which moves
///   the saved RBP and the return address 8 bytes up; the walker counted
///   only "push rbp" and lost the trace one frame in. The step-over stop
///   test compares frame depths, so a broken walk also derails stepping.
/// </summary>
procedure TIssue21Tests.DoTestStackTraceThroughRoutineSavingSecondRegister(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Stack   : TArray<TStackFrame>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['virtual-call']);
  try
    Frame := WaitForPause(Debugger, 'virtual-call');
    Assert.IsTrue(Frame.ProcedureName.EndsWith('.I21PlaceNextTo'), 'Innermost frame: ' + Frame.ProcedureName);
    Stack := Debugger.GetStackTrace(Debugger.LastThreadHit);
    Assert.IsTrue(Length(Stack) >= 3, Format('Stack trace has only %d frame(s)', [Length(Stack)]));
    Assert.IsTrue(Stack[1].ProcedureName.EndsWith('.Issue21Probe'),
      'The caller of I21PlaceNextTo must be Issue21Probe, got: ' + Stack[1].ProcedureName);
    Assert.AreEqual('DebugTarget.Issue21', Stack[1].UnitName, 'Unit of the calling frame');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Counterpart of the step-over tests: step_into on the virtual call must
///   still enter the callee and stop on its first line, and stepping over
///   the callee's lines must come back to the caller's next line. Guards
///   the instruction-exact stepping (the trap flag used to fire only after
///   taken branches) against breaking the into / out-of directions.
/// </summary>
procedure TIssue21Tests.DoTestStepIntoEntersCalledRoutine(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Guard   : Integer;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['virtual-call']);
  try
    Frame := WaitForPause(Debugger, 'virtual-call');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'virtual-call'), Frame.LineNumber);

    Debugger.StepInto;
    Frame := WaitForPause(Debugger, 'step into the virtual call');
    Assert.IsTrue(Frame.ProcedureName.EndsWith('TI21Derived.SetBounds'),
      'step_into must enter the called method, got: ' + Frame.ProcedureName);
    Assert.IsTrue(Debugger.LastPauseWasStep, 'The pause after step_into must be flagged as a step');

    // Step over the callee's lines (one of them calls the inherited
    // method) until control is back in the caller.
    Guard := 0;
    while Frame.ProcedureName.EndsWith('TI21Derived.SetBounds') and (Guard < 12) do
    begin
      Inc(Guard);
      Debugger.StepOver;
      Frame := WaitForPause(Debugger, 'stepping through the callee');
    end;
    Assert.IsTrue(Frame.ProcedureName.EndsWith('I21PlaceNextTo'),
      'Stepping out of the callee must return to the caller, got: ' + Frame.ProcedureName);
    Assert.AreEqual(MarkerLine(AUse64Bit, 'static-call'), Frame.LineNumber,
      'Back in the caller the next line is the one after the call');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 follow-up, point 1 (live): TI21Window.Arrange takes Self and
///   two Booleans in registers; on Win32 that uses up EAX / EDX / ECX and
///   the Integer AExtraRuns is passed on the stack. At the statement behind
///   the nested call every parameter must be readable through get_locals,
///   and evaluate must know AExtraRuns by name. The inline record variable
///   of the if/try block is checked alongside (10 + 300, 10 + 200).
/// </summary>
procedure TIssue21Tests.DoTestStackParamBehindRegisterParamsLive(AUse64Bit: Boolean);
var
  Debugger : TDebugger;
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
  Frame    : TStackFrame;
  Local    : TLocalVar;
  Locals   : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['window-size']);
  try
    Frame := WaitForPause(Debugger, 'window-size');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'window-size'), Frame.LineNumber);
    Assert.AreEqual('TI21Window.Arrange', Debugger.GetCurrentProcedureName(Debugger.LastThreadHit));
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);

    Assert.IsTrue(FindLocal(Locals, 'AChangeWidth', Local), 'AChangeWidth missing: ' + LocalNames(Locals));
    Assert.IsTrue(Length(Local.RawBytes) >= 1, 'AChangeWidth has no value bytes');
    Assert.AreEqual(1, Integer(Local.RawBytes[0]), 'AChangeWidth');
    Assert.IsTrue(FindLocal(Locals, 'AChangeHeight', Local), 'AChangeHeight missing: ' + LocalNames(Locals));
    Assert.IsTrue(Length(Local.RawBytes) >= 1, 'AChangeHeight has no value bytes');
    Assert.AreEqual(1, Integer(Local.RawBytes[0]), 'AChangeHeight');

    Assert.IsTrue(FindLocal(Locals, 'AExtraRuns', Local), 'AExtraRuns missing: ' + LocalNames(Locals));
    Assert.IsTrue(Length(Local.RawBytes) >= 4,
      Format('AExtraRuns has no value bytes (bp_offset %d)', [Local.BpOffset]));
    Assert.AreEqual(3, PInteger(@Local.RawBytes[0])^,
      Format('AExtraRuns (bp_offset %d)', [Local.BpOffset]));

    Assert.IsTrue(FindLocal(Locals, 'LI21Size', Local), 'LI21Size missing: ' + LocalNames(Locals));
    Assert.IsTrue(Length(Local.RawBytes) >= 8, 'LI21Size has no value bytes');
    Assert.AreEqual(10 + 300, PInteger(@Local.RawBytes[0])^, 'LI21Size.X');
    Assert.AreEqual(10 + 200, PInteger(@Local.RawBytes[4])^, 'LI21Size.Y');

    EvalType := '';
    Assert.IsTrue(Debugger.EvaluateVariable('AExtraRuns', EvalType, EvalValue, EvalHint),
      'evaluate AExtraRuns failed: ' + EvalHint);
    Assert.AreEqual('3', EvalNumber(EvalValue), 'evaluate AExtraRuns: ' + EvalValue);
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 follow-up, point 2 (live): the inline FOR-LOOP variable of
///   TI21Window.Arrange. The breakpoint sits on the loop body and is hit
///   once per iteration; get_locals and evaluate must report 0, 1 and 2 in
///   turn (three values, so that a slot that merely happens to hold 0 does
///   not pass).
/// </summary>
procedure TIssue21Tests.DoTestInlineForLoopVarLive(AUse64Bit: Boolean);
var
  Debugger : TDebugger;
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
  Frame    : TStackFrame;
  Local    : TLocalVar;
  Locals   : TArray<TLocalVar>;
  Run      : Integer;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['window-loop']);
  try
    for Run := 0 to 2 do
    begin
      if Run > 0 then
        Debugger.ResumeExecution;
      Frame := WaitForPause(Debugger, Format('window-loop, iteration %d', [Run]));
      Assert.AreEqual(MarkerLine(AUse64Bit, 'window-loop'), Frame.LineNumber);
      Locals := Debugger.GetLocals(Debugger.LastThreadHit);

      Assert.IsTrue(FindLocal(Locals, 'LI21Run', Local), 'LI21Run missing: ' + LocalNames(Locals));
      Assert.IsTrue(Length(Local.RawBytes) >= 4,
        Format('LI21Run has no value bytes (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));
      Assert.AreEqual(Run, PInteger(@Local.RawBytes[0])^,
        Format('LI21Run in iteration %d (bp_offset %d, kind %d)', [Run, Local.BpOffset, Ord(Local.Kind)]));

      EvalType := '';
      Assert.IsTrue(Debugger.EvaluateVariable('LI21Run', EvalType, EvalValue, EvalHint),
        Format('evaluate LI21Run failed in iteration %d (type "%s"): %s', [Run, EvalType, EvalHint]));
      Assert.AreEqual(IntToStr(Run), EvalNumber(EvalValue),
        Format('evaluate LI21Run in iteration %d: "%s" as "%s"', [Run, EvalValue, EvalType]));
      Assert.AreEqual('int', LowerCase(EvalType), 'formatter chosen for LI21Run');
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 follow-up, point 1 (scanner, on the fixture): parameters the
///   caller passes on the stack are stack parameters with a positive offset;
///   the ones in front of them keep their register. Expected offsets follow
///   from the calling convention, not from the build: Win32 pushes left to
///   right, so the last parameter sits right above the return address
///   (2 * 4 bytes above EBP) and the one before it 4 bytes higher; Win64
///   reserves four 8-byte home slots above the return address, so the fifth
///   parameter sits at 16 + 4 * 8.
/// </summary>
procedure TIssue21Tests.DoTestStackParamRecordsDecoded(AUse64Bit: Boolean);

  function LocalOf(const AProc: TRsmProc; const AName: String): TRsmLocal;
  var
    J: Integer;
  begin
    for J := 0 to AProc.Locals.Count - 1 do
      if SameText(AProc.Locals[J].Name, AName) then
        Exit(AProc.Locals[J]);
    Assert.Fail(AName + ' missing in ' + AProc.Name + ': ' + ProcLocalNames(AProc));
  end;

var
  Local  : TRsmLocal;
  Proc   : TRsmProc;
  ProcIdx: Integer;
  Reader : TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    ProcIdx := Reader.FindProcByName('TI21Derived.SetBounds');
    Assert.IsTrue(ProcIdx >= 0, 'TI21Derived.SetBounds not found in the .rsm');
    Proc := Reader.Procs[ProcIdx];
    Assert.AreEqual('Self;ALeft;ATop;AWidth;AHeight;', ProcLocalNames(Proc));
    Assert.AreEqual(Ord(lkRegister), Ord(LocalOf(Proc, 'Self').Kind), 'Self');
    Assert.AreEqual(0, Integer(LocalOf(Proc, 'Self').RegParamIdx), 'Self register index');
    Assert.AreEqual(Ord(lkRegister), Ord(LocalOf(Proc, 'ATop').Kind), 'ATop');
    Assert.AreEqual(2, Integer(LocalOf(Proc, 'ATop').RegParamIdx), 'ATop register index');
    Local := LocalOf(Proc, 'AHeight');
    Assert.AreEqual(Ord(lkStackParam), Ord(Local.Kind), 'AHeight must be a stack parameter');
    if AUse64Bit then
      Assert.AreEqual(16 + 4 * 8, Local.BpOffset, 'AHeight offset')
    else
    begin
      Assert.AreEqual(2 * 4, Local.BpOffset, 'AHeight offset');
      Local := LocalOf(Proc, 'AWidth');
      Assert.AreEqual(Ord(lkStackParam), Ord(Local.Kind), 'AWidth must be a stack parameter');
      Assert.AreEqual(3 * 4, Local.BpOffset, 'AWidth offset');
    end;

    ProcIdx := Reader.FindProcByName('I21MixedParams');
    Assert.IsTrue(ProcIdx >= 0, 'I21MixedParams not found in the .rsm');
    Proc := Reader.Procs[ProcIdx];
    Local := LocalOf(Proc, 'ACount');
    Assert.AreEqual(Ord(lkRegister), Ord(Local.Kind), 'ACount');
    if AUse64Bit then
      // Win64 assigns registers by position: second parameter, RDX.
      Assert.AreEqual(1, Integer(Local.RegParamIdx), 'ACount register index')
    else
    begin
      // Win32: the Double travels on the stack and takes no register.
      Assert.AreEqual(0, Integer(Local.RegParamIdx), 'ACount register index');
      Local := LocalOf(Proc, 'ARatio');
      Assert.AreEqual(Ord(lkStackParam), Ord(Local.Kind), 'ARatio must be a stack parameter');
      Assert.AreEqual(2 * 4, Local.BpOffset, 'ARatio offset');
    end;
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Issue #21 follow-up, point 1 (live, second shape): the virtual
///   TI21Derived.SetBounds(ALeft, ATop, AWidth, AHeight). With Self that is
///   five parameters -- two on the stack on Win32, one on Win64. The first
///   call passes (15, 5, 373, 48).
/// </summary>
procedure TIssue21Tests.DoTestStackParamsOfMethodLive(AUse64Bit: Boolean);
const
  Names   : array[0..3] of String  = ('ALeft', 'ATop', 'AWidth', 'AHeight');
  Expected: array[0..3] of Integer = (15, 5, 373, 48);
var
  Debugger : TDebugger;
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
  Frame    : TStackFrame;
  I        : Integer;
  Local    : TLocalVar;
  Locals   : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['setbounds-body']);
  try
    Frame := WaitForPause(Debugger, 'setbounds-body');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'setbounds-body'), Frame.LineNumber);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    for I := 0 to High(Names) do
    begin
      Assert.IsTrue(FindLocal(Locals, Names[I], Local), Names[I] + ' missing: ' + LocalNames(Locals));
      Assert.IsTrue(Length(Local.RawBytes) >= 4,
        Format('%s has no value bytes (bp_offset %d, kind %d)', [Names[I], Local.BpOffset, Ord(Local.Kind)]));
      Assert.AreEqual(Expected[I], PInteger(@Local.RawBytes[0])^,
        Format('%s (bp_offset %d, kind %d)', [Names[I], Local.BpOffset, Ord(Local.Kind)]));
    end;

    EvalType := '';
    Assert.IsTrue(Debugger.EvaluateVariable('AHeight', EvalType, EvalValue, EvalHint),
      'evaluate AHeight failed: ' + EvalHint);
    Assert.AreEqual('48', EvalNumber(EvalValue), 'evaluate AHeight: ' + EvalValue);
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 follow-up, point 1 (live, register order): in
///   I21MixedParams(ARatio: Double; ACount: Integer) the Double is passed on
///   the Win32 stack and takes no register, so ACount arrives in EAX. As
///   long as every parameter record consumed a register index, ACount was
///   looked up as the second register parameter (EDX). The call passes
///   (2.5, 7). ARatio is checked on Win32 only: on Win64 it arrives in XMM0,
///   which the register reader does not cover.
/// </summary>
procedure TIssue21Tests.DoTestRegisterParamBehindStackParamLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['mixed-params']);
  try
    Frame := WaitForPause(Debugger, 'mixed-params');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'mixed-params'), Frame.LineNumber);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);

    Assert.IsTrue(FindLocal(Locals, 'ACount', Local), 'ACount missing: ' + LocalNames(Locals));
    Assert.IsTrue(Length(Local.RawBytes) >= 4, 'ACount has no value bytes');
    Assert.AreEqual(7, PInteger(@Local.RawBytes[0])^,
      Format('ACount (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));

    if not AUse64Bit then
    begin
      Assert.IsTrue(FindLocal(Locals, 'ARatio', Local), 'ARatio missing: ' + LocalNames(Locals));
      Assert.IsTrue(Length(Local.RawBytes) >= 8,
        Format('ARatio has no value bytes (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));
      Assert.IsTrue(PDouble(@Local.RawBytes[0])^ = 2.5,
        Format('ARatio (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Issue #21 follow-up, point 1 (live, optimised routine):
///   I21OptimizedSum is compiled with OPTIMIZATION ON. On Win32 the
///   prologue then loads the two stack-passed parameters into callee-saved
///   registers, and their records name those registers instead of a stack
///   offset. On Win64 the fifth parameter stays on the stack, but behind
///   three saved registers instead of one. Either way the values must be
///   found -- AFour and AFive on Win32, AFive on Win64. The call passes
///   (11, 22, 33, 44, 55).
/// </summary>
procedure TIssue21Tests.DoTestStackParamsOfOptimizedRoutineLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Frame   : TStackFrame;
  Local   : TLocalVar;
  Locals  : TArray<TLocalVar>;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['optimized-sum']);
  try
    Frame := WaitForPause(Debugger, 'optimized-sum');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'optimized-sum'), Frame.LineNumber);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);

    Assert.IsTrue(FindLocal(Locals, 'AFive', Local), 'AFive missing: ' + LocalNames(Locals));
    Assert.IsTrue(Length(Local.RawBytes) >= 4,
      Format('AFive has no value bytes (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));
    Assert.AreEqual(55, PInteger(@Local.RawBytes[0])^,
      Format('AFive (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));

    if not AUse64Bit then
    begin
      Assert.IsTrue(FindLocal(Locals, 'AFour', Local), 'AFour missing: ' + LocalNames(Locals));
      Assert.IsTrue(Length(Local.RawBytes) >= 4,
        Format('AFour has no value bytes (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));
      Assert.AreEqual(44, PInteger(@Local.RawBytes[0])^,
        Format('AFour (bp_offset %d, kind %d)', [Local.BpOffset, Ord(Local.Kind)]));
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The type index of a parameter / local record is local to the routine's
///   unit: it counts through the unit's type imports, and the unit's own
///   types follow (Format.md §4.17 "Type index"). Pinned on names, not on
///   numbers: the locals of the fixture unit resolve to the types they are
///   declared with -- Integer, Boolean, Double and the System.Types record
///   TPoint -- and Self to a type of the unit's own. That the number alone
///   means nothing is shown by LocalA of the program's LocalsProcedure: an
///   Integer as well, under another index than the fixture unit's Integer
///   parameter (the unit imports TObject first, the program Integer), and
///   still resolved to 'Integer'. Guards: a routine index out of range, the
///   index 0 and bytes that are not a shortest-form varint resolve to
///   nothing, and an index above the import list is never mapped onto an
///   import.
/// </summary>
procedure TIssue21Tests.DoTestLocalTypeIndexIsPerUnit(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  function TypeOf(const AProcName, ALocalName: String; out ATypeIdx: UInt32;
    out ATypeName: String): TRsmTypeIndexOrigin;
  var
    J      : Integer;
    Proc   : TRsmProc;
    ProcIdx: Integer;
  begin
    Result := tioUnknown;
    ProcIdx := Reader.FindProcByName(AProcName);
    Assert.IsTrue(ProcIdx >= 0, AProcName + ' not found in the .rsm');
    Proc := Reader.Procs[ProcIdx];
    for J := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[J].Name, ALocalName) then
      begin
        ATypeIdx := Proc.Locals[J].TypeIdx;
        Exit(Reader.ResolveProcTypeIndex(ProcIdx, ATypeIdx, ATypeName));
      end;
    Assert.Fail(ALocalName + ' missing in ' + AProcName + ': ' + ProcLocalNames(Proc));
  end;

  procedure ExpectImport(const AProcName, ALocalName: String;
    const AExpected: array of String);
  var
    Expected: String;
    Found   : Boolean;
    TypeIdx : UInt32;
    TypeName: String;
  begin
    Assert.AreEqual(Ord(tioImported), Ord(TypeOf(AProcName, ALocalName, TypeIdx, TypeName)),
      Format('%s.%s (type index $%x) must resolve to an imported type', [AProcName, ALocalName, TypeIdx]));
    Found := False;
    for Expected in AExpected do
      Found := Found or SameText(Expected, TypeName);
    Assert.IsTrue(Found, Format('%s.%s (type index $%x) resolved to "%s"',
      [AProcName, ALocalName, TypeIdx, TypeName]));
  end;

var
  ProcIdx      : Integer;
  ProgramIntIdx: UInt32;
  TypeName     : String;
  UnitIntIdx   : UInt32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    // The fixture unit.
    ExpectImport('TI21Window.Arrange', 'AChangeWidth', ['Boolean']);
    ExpectImport('TI21Window.Arrange', 'AExtraRuns', ['Integer']);
    ExpectImport('TI21Window.Arrange', 'LI21Size', ['TPoint']);
    ExpectImport('TI21Window.Arrange', 'LI21Run', ['Integer']);
    ExpectImport('I21MixedParams', 'ARatio', ['Double']);
    ExpectImport('I21MixedParams', 'Result', ['Integer']);
    ExpectImport('I21InlineTypes', 'LI21Small', ['ShortInt']);
    ExpectImport('I21InlineTypes', 'LI21Word', ['Word']);
    ExpectImport('I21InlineTypes', 'LI21Count', ['Cardinal']);
    ExpectImport('I21InlineTypes', 'LI21Big', ['Int64']);
    ExpectImport('I21InlineTypes', 'LI21Text', ['string', 'UnicodeString']);
    // Self is a class of the unit itself: above the import list. Its name
    // comes from the unit's own type-registry entry, not from an import.
    Assert.AreEqual(Ord(tioUnitOwn), Ord(TypeOf('TI21Window.Arrange', 'Self', UnitIntIdx, TypeName)),
      'Self of TI21Window.Arrange is a type the unit declares');
    Assert.AreEqual('TI21Window', TypeName, 'A unit-own type index is named by the unit''s own entry');

    // The program: same types, its own numbering.
    ExpectImport('LocalsProcedure', 'LocalA', ['Integer']);
    ExpectImport('LocalsProcedure', 'LocalB', ['Int64']);
    ExpectImport('LocalsProcedure', 'LocalC', ['Cardinal']);
    ExpectImport('LocalsProcedure', 'LocalString', ['string', 'UnicodeString']);
    ExpectImport('LocalsProcedure', 'LocalShort', ['ShortString']);
    TypeOf('TI21Window.Arrange', 'AExtraRuns', UnitIntIdx, TypeName);
    TypeOf('LocalsProcedure', 'LocalA', ProgramIntIdx, TypeName);
    Assert.AreNotEqual(UnitIntIdx, ProgramIntIdx,
      'Integer is expected under different indices in the fixture unit and in the program');

    // Guards.
    ProcIdx := Reader.FindProcByName('TI21Window.Arrange');
    Assert.AreEqual(Ord(tioUnknown), Ord(Reader.ResolveProcTypeIndex(-1, UnitIntIdx, TypeName)),
      'No routine, no resolution');
    Assert.AreEqual(Ord(tioUnknown), Ord(Reader.ResolveProcTypeIndex(Reader.Procs.Count, UnitIntIdx, TypeName)),
      'Routine index out of range');
    Assert.AreEqual(Ord(tioUnknown), Ord(Reader.ResolveProcTypeIndex(ProcIdx, 0, TypeName)),
      'Type index 0');
    // $B1 $00 claims two bytes for a value that fits one: a mis-read width.
    Assert.AreEqual(Ord(tioUnknown), Ord(Reader.ResolveProcTypeIndex(ProcIdx, $00B1, TypeName)),
      'A varint that is not in its shortest form');
    // $B1 alone announces a second byte that is not there.
    Assert.AreEqual(Ord(tioUnknown), Ord(Reader.ResolveProcTypeIndex(ProcIdx, $B1, TypeName)),
      'A truncated varint');
    Assert.AreEqual('', TypeName);
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Live counterpart: `evaluate` without a type argument on block-scoped
///   inline variables of the fixture unit. Each is typed through the name
///   its type index resolves to in THIS unit -- including the width (a Word
///   and a ShortInt share their 8-byte read with the neighbours) and the
///   sign of the narrow integer. I21InlineTypes(5) sets True, -5, 505,
///   5000, 50000000000, 2.5 and 'xxxxx'.
/// </summary>
procedure TIssue21Tests.DoTestInlineVarsTypedByImportNameLive(AUse64Bit: Boolean);
var
  Debugger: TDebugger;

  function Eval(const AName, AExpectedType: String): String;
  var
    EvalHint: String;
    EvalType: String;
  begin
    EvalType := '';
    Assert.IsTrue(Debugger.EvaluateVariable(AName, EvalType, Result, EvalHint),
      Format('evaluate %s failed (type "%s"): %s', [AName, EvalType, EvalHint]));
    Assert.AreEqual(AExpectedType, LowerCase(EvalType), 'formatter chosen for ' + AName + ': ' + Result);
  end;

var
  Frame: TStackFrame;
begin
  Debugger := StartSession(ResolveExePath(AUse64Bit), AUse64Bit, ['inline-types']);
  try
    Frame := WaitForPause(Debugger, 'inline-types');
    Assert.AreEqual(MarkerLine(AUse64Bit, 'inline-types'), Frame.LineNumber);

    Assert.AreEqual('True', Eval('LI21Flag', 'bool'), 'LI21Flag');
    Assert.AreEqual('-5', EvalNumber(Eval('LI21Small', 'int')), 'LI21Small');
    Assert.AreEqual('505', EvalNumber(Eval('LI21Word', 'int')), 'LI21Word');
    // A Cardinal: four bytes without a negative value.
    Assert.AreEqual('5000', EvalNumber(Eval('LI21Count', 'uint')), 'LI21Count');
    Assert.AreEqual('50000000000', EvalNumber(Eval('LI21Big', 'int64')), 'LI21Big');
    Assert.AreEqual('2.5', Eval('LI21Ratio', 'double'), 'LI21Ratio');
    Assert.AreEqual('xxxxx', Eval('LI21Text', 'string'), 'LI21Text');
    Assert.AreEqual('5', EvalNumber(Eval('ASeed', 'int')), 'ASeed');
  finally
    Debugger.Free;
  end;
end;

procedure TIssue21Tests.TestLocalsAfterProcLocalConstAreKept32;
begin
  DoTestLocalsAfterProcLocalConstAreKept(False);
end;

procedure TIssue21Tests.TestInlineVarsAfterProcLocalConstLive32;
begin
  DoTestInlineVarsAfterProcLocalConstLive(False);
end;

procedure TIssue21Tests.TestSameNamedNestedRoutinesAreBothRegistered32;
begin
  DoTestSameNamedNestedRoutinesAreBothRegistered(False);
end;

procedure TIssue21Tests.TestSameNamedNestedRoutinesLive32;
begin
  DoTestSameNamedNestedRoutinesLive(False);
end;

procedure TIssue21Tests.TestLongQualifiedProcNameIsRegistered32;
begin
  DoTestLongQualifiedProcNameIsRegistered(False);
end;

procedure TIssue21Tests.TestLongQualifiedProcNameLive32;
begin
  DoTestLongQualifiedProcNameLive(False);
end;

procedure TIssue21Tests.TestProcMissingFromRsmYieldsNoForeignLocals32;
begin
  DoTestProcMissingFromRsmYieldsNoForeignLocals(False);
end;

procedure TIssue21Tests.TestStepOverRunsCalledRoutines32;
begin
  DoTestStepOverRunsCalledRoutines(False);
end;

procedure TIssue21Tests.TestStepOverWithAllBreakpointSlotsTaken32;
begin
  DoTestStepOverWithAllBreakpointSlotsTaken(False);
end;

procedure TIssue21Tests.TestStepOverRecursiveCallStaysInActivation32;
begin
  DoTestStepOverRecursiveCallStaysInActivation(False);
end;

procedure TIssue21Tests.TestProcAddressesMatchMap32;
begin
  DoTestProcAddressesMatchMap(False);
end;

procedure TIssue21Tests.TestStackTraceThroughRoutineSavingSecondRegister32;
begin
  DoTestStackTraceThroughRoutineSavingSecondRegister(False);
end;

procedure TIssue21Tests.TestStackParamBehindRegisterParamsLive32;
begin
  DoTestStackParamBehindRegisterParamsLive(False);
end;

procedure TIssue21Tests.TestInlineForLoopVarLive32;
begin
  DoTestInlineForLoopVarLive(False);
end;

procedure TIssue21Tests.TestStackParamRecordsDecoded32;
begin
  DoTestStackParamRecordsDecoded(False);
end;

procedure TIssue21Tests.TestStackParamsOfMethodLive32;
begin
  DoTestStackParamsOfMethodLive(False);
end;

procedure TIssue21Tests.TestRegisterParamBehindStackParamLive32;
begin
  DoTestRegisterParamBehindStackParamLive(False);
end;

procedure TIssue21Tests.TestStackParamsOfOptimizedRoutineLive32;
begin
  DoTestStackParamsOfOptimizedRoutineLive(False);
end;

procedure TIssue21Tests.TestLocalTypeIndexIsPerUnit32;
begin
  DoTestLocalTypeIndexIsPerUnit(False);
end;

procedure TIssue21Tests.TestInlineVarsTypedByImportNameLive32;
begin
  DoTestInlineVarsTypedByImportNameLive(False);
end;

procedure TIssue21Tests.TestStepIntoEntersCalledRoutine32;
begin
  DoTestStepIntoEntersCalledRoutine(False);
end;

procedure TIssue21Tests.TestOverloadsKeepTheirOwnLocals32;
begin
  DoTestOverloadsKeepTheirOwnLocals(False);
end;

{$IFDEF CPUX64}
procedure TIssue21Tests.TestLocalsAfterProcLocalConstAreKept64;
begin
  DoTestLocalsAfterProcLocalConstAreKept(True);
end;

procedure TIssue21Tests.TestInlineVarsAfterProcLocalConstLive64;
begin
  DoTestInlineVarsAfterProcLocalConstLive(True);
end;

procedure TIssue21Tests.TestSameNamedNestedRoutinesAreBothRegistered64;
begin
  DoTestSameNamedNestedRoutinesAreBothRegistered(True);
end;

procedure TIssue21Tests.TestSameNamedNestedRoutinesLive64;
begin
  DoTestSameNamedNestedRoutinesLive(True);
end;

procedure TIssue21Tests.TestLongQualifiedProcNameIsRegistered64;
begin
  DoTestLongQualifiedProcNameIsRegistered(True);
end;

procedure TIssue21Tests.TestLongQualifiedProcNameLive64;
begin
  DoTestLongQualifiedProcNameLive(True);
end;

procedure TIssue21Tests.TestProcMissingFromRsmYieldsNoForeignLocals64;
begin
  DoTestProcMissingFromRsmYieldsNoForeignLocals(True);
end;

procedure TIssue21Tests.TestStepOverRunsCalledRoutines64;
begin
  DoTestStepOverRunsCalledRoutines(True);
end;

procedure TIssue21Tests.TestStepOverWithAllBreakpointSlotsTaken64;
begin
  DoTestStepOverWithAllBreakpointSlotsTaken(True);
end;

procedure TIssue21Tests.TestStepOverRecursiveCallStaysInActivation64;
begin
  DoTestStepOverRecursiveCallStaysInActivation(True);
end;

procedure TIssue21Tests.TestProcAddressesMatchMap64;
begin
  DoTestProcAddressesMatchMap(True);
end;

procedure TIssue21Tests.TestStackTraceThroughRoutineSavingSecondRegister64;
begin
  DoTestStackTraceThroughRoutineSavingSecondRegister(True);
end;

procedure TIssue21Tests.TestStackParamBehindRegisterParamsLive64;
begin
  DoTestStackParamBehindRegisterParamsLive(True);
end;

procedure TIssue21Tests.TestInlineForLoopVarLive64;
begin
  DoTestInlineForLoopVarLive(True);
end;

procedure TIssue21Tests.TestStackParamRecordsDecoded64;
begin
  DoTestStackParamRecordsDecoded(True);
end;

procedure TIssue21Tests.TestStackParamsOfMethodLive64;
begin
  DoTestStackParamsOfMethodLive(True);
end;

procedure TIssue21Tests.TestRegisterParamBehindStackParamLive64;
begin
  DoTestRegisterParamBehindStackParamLive(True);
end;

procedure TIssue21Tests.TestStackParamsOfOptimizedRoutineLive64;
begin
  DoTestStackParamsOfOptimizedRoutineLive(True);
end;

procedure TIssue21Tests.TestLocalTypeIndexIsPerUnit64;
begin
  DoTestLocalTypeIndexIsPerUnit(True);
end;

procedure TIssue21Tests.TestInlineVarsTypedByImportNameLive64;
begin
  DoTestInlineVarsTypedByImportNameLive(True);
end;

procedure TIssue21Tests.TestStepIntoEntersCalledRoutine64;
begin
  DoTestStepIntoEntersCalledRoutine(True);
end;

procedure TIssue21Tests.TestOverloadsKeepTheirOwnLocals64;
begin
  DoTestOverloadsKeepTheirOwnLocals(True);
end;
{$ENDIF}

end.
