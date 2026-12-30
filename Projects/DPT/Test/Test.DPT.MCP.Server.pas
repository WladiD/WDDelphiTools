unit Test.DPT.MCP.Server;

interface

uses

  Winapi.Windows,

  System.Classes,
  System.Generics.Collections,
  System.IOUtils,
  System.JSON,
  System.SyncObjs,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Build.Task,
  DPT.Debugger,
  DPT.Logger,
  DPT.MapFileParser,
  DPT.MCP.Server,
  Test.DPT.McpFixture;

type

  [TestFixture]
  TMcpServerTests = class
  private
    function ResolveTargetPath(const AExeName: string; AUse64Bit: Boolean): string;
    procedure DoTestMcpProtocolFlow(AUse64Bit: Boolean);
    procedure DoTestMcpExceptionFlow(AUse64Bit: Boolean);
  public
    [Test]
    procedure TestMcpProtocolFlow;
    [Test]
    procedure TestMcpExceptionFlow;
    [Test]
    procedure TestMcpSteppingFlow;
    [Test]
    procedure TestMcpStackFrameInfo;
    [Test]
    procedure TestMcpGetLocalsHappyPath;
    [Test]
    procedure TestMcpGetLocalsNoLocalsInProcedure;
    [Test]
    procedure TestMcpGetLocalsCapturedVariables;
    [Test]
    procedure TestMcpGetLocalsInlineVariableBlocks;
    [Test]
    procedure TestMcpGetLocalsByReference;
    [Test]
    procedure TestMcpGetLocalsResult;
    [Test]
    procedure TestMcpEvaluateNotesInlineVariableOutOfScope;
    [Test]
    procedure TestMcpBreakpointOnGenericMethodLine;
    [Test]
    procedure TestMcpPauseBeforeTheAnswerIsKept;
    [Test]
    procedure TestMcpPendingBreakpointsShareSlots;
    [Test]
    procedure TestMcpDescribeBreakpointNamesTenRoutines;
    [Test]
    procedure TestMcpGetLocalsListedInTools;
    [Test]
    procedure TestMcpGetOutputReturnsCapturedLines;
    [Test]
    procedure TestMcpGetOutputSourceFilter;
    [Test]
    procedure TestMcpGetOutputSourceFilterAndTail;
    [Test]
    procedure TestMcpRecentOutputIsDeltaSinceLastResume;
    [Test]
    procedure TestMcpEvaluateExtendedTypes;
    [Test]
    procedure TestMcpEvaluateLocalShortString;
    [Test]
    procedure TestMcpEvaluateGuidLocalWithGuidType;
    [Test]
    procedure TestMcpEvaluateGuidLocalAutoDetectedViaTd32;
    [Test]
    procedure TestMcpEvaluateRejectsInvalidNameAndType;
    [Test]
    procedure TestMcpEvaluateOneLevelFieldNavigation;
    [Test]
    procedure TestMcpEvaluateTwoLevelFieldNavigation;
    [Test]
    procedure TestMcpEvaluateFieldNavigationOnNilMidChain;
    [Test]
    procedure TestMcpEvaluateFieldNavigationUnknownField;
    [Test]
    procedure TestMcpEvaluateRecordFieldNavigation;
    [Test]
    procedure TestMcpEvaluateNestedRecordFieldNavigation;
    [Test]
    procedure TestMcpEvaluateRecordToClassTransition;
    [Test]
    procedure TestMcpEvaluateRecordUnknownFieldFails;
    [Test]
    procedure TestMcpEvaluateGlobalRecordFieldNavigation;
    [Test]
    procedure TestMcpEvaluateHeaderPrefixedRecord;
    [Test]
    procedure TestMcpEvaluateVariantRecord;
    [Test]
    procedure TestMcpEvaluateNarrowIntFieldWidth;
    [Test]
    procedure TestMcpEvaluateClassFieldThroughRegisterParam;
    [Test]
    procedure TestMcpEvaluateSelfFieldInsideInstanceMethod;
    [Test]
    procedure TestMcpEvaluateSelfFromSpillHomeAfterRegisterClobber;
    [Test]
    procedure TestMcpEvaluateFramelessProcLocalsDecoded;
    [Test]
    procedure TestMcpEvaluateFramelessRegParamFromCalleeSavedSpill;
    [Test]
    procedure TestMcpEvaluateByteParamFromMemorySpill;
    [Test]
    procedure TestMcpEvaluateRegisterResidentLocal;
    [Test]
    procedure TestMcpEvaluateConstStringRegParamAfterClobber;
    [Test]
    procedure TestMcpEvaluateCrossUnitRecordLocalDottedWalk;
    [Test]
    procedure TestMcpEvaluateClassFieldPointerToRecordDeref;
    [Test]
    procedure TestMcpEvaluateAmbiguousMemberNameDisambiguation;
    [Test]
    procedure TestMcpEvaluateComplexRecordAndTypedPointer;
    [Test]
    procedure TestMcpEvaluateSharedHeaderRecordViaTMemberConvention;
    [Test]
    procedure TestMcpEvaluateMultiLevelInheritedField;
    [Test]
    procedure TestMcpEvaluateRtlInheritedField;
    [Test]
    procedure TestMcpEvaluateInheritedFieldViaVmtWalk;
    [Test]
    procedure TestMcpEvaluateFieldBackedPropertyResolvesUnderlyingField;
    [Test]
    procedure TestMcpEvaluateGetterBackedPropertyViaCallInjection;
    [Test]
    procedure TestMcpEvaluatePublishedPropertyViaLiveRtti;
    [Test]
    procedure TestMcpEvaluatePublicPropertyViaExtendedRtti;
    [Test]
    procedure TestMcpEvaluateInterfaceLocalNamesImplementor;
    procedure DoTestMcpEvaluateInterfaceLocalNamesImplementor(AUse64Bit: Boolean);
    [Test]
    procedure TestMcpEvaluateFloatTypes;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetection;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionMoreTypes;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionForLocal;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionForGlobal;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionRecordTerminal;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionSelfDottedClassField;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionEnum;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionEnumOnLocalRecord;
    [Test]
    procedure TestMcpEvaluateAutoTypeDetectionEnumInVariantCase;
    [Test]
    procedure TestMcpEvaluateEnumNameClashPicksWrongType;
    [Test]
    procedure TestMcpEvaluateEnumWithoutNameMatchFails;
    [Test]
    procedure TestMcpEvaluateCrossUnitEnumWithSameTypeName;
    [Test]
    procedure TestMcpEvaluateCrossUnitEnumWithoutUnitSuffixHint;
    [Test]
    procedure TestMcpBreakpointManagement;
    [Test]
    procedure TestMcpPendingBreakpoints;
    [Test]
    procedure TestMcpBreakpointLimit;
    [Test]
    procedure TestMcpGetState;
    [Test]
    procedure TestMcpBreakpointUnresolvable;
    [Test]
    procedure TestMcpStopDebugSession;
    [Test]
    procedure TestMcpTerminateDebugSession;
    [Test]
    procedure TestMcpStartSessionWithoutMapFile;
    [Test]
    procedure TestMcpStartSessionWithoutMapAndPendingBreakpoint;
    [Test]
    procedure TestMcpSetBreakpointWithoutMapHintsAtMissingMap;
    [Test]
    procedure TestMcpWaitUntilPaused;
    [Test]
    procedure TestMcpIgnoredExceptions;
    [Test]
    procedure TestMcpMultiThreadedBreakpoints;
    [Test]
    procedure TestMcpListAndSwitchThreads;
    [Test]
    procedure TestMcpMapFileUnlockAfterExit;
    {$IFDEF CPUX64}
    [Test]
    procedure TestMcpProtocolFlow64;
    [Test]
    procedure TestMcpExceptionFlow64;
    [Test]
    procedure TestMcpEvaluateInterfaceLocalNamesImplementor64;
    {$ENDIF}
  end;

implementation

type
  // Stub builder injected via TMcpServer.ProjectBuilder so the start-session
  // tests neither require the Delphi toolchain nor invoke msbuild: it skips
  // the compile and reports a fixed, already-built executable. The real
  // launch/map/rsm path the tests exercise is unaffected.
  TStubProjectBuilder = class(TInterfacedObject, IDptProjectBuilder)
  private
    FExe: String;
  public
    constructor Create(const AExe: String);
    function BuildProject(const AProjectFile, AConfig, APlatform, AExtraArgs: String;
      AOnlyIfChanged: Boolean; const ALogger: ILogger): TDptBuildResult;
  end;

constructor TStubProjectBuilder.Create(const AExe: String);
begin
  inherited Create;
  FExe := AExe;
end;

function TStubProjectBuilder.BuildProject(const AProjectFile, AConfig, APlatform,
  AExtraArgs: String; AOnlyIfChanged: Boolean; const ALogger: ILogger): TDptBuildResult;
begin
  if Assigned(ALogger) then
    ALogger.Log('[stub] skipping build; using prebuilt ' + FExe);
  Result := Default(TDptBuildResult);
  Result.Skipped := True;
  Result.ExitCode := 0;
  Result.OutputExe := FExe;
end;

{ TMcpServerTests }

// The committed DebugTarget.dproj resolves its output to the same prebuilt
// DebugTarget.exe the tests already use; start_debug_session now takes this.
function DebugTargetDProj: String;
begin
  Result := ExpandFileName('Projects\DPT\Test\DebugTarget.dproj');
  if not FileExists(Result) then
    Result := ExpandFileName('DebugTarget.dproj');
end;

/// <summary>
///   The answer of the server to the request with the id AId among the
///   lines written so far, the latest one first; empty when there is
///   none. Requests of the server itself carry an id too, but a method
///   instead of a result.
/// </summary>
function ResponseTo(AWriter: TStringTextWriter; AId: Integer): String;
var
  Id  : TJSONValue;
  Json: TJSONValue;
  Line: String;
begin
  Result := '';
  for var I: Integer := AWriter.GetCount - 1 downto 0 do
  begin
    Line := AWriter.GetLine(I);
    Json := TJSONObject.ParseJSONValue(Line);
    try
      if (Json is TJSONObject) and (TJSONObject(Json).GetValue('method') = nil) then
      begin
        Id := TJSONObject(Json).GetValue('id');
        if (Id is TJSONNumber) and (TJSONNumber(Id).AsInt = AId) then
          Exit(Line);
      end;
    finally
      Json.Free;
    end;
  end;
end;

/// <summary>
///   The line of DebugTarget.dpr, next to DebugTarget.exe at AExePath,
///   that holds AStatement.
/// </summary>
function ProgramLineOf(const AExePath, AStatement: String): Integer;
var
  Source: TStringList;
begin
  Result := 0;
  Source := TStringList.Create;
  try
    Source.LoadFromFile(ExpandFileName(ExtractFilePath(AExePath) + '..\DebugTarget.dpr'));
    for var I: Integer := 0 to Source.Count - 1 do
      if Source[I].Contains(AStatement) then
      begin
        Assert.AreEqual(0, Result, 'More than one line of DebugTarget.dpr holds ' + AStatement);
        Result := I + 1;
      end;
  finally
    Source.Free;
  end;
  Assert.IsTrue(Result > 0, 'No line of DebugTarget.dpr holds ' + AStatement);
end;

function TMcpServerTests.ResolveTargetPath(const AExeName: string; AUse64Bit: Boolean): string;
begin
  if AUse64Bit then
  begin
    Result := ExpandFileName('Projects\DPT\Test\Win64\' + AExeName);
    if not FileExists(Result) then
      Result := ExpandFileName('Win64\' + AExeName);
  end
  else
  begin
    Result := ExpandFileName('Projects\DPT\Test\Win32\' + AExeName);
    if not FileExists(Result) then
      Result := ExpandFileName('Win32\' + AExeName);
  end;
end;

procedure TMcpServerTests.DoTestMcpProtocolFlow(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
  StackMemoryLine: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', AUse64Bit);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // initialize
      Assert.AreEqual(1, OutputWriter.GetCount, 'Initialize failed');

      Server.RunOnce; // set_breakpoint
      Assert.AreEqual(2, OutputWriter.GetCount, 'SetBreakpoint failed');

      Server.RunOnce; // ignore_exception
      Assert.AreEqual(3, OutputWriter.GetCount, 'IgnoreException failed');

      Server.RunOnce; // continue (async)
      Assert.AreEqual(4, OutputWriter.GetCount, 'Continue failed');
      Assert.IsTrue(OutputWriter.GetLine(3).Contains('Execution resumed'), 'Continue should return immediately: ' + OutputWriter.GetLine(3));

      // Wait for breakpoint notification from debugger thread
      WaitForOutput(OutputWriter, 6);
      Assert.IsTrue(OutputWriter.GetLine(4).Contains('notifications/stopped'), 'Expected stopped notification: ' + OutputWriter.GetLine(4));
      Assert.IsTrue(OutputWriter.GetLine(4).Contains('breakpoint'), 'Expected breakpoint reason');

      // Now state is paused, we can inspect
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_stack_trace", "arguments": {}}}');
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "get_stack_memory", "arguments": {}}}');
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "DebugTarget.GGlobalInt", "type": "int"}}}');
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 8, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "DebugTarget.GGlobalString", "type": "string"}}}');
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 9, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "DebugTarget.GGlobalObject", "type": "object"}}}');
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 10, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "LocalInt", "type": "int"}}}');
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 11, "method": "tools/call", "params": {"name": "get_stack_slots", "arguments": {}}}');

      Server.RunOnce; // get_stack_trace
      Assert.AreEqual(7, OutputWriter.GetCount, 'StackTrace failed');
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('DeepProcedure'), 'DeepProcedure missing');

      Server.RunOnce; // get_stack_memory
      Assert.AreEqual(8, OutputWriter.GetCount, 'StackMemory failed');
      StackMemoryLine := OutputWriter.GetLine(7);
      if not AUse64Bit then
        Assert.IsTrue(StackMemoryLine.Contains('78 56 34 12'), 'LocalInt missing in stack dump')
      else
        // On x64, LocalInt may be in a register rather than on the stack
        Assert.IsTrue(StackMemoryLine.Contains('SP'), 'Stack memory should contain SP/RSP indicator');

      Server.RunOnce; // evaluate GGlobalInt
      Assert.AreEqual(9, OutputWriter.GetCount, 'Evaluate GGlobalInt failed');
      Assert.IsTrue(OutputWriter.GetLine(8).Contains('287454020'), 'GGlobalInt value 287454020 missing');

      Server.RunOnce; // evaluate GGlobalString
      Assert.AreEqual(10, OutputWriter.GetCount, 'Evaluate GGlobalString failed');
      Assert.IsTrue(OutputWriter.GetLine(9).Contains('Hello Global'), 'GGlobalString value "Hello Global" missing: ' + OutputWriter.GetLine(9));

      Server.RunOnce; // evaluate GGlobalObject
      Assert.AreEqual(11, OutputWriter.GetCount, 'Evaluate GGlobalObject failed');
      Assert.IsTrue(OutputWriter.GetLine(10).Contains('TStringList'), 'GGlobalObject class name TStringList missing: ' + OutputWriter.GetLine(10));

      Server.RunOnce; // evaluate LocalInt
      Assert.AreEqual(12, OutputWriter.GetCount, 'Evaluate LocalInt failed');
      Assert.IsTrue(OutputWriter.GetLine(11).Contains('305419896'), 'LocalInt value 305419896 ($12345678) missing: ' + OutputWriter.GetLine(11));

      Server.RunOnce; // get_stack_slots
      Assert.AreEqual(13, OutputWriter.GetCount, 'GetStackSlots failed');
      if not AUse64Bit then
        Assert.IsTrue(OutputWriter.GetLine(12).Contains('12345678'), 'LocalInt missing in stack slots');

    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.DoTestMcpExceptionFlow(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  LJSON: TJSONObject;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('ExceptionTarget.exe', AUse64Bit);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    // This test specifically verifies native-exception reporting (the
    // c0000005 access violation raised by CrashProcedure), so it opts
    // INTO breaking on native first-chance exceptions (default is off).
    // Some environments also inject a benign native C++ EH first-chance
    // exception (code E06D7363) during target startup; ignore it by code
    // so the first surfaced debugger_exception is the c0000005 asserted.
    Debugger.BreakOnNativeFirstChance := True;
    Debugger.IgnoreExceptionCode($E06D7363);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // continue (async)

      // Wait for exception notification from debugger thread
      WaitForOutput(OutputWriter, 3);

      var ExceptionNotifFound := False;
      for var I := 0 to OutputWriter.GetCount - 1 do
      begin
        if OutputWriter.GetLine(I).Contains('notifications/debugger_exception') then
        begin
          ExceptionNotifFound := True;
          LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(I)) as TJSONObject;
          try
            var Params := LJSON.GetValue('params') as TJSONObject;
            Assert.AreEqual('c0000005', Params.GetValue('code').Value);
            Assert.AreEqual('ExceptionTarget.CrashProcedure', Params.GetValue('procedure').Value);
          finally
            LJSON.Free;
          end;
        end;
      end;
      Assert.IsTrue(ExceptionNotifFound, 'Exception notification not received');

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');
      Server.RunOnce;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpProtocolFlow;
begin
  DoTestMcpProtocolFlow(False);
end;

procedure TMcpServerTests.TestMcpExceptionFlow;
begin
  DoTestMcpExceptionFlow(False);
end;

{$IFDEF CPUX64}
procedure TMcpServerTests.TestMcpProtocolFlow64;
begin
  DoTestMcpProtocolFlow(True);
end;

procedure TMcpServerTests.TestMcpExceptionFlow64;
begin
  DoTestMcpExceptionFlow(True);
end;
{$ENDIF}

procedure TMcpServerTests.TestMcpSteppingFlow;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
  StepNotif: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 19}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // continue (async)

      // Wait for breakpoint notification at line 22
      WaitForOutput(OutputWriter, 5);
      Assert.IsTrue(OutputWriter.GetLine(3).Contains('notifications/stopped'), 'Expected stopped notification after continue');

      // step_into (async)
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "step_into", "arguments": {}}}');
      Server.RunOnce;
      // The step may be over before its request is answered: the answer and
      // the notification of the pause come from two threads, in either order.
      Assert.IsTrue(ResponseTo(OutputWriter, 4).Contains('Stepping into'),
        'Step into should return immediately: ' + ResponseTo(OutputWriter, 4));

      // Wait for step notification
      WaitForOutput(OutputWriter, 8);

      // step_into again (async)
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "step_into", "arguments": {}}}');
      Server.RunOnce;

      // Wait for step notification
      WaitForOutput(OutputWriter, 10);
      
      StepNotif := '';
      for var I := OutputWriter.GetCount - 1 downto 0 do
      begin
        if OutputWriter.GetLine(I).Contains('notifications/stopped') then
        begin
          StepNotif := OutputWriter.GetLine(I);
          Break;
        end;
      end;
      Assert.IsTrue(StepNotif <> '', 'Expected stopped notification after second step');
      Assert.IsTrue(StepNotif.Contains('DebugTarget'), 'Step should be in DebugTarget: ' + StepNotif);

    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A step can be over before the request for it is answered: the debug
///   loop reports the pause while the request is still on its way out.
///   The pause must not be lost to the "running" that the request leaves
///   behind. A single assignment is the shortest way there is from one
///   pause to the next; the test goes over three of them, once with each
///   request that lets the program go on, and has to find the server
///   paused at the next line every time.
///   <para>
///   Which thread is first is up to the scheduler, so the test takes the
///   choice away from it: on one processor, with the requesting thread
///   below the debug loop and the program, the request only goes on once
///   both of them wait - the step is always over first.
///   </para>
/// </summary>
procedure TMcpServerTests.TestMcpPauseBeforeTheAnswerIsKept;
const
  // LocalA, LocalB and LocalC of LocalsProcedure are assigned a line
  // each; the breakpoint that "continue" runs into is on the line after.
  Requests: array[1..3] of record
    Tool  : String;
    Answer: String;
  end = (
    (Tool: 'step_over'; Answer: 'Stepping over'),
    (Tool: 'step_into'; Answer: 'Stepping into'),
    (Tool: 'continue';  Answer: 'Execution resumed'));
var
  Debugger    : TDebugger;
  ExePath     : String;
  FirstLine   : Integer;
  InputReader : TStringTextReader;
  OneCore     : NativeUInt;
  OutputWriter: TStringTextWriter;
  Priority    : Integer;
  ProcessCores: NativeUInt;
  Server      : TMcpServer;
  State       : String;
  SystemCores : NativeUInt;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  FirstLine := ProgramLineOf(ExePath, 'LocalA := $12345678;');

  Win32Check(GetProcessAffinityMask(GetCurrentProcess, ProcessCores, SystemCores));
  OneCore := 1;
  while (ProcessCores and OneCore) = 0 do
    OneCore := OneCore shl 1;
  Priority := GetThreadPriority(GetCurrentThread);
  // The program is started below and inherits the one processor.
  Win32Check(SetProcessAffinityMask(GetCurrentProcess, OneCore));
  Win32Check(SetThreadPriority(GetCurrentThread, THREAD_PRIORITY_LOWEST));
  try
    InputReader := TStringTextReader.Create(
      '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
      Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": %d}}}',
        [FirstLine]) + sLineBreak +
      Format('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": %d}}}',
        [FirstLine + High(Requests)]) + sLineBreak +
      '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}');

    Debugger := TDebugger.Create;
    try
      Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
      Debugger.LoadDebugInfoFromExe(ExePath);
      TDebuggerThread.Create(Debugger, ExePath);
      Debugger.WaitForReady(5000);

      OutputWriter := TStringTextWriter.Create;
      Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
      try
        Server.RunOnce; // init
        Server.RunOnce; // set_breakpoint, at the first assignment
        Server.RunOnce; // set_breakpoint, behind the last one
        Server.RunOnce; // ignore_exception: the one the fixture raises on its way
        Server.RunOnce; // continue
        Server.RunOnce; // wait_until_paused
        State := ResponseTo(OutputWriter, 4);
        Assert.IsTrue(State.Contains('paused') and State.Contains(Format('\"line\":%d', [FirstLine])),
          'The session should be paused at the breakpoint: ' + State);

        for var Step: Integer := Low(Requests) to High(Requests) do
        begin
          InputReader.FLines.Add(Format(
            '{"jsonrpc": "2.0", "id": %d, "method": "tools/call", "params": {"name": "%s", "arguments": {}}}',
            [10 * Step, Requests[Step].Tool]));
          Server.RunOnce;
          Assert.IsTrue(ResponseTo(OutputWriter, 10 * Step).Contains(Requests[Step].Answer),
            Format('%s should be accepted: %s', [Requests[Step].Tool, ResponseTo(OutputWriter, 10 * Step)]));

          InputReader.FLines.Add(Format(
            '{"jsonrpc": "2.0", "id": %d, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 2000}}}',
            [10 * Step + 1]));
          Server.RunOnce;
          State := ResponseTo(OutputWriter, 10 * Step + 1);
          Assert.IsTrue(State.Contains('paused') and State.Contains(Format('\"line\":%d', [FirstLine + Step])),
            Format('After %s the server should be paused at line %d: %s', [Requests[Step].Tool, FirstLine + Step, State]));
        end;
      finally
        Server.Free;
        InputReader.Free;
        OutputWriter.Free;
      end;
    finally
      Debugger.Free;
    end;
  finally
    SetThreadPriority(GetCurrentThread, Priority);
    SetProcessAffinityMask(GetCurrentProcess, ProcessCores);
  end;
end;

procedure TMcpServerTests.TestMcpStackFrameInfo;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  LJSON: TJSONObject;
  ResultObj, Meta: TJSONObject;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      // Wait for breakpoint notification
      WaitForOutput(OutputWriter, 6);

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_stack_slots", "arguments": {}}}');
      Server.RunOnce; // get_stack_slots

      Assert.AreEqual(7, OutputWriter.GetCount);
      LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(6)) as TJSONObject;
      try
        ResultObj := LJSON.GetValue('result') as TJSONObject;
        Meta := ResultObj.GetValue('frame_metadata') as TJSONObject;
        Assert.IsNotNull(Meta, 'Frame metadata missing');
        Assert.AreEqual('DebugTarget.DeepProcedure', Meta.GetValue('procedure').Value);

        var LocalSize := (Meta.GetValue('local_variable_size') as TJSONNumber).AsInt;
        Assert.IsTrue(LocalSize >= 4, 'Detected local size too small: ' + IntToStr(LocalSize));
      finally
        LJSON.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpGetLocalsHappyPath;
var
  Debugger    : TDebugger;
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  MapFile     : String;
  LJSON       : TJSONObject;
  ResultObj   : TJSONObject;
  ContentArr  : TJSONArray;
  Inner       : TJSONObject;
  Locals      : TJSONArray;
  Names       : TStringList;
  HexValues   : TStringList;
  I           : Integer;
  Line        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // Break on the Writeln in LocalsProcedure once all three locals
  // (LocalA / LocalB / LocalC) have been assigned.
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 45}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp line 38
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      WaitForOutput(OutputWriter, 6); // stopped notification + sampling request

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_locals", "arguments": {}}}');
      Server.RunOnce;

      Assert.AreEqual(7, OutputWriter.GetCount, 'get_locals response missing');
      Line := OutputWriter.GetLine(6);
      LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
      try
        ResultObj := LJSON.GetValue('result') as TJSONObject;
        Assert.IsNotNull(ResultObj, 'No result object in get_locals response');
        ContentArr := ResultObj.GetValue('content') as TJSONArray;
        Assert.IsNotNull(ContentArr, 'No content array in get_locals response');
        Assert.IsTrue(ContentArr.Count > 0, 'Empty content array');

        // Inner payload is a JSON string inside content[0].text.
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          Assert.IsTrue(Inner.GetValue('procedure').Value.Contains('LocalsProcedure'),
            'procedure field should reference LocalsProcedure, got: ' +
            Inner.GetValue('procedure').Value);
          Locals := Inner.GetValue('locals') as TJSONArray;
          Assert.IsNotNull(Locals, 'locals array missing');
          Assert.IsTrue(Locals.Count >= 3,
            Format('Expected at least 3 locals, got %d', [Locals.Count]));

          Names := TStringList.Create;
          HexValues := TStringList.Create;
          try
            for I := 0 to Locals.Count - 1 do
            begin
              Names.Add((Locals.Items[I] as TJSONObject).GetValue('name').Value);
              HexValues.Values[(Locals.Items[I] as TJSONObject).GetValue('name').Value] :=
                (Locals.Items[I] as TJSONObject).GetValue('hex').Value;
            end;
            Assert.IsTrue(Names.IndexOf('LocalA') >= 0, 'LocalA missing');
            Assert.IsTrue(Names.IndexOf('LocalB') >= 0, 'LocalB missing');
            Assert.IsTrue(Names.IndexOf('LocalC') >= 0, 'LocalC missing');
            // LocalA = $12345678 -> first 4 LE bytes "78 56 34 12"
            Assert.IsTrue(HexValues.Values['LocalA'].StartsWith('78 56 34 12'),
              'LocalA hex must start with "78 56 34 12", got: ' + HexValues.Values['LocalA']);
            // LocalB = $1122334455667788 -> 8 LE bytes "88 77 66 55 44 33 22 11"
            Assert.AreEqual('88 77 66 55 44 33 22 11',
              HexValues.Values['LocalB'].ToUpper,
              'LocalB hex mismatch');
            // LocalC = $DEADBEEF -> first 4 LE bytes "EF BE AD DE"
            Assert.IsTrue(HexValues.Values['LocalC'].ToUpper.StartsWith('EF BE AD DE'),
              'LocalC hex must start with "EF BE AD DE", got: ' + HexValues.Values['LocalC']);
            // The declared type of each local, by the name it has in the
            // routine's unit (DPT.Rsm.Format.md, type index of a unit).
            for I := 0 to Locals.Count - 1 do
            begin
              var LocalObj: TJSONObject := Locals.Items[I] as TJSONObject;
              var LocalName: String := LocalObj.GetValue('name').Value;
              var Expected: String := '';
              if LocalName = 'LocalA' then
                Expected := 'Integer'
              else if LocalName = 'LocalB' then
                Expected := 'Int64'
              else if LocalName = 'LocalC' then
                Expected := 'Cardinal';
              if Expected = '' then
                Continue;
              Assert.IsNotNull(LocalObj.GetValue('type'), LocalName + ': no "type" in get_locals');
              Assert.AreEqual(Expected, LocalObj.GetValue('type').Value, 'type of ' + LocalName);
            end;
          finally
            HexValues.Free;
            Names.Free;
          end;
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpGetLocalsNoLocalsInProcedure;
var
  Debugger    : TDebugger;
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  MapFile     : String;
  LJSON       : TJSONObject;
  ResultObj   : TJSONObject;
  ContentArr  : TJSONArray;
  Text        : String;
  Line        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // TargetProcedure (line 17) is covered by TD32 but declares no
  // local variables. The handler must report this distinctly so an
  // AI agent can tell it apart from "no debug info".
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 19}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp line 17
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue

      WaitForOutput(OutputWriter, 6);

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_locals", "arguments": {}}}');
      Server.RunOnce;

      Line := OutputWriter.GetLine(6);
      LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
      try
        ResultObj := LJSON.GetValue('result') as TJSONObject;
        ContentArr := ResultObj.GetValue('content') as TJSONArray;
        Text := (ContentArr.Items[0] as TJSONObject).GetValue('text').Value;
        Assert.IsTrue(Text.Contains('no recorded local variables'),
          'Response should explain that the procedure has no locals; got: ' + Text);
        Assert.IsTrue(Text.Contains('TargetProcedure'),
          'Response should name the procedure; got: ' + Text);
        // Must NOT be marked isError (this is informational, not a failure).
        var IsErr := ResultObj.GetValue('isError');
        Assert.IsTrue((IsErr = nil) or not (IsErr is TJSONBool) or
          not (IsErr as TJSONBool).AsBoolean,
          'Empty-locals response should be a regular text result, not isError');
      finally
        LJSON.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   get_locals in a routine that creates an anonymous method
///   (ClCaptures of DebugTarget.Closures.pas): a captured variable is in
///   the answer with "captured_in" and "field_offset" in place of
///   "bp_offset"; the captured parameter once, with the value the routine
///   changed it to and not the one it was called with; a variable that is
///   not captured as before.
/// </summary>
procedure TMcpServerTests.TestMcpGetLocalsCapturedVariables;
const
  // The argument DebugTarget.dpr passes to ClosuresProbe; ClCaptures is
  // called with AStep = seed + 7 and adds 1000 to it.
  Seed        = 110;
  FixtureFile = 'DebugTarget.Closures.pas';
  Marker      = '// CL-BP: outer';
var
  BpLine      : Integer;
  ContentArr  : TJSONArray;
  Debugger    : TDebugger;
  ExePath     : String;
  Inner       : TJSONObject;
  InputReader : TStringTextReader;
  LJSON       : TJSONObject;
  Locals      : TJSONArray;
  OutputWriter: TStringTextWriter;
  Server      : TMcpServer;
  Source      : TStringList;
  StepHex     : String;
  StepSeen    : Integer;
  PlainSeen   : Integer;
  StepValue   : Cardinal;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  BpLine := 0;
  Source := TStringList.Create;
  try
    Source.LoadFromFile(ExpandFileName(ExtractFilePath(ExePath) + '..\' + FixtureFile));
    for var I: Integer := 0 to Source.Count - 1 do
      if Source[I].TrimRight.EndsWith(Marker) then
        BpLine := I + 1;
  finally
    Source.Free;
  end;
  Assert.IsTrue(BpLine > 0, 'Marker not found in ' + FixtureFile);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [FixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      WaitForOutput(OutputWriter, 6); // stopped notification + sampling request

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_locals", "arguments": {}}}');
      Server.RunOnce;

      Assert.AreEqual(7, OutputWriter.GetCount, 'get_locals response missing');
      LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(6)) as TJSONObject;
      try
        ContentArr := (LJSON.GetValue('result') as TJSONObject).GetValue('content') as TJSONArray;
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          Assert.IsTrue(Inner.GetValue('procedure').Value.Contains('ClCaptures'),
            'procedure should be ClCaptures, got: ' + Inner.GetValue('procedure').Value);
          Locals := Inner.GetValue('locals') as TJSONArray;
          Assert.IsNotNull(Locals, 'locals array missing');
          StepValue := Seed + 7 + 1000;
          StepHex := Format('%.2X %.2X %.2X %.2X', [StepValue and $FF, (StepValue shr 8) and $FF,
            (StepValue shr 16) and $FF, (StepValue shr 24) and $FF]);
          StepSeen := 0;
          PlainSeen := 0;
          for var I: Integer := 0 to Locals.Count - 1 do
          begin
            var Entry: TJSONObject := Locals.Items[I] as TJSONObject;
            var Name: String := Entry.GetValue('name').Value;
            if Name = 'AStep' then
            begin
              Inc(StepSeen);
              Assert.IsNotNull(Entry.GetValue('captured_in'), 'AStep: no "captured_in"');
              Assert.AreEqual('__frame', Entry.GetValue('captured_in').Value, 'AStep: captured_in');
              Assert.IsNotNull(Entry.GetValue('field_offset'), 'AStep: no "field_offset"');
              Assert.IsTrue((Entry.GetValue('field_offset') as TJSONNumber).AsInt > 0, 'AStep: field_offset');
              Assert.IsNull(Entry.GetValue('bp_offset'), 'AStep: a captured variable has no "bp_offset"');
              Assert.IsTrue(Entry.GetValue('hex').Value.ToUpper.StartsWith(StepHex),
                Format('AStep: hex must start with "%s", got: %s', [StepHex, Entry.GetValue('hex').Value]));
              Assert.IsNotNull(Entry.GetValue('type'), 'AStep: no "type"');
              Assert.AreEqual('Integer', Entry.GetValue('type').Value, 'AStep: type');
            end
            else if Name = 'LClPlain' then
            begin
              Inc(PlainSeen);
              Assert.IsNotNull(Entry.GetValue('bp_offset'), 'LClPlain: no "bp_offset"');
              Assert.IsNull(Entry.GetValue('captured_in'), 'LClPlain is not captured');
              Assert.IsNull(Entry.GetValue('field_offset'), 'LClPlain is not captured');
            end;
          end;
          Assert.AreEqual(1, StepSeen, 'AStep must be listed once');
          Assert.AreEqual(1, PlainSeen, 'LClPlain must be listed once');
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   get_locals in a method with var and out parameters (TRpHost.Take of
///   DebugTarget.RefParams.pas): a parameter the caller passes a
///   reference for has "by_reference", and its "hex" are the bytes of the
///   value, not of the reference. Self, the object, has no such mark.
///   evaluate shows the value.
/// </summary>
procedure TMcpServerTests.TestMcpGetLocalsByReference;
const
  // The argument DebugTarget.dpr passes to RefParamsProbe; ACount is
  // seed + 71 and the method has added the 9 of FRpBase.
  Seed        = 517;
  FixtureFile = 'DebugTarget.RefParams.pas';
  Marker      = '// RP-BP: Method';
var
  BpLine      : Integer;
  ContentArr  : TJSONArray;
  Count       : Integer;
  Debugger    : TDebugger;
  ExePath     : String;
  Inner       : TJSONObject;
  InputReader : TStringTextReader;
  LJSON       : TJSONObject;
  Locals      : TJSONArray;
  OutputWriter: TStringTextWriter;
  Seen        : Integer;
  Server      : TMcpServer;
  Source      : TStringList;
  Text        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Count := Seed + 71 + 9;
  BpLine := 0;
  Source := TStringList.Create;
  try
    Source.LoadFromFile(ExpandFileName(ExtractFilePath(ExePath) + '..\' + FixtureFile));
    for var I: Integer := 0 to Source.Count - 1 do
      if Source[I].TrimRight.EndsWith(Marker) then
        BpLine := I + 1;
  finally
    Source.Free;
  end;
  Assert.IsTrue(BpLine > 0, 'Marker not found in ' + FixtureFile);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [FixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      WaitForOutput(OutputWriter, 6); // stopped notification + sampling request

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_locals", "arguments": {}}}');
      Server.RunOnce;

      Assert.AreEqual(7, OutputWriter.GetCount, 'get_locals response missing');
      LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(6)) as TJSONObject;
      try
        ContentArr := (LJSON.GetValue('result') as TJSONObject).GetValue('content') as TJSONArray;
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          Assert.IsTrue(Inner.GetValue('procedure').Value.Contains('Take'),
            'procedure should be TRpHost.Take, got: ' + Inner.GetValue('procedure').Value);
          Locals := Inner.GetValue('locals') as TJSONArray;
          Assert.IsNotNull(Locals, 'locals array missing');
          Seen := 0;
          for var I: Integer := 0 to Locals.Count - 1 do
          begin
            var Entry: TJSONObject := Locals.Items[I] as TJSONObject;
            var Name: String := Entry.GetValue('name').Value;
            if Name = 'ACount' then
            begin
              Inc(Seen);
              Assert.IsNotNull(Entry.GetValue('by_reference'), 'ACount: no "by_reference"');
              Assert.AreEqual('true', Entry.GetValue('by_reference').Value, 'ACount: by_reference');
              Assert.IsNotNull(Entry.GetValue('bp_offset'), 'ACount: no "bp_offset"');
              Assert.IsTrue(Entry.GetValue('hex').Value.ToUpper.StartsWith(
                Format('%.2X %.2X 00 00', [Count and $FF, Count shr 8])), 'ACount: hex is ' + Entry.GetValue('hex').Value);
            end
            else if Name = 'Self' then
            begin
              Inc(Seen);
              Assert.IsNull(Entry.GetValue('by_reference'), 'Self is the object and no reference to it');
            end;
          end;
          Assert.AreEqual(2, Seen, 'ACount and Self in the answer');
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "ACount"}}}');
      Server.RunOnce;
      Assert.AreEqual(8, OutputWriter.GetCount, 'evaluate response missing');
      Text := OutputWriter.GetLine(7);
      Assert.IsTrue(Text.Contains(IntToStr(Count) + ' '), 'evaluate ACount must read the value, got: ' + Text);
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   get_locals in a function that returns a record (RsTriple of
///   DebugTarget.Results.pas): Result, which the function writes through
///   a hidden parameter, is in the answer with "by_reference", and its
///   "hex" are the bytes of the record, not of its address. The declared
///   parameter has no such mark. evaluate reads a field of the Result.
/// </summary>
procedure TMcpServerTests.TestMcpGetLocalsResult;
const
  // The argument DebugTarget.dpr passes to ResultsProbe; the fields of
  // the record are seed + 4, + 5 and + 6.
  Seed        = 268;
  FixtureFile = 'DebugTarget.Results.pas';
  Marker      = '// RS-BP: Triple';
var
  BpLine      : Integer;
  ContentArr  : TJSONArray;
  Count       : Integer;
  Debugger    : TDebugger;
  ExePath     : String;
  Inner       : TJSONObject;
  InputReader : TStringTextReader;
  LJSON       : TJSONObject;
  Locals      : TJSONArray;
  OutputWriter: TStringTextWriter;
  Seen        : Integer;
  Server      : TMcpServer;
  Source      : TStringList;
  Text        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Count := Seed + 4;
  BpLine := 0;
  Source := TStringList.Create;
  try
    Source.LoadFromFile(ExpandFileName(ExtractFilePath(ExePath) + '..\' + FixtureFile));
    for var I: Integer := 0 to Source.Count - 1 do
      if Source[I].TrimRight.EndsWith(Marker) then
        BpLine := I + 1;
  finally
    Source.Free;
  end;
  Assert.IsTrue(BpLine > 0, 'Marker not found in ' + FixtureFile);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [FixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      WaitForOutput(OutputWriter, 6); // stopped notification + sampling request

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_locals", "arguments": {}}}');
      Server.RunOnce;

      Assert.AreEqual(7, OutputWriter.GetCount, 'get_locals response missing');
      LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(6)) as TJSONObject;
      try
        ContentArr := (LJSON.GetValue('result') as TJSONObject).GetValue('content') as TJSONArray;
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          Assert.IsTrue(Inner.GetValue('procedure').Value.Contains('RsTriple'),
            'procedure should be RsTriple, got: ' + Inner.GetValue('procedure').Value);
          Locals := Inner.GetValue('locals') as TJSONArray;
          Assert.IsNotNull(Locals, 'locals array missing');
          Seen := 0;
          for var I: Integer := 0 to Locals.Count - 1 do
          begin
            var Entry: TJSONObject := Locals.Items[I] as TJSONObject;
            var Name: String := Entry.GetValue('name').Value;
            if Name = 'Result' then
            begin
              Inc(Seen);
              Assert.IsNotNull(Entry.GetValue('by_reference'), 'Result: no "by_reference"');
              Assert.AreEqual('true', Entry.GetValue('by_reference').Value, 'Result: by_reference');
              Assert.IsTrue(Entry.GetValue('hex').Value.ToUpper.StartsWith(
                Format('%.2X %.2X 00 00 %.2X %.2X 00 00', [Count and $FF, Count shr 8, (Count + 1) and $FF,
                  (Count + 1) shr 8])), 'Result: hex is ' + Entry.GetValue('hex').Value);
            end
            else if Name = 'ASeed' then
            begin
              Inc(Seen);
              Assert.IsNull(Entry.GetValue('by_reference'), 'ASeed is passed by value');
            end;
          end;
          Assert.AreEqual(2, Seen, 'Result and ASeed in the answer');
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "Result.RsB"}}}');
      Server.RunOnce;
      Assert.AreEqual(8, OutputWriter.GetCount, 'evaluate response missing');
      Text := OutputWriter.GetLine(7);
      Assert.IsTrue(Text.Contains(IntToStr(Count + 1) + ' '), 'evaluate Result.RsB must read the field, got: ' + Text);
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   get_locals in a routine with two blocks that each declare an inline
///   variable of one name (IbSiblings of DebugTarget.InlineBlocks.pas),
///   paused in the second block: both variables are in the answer, each
///   with "block" -- where the paused line is, seen from the code range
///   the TD32 information records for the variable. A local of the
///   routine's var section has no "block". evaluate reads the name as the
///   variable of the second block.
/// </summary>
procedure TMcpServerTests.TestMcpGetLocalsInlineVariableBlocks;
const
  // The argument DebugTarget.dpr passes to InlineBlocksProbe; the second
  // LIbTwin is an Int64 with the value seed + 12 + 2^32.
  Seed        = 170;
  FixtureFile = 'DebugTarget.InlineBlocks.pas';
  Marker      = '// IB-BP: sibling second';
var
  BpLine      : Integer;
  ContentArr  : TJSONArray;
  Debugger    : TDebugger;
  ExePath     : String;
  Inner       : TJSONObject;
  InputReader : TStringTextReader;
  InsideSeen  : Integer;
  AfterSeen   : Integer;
  LJSON       : TJSONObject;
  Locals      : TJSONArray;
  OutputWriter: TStringTextWriter;
  Server      : TMcpServer;
  Source      : TStringList;
  Text        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  BpLine := 0;
  Source := TStringList.Create;
  try
    Source.LoadFromFile(ExpandFileName(ExtractFilePath(ExePath) + '..\' + FixtureFile));
    for var I: Integer := 0 to Source.Count - 1 do
      if Source[I].TrimRight.EndsWith(Marker) then
        BpLine := I + 1;
  finally
    Source.Free;
  end;
  Assert.IsTrue(BpLine > 0, 'Marker not found in ' + FixtureFile);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [FixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Debugger.LoadDebugInfoFromExe(ExePath);
    Assert.IsNotNull(Debugger.Td32Reader, 'The fixture is expected to carry TD32 information');
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      WaitForOutput(OutputWriter, 6); // stopped notification + sampling request

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_locals", "arguments": {}}}');
      Server.RunOnce;

      Assert.AreEqual(7, OutputWriter.GetCount, 'get_locals response missing');
      LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(6)) as TJSONObject;
      try
        ContentArr := (LJSON.GetValue('result') as TJSONObject).GetValue('content') as TJSONArray;
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          Assert.IsTrue(Inner.GetValue('procedure').Value.Contains('IbSiblings'),
            'procedure should be IbSiblings, got: ' + Inner.GetValue('procedure').Value);
          Locals := Inner.GetValue('locals') as TJSONArray;
          Assert.IsNotNull(Locals, 'locals array missing');
          InsideSeen := 0;
          AfterSeen := 0;
          for var I: Integer := 0 to Locals.Count - 1 do
          begin
            var Entry: TJSONObject := Locals.Items[I] as TJSONObject;
            var Name: String := Entry.GetValue('name').Value;
            if Name = 'LIbTwin' then
            begin
              Assert.IsNotNull(Entry.GetValue('block'), 'LIbTwin: no "block"');
              Assert.IsNotNull(Entry.GetValue('type'), 'LIbTwin: no "type"');
              if Entry.GetValue('block').Value = 'inside' then
              begin
                Inc(InsideSeen);
                Assert.AreEqual('Int64', Entry.GetValue('type').Value, 'the LIbTwin of the block the program is in');
                Assert.IsTrue(Entry.GetValue('hex').Value.ToUpper.StartsWith(Format('%.2X 00 00 00 01 00 00 00', [Seed + 12])),
                  'LIbTwin of the second block: hex is ' + Entry.GetValue('hex').Value);
              end
              else
              begin
                Inc(AfterSeen);
                Assert.AreEqual('after', Entry.GetValue('block').Value, 'the LIbTwin of the first block');
                Assert.AreEqual('Integer', Entry.GetValue('type').Value, 'the LIbTwin of the first block');
              end;
            end
            else if Name = 'Result' then
              Assert.IsNull(Entry.GetValue('block'), 'Result is no inline variable and has no "block"');
          end;
          Assert.AreEqual(1, InsideSeen, 'one LIbTwin whose block the program is in');
          Assert.AreEqual(1, AfterSeen, 'one LIbTwin whose block is over');
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "LIbTwin"}}}');
      Server.RunOnce;
      Assert.AreEqual(8, OutputWriter.GetCount, 'evaluate response missing');
      Text := OutputWriter.GetLine(7);
      Assert.IsTrue(Text.Contains(IntToStr(Int64(Seed) + 12 + Int64($100000000))),
        'evaluate LIbTwin must read the variable of the second block, got: ' + Text);
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   evaluate reads an inline variable also on a line outside its scope,
///   when it is the only one of its name -- and says so: behind the block
///   of LIbOuter (IbNested of DebugTarget.InlineBlocks) the answer has the
///   value the variable had last and a note that it is out of scope. A
///   variable that is in scope, or no inline variable, has no note.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateNotesInlineVariableOutOfScope;
const
  // The argument DebugTarget.dpr passes to InlineBlocksProbe; LIbOuter is
  // seed + 21, the LIbInner of the third block seed + 23 + 2^32.
  Seed        = 170;
  FixtureFile = 'DebugTarget.InlineBlocks.pas';
  Marker      = '// IB-BP: nested sibling';
var
  BpLine      : Integer;
  Debugger    : TDebugger;
  ExePath     : String;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  Server      : TMcpServer;
  Source      : TStringList;
  Text        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  BpLine := 0;
  Source := TStringList.Create;
  try
    Source.LoadFromFile(ExpandFileName(ExtractFilePath(ExePath) + '..\' + FixtureFile));
    for var I: Integer := 0 to Source.Count - 1 do
      if Source[I].TrimRight.EndsWith(Marker) then
        BpLine := I + 1;
  finally
    Source.Free;
  end;
  Assert.IsTrue(BpLine > 0, 'Marker not found in ' + FixtureFile);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [FixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Debugger.LoadDebugInfoFromExe(ExePath);
    Assert.IsNotNull(Debugger.Td32Reader, 'The fixture is expected to carry TD32 information');
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      WaitForOutput(OutputWriter, 6); // stopped notification + sampling request

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "LIbOuter"}}}');
      Server.RunOnce;
      Assert.AreEqual(7, OutputWriter.GetCount, 'evaluate response missing');
      Text := OutputWriter.GetLine(6);
      Assert.IsTrue(Text.Contains(IntToStr(Seed + 21)), 'evaluate LIbOuter must still read the variable, got: ' + Text);
      Assert.IsTrue(Text.Contains('Note: ') and Text.Contains('is an inline variable') and
        Text.Contains('behind the end of its block'),
        'evaluate LIbOuter behind its block must say that it is out of scope, got: ' + Text);

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "LIbInner"}}}');
      Server.RunOnce;
      Assert.AreEqual(8, OutputWriter.GetCount, 'second evaluate response missing');
      Text := OutputWriter.GetLine(7);
      Assert.IsTrue(Text.Contains(IntToStr(Int64(Seed) + 23 + Int64($100000000))),
        'evaluate LIbInner must read the variable of the third block, got: ' + Text);
      Assert.IsFalse(Text.Contains('Note: '), 'a variable in scope has no note, got: ' + Text);

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "ASeed"}}}');
      Server.RunOnce;
      Assert.AreEqual(9, OutputWriter.GetCount, 'third evaluate response missing');
      Text := OutputWriter.GetLine(8);
      Assert.IsTrue(Text.Contains(IntToStr(Seed)), 'evaluate ASeed, got: ' + Text);
      Assert.IsFalse(Text.Contains('Note: '), 'a parameter has no note, got: ' + Text);
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

const
  GenericFixtureFile   = 'DebugTarget.GenericInstances.pas';
  GenericMethodMarker  = '// GI-BP: method';
  // The routines of the generic method line, one per instance of TGiBox
  GenericMethodRoutines: array[0..3] of String = (
    'TGiBox<System.Byte>.GiCount', 'TGiBox<DebugTarget.GenericInstances.TGiPoint>.GiCount',
    'TGiBox<System.Int64>.GiCount', 'TGiBox<System.Word>.GiCount');

/// The line of the generic method in the fixture unit of DebugTarget.exe at AExePath.
function GenericMethodLine(const AExePath: String): Integer;
var
  Source: TStringList;
begin
  Result := 0;
  Source := TStringList.Create;
  try
    Source.LoadFromFile(ExpandFileName(ExtractFilePath(AExePath) + '..\' + GenericFixtureFile));
    for var I: Integer := 0 to Source.Count - 1 do
      if Source[I].TrimRight.EndsWith(GenericMethodMarker) then
        Result := I + 1;
  finally
    Source.Free;
  end;
  Assert.IsTrue(Result > 0, 'Marker not found in ' + GenericFixtureFile);
end;

/// How many routines of the generic method line AText names.
function CountGenericMethodRoutines(const AText: String): Integer;
begin
  Result := 0;
  for var Name: String in GenericMethodRoutines do
    if AText.Contains(Name) then
      Inc(Result);
end;

/// <summary>
///   A breakpoint on the line of a generic method takes one hardware slot
///   per routine the line has code in, one per instance. set_breakpoint says
///   how many routines the line has, and when the free slots do not reach,
///   how many of them are armed and which are not; list_breakpoints names
///   the routine of each address, and remove_breakpoint frees all of them.
///   Set while the process exists, every breakpoint has its address at once.
/// </summary>
procedure TMcpServerTests.TestMcpBreakpointOnGenericMethodLine;
var
  BpLine      : Integer;
  Debugger    : TDebugger;
  ExePath     : String;
  InputReader : TStringTextReader;
  Missing     : String;
  OutputWriter: TStringTextWriter;
  Server      : TMcpServer;
  Text        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  BpLine := GenericMethodLine(ExePath);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [GenericFixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "list_breakpoints", "arguments": {}}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "remove_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [GenericFixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [GenericFixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "list_breakpoints", "arguments": {}}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 8, "method": "tools/call", "params": {"name": "remove_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [GenericFixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 9, "method": "tools/call", "params": {"name": "list_breakpoints", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);
    // The process exists and stands at its first instruction
    Debugger.WaitForReady(5000);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init

      Server.RunOnce; // set_breakpoint on the method line, all four slots free
      Text := OutputWriter.GetLine(1);
      Assert.IsTrue(Text.Contains(Format('Breakpoint set at %s:%d in 4 routines', [GenericFixtureFile, BpLine])),
        'set_breakpoint must name the routines of the line, got: ' + Text);
      Assert.IsFalse(Text.Contains('armed'), 'All routines are armed, got: ' + Text);
      // Set while the process exists, each breakpoint has its address at once
      Debugger.BreakpointLock.Enter;
      try
        Assert.AreEqual(4, Integer(Debugger.Breakpoints.Count), 'One breakpoint per routine');
        for var I: Integer := 0 to Debugger.Breakpoints.Count - 1 do
          Assert.IsTrue(Debugger.Breakpoints[I].Address <> nil, 'Address of ' + Debugger.Breakpoints[I].RoutineName);
      finally
        Debugger.BreakpointLock.Leave;
      end;

      Server.RunOnce; // list_breakpoints
      Text := OutputWriter.GetLine(2);
      Assert.AreEqual(4, CountGenericMethodRoutines(Text), 'One entry per routine, got: ' + Text);

      Server.RunOnce; // remove_breakpoint
      Server.RunOnce; // set_breakpoint DebugTarget.dpr:15
      Assert.IsTrue(OutputWriter.GetLine(4).Contains('Breakpoint set at DebugTarget.dpr:15'), OutputWriter.GetLine(4));
      Assert.IsFalse(OutputWriter.GetLine(4).Contains('routines'), 'A line of one routine, got: ' + OutputWriter.GetLine(4));

      Server.RunOnce; // set_breakpoint on the method line, three slots free
      Text := OutputWriter.GetLine(5);
      Assert.IsTrue(Text.Contains('in 4 routines') and Text.Contains('Only 3 of them are armed'),
        'set_breakpoint must say how many routines are armed, got: ' + Text);

      Server.RunOnce; // list_breakpoints
      Assert.AreEqual(3, CountGenericMethodRoutines(OutputWriter.GetLine(6)), 'Three routines armed, got: ' + OutputWriter.GetLine(6));
      Missing := '';
      for var Name: String in GenericMethodRoutines do
        if not OutputWriter.GetLine(6).Contains(Name) then
          Missing := Name;
      Assert.IsTrue(Text.Contains('not armed: ') and
        Text.Substring(Text.IndexOf('not armed: ')).Contains(Missing),
        'set_breakpoint must name the routine that is not armed (' + Missing + '), got: ' + Text);

      Server.RunOnce; // remove_breakpoint
      Server.RunOnce; // list_breakpoints
      Text := OutputWriter.GetLine(8);
      Assert.AreEqual(0, CountGenericMethodRoutines(Text), 'remove_breakpoint frees every routine, got: ' + Text);
      Assert.IsTrue(Text.Contains('DebugTarget.dpr'), 'The other breakpoint stays, got: ' + Text);
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A line of a generic collection has code in thousands of routines, so
///   set_breakpoint names at most ten of those not armed and counts the
///   rest; a line of one routine is reported as before.
/// </summary>
procedure TMcpServerTests.TestMcpDescribeBreakpointNamesTenRoutines;
var
  Routines: TArray<TMapLineRoutine>;
  Text    : String;
begin
  SetLength(Routines, 15);
  for var I: Integer := 0 to High(Routines) do
  begin
    Routines[I].Name := Format('Unit.Routine%.2d', [I]);
    Routines[I].VA := $1000 + UInt64(I) * $10;
  end;
  Text := TMcpServer.DescribeBreakpoint('Unit.pas', 7, Routines, 3);
  Assert.IsTrue(Text.StartsWith('Breakpoint set at Unit.pas:7 in 15 routines'), Text);
  Assert.IsTrue(Text.Contains('Only 3 of them are armed'), Text);
  for var I: Integer := 0 to High(Routines) do
    Assert.AreEqual((I >= 3) and (I < 13), Text.Contains(Routines[I].Name), 'Named: ' + Routines[I].Name + ' in ' + Text);
  Assert.IsTrue(Text.EndsWith('Unit.Routine12 and 2 more'), Text);

  Assert.AreEqual('Breakpoint set at Unit.pas:7', TMcpServer.DescribeBreakpoint('Unit.pas', 7, Copy(Routines, 0, 1), 1));
  Assert.IsFalse(TMcpServer.DescribeBreakpoint('Unit.pas', 7, Routines, 15).Contains('armed'), 'All armed');
end;

/// <summary>
///   Pending breakpoints share the four slots when the session starts: a
///   line with more routines than slots must leave one slot for each
///   pending line after it. The method line comes first and gets three
///   routines, the line of DebugTarget.dpr the fourth slot.
/// </summary>
procedure TMcpServerTests.TestMcpPendingBreakpointsShareSlots;
var
  BpLine      : Integer;
  ExePath     : String;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  Server      : TMcpServer;
  Text        : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  BpLine := GenericMethodLine(ExePath);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "%s", "line": %d}}}',
      [GenericFixtureFile, BpLine]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "%s"}}}', [StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll])]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "list_breakpoints", "arguments": {}}}');

  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  Server.ProjectBuilder := TStubProjectBuilder.Create(ExePath);
  try
    Server.RunOnce; // init
    Server.RunOnce; // set_breakpoint on the method line (pending)
    Assert.IsTrue(OutputWriter.GetLine(1).Contains('pending'), OutputWriter.GetLine(1));
    Server.RunOnce; // set_breakpoint DebugTarget.dpr:15 (pending)
    Assert.IsTrue(OutputWriter.GetLine(2).Contains('pending'), OutputWriter.GetLine(2));
    Server.RunOnce; // start_debug_session
    Assert.IsTrue(OutputWriter.GetLine(3).Contains('Build started'), OutputWriter.GetLine(3));
    Server.RunOnce; // wait_until_paused: launch and transfer of the pending breakpoints
    Assert.IsTrue(OutputWriter.GetLine(4).Contains('Debug session started'), OutputWriter.GetLine(4));

    Server.RunOnce; // list_breakpoints
    Text := OutputWriter.GetLine(5);
    Assert.AreEqual(3, CountGenericMethodRoutines(Text), 'The method line gets three slots, got: ' + Text);
    Assert.IsTrue(Text.Contains('DebugTarget.dpr'), 'The line after it gets the fourth, got: ' + Text);
  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

procedure TMcpServerTests.TestMcpGetLocalsListedInTools;
var
  Debugger    : TDebugger;
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  LJSON       : TJSONObject;
  ResultObj   : TJSONObject;
  Tools       : TJSONArray;
  Found       : Boolean;
  I           : Integer;
begin
  // The tool must show up in tools/list with a non-empty description so
  // an AI agent discovers it via the standard MCP introspection flow.
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/list"}');

  Debugger := nil;
  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
  try
    Server.RunOnce; // init
    Server.RunOnce; // tools/list

    Assert.IsTrue(OutputWriter.GetCount >= 2, 'tools/list response missing');
    LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(1)) as TJSONObject;
    try
      ResultObj := LJSON.GetValue('result') as TJSONObject;
      Tools := ResultObj.GetValue('tools') as TJSONArray;
      Assert.IsNotNull(Tools);
      Found := False;
      for I := 0 to Tools.Count - 1 do
      begin
        var T := Tools.Items[I] as TJSONObject;
        if T.GetValue('name').Value = 'get_locals' then
        begin
          Found := True;
          Assert.IsTrue(T.GetValue('description').Value.Length > 50,
            'get_locals must have a non-trivial description');
          Assert.IsTrue(T.GetValue('description').Value.Contains('captured_in'),
            'get_locals must say how a captured variable is listed');
          Assert.IsTrue(T.GetValue('description').Value.Contains('"block"'),
            'get_locals must say what "block" of an inline variable means');
          Break;
        end;
      end;
      Assert.IsTrue(Found, 'get_locals tool not registered in tools/list');
    finally
      LJSON.Free;
    end;
  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

procedure TMcpServerTests.TestMcpBreakpointManagement;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "list_breakpoints", "arguments": {}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "remove_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "list_breakpoints", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp

      Server.RunOnce; // list_breakpoints (should have 1)
      Assert.IsTrue(OutputWriter.GetLine(2).Contains('DebugTarget.dpr') and OutputWriter.GetLine(2).Contains('15'), 'Breakpoint missing in list');

      Server.RunOnce; // remove_breakpoint
      Assert.IsTrue(OutputWriter.GetLine(3).Contains('removed'), 'Remove failed');

      Server.RunOnce; // list_breakpoints (should be empty)
      Assert.IsTrue(OutputWriter.GetLine(4).Contains('[]'), 'Breakpoint list should be empty: ' + OutputWriter.GetLine(4));

    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpPendingBreakpoints;
var
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "list_breakpoints", "arguments": {}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "%s"}}}', [StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll])]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  Server.ProjectBuilder := TStubProjectBuilder.Create(ExePath);
  try
    Server.RunOnce; // init
    Assert.AreEqual(1, OutputWriter.GetCount);

    // Set breakpoint before session (pending)
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(1).Contains('pending'), 'Should indicate pending: ' + OutputWriter.GetLine(1));

    // List should show pending BP
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(2).Contains('DebugTarget.dpr') and OutputWriter.GetLine(2).Contains('pending'), 'Should list pending BP');

    // Ignore exception
    Server.RunOnce;

    // Start debug session - kicks off the (stubbed) background build
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(4).Contains('Build started'), 'Build should start: ' + OutputWriter.GetLine(4));

    // wait_until_paused drives the build -> launch -> paused transition and
    // transfers the pending breakpoints to the live session.
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(5).Contains('Debug session started'), 'Session should start: ' + OutputWriter.GetLine(5));
    Assert.AreEqual(Ord(dsPaused), Ord(Server.State), 'State should be paused after the build');

    // Continue (async) - should hit the pending breakpoint
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(6).Contains('Execution resumed'), 'Continue should return immediately');

    // Wait for breakpoint notification
    WaitForOutput(OutputWriter, 9);
    Assert.IsTrue(OutputWriter.GetLine(7).Contains('notifications/stopped'), 'Expected breakpoint notification');
    Assert.IsTrue(OutputWriter.GetLine(7).Contains('breakpoint'), 'Expected breakpoint reason');

  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

procedure TMcpServerTests.TestMcpBreakpointLimit;
var
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
begin
  // Test without a session (pending BPs)
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "A.pas", "line": 1}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "B.pas", "line": 2}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "C.pas", "line": 3}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "D.pas", "line": 4}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "E.pas", "line": 5}}}');

  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  try
    Server.RunOnce; // init

    // Set 4 breakpoints (should succeed)
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(1).Contains('pending'), 'BP 1 should succeed');
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(2).Contains('pending'), 'BP 2 should succeed');
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(3).Contains('pending'), 'BP 3 should succeed');
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(4).Contains('pending'), 'BP 4 should succeed');

    // 5th breakpoint should fail
    Server.RunOnce;
    Assert.IsTrue(OutputWriter.GetLine(5).Contains('Maximum of 4'), '5th BP should fail with limit error: ' + OutputWriter.GetLine(5));

  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

procedure TMcpServerTests.TestMcpGetState;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // Test get_state in no_session state
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');

  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  try
    Server.RunOnce; // init
    Server.RunOnce; // get_state
    Assert.IsTrue(OutputWriter.GetLine(1).Contains('no_session'), 'Should be no_session: ' + OutputWriter.GetLine(1));
  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;

  // Test get_state in paused state
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)

      // Wait for breakpoint notification
      WaitForOutput(OutputWriter, 6);

      // get_state should show paused with location
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');
      Server.RunOnce;
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('paused'), 'Should be paused: ' + OutputWriter.GetLine(6));
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('DebugTarget'), 'Should contain unit name');

    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpBreakpointUnresolvable;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // Test 1: set_breakpoint on invalid unit during active session -> immediate error
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "NonExistent.pas", "line": 1}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);
    Debugger.WaitForReady(5000);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_breakpoint on invalid unit
      Assert.IsTrue(OutputWriter.GetLine(1).Contains('Could not resolve address'),
        'Should report unresolvable address: ' + OutputWriter.GetLine(1));
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;

  // Test 2: set_breakpoint without extension should auto-append .pas
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget", "line": 15}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);
    Debugger.WaitForReady(5000);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_breakpoint without .pas extension
      Assert.IsTrue(OutputWriter.GetLine(1).Contains('Breakpoint set'),
        'BP without extension should succeed: ' + OutputWriter.GetLine(1));
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;

  // Test 3: pending BP on invalid unit -> warning on session start
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "NonExistent.pas", "line": 1}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "' + StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll]) + '"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}');

  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  Server.ProjectBuilder := TStubProjectBuilder.Create(ExePath);
  try
    Server.RunOnce; // init
    Server.RunOnce; // set_breakpoint (pending)
    Assert.IsTrue(OutputWriter.GetLine(1).Contains('pending'), 'Should be pending: ' + OutputWriter.GetLine(1));

    Server.RunOnce; // start_debug_session (background build)
    Assert.IsTrue(OutputWriter.GetLine(2).Contains('Build started'), 'Build should start: ' + OutputWriter.GetLine(2));

    Server.RunOnce; // wait_until_paused -> launch; warning surfaces here
    Assert.IsTrue(OutputWriter.GetLine(3).Contains('Debug session started'), 'Session should start: ' + OutputWriter.GetLine(3));
    Assert.IsTrue(OutputWriter.GetLine(3).Contains('WARNING'),
      'Should warn about unresolvable BP: ' + OutputWriter.GetLine(3));
    Assert.IsTrue(OutputWriter.GetLine(3).Contains('NonExistent.pas'),
      'Warning should mention the unit name: ' + OutputWriter.GetLine(3));
  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

procedure TMcpServerTests.TestMcpStopDebugSession;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_breakpoint
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)
      WaitForOutput(OutputWriter, 6); // wait for breakpoint notification

      // Now paused - stop the session (detach)
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "stop_debug_session", "arguments": {}}}');
      Server.RunOnce;
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('continues running'),
        'Should confirm process continues: ' + OutputWriter.GetLine(6));
      Assert.AreEqual(Ord(dsNoSession), Ord(Server.State), 'State should be no_session');

      // Verify get_state returns no_session
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');
      Server.RunOnce;
      Assert.IsTrue(OutputWriter.GetLine(7).Contains('no_session'),
        'get_state should return no_session: ' + OutputWriter.GetLine(7));
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpTerminateDebugSession;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_breakpoint
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (async)
      WaitForOutput(OutputWriter, 6); // wait for breakpoint notification

      // Now paused - terminate the session
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "terminate_debug_session", "arguments": {}}}');
      Server.RunOnce;
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('killed'),
        'Should confirm process was killed: ' + OutputWriter.GetLine(6));
      Assert.AreEqual(Ord(dsNoSession), Ord(Server.State), 'State should be no_session');

      // Verify inspection tools are rejected
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "get_stack_trace", "arguments": {}}}');
      Server.RunOnce;
      Assert.IsTrue(OutputWriter.GetLine(7).Contains('Invalid state'),
        'Inspection should fail in no_session: ' + OutputWriter.GetLine(7));
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpStartSessionWithoutMapFile;
var
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  
  // Create a temporary copy of the executable WITHOUT the map file, using a unique name
  var TempPath := ChangeFileExt(ExePath, Format('.NoMap.%d.exe', [GetTickCount]));
  TFile.Copy(ExePath, TempPath, True);
  try
    InputReader := TStringTextReader.Create(
      '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "' + StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll]) + '"}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "terminate_debug_session", "arguments": {}}}');

    OutputWriter := TStringTextWriter.Create;
    // Do NOT pass a debugger instance here; the stub builder hands back the
    // map-less temp copy and HandleStartDebugSession creates its own debugger.
    Server := TMcpServer.Create(nil, InputReader, OutputWriter);
    Server.ProjectBuilder := TStubProjectBuilder.Create(TempPath);
    try
      Server.RunOnce; // init

      Server.RunOnce; // start_debug_session (background build)
      Assert.IsTrue(OutputWriter.GetLine(1).Contains('Build started'),
        'Build should start: ' + OutputWriter.GetLine(1));

      Server.RunOnce; // wait_until_paused -> launch; missing-map warning surfaces here
      Assert.IsTrue(OutputWriter.GetLine(2).Contains('No .map file found'),
        'Warning about missing map file should be present: ' + OutputWriter.GetLine(2));
      Assert.IsTrue(OutputWriter.GetLine(2).Contains('/p:DCC_MapFile=3'),
        'Instruction on how to create the map file should be present: ' + OutputWriter.GetLine(2));

      // Ensure the session was actually started despite the missing map
      Assert.AreEqual(Ord(dsPaused), Ord(Server.State), 'State should be paused after starting');

      Server.RunOnce; // terminate_debug_session
      Assert.IsTrue(OutputWriter.GetLine(3).Contains('killed'),
        'Process should be terminated properly: ' + OutputWriter.GetLine(3));
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    // Cleanup temporary file
    if FileExists(TempPath) then
    begin
      // Give the OS a moment to release the file lock from the terminated process
      Sleep(100);
      try
        TFile.Delete(TempPath);
      except
        // ignore errors
      end;
    end;
  end;
end;

procedure TMcpServerTests.TestMcpGetOutputReturnsCapturedLines;
var
  Debugger    : TDebugger;
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  MapFile     : String;
  Line        : String;
  LJSON       : TJSONObject;
  ResultObj   : TJSONObject;
  ContentArr  : TJSONArray;
  Inner       : TJSONObject;
  LinesArr    : TJSONArray;
  HasLocals   : Boolean;
  HasOds      : Boolean;
  I           : Integer;
  Src         : String;
  Txt         : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // Break at the LocalsProcedure Writeln (line 38). Both the prior
  // stderr-tag-line / ods-tag-line and the Target/Deep stdout lines
  // have been emitted by then, so the buffer is well-populated.
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 45}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp 38
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue

      WaitForOutput(OutputWriter, 6);

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_output", "arguments": {}}}');
      Server.RunOnce;

      Line := OutputWriter.GetLine(6);
      LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
      try
        ResultObj := LJSON.GetValue('result') as TJSONObject;
        ContentArr := ResultObj.GetValue('content') as TJSONArray;
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          LinesArr := Inner.GetValue('lines') as TJSONArray;
          Assert.IsNotNull(LinesArr);
          Assert.IsTrue(LinesArr.Count > 0,
            'get_output must return at least one line at this point');

          HasLocals := False;
          HasOds := False;
          for I := 0 to LinesArr.Count - 1 do
          begin
            Src := (LinesArr.Items[I] as TJSONObject).GetValue('source').Value;
            Txt := (LinesArr.Items[I] as TJSONObject).GetValue('text').Value;
            if (Src = 'stdout') and (Txt.Contains('Target') or Txt.Contains('Deep')) then HasLocals := True;
            if (Src = 'ods') and (Txt.Contains('ods-tag-line')) then HasOds := True;
          end;
          Assert.IsTrue(HasLocals, 'Expected a stdout line from Target/Deep');
          Assert.IsTrue(HasOds, 'Expected the ods-tag-line ODS entry');
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpGetOutputSourceFilter;
var
  Debugger    : TDebugger;
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  MapFile     : String;
  Line        : String;
  LJSON       : TJSONObject;
  ResultObj   : TJSONObject;
  ContentArr  : TJSONArray;
  Inner       : TJSONObject;
  LinesArr    : TJSONArray;
  I           : Integer;
  Src         : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 45}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp 38
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue

      WaitForOutput(OutputWriter, 6);

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_output", "arguments": {"source_filter": ["ods"]}}}');
      Server.RunOnce;

      Line := OutputWriter.GetLine(6);
      LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
      try
        ResultObj := LJSON.GetValue('result') as TJSONObject;
        ContentArr := ResultObj.GetValue('content') as TJSONArray;
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          LinesArr := Inner.GetValue('lines') as TJSONArray;
          Assert.IsNotNull(LinesArr);
          Assert.IsTrue(LinesArr.Count > 0,
            'get_output must return at least one line at this point');

          for I := 0 to LinesArr.Count - 1 do
          begin
            Src := (LinesArr.Items[I] as TJSONObject).GetValue('source').Value;
            Assert.AreEqual('ods', Src, 'Expected only ods lines due to source_filter');
          end;
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpGetOutputSourceFilterAndTail;
var
  Debugger    : TDebugger;
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  MapFile     : String;
  Line        : String;
  LJSON       : TJSONObject;
  ResultObj   : TJSONObject;
  ContentArr  : TJSONArray;
  Inner       : TJSONObject;
  LinesArr    : TJSONArray;
  I           : Integer;
  Src         : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 45}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp 38
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue

      WaitForOutput(OutputWriter, 6);

      // Filter by stdout and take only the last 1 item.
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_output", "arguments": {"source_filter": ["stdout"], "tail": 1}}}');
      Server.RunOnce;

      Line := OutputWriter.GetLine(6);
      LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
      try
        ResultObj := LJSON.GetValue('result') as TJSONObject;
        ContentArr := ResultObj.GetValue('content') as TJSONArray;
        Inner := TJSONObject.ParseJSONValue(
          (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
        try
          LinesArr := Inner.GetValue('lines') as TJSONArray;
          Assert.IsNotNull(LinesArr);
          Assert.AreEqual(1, LinesArr.Count, 'get_output must return exactly 1 line due to tail=1');

          Src := (LinesArr.Items[0] as TJSONObject).GetValue('source').Value;
          Assert.AreEqual('stdout', Src, 'Expected only stdout line due to source_filter');
        finally
          Inner.Free;
        end;
      finally
        LJSON.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Two consecutive breakpoints with output produced between them.
///   The first pause's <c>recent_output</c> must contain the lines
///   emitted before reaching the first BP. After continue, the second
///   pause's <c>recent_output</c> must contain ONLY the lines produced
///   between the two pauses, NOT a re-delivery of the earlier lines.
/// </summary>
procedure TMcpServerTests.TestMcpRecentOutputIsDeltaSinceLastResume;
var
  Debugger     : TDebugger;
  Server       : TMcpServer;
  InputReader  : TStringTextReader;
  OutputWriter : TStringTextWriter;
  ExePath      : String;
  MapFile      : String;

  function ParseStateRecentOutput(const ALine: String): TJSONArray;
  var
    LJSON, ResultObj, Inner: TJSONObject;
    ContentArr: TJSONArray;
  begin
    LJSON := TJSONObject.ParseJSONValue(ALine) as TJSONObject;
    try
      ResultObj := LJSON.GetValue('result') as TJSONObject;
      ContentArr := ResultObj.GetValue('content') as TJSONArray;
      Inner := TJSONObject.ParseJSONValue(
        (ContentArr.Items[0] as TJSONObject).GetValue('text').Value) as TJSONObject;
      try
        // Clone the array out so the caller can use it after we free Inner.
        var Found := Inner.GetValue('recent_output');
        if Found = nil then
          Result := nil
        else
          Result := TJSONObject.ParseJSONValue(Found.ToJSON) as TJSONArray;
      finally
        Inner.Free;
      end;
    finally
      LJSON.Free;
    end;
  end;

  function HasTextInArray(AArr: TJSONArray; const ASubstr: String): Boolean;
  var
    I: Integer;
  begin
    Result := False;
    if AArr = nil then Exit;
    for I := 0 to AArr.Count - 1 do
      if (AArr.Items[I] as TJSONObject).GetValue('text').Value.Contains(ASubstr) then
        Exit(True);
  end;

var
  Recent1: TJSONArray;
  Recent2: TJSONArray;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // Two breakpoints: line 17 (Writeln('Target') in TargetProcedure)
  // and line 38 (Writeln('Locals ...') in LocalsProcedure). Between
  // them the program executes the inner Writeln('Target') and
  // Writeln('Deep') calls.
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 19}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 45}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp 17
      Server.RunOnce; // set_bp 38
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue (resume from initial pause)

      // Wait for first BP (line 17). 7 entries: 5 responses + stopped notification + sampling.
      WaitForOutput(OutputWriter, 7);

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');
      Server.RunOnce;

      Recent1 := ParseStateRecentOutput(OutputWriter.GetLine(7));
      try
        Assert.IsNotNull(Recent1, 'First pause must include recent_output');
        Assert.IsTrue(HasTextInArray(Recent1, 'stderr-tag-line'),
          'First pause must contain the stderr-tag-line emitted before BP1');
        Assert.IsTrue(HasTextInArray(Recent1, 'ods-tag-line'),
          'First pause must contain the ods-tag-line emitted before BP1');
      finally
        if Recent1 <> nil then Recent1.Free;
      end;

      // Continue to second BP. State after: stopped at line 38.
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');
      Server.RunOnce;
      WaitForOutput(OutputWriter, 11); // +continue-resp +stopped +sampling +get_state-resp later

      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 8, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');
      Server.RunOnce;

      // Find the latest get_state response line (last line of output).
      Recent2 := ParseStateRecentOutput(OutputWriter.GetLine(OutputWriter.GetCount - 1));
      try
        Assert.IsNotNull(Recent2,
          'Second pause must include recent_output (Target/Deep stdout lines)');
        Assert.IsTrue(HasTextInArray(Recent2, 'Target'),
          'Second pause should include the Writeln("Target") line');
        Assert.IsTrue(HasTextInArray(Recent2, 'Deep'),
          'Second pause should include the Writeln("Deep") line');
        // Critical delta property: the earlier lines must NOT reappear.
        Assert.IsFalse(HasTextInArray(Recent2, 'stderr-tag-line'),
          'stderr-tag-line was already delivered at the first pause and must not re-appear');
        Assert.IsFalse(HasTextInArray(Recent2, 'ods-tag-line'),
          'ods-tag-line was already delivered at the first pause and must not re-appear');
      finally
        if Recent2 <> nil then Recent2.Free;
      end;
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Covers the type matrix beyond the int/string/object trio that the
///   original evaluate tool already exercised: int64, ansistring,
///   widestring, shortstring (globals only), plus the empty-string and
///   nil-object edge cases. All seven evaluations happen in one paused
///   session at line 15 (DeepProcedure Writeln) so that the per-test
///   CreateProcess overhead is paid once.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateExtendedTypes;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;

  procedure ExpectContains(const ALine, ASubstr, ACtx: String);
  begin
    Assert.IsTrue(ALine.Contains(ASubstr),
      Format('%s: expected "%s", got: %s', [ACtx, ASubstr, ALine]));
  end;

begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // $1122334455667788 = 1234605616436508552 in decimal. The int64
    // formatter appends the raw 16-hex-digit pattern (full 8-byte read).
    Line := Fixture.Eval('DebugTarget.GGlobalInt64', 'int64');
    ExpectContains(Line, '1234605616436508552 (0x1122334455667788)', 'int64');

    Line := Fixture.Eval('DebugTarget.GGlobalAnsi', 'ansistring');
    ExpectContains(Line, 'Hello Ansi', 'ansistring');

    Line := Fixture.Eval('DebugTarget.GGlobalWide', 'widestring');
    ExpectContains(Line, 'Hello Wide', 'widestring');

    Line := Fixture.Eval('DebugTarget.GGlobalShort', 'shortstring');
    ExpectContains(Line, 'Hello Short', 'shortstring');

    // Empty UnicodeString: the value part of the response is empty,
    // but the variable-name and type prefix must still be present.
    Line := Fixture.Eval('DebugTarget.GGlobalEmptyString', 'string');
    ExpectContains(Line, 'GGlobalEmptyString', 'empty string variable name');
    ExpectContains(Line, '(string)', 'empty string type tag');

    Line := Fixture.Eval('DebugTarget.GGlobalNilObject', 'object');
    ExpectContains(Line, 'nil', 'nil object');
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Local-variable ShortString case: <c>GetLocals</c> only delivers
///   8 raw bytes per slot, which would truncate any ShortString
///   longer than 7 chars. <c>EvaluateVariable</c> resolves the
///   runtime address via <c>GetLocalAddress</c> (with the Win64
///   frame-base correction) and reads the full 256-byte inline
///   buffer. Breakpoint at line 45 (Writeln in LocalsProcedure)
///   guarantees <c>LocalShort</c> has been assigned before we
///   inspect it.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateLocalShortString;
var
  Fixture : TMcpEvalFixture;
  ExePath : String;
  RespLine: String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 45);
  try
    RespLine := Fixture.Eval('LocalShort', 'shortstring');
    Assert.IsTrue(RespLine.Contains('Hello Local Short'),
      'LocalShort must evaluate to its full inline value "Hello Local Short" (>7 chars, exercises the 256-byte read path), got: ' + RespLine);
    Assert.IsTrue(RespLine.Contains('LocalShort'),
      'Response should include the variable name: ' + RespLine);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.47 follow-up: the `guid` formatter. GuidLocalProbe has a TGUID
///   stack local initialised to {4F9A2C10-1111-2222-3333-444455556666}.
///   A whole-name `evaluate GuidLocal type=guid` reads the full 16 bytes
///   at the resolved frame address (the uniform 8-byte RawBytes slot is
///   too short) and formats the canonical brace form. This is the
///   companion to the §6.47 fix: bare `evaluate GuidLocal` declines with
///   a hint (the .rsm can't type a TGUID local), but an explicit
///   type=guid recovers the value.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateGuidLocalWithGuidType;
var
  Fixture : TMcpEvalFixture;
  ExePath : String;
  RespLine: String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 1095);
  try
    RespLine := Fixture.Eval('GuidLocal', 'guid');
    Assert.IsTrue(
      RespLine.ToUpper.Contains('{4F9A2C10-1111-2222-3333-444455556666}'),
      'GuidLocal type=guid must format the canonical brace GUID ' +
      '{4F9A2C10-1111-2222-3333-444455556666}, got: ' + RespLine);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.47 auto-detect via TD32. A bare `evaluate GuidLocal` (no type=)
///   must auto-type to 'guid' through the §6.46 TD32 reader: the RSM
///   compact stack-local id can't recover the TGUID type (§6.36
///   truncation), but the .tds carries the full type, so the whole-name
///   local path consults TD32 and selects the 'guid' formatter. Requires
///   the DebugTarget .tds sidecar (dcc32 -VT); skipped when absent.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateGuidLocalAutoDetectedViaTd32;
var
  Fixture : TMcpEvalFixture;
  ExePath : String;
  RespLine: String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  if not TFile.Exists(ChangeFileExt(ExePath, '.tds')) then
    Assert.Pass('DebugTarget.tds (TD32) absent -- auto-detect needs it; skipped');

  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 1095);
  try
    // No explicit type -- the server must auto-detect 'guid' via TD32.
    RespLine := Fixture.Eval('GuidLocal', '');
    Assert.IsTrue(
      RespLine.ToUpper.Contains('{4F9A2C10-1111-2222-3333-444455556666}'),
      'Bare evaluate GuidLocal must auto-type to the canonical GUID via ' +
      'TD32, got: ' + RespLine);
    Assert.IsTrue(RespLine.Contains('guid'),
      'Auto-detected type label should be guid: ' + RespLine);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   The MCP handler must surface a clear failure when (a) the
///   variable name resolves to neither a local nor a global, and
///   (b) the type argument is not in the supported list. Both are
///   the realistic "AI agent typed something wrong" cases that
///   should yield an error the agent can act on, not a silent
///   default.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateRejectsInvalidNameAndType;
var
  Debugger    : TDebugger;
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  MapFile     : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // ignore_exc
      Server.RunOnce; // continue
      WaitForOutput(OutputWriter, 6);

      // Unknown variable name (neither local nor global).
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "ThisVariableDoesNotExist__xyz", "type": "int"}}}');
      Server.RunOnce;
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('Failed to evaluate variable'),
        'Unknown name must produce a Failed-to-evaluate error: ' + OutputWriter.GetLine(6));
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('isError'),
        'Unknown-name response must be flagged as an error: ' + OutputWriter.GetLine(6));
      // The unknown-name failure must point at the recovery tool.
      Assert.IsTrue(OutputWriter.GetLine(6).Contains('get_locals'),
        'Unknown-name error must name the get_locals recovery step: ' + OutputWriter.GetLine(6));

      // Known variable, but unsupported type literal. The handler must
      // also fail rather than fall through to a default decoding.
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "evaluate", "arguments": {"name": "DebugTarget.GGlobalInt", "type": "no_such_type_xyz"}}}');
      Server.RunOnce;
      Assert.IsTrue(OutputWriter.GetLine(7).Contains('Failed to evaluate variable'),
        'Unsupported type must produce a Failed-to-evaluate error: ' + OutputWriter.GetLine(7));
      Assert.IsTrue(OutputWriter.GetLine(7).Contains('isError'),
        'Unsupported-type response must be flagged as an error: ' + OutputWriter.GetLine(7));
      // The unsupported-type failure must list the allowed type literals.
      Assert.IsTrue(OutputWriter.GetLine(7).Contains('Allowed:'),
        'Unsupported-type error must list the allowed types: ' + OutputWriter.GetLine(7));
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Single-level field navigation:
///   <c>evaluate("GGlobalOuter.FOuterInt", "int")</c> must dereference
///   the <c>GGlobalOuter</c> pointer, look up <c>FOuterInt</c>'s
///   offset from TD32 class info, and return the integer at that
///   runtime address. Same flow for <c>FOuterStr</c> (string field
///   on first level).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateOneLevelFieldNavigation;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FOuterInt = $11111111 = 286331153
    Line := Fixture.Eval('GGlobalOuter.FOuterInt', 'int');
    Assert.IsTrue(Line.Contains('286331153'),
      'GGlobalOuter.FOuterInt must equal 286331153 ($11111111), got: ' + Line);

    // FOuterStr = 'Hello Outer'
    Line := Fixture.Eval('GGlobalOuter.FOuterStr', 'string');
    Assert.IsTrue(Line.Contains('Hello Outer'),
      'GGlobalOuter.FOuterStr must equal "Hello Outer", got: ' + Line);

    // FOuterInner navigated as object: must return its class name
    Line := Fixture.Eval('GGlobalOuter.FOuterInner', 'object');
    Assert.IsTrue(Line.Contains('TInner'),
      'GGlobalOuter.FOuterInner must report TInner runtime class, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Two-level navigation:
///   <c>evaluate("GGlobalOuter.FOuterInner.FInnerInt", "int")</c>
///   must follow the field chain twice. The walker has to:
///   <list type="number">
///     <item>Resolve <c>GGlobalOuter</c> to its global address.</item>
///     <item>Read pointer there → instance of <c>TOuter</c>.</item>
///     <item>Determine runtime class via VMT, look up
///       <c>FOuterInner</c> offset.</item>
///     <item>Read pointer at that field → instance of <c>TInner</c>.</item>
///     <item>Determine <c>TInner</c>'s runtime class, look up
///       <c>FInnerInt</c> offset.</item>
///     <item>Read 4-byte int at that final address.</item>
///   </list>
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateTwoLevelFieldNavigation;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FInnerInt = $22222222 = 572662306
    Line := Fixture.Eval('GGlobalOuter.FOuterInner.FInnerInt', 'int');
    Assert.IsTrue(Line.Contains('572662306'),
      'GGlobalOuter.FOuterInner.FInnerInt must equal 572662306 ($22222222), got: ' + Line);

    // FInnerStr = 'Hello Inner'
    Line := Fixture.Eval('GGlobalOuter.FOuterInner.FInnerStr', 'string');
    Assert.IsTrue(Line.Contains('Hello Inner'),
      'GGlobalOuter.FOuterInner.FInnerStr must equal "Hello Inner", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   When a field in the chain is nil, the walker must surface
///   <c>"nil"</c> as the value (for the final segment) rather than
///   dereferencing a null pointer or returning random garbage. Uses
///   <c>GGlobalNilObject</c> as the trivial nil case (a global
///   <c>TObject</c> set to nil).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateFieldNavigationOnNilMidChain;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // GGlobalNilObject is nil. Asking for it as object directly (no
    // navigation needed) must say "nil".
    Line := Fixture.Eval('DebugTarget.GGlobalNilObject', 'object');
    Assert.IsTrue(Line.Contains('nil'),
      'GGlobalNilObject must evaluate to nil, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   When a navigated field name doesn't exist on the resolved class,
///   the handler must surface <c>"Failed to evaluate variable"</c>
///   so the AI agent can detect typos rather than reading random
///   nearby memory.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateFieldNavigationUnknownField;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FNoSuch is not declared on TOuter; the walker should fail.
    Line := Fixture.Eval('GGlobalOuter.FNoSuchField', 'int');
    Assert.IsTrue(Line.Contains('Failed to evaluate variable'),
      'Unknown field must produce a Failed-to-evaluate error: ' + Line);
    Assert.IsTrue(Line.Contains('isError'),
      'Unknown-field response must be flagged as an error: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Record-typed fields embedded in a class are walked WITHOUT
///   dereferencing the record's slot (the record sits inline within
///   the holding class). This test covers the basic
///   class → record hop:
///   <c>GGlobalWithRec.FOrigin.FX</c> / <c>.FY</c> where
///   <c>FOrigin</c> is a <c>TPoint2D</c> record.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateRecordFieldNavigation;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FOrigin.FX = $11111111 = 286331153
    Line := Fixture.Eval('GGlobalWithRec.FOrigin.FX', 'int');
    Assert.IsTrue(Line.Contains('286331153'),
      'GGlobalWithRec.FOrigin.FX must equal 286331153 ($11111111), got: ' + Line);

    // FOrigin.FY = $22222222 = 572662306. The +4 offset within the
    // record proves the navigator advanced inline rather than
    // dereferencing the record slot as a pointer.
    Line := Fixture.Eval('GGlobalWithRec.FOrigin.FY', 'int');
    Assert.IsTrue(Line.Contains('572662306'),
      'GGlobalWithRec.FOrigin.FY must equal 572662306 ($22222222), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Records nested within records: <c>TRect2D</c> contains two
///   <c>TPoint2D</c> fields, each holding two integers. Walking
///   <c>GGlobalWithRec.FBounds.FTopLeft.FX</c> must take three hops
///   total: one class → record (<c>FBounds</c>), one
///   record → record (<c>FTopLeft</c> inside <c>FBounds</c>), and
///   one record → primitive (<c>FX</c> inside <c>FTopLeft</c>). Two
///   of the four sub-fields are checked to verify offsets at both
///   top-left and bottom-right of the rect.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateNestedRecordFieldNavigation;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FBounds.FTopLeft.FX = $33333333 = 858993459
    Line := Fixture.Eval('GGlobalWithRec.FBounds.FTopLeft.FX', 'int');
    Assert.IsTrue(Line.Contains('858993459'),
      'GGlobalWithRec.FBounds.FTopLeft.FX must equal 858993459 ($33333333), got: ' + Line);

    // FBounds.FTopLeft.FY = $44444444 = 1145324612
    Line := Fixture.Eval('GGlobalWithRec.FBounds.FTopLeft.FY', 'int');
    Assert.IsTrue(Line.Contains('1145324612'),
      'GGlobalWithRec.FBounds.FTopLeft.FY must equal 1145324612 ($44444444), got: ' + Line);

    // FBounds.FBottomRight.FX = $55555555 = 1431655765. Validates the
    // record-to-record offset: FBottomRight starts 8 bytes into FBounds.
    Line := Fixture.Eval('GGlobalWithRec.FBounds.FBottomRight.FX', 'int');
    Assert.IsTrue(Line.Contains('1431655765'),
      'GGlobalWithRec.FBounds.FBottomRight.FX must equal 1431655765 ($55555555), got: ' + Line);

    // FBounds.FBottomRight.FY = $66666666 = 1717986918
    Line := Fixture.Eval('GGlobalWithRec.FBounds.FBottomRight.FY', 'int');
    Assert.IsTrue(Line.Contains('1717986918'),
      'GGlobalWithRec.FBounds.FBottomRight.FY must equal 1717986918 ($66666666), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   A record may itself hold a class-typed field: <c>TPair</c>
///   contains <c>FObj</c> of type <c>TInner</c>. Navigation through
///   <c>GGlobalWithRec.FPair.FObj.FInnerInt</c> must transition from
///   the record hop (no deref) BACK to the class hop (deref + VMT
///   walk) at <c>FObj</c>. Also verifies a string field of the
///   record (<c>FLabel</c>) for an inline-string read.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateRecordToClassTransition;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FPair.FObj.FInnerInt = $77777777 = 2004318071. This proves
    // record -> class transition works: the navigator must deref FObj
    // (a class slot inside a record) before looking up FInnerInt.
    Line := Fixture.Eval('GGlobalWithRec.FPair.FObj.FInnerInt', 'int');
    Assert.IsTrue(Line.Contains('2004318071'),
      'GGlobalWithRec.FPair.FObj.FInnerInt must equal 2004318071 ($77777777), got: ' + Line);

    // FPair.FObj.FInnerStr = 'Inner via Pair'
    Line := Fixture.Eval('GGlobalWithRec.FPair.FObj.FInnerStr', 'string');
    Assert.IsTrue(Line.Contains('Inner via Pair'),
      'GGlobalWithRec.FPair.FObj.FInnerStr must equal "Inner via Pair", got: ' + Line);

    // FPair.FLabel = 'PairLabel'. Pure record path (no class transition);
    // verifies that string fields work under the record-hop branch too.
    Line := Fixture.Eval('GGlobalWithRec.FPair.FLabel', 'string');
    Assert.IsTrue(Line.Contains('PairLabel'),
      'GGlobalWithRec.FPair.FLabel must equal "PairLabel", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Asking for a non-existent field on a record (as opposed to a
///   class) must produce the same Failed-to-evaluate error path.
///   Without this guard, a bad field name on a record could silently
///   advance by 0 and read the start of the record as the requested
///   type.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateRecordUnknownFieldFails;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FNoSuch is not declared on TPoint2D; the record-hop must fail.
    Line := Fixture.Eval('GGlobalWithRec.FOrigin.FNoSuchField', 'int');
    Assert.IsTrue(Line.Contains('Failed to evaluate variable'),
      'Unknown record field must produce a Failed-to-evaluate error: ' + Line);
    Assert.IsTrue(Line.Contains('isError'),
      'Unknown-record-field response must be flagged as an error: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   The first segment of a dotted path can be a global variable
///   whose declared type IS a record (no enclosing class). The walk
///   must treat that first hop as inline -- NOT dereference it like
///   an object pointer -- and look up the field directly via the
///   record's type registry.
/// </summary>
/// <remarks>
///   DebugTarget declares two such globals: <c>GGlobalMixed</c> of
///   type <c>TMixedRec</c> and <c>GGlobalP3D</c> of type
///   <c>TPoint3D</c>. Both are initialised with sentinel values the
///   test cross-references via the typed evaluate.
///
///   Pre-fix this test fails because the evaluate dotted-walk
///   unconditionally enters its class-hop branch on the first
///   segment, reading the record's first 4-8 bytes as if they were a
///   VMT pointer to an instance.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateGlobalRecordFieldNavigation;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // GGlobalMixed.FMixedInt = Integer($A1A1A1A1) sign-extends to
    // -1583242847.
    Line := Fixture.Eval('GGlobalMixed.FMixedInt', 'int');
    Assert.IsTrue(Line.Contains('-1583242847 (0xA1A1A1A1)'),
      'GGlobalMixed.FMixedInt must equal -1583242847 with raw hex ' +
      '0xA1A1A1A1 appended, got: ' + Line);

    // GGlobalMixed.FMixedStr is a string at offset 16 (after Int +
    // 4 padding + Int64). Reading as a Delphi string evaluates the
    // pointer at that slot and dereferences it -- a real string
    // pointer here proves the field offset arithmetic is correct.
    Line := Fixture.Eval('GGlobalMixed.FMixedStr', 'string');
    Assert.IsTrue(Line.Contains('Mixed-A3'),
      'GGlobalMixed.FMixedStr must equal "Mixed-A3", got: ' + Line);

    // GGlobalP3D.FY at offset 4 (TPoint3D = record FX, FY, FZ: Integer).
    // Value $B2B2B2B2 = -1296911694 signed.
    Line := Fixture.Eval('GGlobalP3D.FY', 'int');
    Assert.IsTrue(Line.Contains('-1296911694'),
      'GGlobalP3D.FY must equal -1296911694 ($B2B2B2B2), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Mirrors the "TRecHeader prefix" pattern observed in real-world
///   Delphi binaries (TFW). <c>TWithHeader</c>'s layout is:
///   <list type="bullet">
///     <item><c>WhdrHeader: TWhdrHeader</c> -- 8 bytes (Magic + Ver
///       at offset 0)</item>
///     <item><c>WhdrId: Integer</c> -- offset 8</item>
///     <item><c>WhdrShortStr: ShortString</c> -- offset 12,
///       length-prefixed inline</item>
///     <item><c>WhdrLongStr: string</c> -- immediately after the
///       ShortString</item>
///   </list>
///   A correct evaluator MUST compute the field offset of
///   <c>WhdrId</c> as 8, NOT 0 -- offset 0 would re-read
///   <c>WhdrMagic</c> (<c>$E1E1E1E1</c>) and silently "succeed" with
///   the wrong value.
/// </summary>
/// <remarks>
///   The bug class this test was written to catch on TFW
///   (<c>AppCaps.DbKindName</c> returned ok=False even though the
///   record was resolved correctly) is reproduced here without
///   needing the TFW binary, so the fix can be validated against a
///   checked-in fixture.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateHeaderPrefixedRecord;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // WhdrId at offset 8 = Integer($E3E3E3E3) = -471604253.
    // A scanner that puts WhdrId at offset 0 would return
    // $E1E1E1E1 = -505290017 (WhdrMagic). The two sentinels are
    // intentionally distinct so a wrong-offset bug surfaces.
    Line := Fixture.Eval('GGlobalWithHeader.WhdrId', 'int');
    Assert.IsTrue(Line.Contains('-471604253'),
      'GGlobalWithHeader.WhdrId must equal -471604253 ($E3E3E3E3), got: ' + Line);

    // Nested record-in-record: WhdrHeader.WhdrVer at offset 4
    // (within WhdrHeader at offset 0 of TWithHeader). $E2E2E2E2
    // as signed Int32 = -488447262. Wrong offsets here would
    // return WhdrMagic ($E1E1E1E1) or random garbage further in.
    // This case used to fail BEFORE the Format-A field-record
    // structural-anchor fix: WhdrHeader's TypeIdx wasn't being
    // linked back to TWhdrHeader (the F-prefix gate dropped
    // non-F-prefixed field-record entries), so the dotted-walk
    // couldn't transition from TWithHeader into TWhdrHeader.
    Line := Fixture.Eval('GGlobalWithHeader.WhdrHeader.WhdrVer', 'int');
    Assert.IsTrue(Line.Contains('-488447262'),
      'GGlobalWithHeader.WhdrHeader.WhdrVer must equal -488447262 ($E2E2E2E2), got: ' + Line);

    // ShortString past the header AND past WhdrId. Verifies the
    // offset arithmetic stays correct across non-uniform field
    // widths and that the inline-shortstring read at FieldAddr
    // sees the right buffer.
    Line := Fixture.Eval('GGlobalWithHeader.WhdrShortStr', 'shortstring');
    Assert.IsTrue(Line.Contains('whdr-short'),
      'GGlobalWithHeader.WhdrShortStr must equal "whdr-short", got: ' + Line);

    // Long string (Delphi default UnicodeString): the slot at
    // its computed offset must hold a real string pointer; a
    // wrong offset would read a garbage 4 bytes and dereferencing
    // them as a string heap-walk would fail.
    Line := Fixture.Eval('GGlobalWithHeader.WhdrLongStr', 'string');
    Assert.IsTrue(Line.Contains('Whdr-Long-E5'),
      'GGlobalWithHeader.WhdrLongStr must equal "Whdr-Long-E5", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Mirrors the "case Byte of" variant pattern from TFW's
///   <c>TKonsApl</c>. <c>TVarRec</c> layout is:
///   <list type="bullet">
///     <item><c>VrCommon: Integer</c> -- offset 0, size 4</item>
///     <item><c>case Byte of</c>
///       <list type="bullet">
///         <item>0: <c>(VrAsInt: Integer)</c> -- overlay at offset 4,
///           size 4</item>
///         <item>1: <c>(VrAsByteA..D: Byte)</c> -- overlay at offset
///           4, four bytes</item>
///       </list>
///     </item>
///   </list>
///   The RSM emits each variant case as a <c>$02</c>-prefixed field
///   record but with overlapping offsets (next-offset DWORD does NOT
///   advance between siblings of different variant branches). A
///   correct scanner must:
///   <list type="bullet">
///     <item>surface every named variant field with its own offset
///       (so dotted paths into either branch resolve correctly),
///       AND</item>
///     <item>leave <c>VrCommon</c> at offset 0 with <c>VrAsInt</c>
///       at offset 4 (NOT at some accumulated offset 8/12/16 if the
///       scanner naively treated all field records as sequential).</item>
///   </list>
/// </summary>
/// <remarks>
///   If the scanner mishandles the variant overlay, <c>VrAsInt</c>'s
///   read would land in the wrong memory and the assertion would
///   fail with random bytes instead of the <c>$F2F2F2F2</c>
///   sentinel.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateVariantRecord;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // VrCommon at offset 0 = Integer($F0F0F0F0) = -252645136.
    // This part is identical to a non-variant record and is the
    // baseline -- if it fails, the bug isn't variant-specific.
    Line := Fixture.Eval('GGlobalVarRec.VrCommon', 'int');
    Assert.IsTrue(Line.Contains('-252645136'),
      'GGlobalVarRec.VrCommon must equal -252645136 ($F0F0F0F0), got: ' + Line);

    // VrAsInt at offset 4 = Integer($F2F2F2F2) = -218959118.
    // This is the variant-overlay assertion: if the scanner did
    // NOT mark VrAsInt as overlaying VrCommon's tail, the field
    // table would put it past the variant union (offset 8 or
    // further) and the read would return zeros / garbage.
    Line := Fixture.Eval('GGlobalVarRec.VrAsInt', 'int');
    Assert.IsTrue(Line.Contains('-218959118'),
      'GGlobalVarRec.VrAsInt must equal -218959118 ($F2F2F2F2), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Sub-DWORD fields (Word, Byte) read via <c>type:"int"</c> must
///   be width-clamped to the field's declared size. Without the
///   clamp, the read pulls 4 bytes and visibly concatenates the
///   next field's bytes into the high part of the result -- the
///   bug that turned <c>MdtGlobal.Id</c> (Word = 1) into 65537 on
///   TFW because the adjacent <c>IdUmsatz</c> (= 1) leaked into
///   bits 16-31.
/// </summary>
/// <remarks>
///   <c>TNarrowInts</c> mirrors the TMdt prefix layout without
///   needing the TFW binary: two adjacent Words then two adjacent
///   Bytes, each with a distinct sentinel so a wrong-width read is
///   visibly different from a correct one. The field-size info
///   comes from the offset gap between consecutive members
///   (populated by <c>ScanFieldsForwardFromRecordName</c>) and is
///   propagated from the dotted-walk into
///   <c>EvaluateVariable</c>'s int formatter as
///   <c>FieldKnownSize</c>.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateNarrowIntFieldWidth;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // NiWord (Word at offset 0) = 1. Naive 4-byte read would
    // return 1 or ($1234 shl 16) = $12340001 = 305397761.
    // Width-clamped read returns 1.
    Line := Fixture.Eval('GGlobalNarrow.NiWord', 'int');
    Assert.IsTrue(Line.Contains(': 1 (0x0001)"'),
      'GGlobalNarrow.NiWord must equal 1 (width-clamped 2-byte read, ' +
      'hex 0x0001), got: ' + Line);
    Assert.IsFalse(Line.Contains('305397761'),
      'NiWord must NOT carry NiWord2''s bytes into the high part: ' + Line);

    // NiWord2 (Word at offset 2) = $1234 = 4660.
    Line := Fixture.Eval('GGlobalNarrow.NiWord2', 'int');
    Assert.IsTrue(Line.Contains('4660'),
      'GGlobalNarrow.NiWord2 must equal 4660 ($1234), got: ' + Line);

    // NiByte (Byte at offset 4) = $A5 = 165. Naive 4-byte read
    // would mix in NiByte2 ($5A) and NiInteger's low bytes.
    Line := Fixture.Eval('GGlobalNarrow.NiByte', 'int');
    Assert.IsTrue(Line.Contains('165'),
      'GGlobalNarrow.NiByte must equal 165 ($A5), got: ' + Line);

    // NiByte2 (Byte at offset 5) = $5A = 90.
    Line := Fixture.Eval('GGlobalNarrow.NiByte2', 'int');
    Assert.IsTrue(Line.Contains(': 90 (0x5A)"'),
      'GGlobalNarrow.NiByte2 must equal 90 ($5A) (width-clamped 1-byte ' +
      'read, hex 0x5A), got: ' + Line);

    // NiInteger (Integer at offset 6) = $DEADBEEF = -559038737.
    // Last member in the record -- its Size derivation from the
    // offset chain is undefined (no next member), so the clamp
    // must NOT shorten the read here. Acts as a regression guard
    // against accidentally clamping a last-member full-width
    // field down to 0 or a stale size.
    Line := Fixture.Eval('GGlobalNarrow.NiInteger', 'int');
    Assert.IsTrue(Line.Contains('-559038737'),
      'GGlobalNarrow.NiInteger must equal -559038737 ($DEADBEEF) -- ' +
      'last-member field must not be clamped, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Dotted-walk navigation through a register-passed class pointer.
///   Inside <c>TouchRegClassParam</c>, both parameters
///   (<c>AInner</c>, <c>AOther</c>) are class references that live in
///   CPU registers with NO stack slot (Delphi register call: EAX/EDX
///   on x86, RCX/RDX on x64). Today the dotted-walk routes through
///   <c>GetLocalAddress</c>, which ignores <c>lkRegister</c> and
///   returns a junk base-pointer offset -- the subsequent
///   <c>ReadTargetPointer</c> then dereferences a stack address and
///   reads garbage as an instance pointer. The fix must source the
///   instance pointer directly from the register file.
/// </summary>
/// <remarks>
///   <para>Self (an instance method's implicit first arg) and a
///   class-typed parameter share the same register-call mechanics, so
///   the underlying bug AND its fix are identical. We exercise it via
///   a plain procedure with two class parameters instead of a class
///   method, to keep the RSM reader's class-discovery heuristic on
///   the path the existing tests cover.</para>
///   <para>The whole-name <c>evaluate AInner</c> case (no dot) is
///   already covered by other tests; this fixture targets the dotted
///   case <c>AInner.FInnerInt</c>, which is the one that fails today.</para>
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateClassFieldThroughRegisterParam;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 231);
  try
    // AInner = GGlobalOuter.FOuterInner -- TInner with
    // FInnerInt = $22222222 = 572662306 and FInnerStr = 'Hello Inner'.
    // First register slot (EAX/RCX). Without the fix, the dotted-walk
    // dereferences a stack address and reads junk.
    Line := Fixture.Eval('AInner.FInnerInt', 'int');
    Assert.IsTrue(Line.Contains('572662306'),
      'AInner.FInnerInt must equal 572662306 ($22222222) -- register-passed ' +
      'class pointer must source instance from register, not BP slot, got: ' + Line);

    Line := Fixture.Eval('AInner.FInnerStr', 'string');
    Assert.IsTrue(Line.Contains('Hello Inner'),
      'AInner.FInnerStr must equal "Hello Inner", got: ' + Line);

    // AOther = GGlobalDerived -- TDerived inherits from TInner with
    // FInnerInt = $C1C1C1C1 = -1044266559 and FInnerStr = 'Inherited Inner'.
    // Second register slot (EDX/RDX). Proves the fix isn't first-slot
    // specific. Inherited-field lookup also rides this code path.
    Line := Fixture.Eval('AOther.FInnerInt', 'int');
    Assert.IsTrue(Line.Contains('-1044266559'),
      'AOther.FInnerInt must equal -1044266559 ($C1C1C1C1, inherited from TInner), got: ' + Line);

    Line := Fixture.Eval('AOther.FInnerStr', 'string');
    Assert.IsTrue(Line.Contains('Inherited Inner'),
      'AOther.FInnerStr must equal "Inherited Inner" (inherited), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Self-field navigation inside an instance method. Driving the
///   debugger to the first statement of <c>TDerived.TouchSelf</c>
///   gives us a receiver pointer that lives in the first register
///   slot (EAX on x86, RCX on x64) with NO stack slot, exactly like
///   <c>TFormMain.Create</c> in the user's real-world TFW scenario.
///   Covers both:
///   <list type="bullet">
///     <item>Own fields of the receiver (<c>Self.FDerivedExtra</c>,
///       <c>Self.FDerivedLabel</c>) -- requires TDerived to be in
///       the RSM class index.</item>
///     <item>Inherited fields (<c>Self.FInnerInt</c>,
///       <c>Self.FInnerStr</c>) -- requires the inheritance walk
///       in <c>FindClassMember</c> to traverse TDerived ->
///       TInner.</item>
///   </list>
///   This test exposes a class-discovery gap distinct from the
///   register-Self pointer-source fix: today, declaring a method on
///   a class shifts its RSM type-record shape enough to make the
///   reader's class-signature heuristic miss it, so even with the
///   pointer available the field lookup fails.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateSelfFieldInsideInstanceMethod;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 241);
  try
    // Whole-name Self resolves via the existing register-local read
    // path (Locals[].RawBytes already holds the EAX value). Acts as a
    // sanity check that the BP fired inside TouchSelf with Self live
    // in the first register slot.
    Line := Fixture.Eval('Self', 'object');
    Assert.IsTrue(Line.Contains('TDerived'),
      'Self must report TDerived runtime class, got: ' + Line);

    // Self.FDerivedExtra = $C2C2C2C2 = -1027423550 (own field).
    Line := Fixture.Eval('Self.FDerivedExtra', 'int');
    Assert.IsTrue(Line.Contains('-1027423550'),
      'Self.FDerivedExtra must equal -1027423550 ($C2C2C2C2), got: ' + Line);

    // Self.FDerivedLabel = 'Derived-C3' (own string field).
    Line := Fixture.Eval('Self.FDerivedLabel', 'string');
    Assert.IsTrue(Line.Contains('Derived-C3'),
      'Self.FDerivedLabel must equal "Derived-C3", got: ' + Line);

    // Self.FInnerInt = $C1C1C1C1 = -1044266559 (inherited from
    // TInner; proves the inheritance walk works through the
    // register-Self pointer-source path).
    Line := Fixture.Eval('Self.FInnerInt', 'int');
    Assert.IsTrue(Line.Contains('-1044266559'),
      'Self.FInnerInt must equal -1044266559 ($C1C1C1C1, inherited), got: ' + Line);

    // Self.FInnerStr = 'Inherited Inner' (inherited string field).
    Line := Fixture.Eval('Self.FInnerStr', 'string');
    Assert.IsTrue(Line.Contains('Inherited Inner'),
      'Self.FInnerStr must equal "Inherited Inner" (inherited), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Stale-register Self regression pin (the TFW <c>TFormAd</c>
///   scenario, reduced). At <c>TStaleSelfHost.Probe</c> line 654 the
///   breakpoint sits on a statement that does NOT reference <c>Self</c>,
///   so the inbound register (EAX on Win32) still holds the preceding
///   line's arithmetic result (<c>GGlobalInt * 3 + 7</c> = $336699D3),
///   NOT the receiver. Delphi spilled <c>Self</c> to its prologue home
///   slot (<c>[ebp-04]</c>), which is the only correct copy.
///
///   Before the fix, the locals reader returned the live register, so
///   <c>evaluate Self</c> reported the junk pointer $336699D3 and
///   <c>evaluate Self.FMarker</c> failed (dereferencing garbage). With
///   <c>Self</c> read from the home slot -- the one its record names; at
///   first it was found by a scan of the prologue -- both resolve:
///   <c>FMarker</c> = $5E1F5E1F = 1579114015.
///
///   Win32-only (<c>AUse64Bit = False</c>) like the sibling Self tests:
///   on Win64 the RSM proc-boundary table maps this PC to the preceding
///   procedure (a separate, documented gap), so <c>Self</c> never enters
///   the locals list and the spill-home path can't be exercised here.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateSelfFromSpillHomeAfterRegisterClobber;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 654);
  try
    // Self must resolve to the real receiver (a TStaleSelfHost instance),
    // not the stale register's $336699D3. Asserting the class name proves
    // the pointer is a live object whose VMT walks to TStaleSelfHost.
    Line := Fixture.Eval('Self', 'object');
    Assert.IsTrue(Line.Contains('TStaleSelfHost'),
      'Self must report TStaleSelfHost (spill home), not the stale ' +
      'register value, got: ' + Line);

    // Self.FMarker = $5E1F5E1F = 1579114015. Fails outright on the
    // pre-fix live-register path (junk base pointer).
    Line := Fixture.Eval('Self.FMarker', 'int');
    Assert.IsTrue(Line.Contains('1579114015'),
      'Self.FMarker must equal 1579114015 ($5E1F5E1F) via the spill ' +
      'home, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.35 GAP isolation pin: locals of a FRAMELESS (ESP-addressed,
///   no <c>mov ebp,esp</c>) procedure. <c>TFramelessHost.Probe</c> is
///   compiled <c>{$STACKFRAMES OFF}{$O+}</c> with six live <c>Int64</c>
///   locals so the optimiser elides the EBP frame and spills the locals
///   to <c>[esp+N]</c> -- the same shape Athens compiles DUnitX's
///   RTTI-invoked test methods to (observed live on Test.Lib's
///   <c>TestTVariantDbValue.Implicit</c>: an <c>Int64</c> local read
///   back as a stack-address-pattern garbage value).
///
///   In such a proc <c>EBP</c> is a pushed callee-saved scratch register
///   (here it holds <c>$5A</c> at the BP), NOT the frame pointer, so the
///   debugger's <c>Regs.Ebp + BpOffset</c> local read lands at a bogus
///   address. The reader's recorded offsets are correct ESP-relative
///   (<c>LBig</c>@0, <c>LB2</c>@8, ... <c>LB6</c>@40 -- verified against
///   the live <c>[esp+N]</c> layout); the defect is purely that the
///   consumer applies them to the wrong base register. Currently
///   <c>evaluate LBig</c> FAILS outright ("Failed to evaluate
///   variable"); this pin goes red-&gt;green once the consumer detects
///   the frameless frame and rebases local reads onto ESP. Win32-only
///   like the sibling §6.18 pin (the §6.17 Win64 proc-boundary
///   off-by-one prevents reliable Win64 live-debugging).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateFramelessProcLocalsDecoded;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 865);
  try
    // LBig = $7BADF00DCAFE0042, stored at [esp+0]. Read off the live
    // (clobbered) EBP this fails / returns garbage; off ESP it is exact.
    Line := Fixture.Eval('LBig', 'int64');
    Assert.IsTrue(Line.Contains('7BADF00DCAFE0042'),
      'Frameless Int64 local LBig must equal $7BADF00DCAFE0042 via the ' +
      'ESP frame base, got: ' + Line);

    // LB3 = $00C0FFEE0BADF00D, a mid-frame slot ([esp+16]).
    Line := Fixture.Eval('LB3', 'int64');
    Assert.IsTrue(Line.Contains('00C0FFEE0BADF00D'),
      'Frameless Int64 local LB3 (mid offset) must equal ' +
      '$00C0FFEE0BADF00D, got: ' + Line);

    // LB6 = $7EEEEEEE7DDDDDDD, the highest stack offset ([esp+40]) --
    // low/mid/high together guard that the ESP rebase covers the whole
    // frame, not just slot 0. (The Integer local LExtra is intentionally
    // NOT asserted: {$O+} register-allocates it into EDI with no stack
    // home, a separate register-resident-local limitation outside §6.35.)
    Line := Fixture.Eval('LB6', 'int64');
    Assert.IsTrue(Line.Contains('7EEEEEEE7DDDDDDD'),
      'Frameless Int64 local LB6 (highest offset) must equal ' +
      '$7EEEEEEE7DDDDDDD, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.35 GAP isolation pin (reg→reg residual): a register parameter
///   of a FRAMELESS proc spilled into a CALLEE-SAVED register, not a
///   frame slot. In <c>TFramelessHost.Probe</c> the optimiser emits
///   <c>mov esi,eax</c> (Self → ESI) and <c>mov ebx,edx</c>
///   (<c>ASelector</c> → EBX); the fixture then clobbers EAX/EDX
///   (<c>GGlobalInt * 7 + 3</c>) before the BP, so the inbound register
///   the debugger historically falls back to is provably stale.
///   The spill scan of that time matched only MEMORY spills
///   (<c>mov [ebp-NN],reg</c>), missed the reg→reg move, and read the
///   clobbered live register -- so <c>evaluate Self</c> returned
///   "Object @ &lt;garbage&gt;" (the stale EAX), NOT a real instance.
///   This pin goes red→green once the consumer recognises the reg→reg
///   spill and sources <c>Self</c> from the callee-saved register
///   (ESI). Today the record of the parameter names ESI itself, with a
///   register form, and that is where it is read; the scan of the
///   prologue for the move is gone. Win32-only like the sibling §6.18
///   pin (the §6.17 Win64 proc-boundary off-by-one prevents reliable
///   Win64 live-debugging).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateFramelessRegParamFromCalleeSavedSpill;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 865);
  try
    // Self was spilled `mov esi,eax`; EAX is clobbered at the BP. Reading
    // the stale EAX yields a garbage pointer with no resolvable class;
    // reading ESI yields the live TFramelessHost instance.
    Line := Fixture.Eval('Self', 'object');
    Assert.IsTrue(Line.Contains('TFramelessHost'),
      'Frameless reg→reg-spilled Self must resolve to TFramelessHost via ' +
      'the callee-saved ESI home, not the stale EAX, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.35 GAP isolation pin: a sub-4-byte register parameter spilled to
///   its frame home with a NARROW store. `TByteParamHost.Probe`'s
///   <c>AByteParam: Byte</c> ($C7 = 199) is spilled `mov [ebp-5],dl` =
///   `88 55 FB` (8-bit store) -- which the 32-bit-only `89 55 NN` match
///   of the spill scan of that time missed, so it fell back to the live EDX
///   and `evaluate AByteParam` as int returned 0x00B9FDC7 (the low byte
///   is the param, the high three are the caller's stale EDX = a stack
///   address leak). The fix matched the byte/word store forms, returned
///   the store width, and read exactly that many bytes zero-extended, so
///   the result is the clean 0x000000C7 = 199. Today the slot is the one
///   the record names and the width that of the type; the scan is gone
///   for 32-bit targets. Win32-only like the sibling §6.18 pin.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateByteParamFromMemorySpill;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 893);
  try
    // AByteParam = $C7 = 199, spilled `mov [ebp-5],dl`. Read at the byte
    // store's width and zero-extended it is exactly 199 (0x000000C7);
    // before the fix the 32-bit-only spill match missed the byte store and
    // the live-register fallback leaked EDX's high bytes (0x00B9FDC7).
    Line := Fixture.Eval('AByteParam', 'int');
    Assert.IsTrue(Line.Contains('199 (0x000000C7)'),
      'Byte param spilled via 88 55 NN must read back as 199 (0x000000C7) ' +
      'from its frame home at the store width, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.35 GAP closure pin: a LOCAL the optimiser keeps WHOLLY IN A
///   REGISTER (no stack home). RegResidentLocalsProbe is a standalone
///   `{$STACKFRAMES OFF}{$O+}` proc (no Self), so its three live `Integer`
///   locals are register-allocated into the callee-saved registers
///   RR1 -> EBX ($AAAA0001), RR2 -> ESI ($BBBB0002), RR3 -> EDI
///   ($CCCC0003). Each is emitted as the `16 00 00 <type> <2*regindex>`
///   register-resident LOCAL form (vs the stack form's `66 00 00 <type>
///   <2*offset>`); the scanner used to misread byte+4 as 2*offset (bogus
///   BpOffset 3/4/5) and `evaluate` returned the [ebp+N] garbage. The fix
///   decodes the `16` form to lkRegisterResident + a CPU register index
///   (byte+4 div 2 over [EAX,ECX,EDX,EBX,ESI,EDI]) and GetLocals reads the
///   live register, so each local reads back its sentinel. Win32-only
///   (the `16` register map was reverse-engineered on x86).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateRegisterResidentLocal;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 917);
  try
    // RR1 -> EBX. $AAAA0001 as a signed int is negative; assert on the
    // raw-hex rendering the int formatter appends.
    Line := Fixture.Eval('RR1', 'int');
    Assert.IsTrue(Line.Contains('AAAA0001'),
      'register-resident RR1 must read EBX = $AAAA0001, got: ' + Line);

    // RR2 -> ESI.
    Line := Fixture.Eval('RR2', 'int');
    Assert.IsTrue(Line.Contains('BBBB0002'),
      'register-resident RR2 must read ESI = $BBBB0002, got: ' + Line);

    // RR3 -> EDI.
    Line := Fixture.Eval('RR3', 'int');
    Assert.IsTrue(Line.Contains('CCCC0003'),
      'register-resident RR3 must read EDI = $CCCC0003, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.35 spill-home pin for CONST STRING register parameters at a
///   POST-CLOBBER PC. <c>TConstStrParamHost.Probe(const AFirst, ASecond:
///   String)</c> takes two const-string params (registers EDX/ECX after
///   Self=EAX); a <c>Writeln</c> CALL clobbers those registers, the
///   breakpoint line references NEITHER param, and both are used again
///   afterwards — so in this <c>{$O-}</c> debug build the compiler keeps
///   them in prologue spill homes. Reading the live (stale) register would
///   yield garbage; the debugger must read the home. This pins that
///   <c>evaluate AFirst/ASecond (string)</c> recovers the ORIGINAL values
///   ("Hallo"/"Welt") at the post-clobber PC — the same recovery the Delphi
///   IDE does on debug builds, from the home slots their records name.
///
///   Mirrors Test.Lib's <c>Test(const AWords,Input: String; ...)</c>, where
///   the same evaluate FAILED several lines into the method. The difference
///   is the build, not the debugger: Test.Lib is OPTIMIZED (<c>{$O+}</c>),
///   so no spill home is emitted and the value is genuinely gone once the
///   register is reused — a limitation inherent to optimized native code
///   that no debugger (IDE included) can overcome. This controlled debug
///   fixture isolates and locks the recoverable case.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateConstStringRegParamAfterClobber;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 966);
  try
    // First const-string register param (EDX), read from its spill home
    // because EDX is stale at this PC (clobbered by the preceding Writeln).
    Line := Fixture.Eval('AFirst', 'string');
    Assert.IsTrue(Line.Contains('Hallo'),
      'AFirst must read "Hallo" from the prologue spill home at a ' +
      'post-clobber PC (§6.35), got: ' + Line);

    // Second const-string register param (ECX), same spill-home recovery.
    Line := Fixture.Eval('ASecond', 'string');
    Assert.IsTrue(Line.Contains('Welt'),
      'ASecond must read "Welt" from the spill home at a post-clobber PC, ' +
      'got: ' + Line);

    // Confidence guard: the recovered value must NOT be a stale-register
    // failure. A live-register read would deref clobbered EDX/ECX and
    // either fail or yield garbage, never the exact source literals above.
    Assert.IsFalse(Line.Contains('Failed to evaluate'),
      'ASecond must resolve (spill home), not fail on the stale register: ' +
      Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.36 record-local dotted-walk pin — controlled, no Test.Lib
///   dependency. Reproduces Test.Lib's <c>Ad.Anschrift.Str</c> failure
///   with a CROSS-UNIT record local: <c>RecordLocalNestedProbe</c>'s
///   <c>AdrLoc: DebugTarget.RecTypes.TXAdresse</c> (a leading shortstring
///   + a nested <c>TXAnschrift</c> of shortstrings, declared in a separate
///   unit so it is cross-unit like <c>Base.Types.Business.TAdresse</c>).
///   The cross-unit boundary is the trigger: the local's per-proc
///   <c>TypeIdx</c> and the nested member's <c>TypeIdx</c> get the
///   §4.2/§4.15 unreliable per-binary alias and don't resolve to a record,
///   so the dotted-walk record-hop priming can't establish record context
///   and <c>AdrLoc.Anschrift.Str</c> fails. (An inline SAME-unit record
///   resolves fine, so it does NOT reproduce — see the earlier TAdrLike
///   probe.) Sentinel mirrors the Test.Lib repro. Red = "Failed to
///   evaluate"; green = "Hauptstr." once the record local + nested-record
///   member are recovered.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateCrossUnitRecordLocalDottedWalk;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 939);
  try
    Line := Fixture.Eval('AdrLoc.Anschrift.Str', 'shortstring');
    Assert.IsTrue(Line.Contains('Hauptstr.'),
      'cross-unit record-local dotted walk: AdrLoc.Anschrift.Str must read ' +
      '"Hauptstr.", got: ' + Line);

    // Layout guard 1: the leading shortstring of the OUTER record must
    // read correctly too (proves the local's frame offset -- the §6.36
    // 2-byte-cross-unit-type offset decode -- lands on the record base,
    // not a lucky empty slot).
    Line := Fixture.Eval('AdrLoc.Name', 'shortstring');
    Assert.IsTrue(Line.Contains('Firma X'),
      'AdrLoc.Name must read "Firma X" (record base resolved), got: ' + Line);

    // Layout guard 2: the SECOND field of the nested record must read
    // correctly (proves the nested-record bridge resolved TXAnschrift's
    // real layout, not just an offset-0 coincidence). Ort sits at
    // Anschrift offset 61 -- a wrong nested record would not yield "Berlin".
    Line := Fixture.Eval('AdrLoc.Anschrift.Ort', 'shortstring');
    Assert.IsTrue(Line.Contains('Berlin'),
      'AdrLoc.Anschrift.Ort must read "Berlin" (nested record offset 61), ' +
      'got: ' + Line);

    // No-type (auto-detect) contract for the bare local: its type index,
    // read in the numbering of the routine's unit, is the import
    // "TXAdresse" (DPT.Rsm.Format.md §4.17 "Type index"), so the local is
    // shown as that record -- the type the fixture declares it with
    // (AdrLoc: TXAdresse). This used to be pinned as a decline: the number
    // was taken for a file-wide id, which names nothing or another unit's
    // type (the §6.36-A false-positive trap). The leakage guard is the
    // neighbouring record of the same unit, which the local is NOT.
    Line := Fixture.EvalAuto('AdrLoc');
    Assert.IsTrue(Line.Contains('record TXAdresse'),
      'bare AdrLoc (no type) must be shown as the record it is declared ' +
      'as, got: ' + Line);
    Assert.IsFalse(Line.Contains('TXAnschrift'),
      'bare AdrLoc must not be named after the nested record, got: ' + Line);
    Assert.IsFalse(Line.Contains('Failed to evaluate'),
      'bare AdrLoc must not fail, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.18 GAP isolation pin: dotted-walk traversal through a
///   pointer-to-record class field. <c>TPtrToRecHost.FRecPtr</c> is
///   declared as <c>PMixedRec = ^TMixedRec</c> and points at
///   <c>GGlobalPtrToRecRec</c>, whose <c>FMixedInt</c> carries the
///   sentinel <c>$1F2E3D4C = 523124044</c>. Mirrors TFW's
///   <c>TFormAd.FAd: PAd</c> shape, where the live MCP repro
///   <c>evaluate Self.FAd.Land</c> still fails after the §4.2 +
///   §6.16 fixes.
///
///   The single-hop probe <c>Self.FRecPtr</c> (just the pointer
///   value) is already expected to resolve via the class-hop with
///   the VMT-priority fix in place. The full chain
///   <c>Self.FRecPtr.FMixedInt</c> exercises the missing
///   pointer-deref-into-record hop and currently FAILS with
///   <c>Failed to evaluate variable</c>. This test is the closure
///   pin for §6.18: it goes from red to green once the walker
///   grows the third hop kind (deref pointer, then record-hop into
///   the pointed-to type). Win32-only like the sibling pin (the
///   §6.17 Win64 proc-boundary off-by-one prevents reliable
///   live-debugging on Win64).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateClassFieldPointerToRecordDeref;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 678);
  try
    // Sanity: VMT walk resolves Self correctly inside the instance method.
    Line := Fixture.Eval('Self', 'object');
    Assert.IsTrue(Line.Contains('TPtrToRecHost'),
      'Self must report TPtrToRecHost, got: ' + Line);

    // Single-hop: Self.FRecPtr resolves to the PMixedRec pointer value
    // (a non-zero address of GGlobalPtrToRecRec). This relies on the
    // §4.2 VMT-priority dotted-walk fix and must already pass today.
    Line := Fixture.Eval('Self.FRecPtr', 'int');
    Assert.IsFalse(Line.Contains('Failed to evaluate'),
      'Self.FRecPtr must resolve to the pointer value (single hop, ' +
      'should pass today after the §4.2 VMT-priority fix), got: ' + Line);
    Assert.IsFalse(Line.Contains(': 0'),
      'Self.FRecPtr must be non-zero (points at GGlobalPtrToRecRec), got: ' + Line);

    // §6.18 CHAIN: deref the pointer-to-record and read FMixedInt =
    // $1F2E3D4C = 523124044. CURRENTLY FAILS -- the dotted walk has
    // no deref-into-record hop. This is the closure assertion: flip
    // from red to green when the third hop kind lands.
    Line := Fixture.Eval('Self.FRecPtr.FMixedInt', 'int');
    Assert.IsTrue(Line.Contains('523124044'),
      'Self.FRecPtr.FMixedInt must equal 523124044 ($1F2E3D4C) via ' +
      'pointer-to-record deref. Currently fails because the dotted ' +
      'walk lacks the deref+record-hop step (§6.18). Got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.19 GAP isolation pin: pointer-to-record dotted walk against a
///   member name that appears on MULTIPLE records. The §6.18 closure
///   recovers `Self.FRecPtr.FMixedInt` because <c>FMixedInt</c> is
///   unique to <c>TMixedRec</c>, so the name-based fallback's
///   unique-match guard succeeds with <c>FbMatchCount = 1</c>. Real-
///   world chains aren't that clean: TFW's <c>TFormAd.FAd.Land</c>
///   fails because <c>Land</c> is declared on <c>TAd</c> AND on
///   several Anschrift-style sibling records.
///
///   This fixture mirrors the TFW case in miniature: both
///   <c>TAmbig619Target</c> and <c>TAmbig619Sibling</c> declare
///   <c>FShared619</c>. The target's sentinel is <c>$19191919</c>
///   (= 421075225), the sibling's is <c>$DEADBEEF</c> (= -559038737,
///   poison) -- a wrong-record pick would flip the value visibly.
///
///   Closure path: Format-A linker captures the pointer-alias's name
///   from its <c>$2A</c> registry entry, strips the leading <c>P</c>,
///   resolves the result to the target class's <c>TypeIdx</c>, and
///   populates the pointer field's <c>Member.TypeIdx</c> with that
///   value. The dotted walk's next-iteration context priming
///   (line 2957 in DPT.Debugger.pas) then routes straight into the
///   record-hop branch (line 2851) and never reaches the §6.18
///   fallback -- so the ambiguity-guard is bypassed entirely.
///
///   Win32-only like the sibling §6.18 pin (§6.17 Win64 proc-
///   boundary off-by-one prevents reliable live debugging on Win64).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateAmbiguousMemberNameDisambiguation;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 715);
  try
    // Sanity: VMT walk inside TAmbig619Host.Probe resolves Self.
    Line := Fixture.Eval('Self', 'object');
    Assert.IsTrue(Line.Contains('TAmbig619Host'),
      'Self must report TAmbig619Host, got: ' + Line);

    // Single-hop: Self.FAmbig619Ptr resolves to the pointer value
    // (non-zero, address of GGlobalAmbig619Target). Relies on the
    // §4.2 + §6.16 fixes and must already pass.
    Line := Fixture.Eval('Self.FAmbig619Ptr', 'int');
    Assert.IsFalse(Line.Contains('Failed to evaluate'),
      'Self.FAmbig619Ptr must resolve (single hop), got: ' + Line);
    Assert.IsFalse(Line.Contains(': 0'),
      'Self.FAmbig619Ptr must be non-zero (points at ' +
      'GGlobalAmbig619Target), got: ' + Line);

    // §6.19 CHAIN: deref the pointer-to-record and read FShared619.
    // Target sentinel = $19191919 = 421075225. Currently FAILS because
    // FShared619 also exists on TAmbig619Sibling, so the §6.18
    // unique-match guard bails with FbMatchCount = 2. Flips green
    // once the Format-A linker binds the pointer field's Member.TypeIdx
    // to TAmbig619Target (via the P->T alias name strip).
    Line := Fixture.Eval('Self.FAmbig619Ptr.FShared619', 'int');
    Assert.IsTrue(Line.Contains('421075225'),
      'Self.FAmbig619Ptr.FShared619 must equal 421075225 ($19191919) ' +
      'via pointer-to-target-record deref. Currently fails because ' +
      'the §6.18 name-based fallback bails on the ambiguous member ' +
      'name (FShared619 on both target + sibling records). Got: ' + Line);

    // Leakage guard: assert the result is NOT the sibling's poison
    // sentinel. Even after the fix lands, if the alias->target binding
    // accidentally picks the sibling record, the live read would
    // return $DEADBEEF (-559038737) instead of $19191919.
    Assert.IsFalse(Line.Contains('-559038737'),
      'Self.FAmbig619Ptr.FShared619 must NOT resolve to the sibling ' +
      'record TAmbig619Sibling''s poison sentinel $DEADBEEF -- ' +
      'that would mean the alias->target binding picked the wrong ' +
      'record. Got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Cross-unit complex record evaluated TWO ways at the same
///   breakpoint: directly through a record LOCAL (<c>CxLoc</c>) and
///   through a typed pointer LOCAL (<c>CxPtr: PComplexRec := @CxLoc</c>).
///   <c>TComplexRec</c> / <c>PComplexRec</c> live in the separate unit
///   <c>DebugTarget.ComplexRec</c>, so both locals are cross-unit types
///   (the §4.2/§4.15 unreliable-alias regime; same trigger as §6.36's
///   <c>AdrLoc</c>). <c>TComplexRec</c> embeds three records of 1/2/3
///   mixed-type fields plus its own <c>CxTag</c> + <c>CxName</c>.
/// </summary>
/// <remarks>
///   Record-direct walk (<c>CxLoc.CxR2.C2Word</c> etc.) exercises the
///   §6.36 first-hop name fallback + the nested-record bridge across two
///   levels (TComplexRec -> TCxRecN -> primitive).
///
///   The typed-pointer walk (<c>CxPtr.CxR1.C1Int</c> etc.) is the new
///   dimension: the FIRST dotted segment is itself a pointer-to-record,
///   so the walker must DEREFERENCE the slot once before record-hopping
///   into the pointed-to record. The §6.18/§6.19 deref handling only
///   covers a pointer-to-record CLASS FIELD reached mid-chain -- a
///   first-segment pointer LOCAL is a distinct path. Both halves must
///   read the SAME sentinels, proving the pointer deref lands on CxLoc's
///   base rather than reinterpreting the pointer slot as the record.
///
///   Win32-only target like the sibling §6.18/§6.19 pins (§6.17 Win64
///   proc-boundary off-by-one prevents reliable Win64 live debugging).
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateComplexRecordAndTypedPointer;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 1079);
  try
    // ---- Record-direct: CxLoc is a TComplexRec stack local ----

    // CxR1 (1 field): C1Int = $C1C1C1C1. Two-level record-hop
    // (TComplexRec -> TCxRec1 -> C1Int).
    Line := Fixture.Eval('CxLoc.CxR1.C1Int', 'int');
    Assert.IsTrue(Line.Contains('0xC1C1C1C1'),
      'CxLoc.CxR1.C1Int must read $C1C1C1C1, got: ' + Line);

    // CxR2 (2 fields): C2Int = $C2C2C2C2 at offset 0 of TCxRec2.
    Line := Fixture.Eval('CxLoc.CxR2.C2Int', 'int');
    Assert.IsTrue(Line.Contains('0xC2C2C2C2'),
      'CxLoc.CxR2.C2Int must read $C2C2C2C2, got: ' + Line);

    // C2Word = $1234 = 4660 at offset 4 of TCxRec2 (proves the
    // record-to-record offset, not an offset-0 coincidence).
    Line := Fixture.Eval('CxLoc.CxR2.C2Word', 'int');
    Assert.IsTrue(Line.Contains('4660'),
      'CxLoc.CxR2.C2Word must read 4660 ($1234), got: ' + Line);

    // CxR3 (3 fields): C3Int64 = $C3C3C3C3C3C3C3C3 at offset 0.
    Line := Fixture.Eval('CxLoc.CxR3.C3Int64', 'int64');
    Assert.IsTrue(Line.Contains('0xC3C3C3C3C3C3C3C3'),
      'CxLoc.CxR3.C3Int64 must read $C3C3C3C3C3C3C3C3, got: ' + Line);

    // C3Byte = $C4 = 196 at offset 8 (width-clamped read; an unclamped
    // 4-byte read would pull C3Bool's byte into the result).
    Line := Fixture.Eval('CxLoc.CxR3.C3Byte', 'int');
    Assert.IsTrue(Line.Contains('196'),
      'CxLoc.CxR3.C3Byte must read 196 ($C4), got: ' + Line);

    // C3Bool = True at offset 9.
    Line := Fixture.Eval('CxLoc.CxR3.C3Bool', 'bool');
    Assert.IsTrue(Line.Contains('True'),
      'CxLoc.CxR3.C3Bool must read True, got: ' + Line);

    // TComplexRec's own trailing fields, past all three nested records.
    Line := Fixture.Eval('CxLoc.CxTag', 'int');
    Assert.IsTrue(Line.Contains('0xCACACACA'),
      'CxLoc.CxTag must read $CACACACA, got: ' + Line);

    Line := Fixture.Eval('CxLoc.CxName', 'shortstring');
    Assert.IsTrue(Line.Contains('ComplexName'),
      'CxLoc.CxName must read "ComplexName", got: ' + Line);

    // ---- Typed pointer: CxPtr: PComplexRec := @CxLoc ----
    // Same sentinels via the pointer must match the record-direct reads.
    // The first segment is a pointer-to-record, so the walk must deref
    // the slot once before record-hopping into TComplexRec.

    Line := Fixture.Eval('CxPtr.CxR1.C1Int', 'int');
    Assert.IsTrue(Line.Contains('0xC1C1C1C1'),
      'CxPtr.CxR1.C1Int (typed-pointer deref) must read $C1C1C1C1, ' +
      'got: ' + Line);

    Line := Fixture.Eval('CxPtr.CxR2.C2Word', 'int');
    Assert.IsTrue(Line.Contains('4660'),
      'CxPtr.CxR2.C2Word (typed-pointer deref) must read 4660 ($1234), ' +
      'got: ' + Line);

    Line := Fixture.Eval('CxPtr.CxR3.C3Int64', 'int64');
    Assert.IsTrue(Line.Contains('0xC3C3C3C3C3C3C3C3'),
      'CxPtr.CxR3.C3Int64 (typed-pointer deref) must read ' +
      '$C3C3C3C3C3C3C3C3, got: ' + Line);

    Line := Fixture.Eval('CxPtr.CxTag', 'int');
    Assert.IsTrue(Line.Contains('0xCACACACA'),
      'CxPtr.CxTag (typed-pointer deref) must read $CACACACA, got: ' + Line);

    Line := Fixture.Eval('CxPtr.CxName', 'shortstring');
    Assert.IsTrue(Line.Contains('ComplexName'),
      'CxPtr.CxName (typed-pointer deref) must read "ComplexName", ' +
      'got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.44: nested SHARED-header record resolved by the T&lt;member&gt; name
///   convention. <c>HdrPtr: PXHdrOwner</c> points at a <c>TXHdrOwner</c>
///   whose <c>Hdr</c> member is a <c>THdr</c> (member "Hdr" -&gt; type
///   "THdr", the T&lt;member&gt; form -- NOT the §6.43
///   T&lt;outerStem&gt;&lt;member&gt; form, since <c>TXHdrOwnerHdr</c> does
///   not exist). A same-extent decoy (<c>TXHdrDecoy</c>) that also declares
///   <c>Version</c> makes the §6.36 size+next-field bridge ambiguous, so the
///   nested hop into <c>THdr</c> needs the T&lt;member&gt; convention. Mirrors
///   the live <c>User.RecHeader.Version</c> failure (RecHeader : the shared
///   TRecHeader). RED before §6.44 ("Could not navigate"); GREEN after.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateSharedHeaderRecordViaTMemberConvention;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.SharedHdr.pas', 62);
  try
    // Typed-pointer first hop (HdrPtr -> TXHdrOwner) then the NESTED record
    // hop into THdr via the T<member> convention. $5A5A1234 sentinel.
    Line := Fixture.Eval('HdrPtr.Hdr.Version', 'int');
    Assert.IsTrue(Line.Contains('0x5A5A1234'),
      'HdrPtr.Hdr.Version (T<member> nested-record convention) must read ' +
      '$5A5A1234, got: ' + Line);

    // Direct record local -- isolates the nested bridge from the pointer hop.
    Line := Fixture.Eval('HdrLoc.Hdr.Version', 'int');
    Assert.IsTrue(Line.Contains('0x5A5A1234'),
      'HdrLoc.Hdr.Version must read $5A5A1234, got: ' + Line);

    // Leakage guard: THdr's SECOND field Tag (offset 4) reads its own
    // sentinel -- proves the convention bound THdr with the correct layout
    // and did NOT mis-resolve to the same-extent TXHdrDecoy (whose 2nd field
    // is Spare). A wrong record would surface a wrong / zero value here.
    Line := Fixture.Eval('HdrLoc.Hdr.Tag', 'int');
    Assert.IsTrue(Line.Contains('0x00C0FFEE'),
      'HdrLoc.Hdr.Tag must read $00C0FFEE (THdr offset 4), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Multi-level inheritance navigation. <c>GGlobalDeep</c> is a
///   <c>TDeepDerived</c> instance whose class hierarchy is:
///   <c>TDeepDerived -&gt; TDerived -&gt; TInner -&gt; TObject</c>.
///   Resolving <c>GGlobalDeep.FInnerInt</c> requires
///   <c>FindClassMember</c> to walk TWO ancestor links to reach the
///   field's owning class (TInner). A reliable ancestor walk needs
///   each link in the chain to be encoded via the RSM-supplied
///   parent reference, not the offset-collision heuristic that
///   silently leaves <c>ParentName</c> empty whenever two unrelated
///   classes happen to end at the same instance offset.
/// </summary>
/// <remarks>
///   Covers each level of the chain so the failure mode tells us
///   precisely where the recursion stops:
///   <list type="bullet">
///     <item><c>FDeepFlag</c> -- own field of TDeepDerived, no
///       walk needed.</item>
///     <item><c>FDerivedExtra</c> / <c>FDerivedLabel</c> -- one
///       hop up to TDerived.</item>
///     <item><c>FInnerInt</c> / <c>FInnerStr</c> -- two hops up to
///       TInner.</item>
///   </list>
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateMultiLevelInheritedField;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // FDeepFlag = $D3D3D3D3 = -741092397 (own field, no inheritance walk).
    Line := Fixture.Eval('GGlobalDeep.FDeepFlag', 'int');
    Assert.IsTrue(Line.Contains('-741092397'),
      'GGlobalDeep.FDeepFlag must equal -741092397 ($D3D3D3D3, own field), got: ' + Line);

    // FDerivedExtra = $D2D2D2D2 = -757935406 (one inheritance hop:
    // TDeepDerived -> TDerived).
    Line := Fixture.Eval('GGlobalDeep.FDerivedExtra', 'int');
    Assert.IsTrue(Line.Contains('-757935406'),
      'GGlobalDeep.FDerivedExtra must equal -757935406 ($D2D2D2D2, ' +
      'inherited from TDerived), got: ' + Line);

    // FDerivedLabel = 'Deep Derived' (one inheritance hop).
    Line := Fixture.Eval('GGlobalDeep.FDerivedLabel', 'string');
    Assert.IsTrue(Line.Contains('Deep Derived'),
      'GGlobalDeep.FDerivedLabel must equal "Deep Derived" (inherited), got: ' + Line);

    // FInnerInt = $D1D1D1D1 = -774778415 (two inheritance hops:
    // TDeepDerived -> TDerived -> TInner).
    Line := Fixture.Eval('GGlobalDeep.FInnerInt', 'int');
    Assert.IsTrue(Line.Contains('-774778415'),
      'GGlobalDeep.FInnerInt must equal -774778415 ($D1D1D1D1, two hops ' +
      'up to TInner), got: ' + Line);

    // FInnerStr = 'Deep Inner' (two inheritance hops).
    Line := Fixture.Eval('GGlobalDeep.FInnerStr', 'string');
    Assert.IsTrue(Line.Contains('Deep Inner'),
      'GGlobalDeep.FInnerStr must equal "Deep Inner" (two hops up), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Inherited-field navigation through an RTL ancestor.
///   <c>TMyComp</c> inherits <c>System.Classes.TComponent</c>, so
///   <c>AComp.FCustomFlag</c> is the leaf class's own field while
///   <c>AComp.FName</c> and <c>AComp.FTag</c> live on TComponent
///   itself. The same shape applies to the user's real-world TFW
///   scenario where <c>TFormMain.FTag</c> / <c>TFormMain.FName</c>
///   resolve through several VCL ancestors down to TComponent.
/// </summary>
/// <remarks>
///   FName is the field backing the <c>Name</c> property; FTag
///   backs <c>Tag</c>. Both are private on TComponent but the RSM
///   emits them. The walk must:
///   <list type="number">
///     <item>Discover TComponent in <c>FClasses</c>.</item>
///     <item>Hook TMyComp's <c>ParentName</c> chain up to
///       TComponent (possibly through TPersistent in between).</item>
///     <item>Recurse through <c>FindClassMember</c> until a field
///       with the given name is found.</item>
///   </list>
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateRtlInheritedField;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 209);
  try
    // Sanity: AComp is the live TMyComp instance.
    Line := Fixture.Eval('AComp', 'object');
    Assert.IsTrue(Line.Contains('TMyComp'),
      'AComp must report TMyComp runtime class, got: ' + Line);

    // AComp.FCustomFlag = $7E7E7E7E = 2122219134 (own field of TMyComp).
    Line := Fixture.Eval('AComp.FCustomFlag', 'int');
    Assert.IsTrue(Line.Contains('2122219134'),
      'AComp.FCustomFlag must equal 2122219134 ($7E7E7E7E, own field), got: ' + Line);

    // AComp.FName = 'CompName' (inherited from TComponent via TPersistent).
    Line := Fixture.Eval('AComp.FName', 'string');
    Assert.IsTrue(Line.Contains('CompName'),
      'AComp.FName must equal "CompName" (inherited from TComponent), got: ' + Line);

    // AComp.FTag = $7D7D7D7D = 2105376125 (inherited from TComponent).
    Line := Fixture.Eval('AComp.FTag', 'int');
    Assert.IsTrue(Line.Contains('2105376125'),
      'AComp.FTag must equal 2105376125 ($7D7D7D7D, inherited from TComponent), got: ' + Line);

    // Also reachable through the global handle (GetAddressFromSymbol
    // path), which exercises the same ancestor walk via a different
    // first-segment resolution.
    Line := Fixture.Eval('GGlobalComp.FName', 'string');
    Assert.IsTrue(Line.Contains('CompName'),
      'GGlobalComp.FName must equal "CompName" via global handle, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Inherited-field navigation when the receiver class declares
///   NO own fields: <c>TEmptyChild = class(TComponent)</c> with an
///   empty body. <c>FName</c> / <c>FTag</c> are fields of TComponent.
/// </summary>
/// <remarks>
///   While the parent of a class was derived from the layout of its
///   fields, a class without own fields had none, and only the walk
///   along the live VMT chain surfaced the two fields -- hence the name
///   of the test. The parent comes from the type definition of the class
///   now (Format.md §5.2), which names TComponent, and the fields are
///   found through it. The walk along the live VMT remains for an
///   object whose class has no struct or whose struct has no parent;
///   <c>Test.DPT.Rsm.Parents.TestClassesOfOneNameLive</c> reads fields
///   through it.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateInheritedFieldViaVmtWalk;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 217);
  try
    // Sanity: AEmpty resolves as a TEmptyChild instance.
    Line := Fixture.Eval('AEmpty', 'object');
    Assert.IsTrue(Line.Contains('TEmptyChild'),
      'AEmpty must report TEmptyChild runtime class, got: ' + Line);

    // AEmpty.FName = 'EmptyName' (inherited from TComponent; the
    // receiver class declares no own fields).
    Line := Fixture.Eval('AEmpty.FName', 'string');
    Assert.IsTrue(Line.Contains('EmptyName'),
      'AEmpty.FName must equal "EmptyName", the field of TComponent, got: ' + Line);

    // AEmpty.FTag = $7C7C7C7C = 2088533116 (inherited from TComponent).
    Line := Fixture.Eval('AEmpty.FTag', 'int');
    Assert.IsTrue(Line.Contains('2088533116'),
      'AEmpty.FTag must equal 2088533116 ($7C7C7C7C, inherited from TComponent), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.37 property fallback, field-backed path (a). When a dotted
///   segment names a PROPERTY whose read accessor is a direct field
///   (<c>property PlainProp: Integer read FPlainInt;</c>), the dotted
///   walk must bridge the property to its underlying field's byte
///   offset and read it exactly as if the user had named the field.
///   <c>GGlobalPropHost</c> is a live <c>TPropHost</c> at the
///   <c>PropertyProbe</c> breakpoint (DebugTarget.dpr line 578);
///   <c>PlainProp</c> bridges to <c>FPlainInt = $AABBCCDD</c>. Asserts
///   the property and the underlying field read the SAME value, proving
///   the bridge (and that property navigation is no longer a flat
///   "could not navigate" failure).
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateFieldBackedPropertyResolvesUnderlyingField;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 578);
  try
    // Control: the underlying field reads $AABBCCDD (asserted on the
    // hex form, which is stable regardless of signed/unsigned decimal
    // rendering).
    Line := Fixture.Eval('GGlobalPropHost.FPlainInt', 'int');
    Assert.IsTrue(Line.Contains('AABBCCDD'),
      'Underlying field FPlainInt must equal $AABBCCDD, got: ' + Line);

    // The field-backed property PlainProp must resolve to the SAME
    // value via the §6.37 bridge.
    Line := Fixture.Eval('GGlobalPropHost.PlainProp', 'int');
    Assert.IsTrue(Line.Contains('AABBCCDD'),
      'Field-backed property PlainProp must bridge to FPlainInt ' +
      '($AABBCCDD), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.37 property fallback, getter-backed path (b) — CALL INJECTION.
///   A property whose read accessor is a METHOD
///   (<c>property CalcProp: Integer read GetCalcInt;</c> /
///   <c>Greeting: string read GetGreeting;</c>) has no statically
///   readable backing field; its value only exists once the accessor
///   runs. The evaluator resolves the getter's proc address
///   (<c>TPropHost.GetCalcInt</c> via the §6.37 GetterName + owning
///   class) and CALL-INJECTS it on the paused thread, depositing the
///   result in a target scratch slot.
///   <list type="bullet">
///     <item><c>CalcProp</c> (Integer getter, returns
///       <c>FBackedInt + 1 = $12345679</c>) — exercises the ordinal
///       EAX/RAX-return path.</item>
///     <item><c>Greeting</c> (string getter, returns
///       <c>'Hello, ' + FBackingStr = 'Hello, World'</c>) — exercises
///       the managed-return ABI (hidden <c>@Result</c> in EDX/RDX).</item>
///   </list>
///   Win32 deterministic bench for the call-injection machinery the VCL
///   <c>Result.Caption</c> realtest needs.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateGetterBackedPropertyViaCallInjection;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 578);
  try
    // Getter-backed Integer property: GetCalcInt returns $12345679.
    Line := Fixture.Eval('GGlobalPropHost.CalcProp', 'int');
    Assert.IsTrue(Line.Contains('12345679'),
      'Getter-backed CalcProp must resolve via call injection to ' +
      '$12345679 (FBackedInt + 1), got: ' + Line);

    // Getter-backed string property: GetGreeting returns 'Hello, World'.
    Line := Fixture.Eval('GGlobalPropHost.Greeting', 'string');
    Assert.IsTrue(Line.Contains('Hello, World'),
      'Getter-backed string property Greeting must resolve via call ' +
      'injection (managed @Result) to ''Hello, World'', got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.37 round 4 — PUBLISHED property resolution via the LIVE instance's
///   runtime RTTI (VMT → vmtTypeInfo → property table), the collision-proof
///   path the Delphi IDE uses for Caption-style properties (independent of
///   the RSM Format-A id space that collides on large binaries).
///   <c>TRttiPropHost</c> ({$M+}) at the <c>RttiPropertyProbe</c> BP
///   exposes three PUBLISHED properties:
///   <list type="bullet">
///     <item><c>RttiPlain</c> (field-backed) → RTTI GetProc encodes a field
///       offset → reads <c>FRttiInt = $5BEEF5B1</c> directly.</item>
///     <item><c>RttiCalc</c> (getter-backed Integer) → RTTI GetProc = static
///       getter address → call-injected → <c>$5BEEF5B2</c>.</item>
///     <item><c>RttiText</c> (getter-backed string) → call-injected managed
///       return → <c>'RTTI:World'</c>.</item>
///   </list>
/// </summary>
procedure TMcpServerTests.TestMcpEvaluatePublishedPropertyViaLiveRtti;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 1006);
  try
    // Field-backed published property -> RTTI field-offset path.
    Line := Fixture.Eval('GGlobalRttiPropHost.RttiPlain', 'int');
    Assert.IsTrue(Line.Contains('5BEEF5B1'),
      'Field-backed published property RttiPlain must resolve via live ' +
      'RTTI to $5BEEF5B1, got: ' + Line);

    // Getter-backed Integer published property -> RTTI static getter +
    // call injection.
    Line := Fixture.Eval('GGlobalRttiPropHost.RttiCalc', 'int');
    Assert.IsTrue(Line.Contains('5BEEF5B2'),
      'Getter-backed published property RttiCalc must resolve via live ' +
      'RTTI getter address + call injection to $5BEEF5B2, got: ' + Line);

    // Getter-backed string published property -> managed-return call.
    Line := Fixture.Eval('GGlobalRttiPropHost.RttiText', 'string');
    Assert.IsTrue(Line.Contains('RTTI:World'),
      'Getter-backed published string property RttiText must resolve via ' +
      'live RTTI getter + call injection to ''RTTI:World'', got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.38 — PUBLIC (non-published) property resolution via the EXTENDED-RTTI
///   PropDataEx table. <c>TExtPubPropHost</c> ({$M+}) exposes its properties
///   under <c>public</c>, so they live in the extended-RTTI table that follows
///   the published PropData (which is empty here), NOT in the published table
///   the §6.37 walk read. <c>TryResolveRttiProperty</c> now continues
///   past the published loop into PropDataEx, decodes each <c>TPropInfoEx</c>
///   (Flags, Info→TPropInfo, AttrData), gates on visibility ≥ public, and
///   reuses the same GetProc field/getter decode + call injection.
///   <list type="bullet">
///     <item><c>ExtPubPlain</c> (public, field-backed) → ext-RTTI GetProc =
///       field offset → reads <c>FExtInt = $EA571C01</c>.</item>
///     <item><c>ExtPubText</c> (public, getter-backed string) → ext-RTTI
///       static getter → call-injected → <c>'Ext:Public'</c>. Being the
///       SECOND PropDataEx entry, resolving it also guards the
///       <c>TPropInfoEx</c> stride-skip (Flags + Info + AttrData[Len]) past
///       ExtPubPlain — a desynced stride would mis-read or miss it.</item>
///   </list>
///   This is the deterministic regression net for the public-property walk;
///   the gap it closes (resolving where the RSM $31 ids collide at scale) is
///   proven live on TFW: <c>evaluate Result.IniName → TFormAd</c>
///   (CBaseForm.IniName, a public getter property), per Format.md §6.38.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluatePublicPropertyViaExtendedRtti;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 1050);
  try
    // Public field-backed property -> extended-RTTI field-offset path.
    Line := Fixture.Eval('GGlobalExtPubPropHost.ExtPubPlain', 'int');
    Assert.IsTrue(Line.Contains('EA571C01'),
      'Public field-backed property ExtPubPlain must resolve via the ' +
      'extended-RTTI PropDataEx walk to $EA571C01, got: ' + Line);

    // Public getter-backed string property (the TFormAd.IniName analog) ->
    // ext-RTTI static getter + call injection. Second PropDataEx entry, so
    // a correct result also proves the TPropInfoEx stride-skip past the
    // first entry (leakage/desync guard).
    Line := Fixture.Eval('GGlobalExtPubPropHost.ExtPubText', 'string');
    Assert.IsTrue(Line.Contains('Ext:Public'),
      'Public getter-backed string property ExtPubText must resolve via the ' +
      'extended-RTTI PropDataEx walk + call injection to ''Ext:Public'', ' +
      'got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   §6.36 live recovery: an interface-typed local (declared in the separate
///   unit DebugTarget.IfaceProbe). `evaluate Iface type=object` must walk the
///   interface reference back to the implementing object's VMT and NAME the
///   class (<c>TDbgRecoverableImpl</c>) instead of emitting a bare
///   <c>"Object @ &lt;addr&gt;"</c>. Pins the consumer-side recovery
///   (<c>TryRecoverReferenceType</c> / <c>StrictObjectClassName</c>): the
///   strict VMT self-anchor check and the target-pointer-grid backward scan
///   that finds the instance base behind a (possibly unaligned) interface-field
///   slot. The §6.36 id-collision that makes a BARE evaluate hit this recovery
///   is Test.Lib-only (DebugTarget's small registry never collides), so the
///   always-reachable type=object route is what pins the recovery here.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateInterfaceLocalNamesImplementor;
begin
  DoTestMcpEvaluateInterfaceLocalNamesImplementor(False);
end;

{$IFDEF CPUX64}
procedure TMcpServerTests.TestMcpEvaluateInterfaceLocalNamesImplementor64;
begin
  DoTestMcpEvaluateInterfaceLocalNamesImplementor(True);
end;
{$ENDIF}

procedure TMcpServerTests.DoTestMcpEvaluateInterfaceLocalNamesImplementor(AUse64Bit: Boolean);
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', AUse64Bit);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.IfaceProbe.pas', 65);
  try
    Line := Fixture.Eval('AIface', 'object');
    Assert.IsTrue(Line.Contains('TDbgRecoverableImpl'),
      'Interface parameter AIface (type=object) must name the implementing ' +
      'class TDbgRecoverableImpl via the §6.36 live recovery (walk the ' +
      'interface ref back to the instance VMT), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   IEEE 754 float field navigation. Sentinels are powers-of-2
///   sums (1.5 = 1 + 0.5, 2.25 = 2 + 0.25, 3.125 = 3 + 0.125)
///   so they're exactly representable in <c>Single</c>,
///   <c>Double</c> and <c>Extended</c> -- the round-trip from
///   source-level literal through IEEE 754 binary back through the
///   formatter must yield the literal string. The evaluator's
///   float formatters MUST use invariant FormatSettings (period
///   as decimal separator); otherwise the test fails on German
///   locale runtime which would emit "1,5" instead of "1.5".
/// </summary>
/// <remarks>
///   <c>Extended</c> is 80-bit (10 bytes) on Win32 and aliased to
///   <c>Double</c> (8 bytes) on Win64. The formatter must consult
///   the target architecture to decide whether to re-read 10 bytes
///   from the field address (Win32) or just consume the 8-byte
///   slot that GetLocals / the dotted walk already provides
///   (Win64).
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateFloatTypes;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    Line := Fixture.Eval('GGlobalFloats.FSingle', 'single');
    Assert.IsTrue(Line.Contains('1.5'),
      'GGlobalFloats.FSingle must equal 1.5, got: ' + Line);

    Line := Fixture.Eval('GGlobalFloats.FDouble', 'double');
    Assert.IsTrue(Line.Contains('2.25'),
      'GGlobalFloats.FDouble must equal 2.25, got: ' + Line);

    Line := Fixture.Eval('GGlobalFloats.FExtended', 'extended');
    Assert.IsTrue(Line.Contains('3.125'),
      'GGlobalFloats.FExtended must equal 3.125, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Auto-type-detection: when the <c>type</c> argument is omitted
///   from the <c>evaluate</c> request, the server picks the formatter
///   from the field's RSM-derived type id. Covers the major primitive
///   classes (Integer / Word / Double / string / class-pointer) plus
///   the existing structured-type fast-path (record / class), all
///   reachable through the same dispatch table the explicit-type
///   path uses.
/// </summary>
/// <remarks>
///   Each assertion compares the auto-detected output against the
///   explicit-type baseline so a regression in auto-detection cannot
///   silently fall through to a wrong-but-non-empty formatter.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetection;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // Integer (4-byte signed) — record-field path.
    Line := Fixture.EvalAuto('GGlobalMixed.FMixedInt');
    Assert.IsTrue(Line.Contains('-1583242847 (0xA1A1A1A1)'),
      'auto-detect must format GGlobalMixed.FMixedInt as int ' +
      '($A1A1A1A1 = -1583242847 with raw hex), got: ' + Line);

    // Word (2-byte, requires Member.Size width clamp).
    Line := Fixture.EvalAuto('GGlobalNarrow.NiWord');
    Assert.IsTrue(Line.Contains(': 1 (0x0001)"'),
      'auto-detect must format GGlobalNarrow.NiWord as int=1 (0x0001), got: ' + Line);

    // string (UnicodeString) — pointer with -4 length prefix.
    Line := Fixture.EvalAuto('GGlobalMixed.FMixedStr');
    Assert.IsTrue(Line.Contains('Mixed-A3'),
      'auto-detect must format GGlobalMixed.FMixedStr as string ' +
      '"Mixed-A3", got: ' + Line);

    // Double — IEEE 754 64-bit.
    Line := Fixture.EvalAuto('GGlobalFloats.FDouble');
    Assert.IsTrue(Line.Contains('2.25'),
      'auto-detect must format GGlobalFloats.FDouble as double=2.25, got: ' + Line);

    // class instance pointer — VMT walk yields "ClassName @ HexAddr".
    Line := Fixture.EvalAuto('GGlobalOuter');
    Assert.IsTrue(Line.Contains('TOuter @ '),
      'auto-detect must format GGlobalOuter as object "TOuter @ <hex>", got: ' + Line);

    // Dotted class-typed terminal field — terminal Member.TypeIdx must
    // resolve through the RSM-id class registry. Without that path,
    // real-world dotted walks like "Self.FNotification" never get a
    // formatter assigned and surface as "Failed to evaluate".
    Line := Fixture.EvalAuto('GGlobalOuter.FOuterInner');
    Assert.IsTrue(Line.Contains('TInner @ '),
      'auto-detect must format GGlobalOuter.FOuterInner as object "TInner @ <hex>", got: ' + Line);

    // Whole-name global typed as an RTL-defined class (TStringList lives
    // in System.Classes, not in the program's own RSM type-registry).
    // The previous Path 4 (FindGlobalTypeIdx -> registry) misses these
    // because RTL types aren't registered there. The class-pointer
    // probe fallback recovers them by reading the VMT classname --
    // same mechanism that fixes "Application" / "Self.<RtlField>".
    Line := Fixture.EvalAuto('GGlobalObject');
    Assert.IsTrue(Line.Contains('TStringList @ '),
      'auto-detect must format GGlobalObject as object "TStringList @ <hex>", got: ' + Line);

    // Nil class pointer: the slot's content cannot tell "nil object"
    // from "Integer 0", but the variable's declaration can -- its type
    // index is the import "TObject", a class (DPT.Rsm.Format.md §4.17
    // "Type index"). It is shown as a nil object; before, the probe of
    // the content declined and asked for an explicit type.
    Line := Fixture.EvalAuto('GGlobalNilObject');
    Assert.IsTrue(Line.Contains('(object)') and Line.Contains('nil'),
      'a nil class global must be shown as a nil object by its ' +
      'declared type, got: ' + Line);
    Assert.IsFalse(Line.Contains('Failed to evaluate'),
      'a nil class global must not fail, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Auto-type-detection coverage for the primitive types the
///   smaller test (<c>TestMcpEvaluateAutoTypeDetection</c>) didn't
///   exercise: AnsiString, WideString, ShortString, Boolean, and
///   Currency. Each ID needs an entry in
///   <c>FPrimitiveTypeFormatters</c>; missing IDs surface here as a
///   "Failed to evaluate variable" error.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionMoreTypes;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    Line := Fixture.EvalAuto('GGlobalPrim.FAnsi');
    Assert.IsTrue(Line.Contains('Prim-Ansi'),
      'auto-detect must format FAnsi as ansistring "Prim-Ansi", got: ' + Line);

    Line := Fixture.EvalAuto('GGlobalPrim.FWide');
    Assert.IsTrue(Line.Contains('Prim-Wide'),
      'auto-detect must format FWide as widestring "Prim-Wide", got: ' + Line);

    Line := Fixture.EvalAuto('GGlobalPrim.FShort');
    Assert.IsTrue(Line.Contains('Prim-Short'),
      'auto-detect must format FShort as shortstring "Prim-Short", got: ' + Line);

    Line := Fixture.EvalAuto('GGlobalPrim.FBool');
    Assert.IsTrue(Line.Contains('True'),
      'auto-detect must format FBool as bool "True", got: ' + Line);

    Line := Fixture.EvalAuto('GGlobalPrim.FCurr');
    Assert.IsTrue(Line.Contains('1234.5678'),
      'auto-detect must format FCurr as currency "1234.5678", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Auto-type-detection for matched local variables at a paused
///   breakpoint. Requires <c>TLocalVar</c> to carry the RSM-derived
///   <c>TypeIdx</c> so <c>AutoDetectFormatterName</c> can route via
///   <c>FPrimitiveTypeFormatters</c> for primitive-typed locals.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionForLocal;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  // Line 45 is the breakpoint inside LocalsProcedure where LocalA,
  // LocalB, LocalString and LocalShort hold their assigned values.
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 45);
  try
    Line := Fixture.EvalAuto('LocalA');
    Assert.IsTrue(Line.Contains('305419896'),
      'auto-detect must format LocalA as int ($12345678 = 305419896), got: ' + Line);

    Line := Fixture.EvalAuto('LocalString');
    Assert.IsTrue(Line.Contains('Hello Local'),
      'auto-detect must format LocalString as string, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Auto-type-detection for whole-name primitive globals (not
///   reached via a dotted path). Requires the
///   <c>FindGlobalTypeIdx</c> raw 2-byte id to also map through
///   <c>FPrimitiveTypeFormatters</c> -- not just the class-id case
///   covered by the smaller test.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionForGlobal;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    // GGlobalInt is set to $11223344 in main BEFORE TargetProcedure
    // runs and reaches the BP, so the post-init value is observable.
    Line := Fixture.EvalAuto('GGlobalInt');
    Assert.IsTrue(Line.Contains('287454020'),
      'auto-detect must format GGlobalInt as int ($11223344 = 287454020), got: ' + Line);

    Line := Fixture.EvalAuto('GGlobalString');
    Assert.IsTrue(Line.Contains('Hello Global'),
      'auto-detect must format GGlobalString as string, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Asking for an inline-record terminal without an explicit type
///   has no sensible single-value answer. The server must surface a
///   helpful message that points the caller at sub-navigation
///   (.FieldName), not silently print zeroes or fall through to a
///   bogus formatter.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionRecordTerminal;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 15);
  try
    Line := Fixture.EvalAuto('GGlobalFloats');
    Assert.IsTrue(Line.Contains('record') and Line.Contains('TFloats'),
      'auto-detect on a record terminal must report the record type ' +
      'and suggest sub-navigation, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Auto-type-detection on a class-typed terminal field reached via a
///   register-passed Self. Mirrors the shape that real-world VCL code
///   uses constantly: <c>FormShow</c> referencing <c>Self.FNotification</c>
///   etc. The whole-name Self case is already covered elsewhere; this
///   exercises the DOTTED variant where the LAST hop's
///   <c>Member.TypeIdx</c> drives the formatter pick.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionSelfDottedClassField;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  // Line 250 is inside TClassFieldHost.TouchSelf with Self live in the
  // first register slot. GGlobalClassHost.FHostNested points at a TInner
  // (program-defined class). FHostRtlList points at a TStringList
  // (RTL-defined class) -- different RSM namespace, exercises the
  // cross-unit class-id resolution that VCL forms hit constantly.
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 250);
  try
    Line := Fixture.EvalAuto('Self.FHostNested');
    Assert.IsTrue(Line.Contains('TInner @ '),
      'auto-detect on Self.<ProgramClassField> must format as object ' +
      '"TInner @ <hex>", got: ' + Line);

    // Sanity: explicit type=object must succeed so the failure surface
    // below is isolated to auto-detect, not field resolution.
    Line := Fixture.Eval('Self.FHostRtlList', 'object');
    Assert.IsTrue(Line.Contains('TStringList @ '),
      'explicit type=object on Self.<RtlClassField> must work, got: ' + Line);

    Line := Fixture.EvalAuto('Self.FHostRtlList');
    Assert.IsTrue(Line.Contains('TStringList @ '),
      'auto-detect on Self.<RtlClassField> must format as object ' +
      '"TStringList @ <hex>", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Auto-type-detection on enum-typed variables and fields. The
///   expected output shape is "Identifier (Ordinal)" -- the human-
///   readable enum name with the numeric ordinal in parens, so the
///   caller doesn't lose access to the underlying byte value.
/// </summary>
/// <remarks>
///   Three slots, all initialised in <c>EnumProbeProcedure</c> at
///   line 271:
///   <list type="bullet">
///     <item><c>LocalLight</c> = <c>lsYellow</c> (ord 1) -- local on
///       BP stack.</item>
///     <item><c>GGlobalLight</c> = <c>lsGreen</c> (ord 2) -- module
///       global with an initialiser.</item>
///     <item><c>GGlobalEnumRec.FLight</c> = <c>lsRed</c> (ord 0) --
///       enum field reached via record-dotted navigation.</item>
///   </list>
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionEnum;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 281);
  try
    Line := Fixture.EvalAuto('LocalLight');
    Assert.IsTrue(Line.Contains('lsYellow') and Line.Contains('(1)'),
      'auto-detect on enum local must format as "lsYellow (1)", got: ' + Line);

    Line := Fixture.EvalAuto('GGlobalLight');
    Assert.IsTrue(Line.Contains('lsGreen') and Line.Contains('(2)'),
      'auto-detect on enum global must format as "lsGreen (2)", got: ' + Line);

    Line := Fixture.EvalAuto('GGlobalEnumRec.FLight');
    Assert.IsTrue(Line.Contains('lsRed') and Line.Contains('(0)'),
      'auto-detect on dotted enum field must format as "lsRed (0)", got: ' + Line);

    // Cross-unit enum field via Self/dotted navigation. The field
    // name follows Delphi convention F<TypeWithoutT>, so the
    // name-based enum resolver infers the type as TThreadPriority
    // (declared in System.Classes) and auto-detects the value.
    Line := Fixture.EvalAuto('GGlobalThPriHost.FThreadPriority');
    Assert.IsTrue(Line.Contains('tpHigher') and Line.Contains('(4)'),
      'auto-detect on cross-unit enum field via name convention must ' +
      'format as "tpHigher (4)", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Positive regression coverage for enum-typed terminal fields
///   reached via a LOCAL record (the global-record case is covered
///   by <see cref="TestMcpEvaluateAutoTypeDetectionEnum"/>). Both a
///   plain <c>TEnumHostRec</c> and a <c>packed record</c> variant
///   are probed with <c>FLight = lsRed</c> (ordinal 0 -- the first
///   enum element) so a future regression in
///   <c>AutoDetectFormatterName</c>'s enum routing for ordinal 0
///   trips here. The companion test
///   <see cref="TestMcpEvaluateAutoTypeDetectionEnumInVariantCase"/>
///   covers the variant-case nested-record path.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionEnumOnLocalRecord;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 281);
  try
    Line := Fixture.EvalAuto('LocalEnumRec.FLight');
    Assert.IsTrue(Line.Contains('lsRed') and Line.Contains('(0)'),
      'auto-detect on enum field of LOCAL record (ordinal 0) must format ' +
      'as "lsRed (0)", got: ' + Line);

    Line := Fixture.EvalAuto('LocalEnumRecPacked.FLight');
    Assert.IsTrue(Line.Contains('lsRed') and Line.Contains('(0)'),
      'auto-detect on enum field of LOCAL packed record (ordinal 0) must ' +
      'format as "lsRed (0)", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Regression coverage for the dotted-walk's record-local
///   priming: a LOCAL of a record type with a nested record in a
///   variant case must walk through the variant-case overlay's
///   declared offset. Mirrors the TFW shape where
///   <c>UserKonsOutlook.SyncStatus</c> is an enum field on a
///   packed record sitting in a variant case
///   <c>5: (Outlook: TUserKonsOutlook)</c> of <c>TUserKons</c>.
/// </summary>
/// <remarks>
///   The reproducer in <c>DebugTarget</c> uses
///   <c>TEnumVariantHost</c>:
///   <code>
///     TEnumVariantHost = packed record
///       FTag: Integer;
///       case Integer of
///         0: (FFlag1: Boolean);
///         5: (FInner: TEnumHostRec);
///     end;
///   </code>
///   The probe sets <c>LocalVariantHost.FInner.FLight := lsRed</c>
///   (ordinal 0). Before the dotted-walk priming was extended to
///   handle local record types via <c>FindStructByTypeIdx</c>, the
///   first hop tried class semantics on <c>LocalVariantHost</c>
///   and returned <c>"&lt;unknown&gt; (&lt;garbage&gt;)"</c>.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateAutoTypeDetectionEnumInVariantCase;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 281);
  try
    Line := Fixture.EvalAuto('LocalVariantHost.FInner.FLight');
    Assert.IsTrue(Line.Contains('lsRed') and Line.Contains('(0)'),
      'auto-detect on enum field of variant-case nested record ' +
      '(ordinal 0) must format as "lsRed (0)", got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Regression coverage for the TFW
///   <c>UserKonsOutlook.SyncDirection</c> misroute. The field
///   <c>SyncDirection : TFieldStatusKind</c> sits at record offset
///   771 -- well past the 256-byte boundary where the compiler
///   switches the <c>$2C</c> field record's body shape to a
///   two-byte separator between the field's type id and the
///   <c>$9C $01</c> reference marker. Until the Format-A linker
///   learned the long-separator shape, fields past that boundary
///   arrived with <c>Member.PrimitiveTypeId = 0</c>; auto-detect
///   then fell through to the name-based fallback and resolved
///   <c>T+"SyncDirection" = "TSyncDirection"</c> (a red-herring
///   enum anchored by <c>GSyncDirectionAnchor</c>), returning the
///   wrong enum's <c>sdBeta (1)</c> instead of <c>fskDraft (1)</c>.
/// </summary>
/// <remarks>
///   With the long-separator branch in place, the field's
///   <c>PrimitiveTypeId</c> carries the real
///   <c>TFieldStatusKind</c> id and Path 1 of
///   <c>AutoDetectFormatterName</c> resolves directly to the
///   correct constant.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateEnumNameClashPicksWrongType;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 430);
  try
    Line := Fixture.EvalAuto('GFieldHost.SyncDirection');
    Assert.IsTrue(Line.Contains('fskDraft') and Line.Contains('(1)'),
      'auto-detect on enum-typed record field whose name clashes ' +
      'with a registered foreign enum (TSyncDirection) must format ' +
      'as "fskDraft (1)" -- the field''s ACTUAL TFieldStatusKind ' +
      'constant, not TSyncDirection''s "sdBeta" -- got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Regression coverage for the TFW
///   <c>UserKonsOutlook.SyncStatus</c> failure. Same long-separator
///   shape as the <c>SyncDirection</c> sibling, but the field
///   name <c>SyncStatus</c> has no <c>T+Name</c> match in the
///   registry (<c>TSyncStatus</c> is intentionally absent). Before
///   the linker fix, this would fall through every auto-detect
///   path and end at the "no RSM type metadata" hint; with the
///   long-separator branch in place, the field's
///   <c>TFieldUnregKind</c> id reaches
///   <c>AutoDetectFormatterName</c> Path 1 directly and the
///   formatter returns <c>fukActive (1)</c>.
/// </summary>
procedure TMcpServerTests.TestMcpEvaluateEnumWithoutNameMatchFails;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 430);
  try
    Line := Fixture.EvalAuto('GFieldHost.SyncStatus');
    Assert.IsTrue(Line.Contains('fukActive') and Line.Contains('(1)'),
      'auto-detect on enum-typed record field whose name has no ' +
      'T+Name match (TSyncStatus is NOT registered) must still ' +
      'format as "fukActive (1)" via the field''s declared ' +
      'TFieldUnregKind type, got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Three units (DebugTarget.EnumAlpha / .EnumBeta / .EnumGamma)
///   declare the SAME type name <c>TStatus</c> with different
///   element prefixes (sa / sb / sc). DebugTarget.dpr pulls all
///   three into the same compile unit; the auto-detect path must
///   pick the right unit's enum for each variable based on the
///   variable's STORED type id, not on the name-keyed registry
///   which collapses last-wins for shared type names.
/// </summary>
/// <remarks>
///   Four variables initialised in <c>CrossUnitEnumProbe</c> at
///   line 372:
///   <list type="bullet">
///     <item><c>GStatusAlpha</c> = <c>saRunning</c> (ord 1) -- declared
///       with the fully-qualified type <c>DebugTarget.EnumAlpha.TStatus</c>.</item>
///     <item><c>GStatusBeta</c> = <c>sbStopped</c> (ord 2) -- fully
///       qualified to <c>DebugTarget.EnumBeta.TStatus</c>.</item>
///     <item><c>GStatusGamma</c> = <c>scInit</c> (ord 0) -- fully
///       qualified to <c>DebugTarget.EnumGamma.TStatus</c>.</item>
///     <item><c>GStatusUnq</c> = <c>scWorking</c> (ord 1) -- declared
///       with the UNQUALIFIED <c>TStatus</c>; Delphi's uses-order
///       picks Gamma (the last unit).</item>
///   </list>
///
///   Resolved end-to-end via the <c>$03</c> ENUM_DEF record parser
///   (added to <c>DPT.Rsm.Scanner</c>): each (unit, type) pair gets
///   its OWN entry in <c>TRsmReader.EnumDefs</c>, so three sibling
///   units declaring <c>TStatus</c> produce three distinct entries
///   instead of collapsing last-wins. The auto-detect path in
///   <c>TDebugger</c> resolves each global through its type number in
///   the numbering of the unit the global stands in: the number leads
///   to the import of the declaring unit, whose own tables name the
///   elements. The variable's name plays no part; <c>GStatusUnq</c>
///   gets Gamma's <c>TStatus</c> because that is the type the compiler
///   bound (uses-order "last wins").
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateCrossUnitEnumWithSameTypeName;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 372);
  try
    // GStatusAlpha: TStatus from EnumAlpha (contiguous 0..2). saRunning = ord 1.
    Line := Fixture.EvalAuto('GStatusAlpha');
    Assert.IsTrue(Line.Contains('saRunning') and Line.Contains('(1)'),
      'GStatusAlpha must format as "saRunning (1)" (DebugTarget.EnumAlpha.TStatus, contiguous), got: ' + Line);

    // GStatusBeta: TStatus from EnumBeta declared sparse
    // (sbIdle = 1, sbActive = 5, sbStopped = 10). sbStopped's explicit ordinal is 10.
    Line := Fixture.EvalAuto('GStatusBeta');
    Assert.IsTrue(Line.Contains('sbStopped') and Line.Contains('(10)'),
      'GStatusBeta must format as "sbStopped (10)" (DebugTarget.EnumBeta.TStatus, sparse), got: ' + Line);

    // GStatusGamma: TStatus from EnumGamma sparse
    // (scInit = 7, scWorking = 13, scComplete = 100). scInit's explicit ordinal is 7.
    Line := Fixture.EvalAuto('GStatusGamma');
    Assert.IsTrue(Line.Contains('scInit') and Line.Contains('(7)'),
      'GStatusGamma must format as "scInit (7)" (DebugTarget.EnumGamma.TStatus, sparse), got: ' + Line);

    // GStatusUnq: unqualified TStatus picks Gamma via uses-order
    // last-wins. scWorking's explicit ordinal in Gamma is 13.
    Line := Fixture.EvalAuto('GStatusUnq');
    Assert.IsTrue(Line.Contains('scWorking') and Line.Contains('(13)'),
      'GStatusUnq must format as "scWorking (13)" (uses-order last wins -> Gamma.TStatus, sparse), got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

/// <summary>
///   Pin for "the variable's type decides, not its name".
///   <c>GStatusToggle</c> is declared with the fully-qualified type
///   <c>DebugTarget.EnumAlpha.TStatus</c> and initialised to
///   <c>saRunning</c> (ord 1) -- so a correct resolution must return
///   <c>saRunning (1)</c>. Its name ends in "Toggle", which matches
///   none of the units (Alpha / Beta / Gamma): a resolver that guesses
///   the unit from the variable name picks the wrong <c>TStatus</c>.
/// </summary>
/// <remarks>
///   Resolved through the variable's type number in the numbering of
///   its unit, which leads to the import of
///   <c>DebugTarget.EnumAlpha</c> and that unit's element table.
/// </remarks>
procedure TMcpServerTests.TestMcpEvaluateCrossUnitEnumWithoutUnitSuffixHint;
var
  Fixture: TMcpEvalFixture;
  ExePath: String;
  Line   : String;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  Fixture := TMcpEvalFixture.CreateAtBreakpoint(
    ExePath, ChangeFileExt(ExePath, '.map'), 'DebugTarget.dpr', 372);
  try
    Line := Fixture.EvalAuto('GStatusToggle');
    Assert.IsTrue(Line.Contains('saRunning') and Line.Contains('(1)'),
      'GStatusToggle must format as "saRunning (1)" -- the variable is ' +
      'declared with DebugTarget.EnumAlpha.TStatus, so its actual unit ' +
      'is Alpha regardless of the variable name lacking an "Alpha" suffix. ' +
      'A correct resolver bridges variable typeId -> primary directly, ' +
      'not via a name-suffix heuristic. Got: ' + Line);
  finally
    Fixture.Free;
  end;
end;

procedure TMcpServerTests.TestMcpStartSessionWithoutMapAndPendingBreakpoint;
var
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  TempPath    : String;
  StartLine   : String;
begin
  // When the user has queued breakpoints but the executable ships without
  // a .map file, the start-session response must explain BOTH facts: the
  // missing map (root cause) AND the breakpoints that won't trigger as a
  // consequence. Previously the unresolved-breakpoints warning hid the
  // missing-map message, leaving the AI agent guessing at the root cause.
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  TempPath := ChangeFileExt(ExePath, Format('.NoMapBP.%d.exe', [GetTickCount]));
  TFile.Copy(ExePath, TempPath, True);
  try
    InputReader := TStringTextReader.Create(
      '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "' +
        StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll]) + '"}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "terminate_debug_session", "arguments": {}}}');

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(nil, InputReader, OutputWriter);
    Server.ProjectBuilder := TStubProjectBuilder.Create(TempPath);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_breakpoint (queued as pending, no resolution yet)
      Server.RunOnce; // start_debug_session (background build)
      Server.RunOnce; // wait_until_paused -> launch; combined warning surfaces here

      StartLine := OutputWriter.GetLine(3);
      Assert.IsTrue(StartLine.Contains('No .map file found'),
        'Missing-map warning must appear even when breakpoints are pending: ' + StartLine);
      Assert.IsTrue(StartLine.Contains('DebugTarget.dpr:15'),
        'Pending unresolvable breakpoint must be listed: ' + StartLine);
      Assert.IsTrue(StartLine.Contains('will not trigger'),
        'Consequence must be stated explicitly: ' + StartLine);

      Server.RunOnce; // terminate
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    if FileExists(TempPath) then
    begin
      Sleep(100);
      try TFile.Delete(TempPath); except end;
    end;
  end;
end;

procedure TMcpServerTests.TestMcpSetBreakpointWithoutMapHintsAtMissingMap;
var
  Server      : TMcpServer;
  InputReader : TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath     : String;
  TempPath    : String;
  ErrorLine   : String;
begin
  // After the session is started against a no-.map binary, calling
  // set_breakpoint must point the AI agent at the missing .map as the
  // most likely cause - rather than vaguely suggesting to "verify unit
  // names and line numbers" - because that is the actionable fix.
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  TempPath := ChangeFileExt(ExePath, Format('.NoMapSB.%d.exe', [GetTickCount]));
  TFile.Copy(ExePath, TempPath, True);
  try
    InputReader := TStringTextReader.Create(
      '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "' +
        StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll]) + '"}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 15}}}' + sLineBreak +
      '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "terminate_debug_session", "arguments": {}}}');

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(nil, InputReader, OutputWriter);
    Server.ProjectBuilder := TStubProjectBuilder.Create(TempPath);
    try
      Server.RunOnce; // init
      Server.RunOnce; // start_debug_session (background build)
      Server.RunOnce; // wait_until_paused -> launch against the map-less copy
      Server.RunOnce; // set_breakpoint (must error with map-missing hint)

      ErrorLine := OutputWriter.GetLine(3);
      Assert.IsTrue(ErrorLine.Contains('Could not resolve address'),
        'Generic resolution-failure message expected: ' + ErrorLine);
      Assert.IsTrue(ErrorLine.Contains('No .map file'),
        'Hint must explicitly call out the missing .map file: ' + ErrorLine);
      Assert.IsTrue(ErrorLine.Contains('DCC_MapFile=3'),
        'Hint must mention the actionable rebuild parameter: ' + ErrorLine);

      Server.RunOnce; // terminate
    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    if FileExists(TempPath) then
    begin
      Sleep(100);
      try TFile.Delete(TempPath); except end;
    end;
  end;
end;

procedure TMcpServerTests.TestMcpWaitUntilPaused;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "DebugTarget.dpr", "line": 19}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_bp
      Server.RunOnce; // continue (async)

      // Wait for breakpoint notification
      WaitForOutput(OutputWriter, 4);
      Assert.IsTrue(OutputWriter.GetLine(3).Contains('notifications/stopped'), 'Expected stopped notification after continue');

      // step_into (async)
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "step_into", "arguments": {}}}');
      Server.RunOnce;
      
      var StepRespFound := False;
      for var I := OutputWriter.GetCount - 1 downto 0 do
      begin
        if OutputWriter.GetLine(I).Contains('"id": 4') or OutputWriter.GetLine(I).Contains('"id":"4"') or OutputWriter.GetLine(I).Contains('"id":4') then
        begin
          Assert.IsTrue(OutputWriter.GetLine(I).Contains('Stepping into'), 'Step into should return immediately');
          StepRespFound := True;
          Break;
        end;
      end;
      Assert.IsTrue(StepRespFound, 'step_into response not found');

      // Call wait_until_paused. It should block until the step finishes.
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 5000}}}');
      Server.RunOnce;
      
      // We expect the debugger notification(s) and the wait_until_paused response.
      WaitForOutput(OutputWriter, 7);
      
      // Verify wait_until_paused returns paused state.
      // Since notifications and sampling requests can vary in count, scan the output
      // from the end to find the actual response to the wait_until_paused (id=5) call.
      // We must avoid matching sampling requests which also might contain an "id" property.

      var WaitResponse := '';      var LJSON: TJSONObject;
      for var I := OutputWriter.GetCount - 1 downto 0 do
      begin
        var Line := OutputWriter.GetLine(I);
        // Only consider lines that look like a valid response to id=5
        if (Line.Contains('"id":"5"') or Line.Contains('"id": 5') or Line.Contains('"id":5')) then
        begin
          LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
          if Assigned(LJSON) then
          begin
            try
              // Responses to tools/call contain a 'result' object for successful calls
              if Assigned(LJSON.GetValue('result')) and not Assigned(LJSON.GetValue('method')) then
              begin
                WaitResponse := Line;
                Break;
              end;
            finally
              LJSON.Free;
            end;
          end;
        end;
      end;
      
      Assert.IsNotEmpty(WaitResponse, 'Could not find wait_until_paused response in output');
      Assert.IsTrue(WaitResponse.Contains('\"paused\"') or WaitResponse.Contains('"paused"'), 'wait_until_paused should return paused state: ' + WaitResponse);
      Assert.IsTrue(WaitResponse.Contains('DebugTarget'), 'wait_until_paused should contain unit name');

    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpIgnoredExceptions;
var
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
begin
  // We don't even need a running debugger process, we can just test the MCP list management
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    // 1. Check default list (should contain EAbort)
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "list_ignored_exceptions", "arguments": {}}}' + sLineBreak +
    // 2. Add an exception
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "EZeroDivide"}}}' + sLineBreak +
    // 3. Add another
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "EAccessViolation"}}}' + sLineBreak +
    // 4. Check list again (should have EAbort, EZeroDivide, EAccessViolation)
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "list_ignored_exceptions", "arguments": {}}}' + sLineBreak +
    // 5. Remove an exception
    '{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "unignore_exception", "arguments": {"class_name": "EZeroDivide"}}}' + sLineBreak +
    // 6. Check list again (EZeroDivide should be gone)
    '{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "list_ignored_exceptions", "arguments": {}}}');

  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  try
    Server.RunOnce; // init
    Assert.AreEqual(1, OutputWriter.GetCount);

    Server.RunOnce; // list defaults
    Assert.AreEqual(2, OutputWriter.GetCount);
    Assert.IsTrue(OutputWriter.GetLine(1).Contains('EAbort'), 'Default EAbort is missing');

    Server.RunOnce; // add EZeroDivide
    Assert.AreEqual(3, OutputWriter.GetCount);

    Server.RunOnce; // add EAccessViolation
    Assert.AreEqual(4, OutputWriter.GetCount);

    Server.RunOnce; // list after adds
    Assert.AreEqual(5, OutputWriter.GetCount);
    Assert.IsTrue(OutputWriter.GetLine(4).Contains('EAbort'), 'EAbort missing after adds');
    Assert.IsTrue(OutputWriter.GetLine(4).Contains('EZeroDivide'), 'EZeroDivide missing');
    Assert.IsTrue(OutputWriter.GetLine(4).Contains('EAccessViolation'), 'EAccessViolation missing');

    Server.RunOnce; // remove EZeroDivide
    Assert.AreEqual(6, OutputWriter.GetCount);

    Server.RunOnce; // list after removal
    Assert.AreEqual(7, OutputWriter.GetCount);
    Assert.IsTrue(OutputWriter.GetLine(6).Contains('EAbort'), 'EAbort missing after removal');
    Assert.IsFalse(OutputWriter.GetLine(6).Contains('EZeroDivide'), 'EZeroDivide should be removed');
    Assert.IsTrue(OutputWriter.GetLine(6).Contains('EAccessViolation'), 'EAccessViolation missing after removal');

  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

procedure TMcpServerTests.TestMcpMultiThreadedBreakpoints;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
  LJSON: TJSONObject;
  ResultObj: TJSONObject;
  ThreadId1, ThreadId2: Int64;
  I: Integer;
begin
  ExePath := ResolveTargetPath('MultiThreadTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // We set breakpoints on the lines we defined in MultiThreadTarget.dpr
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "MultiThreadTarget.dpr", "line": 29}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "MultiThreadTarget.dpr", "line": 40}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_breakpoint 1
      Server.RunOnce; // set_breakpoint 2
      Server.RunOnce; // continue (async)

      // Wait for the first breakpoint notification
      WaitForOutput(OutputWriter, 6);
      
      // Get state to read the first thread_id
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');
      Server.RunOnce;
      WaitForOutput(OutputWriter, 7);
      
      ThreadId1 := 0;
      for I := OutputWriter.GetCount - 1 downto 0 do
      begin
        var Line := OutputWriter.GetLine(I);
        if (Line.Contains('"id": 5') or Line.Contains('"id":"5"') or Line.Contains('"id":5')) and Line.Contains('"result"') then
        begin
          LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
          try
            ResultObj := LJSON.GetValue('result') as TJSONObject;
            if Assigned(ResultObj) then
            begin
              var ContentArr := ResultObj.GetValue('content') as TJSONArray;
              if Assigned(ContentArr) and (ContentArr.Count > 0) then
              begin
                var TextVal := (ContentArr.Items[0] as TJSONObject).GetValue('text').Value;
                var StateJSON := TJSONObject.ParseJSONValue(TextVal) as TJSONObject;
                try
                  ThreadId1 := (StateJSON.GetValue('thread_id') as TJSONNumber).AsInt64;
                finally
                  StateJSON.Free;
                end;
              end;
            end;
          finally
            LJSON.Free;
          end;
          if ThreadId1 > 0 then Break;
        end;
      end;
      
      Assert.IsTrue(ThreadId1 > 0, 'Thread ID 1 should be greater than 0. Last checked line: ' + OutputWriter.GetLine(OutputWriter.GetCount - 1));

      // Continue to hit the second breakpoint
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');
      Server.RunOnce;

      // Wait for the second breakpoint notification
      WaitForOutput(OutputWriter, 10);
      
      // Get state to read the second thread_id
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');
      Server.RunOnce;
      WaitForOutput(OutputWriter, 11);

      ThreadId2 := 0;
      for I := OutputWriter.GetCount - 1 downto 0 do
      begin
        var Line := OutputWriter.GetLine(I);
        if (Line.Contains('"id": 7') or Line.Contains('"id":"7"') or Line.Contains('"id":7')) and Line.Contains('"result"') then
        begin
          LJSON := TJSONObject.ParseJSONValue(Line) as TJSONObject;
          try
            ResultObj := LJSON.GetValue('result') as TJSONObject;
            if Assigned(ResultObj) then
            begin
              var ContentArr := ResultObj.GetValue('content') as TJSONArray;
              if Assigned(ContentArr) and (ContentArr.Count > 0) then
              begin
                var TextVal := (ContentArr.Items[0] as TJSONObject).GetValue('text').Value;
                var StateJSON := TJSONObject.ParseJSONValue(TextVal) as TJSONObject;
                try
                  ThreadId2 := (StateJSON.GetValue('thread_id') as TJSONNumber).AsInt64;
                finally
                  StateJSON.Free;
                end;
              end;
            end;
          finally
            LJSON.Free;
          end;
          if ThreadId2 > 0 then Break;
        end;
      end;

      Assert.IsTrue(ThreadId2 > 0, 'Thread ID 2 should be greater than 0');
      Assert.AreNotEqual(ThreadId1, ThreadId2, 'Breakpoints should be hit in different threads');

    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpListAndSwitchThreads;
var
  Debugger: TDebugger;
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
  LJSON, ResultObj, SwitchResult: TJSONObject;
  ThreadIds: TArray<Int64>;
  I: Integer;
  OtherThreadId: Int64;
  Arr: TJSONArray;
begin
  ExePath := ResolveTargetPath('MultiThreadTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "set_breakpoint", "arguments": {"unit": "MultiThreadTarget.dpr", "line": 29}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}');

  Debugger := TDebugger.Create;
  try
    Debugger.LoadMapFile(MapFile);
    Debugger.LoadDebugInfoFromExe(ExePath);
    TDebuggerThread.Create(Debugger, ExePath);

    OutputWriter := TStringTextWriter.Create;
    Server := TMcpServer.Create(Debugger, InputReader, OutputWriter);
    try
      Server.RunOnce; // init
      Server.RunOnce; // set_breakpoint
      Server.RunOnce; // continue (async)

      // Wait for breakpoint notification
      WaitForOutput(OutputWriter, 5);

      // Call list_threads
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "list_threads", "arguments": {}}}');
      Server.RunOnce;

      SetLength(ThreadIds, 0);
      for I := OutputWriter.GetCount - 1 downto 0 do
      begin
        if OutputWriter.GetLine(I).Contains('"id": 4') or OutputWriter.GetLine(I).Contains('"id":"4"') or OutputWriter.GetLine(I).Contains('"id":4') then
        begin
          LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(I)) as TJSONObject;
          try
            ResultObj := LJSON.GetValue('result') as TJSONObject;
            var ContentArr := ResultObj.GetValue('content') as TJSONArray;
            var TextVal := (ContentArr.Items[0] as TJSONObject).GetValue('text').Value;
            Arr := TJSONObject.ParseJSONValue(TextVal) as TJSONArray;
            try
              SetLength(ThreadIds, Arr.Count);
              for var J := 0 to Arr.Count - 1 do
                ThreadIds[J] := (Arr.Items[J] as TJSONNumber).AsInt64;
            finally
              Arr.Free;
            end;
          finally
            LJSON.Free;
          end;
          Break;
        end;
      end;

      Assert.IsTrue(Length(ThreadIds) > 1, 'Should list multiple active threads');

      // Pick a thread ID that is not the current one (Main vs Worker)
      OtherThreadId := 0;
      for I := 0 to High(ThreadIds) do
      begin
        if ThreadIds[I] <> Debugger.LastThreadId then
        begin
          OtherThreadId := ThreadIds[I];
          Break;
        end;
      end;
      Assert.IsTrue(OtherThreadId > 0, 'Could not find another thread to switch to');

      // Call switch_thread
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "switch_thread", "arguments": {"thread_id": ' + IntToStr(OtherThreadId) + '}}}');
      Server.RunOnce;

      // Verify switch was successful
      SwitchResult := nil;
      for I := OutputWriter.GetCount - 1 downto 0 do
      begin
        if OutputWriter.GetLine(I).Contains('"id": 5') or OutputWriter.GetLine(I).Contains('"id":"5"') or OutputWriter.GetLine(I).Contains('"id":5') then
        begin
          SwitchResult := TJSONObject.ParseJSONValue(OutputWriter.GetLine(I)) as TJSONObject;
          Break;
        end;
      end;
      Assert.IsNotNull(SwitchResult, 'Expected switch_thread response');
      try
        Assert.IsFalse(SwitchResult.ToJSON.Contains('isError'), 'Switching thread should not return an error');
      finally
        SwitchResult.Free;
      end;

      // Get state to verify thread id changed
      InputReader.FLines.Add('{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "get_state", "arguments": {}}}');
      Server.RunOnce;
      
      var NewThreadId: Int64 := 0;
      for I := OutputWriter.GetCount - 1 downto 0 do
      begin
        if OutputWriter.GetLine(I).Contains('"id": 6') or OutputWriter.GetLine(I).Contains('"id":"6"') or OutputWriter.GetLine(I).Contains('"id":6') then
        begin
          LJSON := TJSONObject.ParseJSONValue(OutputWriter.GetLine(I)) as TJSONObject;
          try
            ResultObj := LJSON.GetValue('result') as TJSONObject;
            var ContentArr := ResultObj.GetValue('content') as TJSONArray;
            var TextVal := (ContentArr.Items[0] as TJSONObject).GetValue('text').Value;
            var StateJSON := TJSONObject.ParseJSONValue(TextVal) as TJSONObject;
            try
              NewThreadId := (StateJSON.GetValue('thread_id') as TJSONNumber).AsInt64;
            finally
              StateJSON.Free;
            end;
          finally
            LJSON.Free;
          end;
          Break;
        end;
      end;
      
      Assert.AreEqual(OtherThreadId, NewThreadId, 'Thread ID in state should match the switched thread ID');

    finally
      Server.Free;
      InputReader.Free;
      OutputWriter.Free;
    end;
  finally
    Debugger.Free;
  end;
end;

procedure TMcpServerTests.TestMcpMapFileUnlockAfterExit;
var
  Server: TMcpServer;
  InputReader: TStringTextReader;
  OutputWriter: TStringTextWriter;
  ExePath, MapFile: string;
  FileHandle: THandle;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  MapFile := ChangeFileExt(ExePath, '.map');

  // We test starting a debug session, continuing until exit, and then attempting to access the map file
  InputReader := TStringTextReader.Create(
    '{"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {"protocolVersion": "2024-11-05"}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": {"name": "ignore_exception", "arguments": {"class_name": "Exception"}}}' + sLineBreak +
    Format('{"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "start_debug_session", "arguments": {"project_file": "%s"}}}', [StringReplace(DebugTargetDProj, '\', '\\', [rfReplaceAll])]) + sLineBreak +
    '{"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 8000}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {"name": "continue", "arguments": {}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 6, "method": "tools/call", "params": {"name": "wait_until_paused", "arguments": {"timeout_ms": 5000}}}' + sLineBreak +
    '{"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "stop_debug_session", "arguments": {}}}');

  OutputWriter := TStringTextWriter.Create;
  Server := TMcpServer.Create(nil, InputReader, OutputWriter);
  Server.ProjectBuilder := TStubProjectBuilder.Create(ExePath);
  try
    Server.RunOnce; // init

    Server.RunOnce; // ignore_exception

    Server.RunOnce; // start_debug_session (background build)
    Assert.IsTrue(OutputWriter.GetLine(2).Contains('Build started'), 'Build should start');

    Server.RunOnce; // wait_until_paused -> launch (this will lock the map file)
    Assert.IsTrue(OutputWriter.GetLine(3).Contains('Debug session started'), 'Session should start');
    Assert.AreEqual(Ord(dsPaused), Ord(Server.State), 'State should be paused after the build');

    Server.RunOnce; // continue (let the program run and exit)

    Server.RunOnce; // wait_until_paused (will wait until the debugger catches the exit event)
    Assert.AreEqual(Ord(dsExited), Ord(Server.State), 'State should be exited');

    // Now call stop_debug_session (this should free the debugger and thus the map file)
    Server.RunOnce; // stop_debug_session
    Assert.AreEqual(Ord(dsNoSession), Ord(Server.State), 'State should be no_session after stopping');

    // Attempt to open the map file for writing (GENERIC_WRITE, share mode 0 to enforce exclusivity)
    // If it's locked by the TDebugger, this will fail.
    FileHandle := CreateFile(PChar(MapFile), GENERIC_WRITE, 0, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
    Assert.AreNotEqual(THandle(INVALID_HANDLE_VALUE), FileHandle, 'Map file is locked after debug session exit and stop_debug_session!');
    
    if FileHandle <> INVALID_HANDLE_VALUE then
      CloseHandle(FileHandle);

  finally
    Server.Free;
    InputReader.Free;
    OutputWriter.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TMcpServerTests);

end.
