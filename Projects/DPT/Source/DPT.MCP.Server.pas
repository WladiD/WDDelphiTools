// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.MCP.Server;

interface

uses

  Winapi.Windows,

  System.Classes,
  System.JSON,
  System.SyncObjs,
  System.Threading,

  mormot.core.collections,

  DPT.Build.Task,
  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Logger,
  DPT.MapFileParser,
  DPT.Types;

type

  // dsBuilding/dsBuildFailed model the async build phase that now precedes a
  // session: start_debug_session kicks off the project build on a background
  // task and returns immediately as "building"; wait_until_paused / get_state
  // drive the transition to "paused" (build OK -> launched) or "build_failed".
  TDebugState = (dsNoSession, dsPaused, dsRunning, dsExited, dsBuilding, dsBuildFailed);

  TMcpServer = class
  private
    FCurrentExePath    : String;
    /// Tracks whether the RSM load has completed for the current
    /// session. The load is kicked off in a background ITask by
    /// HandleStartDebugSession (as soon as we know the .rsm file
    /// exists) and runs in parallel with the user setting
    /// breakpoints / hitting the first stop. EnsureDebugInfoLoaded
    /// blocks on the task only if get_locals / evaluate arrive
    /// before it has finished; once flipped to True the task is
    /// gone and subsequent calls are no-ops.
    FDebugInfoLoaded   : Boolean;
    /// Background task that runs FDebugger.LoadDebugInfoFromExe.
    /// Lives from HandleStartDebugSession until either the user
    /// calls a tool that waits on it, or stop_debug_session /
    /// destruction joins it explicitly. nil whenever there is no
    /// .rsm sidecar.
    FRsmLoadTask       : ITask;
    FDebugger          : TDebugger;
    FExitRequest       : Boolean;
    FInputReader       : TTextReader;
    FOutputCursorAtLastResume: Integer;
    FOwnsDebugger      : Boolean;
    FOutputLock        : TCriticalSection;
    FOutputWriter      : TTextWriter;
    FPendingBreakpoints: IList<TBreakpoint>;
    FPendingIgnoredExceptions: IList<String>;
    FPendingUnignoredExceptions: IList<String>;
    FPendingIgnoredExceptionCodes: IList<Cardinal>;
    // Source of truth for the "break on native (non-Delphi) first-chance
    // exceptions" policy. Default True preserves the original behaviour.
    // Applied to FDebugger live and re-applied on session start.
    FBreakOnNativeFirstChance: Boolean;
    FState             : TDebugState;
    // --- async build phase (see TDebugState comment) -------------------
    // Injectable so tests can stub the compile away; the production builder
    // is created lazily from FDelphiVersion/FIsX64 on first real build.
    FBuilder           : IDptProjectBuilder;
    FDelphiVersion     : TDelphiVersion;
    FIsX64             : Boolean;
    FBuildTask         : ITask;
    FBuildResult       : TDptBuildResult;
    FBuildLog          : String;   // full captured build output (set by the task)
    FBuildError        : String;   // exception text if BuildProject raised
    FBuildArgs         : String;   // runtime arguments for the launched process
    FBuildOnlyIfChanged: Boolean;  // incremental build, unless sidecars demand a full one
    FBuildProjectFile  : String;
    FBuildConfig       : String;
    FBuildPlatform     : String;
    FBuildStartTick     : UInt64;
    FStartMessage      : String;   // rich "session started" text, surfaced on transition
    procedure ConnectDebuggerEvents;
    procedure DisconnectDebuggerEvents;
    function  GetBreakpointCount: Integer;
    function  MakeErrorResult(const AText: String): TJSONObject;
    function  MakeTextResult(const AText: String): TJSONObject;
    procedure ProcessMessage(const AMessage: String);
    function  RequireState(const AAllowed: Array of TDebugState; out AResult: TJSONObject): Boolean;
    function  CapturedOutputToJSONArray(const ALines: TArray<TCapturedOutputLine>): TJSONArray;
    procedure SendError(const AID: TJSONValue; ACode: Integer; const AMessage: String);
    procedure SendNotification(const AMethod: String; AParams: TJSONObject);
    procedure SendResponse(const AID: TJSONValue; AResult: TJSONObject);
    procedure SendSamplingRequest(const AText: String);
    procedure WriteOutput(const AJSON: String);
    procedure EnsureDebugInfoLoaded;
    procedure RunRsmLoad(const AExePath: String);
    procedure JoinRsmLoadTask;
    procedure LogDiag(const AMessage: String);
    // --- async build helpers -------------------------------------------
    function  ForcedDebugBuildArgs: String;
    function  SidecarsRequireFullBuild(const AExePath: String): Boolean;
    procedure StartBuildTask;
    procedure JoinBuildTask;
    /// <summary>
    ///   Advance the build phase if one is in flight: waits up to
    ///   <paramref name="ATimeoutMs"/> for the background build, then on
    ///   completion either launches the freshly built exe (-> dsPaused) or
    ///   records the failure (-> dsBuildFailed). A no-op outside dsBuilding.
    /// </summary>
    procedure PollBuild(ATimeoutMs: Cardinal);
    /// <summary>Launch the built executable and bring the session to its
    ///   entry-point pause; composes and stores FStartMessage.</summary>
    procedure LaunchBuiltExe;
    function  BuildLogTail(AMaxLines: Integer = 40): String;
  private // Tool handlers
    function HandleContinue(AParams: TJSONObject): TJSONObject;
    function HandleGetLocals(AParams: TJSONObject): TJSONObject;
    function HandleGetOutput(AParams: TJSONObject): TJSONObject;
    function HandleGetProcAsm(AParams: TJSONObject): TJSONObject;
    function HandleGetRegisters(AParams: TJSONObject): TJSONObject;
    function HandleGetStackMemory(AParams: TJSONObject): TJSONObject;
    function HandleGetStackSlots(AParams: TJSONObject): TJSONObject;
    function HandleGetStackTrace(AParams: TJSONObject): TJSONObject;
    function HandleGetState(AParams: TJSONObject): TJSONObject;
    function HandleIgnoreException(AParams: TJSONObject): TJSONObject;
    function HandleIgnoreExceptionCode(AParams: TJSONObject): TJSONObject;
    function HandleUnignoreExceptionCode(AParams: TJSONObject): TJSONObject;
    function HandleSetBreakOnNativeFirstChance(AParams: TJSONObject): TJSONObject;
    function HandleListBreakpoints(AParams: TJSONObject): TJSONObject;
    function HandleListIgnoredExceptions(AParams: TJSONObject): TJSONObject;
    function HandleListThreads(AParams: TJSONObject): TJSONObject;
    function HandleListTools(AParams: TJSONObject): TJSONObject;
    function HandleEvaluate(AParams: TJSONObject): TJSONObject;
    function HandleReadMemory(AParams: TJSONObject): TJSONObject;
    function HandleRemoveBreakpoint(AParams: TJSONObject): TJSONObject;
    function HandleSetBreakpoint(AParams: TJSONObject): TJSONObject;
    function HandleStartDebugSession(AParams: TJSONObject): TJSONObject;
    function HandleStepInto(AParams: TJSONObject): TJSONObject;
    function HandleStepOver(AParams: TJSONObject): TJSONObject;
    function HandleStopDebugSession(AParams: TJSONObject): TJSONObject;
    function HandleSwitchThread(AParams: TJSONObject): TJSONObject;
    function HandleTerminateDebugSession(AParams: TJSONObject): TJSONObject;
    function HandleUnignoreException(AParams: TJSONObject): TJSONObject;
    function HandleWaitUntilPaused(AParams: TJSONObject): TJSONObject;
  private // Event handler
    procedure DebuggerBreakpointHandler(ASender: TObject; ABreakpoint: TBreakpoint);
    procedure DebuggerExceptionHandler(ASender: TObject; const AExceptionRecord: TExceptionRecord; const AFirstChance: Boolean; var AHandled: Boolean);
    procedure DebuggerProcessExitHandler(ASender: TObject; AExitCode: DWORD);
    procedure DebuggerSteppedHandler(ASender: TObject; ABreakpoint: TBreakpoint);
  public
    constructor Create(ADebugger: TDebugger; AInput: TTextReader = nil; AOutput: TTextWriter = nil);
    destructor  Destroy; override;
    class function DescribeBreakpoint(const AUnit: String; ALine: Integer; const ARoutines: TArray<TMapLineRoutine>;
      AArmed: Integer): String; static;
    procedure Run;
    procedure RunOnce;
    /// <summary>Bind the Delphi installation used for the production build of
    ///   the .dproj passed to start_debug_session.</summary>
    procedure SetBuildContext(ADelphiVersion: TDelphiVersion; AIsX64: Boolean);
    property State: TDebugState read FState;
    /// <summary>Injectable build seam. Defaults to the production builder
    ///   (set lazily from SetBuildContext); tests assign a stub.</summary>
    property ProjectBuilder: IDptProjectBuilder read FBuilder write FBuilder;
  end;

implementation

uses

  System.Diagnostics,
  System.IOUtils,
  System.SysUtils,

  mormot.core.base,
  mormot.core.json,

  DPT.DProjAnalyzer,
  DPT.Utils;

const

  DEBUG_STATE_NAMES: Array[TDebugState] of String = (
    'no_session',   // dsNoSession
    'paused',       // dsPaused
    'running',      // dsRunning
    'exited',       // dsExited
    'building',     // dsBuilding
    'build_failed'  // dsBuildFailed
  );

{ TMcpServer }

constructor TMcpServer.Create(ADebugger: TDebugger; AInput: TTextReader; AOutput: TTextWriter);
begin
  inherited Create;
  FDebugger := ADebugger;
  FOwnsDebugger := False;
  FExitRequest := False;
  FInputReader := AInput;
  FOutputWriter := AOutput;
  FOutputLock := TCriticalSection.Create;
  FPendingBreakpoints := Collections.NewList<TBreakpoint>;
  FPendingIgnoredExceptions := Collections.NewList<String>;
  FPendingUnignoredExceptions := Collections.NewList<String>;
  FPendingIgnoredExceptionCodes := Collections.NewList<Cardinal>;
  // Default OFF -- see TDebugger.Create. First-chance native exceptions
  // are usually handled by the target's own SEH, so the debugger does not
  // stop on them by default (unhandled/second-chance native faults still
  // do); opt in with set_break_on_native_first_chance.
  FBreakOnNativeFirstChance := False;
  FDelphiVersion := dvUnknown;
  FIsX64 := False;

  if Assigned(FDebugger) then
  begin
    ConnectDebuggerEvents;
    FState := dsPaused;
  end
  else
    FState := dsNoSession;
end;

procedure TMcpServer.SetBuildContext(ADelphiVersion: TDelphiVersion; AIsX64: Boolean);
begin
  FDelphiVersion := ADelphiVersion;
  FIsX64 := AIsX64;
end;

destructor TMcpServer.Destroy;
begin
  JoinBuildTask;
  JoinRsmLoadTask;
  DisconnectDebuggerEvents;
  if FOwnsDebugger then
    FDebugger.Free;
  FOutputLock.Free;
  inherited Destroy;
end;

procedure TMcpServer.WriteOutput(const AJSON: String);
begin
  FOutputLock.Enter;
  try
    if Assigned(FOutputWriter) then
    begin
      FOutputWriter.WriteLine(AJSON);
      FOutputWriter.Flush;
    end
    else
    begin
      System.Write(AJSON + #13#10);
      System.Flush(System.Output);
    end;
  finally
    FOutputLock.Leave;
  end;
end;

procedure TMcpServer.SendResponse(const AID: TJSONValue; AResult: TJSONObject);
var
  Resp: TJSONObject;
begin
  Resp := TJSONObject.Create;
  try
    Resp.AddPair('jsonrpc', '2.0');
    if AID <> nil then
      Resp.AddPair('id', AID.Clone as TJSONValue);
    Resp.AddPair('result', AResult);
    WriteOutput(Resp.ToJSON);
  finally
    Resp.Free;
  end;
end;

procedure TMcpServer.SendError(const AID: TJSONValue; ACode: Integer; const AMessage: String);
var
  Err : TJSONObject;
  Resp: TJSONObject;
begin
  Resp := TJSONObject.Create;
  try
    Resp.AddPair('jsonrpc', '2.0');
    if AID <> nil then
      Resp.AddPair('id', AID.Clone as TJSONValue);

    Err := TJSONObject.Create;
    Err.AddPair('code', TJSONNumber.Create(ACode));
    Err.AddPair('message', AMessage);
    Resp.AddPair('error', Err);
    WriteOutput(Resp.ToJSON);
  finally
    Resp.Free;
  end;
end;

procedure TMcpServer.SendNotification(const AMethod: String; AParams: TJSONObject);
var
  Notif: TJSONObject;
begin
  Notif := TJSONObject.Create;
  try
    Notif.AddPair('jsonrpc', '2.0');
    Notif.AddPair('method', AMethod);
    Notif.AddPair('params', AParams);
    WriteOutput(Notif.ToJSON);
  finally
    Notif.Free;
  end;
end;

procedure TMcpServer.SendSamplingRequest(const AText: String);
var
  ContentObj: TJSONObject;
  IDStr     : String;
  MsgArr    : TJSONArray;
  MsgObj    : TJSONObject;
  Params    : TJSONObject;
  Req       : TJSONObject;
begin
  IDStr := 'smpl_' + IntToStr(GetTickCount);
  Req := TJSONObject.Create;
  try
    Req.AddPair('jsonrpc', '2.0');
    Req.AddPair('id', IDStr);
    Req.AddPair('method', 'sampling/createMessage');

    Params := TJSONObject.Create;
    MsgArr := TJSONArray.Create;
    MsgObj := TJSONObject.Create;
    MsgObj.AddPair('role', 'user');

    ContentObj := TJSONObject.Create;
    ContentObj.AddPair('type', 'text');
    ContentObj.AddPair('text', AText);

    MsgObj.AddPair('content', ContentObj);
    MsgArr.Add(MsgObj);

    Params.AddPair('messages', MsgArr);
    Params.AddPair('maxTokens', TJSONNumber.Create(1000));

    Req.AddPair('params', Params);
    WriteOutput(Req.ToJSON);
  finally
    Req.Free;
  end;
end;

function TMcpServer.MakeTextResult(const AText: String): TJSONObject;
var
  ContentArr: TJSONArray;
begin
  Result := TJSONObject.Create;
  ContentArr := TJSONArray.Create;
  ContentArr.Add(TJSONObject.Create.AddPair('type', 'text').AddPair('text', AText));
  Result.AddPair('content', ContentArr);
end;

function TMcpServer.MakeErrorResult(const AText: String): TJSONObject;
var
  ContentArr: TJSONArray;
begin
  Result := TJSONObject.Create;
  ContentArr := TJSONArray.Create;
  ContentArr.Add(TJSONObject.Create.AddPair('type', 'text').AddPair('text', AText));
  Result.AddPair('content', ContentArr);
  Result.AddPair('isError', TJSONBool.Create(True));
end;

function TMcpServer.RequireState(const AAllowed: Array of TDebugState; out AResult: TJSONObject): Boolean;
var
  S: TDebugState;
begin
  for S in AAllowed do
    if FState = S then
      Exit(True);

  AResult := MakeErrorResult(Format('Error: Invalid state "%s" for this operation.', [DEBUG_STATE_NAMES[FState]]));
  Result := False;
end;

function TMcpServer.GetBreakpointCount: Integer;
begin
  Result := FPendingBreakpoints.Count;
  if Assigned(FDebugger) then
    Result := Result + FDebugger.Breakpoints.Count;
end;

procedure TMcpServer.DebuggerBreakpointHandler(ASender: TObject; ABreakpoint: TBreakpoint);
var
  Msg   : String;
  Params: TJSONObject;
begin
  FState := dsPaused;
  Params := TJSONObject.Create;
  Params.AddPair('reason', 'breakpoint');
  if ABreakpoint <> nil then
  begin
    Params.AddPair('unit', ABreakpoint.UnitName);
    Params.AddPair('line', TJSONNumber.Create(ABreakpoint.LineNumber));
    Msg := Format('The debugger stopped at a breakpoint in %s line %d.', [ABreakpoint.UnitName, ABreakpoint.LineNumber]);
  end
  else
    Msg := 'The debugger stopped at a breakpoint.';

  SendNotification('notifications/stopped', Params);
  SendSamplingRequest(Msg);
end;

procedure TMcpServer.DebuggerSteppedHandler(ASender: TObject; ABreakpoint: TBreakpoint);
var
  Msg   : String;
  Params: TJSONObject;
begin
  FState := dsPaused;
  Params := TJSONObject.Create;
  Params.AddPair('reason', 'step');
  if ABreakpoint <> nil then
  begin
    Params.AddPair('unit', ABreakpoint.UnitName);
    Params.AddPair('line', TJSONNumber.Create(ABreakpoint.LineNumber));
    Msg := Format('The debugger stopped after a step in %s line %d.', [ABreakpoint.UnitName, ABreakpoint.LineNumber]);
  end
  else
    Msg := 'The debugger stopped after a step.';

  SendNotification('notifications/stopped', Params);
  SendSamplingRequest(Msg);
end;

procedure TMcpServer.DebuggerProcessExitHandler(ASender: TObject; AExitCode: DWORD);
var
  Params: TJSONObject;
begin
  FState := dsExited;
  Params := TJSONObject.Create;
  Params.AddPair('reason', 'exited');
  Params.AddPair('exitCode', TJSONNumber.Create(AExitCode));
  SendNotification('notifications/stopped', Params);
end;

procedure TMcpServer.DebuggerExceptionHandler(ASender: TObject; const AExceptionRecord: TExceptionRecord; const AFirstChance: Boolean; var AHandled: Boolean);
var
  Params: TJSONObject;
  Stack : TArray<TStackFrame>;
begin
  FState := dsPaused;
  Params := TJSONObject.Create;
  Params.AddPair('code', Format('%08x', [AExceptionRecord.ExceptionCode]));
  Params.AddPair('address', Format('%p', [AExceptionRecord.ExceptionAddress]));
  Params.AddPair('firstChance', TJSONBool.Create(AFirstChance));

  Stack := FDebugger.GetStackTrace(FDebugger.LastThreadHit);
  if Length(Stack) > 0 then
  begin
    Params.AddPair('unit', Stack[0].UnitName);
    Params.AddPair('line', TJSONNumber.Create(Stack[0].LineNumber));
    Params.AddPair('procedure', Stack[0].ProcedureName);
  end;

  SendNotification('notifications/debugger_exception', Params);
  AHandled := True;
end;

procedure TMcpServer.ConnectDebuggerEvents;
begin
  if Assigned(FDebugger) then
  begin
    FDebugger.OnException := DebuggerExceptionHandler;
    FDebugger.OnBreakpoint := DebuggerBreakpointHandler;
    FDebugger.OnStepped := DebuggerSteppedHandler;
    FDebugger.OnProcessExit := DebuggerProcessExitHandler;
  end;
end;

procedure TMcpServer.DisconnectDebuggerEvents;
begin
  if Assigned(FDebugger) then
  begin
    FDebugger.OnException := nil;
    FDebugger.OnBreakpoint := nil;
    FDebugger.OnStepped := nil;
    FDebugger.OnProcessExit := nil;
  end;
end;

procedure TMcpServer.ProcessMessage(const AMessage: String);
var
  ID       : TJSONValue;
  JSON     : TJSONObject;
  Method   : String;
  MethodVal: TJSONValue;
  Params   : TJSONObject;
  ResultObj: TJSONObject;
begin
  try
    JSON := TJSONObject.ParseJSONValue(AMessage) as TJSONObject;
    if JSON = nil then
      Exit;
    try
      ID := JSON.GetValue('id');
      MethodVal := JSON.GetValue('method');
      if MethodVal = nil then
        Exit;
      Method := MethodVal.Value;
      Params := JSON.GetValue('params') as TJSONObject;

      if Method = 'initialize' then
      begin
        ResultObj := TJSONObject.Create;
        ResultObj.AddPair('protocolVersion', '2024-11-05');
        var CapObj := TJSONObject.Create;
        CapObj.AddPair('tools', TJSONObject.Create);
        ResultObj.AddPair('capabilities', CapObj);
        ResultObj.AddPair('serverInfo', TJSONObject.Create.AddPair('name', 'DPT-Debugger').AddPair('version', '1.1.0'));
        ResultObj.AddPair('instructions',
          'DPT-Debugger - a hardware-breakpoint debugger for Delphi Win32/Win64 executables built with a .map file.' + sLineBreak +
          sLineBreak +
          'State model: no_session -> building -> paused <-> running -> exited (building -> build_failed on a failed compile). Most inspection tools require "paused".' + sLineBreak +
          sLineBreak +
          'Typical workflow:' + sLineBreak +
          '  1. set_breakpoint(unit, line) - max 4 hardware breakpoints; can be queued before/during a session build.' + sLineBreak +
          '  2. start_debug_session(project_file) - builds the .dproj (forced .map/.rsm/.tds switches) in the background; returns immediately as "building".' + sLineBreak +
          '  3. wait_until_paused - poll until "paused" (build OK + launched at entry point) or "build_failed"; then continue / step_into / step_over (each also followed by wait_until_paused).' + sLineBreak +
          '  4. Inspect at a pause: get_stack_trace, get_registers, get_locals (named locals from the .rsm sidecar, preferred), get_stack_slots (heuristic fallback), read_memory, read_global_variable.' + sLineBreak +
          '     Output (Writeln/stderr/OutputDebugString) of the target is auto-attached to wait_until_paused/get_state as "recent_output" (only what was emitted since the last continue/step). Use get_output when you need older context than that delta.' + sLineBreak +
          '  5. stop_debug_session (detach) or terminate_debug_session (kill).' + sLineBreak +
          sLineBreak +
          'Addresses: hex without "0x" prefix; addresses from get_stack_trace / get_registers can be pasted directly into read_memory.' + sLineBreak +
          sLineBreak +
          'Architecture: x86 targets expose 32-bit e-registers; x64 targets expose 64-bit r-registers including r8-r15. Check the "arch" field in get_registers. Disassembly (get_proc_asm) returns raw opcode bytes - you must decode them yourself.' + sLineBreak +
          sLineBreak +
          'Requirements: a .map file next to the executable (build with /p:DCC_MapFile=3) is required for source-level breakpoints and named stack frames.');
        SendResponse(ID, ResultObj);
      end
      else if Method = 'notifications/initialized' then
      begin
        // Handled
      end
      else if Method = 'tools/list' then
        SendResponse(ID, HandleListTools(Params))
      else if Method = 'tools/call' then
      begin
        if Params = nil then
        begin
          SendError(ID, -32602, 'Missing params');
          Exit;
        end;
        var NameVal := Params.GetValue('name');
        if NameVal = nil then
        begin
          SendError(ID, -32602, 'Missing tool name');
          Exit;
        end;
        var ToolName := NameVal.Value;
        var ToolParams := Params.GetValue('arguments') as TJSONObject;

        if ToolName = 'set_breakpoint' then
          SendResponse(ID, HandleSetBreakpoint(ToolParams))
        else if ToolName = 'remove_breakpoint' then
          SendResponse(ID, HandleRemoveBreakpoint(ToolParams))
        else if ToolName = 'list_breakpoints' then
          SendResponse(ID, HandleListBreakpoints(ToolParams))
        else if ToolName = 'ignore_exception' then
          SendResponse(ID, HandleIgnoreException(ToolParams))
        else if ToolName = 'unignore_exception' then
          SendResponse(ID, HandleUnignoreException(ToolParams))
        else if ToolName = 'list_ignored_exceptions' then
          SendResponse(ID, HandleListIgnoredExceptions(ToolParams))
        else if ToolName = 'ignore_exception_code' then
          SendResponse(ID, HandleIgnoreExceptionCode(ToolParams))
        else if ToolName = 'unignore_exception_code' then
          SendResponse(ID, HandleUnignoreExceptionCode(ToolParams))
        else if ToolName = 'set_break_on_native_first_chance' then
          SendResponse(ID, HandleSetBreakOnNativeFirstChance(ToolParams))
        else if ToolName = 'list_threads' then
          SendResponse(ID, HandleListThreads(ToolParams))
        else if ToolName = 'switch_thread' then
          SendResponse(ID, HandleSwitchThread(ToolParams))
        else if ToolName = 'continue' then
          SendResponse(ID, HandleContinue(ToolParams))
        else if ToolName = 'get_stack_trace' then
          SendResponse(ID, HandleGetStackTrace(ToolParams))
        else if ToolName = 'read_memory' then
          SendResponse(ID, HandleReadMemory(ToolParams))
        else if ToolName = 'get_stack_memory' then
          SendResponse(ID, HandleGetStackMemory(ToolParams))
        else if ToolName = 'evaluate' then
          SendResponse(ID, HandleEvaluate(ToolParams))
        else if ToolName = 'get_registers' then
          SendResponse(ID, HandleGetRegisters(ToolParams))
        else if ToolName = 'get_stack_slots' then
          SendResponse(ID, HandleGetStackSlots(ToolParams))
        else if ToolName = 'get_locals' then
          SendResponse(ID, HandleGetLocals(ToolParams))
        else if ToolName = 'get_output' then
          SendResponse(ID, HandleGetOutput(ToolParams))
        else if ToolName = 'get_proc_asm' then
          SendResponse(ID, HandleGetProcAsm(ToolParams))
        else if ToolName = 'start_debug_session' then
          SendResponse(ID, HandleStartDebugSession(ToolParams))
        else if ToolName = 'step_into' then
          SendResponse(ID, HandleStepInto(ToolParams))
        else if ToolName = 'step_over' then
          SendResponse(ID, HandleStepOver(ToolParams))
        else if ToolName = 'get_state' then
          SendResponse(ID, HandleGetState(ToolParams))
        else if ToolName = 'stop_debug_session' then
          SendResponse(ID, HandleStopDebugSession(ToolParams))
        else if ToolName = 'terminate_debug_session' then
          SendResponse(ID, HandleTerminateDebugSession(ToolParams))
        else if ToolName = 'wait_until_paused' then
          SendResponse(ID, HandleWaitUntilPaused(ToolParams))
        else
          SendError(ID, -32601, 'Tool not found');
      end
      else
        SendError(ID, -32601, 'Method not found');
    finally
      JSON.Free;
    end;
  except
    on E: Exception do
      SendError(nil, -32603, E.Message);
  end;
end;

function TMcpServer.HandleListTools(AParams: TJSONObject): TJSONObject;
begin
  var ToolsArr := TJSONArray.Create;

  var ToolSetBP := TJSONObject.Create;
  ToolSetBP.AddPair('name', 'set_breakpoint');
  ToolSetBP.AddPair('description', 'Sets a hardware breakpoint at a specific line in a Delphi unit. The "unit" parameter is the source file name (e.g. "MyUnit.pas" or just "MyUnit" - the .pas extension is added automatically if omitted). Can be called before start_debug_session (breakpoints will be applied automatically on session start) or during a session. Maximum 4 hardware breakpoints. A line with code in several routines (a method of a generic type has one routine per instance) takes one breakpoint per routine; when the free ones do not reach, the first routines are armed and the response names the others. Returns an error if the unit/line cannot be resolved to a code address. Typical workflow: set_breakpoint -> start_debug_session -> continue -> wait_until_paused -> inspect with get_stack_trace etc.');
  var SchemaSetBP := TJSONObject.Create;
  SchemaSetBP.AddPair('type', 'object');
  var PropSetBP := TJSONObject.Create;
  PropSetBP.AddPair('unit', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Delphi source file name, e.g. "MyUnit.pas" or "MyUnit" (.pas is added if omitted)'));
  PropSetBP.AddPair('line', TJSONObject.Create.AddPair('type', 'integer'));
  SchemaSetBP.AddPair('properties', PropSetBP);
  var ReqArr := TJSONArray.Create;
  ReqArr.Add('unit');
  ReqArr.Add('line');
  SchemaSetBP.AddPair('required', ReqArr);
  ToolSetBP.AddPair('inputSchema', SchemaSetBP);
  ToolsArr.Add(ToolSetBP);

  var ToolRemoveBP := TJSONObject.Create;
  ToolRemoveBP.AddPair('name', 'remove_breakpoint');
  ToolRemoveBP.AddPair('description', 'Removes an existing hardware breakpoint by unit name and line number. Can be called before or during a debug session.');
  var SchemaRemoveBP := TJSONObject.Create;
  SchemaRemoveBP.AddPair('type', 'object');
  var PropRemoveBP := TJSONObject.Create;
  PropRemoveBP.AddPair('unit', TJSONObject.Create.AddPair('type', 'string'));
  PropRemoveBP.AddPair('line', TJSONObject.Create.AddPair('type', 'integer'));
  SchemaRemoveBP.AddPair('properties', PropRemoveBP);
  var ReqRemoveArr := TJSONArray.Create;
  ReqRemoveArr.Add('unit');
  ReqRemoveArr.Add('line');
  SchemaRemoveBP.AddPair('required', ReqRemoveArr);
  ToolRemoveBP.AddPair('inputSchema', SchemaRemoveBP);
  ToolsArr.Add(ToolRemoveBP);

  var ToolListBP := TJSONObject.Create;
  ToolListBP.AddPair('name', 'list_breakpoints');
  ToolListBP.AddPair('description', 'Lists all currently set hardware breakpoints. Each entry includes unit, line, and status ("pending" if set before session start, "active" if resolved to an address).');
  ToolListBP.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolListBP);

  var ToolIgnoreExc := TJSONObject.Create;
  ToolIgnoreExc.AddPair('name', 'ignore_exception');
  ToolIgnoreExc.AddPair('description', 'Instructs the debugger to silently ignore a specific Delphi exception class (e.g. "EAbort") so it does not pause execution. "EAbort" is ignored by default. Can be called before or during a session.');
  var SchemaIgnoreExc := TJSONObject.Create;
  SchemaIgnoreExc.AddPair('type', 'object');
  var PropIgnoreExc := TJSONObject.Create;
  PropIgnoreExc.AddPair('class_name', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'The Delphi exception class name (e.g. "EAbort", "EZeroDivide")'));
  SchemaIgnoreExc.AddPair('properties', PropIgnoreExc);
  var ReqIgnoreExc := TJSONArray.Create;
  ReqIgnoreExc.Add('class_name');
  SchemaIgnoreExc.AddPair('required', ReqIgnoreExc);
  ToolIgnoreExc.AddPair('inputSchema', SchemaIgnoreExc);
  ToolsArr.Add(ToolIgnoreExc);

  var ToolUnignoreExc := TJSONObject.Create;
  ToolUnignoreExc.AddPair('name', 'unignore_exception');
  ToolUnignoreExc.AddPair('description', 'Instructs the debugger to stop ignoring a previously ignored Delphi exception class, causing it to pause execution again when raised.');
  var SchemaUnignoreExc := TJSONObject.Create;
  SchemaUnignoreExc.AddPair('type', 'object');
  var PropUnignoreExc := TJSONObject.Create;
  PropUnignoreExc.AddPair('class_name', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'The Delphi exception class name (e.g. "EAbort")'));
  SchemaUnignoreExc.AddPair('properties', PropUnignoreExc);
  var ReqUnignoreExc := TJSONArray.Create;
  ReqUnignoreExc.Add('class_name');
  SchemaUnignoreExc.AddPair('required', ReqUnignoreExc);
  ToolUnignoreExc.AddPair('inputSchema', SchemaUnignoreExc);
  ToolsArr.Add(ToolUnignoreExc);

  var ToolListIgnoredExc := TJSONObject.Create;
  ToolListIgnoredExc.AddPair('name', 'list_ignored_exceptions');
  ToolListIgnoredExc.AddPair('description', 'Returns a JSON object {"classes":[...],"codes":[...],"break_on_native_first_chance":bool} describing the current exception-suppression policy: ignored Delphi exception classes, ignored raw exception codes (hex), and whether the debugger pauses on native (non-Delphi) first-chance exceptions.');
  ToolListIgnoredExc.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolListIgnoredExc);

  var ToolIgnoreExcCode := TJSONObject.Create;
  ToolIgnoreExcCode.AddPair('name', 'ignore_exception_code');
  ToolIgnoreExcCode.AddPair('description', 'Ignores a Win32 exception by its raw exception code (hex), so the debugger does not pause when it is raised. Use this for native/OS exceptions that carry no Delphi class name and therefore cannot be suppressed with ignore_exception - e.g. "C0000005" (access violation) or "E06D7363" (C++ EH). Can be called before or during a session.');
  var SchemaIgnoreExcCode := TJSONObject.Create;
  SchemaIgnoreExcCode.AddPair('type', 'object');
  var PropIgnoreExcCode := TJSONObject.Create;
  PropIgnoreExcCode.AddPair('code', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Hex exception code, with or without "0x"/"$" prefix (e.g. "C0000005").'));
  SchemaIgnoreExcCode.AddPair('properties', PropIgnoreExcCode);
  var ReqIgnoreExcCode := TJSONArray.Create;
  ReqIgnoreExcCode.Add('code');
  SchemaIgnoreExcCode.AddPair('required', ReqIgnoreExcCode);
  ToolIgnoreExcCode.AddPair('inputSchema', SchemaIgnoreExcCode);
  ToolsArr.Add(ToolIgnoreExcCode);

  var ToolUnignoreExcCode := TJSONObject.Create;
  ToolUnignoreExcCode.AddPair('name', 'unignore_exception_code');
  ToolUnignoreExcCode.AddPair('description', 'Stops ignoring a previously ignored raw exception code, causing the debugger to pause again when it is raised.');
  var SchemaUnignoreExcCode := TJSONObject.Create;
  SchemaUnignoreExcCode.AddPair('type', 'object');
  var PropUnignoreExcCode := TJSONObject.Create;
  PropUnignoreExcCode.AddPair('code', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Hex exception code, with or without "0x"/"$" prefix (e.g. "C0000005").'));
  SchemaUnignoreExcCode.AddPair('properties', PropUnignoreExcCode);
  var ReqUnignoreExcCode := TJSONArray.Create;
  ReqUnignoreExcCode.Add('code');
  SchemaUnignoreExcCode.AddPair('required', ReqUnignoreExcCode);
  ToolUnignoreExcCode.AddPair('inputSchema', SchemaUnignoreExcCode);
  ToolsArr.Add(ToolUnignoreExcCode);

  var ToolSetNativeFC := TJSONObject.Create;
  ToolSetNativeFC.AddPair('name', 'set_break_on_native_first_chance');
  ToolSetNativeFC.AddPair('description', 'Controls whether the debugger pauses on native (non-Delphi) FIRST-chance exceptions. Default false: first-chance native exceptions are usually caught by the target''s own SEH (the OS/RTL/3rd-party DLLs and the app routinely raise-and-handle them, and some environments inject startup ones like a C++ EH exception E06D7363), so stopping on every one is noise -- but UNHANDLED (second-chance) native faults, the real crashes, still pause regardless. Set to true to also pause at first chance (e.g. to catch an access violation at the instruction that raises it, before the app''s handler runs). Delphi exceptions are unaffected (use ignore_exception for those). Can be called before or during a session.');
  var SchemaSetNativeFC := TJSONObject.Create;
  SchemaSetNativeFC.AddPair('type', 'object');
  var PropSetNativeFC := TJSONObject.Create;
  PropSetNativeFC.AddPair('enabled', TJSONObject.Create.AddPair('type', 'boolean').AddPair('description', 'true = pause on native first-chance exceptions; false = do not pause on them (default).'));
  SchemaSetNativeFC.AddPair('properties', PropSetNativeFC);
  var ReqSetNativeFC := TJSONArray.Create;
  ReqSetNativeFC.Add('enabled');
  SchemaSetNativeFC.AddPair('required', ReqSetNativeFC);
  ToolSetNativeFC.AddPair('inputSchema', SchemaSetNativeFC);
  ToolsArr.Add(ToolSetNativeFC);

  var ToolListThreads := TJSONObject.Create;
  ToolListThreads.AddPair('name', 'list_threads');
  ToolListThreads.AddPair('description', 'Lists all currently active thread IDs in the debugged process. Only callable when state is "paused".');
  ToolListThreads.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolListThreads);

  var ToolSwitchThread := TJSONObject.Create;
  ToolSwitchThread.AddPair('name', 'switch_thread');
  ToolSwitchThread.AddPair('description', 'Switches the debugger focus to a specific thread ID. Subsequent calls to get_stack_trace, get_registers, etc. will target this thread. Only callable when state is "paused".');
  var SchemaSwitchThread := TJSONObject.Create;
  SchemaSwitchThread.AddPair('type', 'object');
  var PropSwitchThread := TJSONObject.Create;
  PropSwitchThread.AddPair('thread_id', TJSONObject.Create.AddPair('type', 'integer').AddPair('description', 'The ID of the thread to switch to'));
  SchemaSwitchThread.AddPair('properties', PropSwitchThread);
  var ReqSwitchThread := TJSONArray.Create;
  ReqSwitchThread.Add('thread_id');
  SchemaSwitchThread.AddPair('required', ReqSwitchThread);
  ToolSwitchThread.AddPair('inputSchema', SchemaSwitchThread);
  ToolsArr.Add(ToolSwitchThread);

  var ToolContinue := TJSONObject.Create;
  ToolContinue.AddPair('name', 'continue');
  ToolContinue.AddPair('description', 'Resumes execution of the debugged process. Returns immediately (non-blocking). Call wait_until_paused next to block until execution pauses (breakpoint, exception) or the process exits. Only callable when state is "paused".');
  ToolContinue.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolContinue);

  var ToolStepInto := TJSONObject.Create;
  ToolStepInto.AddPair('name', 'step_into');
  ToolStepInto.AddPair('description', 'Steps into the next source line (enters function calls). Returns immediately (non-blocking). Call wait_until_paused next to block until the step completes. Only callable when state is "paused".');
  ToolStepInto.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolStepInto);

  var ToolStepOver := TJSONObject.Create;
  ToolStepOver.AddPair('name', 'step_over');
  ToolStepOver.AddPair('description', 'Steps over the current source line (does not enter function calls). Returns immediately (non-blocking). Call wait_until_paused next to block until the step completes. Only callable when state is "paused".');
  ToolStepOver.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolStepOver);

  var ToolStack := TJSONObject.Create;
  ToolStack.AddPair('name', 'get_stack_trace');
  ToolStack.AddPair('description', 'Returns the current call stack as a list of frames with unit name, line number, and address. Only callable when state is "paused".');
  ToolStack.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolStack);

  var ToolReadMem := TJSONObject.Create;
  ToolReadMem.AddPair('name', 'read_memory');
  ToolReadMem.AddPair('description', 'Reads raw memory bytes from the debugged process at a given address. Returns a hex dump (space-separated bytes). Byte order is little-endian. The address must be a hex string without "0x" prefix; 8-digit (x86) or 16-digit (x64) addresses from get_stack_trace/get_registers can be pasted directly. Only callable when state is "paused".');
  var SchemaReadMem := TJSONObject.Create;
  SchemaReadMem.AddPair('type', 'object');
  var PropReadMem := TJSONObject.Create;
  PropReadMem.AddPair('address', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Hex address string without "0x" prefix, e.g. "00401000" (x86) or "00007FF770C2CA4" (x64). Addresses from get_stack_trace and get_registers are in the correct format.'));
  PropReadMem.AddPair('size', TJSONObject.Create.AddPair('type', 'integer'));
  SchemaReadMem.AddPair('properties', PropReadMem);
  var ReqReadMem := TJSONArray.Create;
  ReqReadMem.Add('address');
  ReqReadMem.Add('size');
  SchemaReadMem.AddPair('required', ReqReadMem);
  ToolReadMem.AddPair('inputSchema', SchemaReadMem);
  ToolsArr.Add(ToolReadMem);

  var ToolStackMem := TJSONObject.Create;
  ToolStackMem.AddPair('name', 'get_stack_memory');
  ToolStackMem.AddPair('description', 'Reads the raw memory of the current stack frame (from ESP to EBP). Returns a hex dump of the stack contents. Useful for inspecting local variables and parameters. Only callable when state is "paused".');
  ToolStackMem.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolStackMem);

  var ToolEvaluate := TJSONObject.Create;
  ToolEvaluate.AddPair('name', 'evaluate');
  ToolEvaluate.AddPair('description',
    'Evaluates a named variable (local or global) and returns its typed value. ' +
    'Searches locals first, then the members of Self, then globals. Requires active paused debug session. ' +
    'In a method a field or property of the object can be written without Self, as in ' +
    'the source ("FCount" for "Self.FCount"): a name that is no local is such a member ' +
    'when the class the method belongs to, or one of its ancestors, has it, and it is ' +
    'then read in place of a global of the same name (write that one as Unit.VarName). ' +
    'Allowed types: "int" (4-byte signed), "uint" (4-byte unsigned), "int64" ' +
    '(8-byte signed), "uint64" (8-byte unsigned), "single", "double", "extended" ' +
    '(Extended as the program has it: 10 bytes in a 32-bit program, a Double in a ' +
    '64-bit one), "extended80" (always the 10-byte format), "real48" (6 bytes), ' +
    '"currency", "bool", "string" ' +
    '(UnicodeString, the default Delphi string type), "ansistring", "widestring" ' +
    '(BSTR), "shortstring" (length-prefixed inline buffer; works for both locals ' +
    'and globals), "char" (Char / WideChar, two bytes; shown as ''A'' (#65), or as ' +
    'the code alone when it does not print), "ansichar" (one byte), ' +
    '"object" (returns "ClassName @ HexAddr" or "nil"), "guid" ' +
    '(16-byte TGUID, reads the full 16 bytes at the resolved address and ' +
    'formats the canonical {XXXXXXXX-XXXX-...} brace form). A variable of a set ' +
    'type is auto-detected as "set" and shown by its elements as in source ' +
    '("[scRed, scBlue..scBlack]"); the elements come from the declared type, so ' +
    '"set" cannot be asked for on a variable of another type. FIELD ' +
    'NAVIGATION: dotted names like "MyObj.FField" or "MyObj.FInner.FNested" are ' +
    'followed by dereferencing each intermediate object pointer, looking up the ' +
    'field offset via RSM class info, and reading the final field with the ' +
    'requested type; intermediate nil objects yield "nil" as the result. Records ' +
    '(Delphi "record" types) are navigated inline without dereferencing, so paths ' +
    'like "MyObj.FRec.FX" or "MyObj.FRec.FInnerRec.FX" work the same way as class ' +
    'chains, and class-typed fields inside a record (e.g. "MyRec.FObj.FField") ' +
    'transition back to the dereferencing class hop automatically. Returns an ' +
    'error when the variable name is unknown, a navigated field does not exist ' +
    'on the resolved class or record, or the type is not in the supported list. ' +
    'Symbolic evaluation is BEST-EFFORT: locals, globals, class fields, enums, ' +
    'and records navigated with an explicit type= resolve directly, but ' +
    'auto-typing (omitting type=) can fail for cross-unit record fields and ' +
    'interface-typed locals, where the .rsm carries no usable type id. On any ' +
    'failure the error message names the concrete next step -- a type= to ' +
    'retry (with the already-resolved bytes and field address inline), or the ' +
    'get_locals / get_registers / read_memory fallback to read the value raw.');
  var SchemaEvaluate := TJSONObject.Create;
  SchemaEvaluate.AddPair('type', 'object');
  var PropEvaluate := TJSONObject.Create;
  PropEvaluate.AddPair('name', TJSONObject.Create.AddPair('type', 'string'));
  PropEvaluate.AddPair('type', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Optional. Output type: "int", "uint", "int64", "uint64", "string", "ansistring", "widestring", "shortstring", "char", "ansichar", "bool", "single", "double", "extended", "extended80", "real48", "currency", "object", or "guid"; "set" on a variable of a set type. Omit (or pass empty) to let the server auto-detect from the field''s RSM type id.'));
  SchemaEvaluate.AddPair('properties', PropEvaluate);
  var ReqEvaluate := TJSONArray.Create;
  ReqEvaluate.Add('name');
  // 'type' is optional: when omitted, the server picks the formatter
  // automatically from the field's RSM-derived type id.
  SchemaEvaluate.AddPair('required', ReqEvaluate);
  ToolEvaluate.AddPair('inputSchema', SchemaEvaluate);
  ToolsArr.Add(ToolEvaluate);

  var ToolRegs := TJSONObject.Create;
  ToolRegs.AddPair('name', 'get_registers');
  ToolRegs.AddPair('description', 'Returns the current CPU register values of the focused thread as a JSON object. The "arch" field is "x86" or "x64". For x86 targets: eip, esp, ebp, eax, ebx, ecx, edx, esi, edi, eflags (8-digit hex). For x64 targets: rip, rsp, rbp, rax, rbx, rcx, rdx, rsi, rdi, r8..r15 (16-digit hex) and rflags (8-digit hex). Segment, XMM/YMM and FPU registers are not exposed. Only callable when state is "paused".');
  ToolRegs.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolRegs);

  var ToolSlots := TJSONObject.Create;
  ToolSlots.AddPair('name', 'get_stack_slots');
  ToolSlots.AddPair('description', 'Returns a structured list of stack slots from the current stack frame, with heuristic type interpretation (pointer, string, integer, etc.). Useful for quickly understanding local variables and parameters without manual hex interpretation. Only callable when state is "paused".');
  ToolSlots.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolSlots);

  var ToolOutput := TJSONObject.Create;
  ToolOutput.AddPair('name', 'get_output');
  ToolOutput.AddPair('description', 'Returns the most recent output the debugged process has produced (stdout, stderr, OutputDebugString) since the session started, as a JSON object with "total_buffered", "returned" and a "lines" array of {index, source, text}. The "source" field is one of "stdout"/"stderr"/"ods". Optional argument "tail" caps the number of returned lines (default 50; pass -1 for everything currently buffered). Optional argument "source_filter" is an array of strings (e.g. ["ods"]) to restrict the returned lines to specific sources. Lines are NOT removed from the buffer - the same output is also surfaced as "recent_output" inside wait_until_paused / get_state when the debugger pauses, scoped to the lines emitted since the last continue/step. Use get_output when you need a wider window (e.g. older context) than recent_output gives. Requires an active debug session.');
  var SchemaOutput := TJSONObject.Create;
  SchemaOutput.AddPair('type', 'object');
  var PropOutput := TJSONObject.Create;
  PropOutput.AddPair('tail', TJSONObject.Create
    .AddPair('type', 'integer')
    .AddPair('description', 'Maximum number of most-recent lines to return. Defaults to 50; pass -1 to return all currently buffered lines.'));
  PropOutput.AddPair('source_filter', TJSONObject.Create
    .AddPair('type', 'array')
    .AddPair('items', TJSONObject.Create.AddPair('type', 'string'))
    .AddPair('description', 'Optional array of source names ("stdout", "stderr", "ods") to filter the output.'));
  SchemaOutput.AddPair('properties', PropOutput);
  ToolOutput.AddPair('inputSchema', SchemaOutput);
  ToolsArr.Add(ToolOutput);

  var ToolLocals := TJSONObject.Create;
  ToolLocals.AddPair('name', 'get_locals');
  ToolLocals.AddPair('description', 'Returns the named local variables of the procedure that contains the current PC, as a JSON object with "procedure" and a "locals" array. Each local has "name", "bp_offset" (signed, EBP/RBP-relative), "hex" (8 raw little-endian bytes read from the live process) and "type" (the name of the declared Delphi type; absent when the symbol file does not name it, e.g. for an anonymous type). ' +
    'Interpret the hex per that type: first 4 bytes for Integer/Cardinal, all 8 bytes for Int64/Pointer/Double; for a record or a string the bytes are only the start of the value or a pointer to it - use evaluate for the value. ' +
    'A parameter the caller passes a reference for (var, out, untyped, const [Ref], an open array, the Self of a record''s method) has "by_reference": true: "bp_offset" is where the reference is, and "hex" are the first 8 bytes of the value it points at (empty when the reference is nil or cannot be read). ' +
    'A variable that an anonymous method captured is listed too. It is a field of a heap instance and has no frame slot, so it carries "captured_in" (the expression for that instance: "__frame" in the routine that creates the anonymous method, "Self" in its body, "Self.___Parent" for a variable of an enclosing routine) and "field_offset" in place of "bp_offset"; evaluate reads it by its plain name or as <captured_in>.<name>. ' +
    'In the body of an anonymous method evaluate takes Self the way the source does, as the object of the method the anonymous method is declared in (the captured variable Self): Self.X is a member of that object. Only a name the instance of captured variables has and the class of the object does not have is read from the instance behind Self (Self.<name>, Self.___Parent, Self.Self). A captured parameter is listed once, with the value of the captured copy the routine works with. ' +
    'Two entries of one name are inline variables of different blocks. With TD32 information (a .tds file, or built into the EXE) an inline variable carries "block": where the current line is, seen from the code range recorded for the variable - "inside" (in scope), "before" (not declared yet) or "after" (out of scope). ' +
    'evaluate reads such a name as the variable that is in scope and declines it on a line where none is; a name only one inline variable has is read on every line, with a note when the line is outside its scope. Without TD32 information nothing says which block the current line belongs to, and evaluate declines a name several inline variables have. ' +
    'Requires the .rsm Remote Debug Symbols sidecar next to the EXE - emitted by linker options -V -VR but absent from -release- binaries. The tool returns a clear error message when no debug info is available, when the current PC is not inside a covered procedure (e.g. inside an RTL routine), or when the procedure has no recorded locals. Prefer this over get_stack_slots whenever possible: it gives source-level names and skips heuristic guessing. Only callable when state is "paused".');
  ToolLocals.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolLocals);

  var ToolAsm := TJSONObject.Create;
  ToolAsm.AddPair('name', 'get_proc_asm');
  ToolAsm.AddPair('description', 'Returns up to 64 raw machine-code bytes of the current procedure, starting at its entry point, as a hex string. These are NOT disassembled mnemonics - you must disassemble them yourself (x86/x64 opcode decoding). Useful only when you need low-level analysis and source-level debugging is insufficient. Only callable when state is "paused".');
  ToolAsm.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolAsm);

  var ToolStart := TJSONObject.Create;
  ToolStart.AddPair('name', 'start_debug_session');
  ToolStart.AddPair('description', 'Builds a Delphi project (.dproj) with forced debug switches and starts a debug session against the resolved output executable. The build is incremental (only rebuilds when sources changed) but forces a full rebuild when the .map/.rsm/.tds sidecars are missing or out of sync next to the exe, and runs in the BACKGROUND: this call returns immediately with state "building". Poll wait_until_paused until the session reaches "paused" (build succeeded and the process is launched and paused at the entry point) or "build_failed". ' +
    'Forced msbuild switches guarantee the debug dependencies even if the .dproj omits them: /p:DCC_MapFile=3 (.map for source-level breakpoints), /p:DCC_RemoteDebug=true (.rsm for get_locals / evaluate) and /p:DCC_DebugInfoInTds=true (TD32/CodeView debug info in a separate .tds for cross-unit member->type resolution). The Config and Platform actually used are reported in the "paused" message (taken from the parameters or derived from the .dproj). Breakpoints can be queued before or during the build with set_breakpoint. Only callable when state is "no_session", "exited" or "build_failed".');
  var SchemaStart := TJSONObject.Create;
  SchemaStart.AddPair('type', 'object');
  var PropStart := TJSONObject.Create;
  PropStart.AddPair('project_file', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Path to the Delphi project file (.dproj) to build and debug.'));
  PropStart.AddPair('platform', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Target platform ("Win32" or "Win64"). Optional; defaults to Win32 when omitted.'));
  PropStart.AddPair('config', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Build configuration (e.g. "Debug", "Release"). Optional; defaults to the .dproj''s default config when omitted.'));
  PropStart.AddPair('arguments', TJSONObject.Create.AddPair('type', 'string').AddPair('description', 'Optional command-line arguments passed to the launched process.'));
  SchemaStart.AddPair('properties', PropStart);
  var ReqStart := TJSONArray.Create;
  ReqStart.Add('project_file');
  SchemaStart.AddPair('required', ReqStart);
  ToolStart.AddPair('inputSchema', SchemaStart);
  ToolsArr.Add(ToolStart);

  var ToolGetState := TJSONObject.Create;
  ToolGetState.AddPair('name', 'get_state');
  ToolGetState.AddPair('description', 'Returns the current debugger state instantly as a JSON object with "state" ("no_session", "paused", "running", "exited", "building", "build_failed") and, when paused, "unit"/"line"/"procedure" for the current source location plus "paused_reason" ("breakpoint", "step" - a completed step_into / step_over - or "exception"). When paused_reason is "exception" it also includes "exception_code" (hex), "first_chance" (bool) and, for Delphi exceptions, "exception_class" - so you can tell an ignorable Delphi exception (use ignore_exception) from an unavoidable native one like code C0000005 (use set_break_on_native_first_chance / ignore_exception_code). When "building" it includes "build_elapsed_ms"; when "build_failed" it includes "build_log" (tail of the compiler output). Use wait_until_paused instead if you intend to poll after an execution movement command or while a build is in progress. Can be called at any time.');
  ToolGetState.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolGetState);

  var ToolWaitPaused := TJSONObject.Create;
  ToolWaitPaused.AddPair('name', 'wait_until_paused');
  ToolWaitPaused.AddPair('description', 'Waits for the debug session to reach a "paused" or "exited" state, then returns the same state object as get_state. Call this immediately after continue, step_into, or step_over, AND after start_debug_session to wait out the background build: while "building" it waits up to the timeout and, when the build finishes, launches the process (-> "paused") or reports "build_failed" (with "build_log"). Eliminates the need for aggressive get_state polling. If the timeout expires before the session pauses (still "running" or still "building"), it returns the current state, so just call it again.');
  var SchemaWaitPaused := TJSONObject.Create;
  SchemaWaitPaused.AddPair('type', 'object');
  var PropWaitPaused := TJSONObject.Create;
  PropWaitPaused.AddPair('timeout_ms', TJSONObject.Create.AddPair('type', 'integer').AddPair('description', 'Maximum time to wait in milliseconds. Defaults to 5000.'));
  SchemaWaitPaused.AddPair('properties', PropWaitPaused);
  ToolWaitPaused.AddPair('inputSchema', SchemaWaitPaused);
  ToolsArr.Add(ToolWaitPaused);

  var ToolStopSession := TJSONObject.Create;
  ToolStopSession.AddPair('name', 'stop_debug_session');
  ToolStopSession.AddPair('description', 'Detaches from the debugged process and ends the debug session. The process continues running normally with all hardware breakpoints removed. Use this when you want to release the process without killing it (e.g. after verifying behavior, or to let it finish naturally). State transitions to "no_session". A new session can be started afterwards with start_debug_session. Only callable when state is "paused" or "running".');
  ToolStopSession.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolStopSession);

  var ToolTerminateSession := TJSONObject.Create;
  ToolTerminateSession.AddPair('name', 'terminate_debug_session');
  ToolTerminateSession.AddPair('description', 'Kills the debugged process and ends the debug session. Use this when the process should not continue running (e.g. after finding a bug, or when restarting with different breakpoints). State transitions to "no_session". A new session can be started afterwards with start_debug_session. Only callable when state is "paused" or "running".');
  ToolTerminateSession.AddPair('inputSchema', TJSONObject.Create.AddPair('type', 'object').AddPair('properties', TJSONObject.Create));
  ToolsArr.Add(ToolTerminateSession);

  Result := TJSONObject.Create;
  Result.AddPair('tools', ToolsArr);
end;

/// <summary>
///   Sets a breakpoint on a line, pending before a session. A line with
///   code in several routines (a method of a generic type has one per
///   instance) takes one slot per routine: the response says how many
///   routines the line has, and when the free slots do not reach, how many
///   of them are armed and which are not.
/// </summary>
function TMcpServer.HandleSetBreakpoint(AParams: TJSONObject): TJSONObject;
var
  Armed: Integer;
  LLine: Integer;
  LUnit: String;
begin
  LUnit := AParams.GetValue('unit').Value;
  LLine := (AParams.GetValue('line') as TJSONNumber).AsInt;

  if ExtractFileExt(LUnit) = '' then
    LUnit := LUnit + '.pas';

  if GetBreakpointCount >= 4 then
    Exit(MakeErrorResult('Error: Maximum of 4 hardware breakpoints reached.'));

  if not Assigned(FDebugger) then // no live session yet (no_session / building / build_failed)
  begin
    FPendingBreakpoints.Add(TBreakpoint.Create(LUnit, LLine, nil));
    Result := MakeTextResult(Format('Breakpoint pending at %s:%d (will be applied when debug session starts)', [LUnit, LLine]));
  end
  else
  begin
    if not RequireState([dsPaused, dsRunning], Result) then
      Exit;
    if not FDebugger.SetBreakpoint(LUnit, LLine, True, 0, Armed) then
    begin
      if FDebugger.Breakpoints.Count >= 4 then
        Exit(MakeErrorResult('Error: Maximum of 4 hardware breakpoints reached.'));

      // The most common cause for an unresolvable line is a missing
      // .map file next to the executable. Detect that explicitly so
      // an AI agent does not waste a step verifying unit names.
      if (FCurrentExePath <> '') and
         (not FileExists(ChangeFileExt(FCurrentExePath, '.map'))) then
        Exit(MakeErrorResult(Format(
          'Error: Could not resolve address for %s:%d. ' +
          'No .map file was found next to the executable, which is the ' +
          'most likely cause: line-based breakpoints require it. ' +
          'Rebuild via DPT with /p:DCC_MapFile=3 ' +
          '(e.g. DPT.exe LATEST Build Project.dproj Win32 Debug "/p:DCC_MapFile=3"), ' +
          'or terminate this session, rebuild, and restart.',
          [LUnit, LLine])));

      Exit(MakeErrorResult(Format(
        'Error: Could not resolve address for %s:%d. ' +
        'A .map file is present, so verify that the unit name and line ' +
        'number are correct (the line must contain executable code, not a ' +
        'comment, blank line, or var declaration).',
        [LUnit, LLine])));
    end;
    Result := MakeTextResult(DescribeBreakpoint(LUnit, LLine, FDebugger.RoutinesOfLine(LUnit, LLine), Armed));
  end;
end;

/// <summary>
///   The response of set_breakpoint for a line with code in
///   <paramref name="ARoutines"/>, of which the first
///   <paramref name="AArmed"/> are armed. A line of one routine is
///   reported as before. For a line of several routines the response gives
///   their number, and when not all of them are armed, the number armed and
///   the names of the others, at most MaxNamedRoutines of them: a line of a
///   generic collection has code in thousands of routines.
/// </summary>
class function TMcpServer.DescribeBreakpoint(const AUnit: String; ALine: Integer;
  const ARoutines: TArray<TMapLineRoutine>; AArmed: Integer): String;
const
  MaxNamedRoutines = 10;
begin
  Result := Format('Breakpoint set at %s:%d', [AUnit, ALine]);
  if Length(ARoutines) <= 1 then
    Exit;
  Result := Result + Format(' in %d routines (the line has code in each of them, ' +
    'as a method of a generic type has in each instance)', [Length(ARoutines)]);
  if AArmed >= Length(ARoutines) then
    Exit;
  Result := Result + Format('. Only %d of them are armed, the hardware has 4 breakpoint slots; not armed: ', [AArmed]);
  for var I: Integer := AArmed to High(ARoutines) do
  begin
    if I = AArmed + MaxNamedRoutines then
    begin
      Result := Result + Format(' and %d more', [Length(ARoutines) - I]);
      Break;
    end;
    if I > AArmed then
      Result := Result + ', ';
    Result := Result + ARoutines[I].Name;
  end;
end;

function TMcpServer.HandleRemoveBreakpoint(AParams: TJSONObject): TJSONObject;
var
  LLine: Integer;
  LUnit: String;
begin
  LUnit := AParams.GetValue('unit').Value;
  LLine := (AParams.GetValue('line') as TJSONNumber).AsInt;

  if ExtractFileExt(LUnit) = '' then
    LUnit := LUnit + '.pas';

  if not Assigned(FDebugger) then // no live session yet (no_session / building / build_failed)
  begin
    for var I: Integer := FPendingBreakpoints.Count - 1 downto 0 do
    begin
      if SameText(FPendingBreakpoints[I].UnitName, LUnit) and (FPendingBreakpoints[I].LineNumber = LLine) then
        FPendingBreakpoints.Delete(I);
    end;
    Result := MakeTextResult(Format('Breakpoint removed at %s:%d', [LUnit, LLine]));
  end
  else
  begin
    if not RequireState([dsPaused, dsRunning], Result) then
      Exit;
    FDebugger.RemoveBreakpoint(LUnit, LLine);
    Result := MakeTextResult(Format('Breakpoint removed at %s:%d', [LUnit, LLine]));
  end;
end;

function TMcpServer.HandleListBreakpoints(AParams: TJSONObject): TJSONObject;
var
  BPArr: TJSONArray;
  BPObj: TJSONObject;
  I    : Integer;
begin
  BPArr := TJSONArray.Create;
  try
    for I := 0 to FPendingBreakpoints.Count - 1 do
    begin
      BPObj := TJSONObject.Create;
      BPObj.AddPair('unit', FPendingBreakpoints[I].UnitName);
      BPObj.AddPair('line', TJSONNumber.Create(FPendingBreakpoints[I].LineNumber));
      BPObj.AddPair('status', 'pending');
      BPArr.Add(BPObj);
    end;

    if Assigned(FDebugger) then
    begin
      FDebugger.BreakpointLock.Enter;
      try
        for I := 0 to FDebugger.Breakpoints.Count - 1 do
        begin
          BPObj := TJSONObject.Create;
          BPObj.AddPair('unit', FDebugger.Breakpoints[I].UnitName);
          BPObj.AddPair('line', TJSONNumber.Create(FDebugger.Breakpoints[I].LineNumber));
          BPObj.AddPair('address', Format('%p', [FDebugger.Breakpoints[I].Address]));
          if FDebugger.Breakpoints[I].RoutineName <> '' then
            BPObj.AddPair('routine', FDebugger.Breakpoints[I].RoutineName);
          BPObj.AddPair('status', 'active');
          BPArr.Add(BPObj);
        end;
      finally
        FDebugger.BreakpointLock.Leave;
      end;
    end;

    Result := MakeTextResult(BPArr.ToJSON);
  finally
    BPArr.Free;
  end;
end;

function TMcpServer.HandleIgnoreException(AParams: TJSONObject): TJSONObject;
var
  LClass: String;
  I     : Integer;
begin
  LClass := AParams.GetValue('class_name').Value;
  if not Assigned(FDebugger) then // no live session yet (no_session / building / build_failed)
  begin
    FPendingIgnoredExceptions.Add(LClass);
    for I := FPendingUnignoredExceptions.Count - 1 downto 0 do
      if SameText(FPendingUnignoredExceptions[I], LClass) then
        FPendingUnignoredExceptions.Delete(I);
    Result := MakeTextResult(Format('Exception %s will be ignored (pending session start)', [LClass]));
  end
  else
  begin
    if not RequireState([dsPaused, dsRunning], Result) then Exit;
    FDebugger.IgnoreException(LClass);
    Result := MakeTextResult(Format('Exception %s is now ignored', [LClass]));
  end;
end;

function TMcpServer.HandleUnignoreException(AParams: TJSONObject): TJSONObject;
var
  LClass: String;
  I     : Integer;
begin
  LClass := AParams.GetValue('class_name').Value;
  if not Assigned(FDebugger) then // no live session yet (no_session / building / build_failed)
  begin
    FPendingUnignoredExceptions.Add(LClass);
    for I := FPendingIgnoredExceptions.Count - 1 downto 0 do
      if SameText(FPendingIgnoredExceptions[I], LClass) then
        FPendingIgnoredExceptions.Delete(I);
    Result := MakeTextResult(Format('Exception %s will not be ignored (pending session start)', [LClass]));
  end
  else
  begin
    if not RequireState([dsPaused, dsRunning], Result) then Exit;
    FDebugger.UnignoreException(LClass);
    Result := MakeTextResult(Format('Exception %s is no longer ignored', [LClass]));
  end;
end;

function TryParseExceptionCode(const AText: String; out ACode: Cardinal): Boolean;
// Parses a Win32 exception code given as hex, with or without a "0x" / "$"
// prefix (e.g. "C0000005", "0xC0000005", "$0EEDFADE").
var
  S: String;
  V: UInt64;
begin
  S := Trim(AText);
  if S.StartsWith('0x', True) then
    S := S.Substring(2)
  else if S.StartsWith('$') then
    S := S.Substring(1);
  Result := (S <> '') and TryStrToUInt64('$' + S, V);
  if Result then
    ACode := Cardinal(V);
end;

function TMcpServer.HandleListIgnoredExceptions(AParams: TJSONObject): TJSONObject;
var
  Obj      : TJSONObject;
  Classes  : TJSONArray;
  Codes    : TJSONArray;
  Defaults : IList<String>;
  I, J     : Integer;
  Found    : Boolean;
  CodeVals : TArray<Cardinal>;
begin
  Obj := TJSONObject.Create;
  try
    Classes := TJSONArray.Create;
    Codes   := TJSONArray.Create;

    if not Assigned(FDebugger) then // no live session yet (no_session / building / build_failed)
    begin
      Defaults := Collections.NewList<String>;
      Defaults.Add('EAbort');
      for I := 0 to FPendingIgnoredExceptions.Count - 1 do
      begin
        Found := False;
        for J := 0 to Defaults.Count - 1 do
          if SameText(Defaults[J], FPendingIgnoredExceptions[I]) then
          begin
            Found := True;
            Break;
          end;
        if not Found then
          Defaults.Add(FPendingIgnoredExceptions[I]);
      end;

      for I := 0 to FPendingUnignoredExceptions.Count - 1 do
      begin
        for J := Defaults.Count - 1 downto 0 do
          if SameText(Defaults[J], FPendingUnignoredExceptions[I]) then
            Defaults.Delete(J);
      end;

      for I := 0 to Defaults.Count - 1 do
        Classes.Add(Defaults[I]);

      for I := 0 to FPendingIgnoredExceptionCodes.Count - 1 do
        Codes.Add(Format('%.8x', [FPendingIgnoredExceptionCodes[I]]));
    end
    else
    begin
      for var LClass in FDebugger.GetIgnoredExceptions do
        Classes.Add(LClass);
      CodeVals := FDebugger.GetIgnoredExceptionCodes;
      for I := 0 to High(CodeVals) do
        Codes.Add(Format('%.8x', [CodeVals[I]]));
    end;

    Obj.AddPair('classes', Classes);
    Obj.AddPair('codes', Codes);
    Obj.AddPair('break_on_native_first_chance', TJSONBool.Create(FBreakOnNativeFirstChance));

    Result := MakeTextResult(Obj.ToJSON);
  finally
    Obj.Free;
  end;
end;

function TMcpServer.HandleIgnoreExceptionCode(AParams: TJSONObject): TJSONObject;
var
  LCode: Cardinal;
begin
  if not TryParseExceptionCode(AParams.GetValue('code').Value, LCode) then
  begin
    Result := MakeErrorResult('Error: "code" must be a hex exception code, e.g. "C0000005" or "0xC0000005".');
    Exit;
  end;

  if not Assigned(FDebugger) then // no live session yet (no_session / building / build_failed)
  begin
    for var I := 0 to FPendingIgnoredExceptionCodes.Count - 1 do
      if FPendingIgnoredExceptionCodes[I] = LCode then
      begin
        Result := MakeTextResult(Format('Exception code %.8x will be ignored (pending session start)', [LCode]));
        Exit;
      end;
    FPendingIgnoredExceptionCodes.Add(LCode);
    Result := MakeTextResult(Format('Exception code %.8x will be ignored (pending session start)', [LCode]));
  end
  else
  begin
    if not RequireState([dsPaused, dsRunning], Result) then Exit;
    FDebugger.IgnoreExceptionCode(LCode);
    Result := MakeTextResult(Format('Exception code %.8x is now ignored', [LCode]));
  end;
end;

function TMcpServer.HandleUnignoreExceptionCode(AParams: TJSONObject): TJSONObject;
var
  LCode: Cardinal;
  I    : Integer;
begin
  if not TryParseExceptionCode(AParams.GetValue('code').Value, LCode) then
  begin
    Result := MakeErrorResult('Error: "code" must be a hex exception code, e.g. "C0000005" or "0xC0000005".');
    Exit;
  end;

  if not Assigned(FDebugger) then // no live session yet (no_session / building / build_failed)
  begin
    for I := FPendingIgnoredExceptionCodes.Count - 1 downto 0 do
      if FPendingIgnoredExceptionCodes[I] = LCode then
        FPendingIgnoredExceptionCodes.Delete(I);
    Result := MakeTextResult(Format('Exception code %.8x will not be ignored (pending session start)', [LCode]));
  end
  else
  begin
    if not RequireState([dsPaused, dsRunning], Result) then Exit;
    FDebugger.UnignoreExceptionCode(LCode);
    Result := MakeTextResult(Format('Exception code %.8x is no longer ignored', [LCode]));
  end;
end;

function TMcpServer.HandleSetBreakOnNativeFirstChance(AParams: TJSONObject): TJSONObject;
var
  LVal: TJSONValue;
begin
  LVal := AParams.GetValue('enabled');
  if not (LVal is TJSONBool) then
  begin
    Result := MakeErrorResult('Error: "enabled" must be a boolean.');
    Exit;
  end;

  FBreakOnNativeFirstChance := TJSONBool(LVal).AsBoolean;
  if (FState <> dsNoSession) and Assigned(FDebugger) then
    FDebugger.BreakOnNativeFirstChance := FBreakOnNativeFirstChance;

  if FBreakOnNativeFirstChance then
    Result := MakeTextResult('Debugger will pause on native (non-Delphi) first-chance exceptions.')
  else
    Result := MakeTextResult('Debugger will NOT pause on native (non-Delphi) first-chance exceptions (second-chance still pauses).');
end;

procedure TMcpServer.LogDiag(const AMessage: String);
// Appends a timestamped diagnostic line to "dpt.log" next to the DPT
// executable. Useful for spotting long-running operations (RSM load
// on huge applications, in particular) when the MCP client can't be
// asked to surface stderr -- the file is small, always present, and
// at a known path the user can tail with PowerShell's
// "Get-Content -Wait".
var
  Path: String;
  F   : TextFile;
begin
  Path := ChangeFileExt(ParamStr(0), '') + '.log';
  AssignFile(F, Path);
  try
    if TFile.Exists(Path) then
      System.Append(F)
    else
      Rewrite(F);
    Writeln(F, Format('%s %s',
      [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), AMessage]));
    CloseFile(F);
  except
    // diagnostics must never throw
  end;
end;

/// <summary>
///   Joins the background RSM loader (if any) and clears the task
///   reference. Lifecycle helper used by every site that needs to
///   mutate FDebugger or FCurrentExePath -- letting the task run
///   past those points would expose freed or stale state to the
///   loader thread.
/// </summary>
/// <remarks>
///   Exceptions raised by the loader thread are swallowed here.
///   EnsureDebugInfoLoaded deliberately does NOT call this helper:
///   it needs to log the wait duration and forward exceptions to
///   the tool result, so it inlines its own wait instead.
/// </remarks>
procedure TMcpServer.JoinRsmLoadTask;
begin
  if not Assigned(FRsmLoadTask) then Exit;
  try FRsmLoadTask.Wait; except end;
  FRsmLoadTask := nil;
end;

/// <summary>
///   Synchronous body of the RSM load. Called from the background
///   ITask kicked off by HandleStartDebugSession or -- in
///   degenerate scenarios -- inline from EnsureDebugInfoLoaded.
/// </summary>
/// <remarks>
///   Per-phase timings land in dpt.log so the user can watch the
///   load progress in real time even when no MCP tool is currently
///   waiting on it. The unit-private visibility is needed only so
///   the task closure inside HandleStartDebugSession can reach it.
/// </remarks>
/// <param name="AExePath">
///   Absolute path to the .exe whose .rsm sidecar should be parsed
///   into FDebugger.FLocalsReader.
/// </param>
procedure TMcpServer.RunRsmLoad(const AExePath: String);
var
  SW     : TStopwatch;
  PhaseSW: TStopwatch;
  RsmFile: String;
  Sz     : Int64;
begin
  RsmFile := ChangeFileExt(AExePath, '.rsm');
  Sz := 0;
  if TFile.Exists(RsmFile) then Sz := TFile.GetSize(RsmFile);
  LogDiag(Format('loading RSM debug info: %s (%.1f MB)',
    [RsmFile, Sz / (1024 * 1024)]));
  SW := TStopwatch.StartNew;
  PhaseSW := TStopwatch.StartNew;
  try
    FDebugger.LoadDebugInfoFromExe(AExePath,
      procedure(APhase: String)
      begin
        PhaseSW.Stop;
        LogDiag(Format('  phase %-30s  prev took %d ms',
          [APhase, PhaseSW.ElapsedMilliseconds]));
        PhaseSW := TStopwatch.StartNew;
      end);
  finally
    SW.Stop;
    LogDiag(Format('RSM debug info loaded in %d ms',
      [SW.ElapsedMilliseconds]));
  end;
end;

/// <summary>
///   Joins the background RSM load kicked off by
///   HandleStartDebugSession so that get_locals / evaluate see a
///   fully-parsed FLocalsReader.
/// </summary>
/// <remarks>
///   If the load already completed while the user was setting
///   breakpoints / waiting on the first stop, this is a
///   near-zero-cost no-op. If the tool beat the loader to the
///   punch, this blocks until it finishes. A degenerate fallback
///   runs the load inline when no task is in flight (e.g.
///   start_debug_session was bypassed by the test harness, or
///   the .rsm appeared after start). The .rsm sidecar can take
///   ~10 s to parse on TFW-sized binaries, which is why the load
///   does not happen in HandleStartDebugSession itself: that
///   would block start beyond typical MCP client timeouts.
/// </remarks>
procedure TMcpServer.EnsureDebugInfoLoaded;
var
  WaitSW: TStopwatch;
begin
  if FDebugInfoLoaded then Exit;
  if FCurrentExePath = '' then Exit;
  if not Assigned(FDebugger) then Exit;

  if Assigned(FRsmLoadTask) then
  begin
    WaitSW := TStopwatch.StartNew;
    try
      // Wait re-raises any exception the loader thread threw. Wrap
      // in try/except so the agent still gets a tool error rather
      // than the server tearing itself down on a malformed sidecar.
      try
        FRsmLoadTask.Wait;
      except
        on E: Exception do
          LogDiag('RSM background load raised: ' + E.Message);
      end;
    finally
      WaitSW.Stop;
      LogDiag(Format('waited %d ms for background RSM load',
        [WaitSW.ElapsedMilliseconds]));
      FRsmLoadTask := nil;
    end;
  end
  else
    // No task -- run inline. Belt-and-suspenders for the case
    // where HandleStartDebugSession was bypassed (test harness)
    // or the file showed up after we checked.
    try
      RunRsmLoad(FCurrentExePath);
    except
      on E: Exception do
        LogDiag('RSM inline load raised: ' + E.Message);
    end;

  // Always mark loaded so a parse error doesn't trap callers in
  // an endless retry loop. LoadDebugInfoFromExe swallows its own
  // exceptions and leaves FLocalsReader = nil on failure, which
  // the get_locals / evaluate paths already detect.
  FDebugInfoLoaded := True;
end;

// Forced compiler switches passed verbatim to msbuild so the debug
// dependencies are produced regardless of what the .dproj configures:
//   DCC_MapFile=3          -> detailed .map (source-level breakpoints, frames)
//   DCC_RemoteDebug=true   -> .rsm sidecar (get_locals / evaluate; dcc -VR)
//   DCC_DebugInfoInTds=true -> TD32 (CodeView) debug info written to a detached
//                             .tds sidecar (dcc -VT), read for the cross-unit
//                             nested-record member->type graph. This is the IDE
//                             option "Place debug information in separate TDS
//                             file"; it yields -VT (not the embedded -V), so
//                             the EXE stays lean and the .tds carries TD32.
//   DCC_ForceExecute=true  -> the Delphi targets write the unit / include /
//                             resource / object search paths to a
//                             <project>.cmds response file next to the EXE
//                             instead of onto the dcc command line. Without it
//                             a project with many search paths exceeds the
//                             32,000-character command-line limit and msbuild
//                             aborts with MSB6003 before the compiler starts
//                             (issue #21). The IDE builds the same way, so
//                             this only matters for the msbuild route taken
//                             here.
function TMcpServer.ForcedDebugBuildArgs: String;
begin
  Result := '/p:DCC_MapFile=3 /p:DCC_RemoteDebug=true /p:DCC_DebugInfoInTds=true' +
    ' /p:DCC_ForceExecute=true';
end;

// Decide whether an incremental (--OnlyIfChanged) build is unsafe and a full
// rebuild must be forced. It is unsafe when the debug sidecars the session
// depends on (.map, .rsm, .tds) are MISSING next to the resolved exe, or when
// their timestamps drift too far apart -- i.e. they are not all products of
// the same build. In either case an incremental build could skip (exe
// unchanged) yet leave the session without usable debug info.
function TMcpServer.SidecarsRequireFullBuild(const AExePath: String): Boolean;
const
  // The four files are written within seconds of each other in a single
  // compile; a spread beyond this means they came from different builds.
  CoherenceToleranceSec = 600; // 10 minutes -- generous for large .tds writes
var
  MaxT, MinT: TDateTime;
  Sidecars  : TArray<String>;
  T         : TDateTime;
  F         : String;
begin
  // No exe yet -> an incremental build rebuilds anyway, so it is safe to keep
  // --OnlyIfChanged (IsBuildNeeded reports a build is needed).
  if not FileExists(AExePath) then
    Exit(False);

  Sidecars := [ChangeFileExt(AExePath, '.map'),
               ChangeFileExt(AExePath, '.rsm'),
               ChangeFileExt(AExePath, '.tds')];
  for F in Sidecars do
    if not FileExists(F) then
      Exit(True); // a required sidecar is missing -> force a full build

  // All present: require their timestamps (with the exe) to be coherent.
  MinT := TFile.GetLastWriteTime(AExePath);
  MaxT := MinT;
  for F in Sidecars do
  begin
    T := TFile.GetLastWriteTime(F);
    if T < MinT then MinT := T;
    if T > MaxT then MaxT := T;
  end;
  Result := (MaxT - MinT) * SecsPerDay > CoherenceToleranceSec;
end;

procedure TMcpServer.StartBuildTask;
var
  Builder    : IDptProjectBuilder;
  ProjectFile: String;
  Config     : String;
  Platform   : String;
  ExtraArgs  : String;
begin
  if FBuilder = nil then
    FBuilder := CreateProjectBuilder(FDelphiVersion, FIsX64);

  // Snapshot everything the closure needs into locals so the background
  // task is decoupled from mutable fields a follow-up start might change.
  Builder := FBuilder;
  ProjectFile := FBuildProjectFile;
  Config := FBuildConfig;
  Platform := FBuildPlatform;
  ExtraArgs := ForcedDebugBuildArgs;
  var OnlyIfChanged: Boolean := FBuildOnlyIfChanged;

  FBuildLog := '';
  FBuildError := '';
  FBuildResult := Default(TDptBuildResult);

  FBuildTask := TTask.Run(
    procedure
    var
      CapObj : TCaptureLogger;
      Capture: ILogger;
    begin
      CapObj := TCaptureLogger.Create;
      Capture := CapObj; // interface owns the lifetime for this scope
      try
        FBuildResult := Builder.BuildProject(ProjectFile, Config, Platform,
          ExtraArgs, OnlyIfChanged, Capture);
      except
        on E: Exception do
          FBuildError := E.ClassName + ': ' + E.Message;
      end;
      // Read the captured text while the interface ref is still alive.
      FBuildLog := CapObj.Text;
    end);
end;

procedure TMcpServer.JoinBuildTask;
begin
  if Assigned(FBuildTask) then
  begin
    try
      FBuildTask.Wait;
    except
      on E: Exception do
        LogDiag('build task raised: ' + E.Message);
    end;
    FBuildTask := nil;
  end;
end;

function TMcpServer.BuildLogTail(AMaxLines: Integer): String;
var
  Lines: TArray<String>;
  First: Integer;
  I    : Integer;
begin
  Result := '';
  if FBuildLog = '' then Exit;
  Lines := FBuildLog.Replace(#13#10, #10).Split([#10]);
  First := Length(Lines) - AMaxLines;
  if First < 0 then First := 0;
  for I := First to High(Lines) do
    if Lines[I].Trim <> '' then
      Result := Result + Lines[I] + sLineBreak;
  Result := Result.Trim;
end;

procedure TMcpServer.PollBuild(ATimeoutMs: Cardinal);
var
  Done: Boolean;
begin
  if FState <> dsBuilding then
    Exit;

  if not Assigned(FBuildTask) then
  begin
    FState := dsBuildFailed;
    FBuildError := 'Internal error: build state with no build task in flight.';
    Exit;
  end;

  try
    Done := FBuildTask.Wait(ATimeoutMs);
  except
    on E: Exception do
    begin
      FBuildTask := nil;
      FBuildError := E.ClassName + ': ' + E.Message;
      FState := dsBuildFailed;
      Exit;
    end;
  end;

  if not Done then
    Exit; // still compiling -- caller should poll again

  FBuildTask := nil;

  if (FBuildError <> '') or (not FBuildResult.Success) then
  begin
    FState := dsBuildFailed;
    Exit;
  end;

  // Build succeeded -- bring up the actual debug session.
  LaunchBuiltExe;
end;

procedure TMcpServer.LaunchBuiltExe;
var
  Args      : String;
  ExePath   : String;
  HasMap    : Boolean;
  HasRsm    : Boolean;
  HasTds    : Boolean;
  I         : Integer;
  MapFile   : String;
  Msg       : String;
  Unresolved: String;
begin
  ExePath := FBuildResult.OutputExe;
  Args := FBuildArgs;

  if not FileExists(ExePath) then
  begin
    FBuildError := 'Build reported success but the output executable was not found: ' + ExePath;
    FState := dsBuildFailed;
    Exit;
  end;

  if FOwnsDebugger then
    FreeAndNil(FDebugger);
  JoinRsmLoadTask;

  FDebugger := TDebugger.Create;
  FOwnsDebugger := True;
  ConnectDebuggerEvents;
  FCurrentExePath := ExePath;
  FDebugInfoLoaded := False;
  FOutputCursorAtLastResume := 0;

  MapFile := ChangeFileExt(ExePath, '.map');
  HasMap := FileExists(MapFile);
  HasRsm := FileExists(ChangeFileExt(ExePath, '.rsm'));
  HasTds := FileExists(ChangeFileExt(ExePath, '.tds'));
  if HasMap then
    FDebugger.LoadMapFile(MapFile);

  // RSM debug info (required by get_locals / evaluate) loads in a
  // background ITask so this returns promptly; EnsureDebugInfoLoaded joins
  // it when get_locals / evaluate arrive. Skip when there is no .rsm.
  if HasRsm then
  begin
    var ExePathLocal: String := ExePath;
    FRsmLoadTask := TTask.Run(
      procedure
      begin
        try
          RunRsmLoad(ExePathLocal);
        except
          on E: Exception do
            LogDiag('RSM background load raised: ' + E.Message);
        end;
      end);
  end;

  // A line with code in several routines must leave a slot for each
  // pending line after it.
  for I := 0 to FPendingBreakpoints.Count - 1 do
  begin
    var Armed: Integer;
    FDebugger.SetBreakpoint(FPendingBreakpoints[I].UnitName, FPendingBreakpoints[I].LineNumber, False,
      FPendingBreakpoints.Count - 1 - I, Armed);
  end;
  FPendingBreakpoints.Clear;

  for I := 0 to FPendingIgnoredExceptions.Count - 1 do
    FDebugger.IgnoreException(FPendingIgnoredExceptions[I]);
  FPendingIgnoredExceptions.Clear;

  for I := 0 to FPendingUnignoredExceptions.Count - 1 do
    FDebugger.UnignoreException(FPendingUnignoredExceptions[I]);
  FPendingUnignoredExceptions.Clear;

  for I := 0 to FPendingIgnoredExceptionCodes.Count - 1 do
    FDebugger.IgnoreExceptionCode(FPendingIgnoredExceptionCodes[I]);
  FPendingIgnoredExceptionCodes.Clear;

  FDebugger.BreakOnNativeFirstChance := FBreakOnNativeFirstChance;

  TDebuggerThread.Create(FDebugger, Trim(ExePath + ' ' + Args));

  FDebugger.WaitForReady(5000);
  FState := dsPaused;

  Unresolved := '';
  for I := 0 to FDebugger.Breakpoints.Count - 1 do
  begin
    if FDebugger.Breakpoints[I].Address = nil then
    begin
      if Unresolved <> '' then
        Unresolved := Unresolved + ', ';
      Unresolved := Unresolved + Format('%s:%d', [FDebugger.Breakpoints[I].UnitName, FDebugger.Breakpoints[I].LineNumber]);
    end;
  end;

  // Header: which config/platform was used and the resolved exe, plus
  // whether a rebuild happened or the output was already up to date.
  if FBuildResult.Skipped then
    Msg := Format('Config=%s Platform=%s -> %s (build: up to date).',
      [FBuildConfig, FBuildPlatform, ExePath])
  else
    Msg := Format('Config=%s Platform=%s -> %s (build: rebuilt).',
      [FBuildConfig, FBuildPlatform, ExePath]);
  Msg := Msg + ' Debug session started; process is paused at the entry point.';

  // Debug-dependency warnings. The forced switches should produce all three
  // sidecars; warn precisely if one is still missing.
  if not HasMap then
    Msg := Msg +
      ' WARNING: No .map file found next to the executable. ' +
      'Source-level debugging (setting breakpoints by line, named stack frames) will NOT work without it. ' +
      'The build should have produced it via /p:DCC_MapFile=3 -- check the build log.';
  if not HasRsm then
    Msg := Msg +
      ' WARNING: No .rsm sidecar found; get_locals / evaluate will be degraded.';
  if not HasTds then
    Msg := Msg +
      ' NOTE: No .tds (TD32) sidecar found; cross-unit nested-record member->type resolution falls back to .rsm.';
  if Unresolved <> '' then
  begin
    if HasMap then
      Msg := Msg +
        ' WARNING: Could not resolve address for breakpoint(s): ' + Unresolved +
        '. These breakpoints will not trigger. Verify unit names and line numbers.'
    else
      Msg := Msg +
        ' As a consequence, the following breakpoint(s) will not trigger: ' + Unresolved + '.';
  end;

  FStartMessage := Msg;
end;

function TMcpServer.HandleStartDebugSession(AParams: TJSONObject): TJSONObject;
var
  ProjectFile: String;
  Config     : String;
  Platform   : String;
  Args       : String;
  Analyzer   : TDProjAnalyzer;
begin
  // dsBuildFailed is accepted too, so a corrected project can be retried
  // without an explicit stop/terminate first.
  if not RequireState([dsNoSession, dsExited, dsBuildFailed], Result) then
    Exit;

  var ProjVal := AParams.GetValue('project_file');
  if ProjVal = nil then
    Exit(MakeErrorResult('Error: "project_file" is required (path to the .dproj).'));
  ProjectFile := ExpandFileName(ProjVal.Value);
  if not FileExists(ProjectFile) then
    Exit(MakeErrorResult('Error: Project file not found: ' + ProjectFile));

  // Run the same preprocessor the CLI DProj/Build actions run (may rewrite
  // ProjectFile to the generated .dproj).
  CheckAndExecutePreProcessor(ProjectFile);

  var PlatformVal := AParams.GetValue('platform');
  if PlatformVal <> nil then Platform := PlatformVal.Value else Platform := '';
  var ConfigVal := AParams.GetValue('config');
  if ConfigVal <> nil then Config := ConfigVal.Value else Config := '';
  var ArgsVal := AParams.GetValue('arguments');
  if ArgsVal <> nil then Args := ArgsVal.Value else Args := '';

  // Resolve config/platform exactly like the DProjPrintCurConfig /
  // DProjPrintOutputFile actions: explicit wins, else the .dproj default
  // config and the Win32 platform default. Resolve the output exe too, so we
  // can decide whether an incremental build is safe.
  if Platform = '' then
    Platform := 'Win32';
  var ExpectedExe: String;
  Analyzer := TDProjAnalyzer.Create(ProjectFile);
  try
    if Config = '' then
      Config := Analyzer.GetDefaultConfig;
    ExpectedExe := Analyzer.GetProjectOutputFile(Config, Platform);
  finally
    Analyzer.Free;
  end;

  // Tear down any previous session/loader before reusing the slot.
  JoinBuildTask;
  JoinRsmLoadTask;
  if FOwnsDebugger then
    FreeAndNil(FDebugger);

  FBuildProjectFile := ProjectFile;
  FBuildConfig := Config;
  FBuildPlatform := Platform;
  FBuildArgs := Args;
  // An incremental (--OnlyIfChanged) build only looks at source vs. exe
  // timestamps, so it would happily skip when the exe is current even though a
  // required sidecar is missing or stale -- and the session would then launch
  // without .map / .rsm / .tds. Force a full build in that case.
  FBuildOnlyIfChanged := not SidecarsRequireFullBuild(ExpectedExe);
  FStartMessage := '';
  FBuildStartTick := GetTickCount64;

  FState := dsBuilding;
  StartBuildTask;

  Result := MakeTextResult(Format(
    'Build started for %s (Config=%s, Platform=%s). The build runs in the ' +
    'background with forced debug switches (.map, .rsm, .tds). State is ' +
    '"building"; poll wait_until_paused until the session reaches "paused" ' +
    '(build OK + launched) or "build_failed". Breakpoints can be queued ' +
    'meanwhile with set_breakpoint.',
    [ProjectFile, Config, Platform]));
end;

function TMcpServer.HandleContinue(AParams: TJSONObject): TJSONObject;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  // Snapshot the current output count: anything emitted from now until
  // the next pause becomes "recent_output" attached to that pause's
  // state response. Without this, every pause would re-deliver all
  // historical output.
  FOutputCursorAtLastResume := FDebugger.GetCapturedOutputCount;
  // "Running" has to be set before the program goes on: its next pause or
  // its end is reported by the debug loop, on another thread, and that
  // may happen before the call below returns. Set afterwards, "running"
  // would overwrite that report and stay for good.
  FState := dsRunning;
  FDebugger.ResumeExecution;
  Result := MakeTextResult('Execution resumed. Waiting for breakpoint or process exit.');
end;

function TMcpServer.HandleStepInto(AParams: TJSONObject): TJSONObject;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  FOutputCursorAtLastResume := FDebugger.GetCapturedOutputCount;
  // Before the step, see HandleContinue: a step can be over at once.
  FState := dsRunning;
  FDebugger.StepInto;
  Result := MakeTextResult('Stepping into. Waiting for step to complete.');
end;

function TMcpServer.HandleStepOver(AParams: TJSONObject): TJSONObject;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  FOutputCursorAtLastResume := FDebugger.GetCapturedOutputCount;
  // Before the step, see HandleContinue: a step can be over at once.
  FState := dsRunning;
  FDebugger.StepOver;
  Result := MakeTextResult('Stepping over. Waiting for step to complete.');
end;

function TMcpServer.HandleGetState(AParams: TJSONObject): TJSONObject;
var
  Stack    : TArray<TStackFrame>;
  StateObj : TJSONObject;
  RecentOut: TArray<TCapturedOutputLine>;
begin
  // Advance a finished background build without blocking, so callers that
  // poll get_state (instead of wait_until_paused) still see the transition
  // from "building" to "paused"/"build_failed".
  PollBuild(0);

  StateObj := TJSONObject.Create;
  try
    StateObj.AddPair('state', DEBUG_STATE_NAMES[FState]);

    if FState = dsBuilding then
      StateObj.AddPair('build_elapsed_ms', TJSONNumber.Create(Int64(GetTickCount64 - FBuildStartTick)));

    if FState = dsBuildFailed then
    begin
      if FBuildError <> '' then
        StateObj.AddPair('build_error', FBuildError);
      StateObj.AddPair('exit_code', TJSONNumber.Create(FBuildResult.ExitCode));
      var Tail := BuildLogTail;
      if Tail <> '' then
        StateObj.AddPair('build_log', Tail);
    end;

    // One-shot "session started" banner (config/platform, resolved exe,
    // debug-dependency warnings) emitted the first time the build->launch
    // transition is observed.
    if (FState = dsPaused) and (FStartMessage <> '') then
    begin
      StateObj.AddPair('message', FStartMessage);
      FStartMessage := '';
    end;

    if (FState = dsPaused) and Assigned(FDebugger) then
    begin
      StateObj.AddPair('thread_id', TJSONNumber.Create(FDebugger.LastThreadId));

      // Tell the caller WHY execution paused. When it was an exception,
      // expose the raw exception code, whether it was first-chance, and
      // (for Delphi exceptions, $0EEDFADE) the class name. This lets the
      // caller tell an ignorable Delphi exception from an unavoidable
      // native one (e.g. C0000005) without consulting the separate
      // notifications/debugger_exception stream.
      if FDebugger.LastPauseWasException then
      begin
        StateObj.AddPair('paused_reason', 'exception');
        StateObj.AddPair('exception_code', Format('%.8x', [FDebugger.LastException.ExceptionCode]));
        StateObj.AddPair('first_chance', TJSONBool.Create(FDebugger.LastExceptionFirstChance));
        if FDebugger.LastExceptionClassName <> '' then
          StateObj.AddPair('exception_class', FDebugger.LastExceptionClassName);
      end
      else if FDebugger.LastPauseWasStep then
        StateObj.AddPair('paused_reason', 'step')
      else
        StateObj.AddPair('paused_reason', 'breakpoint');

      Stack := FDebugger.GetStackTrace(FDebugger.LastThreadHit);
      if Length(Stack) > 0 then
      begin
        StateObj.AddPair('unit', Stack[0].UnitName);
        StateObj.AddPair('line', TJSONNumber.Create(Stack[0].LineNumber));
        StateObj.AddPair('procedure', Stack[0].ProcedureName);
      end;

    end;

    // Delta-only output (paused or exited): include lines emitted since
    // the last continue/step. When nothing new arrived, the field is
    // omitted so the agent does not waste tokens on a redundant array.
    if (FState in [dsPaused, dsExited]) and Assigned(FDebugger) then
    begin
      RecentOut := FDebugger.GetCapturedOutput(FOutputCursorAtLastResume);
      if Length(RecentOut) > 0 then
        StateObj.AddPair('recent_output', CapturedOutputToJSONArray(RecentOut));
    end;

    Result := MakeTextResult(StateObj.ToJSON);
  finally
    StateObj.Free;
  end;
end;

function TMcpServer.HandleWaitUntilPaused(AParams: TJSONObject): TJSONObject;
var
  StartTick: UInt64;
  TimeoutMs: UInt64;
begin
  if not (Assigned(AParams) and AParams.TryGetValue<UInt64>('timeout_ms', TimeoutMs)) then
    TimeoutMs := 5000;

  StartTick := GetTickCount64;

  // Unified wait: a background build ("building") is driven forward in short
  // slices by PollBuild (which also launches the process on success), while a
  // running session is simply polled for the next pause. Either way the call
  // is bounded by TimeoutMs (plus the one-off launch wait once a build ends).
  while True do
  begin
    if FState in [dsPaused, dsExited, dsBuildFailed] then
      Break;
    if (GetTickCount64 - StartTick) >= TimeoutMs then
      Break;
    if FState = dsBuilding then
      PollBuild(200)
    else
      Sleep(50);
  end;

  Result := HandleGetState(nil);
end;

function TMcpServer.HandleStopDebugSession(AParams: TJSONObject): TJSONObject;
begin
  if not RequireState([dsPaused, dsRunning, dsExited], Result) then
    Exit;

  JoinRsmLoadTask;
  DisconnectDebuggerEvents;
  if FState <> dsExited then
    FDebugger.Detach;
  FState := dsNoSession;
  if FOwnsDebugger then
    FreeAndNil(FDebugger)
  else
    FDebugger := nil;
  FOwnsDebugger := False;
  FCurrentExePath := '';
  FOutputCursorAtLastResume := 0;
  Result := MakeTextResult('Debug session stopped. The process continues running.');
end;

function TMcpServer.HandleTerminateDebugSession(AParams: TJSONObject): TJSONObject;
begin
  if not RequireState([dsPaused, dsRunning, dsExited], Result) then
    Exit;

  JoinRsmLoadTask;
  DisconnectDebuggerEvents;
  if FState <> dsExited then
    FDebugger.Terminate;
  FState := dsNoSession;
  if FOwnsDebugger then
    FreeAndNil(FDebugger)
  else
    FDebugger := nil;
  FOwnsDebugger := False;
  FCurrentExePath := '';
  FOutputCursorAtLastResume := 0;
  Result := MakeTextResult('Debug session terminated. The process has been killed.');
end;

function TMcpServer.HandleGetStackTrace(AParams: TJSONObject): TJSONObject;
var
  Frame    : TStackFrame;
  FramesArr: TJSONArray;
  Stack    : TArray<TStackFrame>;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  Stack := FDebugger.GetStackTrace(FDebugger.LastThreadHit);
  FramesArr := TJSONArray.Create;
  try
    for Frame in Stack do
    begin
      var FrameObj := TJSONObject.Create;
      FrameObj.AddPair('address', Format('%p', [Frame.Address]));
      FrameObj.AddPair('unit', Frame.UnitName);
      FrameObj.AddPair('procedure', Frame.ProcedureName);
      FrameObj.AddPair('line', TJSONNumber.Create(Frame.LineNumber));
      FramesArr.Add(FrameObj);
    end;
    Result := MakeTextResult(FramesArr.ToJSON);
  finally
    FramesArr.Free;
  end;
end;

function TMcpServer.HandleReadMemory(AParams: TJSONObject): TJSONObject;
var
  Addr    : UIntPtr;
  AddrStr : String;
  Data    : TBytes;
  Hex     : String;
  Size    : Integer;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  AddrStr := AParams.GetValue('address').Value;
  Addr := UIntPtr(StrToInt64Def('$' + AddrStr, 0));
  Size := (AParams.GetValue('size') as TJSONNumber).AsInt;

  Data := FDebugger.ReadProcessMemory(Pointer(Addr), Size);

  if Length(Data) > 0 then
  begin
    Hex := '';
    for var B in Data do Hex := Hex + IntToHex(B, 2) + ' ';
    Result := MakeTextResult(Hex.Trim);
  end
  else
    Result := MakeErrorResult('Failed to read memory');
end;

function TMcpServer.HandleGetStackMemory(AParams: TJSONObject): TJSONObject;
var
  Data : TBytes;
  Hex  : String;
  LSize: NativeUInt;
  Regs : TRegisters;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  Regs := FDebugger.GetRegisters(FDebugger.LastThreadHit);

  if (Regs.Esp <> 0) and (Regs.Ebp >= Regs.Esp) then
  begin
    LSize := Regs.Ebp - Regs.Esp + 16;
    if LSize > 4096 then LSize := 4096;
    Data := FDebugger.ReadProcessMemory(Pointer(Regs.Esp), LSize);

    if FDebugger.TargetIs32Bit then
      Hex := Format('ESP: %.8x, EBP: %.8x', [DWORD(Regs.Esp), DWORD(Regs.Ebp)]) + sLineBreak
    else
      Hex := Format('RSP: %.16x, RBP: %.16x', [Regs.Esp, Regs.Ebp]) + sLineBreak;
    for var I := 0 to Length(Data) - 1 do
    begin
      if I mod 16 = 0 then Hex := Hex + sLineBreak + IntToHex(Regs.Esp + UIntPtr(I), FDebugger.TargetPointerSize * 2) + ': ';
      Hex := Hex + IntToHex(Data[I], 2) + ' ';
    end;

    Result := MakeTextResult(Hex.Trim);
  end
  else
    Result := MakeErrorResult('Invalid stack registers or process not paused');
end;

function TMcpServer.HandleEvaluate(AParams: TJSONObject): TJSONObject;
var
  Name     : String;
  VType    : String;
  Value    : String;
  Hint     : String;
  Note     : String;
  TotalSW  : TStopwatch;
  PhaseSW  : TStopwatch;
  OK       : Boolean;
begin
  if not RequireState([dsPaused], Result) then
    Exit;
  EnsureDebugInfoLoaded;

  Name := AParams.GetValue('name').Value;
  // The 'type' argument is optional: callers may omit it to ask the
  // server to pick a formatter automatically from the field's
  // RSM-derived type id (see EvaluateVariable's auto-detection path,
  // which fires whenever VType is empty).
  if AParams.GetValue('type') <> nil then
    VType := AParams.GetValue('type').Value
  else
    VType := '';

  // Phase timing for the evaluate path. Total + per-phase deltas land
  // in dpt.log next to DPT.exe. Useful for spotting slow steps on big
  // applications (TFW: 36k procs / 1700+ classes) where the dotted
  // walk, VMT reads, or a per-call GetLocals can each become the
  // dominant cost. The callback closes over PhaseSW which is reset
  // after each report, so each line shows the wall-time of the prior
  // step rather than running totals.
  LogDiag(Format('evaluate begin: name=%s type=%s', [Name, VType]));
  // Diagnostic context: which proc is the reader pinning to the
  // current PC, and which locals does it claim are in that proc's
  // frame? When evaluate returns ok=False for a name that should be
  // a parameter, this snapshot tells us whether (a) the proc was
  // mis-identified by FindProcContaining (wrong/no name), (b) the
  // proc's local list is empty (parser dropped them), or (c) the
  // name is there but spelled differently (e.g. case, "@"-prefix,
  // synthetic compiler name) so the SameText match still fails.
  if Assigned(FDebugger) then
  begin
    LogDiag(Format('  ctx: proc=%s', [FDebugger.GetCurrentProcedureName(FDebugger.LastThreadHit)]));
    var CtxLocals := FDebugger.GetLocals(FDebugger.LastThreadHit);
    LogDiag(Format('  ctx: locals.count=%d', [Length(CtxLocals)]));
    for var Ci := 0 to High(CtxLocals) do
      LogDiag(Format('  ctx: local[%d] name=%s bp=%d raw=%d bytes',
        [Ci, CtxLocals[Ci].Name, CtxLocals[Ci].BpOffset, Length(CtxLocals[Ci].RawBytes)]));
    // Address-mapping diagnostics: when FindProcContaining returns -1
    // the proc-coverage view above is empty, leaving us guessing
    // whether the PC->SegmentOff arithmetic, the decoder, or the
    // size table is at fault. Log the raw arithmetic plus the three
    // RSM procs whose SegmentOffset bracket the computed offset --
    // that triangulates the failure to either a missing/zero-offset
    // proc or one whose Size doesn't span the PC.
    var DiagRegs := FDebugger.GetRegisters(FDebugger.LastThreadHit);
    var DiagPC := UIntPtr(DiagRegs.Eip);
    var DiagBase := FDebugger.BaseAddress;
    var DiagSegOff: Int64 := Int64(DiagPC) - Int64(DiagBase) - $1000;
    LogDiag(Format('  ctx: pc=0x%x base=0x%x seg_off=0x%x',
      [DiagPC, DiagBase, DiagSegOff]));
    if Assigned(FDebugger.LocalsReader) and (DiagSegOff > 0) then
    begin
      var LR := FDebugger.LocalsReader;
      // Linear scan -- LR.Procs is 36k entries but this only fires
      // when evaluate is called, which is rare. Tracks the proc
      // immediately at or below the target offset and the one
      // immediately above, plus an exact-range match if any.
      var BelowIdx: Integer := -1;
      var AboveIdx: Integer := -1;
      var BelowDelta: Int64 := MaxInt;
      var AboveDelta: Int64 := MaxInt;
      var CoveringIdx: Integer := -1;
      var ZeroOffsetCount: Integer := 0;
      for var Pi := 0 to LR.Procs.Count - 1 do
      begin
        var PSeg := Int64(LR.Procs[Pi].SegmentOffset);
        var PSize := Int64(LR.Procs[Pi].Size);
        if PSeg = 0 then
        begin
          Inc(ZeroOffsetCount);
          Continue;
        end;
        if (PSeg <= DiagSegOff) and (DiagSegOff < PSeg + PSize) then
          CoveringIdx := Pi;
        var D := DiagSegOff - PSeg;
        if (D >= 0) and (D < BelowDelta) then
        begin
          BelowDelta := D;
          BelowIdx := Pi;
        end;
        if (D < 0) and (-D < AboveDelta) then
        begin
          AboveDelta := -D;
          AboveIdx := Pi;
        end;
      end;
      LogDiag(Format('  ctx: procs.count=%d  zero_offset_count=%d',
        [LR.Procs.Count, ZeroOffsetCount]));
      if CoveringIdx >= 0 then
        LogDiag(Format('  ctx: covering[%d] name=%s seg=0x%x size=%d',
          [CoveringIdx, LR.Procs[CoveringIdx].Name,
           LR.Procs[CoveringIdx].SegmentOffset, LR.Procs[CoveringIdx].Size]))
      else
        LogDiag('  ctx: covering=<none>  (FindProcContaining miss)');
      if BelowIdx >= 0 then
        LogDiag(Format('  ctx: below[%d] name=%s seg=0x%x size=%d (delta=%d)',
          [BelowIdx, LR.Procs[BelowIdx].Name, LR.Procs[BelowIdx].SegmentOffset,
           LR.Procs[BelowIdx].Size, BelowDelta]));
      if AboveIdx >= 0 then
        LogDiag(Format('  ctx: above[%d] name=%s seg=0x%x size=%d (delta=%d)',
          [AboveIdx, LR.Procs[AboveIdx].Name, LR.Procs[AboveIdx].SegmentOffset,
           LR.Procs[AboveIdx].Size, AboveDelta]));
    end;
  end;
  TotalSW := TStopwatch.StartNew;
  PhaseSW := TStopwatch.StartNew;
  OK := FDebugger.EvaluateVariable(Name, VType, Value, Hint,
    procedure(APhase: String)
    begin
      PhaseSW.Stop;
      LogDiag(Format('  evaluate phase %-28s  prev took %d ms',
        [APhase, PhaseSW.ElapsedMilliseconds]));
      PhaseSW := TStopwatch.StartNew;
    end);
  TotalSW.Stop;
  LogDiag(Format('evaluate end: ok=%s total=%d ms',
    [BoolToStr(OK, True), TotalSW.ElapsedMilliseconds]));

  if OK then
  begin
    // When the caller didn't pin a type explicitly, EvaluateVariable
    // resolves AType in-place to the auto-detected formatter name --
    // surface that so the response is still labelled with the
    // effective type rather than empty parens.
    // What the reader has to know about the value: an inline variable
    // read outside its scope.
    Note := FDebugger.LastEvaluateNote;
    if Note <> '' then
      Note := sLineBreak + 'Note: ' + Note;
    if VType <> '' then
      Result := MakeTextResult(Format('Variable %s (%s): %s', [Name, VType, Value]) + Note)
    else
      Result := MakeTextResult(Format('Variable %s: %s', [Name, Value]) + Note);
  end
  else if Hint <> '' then
    Result := MakeErrorResult('Failed to evaluate variable: ' + Name + '. ' + Hint)
  else
    Result := MakeErrorResult('Failed to evaluate variable: ' + Name);
end;

function TMcpServer.HandleGetRegisters(AParams: TJSONObject): TJSONObject;
var
  RegObj: TJSONObject;
  Regs  : TRegisters;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  Regs := FDebugger.GetRegisters(FDebugger.LastThreadHit);

  RegObj := TJSONObject.Create;
  try
    if FDebugger.TargetIs32Bit then
    begin
      RegObj.AddPair('arch', 'x86');
      RegObj.AddPair('eip', Format('%.8x', [DWORD(Regs.Eip)]));
      RegObj.AddPair('esp', Format('%.8x', [DWORD(Regs.Esp)]));
      RegObj.AddPair('ebp', Format('%.8x', [DWORD(Regs.Ebp)]));
      RegObj.AddPair('eax', Format('%.8x', [DWORD(Regs.Eax)]));
      RegObj.AddPair('ebx', Format('%.8x', [DWORD(Regs.Ebx)]));
      RegObj.AddPair('ecx', Format('%.8x', [DWORD(Regs.Ecx)]));
      RegObj.AddPair('edx', Format('%.8x', [DWORD(Regs.Edx)]));
      RegObj.AddPair('esi', Format('%.8x', [DWORD(Regs.Esi)]));
      RegObj.AddPair('edi', Format('%.8x', [DWORD(Regs.Edi)]));
      RegObj.AddPair('eflags', Format('%.8x', [Regs.EFlags]));
    end
    else
    begin
      RegObj.AddPair('arch', 'x64');
      RegObj.AddPair('rip', Format('%.16x', [Regs.Eip]));
      RegObj.AddPair('rsp', Format('%.16x', [Regs.Esp]));
      RegObj.AddPair('rbp', Format('%.16x', [Regs.Ebp]));
      RegObj.AddPair('rax', Format('%.16x', [Regs.Eax]));
      RegObj.AddPair('rbx', Format('%.16x', [Regs.Ebx]));
      RegObj.AddPair('rcx', Format('%.16x', [Regs.Ecx]));
      RegObj.AddPair('rdx', Format('%.16x', [Regs.Edx]));
      RegObj.AddPair('rsi', Format('%.16x', [Regs.Esi]));
      RegObj.AddPair('rdi', Format('%.16x', [Regs.Edi]));
      {$IFDEF CPUX64}
      RegObj.AddPair('r8',  Format('%.16x', [Regs.R8]));
      RegObj.AddPair('r9',  Format('%.16x', [Regs.R9]));
      RegObj.AddPair('r10', Format('%.16x', [Regs.R10]));
      RegObj.AddPair('r11', Format('%.16x', [Regs.R11]));
      RegObj.AddPair('r12', Format('%.16x', [Regs.R12]));
      RegObj.AddPair('r13', Format('%.16x', [Regs.R13]));
      RegObj.AddPair('r14', Format('%.16x', [Regs.R14]));
      RegObj.AddPair('r15', Format('%.16x', [Regs.R15]));
      {$ENDIF}
      RegObj.AddPair('rflags', Format('%.8x', [Regs.EFlags]));
    end;
    Result := MakeTextResult(RegObj.ToJSON);
  finally
    RegObj.Free;
  end;
end;

function TMcpServer.HandleGetStackSlots(AParams: TJSONObject): TJSONObject;
var
  FrameInfo: TStackFrameInfo;
  MetaObj  : TJSONObject;
  Slot     : TStackSlot;
  Slots    : TArray<TStackSlot>;
  SlotsArr : TJSONArray;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  Slots := FDebugger.GetStackSlots(FDebugger.LastThreadHit);
  FrameInfo := FDebugger.GetStackFrameInfo(FDebugger.LastThreadHit);

  Result := TJSONObject.Create;

  MetaObj := TJSONObject.Create;
  MetaObj.AddPair('procedure', FrameInfo.ProcedureName);
  MetaObj.AddPair('start_address', Format('%p', [FrameInfo.StartAddress]));
  MetaObj.AddPair('local_variable_size', TJSONNumber.Create(FrameInfo.LocalSize));
  Result.AddPair('frame_metadata', MetaObj);

  SlotsArr := TJSONArray.Create;
  for Slot in Slots do
  begin
    var SlotObj := TJSONObject.Create;
    SlotObj.AddPair('offset', TJSONNumber.Create(Slot.Offset));
    SlotObj.AddPair('address', Format('%p', [Slot.Address]));
    SlotObj.AddPair('value', Format('%p', [Pointer(Slot.Value)]));
    SlotObj.AddPair('interpretation', Slot.Interpretation);
    SlotsArr.Add(SlotObj);
  end;

  var ContentArr := TJSONArray.Create;
  ContentArr.Add(TJSONObject.Create.AddPair('type', 'text').AddPair('text', SlotsArr.ToJSON));
  Result.AddPair('content', ContentArr);
end;

function TMcpServer.CapturedOutputToJSONArray(
  const ALines: TArray<TCapturedOutputLine>): TJSONArray;
const
  SourceName: array[TCapturedOutputSource] of String = ('stdout', 'stderr', 'ods');
var
  I  : Integer;
  Obj: TJSONObject;
begin
  Result := TJSONArray.Create;
  for I := 0 to High(ALines) do
  begin
    Obj := TJSONObject.Create;
    Obj.AddPair('index', TJSONNumber.Create(ALines[I].Index));
    Obj.AddPair('source', SourceName[ALines[I].Source]);
    Obj.AddPair('text', ALines[I].Text);
    Result.Add(Obj);
  end;
end;

function TMcpServer.HandleGetOutput(AParams: TJSONObject): TJSONObject;
const
  DefaultTail = 50;
  SourceName: array[TCapturedOutputSource] of String = ('stdout', 'stderr', 'ods');
var
  Tail         : Integer;
  TailVal      : TJSONValue;
  FilterNode   : TJSONValue;
  FilterVal    : TJSONArray;
  FilterSources: set of TCapturedOutputSource;
  Lines        : TArray<TCapturedOutputLine>;
  StartIdx     : Integer;
  Sub          : TArray<TCapturedOutputLine>;
  ResultObj    : TJSONObject;
  ContentArr   : TJSONArray;
  I            : Integer;
  S            : String;
  Src          : TCapturedOutputSource;
begin
  if not Assigned(FDebugger) then
    Exit(MakeErrorResult(
      'No active debug session. Call start_debug_session before get_output.'));

  Tail := DefaultTail;
  FilterSources := [cosStdout, cosStderr, cosOds];

  if Assigned(AParams) then
  begin
    TailVal := AParams.GetValue('tail');
    if (TailVal <> nil) and (TailVal is TJSONNumber) then
      Tail := (TailVal as TJSONNumber).AsInt;

    FilterNode := AParams.GetValue('source_filter');
    if (FilterNode <> nil) and (FilterNode is TJSONArray) then
    begin
      FilterVal := FilterNode as TJSONArray;
      FilterSources := [];
      for I := 0 to FilterVal.Count - 1 do
      begin
        S := FilterVal.Items[I].Value;
        for Src := Low(TCapturedOutputSource) to High(TCapturedOutputSource) do
          if SameText(S, SourceName[Src]) then
            Include(FilterSources, Src);
      end;
    end;
  end;

  Lines := FDebugger.GetCapturedOutput(0);

  if FilterSources <> [cosStdout, cosStderr, cosOds] then
  begin
    SetLength(Sub, 0);
    for I := 0 to High(Lines) do
      if Lines[I].Source in FilterSources then
      begin
        SetLength(Sub, Length(Sub) + 1);
        Sub[High(Sub)] := Lines[I];
      end;
    Lines := Sub;
  end;

  if (Tail >= 0) and (Length(Lines) > Tail) then
  begin
    StartIdx := Length(Lines) - Tail;
    SetLength(Sub, Tail);
    for I := 0 to Tail - 1 do
      Sub[I] := Lines[StartIdx + I];
    Lines := Sub;
  end;

  ResultObj := TJSONObject.Create;
  try
    ResultObj.AddPair('total_buffered', TJSONNumber.Create(FDebugger.GetCapturedOutputCount));
    ResultObj.AddPair('returned', TJSONNumber.Create(Length(Lines)));
    ResultObj.AddPair('lines', CapturedOutputToJSONArray(Lines));

    Result := TJSONObject.Create;
    ContentArr := TJSONArray.Create;
    ContentArr.Add(TJSONObject.Create
      .AddPair('type', 'text')
      .AddPair('text', ResultObj.ToJSON));
    Result.AddPair('content', ContentArr);
  finally
    ResultObj.Free;
  end;
end;

function TMcpServer.HandleGetLocals(AParams: TJSONObject): TJSONObject;
const
  BlockScopeNames: array[TLocalBlockScope] of String = ('', 'before', 'inside', 'after');
var
  ContentArr: TJSONArray;
  Hex       : String;
  Loc       : TLocalVar;
  Locals    : TArray<TLocalVar>;
  LocalsArr : TJSONArray;
  LocObj    : TJSONObject;
  ProcName  : String;
  ResultObj : TJSONObject;
  I         : Integer;
begin
  if not RequireState([dsPaused], Result) then
    Exit;
  EnsureDebugInfoLoaded;

  // Distinct error messages so an AI agent can branch on the cause:
  //   - no debug info loaded at all
  //   - PC outside any procedure covered by the .rsm sidecar (e.g. RTL or thunk)
  //   - procedure found but emitted no local-variable records
  if not Assigned(FDebugger.LocalsReader) or
     (FDebugger.LocalsReader.Procs.Count = 0) then
    Exit(MakeErrorResult(
      'No RSM debug information available for the current executable. ' +
      'Rebuild the target with linker options -V -VR so the matching ' +
      '.rsm sidecar is produced next to the .exe. get_locals cannot ' +
      'work without it.'));

  ProcName := FDebugger.GetCurrentProcedureName(FDebugger.LastThreadHit);
  if ProcName = '' then
    Exit(MakeErrorResult(
      'Current PC is not inside any procedure covered by the .rsm sidecar ' +
      '(typical inside RTL or import thunks; also reported when the .rsm ' +
      'carries no usable record for the routine the .map places at this ' +
      'address, rather than showing a neighbouring routine''s variables). ' +
      'Step or continue until a breakpoint inside debugged user code, then ' +
      'call get_locals again.'));

  Locals := FDebugger.GetLocalsAndCaptured(FDebugger.LastThreadHit);
  if Length(Locals) = 0 then
    Exit(MakeTextResult(Format(
      'Procedure "%s" has no recorded local variables in the .rsm ' +
      'sidecar. This is normal for parameterless leaf procedures or RTL ' +
      'stubs.', [ProcName])));

  ResultObj := TJSONObject.Create;
  try
    ResultObj.AddPair('procedure', ProcName);
    LocalsArr := TJSONArray.Create;
    for I := 0 to High(Locals) do
    begin
      Loc := Locals[I];
      Hex := '';
      if Length(Loc.RawBytes) > 0 then
      begin
        for var B in Loc.RawBytes do
          Hex := Hex + IntToHex(B, 2) + ' ';
        Hex := Hex.Trim;
      end;
      LocObj := TJSONObject.Create;
      LocObj.AddPair('name', Loc.Name);
      if Loc.Captured then
      begin
        // A variable an anonymous method captured: a field of an
        // instance, without a place in the frame.
        LocObj.AddPair('captured_in', Loc.CapturedIn);
        LocObj.AddPair('field_offset', TJSONNumber.Create(Int64(Loc.FieldOffset)));
      end
      else
        LocObj.AddPair('bp_offset', TJSONNumber.Create(Loc.BpOffset));
      // A parameter the caller passes a reference for: the slot holds the
      // address of the value, and the bytes are those of the value.
      if Loc.ByReference then
        LocObj.AddPair('by_reference', TJSONBool.Create(True));
      // An inline variable whose block the debug information records:
      // where the paused line is, seen from that block.
      if Loc.BlockScope <> lbsNoBlock then
        LocObj.AddPair('block', BlockScopeNames[Loc.BlockScope]);
      LocObj.AddPair('hex', Hex);
      // The declared type, where the routine's unit names it.
      if Loc.TypeName <> '' then
        LocObj.AddPair('type', Loc.TypeName);
      LocalsArr.Add(LocObj);
    end;
    ResultObj.AddPair('locals', LocalsArr);

    // Wrap in MCP tool-result content envelope; mirrors get_stack_slots.
    Result := TJSONObject.Create;
    ContentArr := TJSONArray.Create;
    ContentArr.Add(TJSONObject.Create
      .AddPair('type', 'text')
      .AddPair('text', ResultObj.ToJSON));
    Result.AddPair('content', ContentArr);
  finally
    ResultObj.Free;
  end;
end;

function TMcpServer.HandleGetProcAsm(AParams: TJSONObject): TJSONObject;
var
  Data     : TBytes;
  FrameInfo: TStackFrameInfo;
  Hex      : String;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  FrameInfo := FDebugger.GetStackFrameInfo(FDebugger.LastThreadHit);
  if FrameInfo.StartAddress <> nil then
  begin
    Data := FDebugger.ReadProcessMemory(FrameInfo.StartAddress, 64);
    Hex := '';
    for var B in Data do
      Hex := Hex + IntToHex(B, 2) + ' ';
    Result := MakeTextResult(Format('Procedure: %s, Start: %p, Bytes: %s', [FrameInfo.ProcedureName, FrameInfo.StartAddress, Hex.Trim]));
  end
  else
    Result := MakeErrorResult('Could not find current procedure start.');
end;

function TMcpServer.HandleListThreads(AParams: TJSONObject): TJSONObject;
var
  Arr: TJSONArray;
  Tid: DWORD;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  Arr := TJSONArray.Create;
  try
    for Tid in FDebugger.GetThreadIds do
      Arr.Add(Tid);
    Result := MakeTextResult(Arr.ToJSON);
  finally
    Arr.Free;
  end;
end;

function TMcpServer.HandleSwitchThread(AParams: TJSONObject): TJSONObject;
var
  Tid: DWORD;
begin
  if not RequireState([dsPaused], Result) then
    Exit;

  Tid := (AParams.GetValue('thread_id') as TJSONNumber).AsInt64;

  if FDebugger.SetThreadFocus(Tid) then
    Result := MakeTextResult(Format('Successfully switched focus to thread %d', [Tid]))
  else
    Result := MakeErrorResult(Format('Error: Thread ID %d not found or not active', [Tid]));
end;

procedure TMcpServer.RunOnce;
var
  Line: String;
begin
  if Assigned(FInputReader) then
    Line := FInputReader.ReadLine
  else
    System.Readln(System.Input, Line);

  if Line <> '' then
    ProcessMessage(Line);
end;

procedure TMcpServer.Run;
begin
  while not FExitRequest do
  begin
    if Assigned(FInputReader) then
    begin
      if FInputReader.Peek = -1 then
        Break;
    end
    else if System.EOF(System.Input) then
      Break;

    RunOnce;
  end;
end;

end.
