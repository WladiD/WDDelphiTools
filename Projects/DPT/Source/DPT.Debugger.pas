// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Debugger;

interface

uses

  Winapi.Windows,

  System.Classes,
  System.SyncObjs,
  System.SysUtils,

  mormot.core.collections,

  DPT.MapFileParser,
  DPT.Rsm.BufferIO,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.UnitTypes,
  DPT.Td32.Reader,
  DPT.Debugger.Types,
  DPT.Debugger.Evaluate;

function OpenThread(dwDesiredAccess: Cardinal; bInheritHandle: BOOL; dwThreadId: Cardinal): THandle; stdcall; external kernel32;

const

  EXCEPTION_DELPHI_LANGUAGE   = Cardinal($0EEDFADE);
  EXCEPTION_MS_VC_THREAD_NAME = Cardinal($406D1388);
  STATUS_WX86_BREAKPOINT      = Cardinal($4000001F);
  STATUS_WX86_SINGLE_STEP     = Cardinal($4000001E);
  THREAD_GET_CONTEXT          = $0008;
  THREAD_SET_CONTEXT          = $0010;

type

  TBreakpoint = class
  public
    Address   : Pointer;
    IsActive  : Boolean;
    LineNumber : Integer;
    /// The address of the breakpoint in the .map, without the base address
    /// of the module: set when the line was found in the .map, so that the
    /// address can be given once the process exists; 0 otherwise.
    MapVA      : UInt64;
    /// The routine of the address, as the .map names it
    RoutineName: String;
    Slot       : Integer; // 0..3 for DR0..DR3
    UnitName   : String;
    constructor Create(const AUnitName: string; ALineNumber: Integer; AAddress: Pointer);
  end;

  TStackFrame = record
    Address      : Pointer;
    LineNumber   : Integer;
    ProcedureName: String;
    UnitName     : String;
  end;

  TRegisters = record
    Eip   : UIntPtr;
    Esp   : UIntPtr;
    Ebp   : UIntPtr;
    Eax   : UIntPtr;
    Ebx   : UIntPtr;
    Ecx   : UIntPtr;
    Edx   : UIntPtr;
    Esi   : UIntPtr;
    Edi   : UIntPtr;
    EFlags: Cardinal;
    {$IFDEF CPUX64}
    R8 : UIntPtr;
    R9 : UIntPtr;
    R10: UIntPtr;
    R11: UIntPtr;
    R12: UIntPtr;
    R13: UIntPtr;
    R14: UIntPtr;
    R15: UIntPtr;
    {$ENDIF}
  end;

  TStackSlot = record
    Address       : Pointer;
    Interpretation: String;
    Offset        : Integer; // Offset from EBP
    Value         : UIntPtr;
  end;

  TStackFrameInfo = record
    LocalSize    : Integer;
    ProcedureName: String;
    /// Win64 only: number of register pushes the prologue starts with
    /// (<c>push rbp</c> and any further callee-saved register).
    PushCount    : Integer;
    StartAddress : Pointer;
  end;

  /// Re-exported from DPT.Debugger.Types (hoisted there to break the
  /// TDebugger <-> TVariableEvaluator unit cycle). Aliased here so the
  /// many existing `DPT.Debugger.TLocalVar` / `TEvaluateFormatter` users
  /// keep compiling without each adding the new unit to their uses.
  TLocalVar = DPT.Debugger.Types.TLocalVar;
  TEvaluateFormatter = DPT.Debugger.Types.TEvaluateFormatter;

  TStepType = (stNone, stInto, stOver);

  TCapturedOutputSource = (cosStdout, cosStderr, cosOds);

  /// <summary>
  ///   A single line emitted by the debugged process. <c>Index</c> is a
  ///   monotonically increasing 1-based identifier; callers can pass it
  ///   to <see cref="TDebugger.GetCapturedOutput"/> as a cursor to retrieve
  ///   only lines newer than the previous read.
  /// </summary>
  TCapturedOutputLine = record
    Index : Integer;
    Source: TCapturedOutputSource;
    Text  : String;
  end;

  TOnBreakpointEvent = procedure(Sender: TObject; Breakpoint: TBreakpoint) of object;
  TOnSteppedEvent = procedure(Sender: TObject; Breakpoint: TBreakpoint) of object;
  TOnExceptionEvent = procedure(Sender: TObject; const ExceptionRecord: TExceptionRecord; const FirstChance: Boolean; var Handled: Boolean) of object;
  TOnProcessExitEvent = procedure(Sender: TObject; ExitCode: Cardinal) of object;

  TDebugger = class(TObject, IEvalProcessAccess)
  private
    FActiveThreads           : IKeyValue<Cardinal, THandle>;
    /// Lowercased-type-name -> output formatter. Initialised once in
    /// Create with the built-in set ("int", "int64", "string",
    /// "ansistring", "widestring", "shortstring", "single", "double",
    /// "extended", "object"). Adding a new type means: one new
    /// FormatXxx method plus one registration line in Create. The
    /// dispatch in EvaluateVariable becomes a single TryGetValue.
    FFormatters              : IKeyValue<String, TEvaluateFormatter>;
    /// Well-known Delphi-compiler primitive type id -> formatter
    /// name. The Delphi compiler emits a fixed set of 2-byte ids
    /// for its built-in primitives (Integer, Word, Byte, Int64,
    /// string, AnsiString, WideString, Boolean, Single, Double,
    /// Extended, Currency, ...) inside the $2C field record's
    /// "$9C $09" reference block. <c>EvaluateVariable</c> consults
    /// this map when the caller omits the <c>type</c> argument and
    /// the resolved Member has a non-zero PrimitiveTypeId, so an
    /// auto-detected <c>evaluate Self.FName</c> picks the right
    /// formatter without the caller knowing the Delphi declaration.
    FPrimitiveTypeFormatters : IKeyValue<UInt16, String>;
    /// Per-evaluate-call scratch: the RSM 2-byte type id the
    /// auto-detection layer identified as an enum. <c>FormatEnum</c>
    /// reads this to resolve the raw byte value to its constant
    /// name (and stay within the uniform formatter contract that
    /// otherwise carries no type-id context).
    FLastEnumTypeId          : UInt32;
    /// The unit FLastEnumTypeId is a type index of, -1 when it is an id
    /// of the file-wide tables. See IEvalProcessAccess.
    FLastEnumSourceFileIdx   : Integer;
    FBaseAddress             : UIntPtr;
    /// The image base the executable was linked for (its PE header), 0
    /// when it could not be read. The symbol file states the address of a
    /// Win32 unit-level variable at this base.
    FPreferredImageBase      : UInt64;
    FBreakpointHitEvent      : TEvent;
    FBreakpointLock          : TCriticalSection;
    FBreakpoints             : IList<TBreakpoint>;
    FContinueEvent           : TEvent;
    // --- Getter call-injection (§6.37) ----------------------------
    // A property getter cannot be read statically: its value is
    // computed by the accessor method. To resolve e.g. Result.Caption
    // (TControl.Caption read GetText) the evaluator must RUN the getter
    // in the target on the paused thread. Because the debuggee is frozen
    // between WaitForDebugEvent / ContinueDebugEvent and only the debug-
    // loop thread may pump events, the MCP-server thread cannot run the
    // call itself: it parks a request here, wakes the loop's BP-pause
    // wait, and the loop performs the call via a self-contained nested
    // event pump (PerformInjectedCallOnDebugThread) before returning to
    // the paused state. See §4.16 / §6.37 in DPT.Rsm.Format.md.
    FCallInjectRequest       : Boolean;    // MCP thread -> debug loop
    FCallReturnEvent         : TEvent;     // debug loop -> MCP thread
    FCallGetterAddr          : UIntPtr;    // resolved getter code address
    FCallArgSelf             : UIntPtr;    // instance pointer (EAX/RCX)
    FCallArgResultPtr        : UIntPtr;    // hidden @Result (EDX/RDX); 0 = none
    FCallScratch             : UIntPtr;    // VirtualAllocEx page (0 = none)
    FCallTrampoline          : UIntPtr;    // = FCallScratch + 0 ($CC INT3)
    FCallResultSlot          : UIntPtr;    // = FCallScratch + 16 (string @Result)
    FCallResultReg           : UInt64;     // captured EAX/RAX at return
    FCallOk                  : Boolean;    // call completed & captured
    FFinishedEvent           : TEvent;
    FFirstBreak              : Boolean;
    FIgnoredExceptions       : IList<String>;
    FIgnoredExceptionCodes   : IList<Cardinal>;
    FExceptionLock           : TCriticalSection;
    FBreakOnNativeFirstChance: Boolean;
    FLastBreakpointHit       : TBreakpoint;
    FLastException           : TExceptionRecord;
    FLastExceptionClassName  : String;
    FLastExceptionFirstChance: Boolean;
    FLastPauseWasException   : Boolean;
    FLastPauseWasStep        : Boolean;
    FLastThreadHit           : THandle;
    FLastThreadId            : Cardinal;
    FLocalsReader            : TRsmReader;
    /// Optional TD32/CodeView symbol reader, loaded from a sidecar
    /// <c>&lt;exe&gt;.tds</c> (dcc32 -VT) or embedded TD32 (-V) when present.
    /// It carries the AUTHORITATIVE member->type graph (real type-indices)
    /// that the reduced <c>.rsm</c> cannot for cross-unit nested records
    /// (Format.md §6.45), so the dotted-walk PREFERS it and falls back to
    /// <c>FLocalsReader</c> (RSM) when nil. Nil when no TD32 info is
    /// available; locals/frames stay RSM-driven either way (both sidecars
    /// coexist). Owned here.
    FTd32Reader              : TTd32Reader;
    /// See the <c>UseTd32</c> property.
    FUseTd32                 : Boolean;
    /// The variable-evaluation engine (the former EvaluateVariable
    /// cluster). Driven through IEvalProcessAccess, which TDebugger
    /// implements; TDebugger.EvaluateVariable delegates to it.
    FEvaluator               : TVariableEvaluator;
    FMapScanner              : TMapFileParser;
    FOutputBuffer            : IList<TCapturedOutputLine>;
    FOutputLock              : TCriticalSection;
    FOutputNextIndex         : Integer;
    FOutputStdoutRead        : THandle;
    FOutputStdoutWrite       : THandle;
    FOutputStdoutThread      : TThread;
    FOutputStderrRead        : THandle;
    FOutputStderrWrite       : THandle;
    FOutputStderrThread      : TThread;
    FOnBreakpoint            : TOnBreakpointEvent;
    FOnException             : TOnExceptionEvent;
    FOnProcessExit           : TOnProcessExitEvent;
    FOnStepped               : TOnSteppedEvent;
    FProcessHandle           : THandle;
    FProcessId               : Cardinal;
    FReadyEvent              : TEvent;
    /// Step-over call tracking (see HandleException): the stack pointer
    /// right after the stepped-over CALL pushed its return address. The
    /// return counts as "ours" only once SP has risen above it again, so
    /// a deeper recursive activation returning through the same call
    /// site does not end the step. 0 = no call is being stepped over.
    FStepCallSp              : UIntPtr;
    /// Return address of the stepped-over call when no hardware slot was
    /// free for a return breakpoint and the callee is single-stepped
    /// instead. 0 = not in that mode.
    FStepCallRetAddr         : UIntPtr;
    /// Instruction pointer / stack pointer before the instruction the
    /// last single-step executed; lets the step handler recognise that
    /// this instruction was a CALL.
    FStepPrevIp              : UIntPtr;
    FStepPrevSp              : UIntPtr;
    FStepReturnBP            : TBreakpoint;
    FStepStartDepth          : Integer;
    FStepStartLine           : Integer;
    FStepStartUnit           : String;
    FStepThreadId            : Cardinal;
    FStepType                : TStepType;
    FTargetIs32Bit           : Boolean;
    FTargetPointerSize       : Integer;
    FTerminated              : Boolean;
    FThreadHandle            : THandle;
    FThreadId                : Cardinal;
    procedure ApplyBreakpointsToThread(AThreadHandle: THandle);
    procedure BeginStep(AStepType: TStepType);
    procedure CancelPendingStep;
    procedure ClearContinueSignal;
    function  HasFreeBreakpointSlot: Boolean;
    function  IsCallInstructionAt(AAddress: UIntPtr): Boolean;
    function  Win64LocalsAnchorOffset(ALocalSize: Integer): Integer;
    function  TryGetStackParamBase(AThreadHandle: THandle; const ARegs: TRegisters;
      AProcStart: Pointer; out ABase: NativeInt): Boolean;
    function  TryGetRecordRegister(const ARegs: TRegisters; ACpuRegIndex: Byte;
      out AValue: UIntPtr): Boolean;
    function  TryReadDeclaredParamRegister(const ARegs: TRegisters; ACpuRegIndex: Byte;
      out ABytes: TBytes): Boolean;
    function  TryFindRegParamSpillInX64Prologue(const ACode: TBytes;
      ARegParamIdx: Byte; out ADispFromFramePtr: Integer;
      out AStoreWidth: Integer): Boolean;
    /// Lazily reserves the target-side scratch page used by getter
    /// call-injection: byte 0 is an INT3 ($CC) return trampoline; offset
    /// 16 is the slot a managed-result getter writes its string pointer
    /// into. Returns False if VirtualAllocEx / the $CC write fails.
    function  EnsureCallScratch: Boolean;
    /// Runs AGetterAddr in the target on the paused thread with ASelf as
    /// the instance (EAX/RCX) and -- when AStringResult -- the scratch
    /// result slot as the hidden @Result (EDX/RDX). Parks a request for
    /// the debug-loop thread (which alone may pump debug events) and
    /// blocks on FCallReturnEvent. Returns the captured EAX/RAX in
    /// AOrdinal. MUST be called from the MCP/evaluator thread while the
    /// target is paused at a breakpoint. §6.37.
    function  CallTargetFunction(AGetterAddr, ASelf: UIntPtr;
      AStringResult: Boolean; out AOrdinal: UInt64): Boolean;
    /// Performs one parked getter call on the DEBUG-LOOP thread: saves
    /// the paused thread's context, rewrites it into a call frame
    /// (args + return = trampoline + RIP = getter, HW breakpoints off),
    /// ContinueDebugEvent, then a self-contained nested pump until the
    /// trampoline INT3 fires; captures EAX/RAX, restores the saved
    /// context, and leaves the target frozen in the original paused
    /// state. §6.37.
    procedure PerformInjectedCallOnDebugThread(AProcessId, AThreadId: Cardinal;
      AThreadHandle: THandle);
    /// Reads a length-prefixed ShortString from the target at AAddr
    /// (1 length byte + that many ANSI chars). §6.37.
    function  ReadTargetShortString(AAddr: UIntPtr; out AStr: String): Boolean;
    /// Resolves a PUBLISHED or PUBLIC property from the LIVE instance's
    /// runtime RTTI (VMT -> vmtTypeInfo -> TTypeData), walking the ParentInfo
    /// ancestor chain -- the collision-proof source the Delphi IDE uses,
    /// independent of the RSM Format-A id space. At each class level it reads
    /// the published PropData table AND the extended-RTTI PropDataEx table
    /// that follows it (the latter carries public properties, gated to
    /// visibility >= public; §6.38). Decodes the property's GetProc: a field
    /// offset (AIsField), a static getter address, or a virtual getter
    /// resolved through the live VMT slot. AIsStringResult/APrimIdHint come
    /// from the property type's RTTI kind. Returns False when the property is
    /// on neither table of the instance's class chain (the caller then falls
    /// back to the RSM $31 path). §6.37 round 4 / §6.38.
    /// With <c>AFromClass</c> only the properties of the class of that name
    /// and of its ancestors count: the levels of the instance's class chain
    /// in front of it are passed over.
    function  TryResolveRttiProperty(AObjPtr: UIntPtr;
      const APropName: String; out AIsField: Boolean; out AFieldOffset: UInt32;
      out AGetterAddr: UIntPtr; out AIsStringResult: Boolean;
      out APrimIdHint: UInt16; const AFromClass: String = ''): Boolean;
    {$IFDEF CPUX64}
    function  GetContextFlags(AFlags: Cardinal): Cardinal;
    {$ENDIF}
    function  GetTargetContext(AThreadHandle: THandle; AFlags: Cardinal; out AContext: TContext{$IFDEF CPUX64}; out AWow64Context: TWow64Context{$ENDIF}): Boolean;
    procedure HandleCreateProcess(const ADebugEvent: TDebugEvent);
    procedure HandleCreateThread(const ADebugEvent: TDebugEvent);
    procedure HandleException(const ADebugEvent: TDebugEvent; var AContinueStatus: Cardinal);
    procedure HandleExitThread(const ADebugEvent: TDebugEvent);
    procedure HandleOutputDebugString(const ADebugEvent: TDebugEvent);
    procedure AppendOutputLine(ASource: TCapturedOutputSource; const AText: String);
    procedure ConsumePipeBytes(ASource: TCapturedOutputSource; var APartial: TBytes;
      const ABytes: TBytes; ALength: Integer);
    procedure StartOutputReaders;
    procedure StopOutputReaders;
    procedure PatchRsmProcAddressesFromMap;
    /// Loads the optional TD32 reader into <c>FTd32Reader</c> from a
    /// sidecar <c>&lt;exe&gt;.tds</c> (preferred) or embedded TD32 in the
    /// EXE. Kept only when it parsed a non-empty member->type graph;
    /// otherwise freed so <c>Td32Reader = nil</c> means "RSM-only".
    /// Never raises -- TD32 is an accelerator, not a requirement.
    procedure LoadTd32IfAvailable(const AExePath: string;
      AOnPhase: TProc<String>);
    function  Td32ProcAt(ASegmentOffset: NativeUInt): Integer;
    function  Td32LocalOf(ATd32ProcIdx: Integer; const AProc: TRsmProc; ALocalIdx: Integer): Integer;
    function  Td32LocalInScope(ATd32ProcIdx: Integer; ASegmentOffset: NativeUInt; const AName: String): Integer;
    function  LocalBlockScope(ATd32ProcIdx: Integer; ASegmentOffset: NativeUInt; const AProc: TRsmProc;
      ALocalIdx: Integer): TLocalBlockScope;
    function  LocalGivesWay(ATd32ProcIdx: Integer; ASegmentOffset: NativeUInt; const AProc: TRsmProc;
      ALocalIdx: Integer): Boolean;
    function  ReadLocals(AThreadHandle: THandle; AWithNamesakes: Boolean): TArray<TLocalVar>;
    procedure FollowReference(var ALocal: TLocalVar);
    function  ReadTargetPointer(AAddress: Pointer): UIntPtr;
    /// Returns True (with the record's type name) when the type index of
    /// a local or unit-level variable is a record. Used by
    /// EvaluateVariable's record-terminal fallback so a whole-name
    /// evaluate of an inline record surfaces a navigable hint instead of
    /// an opaque failure.
    function  TryGetRecordTerminalName(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      out ARecTypeName: String; out AClsIdx: Integer; out AConfirmed: Boolean): Boolean;
    function  GetPausedSourceFileIdx(AThreadHandle: THandle): Integer;
    procedure GetPausedRoutine(AThreadHandle: THandle; out ASourceFileIdx: Integer;
      out AProcOffset: NativeUInt);
    function  ResolveUnitVariable(AThreadHandle: THandle; const AName: String;
      out AVariable: TRsmUnitVariable; out AAddress: Pointer;
      out AHint: String): TRsmUnitVariableMatch;
    function  UnitVariableAddress(const AVariable: TRsmUnitVariable): Pointer;
    /// §6.36 recovery support. Validates <paramref name="ACandBase"/> as a
    /// genuine live object base: <c>[ACandBase]</c> is a Delphi VMT whose
    /// self-pointer anchor (<c>[VMT-88]==VMT</c> Win32 / <c>-200</c> Win64)
    /// points back to itself and whose class-name slot yields a plausible
    /// identifier. Strict enough to drive a backward scan without false hits.
    function  StrictObjectClassName(ACandBase: UIntPtr;
      out AClassName: String): Boolean;
    /// §6.36 recovery. Names the runtime type behind a live reference slot:
    /// a direct object reference, or an interface reference (slot points at an
    /// IMT-field inside the implementing object) whose instance base sits a
    /// pointer-aligned distance before it (found by a backward VMT scan on the
    /// TARGET pointer grid). Returns a formatted description; False when no
    /// genuine object is reachable. Shared by the record-collision guard and
    /// the <c>type=object</c> formatter.
    function  TryRecoverReferenceType(ASlotPtr: UIntPtr;
      out ADesc: String): Boolean;
    /// Shared between FormatString / FormatAnsiString / FormatWideString.
    /// Reads a Delphi long string given the pointer payload stored at
    /// the field: 0 means empty/nil, otherwise points at the character
    /// data with a 4-byte length field at offset -4. <c>ALengthIsBytes</c>
    /// = True for WideString (BSTR), False for UnicodeString /
    /// AnsiString (length is in characters).
    function  ReadLongString(APtrVal: UIntPtr; ACharSize: Integer;
      AEncoding: TEncoding; ALengthIsBytes: Boolean; out AOut: String): Boolean;
    // --- IEvalProcessAccess (the variable-evaluator seam) -------------
    // No-op reference counting: TDebugger is a plain object whose
    // lifetime the owner controls; holding it as IEvalProcessAccess must
    // not free it. QueryInterface still resolves the seam.
    function QueryInterface(const IID: TGUID; out Obj): HResult; stdcall;
    function _AddRef: Integer; stdcall;
    function _Release: Integer; stdcall;
    function GetTargetIs32Bit: Boolean;
    function GetTargetPointerSize: Integer;
    function GetLastThreadHit: THandle;
    function GetBaseAddress: UIntPtr;
    function GetCallResultSlot: UIntPtr;
    function GetLastEnumTypeId: UInt32;
    procedure SetLastEnumTypeId(AValue: UInt32);
    function GetLastEnumSourceFileIdx: Integer;
    procedure SetLastEnumSourceFileIdx(AValue: Integer);
    function GetLocalsReader: TRsmReader;
    function GetTd32Reader: TTd32Reader;
    function GetFormatters: IKeyValue<String, TEvaluateFormatter>;
    function GetPrimitiveTypeFormatters: IKeyValue<UInt16, String>;
    /// Read the class name pointed at by <c>AVMTPtr - vmtClassName</c>.
    /// Used by the dotted-walk's VMT walk and by FormatObject.
    function  ReadClassNameFromVMT(AVMTPtr: UIntPtr; out AClassName: String): Boolean;
    function  ReadClassUnitFromVMT(AVMTPtr: UIntPtr; out AUnitName: String): Boolean;
    /// Per-type evaluate output formatters. Their uniform contract is
    /// captured by <see cref="TEvaluateFormatter"/>; they are
    /// dispatched through <see cref="FFormatters"/>.
    function  FormatInt        (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatInt64      (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatUInt       (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatUInt64     (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatString     (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatAnsiString (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatWideString (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatShortString(const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatSingle     (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatDouble     (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatExtended   (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatExtended80 (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatReal48     (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatBool       (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatChar       (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatAnsiChar   (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatCurrency   (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatObject     (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatEnum       (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    function  FormatGuid       (const ARawBytes: TBytes; AAddr: Pointer; AFieldKnownSize: Integer; out AValue: String): Boolean;
    /// <summary>
    ///   Resolve a parameter's register slot to the same 8-byte raw-bytes
    ///   shape ReadProcessMemory produces for stack-slot locals, so that
    ///   the rest of GetLocals / Evaluate doesn't need a special-case
    ///   path. Delphi's register calling convention orders the first
    ///   scalar parameters as follows:
    ///   <list type="bullet">
    ///     <item>Win64 ABI: RCX, RDX, R8, R9.</item>
    ///     <item>Win32 default register: EAX, EDX, ECX.</item>
    ///   </list>
    ///   Registers beyond the four (Win64) or three (Win32) slots are
    ///   passed on the stack; we have no encoding for those yet, so the
    ///   caller will see an empty byte slice for them.
    /// </summary>
    function  RegisterParamBytes(const ARegs: TRegisters; ARegParamIdx: Byte): TBytes;
    /// <summary>
    ///   Recovers the frame home slot of a register-passed parameter by
    ///   reading the procedure prologue. Delphi receives <c>Self</c> and
    ///   the leading scalar parameters in registers (EAX/EDX/ECX on
    ///   Win32; RCX/RDX/R8/R9 on Win64) but, when the method has a stack
    ///   frame, immediately spills each to a home slot and reloads it
    ///   from there for every later access. The RSM only records the
    ///   register slot (no frame offset), so deep in the body the live
    ///   register is stale -- the home slot is the authoritative copy.
    ///   Scans the prologue for the spill store of the register that
    ///   carries <c>ARegParamIdx</c> and, on a match, returns its signed
    ///   displacement from the frame pointer (EBP/RBP) in
    ///   <c>ADispFromFramePtr</c> plus the store WIDTH in bytes (§6.35:
    ///   1 for `mov [ebp-NN],dl` = 88, 2 for `66 89`, 4 for `89`) in
    ///   <c>AStoreWidth</c> -- a sub-4-byte register parameter
    ///   (Byte/Word/Boolean/enum) is spilled with a narrow store, so the
    ///   caller must read only that many bytes and zero-extend, else the
    ///   neighbouring frame bytes leak into the high part. Returns
    ///   <c>False</c> when the parameter is kept in its register (no spill
    ///   emitted) or the index has no register slot, in which case the
    ///   caller falls back to the live register value.
    /// </summary>
    function  TryFindRegParamSpillDisp(AProcStart: Pointer; ARegParamIdx: Byte;
      out ADispFromFramePtr: Integer; out AStoreWidth: Integer): Boolean;
    /// <summary>
    ///   §6.35: tells whether an x86 procedure establishes a classic
    ///   <c>push ebp; mov ebp,esp</c> frame (locals anchored to EBP) or
    ///   is FRAMELESS -- the optimiser (STACKFRAMES OFF) form that saves
    ///   EBP as a callee-saved scratch register and addresses its locals
    ///   off ESP. The TD32 frame-relative offsets are anchored to ESP in
    ///   the frameless case, so <c>GetLocals</c>/<c>GetLocalAddress</c>
    ///   must read them off ESP, not the (now garbage) EBP. Returns
    ///   <c>True</c> (the historical EBP assumption) for x64 and whenever
    ///   the prologue is ambiguous, so a real EBP frame is never rebased.
    /// </summary>
    function  ProcUsesEbpFrame(AProcStart: Pointer): Boolean;
    /// <summary>
    ///   §6.35 reg→reg residual: in a FRAMELESS x86 proc a register
    ///   parameter is spilled into a callee-saved register (EBX/ESI/EDI)
    ///   rather than a frame slot — e.g. `mov esi,eax` (Self → ESI),
    ///   `mov ebx,edx` (2nd param → EBX). Scans the prologue's register-
    ///   move run for the spill of <c>ARegParamIdx</c>'s inbound register
    ///   and, on a match, returns the live value of the destination
    ///   register (8 LE bytes) from <c>ARegs</c>. Returns <c>False</c>
    ///   (x64, or no reg→reg spill found) so the caller falls back to the
    ///   memory-spill / live-inbound-register paths.
    /// </summary>
    function  TryFindRegParamRegSpill(AProcStart: Pointer; ARegParamIdx: Byte;
      const ARegs: TRegisters; out ABytes: TBytes): Boolean;
    function  SetTargetContext(AThreadHandle: THandle; var AContext: TContext{$IFDEF CPUX64}; var AWow64Context: TWow64Context{$ENDIF}): Boolean;
    procedure SetHardwareBreakpointInContext(var AContext: TContext; {$IFDEF CPUX64}var AWow64Context: TWow64Context;{$ENDIF} AAddress: Pointer; ASlot: Integer);
  public
    constructor Create;
    destructor Destroy; override;
    procedure ClearAllBreakpoints;
    procedure Detach;
    function  GetAddressFromSymbol(const ASymbolName: string): Pointer;
    /// §6.39: returns the .rsm proc index for a code segment offset, using the
    /// .map as the authoritative PC->proc source when the .rsm proc-address
    /// decode disagrees. The .rsm does not always carry a usable code address
    /// for a proc (on Test.Lib the extended $A0 form stores no address; the
    /// decoder mis-reads a metadata DWORD), so FindProcContaining can land in
    /// the wrong neighbour. The .map's ProcNameFromAddr is reliable; we bridge
    /// its Unit.Class.Method name to the .rsm's Class.Method name and look the
    /// proc up by name. AFindContainingIdx is the FindProcContaining result;
    /// it is kept when it agrees with the .map (good binaries) and overridden
    /// only on disagreement (the §6.39 mis-decode case). AProcStartSegmentOffset
    /// returns the corrected proc-start code offset (the .map proc VA when the
    /// override fires -- the .rsm SegmentOffset is the mis-decoded one), so
    /// callers reading the prologue (ProcUsesEbpFrame / spill-home) hit the
    /// real code, not the drifted address.
    function  MapCorrectedProcIdx(ASegmentOffset: NativeUInt;
      AFindContainingIdx: Integer; out AProcStartSegmentOffset: NativeUInt): Integer;
    function  GetRegisters(AThreadHandle: THandle): TRegisters;
    function  GetCapturedOutput(ASinceIndex: Integer = 0): TArray<TCapturedOutputLine>;
    function  GetCapturedOutputCount: Integer;
    function  GetCurrentProcedureName(AThreadHandle: THandle): String;
    function  GetLocals(AThreadHandle: THandle): TArray<TLocalVar>;
    function  GetLocalsAndCaptured(AThreadHandle: THandle): TArray<TLocalVar>;
    /// <summary>
    ///   Resolves a named local of the procedure that contains the
    ///   current PC to its runtime address (EBP/RBP + signed offset,
    ///   with the Win64 frame-base correction applied). Returns
    ///   <c>False</c> when the PC is outside any RSM-covered procedure
    ///   or no local with the given name exists. Use this to read more
    ///   bytes than <see cref="GetLocals"/>'s fixed 8-byte slice would
    ///   provide (e.g. for inline value types like ShortString).
    /// </summary>
    function  GetLocalAddress(AThreadHandle: THandle; const AName: String;
      out AAddress: Pointer): Boolean;
    /// <summary>
    ///   Resolves the TD32 (CodeView) type-index that the <c>.tds</c>
    ///   records for the named local of the procedure containing the
    ///   current PC, via the TD32 reader's own proc/BPREL stream. This is
    ///   the authoritative declared type of the local (e.g. the
    ///   <c>PComputer</c> pointer type for <c>Computer: PComputer</c>),
    ///   used by the dotted-walk's TD32 first hop. Returns <c>False</c>
    ///   when no TD32 reader is loaded, the PC is outside any TD32-covered
    ///   procedure, or no local of that name exists. Frame/local ADDRESS
    ///   resolution stays with the RSM-driven <see cref="GetLocalAddress"/>.
    /// </summary>
    function  TryGetTd32FrameLocalTypeIdx(AThreadHandle: THandle;
      const AName: String; out ATypeIdx: UInt32): Boolean;
    function  EvaluateVariable(const AName: String; var AType: String; out AValue, AHint: String;
      AOnPhase: TProc<String> = nil): Boolean;
    function  LastEvaluateNote: String;
    function  Td32ScopeEnd(ATd32ProcIdx: Integer; const ALocal: TTd32Local): NativeUInt;
    function  GetStackFrameInfo(AThreadHandle: THandle): TStackFrameInfo;
    function  GetStackSlots(AThreadHandle: THandle; AMaxSlots: Integer = 20): TArray<TStackSlot>;
    function  GetStackTrace(AThreadHandle: THandle): TArray<TStackFrame>;
    function  GetThreadIds: TArray<Cardinal>;
    procedure IgnoreException(const AClassName: String);
    procedure IgnoreExceptionCode(ACode: Cardinal);
    procedure UnignoreExceptionCode(ACode: Cardinal);
    function  IsExceptionIgnored(const AClassName: String): Boolean;
    function  IsExceptionCodeIgnored(ACode: Cardinal): Boolean;
    function  GetIgnoredExceptions: TArray<String>;
    function  GetIgnoredExceptionCodes: TArray<Cardinal>;
    /// <summary>
    ///   Loads the <c>.rsm</c> Remote Debug Symbols sidecar file
    ///   produced by the Delphi linker for the given executable
    ///   (built with linker options <c>-V -VR</c>, the latter
    ///   being "Include remote debug symbols"). The sidecar lives
    ///   next to the .exe, NOT embedded inside it. Required for
    ///   <see cref="GetLocals"/> and the dotted-field walk in
    ///   <see cref="EvaluateVariable"/>; safe to skip when only
    ///   map-file based functionality is needed.
    /// </summary>
    procedure LoadDebugInfoFromExe(const AExePath: string;
      AOnPhase: TProc<String> = nil);
    procedure LoadMapFile(const AMapFileName: string);
    function  ReadExceptionClassName(const AExceptionRecord: TExceptionRecord): String;
    function  ReadProcessMemory(AAddress: Pointer; ASize: NativeUInt): TBytes;
    procedure RemoveBreakpoint(const AUnitName: string; ALineNumber: Integer);
    procedure ResumeExecution;
    function  SetBreakpoint(const AUnitName: string; ALineNumber: Integer): Boolean; overload;
    function  SetBreakpoint(const AUnitName: string; ALineNumber: Integer; ARequireAddress: Boolean): Boolean; overload;
    function  SetBreakpoint(const AUnitName: string; ALineNumber: Integer; ARequireAddress: Boolean; AKeepFree: Integer;
      out AArmed: Integer): Boolean; overload;
    function  RoutinesOfLine(const AUnitName: string; ALineNumber: Integer): TArray<TMapLineRoutine>;
    function  SetThreadFocus(AThreadId: Cardinal): Boolean;
    procedure StartDebugging(const AExecutablePath: string);
    procedure StepInto;
    procedure StepOver;
    procedure Terminate;
    procedure UnignoreException(const AClassName: String);
    function  WaitForBreakpoint(Timeout: Cardinal = INFINITE): TBreakpoint;
    procedure WaitForReady(Timeout: Cardinal = INFINITE);
    property  BaseAddress: UIntPtr read FBaseAddress;
    property  BreakpointLock: TCriticalSection read FBreakpointLock;
    property  Breakpoints: IList<TBreakpoint> read FBreakpoints;
    property  IgnoredExceptions: IList<String> read FIgnoredExceptions;
    property  BreakOnNativeFirstChance: Boolean read FBreakOnNativeFirstChance write FBreakOnNativeFirstChance;
    property  LastException: TExceptionRecord read FLastException;
    property  LastExceptionClassName: String read FLastExceptionClassName;
    property  LastExceptionFirstChance: Boolean read FLastExceptionFirstChance;
    property  LastPauseWasException: Boolean read FLastPauseWasException;
    /// True when the most recent pause is a completed step_into / step_over
    /// (as opposed to a breakpoint hit or an exception).
    property  LastPauseWasStep: Boolean read FLastPauseWasStep;
    property  LastThreadHit: THandle read FLastThreadHit;
    property  LastThreadId: Cardinal read FLastThreadId;
    property  LocalsReader: TRsmReader read FLocalsReader;
    property  Td32Reader: TTd32Reader read GetTd32Reader;
    /// False makes the session ignore the TD32 information of the
    /// executable: names resolve through the <c>.rsm</c> alone, as they do
    /// for an executable built without TD32. True by default.
    property  UseTd32: Boolean read FUseTd32 write FUseTd32;
    property  OnBreakpoint: TOnBreakpointEvent read FOnBreakpoint write FOnBreakpoint;
    property  OnException: TOnExceptionEvent read FOnException write FOnException;
    property  OnProcessExit: TOnProcessExitEvent read FOnProcessExit write FOnProcessExit;
    property  OnStepped: TOnSteppedEvent read FOnStepped write FOnStepped;
    property  TargetIs32Bit: Boolean read FTargetIs32Bit;
    property  TargetPointerSize: Integer read FTargetPointerSize;
  end;

  TDebuggerThread = class(TThread)
  private
    FDebugger      : TDebugger;
    FExecutablePath: String;
  protected
    procedure Execute; override;
  public
    constructor Create(ADebugger: TDebugger; const AExecutablePath: String);
  end;

implementation

uses

  DPT.Logger;

{ TDebuggerThread }

constructor TDebuggerThread.Create(ADebugger: TDebugger; const AExecutablePath: String);
begin
  inherited Create(False);
  FDebugger := ADebugger;
  FExecutablePath := AExecutablePath;
  FreeOnTerminate := True;
end;

procedure TDebuggerThread.Execute;
begin
  try
    FDebugger.StartDebugging(FExecutablePath);
  except
    on E: Exception do
    begin
      // Cannot use Writeln here, it would corrupt MCP stream
    end;
  end;
end;

{ TBreakpoint }

constructor TBreakpoint.Create(const AUnitName: String; ALineNumber: Integer; AAddress: Pointer);
begin
  inherited Create;
  UnitName := AUnitName;
  LineNumber := ALineNumber;
  Address := AAddress;
  Slot := -1;
  IsActive := False;
end;

{ TDebugger }

constructor TDebugger.Create;
begin
  inherited Create;
  FBreakpoints := Collections.NewList<TBreakpoint>;
  FUseTd32 := True;
  FActiveThreads := Collections.NewKeyValue<Cardinal, THandle>;
  FBreakpointLock := TCriticalSection.Create;
  FExceptionLock := TCriticalSection.Create;
  FIgnoredExceptions := Collections.NewList<String>;
  FIgnoredExceptions.Add('EAbort');
  FIgnoredExceptionCodes := Collections.NewList<Cardinal>;
  // Default OFF. This is NOT a claim that native (non-Delphi) exceptions
  // are harmless -- an access violation (C0000005) is a real fault. It
  // is about FIRST chance vs SECOND chance: the OS, the RTL, third-party
  // DLLs and the app itself routinely raise native exceptions that their
  // own SEH handlers immediately catch (and some environments inject
  // extra startup ones, e.g. a C++ EH exception, code E06D7363). Breaking
  // on EVERY first-chance native exception therefore stops constantly on
  // exceptions that are handled and never become a crash. SECOND-chance
  // (i.e. unhandled) native faults -- the actual crashes -- still surface
  // regardless of this flag. Set BreakOnNativeFirstChance := True to also
  // stop at first chance (e.g. to catch an AV at the instruction that
  // raises it, before the app's handler runs).
  FBreakOnNativeFirstChance := False;
  FContinueEvent := TEvent.Create(nil, False, False, '');
  FBreakpointHitEvent := TEvent.Create(nil, False, False, '');
  FCallReturnEvent := TEvent.Create(nil, False, False, '');
  FReadyEvent := TEvent.Create(nil, False, False, '');
  FFinishedEvent := TEvent.Create(nil, True, False, '');
  FOutputBuffer := Collections.NewPlainList<TCapturedOutputLine>;
  FOutputLock := TCriticalSection.Create;
  FOutputNextIndex := 1;
  FStepType := stNone;
  FFirstBreak := True;
  FTerminated := False;
  FTargetPointerSize := SizeOf(Pointer);

  // Per-type evaluate output dispatch table. Add a new type by
  // implementing one FormatXxx method matching TEvaluateFormatter
  // and registering it here -- nothing else needs to change.
  FFormatters := Collections.NewPlainKeyValue<String, TEvaluateFormatter>;
  FFormatters['int']         := FormatInt;
  FFormatters['int64']       := FormatInt64;
  FFormatters['uint']        := FormatUInt;
  FFormatters['uint64']      := FormatUInt64;
  FFormatters['string']      := FormatString;
  FFormatters['ansistring']  := FormatAnsiString;
  FFormatters['widestring']  := FormatWideString;
  FFormatters['shortstring'] := FormatShortString;
  FFormatters['single']      := FormatSingle;
  FFormatters['double']      := FormatDouble;
  FFormatters['extended']    := FormatExtended;
  FFormatters['extended80']  := FormatExtended80;
  FFormatters['real48']      := FormatReal48;
  FFormatters['bool']        := FormatBool;
  FFormatters['boolean']     := FormatBool;       // alias for the Delphi keyword
  FFormatters['char']        := FormatChar;
  FFormatters['widechar']    := FormatChar;       // the same type under its other name
  FFormatters['ansichar']    := FormatAnsiChar;
  FFormatters['currency']    := FormatCurrency;
  FFormatters['object']      := FormatObject;
  FFormatters['enum']        := FormatEnum;
  FFormatters['guid']        := FormatGuid;

  // Auto-detection without a type definition: maps primitive type ids
  // to the formatter that handles them. The table is consulted for a
  // whole name whose type index could not be resolved in its unit, and
  // for the member the evaluator makes up for a property it resolved
  // through the run-time type information when the type definitions do
  // not declare that property (Member.PrimitiveTypeId;
  // TVariableEvaluator.RttiPropertyMember). A field, a local, a unit
  // variable or a declared property is read by the definition of its
  // type instead (TVariableEvaluator.FormatterForUnitType). Narrow
  // integer types (Byte / Word / SmallInt / ShortInt / Boolean) map to
  // "int".
  FPrimitiveTypeFormatters := Collections.NewPlainKeyValue<UInt16, String>;
  FPrimitiveTypeFormatters[$03FD] := 'int';        // Integer / LongInt
  FPrimitiveTypeFormatters[$0411] := 'int';        // Byte
  FPrimitiveTypeFormatters[$0415] := 'int';        // Word
  FPrimitiveTypeFormatters[$0409] := 'int64';      // Int64
  FPrimitiveTypeFormatters[$0401] := 'string';     // UnicodeString
  FPrimitiveTypeFormatters[$0419] := 'single';     // Single
  FPrimitiveTypeFormatters[$041D] := 'double';     // Double
  FPrimitiveTypeFormatters[$0421] := 'extended';   // Extended
  FPrimitiveTypeFormatters[$0425] := 'bool';       // Boolean (body=15 form)
  FPrimitiveTypeFormatters[$0429] := 'currency';   // Currency (body=15 form)
  // Single-byte primitive ids. Two channels feed these:
  //   * the LOCAL_TAG record's byte+3 slot (BPRel locals),
  //   * the $27 tag's byte+3 slot (top-level primitive globals).
  // The numbers are type numbers of the main program of the fixture: a
  // type number means another type in every unit, which is why the table
  // is the last resort.
  FPrimitiveTypeFormatters[$02] := 'int';          // Integer / LongInt
  FPrimitiveTypeFormatters[$04] := 'string';       // UnicodeString
  FPrimitiveTypeFormatters[$08] := 'int64';        // Int64
  FPrimitiveTypeFormatters[$0A] := 'int';          // Cardinal / UInt32
  FPrimitiveTypeFormatters[$0C] := 'shortstring';  // ShortString
  FPrimitiveTypeFormatters[$1C] := 'ansistring';   // AnsiString
  FPrimitiveTypeFormatters[$1E] := 'widestring';   // WideString
  // The evaluator drives off Self via IEvalProcessAccess (no-op
  // refcounted, so this interface reference does not own the lifetime).
  FEvaluator := TVariableEvaluator.Create(Self);
end;

procedure TDebugger.IgnoreException(const AClassName: String);
begin
  // FIgnoredExceptions is read by the debug-event loop (HandleException,
  // on TDebuggerThread) and mutated here from the MCP request thread, so
  // every touch goes through FExceptionLock.
  FExceptionLock.Enter;
  try
    for var I: Integer := 0 to FIgnoredExceptions.Count - 1 do
      if SameText(FIgnoredExceptions[I], AClassName) then Exit;
    FIgnoredExceptions.Add(AClassName);
  finally
    FExceptionLock.Leave;
  end;
end;

procedure TDebugger.UnignoreException(const AClassName: String);
begin
  FExceptionLock.Enter;
  try
    for var I: Integer := FIgnoredExceptions.Count - 1 downto 0 do
      if SameText(FIgnoredExceptions[I], AClassName) then
        FIgnoredExceptions.Delete(I);
  finally
    FExceptionLock.Leave;
  end;
end;

procedure TDebugger.IgnoreExceptionCode(ACode: Cardinal);
begin
  FExceptionLock.Enter;
  try
    for var I: Integer := 0 to FIgnoredExceptionCodes.Count - 1 do
      if FIgnoredExceptionCodes[I] = ACode then Exit;
    FIgnoredExceptionCodes.Add(ACode);
  finally
    FExceptionLock.Leave;
  end;
end;

procedure TDebugger.UnignoreExceptionCode(ACode: Cardinal);
begin
  FExceptionLock.Enter;
  try
    for var I: Integer := FIgnoredExceptionCodes.Count - 1 downto 0 do
      if FIgnoredExceptionCodes[I] = ACode then
        FIgnoredExceptionCodes.Delete(I);
  finally
    FExceptionLock.Leave;
  end;
end;

function TDebugger.IsExceptionIgnored(const AClassName: String): Boolean;
begin
  Result := False;
  if AClassName = '' then Exit;
  FExceptionLock.Enter;
  try
    for var I: Integer := 0 to FIgnoredExceptions.Count - 1 do
      if SameText(FIgnoredExceptions[I], AClassName) then Exit(True);
  finally
    FExceptionLock.Leave;
  end;
end;

function TDebugger.IsExceptionCodeIgnored(ACode: Cardinal): Boolean;
begin
  Result := False;
  FExceptionLock.Enter;
  try
    for var I: Integer := 0 to FIgnoredExceptionCodes.Count - 1 do
      if FIgnoredExceptionCodes[I] = ACode then Exit(True);
  finally
    FExceptionLock.Leave;
  end;
end;

function TDebugger.GetIgnoredExceptions: TArray<String>;
begin
  FExceptionLock.Enter;
  try
    SetLength(Result, FIgnoredExceptions.Count);
    for var I: Integer := 0 to FIgnoredExceptions.Count - 1 do
      Result[I] := FIgnoredExceptions[I];
  finally
    FExceptionLock.Leave;
  end;
end;

function TDebugger.GetIgnoredExceptionCodes: TArray<Cardinal>;
begin
  FExceptionLock.Enter;
  try
    SetLength(Result, FIgnoredExceptionCodes.Count);
    for var I: Integer := 0 to FIgnoredExceptionCodes.Count - 1 do
      Result[I] := FIgnoredExceptionCodes[I];
  finally
    FExceptionLock.Leave;
  end;
end;

function TDebugger.ReadExceptionClassName(const AExceptionRecord: TExceptionRecord): String;
var
  Buffer          : TBytes;
  ClassNamePtr    : UIntPtr;
  Len             : Byte;
  ObjPtr          : UIntPtr;
  VMTClassNameOfs : Integer;
  VMTPtr          : UIntPtr;

begin
  Result := '';
  if (AExceptionRecord.ExceptionCode <> EXCEPTION_DELPHI_LANGUAGE) or (AExceptionRecord.NumberParameters < 2) then
    Exit;

  ObjPtr := UIntPtr(AExceptionRecord.ExceptionInformation[1]);
  if ObjPtr = 0 then
    Exit;

  VMTPtr := ReadTargetPointer(Pointer(ObjPtr));
  if VMTPtr = 0 then
    Exit;

  // vmtClassName offset depends on target bitness and CPP_ABI_SUPPORT
  // Win32: vmtClassName = -56 (no CPP_ABI_ADJUST)
  // Win64: vmtClassName = -112 - 3*8 = -136 (CPP_ABI_ADJUST = 24)
  if FTargetIs32Bit then
    VMTClassNameOfs := 56
  else
    VMTClassNameOfs := 136;

  ClassNamePtr := ReadTargetPointer(Pointer(VMTPtr - UIntPtr(VMTClassNameOfs)));
  if ClassNamePtr = 0 then
    Exit;

  Buffer := ReadProcessMemory(Pointer(ClassNamePtr), 256);
  if FTargetIs32Bit then
  begin
    // Win32: plain ShortString (Length: Byte + Data)
    if Length(Buffer) > 1 then
    begin
      Len := Buffer[0];
      if (Len > 0) and (1 + Integer(Len) <= Length(Buffer)) then
        Result := TEncoding.ANSI.GetString(Buffer, 1, Len);
    end;
  end
  else
  begin
    // Win64: plain ShortString (same as Win32)
    if Length(Buffer) > 1 then
    begin
      Len := Buffer[0];
      if (Len > 0) and (1 + Integer(Len) <= Length(Buffer)) then
        Result := TEncoding.ANSI.GetString(Buffer, 1, Len);
    end;
  end;
end;

destructor TDebugger.Destroy;
begin
  Terminate;
  StopOutputReaders;
  FFinishedEvent.Free;
  FReadyEvent.Free;
  FBreakpointHitEvent.Free;
  FCallReturnEvent.Free;
  FContinueEvent.Free;
  FBreakpointLock.Free;
  FExceptionLock.Free;
  FOutputLock.Free;
  FEvaluator.Free;
  FLocalsReader.Free;
  FTd32Reader.Free;
  FMapScanner.Free;
  if FProcessHandle <> 0 then
    CloseHandle(FProcessHandle);
  if FThreadHandle <> 0 then
    CloseHandle(FThreadHandle);
  inherited Destroy;
end;

procedure TDebugger.Terminate;
begin
  if FTerminated then
    Exit;
  FTerminated := True;

  if FProcessHandle <> 0 then
    Winapi.Windows.TerminateProcess(FProcessHandle, 1);

  FContinueEvent.SetEvent;
  FFinishedEvent.WaitFor(5000);
end;

procedure TDebugger.Detach;
var
  Context: TContext;
  {$IFDEF CPUX64}
  Wow64Context: TWow64Context;
  {$ENDIF}
begin
  if FTerminated then
    Exit;
  FTerminated := True;

  for var e in FActiveThreads do
  begin
    var LThreadHandle := e.Value;
    if GetTargetContext(LThreadHandle, CONTEXT_FULL or CONTEXT_DEBUG_REGISTERS, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF}) then
    begin
      {$IFDEF CPUX64}
      if FTargetIs32Bit then
      begin
        Wow64Context.Dr0 := 0;
        Wow64Context.Dr1 := 0;
        Wow64Context.Dr2 := 0;
        Wow64Context.Dr3 := 0;
        Wow64Context.Dr7 := Wow64Context.Dr7 and not Cardinal($FF);
      end
      else
      {$ENDIF}
      begin
        Context.Dr0 := 0;
        Context.Dr1 := 0;
        Context.Dr2 := 0;
        Context.Dr3 := 0;
        Context.Dr7 := Context.Dr7 and not $FF;
      end;
      SetTargetContext(LThreadHandle, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
    end;
  end;

  DebugActiveProcessStop(FProcessId);
  FContinueEvent.SetEvent;
  FFinishedEvent.WaitFor(5000);
end;

procedure TDebugger.ResumeExecution;
begin
  // A plain continue abandons whatever step was pending -- including a
  // return breakpoint left armed by a step-over whose callee never
  // returned (it raised, or a user breakpoint / exception paused it).
  CancelPendingStep;
  FBreakpointHitEvent.ResetEvent;
  FContinueEvent.SetEvent;
end;

/// <summary>
///   Drops every trace of an unfinished step: the step mode, the
///   temporary return breakpoint of a stepped-over call and the call
///   tracking state. Safe to call when no step is pending.
/// </summary>
procedure TDebugger.CancelPendingStep;
begin
  FStepType := stNone;
  FStepCallRetAddr := 0;
  FStepCallSp := 0;
  FStepPrevIp := 0;
  FStepPrevSp := 0;
  if FStepReturnBP <> nil then
  begin
    FBreakpointLock.Enter;
    try
      FBreakpoints.Remove(FStepReturnBP);
    finally
      FBreakpointLock.Leave;
    end;
    FStepReturnBP := nil;
  end;
end;

/// <summary>
///   Common start of StepInto / StepOver: records where the step starts
///   (source line, frame depth, instruction and stack pointer) and
///   releases the paused debug thread, which arms the trap flag.
/// </summary>
procedure TDebugger.BeginStep(AStepType: TStepType);
var
  Regs : TRegisters;
  Stack: TArray<TStackFrame>;
begin
  CancelPendingStep;
  FStepType := AStepType;
  FStepThreadId := FLastThreadId;
  Regs := GetRegisters(FLastThreadHit);
  FStepPrevIp := Regs.Eip;
  FStepPrevSp := Regs.Esp;
  Stack := GetStackTrace(FLastThreadHit);
  if Length(Stack) > 0 then
  begin
    FStepStartUnit := Stack[0].UnitName;
    FStepStartLine := Stack[0].LineNumber;
    FStepStartDepth := Length(Stack);
  end;
  FBreakpointHitEvent.ResetEvent;
  FContinueEvent.SetEvent;
end;

procedure TDebugger.StepInto;
begin
  BeginStep(stInto);
end;

procedure TDebugger.StepOver;
begin
  BeginStep(stOver);
end;

/// <summary>
///   True when fewer than four address-bound breakpoints exist, i.e. a
///   temporary return breakpoint would still get a debug register
///   (ApplyBreakpointsToThread hands Dr0..Dr3 to the first four).
/// </summary>
function TDebugger.HasFreeBreakpointSlot: Boolean;
var
  Used: Integer;
begin
  Used := 0;
  FBreakpointLock.Enter;
  try
    for var I: Integer := 0 to FBreakpoints.Count - 1 do
      if Assigned(FBreakpoints[I].Address) then
        Inc(Used);
  finally
    FBreakpointLock.Leave;
  end;
  Result := Used < 4;
end;

/// <summary>
///   True when the instruction at AAddress in the target is a CALL:
///   <c>E8</c> (rel32), <c>FF /2</c> / <c>FF /3</c> (indirect near / far)
///   or, on x86 only, <c>9A</c> (direct far), behind any legacy prefixes
///   and, on x64, a REX prefix. Hardware breakpoints leave the code bytes
///   untouched, so the read sees the real instruction.
/// </summary>
function TDebugger.IsCallInstructionAt(AAddress: UIntPtr): Boolean;
var
  Code: TBytes;
  I   : Integer;
begin
  Result := False;
  if AAddress = 0 then Exit;
  Code := ReadProcessMemory(Pointer(AAddress), 16);
  I := 0;
  while (I < Length(Code)) and
        (Code[I] in [$26, $2E, $36, $3E, $64, $65, $66, $67, $F2, $F3]) do
    Inc(I);
  if (not FTargetIs32Bit) and (I < Length(Code)) and ((Code[I] and $F0) = $40) then
    Inc(I);   // REX
  if I >= Length(Code) then Exit;
  case Code[I] of
    $E8: Result := True;
    $9A: Result := FTargetIs32Bit;
    $FF: Result := (I + 1 < Length(Code)) and (((Code[I + 1] shr 3) and 7) in [2, 3]);
  end;
end;

/// <summary>
///   Forgets a continue that was signalled earlier, so that the wait which
///   follows only ends on one that is asked for from now on. The debug
///   loop has to call this BEFORE it tells anyone that the target has
///   paused or that a call in the target has returned -- by an event or by
///   a callback. Whoever is told may ask for the next continue, step or
///   call at once; clearing the signal after the announcement wiped out
///   such a request, and the target stayed frozen with the caller waiting
///   for a pause that could not come.
/// </summary>
procedure TDebugger.ClearContinueSignal;
begin
  FContinueEvent.ResetEvent;
end;

procedure TDebugger.WaitForReady(Timeout: Cardinal);
begin
  FReadyEvent.WaitFor(Timeout);
end;

function TDebugger.WaitForBreakpoint(Timeout: Cardinal): TBreakpoint;
begin
  if FBreakpointHitEvent.WaitFor(Timeout) = wrSignaled then
    Result := FLastBreakpointHit
  else
    Result := nil;
end;

{$IFDEF CPUX64}
function TDebugger.GetContextFlags(AFlags: Cardinal): Cardinal;
begin
  if FTargetIs32Bit then
  begin
    Result := 0;
    if (AFlags and CONTEXT_CONTROL) = CONTEXT_CONTROL then
      Result := Result or Cardinal(WOW64_CONTEXT_CONTROL);
    if (AFlags and CONTEXT_INTEGER) = CONTEXT_INTEGER then
      Result := Result or Cardinal(WOW64_CONTEXT_INTEGER);
    if (AFlags and CONTEXT_DEBUG_REGISTERS) = CONTEXT_DEBUG_REGISTERS then
      Result := Result or Cardinal(WOW64_CONTEXT_DEBUG_REGISTERS);
    if (AFlags and CONTEXT_FULL) = CONTEXT_FULL then
      Result := Result or Cardinal(WOW64_CONTEXT_FULL);
  end
  else
    Result := AFlags;
end;
{$ENDIF}

function TDebugger.GetTargetContext(AThreadHandle: THandle; AFlags: Cardinal;
  out AContext: TContext{$IFDEF CPUX64}; out AWow64Context: TWow64Context{$ENDIF}): Boolean;
{$IFDEF CPUX64}
var
  Buf: PContext;
{$ENDIF}
begin
  {$IFDEF CPUX64}
  FillChar(AWow64Context, SizeOf(AWow64Context), 0);
  if FTargetIs32Bit then
  begin
    AWow64Context.ContextFlags := GetContextFlags(AFlags);
    Result := Wow64GetThreadContext(AThreadHandle, AWow64Context);
    Exit;
  end;
  // TContext on x64 requires 16-byte alignment for XMM register area.
  // Delphi may not align stack variables to 16 bytes, so heap-allocate.
  GetMem(Buf, SizeOf(TContext) + 15);
  try
    var AlignedCtx := PContext((UIntPtr(Buf) + 15) and not UIntPtr(15));
    FillChar(AlignedCtx^, SizeOf(TContext), 0);
    AlignedCtx.ContextFlags := AFlags;
    Result := GetThreadContext(AThreadHandle, AlignedCtx^);
    if Result then
      Move(AlignedCtx^, AContext, SizeOf(TContext))
    else
      FillChar(AContext, SizeOf(AContext), 0);
  finally
    FreeMem(Buf);
  end;
  {$ELSE}
  FillChar(AContext, SizeOf(AContext), 0);
  AContext.ContextFlags := AFlags;
  Result := GetThreadContext(AThreadHandle, AContext);
  {$ENDIF}
end;

function TDebugger.SetTargetContext(AThreadHandle: THandle;
  var AContext: TContext{$IFDEF CPUX64}; var AWow64Context: TWow64Context{$ENDIF}): Boolean;
{$IFDEF CPUX64}
var
  Buf: PContext;
{$ENDIF}
begin
  {$IFDEF CPUX64}
  if FTargetIs32Bit then
    Exit(Wow64SetThreadContext(AThreadHandle, AWow64Context));
  GetMem(Buf, SizeOf(TContext) + 15);
  try
    var AlignedCtx := PContext((UIntPtr(Buf) + 15) and not UIntPtr(15));
    Move(AContext, AlignedCtx^, SizeOf(TContext));
    Result := SetThreadContext(AThreadHandle, AlignedCtx^);
  finally
    FreeMem(Buf);
  end;
  {$ELSE}
  Result := SetThreadContext(AThreadHandle, AContext);
  {$ENDIF}
end;

function TDebugger.ReadTargetPointer(AAddress: Pointer): UIntPtr;
var
  BytesRead: NativeUInt;
  Val32: Cardinal;
begin
  Result := 0;
  if FTargetIs32Bit then
  begin
    Val32 := 0;
    Winapi.Windows.ReadProcessMemory(FProcessHandle, AAddress, @Val32, 4, BytesRead);
    Result := Val32;
  end
  else
    Winapi.Windows.ReadProcessMemory(FProcessHandle, AAddress, @Result, SizeOf(Pointer), BytesRead);
end;

function TDebugger.ReadProcessMemory(AAddress: Pointer; ASize: NativeUInt): TBytes;
var
  BytesRead: NativeUInt;
begin
  SetLength(Result, ASize);
  if (ASize > 0) and (not Winapi.Windows.ReadProcessMemory(FProcessHandle, AAddress, @Result[0], ASize, BytesRead)) then
    SetLength(Result, 0);
end;

function TDebugger.RegisterParamBytes(const ARegs: TRegisters; ARegParamIdx: Byte): TBytes;
var
  Val: UInt64;
begin
  Val := 0;
  if FTargetIs32Bit then
  begin
    case ARegParamIdx of
      0: Val := UInt64(UInt32(ARegs.Eax));
      1: Val := UInt64(UInt32(ARegs.Edx));
      2: Val := UInt64(UInt32(ARegs.Ecx));
    else
      SetLength(Result, 0);
      Exit;
    end;
  end
  else
  begin
    {$IFDEF CPUX64}
    case ARegParamIdx of
      0: Val := UInt64(ARegs.Ecx);  // RCX
      1: Val := UInt64(ARegs.Edx);  // RDX
      2: Val := UInt64(ARegs.R8);
      3: Val := UInt64(ARegs.R9);
    else
      SetLength(Result, 0);
      Exit;
    end;
    {$ELSE}
    SetLength(Result, 0);
    Exit;
    {$ENDIF}
  end;
  SetLength(Result, 8);
  Move(Val, Result[0], 8);
end;

function TDebugger.GetRegisters(AThreadHandle: THandle): TRegisters;
var
  Context: TContext;
  {$IFDEF CPUX64}
  Wow64Context: TWow64Context;
  {$ENDIF}
begin
  FillChar(Result, SizeOf(Result), 0);
  if not GetTargetContext(AThreadHandle, CONTEXT_FULL, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF}) then
    Exit;
  {$IFDEF CPUX64}
  if FTargetIs32Bit then
  begin
    Result.Eip := Wow64Context.Eip;
    Result.Esp := Wow64Context.Esp;
    Result.Ebp := Wow64Context.Ebp;
    Result.Eax := Wow64Context.Eax;
    Result.Ebx := Wow64Context.Ebx;
    Result.Ecx := Wow64Context.Ecx;
    Result.Edx := Wow64Context.Edx;
    Result.Esi := Wow64Context.Esi;
    Result.Edi := Wow64Context.Edi;
    Result.EFlags := Wow64Context.EFlags;
  end
  else
  begin
    Result.Eip := Context.Rip;
    Result.Esp := Context.Rsp;
    Result.Ebp := Context.Rbp;
    Result.Eax := Context.Rax;
    Result.Ebx := Context.Rbx;
    Result.Ecx := Context.Rcx;
    Result.Edx := Context.Rdx;
    Result.Esi := Context.Rsi;
    Result.Edi := Context.Rdi;
    Result.EFlags := Context.EFlags;
    Result.R8  := Context.R8;
    Result.R9  := Context.R9;
    Result.R10 := Context.R10;
    Result.R11 := Context.R11;
    Result.R12 := Context.R12;
    Result.R13 := Context.R13;
    Result.R14 := Context.R14;
    Result.R15 := Context.R15;
  end;
  {$ELSE}
  Result.Eip := Context.Eip;
  Result.Esp := Context.Esp;
  Result.Ebp := Context.Ebp;
  Result.Eax := Context.Eax;
  Result.Ebx := Context.Ebx;
  Result.Ecx := Context.Ecx;
  Result.Edx := Context.Edx;
  Result.Esi := Context.Esi;
  Result.Edi := Context.Edi;
  Result.EFlags := Context.EFlags;
  {$ENDIF}
end;

function TDebugger.GetStackSlots(AThreadHandle: THandle; AMaxSlots: Integer): TArray<TStackSlot>;
var
  Regs      : TRegisters;
  RelativeVA: UInt64;
  ResultList: IList<TStackSlot>;
  Slot      : TStackSlot;
  SymbolName: String;
  Val       : UIntPtr;
begin
  Regs := GetRegisters(AThreadHandle);
  ResultList := Collections.NewPlainList<TStackSlot>;
  for var I: Integer := 0 to AMaxSlots - 1 do
  begin
    Slot.Offset := -(I * FTargetPointerSize);
    Slot.Address := PByte(Regs.Ebp) + Slot.Offset;

    if NativeInt(Slot.Address) < NativeInt(Regs.Esp) then
      Break;

    Val := ReadTargetPointer(Slot.Address);
    Slot.Value := Val;
    Slot.Interpretation := '';

    if Val <> 0 then
    begin
      if (Val > FBaseAddress) and (Val < FBaseAddress + $1000000) then
      begin
        RelativeVA := Val - FBaseAddress - $1000;
        SymbolName := FMapScanner.ProcNameFromAddr(RelativeVA);
        if SymbolName <> '' then
          Slot.Interpretation := 'Points to ' + SymbolName;
      end;

      if (Slot.Interpretation = '') and (Val < $10000) then
        Slot.Interpretation := IntToStr(Val);

      if Slot.Interpretation = '' then
        Slot.Interpretation := '$' + IntToHex(Val, FTargetPointerSize * 2);
    end
    else
      Slot.Interpretation := '0';

    ResultList.Add(Slot);
  end;
  Result := ResultList.AsArray;
end;

function TDebugger.GetStackFrameInfo(AThreadHandle: THandle): TStackFrameInfo;
var
  Buf       : TBytes;
  IdxOffset : Integer;
  P         : Integer;
  Regs      : TRegisters;
  RelativeVA: UInt64;
begin
  FillChar(Result, SizeOf(Result), 0);
  if not Assigned(FMapScanner) then
    Exit;

  Regs := GetRegisters(AThreadHandle);
  RelativeVA := Regs.Eip - FBaseAddress - $1000;

  Result.ProcedureName := FMapScanner.ProcNameFromAddr(RelativeVA, IdxOffset);
  if Result.ProcedureName = '' then
    Exit;

  Result.StartAddress := Pointer(Regs.Eip - UIntPtr(IdxOffset));

  // Analyze prologue
  Buf := ReadProcessMemory(Result.StartAddress, 64);
  if Length(Buf) < 3 then
    Exit;

  P := 0;
  if not FTargetIs32Bit then
  begin
    // Delphi x64 prologue: callee-saved register pushes, then
    // sub rsp, N, then mov rbp, rsp. The register-push set is variable
    // (push rbp is always there; push rdi / push rsi / push rbx / etc.
    // appear when the function uses those registers). Each non-extended
    // register push is one byte ($50..$57); each R8..R15 push is two
    // bytes ($41 $50..$57). Skip all of them before looking for sub rsp.
    while P < Length(Buf) do
    begin
      if Buf[P] in [$50..$57] then
        Inc(P)
      else if (Buf[P] = $41) and (P + 1 < Length(Buf)) and (Buf[P + 1] in [$50..$57]) then
        Inc(P, 2)
      else
        Break;
      Inc(Result.PushCount);
    end;
    // sub rsp, imm8 (48 83 EC XX)
    if (P + 3 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $83) and (Buf[P+2] = $EC) then
      Result.LocalSize := Buf[P+3]
    // sub rsp, imm32 (48 81 EC XX XX XX XX)
    else if (P + 6 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $81) and (Buf[P+2] = $EC) then
      Result.LocalSize := PLongWord(@Buf[P+3])^
    // add rsp, -imm8 (48 83 C4 XX; dcc64 emits 48 83 C4 80 for a 128-byte frame)
    else if (P + 3 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $83) and (Buf[P+2] = $C4) and
            (ShortInt(Buf[P+3]) < 0) then
      Result.LocalSize := -Integer(ShortInt(Buf[P+3]))
    // add rsp, -imm32 (48 81 C4 XX XX XX XX)
    else if (P + 6 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $81) and (Buf[P+2] = $C4) and
            (LongInt(PLongInt(@Buf[P+3])^) < 0) then
      Result.LocalSize := -LongInt(PLongInt(@Buf[P+3])^);
    // After sub rsp, the compiler emits mov rbp, rsp (48 8B EC or 48 89 E5)
    // We don't need to advance P further since LocalSize is already determined.
  end
  else
  begin
    // x86 (32-bit) prologue analysis
    // Skip push ebp (55) and mov ebp, esp (8B EC)
    if (Buf[P] = $55) then Inc(P);
    if (P < Length(Buf) - 1) and (Buf[P] = $8B) and (Buf[P+1] = $EC) then Inc(P, 2);
    if P < Length(Buf) then
    begin
      // push ecx (51) - common optimization for 4-byte local
      if (Buf[P] = $51) then
        Result.LocalSize := 4
      // sub esp, imm8 (83 EC XX)
      else if (Buf[P] = $83) and (Buf[P+1] = $EC) then
        Result.LocalSize := Buf[P+2]
      // sub esp, imm32 (81 EC XX XX XX XX)
      else if (Buf[P] = $81) and (Buf[P+1] = $EC) then
        Result.LocalSize := PLongWord(@Buf[P+2])^
      // add esp, -imm8 (83 C4 XX)
      else if (Buf[P] = $83) and (Buf[P+1] = $C4) and (ShortInt(Buf[P+2]) < 0) then
        Result.LocalSize := -ShortInt(Buf[P+2])
      // add esp, -imm32 (81 C4 XX XX XX XX)
      else if (Buf[P] = $81) and (Buf[P+1] = $C4) and (LongInt(PLongInt(@Buf[P+2])^) < 0) then
        Result.LocalSize := -LongInt(PLongInt(@Buf[P+2])^);
    end;
  end;
end;

/// <summary>
///   Distance from RBP to the anchor the .rsm frame offsets of a Win64
///   routine are relative to, given the prologue's <c>sub rsp, N</c>.
///   RBP is loaded after the allocation and is 16-byte aligned; the anchor
///   is the highest 16-byte boundary inside the allocation. With an odd
///   number of pushes (just <c>push rbp</c>) N is a multiple of 16 and the
///   anchor is the top of the allocation. With an even number (a second
///   callee-saved register) the compiler allocates 8 bytes more to keep
///   the stack aligned, and that padding lies ABOVE the locals, so adding
///   N itself read every local 8 bytes too high. Seen in the fixture as
///   I21PlaceNextTo (<c>push rbp; push rbx; sub rsp,$48</c>, LI21Top at
///   offset -4 stored to [rbp+$3C]) and EdgeCaseLocalsProcedure
///   (<c>push rbp; push rdi; sub rsp,$88</c>, LocalBoolean at -57 stored
///   to [rbp+$47]). All 2157 framed routines of the Win64 fixture have N
///   mod 16 = 8 exactly when their push count is even.
/// </summary>
function TDebugger.Win64LocalsAnchorOffset(ALocalSize: Integer): Integer;
begin
  Result := ALocalSize and not 15;
end;

/// <summary>
///   Address the offsets of stack-passed parameters (lkStackParam) count
///   from: the slot the caller's frame pointer is saved in.
///   <para>Win32: that is where EBP points in a routine with a stack frame
///   (<c>push ebp; mov ebp,esp</c>). A routine without one is declined --
///   the slot would have to be reconstructed from the prologue's pushes and
///   allocation, and no compiled Pascal routine with stack parameters has
///   been seen without a frame.</para>
///   <para>Win64: RBP is loaded after the allocation and points to the
///   BOTTOM of the frame (<c>push rbp; [push reg]...; sub rsp,N; mov
///   rbp,rsp</c>), so the slot of the first push lies N bytes plus one
///   pointer per further push above it. Seen in the fixture: the fifth
///   parameter (offset +48) of TI21Derived.SetBounds is read from
///   [rbp+N+48] with one push, that of I21FramelessSum (three pushes,
///   N = $40) from [rbp+$80]. This is NOT the anchor of the routine's
///   locals (Win64LocalsAnchorOffset) once a second register is saved.</para>
/// </summary>
function TDebugger.TryGetStackParamBase(AThreadHandle: THandle; const ARegs: TRegisters;
  AProcStart: Pointer; out ABase: NativeInt): Boolean;
var
  FrameInfo: TStackFrameInfo;
begin
  ABase := 0;
  if FTargetIs32Bit then
  begin
    if not ProcUsesEbpFrame(AProcStart) then
      Exit(False);
    ABase := NativeInt(ARegs.Ebp);
    Exit(True);
  end;
  FrameInfo := GetStackFrameInfo(AThreadHandle);
  if FrameInfo.PushCount < 1 then
    Exit(False);
  ABase := NativeInt(ARegs.Ebp) + FrameInfo.LocalSize + (FrameInfo.PushCount - 1) * 8;
  Result := True;
end;

/// <summary>
///   The live value of the register a parameter / local record names with
///   its register form (TRsmLocal.CpuRegIndex). The numbers are the
///   compiler's: on a 32-bit target 0 = EAX, 1 = EDX, 2 = ECX (the order
///   the register convention passes parameters in), 3 = EBX, 4 = ESI,
///   5 = EDI; on a 64-bit target the processor's own encoding, 0 = RAX,
///   1 = RCX, 2 = RDX, 3 = RBX, 6 = RSI, 7 = RDI, 8..15 = R8..R15. False
///   for every other number (the stack and frame pointers, the
///   floating-point registers from 16 on). See DPT.Rsm.Format.md §4.2
///   "Register numbers".
/// </summary>
function TDebugger.TryGetRecordRegister(const ARegs: TRegisters; ACpuRegIndex: Byte;
  out AValue: UIntPtr): Boolean;
begin
  Result := True;
  AValue := 0;
  if FTargetIs32Bit then
    case ACpuRegIndex of
      0: AValue := ARegs.Eax;
      1: AValue := ARegs.Edx;
      2: AValue := ARegs.Ecx;
      3: AValue := ARegs.Ebx;
      4: AValue := ARegs.Esi;
      5: AValue := ARegs.Edi;
    else
      Result := False;
    end
  else
    case ACpuRegIndex of
      0: AValue := ARegs.Eax;
      1: AValue := ARegs.Ecx;
      2: AValue := ARegs.Edx;
      3: AValue := ARegs.Ebx;
      6: AValue := ARegs.Esi;
      7: AValue := ARegs.Edi;
      {$IFDEF CPUX64}
      8 : AValue := ARegs.R8;
      9 : AValue := ARegs.R9;
      10: AValue := ARegs.R10;
      11: AValue := ARegs.R11;
      12: AValue := ARegs.R12;
      13: AValue := ARegs.R13;
      14: AValue := ARegs.R14;
      15: AValue := ARegs.R15;
      {$ENDIF}
    else
      Result := False;
    end;
end;

/// <summary>
///   Reads a parameter from the register its record declares (register
///   form, TRsmLocal.CpuRegIndex). That is where the parameter is in the
///   body of the routine: the register it arrived in, or the one the
///   routine moved it to -- a callee-saved one when it calls others, a
///   scratch register in a routine that calls nothing. False for a record
///   without a register and for a register this debugger does not read (a
///   floating-point one).
/// </summary>
function TDebugger.TryReadDeclaredParamRegister(const ARegs: TRegisters;
  ACpuRegIndex: Byte; out ABytes: TBytes): Boolean;
var
  Val: UIntPtr;
begin
  ABytes := nil;
  if not TryGetRecordRegister(ARegs, ACpuRegIndex, Val) then
    Exit(False);
  SetLength(ABytes, 8);
  FillChar(ABytes[0], 8, 0);
  if FTargetIs32Bit then
    PCardinal(@ABytes[0])^ := Cardinal(Val)
  else
    PUInt64(@ABytes[0])^ := UInt64(Val);
  Result := True;
end;

/// <summary>
///   Finds the home slot of a register parameter by decoding a Win64
///   prologue instruction by instruction:
///   <c>push rbp; [push reg]...; sub rsp,N; mov rbp,rsp</c>, then the run
///   of spill stores <c>mov [rbp+disp], reg</c>. Skipped in that run are
///   <c>movss / movsd</c> for floating-point parameters and
///   <c>mov [rbp+disp], imm32</c>, with which a routine that creates an
///   anonymous method clears its managed locals in front of the parameter
///   stores. ACode holds the routine's first bytes. The store's operand
///   size is returned in AStoreWidth: 8 with REX.W, 2 with the <c>66</c>
///   prefix, 1 for the byte opcode, else 4 -- an Integer parameter in RCX
///   is spilled as <c>89 4D disp</c>, without any REX prefix. The walk ends
///   at the first instruction that is none of these, so nothing in the
///   body can match.
/// </summary>
function TDebugger.TryFindRegParamSpillInX64Prologue(const ACode: TBytes;
  ARegParamIdx: Byte; out ADispFromFramePtr: Integer;
  out AStoreWidth: Integer): Boolean;
var
  Disp   : Integer;
  HasOp66: Boolean;
  Len    : Integer;
  ModRM  : Byte;
  P      : Integer;
  Q      : Integer;
  Reg    : Integer;
  Rex    : Byte;
  Wanted : Integer;
begin
  Result := False;
  ADispFromFramePtr := 0;
  AStoreWidth := 4;
  case ARegParamIdx of
    0: Wanted := 1;   // RCX
    1: Wanted := 2;   // RDX
    2: Wanted := 8;   // R8
    3: Wanted := 9;   // R9
  else
    Exit;
  end;
  Len := Length(ACode);

  // Register pushes.
  P := 0;
  while P + 1 < Len do
    if ACode[P] in [$50..$57] then
      Inc(P)
    else if (ACode[P] = $41) and (ACode[P + 1] in [$50..$57]) then
      Inc(P, 2)
    else
      Break;
  // sub rsp, imm8 / imm32 (or add rsp, -imm8 / -imm32)
  if (P + 3 < Len) and (ACode[P] = $48) and (ACode[P + 1] = $83) and
     ((ACode[P + 2] = $EC) or ((ACode[P + 2] = $C4) and (ShortInt(ACode[P + 3]) < 0))) then
    Inc(P, 4)
  else if (P + 6 < Len) and (ACode[P] = $48) and (ACode[P + 1] = $81) and
          ((ACode[P + 2] = $EC) or ((ACode[P + 2] = $C4) and (LongInt(PLongInt(@ACode[P + 3])^) < 0))) then
    Inc(P, 7);
  // mov rbp, rsp -- without it the stores are not RBP-relative.
  if (P + 2 < Len) and (ACode[P] = $48) and
     (((ACode[P + 1] = $8B) and (ACode[P + 2] = $EC)) or
      ((ACode[P + 1] = $89) and (ACode[P + 2] = $E5))) then
    Inc(P, 3)
  else
    Exit;

  while P + 3 < Len do
  begin
    Q := P;
    HasOp66 := False;
    Rex := 0;
    if ACode[Q] in [$F2, $F3] then
    begin
      // movsd / movss [rbp+disp], xmmN:  F2|F3 [REX] 0F 11 /r
      Inc(Q);
      if (ACode[Q] and $F0) = $40 then
        Inc(Q);
      if (Q + 2 >= Len) or (ACode[Q] <> $0F) or (ACode[Q + 1] <> $11) then
        Exit;
      Inc(Q, 2);
      ModRM := ACode[Q];
      if (ModRM and $07) <> 5 then Exit;
      case ModRM shr 6 of
        1: P := Q + 2;
        2: P := Q + 5;
      else
        Exit;
      end;
      Continue;
    end;
    if ACode[Q] = $66 then
    begin
      HasOp66 := True;
      Inc(Q);
    end;
    if (ACode[Q] and $F0) = $40 then
    begin
      Rex := ACode[Q];
      Inc(Q);
    end;
    if (Q + 2 < Len) and (ACode[Q] = $C7) and ((ACode[Q + 1] and $3F) = 5) and
       ((Rex and $01) = 0) and (not HasOp66) and ((ACode[Q + 1] shr 6) in [1, 2]) then
    begin
      // mov [rbp+disp], imm32:  [REX.W] C7 /0 disp imm32. A routine that
      // creates an anonymous method clears its managed locals in front of
      // the parameter stores.
      if (ACode[Q + 1] shr 6) = 1 then
        P := Q + 2 + 1 + 4
      else
        P := Q + 2 + 4 + 4;
      Continue;
    end;
    if (Q + 2 >= Len) or not (ACode[Q] in [$88, $89]) then
      Exit;
    ModRM := ACode[Q + 1];
    // Base must be RBP: rm = 101 without REX.B, mod = disp8 / disp32.
    if ((ModRM and $07) <> 5) or ((Rex and $01) <> 0) then
      Exit;
    case ModRM shr 6 of
      1:
        begin
          Disp := ShortInt(ACode[Q + 2]);
          P := Q + 3;
        end;
      2:
        begin
          if Q + 5 >= Len then Exit;
          Disp := PInteger(@ACode[Q + 2])^;
          P := Q + 6;
        end;
    else
      Exit;
    end;
    Reg := (ModRM shr 3) and $07;
    if (Rex and $04) <> 0 then
      Inc(Reg, 8);
    if Reg = Wanted then
    begin
      ADispFromFramePtr := Disp;
      if ACode[Q] = $88 then
        AStoreWidth := 1
      else if (Rex and $08) <> 0 then
        AStoreWidth := 8
      else if HasOp66 then
        AStoreWidth := 2
      else
        AStoreWidth := 4;
      Exit(True);
    end;
  end;
end;

function TDebugger.TryFindRegParamSpillDisp(AProcStart: Pointer;
  ARegParamIdx: Byte; out ADispFromFramePtr: Integer;
  out AStoreWidth: Integer): Boolean;
const
  // How far into the prologue to look for the spill store. Delphi emits
  // the spills immediately after the frame setup (verified: Win32 Self at
  // proc+4, Win64 Self at proc+8), so a small window suffices and keeps
  // us clear of body code that could contain coincidental byte runs.
  ScanWindow = 96;
var
  Buf  : TBytes;
  P    : Integer;
  Rex  : Byte;   // required REX prefix on x64 ($00 = none on x86)
  Op   : Byte;   // store opcode -- always $89 (MOV r/m, r) for these spills
  M8   : Byte;   // ModRM for the [framePtr + disp8]  form (mod=01, rm=EBP/RBP)
  M32  : Byte;   // ModRM for the [framePtr + disp32] form (mod=10, rm=EBP/RBP)
begin
  Result := False;
  ADispFromFramePtr := 0;
  AStoreWidth := 4;

  // Map the register-parameter index to the spill store's opcode bytes.
  // The store is `mov [framePtr + disp], <reg>`; the ModRM reg field
  // selects the source register, the rm field (101) selects EBP/RBP, and
  // the mod field selects disp8 ($40-block) vs disp32 ($80-block).
  Op := $89;
  if FTargetIs32Bit then
  begin
    Rex := $00;
    case ARegParamIdx of
      0: begin M8 := $45; M32 := $85; end;  // EAX (Self)
      1: begin M8 := $55; M32 := $95; end;  // EDX
      2: begin M8 := $4D; M32 := $8D; end;  // ECX
    else
      Exit;  // 4th+ scalar param is stack-passed; no register spill
    end;
  end
  else
  begin
    // x64: RCX/RDX use REX.W ($48); R8/R9 add REX.R ($4C) which extends
    // the ModRM reg field, so R8 reuses EAX's reg encoding and R9 ECX's.
    case ARegParamIdx of
      0: begin Rex := $48; M8 := $4D; M32 := $8D; end;  // RCX (Self)
      1: begin Rex := $48; M8 := $55; M32 := $95; end;  // RDX
      2: begin Rex := $4C; M8 := $45; M32 := $85; end;  // R8
      3: begin Rex := $4C; M8 := $4D; M32 := $8D; end;  // R9
    else
      Exit;  // 5th+ scalar param is stack-passed; no register spill
    end;
  end;

  Buf := ReadProcessMemory(AProcStart, ScanWindow);
  if Length(Buf) < 4 then
    Exit;

  // x64: read the spill block as instructions first. It finds the stores
  // the byte scan below cannot express -- a 32-bit or narrower parameter
  // is spilled WITHOUT the REX.W prefix (mov [rbp+40h],ecx = 89 4D 40) --
  // and cannot take the tail of another instruction for a store.
  if (not FTargetIs32Bit) and
     TryFindRegParamSpillInX64Prologue(Buf, ARegParamIdx, ADispFromFramePtr, AStoreWidth) then
    Exit(True);

  // Take the FIRST matching store: the prologue spill precedes any body
  // reload (which uses the MOV-load opcode $8B, not $89) and any later
  // store, so the earliest hit is the authoritative home slot.
  P := 0;
  while P < Length(Buf) - 3 do
  begin
    if FTargetIs32Bit then
    begin
      // §6.35: a sub-4-byte register param is spilled with a NARROW store
      // that shares the dword store's ModRM byte (DL and EDX both reg-code
      // 010, so `88 55 NN` and `89 55 NN` differ only in the opcode):
      //   88 <M8/M32>      -> byte store  (mov [ebp+disp],dl),  width 1
      //   66 89 <M8/M32>   -> word store  (mov [ebp+disp],dx),  width 2
      //   89 <M8/M32>      -> dword store (mov [ebp+disp],edx),  width 4
      // The 32-bit-only match used to miss the narrow forms, leaving the
      // caller on the stale live register. Try the narrow forms first; a
      // `66` prefix shifts the opcode/ModRM by one byte.
      if (Buf[P] = $88) and (Buf[P + 1] = M8) then
      begin
        ADispFromFramePtr := ShortInt(Buf[P + 2]);
        AStoreWidth := 1;
        Exit(True);
      end;
      if (Buf[P] = $88) and (Buf[P + 1] = M32) and (P + 6 <= Length(Buf)) then
      begin
        ADispFromFramePtr := PInteger(@Buf[P + 2])^;
        AStoreWidth := 1;
        Exit(True);
      end;
      if (Buf[P] = $66) and (Buf[P + 1] = $89) and (Buf[P + 2] = M8) then
      begin
        ADispFromFramePtr := ShortInt(Buf[P + 3]);
        AStoreWidth := 2;
        Exit(True);
      end;
      if (Buf[P] = $66) and (Buf[P + 1] = $89) and (Buf[P + 2] = M32) and
         (P + 7 <= Length(Buf)) then
      begin
        ADispFromFramePtr := PInteger(@Buf[P + 3])^;
        AStoreWidth := 2;
        Exit(True);
      end;
      if Buf[P] = Op then
      begin
        if Buf[P + 1] = M8 then
        begin
          ADispFromFramePtr := ShortInt(Buf[P + 2]);
          Exit(True);
        end;
        if (Buf[P + 1] = M32) and (P + 6 <= Length(Buf)) then
        begin
          ADispFromFramePtr := PInteger(@Buf[P + 2])^;
          Exit(True);
        end;
      end;
    end
    else
    begin
      // The prefix asked for carries REX.W: a store of all eight bytes.
      if (Buf[P] = Rex) and (Buf[P + 1] = Op) then
      begin
        if Buf[P + 2] = M8 then
        begin
          ADispFromFramePtr := ShortInt(Buf[P + 3]);
          AStoreWidth := 8;
          Exit(True);
        end;
        if (Buf[P + 2] = M32) and (P + 7 <= Length(Buf)) then
        begin
          ADispFromFramePtr := PInteger(@Buf[P + 3])^;
          AStoreWidth := 8;
          Exit(True);
        end;
      end;
    end;
    Inc(P);
  end;
end;

function TDebugger.ProcUsesEbpFrame(AProcStart: Pointer): Boolean;
var
  Buf: TBytes;
  P  : Integer;
begin
  // x86 Delphi establishes an EBP frame with `push ebp; mov ebp,esp`
  // (55 8B EC) right at the entry, before any other register pushes. The
  // FRAMELESS form (STACKFRAMES OFF / optimised) instead emits a run of
  // callee-saved register pushes (50..57, which may include `push ebp`
  // saving it merely as scratch) followed DIRECTLY by a stack allocation
  // with NO `mov ebp,esp`. So: skip the leading pushes, then a `mov
  // ebp,esp` means EBP frame, a bare stack-allocation means frameless.
  // Default True (EBP frame) for x64 and any ambiguous prologue, so a
  // genuine EBP frame is never mis-rebased onto ESP.
  Result := True;
  if not FTargetIs32Bit then
    Exit;
  Buf := ReadProcessMemory(AProcStart, 16);
  if Length(Buf) < 3 then
    Exit;
  P := 0;
  while (P < Length(Buf)) and (Buf[P] in [$50..$57]) do
    Inc(P);
  if P + 1 >= Length(Buf) then
    Exit;
  // mov ebp,esp == 8B EC (or 89 E5) -> genuine EBP frame.
  if ((Buf[P] = $8B) and (Buf[P + 1] = $EC)) or
     ((Buf[P] = $89) and (Buf[P + 1] = $E5)) then
    Exit(True);
  // A stack allocation with no preceding `mov ebp,esp` -> frameless:
  //   sub esp,imm8/imm32 (83 EC / 81 EC) or add esp,-imm8/-imm32
  //   (83 C4 <neg> / 81 C4 <neg>).
  if ((Buf[P] = $83) and (Buf[P + 1] = $EC)) or
     ((Buf[P] = $81) and (Buf[P + 1] = $EC)) then
    Exit(False);
  if (P + 2 < Length(Buf)) and (Buf[P] = $83) and (Buf[P + 1] = $C4) and
     (ShortInt(Buf[P + 2]) < 0) then
    Exit(False);
  if (P + 5 < Length(Buf)) and (Buf[P] = $81) and (Buf[P + 1] = $C4) and
     (PLongInt(@Buf[P + 2])^ < 0) then
    Exit(False);
  // Ambiguous: keep the historical EBP assumption.
end;

function TDebugger.TryFindRegParamRegSpill(AProcStart: Pointer;
  ARegParamIdx: Byte; const ARegs: TRegisters; out ABytes: TBytes): Boolean;
var
  Buf      : TBytes;
  P        : Integer;
  InboundRm: Byte;   // ModRM reg-code of the param's inbound register
  DestCode : Byte;   // ModRM reg-code of the move's destination register
  Val      : UIntPtr;
begin
  Result := False;
  ABytes := nil;
  if not FTargetIs32Bit then
    Exit;
  // x86 Delphi register convention: param 0=EAX(000), 1=EDX(010), 2=ECX(001).
  case ARegParamIdx of
    0: InboundRm := 0;  // EAX
    1: InboundRm := 2;  // EDX
    2: InboundRm := 1;  // ECX
  else
    Exit;  // 4th+ scalar param is stack-passed; no register
  end;
  Buf := ReadProcessMemory(AProcStart, 48);
  if Length(Buf) < 2 then
    Exit;
  P := 0;
  // Skip the leading callee-saved register pushes ($50..$57).
  while (P < Length(Buf)) and (Buf[P] in [$50..$57]) do
    Inc(P);
  // Skip the stack allocation (sub esp / add esp,-imm), if present.
  if (P + 2 < Length(Buf)) and (Buf[P] = $83) and (Buf[P + 1] in [$EC, $C4]) then
    Inc(P, 3)
  else if (P + 5 < Length(Buf)) and (Buf[P] = $81) and
          (Buf[P + 1] in [$EC, $C4]) then
    Inc(P, 6);
  // Inspect the run of register-direct MOVs that follows (the param
  // reg→reg spills, e.g. `8B DA 8B F0`). Stop at the first instruction that
  // is NOT such a MOV -- bounding the scan to the prologue so an immediate
  // byte further down can never be mis-read as a spill.
  while (P + 1 < Length(Buf)) and
        ((Buf[P] = $8B) or (Buf[P] = $89)) and ((Buf[P + 1] and $C0) = $C0) do
  begin
    DestCode := $FF;
    if Buf[P] = $8B then
    begin
      // 8B /r : reg field = destination, rm field = source.
      if (Buf[P + 1] and $07) = InboundRm then
        DestCode := (Buf[P + 1] shr 3) and $07;
    end
    else
    begin
      // 89 /r : reg field = source, rm field = destination.
      if ((Buf[P + 1] shr 3) and $07) = InboundRm then
        DestCode := Buf[P + 1] and $07;
    end;
    // Destination is a callee-saved register (EBX=3, ESI=6, EDI=7): the
    // param survives there across the body, so read its live value.
    if (DestCode = 3) or (DestCode = 6) or (DestCode = 7) then
    begin
      case DestCode of
        3: Val := ARegs.Ebx;
        6: Val := ARegs.Esi;
      else Val := ARegs.Edi;
      end;
      SetLength(ABytes, 8);
      FillChar(ABytes[0], 8, 0);
      PCardinal(@ABytes[0])^ := Cardinal(Val);
      Exit(True);
    end;
    Inc(P, 2);
  end;
end;

function TDebugger.GetStackTrace(AThreadHandle: THandle): TArray<TStackFrame>;
var
  Buf        : TBytes;
  Regs       : TRegisters;
  Frame      : TStackFrame;
  FramePtr   : UIntPtr;
  FrameSize  : Integer;
  Frames     : IList<TStackFrame>;
  IdxOffset  : Integer;
  P          : Integer;
  ProcStartVA: UInt64;
  Pushes     : Integer;
  RelativeVA : UInt64;
  ReturnAddr : UIntPtr;
begin
  try

  Regs := GetRegisters(AThreadHandle);
  if Regs.Eip = 0 then
    Exit(nil);

  FramePtr := Regs.Ebp;
  ReturnAddr := Regs.Eip;
  RelativeVA := 0;
  IdxOffset := 0;
  Frames := Collections.NewPlainList<TStackFrame>;

  while (Frames.Count < 50) and (ReturnAddr > FBaseAddress) do
  begin
    Frame.Address := Pointer(ReturnAddr);
    Frame.UnitName := '';
    Frame.ProcedureName := '';
    Frame.LineNumber := 0;

    if Assigned(FMapScanner) and (ReturnAddr >= FBaseAddress + $1000) and
       (ReturnAddr < FBaseAddress + $10000000) then
    begin
      RelativeVA := ReturnAddr - FBaseAddress - $1000;
      Frame.UnitName := FMapScanner.ModuleNameFromAddr(RelativeVA);
      Frame.ProcedureName := FMapScanner.ProcNameFromAddr(RelativeVA, IdxOffset);
      Frame.LineNumber := FMapScanner.LineNumberFromAddr(RelativeVA);
    end;

    Frames.Add(Frame);

    if FramePtr = 0 then Break;

    if (not FTargetIs32Bit) and Assigned(FMapScanner) and (Frame.ProcedureName <> '') then
    begin
      // x64: Delphi prologue is
      //   push rbp; [push <callee-saved reg>]...; sub rsp, N; mov rbp, rsp
      // so with K pushes the saved RBP is at [RBP + N + 8*(K-1)] and the
      // return address right above it. Counting only "push rbp" walked
      // into the locals of every routine that saves a second register
      // (about half of all framed routines) and ended the trace -- or
      // continued it with garbage -- one frame in.
      ProcStartVA := RelativeVA - UInt64(IdxOffset);
      FrameSize := 0;
      Buf := ReadProcessMemory(Pointer(FBaseAddress + $1000 + ProcStartVA), 32);
      if Length(Buf) >= 5 then
      begin
        P := 0;
        Pushes := 0;
        if Buf[P] = $55 then // push rbp
        begin
          Inc(P);
          Inc(Pushes);
          while P + 1 < Length(Buf) do
            if Buf[P] in [$50..$57] then
            begin
              Inc(P);
              Inc(Pushes);
            end
            else if (Buf[P] = $41) and (Buf[P + 1] in [$50..$57]) then
            begin
              Inc(P, 2);
              Inc(Pushes);
            end
            else
              Break;
        end;
        if (P + 3 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $83) and (Buf[P+2] = $EC) then
          FrameSize := Buf[P+3]
        else if (P + 6 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $81) and (Buf[P+2] = $EC) then
          FrameSize := PLongWord(@Buf[P+3])^
        else if (P + 3 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $83) and (Buf[P+2] = $C4) and
                (ShortInt(Buf[P+3]) < 0) then
          FrameSize := Cardinal(-Integer(ShortInt(Buf[P+3])))
        else if (P + 6 < Length(Buf)) and (Buf[P] = $48) and (Buf[P+1] = $81) and (Buf[P+2] = $C4) and
                (LongInt(PLongInt(@Buf[P+3])^) < 0) then
          FrameSize := Cardinal(-Int64(LongInt(PLongInt(@Buf[P+3])^)));
        if Pushes > 1 then
          Inc(FrameSize, (Pushes - 1) * 8);
      end;
      ReturnAddr := ReadTargetPointer(PByte(FramePtr) + FrameSize + 8);
      FramePtr := ReadTargetPointer(PByte(FramePtr) + FrameSize);
    end
    else
    begin
      // x86: classic EBP chain - [EBP] = saved EBP, [EBP+4] = return address
      ReturnAddr := ReadTargetPointer(PByte(FramePtr) + FTargetPointerSize);
      FramePtr := ReadTargetPointer(Pointer(FramePtr));
    end;

    if ReturnAddr = 0 then Break;
  end;

  Result := Frames.AsArray;

  except
    // Protect against range check errors or memory read failures during stack walk
  end;
end;

function TDebugger.GetThreadIds: TArray<Cardinal>;
var
  i: Integer;
begin
  SetLength(Result, FActiveThreads.Count);
  i := 0;
  for var e in FActiveThreads do
  begin
    Result[i] := e.Key;
    Inc(i);
  end;
end;

function TDebugger.SetThreadFocus(AThreadId: Cardinal): Boolean;
var
  LThreadHandle: THandle;
begin
  if FActiveThreads.TryGetValue(AThreadId, LThreadHandle) then
  begin
    FLastThreadId := AThreadId;
    FLastThreadHit := LThreadHandle;
    Result := True;
  end
  else
    Result := False;
end;

procedure TDebugger.LoadMapFile(const AMapFileName: string);
begin
  FreeAndNil(FMapScanner);
  if FileExists(AMapFileName) then
    FMapScanner := TMapFileParser.Create(AMapFileName);
  PatchRsmProcAddressesFromMap;
end;

/// <summary>
///   The preferred image base from the PE header of the executable
///   AExePath (OptionalHeader.ImageBase, 32- or 64-bit form); 0 when the
///   file is not a readable PE image.
/// </summary>
function ReadPreferredImageBase(const AExePath: String): UInt64;
const
  PeSignature    = $00004550;
  MagicPe32      = $010B;
  MagicPe32Plus  = $020B;
  FileHeaderSize = 20;
var
  Base32 : UInt32;
  LfaNew : UInt32;
  Magic  : Word;
  Sig    : UInt32;
  Stream : TFileStream;
begin
  Result := 0;
  try
    Stream := TFileStream.Create(AExePath, fmOpenRead or fmShareDenyNone);
    try
      if Stream.Size < $40 then Exit;
      Stream.Position := $3C;
      if Stream.Read(LfaNew, 4) <> 4 then Exit;
      if Int64(LfaNew) + 4 + FileHeaderSize + 32 > Stream.Size then Exit;
      Stream.Position := LfaNew;
      if (Stream.Read(Sig, 4) <> 4) or (Sig <> PeSignature) then Exit;
      Stream.Position := Int64(LfaNew) + 4 + FileHeaderSize;
      if Stream.Read(Magic, 2) <> 2 then Exit;
      if Magic = MagicPe32 then
      begin
        Stream.Position := Int64(LfaNew) + 4 + FileHeaderSize + 28;
        if Stream.Read(Base32, 4) = 4 then
          Result := Base32;
      end
      else if Magic = MagicPe32Plus then
      begin
        Stream.Position := Int64(LfaNew) + 4 + FileHeaderSize + 24;
        if Stream.Read(Result, 8) <> 8 then
          Result := 0;
      end;
    finally
      Stream.Free;
    end;
  except
    Result := 0;
  end;
end;

procedure TDebugger.LoadDebugInfoFromExe(const AExePath: string;
  AOnPhase: TProc<String>);
begin
  FreeAndNil(FLocalsReader);
  FreeAndNil(FTd32Reader);
  if not FileExists(AExePath) then
    Exit;
  FLocalsReader := TRsmReader.Create;
  FLocalsReader.OnPhase := AOnPhase;
  try
    FLocalsReader.LoadFromFile(AExePath);
  except
    FreeAndNil(FLocalsReader);
    raise;
  end;
  PatchRsmProcAddressesFromMap;
  FPreferredImageBase := ReadPreferredImageBase(AExePath);
  // Additively load the authoritative TD32 member->type graph when a
  // .tds / embedded TD32 is present; never let its absence or a parse
  // failure break the (RSM-backed) session.
  LoadTd32IfAvailable(AExePath, AOnPhase);
end;

procedure TDebugger.PatchRsmProcAddressesFromMap;
// The scanner decodes the address slot of every proc record that has
// one (Format.md §4.1), so a proc normally arrives with a non-zero
// SegmentOffset. This routine is the backstop for the entries that do
// not: records whose slot is empty (the Win64 forms of Format.md
// §6.51) and names known only from reference records. Such a proc
// sits at SegmentOffset = 0 and is invisible to FindProcContaining.
// The .map file lists every proc by name in the same segment-relative
// coordinates SegmentOffset uses, so we cross-reference: for each RSM
// proc with a missing offset, copy the .map's value into it. After
// patching, recompute proc Sizes by gap so FindProcContaining ranges
// become correct again.
var
  I       : Integer;
  P       : TRsmProc;
  VA      : UInt64;
  Patched : Boolean;
begin
  if (FLocalsReader = nil) or (FMapScanner = nil) then Exit;
  Patched := False;
  for I := 0 to FLocalsReader.Procs.Count - 1 do
  begin
    P := FLocalsReader.Procs[I];
    if P.SegmentOffset <> 0 then Continue;
    if P.Name = '' then Continue;
    // Only the name's index owner may borrow the .map address. An
    // address-less entry whose name now resolves to another routine (a
    // same-named twin that has code, Format.md §4.1) owns no code of its
    // own; giving it the twin's address would shadow the twin in
    // FindProcContaining and hand out the wrong locals.
    if FLocalsReader.FindProcByName(P.Name) <> I then Continue;
    VA := FMapScanner.VAFromSimpleName(P.Name);
    if VA = 0 then Continue;
    P.SegmentOffset := NativeUInt(VA);
    FLocalsReader.Procs[I] := P;
    Patched := True;
  end;
  if Patched then
    FLocalsReader.RecomputeProcSizes;
end;

procedure TDebugger.LoadTd32IfAvailable(const AExePath: string;
  AOnPhase: TProc<String>);
var
  Reader : TTd32Reader;
  TdsPath: string;
begin
  Reader := TTd32Reader.Create;
  try
    TdsPath := ChangeFileExt(AExePath, '.tds');
    if FileExists(TdsPath) then
      Reader.LoadFromTdsFile(TdsPath)   // dcc32 -VT detached sidecar (preferred)
    else
      Reader.LoadFromFile(AExePath);    // embedded TD32 (-V); empty if absent
  except
    // TD32 is an optional accelerator: a parse/IO failure must never break
    // the RSM-backed session. Swallow and stay RSM-only.
    FreeAndNil(Reader);
    Exit;
  end;
  // Keep the reader only when it actually carries the member->type graph;
  // an empty parse (no .tds, no embedded TD32) leaves Td32Reader nil, which
  // the evaluator reads as "RSM-only" and uses the .rsm heuristic fallback.
  if Reader.Classes.Count > 0 then
  begin
    FTd32Reader := Reader;
    if Assigned(AOnPhase) then
      AOnPhase(Format('td32: loaded %d types (member->type authoritative)',
        [Reader.Classes.Count]));
  end
  else
    Reader.Free;
end;

function TDebugger.TryGetTd32FrameLocalTypeIdx(AThreadHandle: THandle;
  const AName: String; out ATypeIdx: UInt32): Boolean;
const
  CodeSectionRVA = $1000;
var
  Regs      : TRegisters;
  SegmentOff: NativeUInt;
  ProcIdx   : Integer;
  I         : Integer;
  Locals    : IList<TTd32Local>;
begin
  Result := False;
  ATypeIdx := 0;
  if GetTd32Reader = nil then Exit;
  Regs := GetRegisters(AThreadHandle);
  if Regs.Eip = 0 then Exit;
  if Regs.Eip < FBaseAddress + CodeSectionRVA then Exit;
  SegmentOff := NativeUInt(Regs.Eip - FBaseAddress - CodeSectionRVA);
  // TD32's GPROC32 SegmentOffset is the direct, drift-free code-segment RVA
  // (unlike the .rsm address decode that needs the §6.39 .map correction),
  // so FindProcContaining is authoritative without a .map cross-check.
  ProcIdx := FTd32Reader.FindProcContaining(SegmentOff);
  if ProcIdx < 0 then Exit;
  // Of several inline variables of the name, the one whose scope the
  // address is in -- the same choice GetLocals and GetLocalAddress make.
  // Without one, the first of the name in the frame.
  Locals := FTd32Reader.Procs[ProcIdx].Locals;
  I := Td32LocalInScope(ProcIdx, SegmentOff, AName);
  if I < 0 then
    for var K: Integer := 0 to Locals.Count - 1 do
      if (not Locals[K].InRegister) and SameText(Locals[K].Name, AName) then
      begin
        I := K;
        Break;
      end;
  if (I < 0) or Locals[I].InRegister then Exit;
  ATypeIdx := Locals[I].TypeIdx;
  Result := True;
end;

/// <summary>
///   The TD32 routine that contains the code address
///   <paramref name="ASegmentOffset"/>; -1 without TD32 information or
///   when no routine of it does.
/// </summary>
function TDebugger.Td32ProcAt(ASegmentOffset: NativeUInt): Integer;
begin
  if GetTd32Reader = nil then
    Result := -1
  else
    Result := FTd32Reader.FindProcContaining(ASegmentOffset);
end;

/// <summary>
///   The TD32 record of the local <paramref name="ALocalIdx"/> of the .rsm
///   routine <paramref name="AProc"/>, as an index into the locals of the
///   TD32 routine <paramref name="ATd32ProcIdx"/>; -1 when there is none.
///   A local in the frame is found by its name and frame offset: the two
///   files agree in both, and inline variables of one name do not share a
///   slot (TestTfwLocalsOfOneName). A local the optimiser keeps in a
///   register has no offset, and two of one name can live in the same
///   register; both files list the locals of a routine in the order of
///   the source, so it is the one with the same position among the
///   register locals of its name -- provided both files have equally many
///   of them (TD32 leaves out the variable of a for loop written on one
///   line).
/// </summary>
function TDebugger.Td32LocalOf(ATd32ProcIdx: Integer; const AProc: TRsmProc; ALocalIdx: Integer): Integer;
var
  Mine      : TRsmLocal;
  Ordinal   : Integer;
  RsmCount  : Integer;
  Seen      : Integer;
  Td32Local : TTd32Local;
  Td32Locals: IList<TTd32Local>;
begin
  Result := -1;
  if ATd32ProcIdx < 0 then Exit;
  Mine := AProc.Locals[ALocalIdx];
  Td32Locals := FTd32Reader.Procs[ATd32ProcIdx].Locals;
  case Mine.Kind of
    lkBpRel:
      for var I: Integer := 0 to Td32Locals.Count - 1 do
      begin
        Td32Local := Td32Locals[I];
        if (not Td32Local.InRegister) and (Td32Local.BpOffset = Mine.BpOffset) and
           SameText(Td32Local.Name, Mine.Name) then
          Exit(I);
      end;
    lkRegisterResident:
      begin
        Ordinal := 0;
        RsmCount := 0;
        for var I: Integer := 0 to AProc.Locals.Count - 1 do
          if (AProc.Locals[I].Kind = lkRegisterResident) and SameText(AProc.Locals[I].Name, Mine.Name) then
          begin
            Inc(RsmCount);
            if I = ALocalIdx then
              Ordinal := RsmCount;
          end;
        Seen := 0;
        for var I: Integer := 0 to Td32Locals.Count - 1 do
        begin
          Td32Local := Td32Locals[I];
          if not (Td32Local.InRegister and SameText(Td32Local.Name, Mine.Name)) then Continue;
          Inc(Seen);
          if Seen = Ordinal then
            Result := I;
        end;
        if Seen <> RsmCount then
          Result := -1;
      end;
  end;
end;

/// <summary>
///   Where the scope of the inline variable <paramref name="ALocal"/> of
///   the TD32 routine <paramref name="ATd32ProcIdx"/> ends: the first
///   offset behind it, counted like the block's own. That is the end of
///   the block TD32 records -- except for the variable of a for loop.
///   The compiler ends that block where the body begins, where the body
///   is a single statement, and where the code of its end begins
///   otherwise; in most loop forms the code that steps the loop stands
///   behind that. The code that steps the loop belongs to the line of the
///   loop, which is the line of the declaration; so where that line has
///   code again that reaches behind the block, the scope reaches to the
///   end of the first such code. A block begins where the code of the
///   declaration's line begins; without a .map, or where no line of it
///   begins there, nothing is added to the block.
/// </summary>
function TDebugger.Td32ScopeEnd(ATd32ProcIdx: Integer; const ALocal: TTd32Local): NativeUInt;
var
  BlockEnd: NativeUInt;
  Decl    : TMapLineNumber;
  Entry   : TMapLineNumber;
  I       : Integer;
  Proc    : TTd32Proc;
  ProcEnd : NativeUInt;
  RunEnd  : NativeUInt;
begin
  BlockEnd := NativeUInt(ALocal.BlockOffset) + ALocal.BlockSize;
  Result := BlockEnd;
  if FMapScanner = nil then Exit;
  Proc := FTd32Reader.Procs[ATd32ProcIdx];
  ProcEnd := NativeUInt(Proc.SegmentOffset) + Proc.Size;
  I := FMapScanner.LineIndexFromAddr(ALocal.BlockOffset);
  if I < 0 then Exit;
  Decl := FMapScanner.LineNumberByIndex[I];
  if Decl.VA <> ALocal.BlockOffset then Exit;
  I := FMapScanner.LineIndexFromAddr(BlockEnd);
  while (I >= 0) and (I < FMapScanner.LineNumbersCnt) do
  begin
    Entry := FMapScanner.LineNumberByIndex[I];
    if Entry.VA >= ProcEnd then Exit;
    RunEnd := ProcEnd;
    if (I + 1 < FMapScanner.LineNumbersCnt) and (FMapScanner.LineNumberByIndex[I + 1].VA < ProcEnd) then
      RunEnd := FMapScanner.LineNumberByIndex[I + 1].VA;
    if Entry.LineNumber = Decl.LineNumber then
      Exit(RunEnd);
    Inc(I);
  end;
end;

/// <summary>
///   The local of the TD32 routine <paramref name="ATd32ProcIdx"/> that
///   the name <paramref name="AName"/> stands for at the code address
///   <paramref name="ASegmentOffset"/>: the inline variable of the name
///   whose scope (its block up to Td32ScopeEnd) the address is in, as an
///   index into the routine's locals; -1 when it is in the scope of none.
///   Blocks of a routine can each declare an inline variable of one name,
///   but never a block and a block it contains, and the scopes of such
///   variables do not overlap: at most one has the address.
/// </summary>
function TDebugger.Td32LocalInScope(ATd32ProcIdx: Integer; ASegmentOffset: NativeUInt;
  const AName: String): Integer;
var
  Local : TTd32Local;
  Locals: IList<TTd32Local>;
begin
  Result := -1;
  if ATd32ProcIdx < 0 then Exit;
  Locals := FTd32Reader.Procs[ATd32ProcIdx].Locals;
  for var I: Integer := 0 to Locals.Count - 1 do
  begin
    Local := Locals[I];
    if (Local.BlockSize = 0) or (Local.BlockOffset > ASegmentOffset) or
       not SameText(Local.Name, AName) then Continue;
    if ASegmentOffset < Td32ScopeEnd(ATd32ProcIdx, Local) then
      Exit(I);
  end;
end;

/// <summary>
///   Where the code address <paramref name="ASegmentOffset"/> is, seen from
///   the scope of the local <paramref name="ALocalIdx"/> of
///   <paramref name="AProc"/> (TLocalBlockScope): its block, up to
///   Td32ScopeEnd. The .rsm does not say which part of a routine's code
///   an inline variable belongs to; the TD32 information does, so without
///   it -- and for a local it has no block for -- the answer is
///   <c>lbsNoBlock</c>.
/// </summary>
function TDebugger.LocalBlockScope(ATd32ProcIdx: Integer; ASegmentOffset: NativeUInt;
  const AProc: TRsmProc; ALocalIdx: Integer): TLocalBlockScope;
var
  Td32Local: TTd32Local;
  Td32Idx  : Integer;
begin
  Result := lbsNoBlock;
  Td32Idx := Td32LocalOf(ATd32ProcIdx, AProc, ALocalIdx);
  if Td32Idx < 0 then Exit;
  Td32Local := FTd32Reader.Procs[ATd32ProcIdx].Locals[Td32Idx];
  if Td32Local.BlockSize = 0 then Exit;
  if ASegmentOffset < Td32Local.BlockOffset then
    Result := lbsBefore
  else if ASegmentOffset < Td32ScopeEnd(ATd32ProcIdx, Td32Local) then
    Result := lbsInside
  else
    Result := lbsAfter;
end;

/// <summary>
///   True when the name of the local <paramref name="ALocalIdx"/> of
///   <paramref name="AProc"/> stands for another local at the code address
///   <paramref name="ASegmentOffset"/>: the address is in the scope of an
///   inline variable of that name from another block (Td32LocalInScope).
///   Two variables of one name are never in scope at once, so every other
///   local of the name gives way to that one -- also one whose own block
///   is not known. Such a local is not what a name is resolved to. False
///   whenever the address is in the scope of none, or the variable whose
///   scope it is in cannot be told among the locals of
///   <paramref name="AProc"/> (Td32LocalOf): then nothing is decided, and
///   all stay.
/// </summary>
function TDebugger.LocalGivesWay(ATd32ProcIdx: Integer; ASegmentOffset: NativeUInt; const AProc: TRsmProc;
  ALocalIdx: Integer): Boolean;
var
  Winner: Integer;
begin
  Result := False;
  Winner := Td32LocalInScope(ATd32ProcIdx, ASegmentOffset, AProc.Locals[ALocalIdx].Name);
  if Winner < 0 then Exit;
  for var I: Integer := 0 to AProc.Locals.Count - 1 do
    if (I <> ALocalIdx) and (Td32LocalOf(ATd32ProcIdx, AProc, I) = Winner) then
      Exit(True);
end;

function TDebugger.MapCorrectedProcIdx(ASegmentOffset: NativeUInt;
  AFindContainingIdx: Integer; out AProcStartSegmentOffset: NativeUInt): Integer;

  // True when the .map's qualified name (Unit.Class.Method) names the same
  // proc as the .rsm name (Class.Method) -- i.e. ARsm equals AMap or is its
  // trailing dotted segment(s).
  function SuffixMatch(const AMap, ARsm: String): Boolean;
  begin
    Result := SameText(AMap, ARsm) or AMap.EndsWith('.' + ARsm, True);
  end;

var
  MapName    : String;
  S          : String;
  P          : Integer;
  Guard      : Integer;
  MapOffset  : Integer;
  MapStart   : NativeUInt;
  HasMapStart: Boolean;
  TwinIdx    : Integer;
begin
  Result := AFindContainingIdx;
  // Default proc-start = the .rsm SegmentOffset (correct on good binaries).
  if (AFindContainingIdx >= 0) and Assigned(FLocalsReader) then
    AProcStartSegmentOffset := FLocalsReader.Procs[AFindContainingIdx].SegmentOffset
  else
    AProcStartSegmentOffset := ASegmentOffset;
  if not Assigned(FMapScanner) or not Assigned(FLocalsReader) then Exit;
  // The .map names the proc actually at this PC. ProcNames[].VA and the line
  // table share one VA space, and the breakpoint resolver uses
  // base + $1000 + LineInfo.VA, so ASegmentOffset (= RIP - base - $1000)
  // queries ProcNameFromAddr in the right space by construction. MapOffset is
  // the byte offset of the PC within the proc, so the proc start (in the same
  // code-offset space) is ASegmentOffset - MapOffset.
  MapName := FMapScanner.ProcNameFromAddr(ASegmentOffset, MapOffset);
  if MapName = '' then Exit;
  HasMapStart := (MapOffset >= 0) and (NativeUInt(MapOffset) <= ASegmentOffset);
  if HasMapStart then
    MapStart := ASegmentOffset - NativeUInt(MapOffset)
  else
    MapStart := 0;
  // Keep FindProcContaining when it already agrees with the .map -- on
  // binaries whose proc-address decode is correct the two coincide, so this
  // is a no-op there.
  if (AFindContainingIdx >= 0) and
     SuffixMatch(MapName, FLocalsReader.Procs[AFindContainingIdx].Name) then
  begin
    // One name can belong to several routines (overloads, same-named
    // nested routines). FindProcContaining works on estimated sizes, so it
    // may have picked a same-named neighbour: prefer the routine that
    // starts exactly where the .map says this one starts.
    if HasMapStart and
       (FLocalsReader.Procs[AFindContainingIdx].SegmentOffset <> MapStart) then
    begin
      TwinIdx := FLocalsReader.FindProcByNameAt(
        FLocalsReader.Procs[AFindContainingIdx].Name, MapStart);
      if TwinIdx >= 0 then
      begin
        AProcStartSegmentOffset := MapStart;
        Exit(TwinIdx);
      end;
    end;
    Exit;
  end;
  // Disagreement (or no containing proc): trust the .map. Bridge its
  // Unit.Class.Method name to the .rsm's Class.Method by stripping leading
  // dotted segments until a proc resolves by name (longest suffix first, so
  // the first hit is the intended proc -- class names carry no dots).
  S := MapName;
  Guard := 0;
  while (S <> '') and (Guard < 12) do
  begin
    Inc(Guard);
    var Idx: Integer := FLocalsReader.FindProcByName(S);
    if Idx >= 0 then
    begin
      if HasMapStart then
      begin
        AProcStartSegmentOffset := MapStart;
        // Same-named routines: take the one that starts at the .map start.
        TwinIdx := FLocalsReader.FindProcByNameAt(S, MapStart);
        if TwinIdx >= 0 then
          Idx := TwinIdx;
      end;
      Exit(Idx);
    end;
    P := Pos('.', S);
    if P <= 0 then Break;
    S := Copy(S, P + 1, Length(S));
  end;
  // The .rsm has no proc under the .map's name. If the proc found by
  // address also starts somewhere else than the routine the .map places
  // at this PC, it is a DIFFERENT routine whose estimated size merely
  // reaches across the unrecorded one (RecomputeProcSizes fills the gap to
  // the next recorded start). Its locals are not this frame's: report "no
  // proc" instead of presenting a neighbour's variables as the current
  // ones (issue #21: get_locals showed the preceding nested routine's
  // locals). A proc that starts exactly at the .map start is the same
  // routine under a spelling the bridge cannot match (e.g. a generic
  // instantiation) and is kept.
  if HasMapStart and (AFindContainingIdx >= 0) and
     (FLocalsReader.Procs[AFindContainingIdx].SegmentOffset <> MapStart) then
  begin
    AProcStartSegmentOffset := MapStart;
    Result := -1;
  end;
end;

function TDebugger.GetCurrentProcedureName(AThreadHandle: THandle): String;
const
  CodeSectionRVA = $1000;
var
  ProcIdx     : Integer;
  Regs        : TRegisters;
  SegmentOff  : NativeUInt;
  ProcStartOff: NativeUInt;
begin
  Result := '';
  if not Assigned(FLocalsReader) then
    Exit;

  Regs := GetRegisters(AThreadHandle);
  if Regs.Eip = 0 then
    Exit;
  if Regs.Eip < FBaseAddress + CodeSectionRVA then
    Exit;
  SegmentOff := NativeUInt(Regs.Eip - FBaseAddress - CodeSectionRVA);

  ProcIdx := FLocalsReader.FindProcContaining(SegmentOff);
  ProcIdx := MapCorrectedProcIdx(SegmentOff, ProcIdx, ProcStartOff);   // §6.39: .map-authoritative PC->proc
  if ProcIdx >= 0 then
    Result := FLocalsReader.Procs[ProcIdx].Name;
end;

/// <summary>
///   The unit of the routine the thread is paused in, as an index into the
///   reader's SourceFiles; -1 when the routine or its unit is not known.
///   The names of that unit are the ones a bare variable name is looked
///   up in first.
/// </summary>
function TDebugger.GetPausedSourceFileIdx(AThreadHandle: THandle): Integer;
var
  ProcOffset: NativeUInt;
begin
  GetPausedRoutine(AThreadHandle, Result, ProcOffset);
end;

/// <summary>
///   The routine the thread is paused in: the unit it belongs to (index
///   into the reader's SourceFiles, -1 when unknown) and the stream offset
///   of its proc record (TRsmProc.StreamOffset, 0 when unknown), which is
///   what a typed constant local to a routine names its routine by.
/// </summary>
procedure TDebugger.GetPausedRoutine(AThreadHandle: THandle; out ASourceFileIdx: Integer;
  out AProcOffset: NativeUInt);
const
  CodeSectionRVA = $1000;
var
  ProcIdx     : Integer;
  ProcStartOff: NativeUInt;
  Regs        : TRegisters;
  SegmentOff  : NativeUInt;
begin
  ASourceFileIdx := -1;
  AProcOffset := 0;
  if not Assigned(FLocalsReader) then Exit;
  Regs := GetRegisters(AThreadHandle);
  if (Regs.Eip = 0) or (Regs.Eip < FBaseAddress + CodeSectionRVA) then Exit;
  SegmentOff := NativeUInt(Regs.Eip - FBaseAddress - CodeSectionRVA);
  ProcIdx := FLocalsReader.FindProcContaining(SegmentOff);
  ProcIdx := MapCorrectedProcIdx(SegmentOff, ProcIdx, ProcStartOff);
  if ProcIdx >= 0 then
  begin
    ASourceFileIdx := FLocalsReader.Procs[ProcIdx].SourceFileIdx;
    AProcOffset := FLocalsReader.Procs[ProcIdx].StreamOffset;
  end;
end;

/// <summary>
///   The live address of a unit-level variable. The variable's own record
///   states it (TRsmUnitVariable.Address): at the preferred image base on
///   Win32, relative to the image base on Win64. Taking it from there
///   keeps the address with the type index of the same record. Only where
///   the image base of a Win32 executable could not be read is the
///   variable looked up in the .map under its qualified name instead.
/// </summary>
function TDebugger.UnitVariableAddress(const AVariable: TRsmUnitVariable): Pointer;
var
  UnitName: String;
  VA      : UInt64;
begin
  Result := nil;
  if not FTargetIs32Bit then
    Exit(Pointer(FBaseAddress + AVariable.Address));
  if (FPreferredImageBase <> 0) and (AVariable.Address >= FPreferredImageBase) then
    Exit(Pointer(FBaseAddress + UIntPtr(AVariable.Address - FPreferredImageBase)));
  if (not Assigned(FMapScanner)) or (not Assigned(FLocalsReader)) or
     (AVariable.SourceFileIdx < 0) or
     (AVariable.SourceFileIdx >= FLocalsReader.SourceFiles.Count) then Exit;
  UnitName := FLocalsReader.SourceFiles[AVariable.SourceFileIdx].UnitName;
  VA := FMapScanner.VAFromUnitAndProcName(UnitName, AVariable.Name);
  if VA <> 0 then
    Result := Pointer(FBaseAddress + $1000 + VA);
end;

/// <summary>
///   Which variable with static storage AName means in the routine the
///   thread is paused in (TRsmReader.FindUnitVariable: a typed constant
///   local to that routine, then the routine's own unit, then what that
///   unit imports, then a name only one unit declares; a name qualified
///   with its unit is taken as written), and the variable's live address.
///   For an ambiguous name AHint lists the qualified names to choose from.
/// </summary>
function TDebugger.ResolveUnitVariable(AThreadHandle: THandle; const AName: String;
  out AVariable: TRsmUnitVariable; out AAddress: Pointer;
  out AHint: String): TRsmUnitVariableMatch;
var
  Candidates   : TArray<String>;
  ProcOffset   : NativeUInt;
  SourceFileIdx: Integer;
begin
  Result := uvmNone;
  AAddress := nil;
  AHint := '';
  AVariable := Default(TRsmUnitVariable);
  if not Assigned(FLocalsReader) then Exit;
  GetPausedRoutine(AThreadHandle, SourceFileIdx, ProcOffset);
  Result := FLocalsReader.FindUnitVariable(AName, SourceFileIdx, AVariable, Candidates,
    ProcOffset);
  case Result of
    uvmAmbiguous:
      AHint := Format('"%s" is declared by more than one unit and the paused routine''s ' +
        'unit refers to none of them. Qualify the name: %s.',
        [AName, String.Join(', ', Candidates)]);
    uvmFound:
    begin
      AAddress := UnitVariableAddress(AVariable);
      if AAddress = nil then
        AHint := Format('The address of "%s" could not be worked out (image base of the ' +
          'executable not readable and no .map entry).', [AName]);
    end;
  end;
end;

function TDebugger.GetLocalAddress(AThreadHandle: THandle; const AName: String;
  out AAddress: Pointer): Boolean;
const
  CodeSectionRVA = $1000;
var
  BaseAddr    : NativeInt;
  FrameInfo   : TStackFrameInfo;
  ProcIdx     : Integer;
  Proc        : TRsmProc;
  Regs        : TRegisters;
  SegmentOff  : NativeUInt;
  ProcStartOff: NativeUInt;
  Td32ProcIdx : Integer;
  I           : Integer;
begin
  Result := False;
  AAddress := nil;
  if not Assigned(FLocalsReader) then
    Exit;

  Regs := GetRegisters(AThreadHandle);
  if Regs.Eip = 0 then
    Exit;
  if Regs.Eip < FBaseAddress + CodeSectionRVA then
    Exit;
  SegmentOff := NativeUInt(Regs.Eip - FBaseAddress - CodeSectionRVA);

  ProcIdx := FLocalsReader.FindProcContaining(SegmentOff);
  ProcIdx := MapCorrectedProcIdx(SegmentOff, ProcIdx, ProcStartOff);   // §6.39: .map-authoritative PC->proc
  if ProcIdx < 0 then
    Exit;

  // Same Win64 frame-base correction as GetLocals: Delphi-x64's
  //   push rbp; sub rsp, N; mov rbp, rsp
  // leaves RBP at the bottom of the locals area, while TD32 emits
  // BPREL offsets relative to the logical top, requiring +LocalSize.
  Proc := FLocalsReader.Procs[ProcIdx];

  BaseAddr := NativeInt(Regs.Ebp);
  if not FTargetIs32Bit then
  begin
    FrameInfo := GetStackFrameInfo(AThreadHandle);
    if FrameInfo.LocalSize > 0 then
      BaseAddr := BaseAddr + Win64LocalsAnchorOffset(FrameInfo.LocalSize);
  end
  else if not ProcUsesEbpFrame(Pointer(NativeUInt(FBaseAddress) +
            CodeSectionRVA + ProcStartOff)) then  // §6.39: .map-corrected proc start
    // §6.35: frameless x86 proc reuses EBP as scratch and addresses its
    // locals off ESP (the frame bottom the TD32 offsets are anchored to).
    BaseAddr := NativeInt(Regs.Esp);

  // Of several inline variables of the name, the one GetLocals keeps.
  Td32ProcIdx := Td32ProcAt(SegmentOff);
  for I := 0 to Proc.Locals.Count - 1 do
    if SameText(Proc.Locals[I].Name, AName) and
       not LocalGivesWay(Td32ProcIdx, SegmentOff, Proc, I) then
    begin
      // Register-passed locals (Self, register params) have no stack
      // slot -- they live in a CPU register, so BpOffset is 0 (a
      // valid frame address that happens to point at the saved-EBP
      // slot). Returning that as the local's address would mislead
      // the caller into dereferencing the saved frame pointer as if
      // it were the parameter's value. The dotted-walk has a
      // dedicated path that sources the instance pointer from
      // <Locals[].RawBytes> for lkRegister; here we just decline.
      // §6.35 lkRegisterResident locals likewise have no stack address,
      // and an lkNoLocation local has no storage at all.
      // A parameter passed by reference is where its reference points,
      // wherever the reference itself is.
      if Proc.Locals[I].ByReference then
      begin
        for var Loc: TLocalVar in ReadLocals(AThreadHandle, False) do
          if SameText(Loc.Name, AName) then
          begin
            AAddress := Loc.ValueAddress;
            Break;
          end;
        Exit(AAddress <> nil);
      end;
      if Proc.Locals[I].Kind in [lkRegister, lkRegisterResident, lkNoLocation] then
        Exit(False);
      // A stack-passed parameter counts from the saved-frame-pointer
      // slot, not from the anchor of the routine's own locals.
      if Proc.Locals[I].Kind = lkStackParam then
      begin
        if not TryGetStackParamBase(AThreadHandle, Regs,
             Pointer(NativeUInt(FBaseAddress) + CodeSectionRVA + ProcStartOff), BaseAddr) then
          Exit(False);
      end;
      AAddress := Pointer(BaseAddr + Proc.Locals[I].BpOffset);
      Exit(True);
    end;
end;

/// <summary>
///   Clears what stands behind a value of one, two or four bytes in the
///   bytes read from the register or slot it is in: the place is as wide
///   as a register, the value as its type, and the bytes beside it there
///   are something else -- the rest of the register the caller loaded, or
///   the neighbouring slot. Other sizes are left as read: no pointer and
///   no value passed through one has these.
/// </summary>
procedure ClearBehindNarrowValue(var ABytes: TBytes; ATypeSize: UInt32);
begin
  if ((ATypeSize = 1) or (ATypeSize = 2) or (ATypeSize = 4)) and (Length(ABytes) > Integer(ATypeSize)) then
    FillChar(ABytes[ATypeSize], Length(ABytes) - Integer(ATypeSize), 0);
end;

/// <summary>
///   Turns a parameter whose register or slot holds a reference -- the
///   bytes just read from there -- into its value: <c>ValueAddress</c>
///   becomes the address the reference names and <c>RawBytes</c> the
///   bytes at that address, none where nothing can be read there.
/// </summary>
procedure TDebugger.FollowReference(var ALocal: TLocalVar);
const
  ReadSize = 8;
var
  Reference: UIntPtr;
begin
  ALocal.ByReference := True;
  Reference := 0;
  if Length(ALocal.RawBytes) >= FTargetPointerSize then
    Move(ALocal.RawBytes[0], Reference, FTargetPointerSize);
  ALocal.ValueAddress := Pointer(Reference);
  ALocal.RawBytes := ReadProcessMemory(Pointer(Reference), ReadSize);
end;

/// <summary>
///   The locals of the routine the thread is paused in, as a name is
///   resolved against them: of several inline variables of one name that
///   different blocks declare, only the one the name stands for at the
///   paused address, where the TD32 information says which that is
///   (LocalGivesWay). Where it does not, all of them are in the list, and
///   whoever resolves the name must not pick one.
/// </summary>
function TDebugger.GetLocals(AThreadHandle: THandle): TArray<TLocalVar>;
begin
  Result := ReadLocals(AThreadHandle, False);
end;

/// <summary>
///   Reads the locals of the routine the thread is paused in, each with
///   the position of the paused address relative to its block
///   (LocalBlockScope). <paramref name="AWithNamesakes"/> keeps the inline
///   variables whose name stands for a namesake of another block at that
///   address; GetLocals leaves them out.
/// </summary>
function TDebugger.ReadLocals(AThreadHandle: THandle; AWithNamesakes: Boolean): TArray<TLocalVar>;
const
  // PE code section is conventionally placed at RVA $1000. TD32 stores
  // procedure offsets segment-relative, so to map current EIP/RIP into
  // a TD32 lookup we subtract image base + $1000.
  CodeSectionRVA = $1000;
  ReadSize       = 8;
  // Return address and saved RBP: the home slot of the first register
  // parameter of a Win64 routine, counted from the saved-RBP slot.
  Win64FirstHomeSlotOffset = 16;
var
  BaseAddr  : NativeInt;
  Frameless : Boolean;
  FrameInfo : TStackFrameInfo;
  Loc       : TLocalVar;
  ProcIdx   : Integer;
  Proc      : TRsmProc;
  ProcStart : Pointer;
  RegBytes  : TBytes;
  Regs      : TRegisters;
  ResultList: IList<TLocalVar>;
  SegmentOff: NativeUInt;
  ProcStartOff: NativeUInt;
  SlotAddr  : UIntPtr;
  SpillDisp : Integer;
  SpillWidth: Integer;
  StackParamBase: NativeInt;
  Td32ProcIdx: Integer;
  I         : Integer;
begin
  Result := nil;
  if not Assigned(FLocalsReader) then
    Exit;

  Regs := GetRegisters(AThreadHandle);
  if Regs.Eip = 0 then
    Exit;
  if Regs.Eip < FBaseAddress + CodeSectionRVA then
    Exit;
  SegmentOff := NativeUInt(Regs.Eip - FBaseAddress - CodeSectionRVA);

  ProcIdx := FLocalsReader.FindProcContaining(SegmentOff);
  ProcIdx := MapCorrectedProcIdx(SegmentOff, ProcIdx, ProcStartOff);   // §6.39: .map-authoritative PC->proc
  if ProcIdx < 0 then
    Exit;
  Td32ProcIdx := Td32ProcAt(SegmentOff);

  // Compute the base for BPREL resolution. On x86 Delphi the prologue is
  //   push ebp; mov ebp, esp; sub esp, N
  // so EBP points one slot above the locals and TD32 BPREL offsets are
  // negative offsets directly applicable to EBP.
  // On x64 Delphi the prologue is
  //   push rbp; sub rsp, N; mov rbp, rsp
  // so RBP points to the BOTTOM of the local area while TD32 still
  // emits BPREL offsets relative to the LOGICAL frame top. To recover
  // that anchor on x64 we add the prologue's allocation to RBP, less the
  // alignment padding it may contain (Win64LocalsAnchorOffset).
  Proc := FLocalsReader.Procs[ProcIdx];
  // §6.39: ProcStartOff is the .map-corrected proc start (the .rsm
  // Proc.SegmentOffset can be the mis-decoded address); the prologue reads
  // below (ProcUsesEbpFrame / TryFindRegParamSpillDisp) must hit real code.
  ProcStart := Pointer(NativeUInt(FBaseAddress) + CodeSectionRVA + ProcStartOff);

  BaseAddr := NativeInt(Regs.Ebp);
  Frameless := False;
  if not FTargetIs32Bit then
  begin
    FrameInfo := GetStackFrameInfo(AThreadHandle);
    if FrameInfo.LocalSize > 0 then
      BaseAddr := BaseAddr + Win64LocalsAnchorOffset(FrameInfo.LocalSize);
  end
  else if not ProcUsesEbpFrame(ProcStart) then
  begin
    // §6.35: frameless x86 proc reuses EBP as scratch and addresses its
    // locals off ESP (the frame bottom the TD32 offsets are anchored to).
    Frameless := True;
    BaseAddr := NativeInt(Regs.Esp);
  end;
  ResultList := Collections.NewPlainList<TLocalVar>;
  for I := 0 to Proc.Locals.Count - 1 do
  begin
    if (not AWithNamesakes) and LocalGivesWay(Td32ProcIdx, SegmentOff, Proc, I) then
      Continue;
    Loc := Default(TLocalVar);
    Loc.BlockScope := LocalBlockScope(Td32ProcIdx, SegmentOff, Proc, I);
    Loc.BlockScoped := Proc.Locals[I].BlockScoped;
    Loc.BpOffset := Proc.Locals[I].BpOffset;
    Loc.Name     := Proc.Locals[I].Name;
    Loc.Kind     := Proc.Locals[I].Kind;
    Loc.TypeIdx  := Proc.Locals[I].TypeIdx;
    // The type index is local to the routine's unit; resolve it here,
    // where the routine is known, so the evaluator can type a whole-name
    // local by the imported type's name.
    Loc.TypeOrigin := FLocalsReader.ResolveProcTypeIndex(ProcIdx, Loc.TypeIdx, Loc.TypeName);
    Loc.TypeSourceFileIdx := Proc.SourceFileIdx;
    if Proc.Locals[I].Kind = lkRegister then
    begin
      // The record's own home slot (TRsmLocal.BpOffset of a memory form)
      // is not what bp_offset reports: that is the slot the value was
      // actually read from, or 0.
      Loc.BpOffset := 0;
      // Register-passed (Self / leading params): prefer the prologue's
      // frame home slot over the live register, which goes stale once the
      // body reuses the register. The spill displacement is relative to
      // the RAW frame pointer (EBP/RBP), not the LocalSize-corrected
      // BaseAddr, so apply it to Regs.Ebp directly. Fall back to the live
      // register when no spill was emitted (leaf / unspilled parameter).
      if TryReadDeclaredParamRegister(Regs, Proc.Locals[I].CpuRegIndex, RegBytes) then
        // The record names the register the parameter is in. It has no
        // home slot then, and a store that looks like its spill is
        // something else; where the routine moved it, the register it
        // arrived in is free for other use.
        Loc.RawBytes := RegBytes
      else if (not FTargetIs32Bit) and (Proc.Locals[I].BpOffset < 0) then
      begin
        // Win64: a negative offset names a slot of the routine itself,
        // counted like the offset of a local -- where the routine put the
        // parameter instead of its home slot. The record says it; the
        // parameter's position among the registers is not needed, and is
        // not known either where a hidden parameter stands in front.
        SlotAddr := UIntPtr(BaseAddr + Proc.Locals[I].BpOffset);
        Loc.RawBytes := ReadProcessMemory(Pointer(SlotAddr), ReadSize);
        Loc.BpOffset := Int32(NativeInt(SlotAddr) - NativeInt(Regs.Ebp));
      end
      else if TryFindRegParamSpillDisp(ProcStart, Proc.Locals[I].RegParamIdx,
           SpillDisp, SpillWidth) then
      begin
        Loc.BpOffset := SpillDisp;
        SlotAddr := UIntPtr(NativeInt(Regs.Ebp) + SpillDisp);
        if (SpillWidth = 1) or (SpillWidth = 2) or
           ((SpillWidth = 4) and not FTargetIs32Bit) then
        begin
          // §6.35: a sub-4-byte (Byte/Word) register param is spilled with
          // a narrow store -- read only that width and zero-extend, so the
          // neighbouring frame bytes don't leak into the high part of an
          // int read. The same holds for a 4-byte store into the 8-byte
          // home slot of a Win64 parameter. (x86 dword and x64 qword
          // spills keep the full 8-byte read.)
          SetLength(RegBytes, ReadSize);
          FillChar(RegBytes[0], ReadSize, 0);
          var NarrowBytes := ReadProcessMemory(Pointer(SlotAddr), SpillWidth);
          // SpillWidth is 1, 2 or 4 here, always < ReadSize, so the copy fits.
          if Length(NarrowBytes) > 0 then
            Move(NarrowBytes[0], RegBytes[0], Length(NarrowBytes));
          Loc.RawBytes := RegBytes;
        end
        else
          Loc.RawBytes := ReadProcessMemory(Pointer(SlotAddr), ReadSize);
      end
      else if (not FTargetIs32Bit) and
              ((Proc.Locals[I].Form and TRsmLocalForm.IN_MEMORY) <> 0) and
              (Proc.Locals[I].BpOffset >= Win64FirstHomeSlotOffset) and
              TryGetStackParamBase(AThreadHandle, Regs, ProcStart, StackParamBase) then
      begin
        // Win64: no integer-register spill was found, but the record
        // names the home slot. That is the case of a floating-point
        // parameter, which arrives in XMM0..XMM3 and is stored with
        // movss / movsd. The home slots count from the same anchor as the
        // stack-passed parameters behind them.
        SlotAddr := UIntPtr(StackParamBase + Proc.Locals[I].BpOffset);
        Loc.RawBytes := ReadProcessMemory(Pointer(SlotAddr), ReadSize);
        Loc.BpOffset := Int32(NativeInt(SlotAddr) - NativeInt(Regs.Ebp));
      end
      else if Frameless and TryFindRegParamRegSpill(ProcStart,
                Proc.Locals[I].RegParamIdx, Regs, RegBytes) then
        // §6.35: a frameless proc spills a register param into a callee-saved
        // register (mov esi,eax / mov ebx,edx), not a frame slot -- read it
        // from that register; the live inbound register is stale at the BP.
        Loc.RawBytes := RegBytes
      else
        Loc.RawBytes := RegisterParamBytes(Regs, Proc.Locals[I].RegParamIdx);
      // A value is as wide as its type, wherever it was read from.
      if not Proc.Locals[I].ByReference then
        ClearBehindNarrowValue(Loc.RawBytes,
          FLocalsReader.TypeSizeOf(Proc.SourceFileIdx, Proc.Locals[I].TypeIdx));
    end
    else if Proc.Locals[I].Kind = lkStackParam then
    begin
      // Passed on the stack by the caller: the record's offset counts from
      // the saved-frame-pointer slot. No value when that slot is unknown.
      if TryGetStackParamBase(AThreadHandle, Regs, ProcStart, StackParamBase) then
      begin
        SlotAddr := UIntPtr(StackParamBase + Loc.BpOffset);
        Loc.RawBytes := ReadProcessMemory(Pointer(SlotAddr), ReadSize);
        // Report the displacement from the frame pointer itself, as for a
        // spilled register parameter (the same number on Win32).
        Loc.BpOffset := Int32(NativeInt(SlotAddr) - NativeInt(Regs.Ebp));
      end
      else
        Loc.RawBytes := nil;
    end
    else if Proc.Locals[I].Kind = lkRegisterResident then
    begin
      // §6.35: a LOCAL the optimiser kept wholly in a CPU register (no
      // stack home). CpuRegIndex names the register; a 32-bit target's
      // value is zero-extended. A register this debugger does not read
      // (a floating-point one) leaves the local without a value.
      var RegVal: UIntPtr;
      if TryGetRecordRegister(Regs, Proc.Locals[I].CpuRegIndex, RegVal) then
      begin
        SetLength(RegBytes, ReadSize);
        FillChar(RegBytes[0], ReadSize, 0);
        if FTargetIs32Bit then
          PCardinal(@RegBytes[0])^ := Cardinal(RegVal)
        else
          PUInt64(@RegBytes[0])^ := UInt64(RegVal);
        Loc.RawBytes := RegBytes;
      end
      else
        Loc.RawBytes := nil;
    end
    else if Proc.Locals[I].Kind = lkNoLocation then
      // The record declares no storage: nothing to read.
      Loc.RawBytes := nil
    else
    begin
      SlotAddr := UIntPtr(BaseAddr + Loc.BpOffset);
      Loc.RawBytes := ReadProcessMemory(Pointer(SlotAddr), ReadSize);
    end;
    if Proc.Locals[I].ByReference then
      FollowReference(Loc);
    ResultList.Add(Loc);
  end;
  Result := ResultList.AsArray;
end;

/// <summary>
///   The variables of the routine the thread is paused in: all its
///   locals -- every inline variable of a name that several blocks
///   declare, each with its <c>BlockScope</c> -- together with the
///   variables anonymous methods captured, which are fields of an instance
///   and no locals (TVariableEvaluator.WithCapturedVariables). This is the
///   list for a reader; whoever resolves a name to a frame slot takes
///   GetLocals.
/// </summary>
function TDebugger.GetLocalsAndCaptured(AThreadHandle: THandle): TArray<TLocalVar>;
begin
  Result := FEvaluator.WithCapturedVariables(ReadLocals(AThreadHandle, True));
end;

function TDebugger.GetAddressFromSymbol(const ASymbolName: string): Pointer;
var
  DotPos    : Integer;
  SymbolName: String;
  UnitName  : String;
  VA        : UInt64;
begin
  Result := nil;
  if not Assigned(FMapScanner) then
    Exit;

  DotPos := Pos('.', ASymbolName);
  if DotPos > 0 then
  begin
    UnitName := Copy(ASymbolName, 1, DotPos - 1);
    SymbolName := Copy(ASymbolName, DotPos + 1, MaxInt);
    VA := FMapScanner.VAFromUnitAndProcName(UnitName, SymbolName);
    if VA <> 0 then
      Result := Pointer(FBaseAddress + $1000 + VA);
  end
  else
  begin
    // Unqualified name: search every entry whose qualified name ends in
    // '.ASymbolName'. First hit wins, which is enough for unique global
    // variable names; ambiguous names should be passed in qualified form.
    VA := FMapScanner.VAFromSimpleName(ASymbolName);
    if VA <> 0 then
      Result := Pointer(FBaseAddress + $1000 + VA);
  end;
end;

/// <summary>
///   Arms debug register ASlot as an execute breakpoint at AAddress.
///   Dr7 bits 8 and 9 stay clear on purpose. The CPU ignores them as
///   LE / GE, but Windows reads them from a thread context as "last branch
///   record" and "branch trap flag": with bit 9 set the trap flag fires
///   only after TAKEN BRANCHES instead of after every instruction -- and
///   only where the CPU or hypervisor offers that, so the granularity of
///   a step depended on the machine. Stepping needs the single
///   instruction: the step handler recognises a CALL by the instruction
///   that just ran (issue #21).
/// </summary>
procedure TDebugger.SetHardwareBreakpointInContext(var AContext: TContext;
  {$IFDEF CPUX64}var AWow64Context: TWow64Context;{$ENDIF} AAddress: Pointer; ASlot: Integer);
begin
  {$IFDEF CPUX64}
  if FTargetIs32Bit then
  begin
    AWow64Context.ContextFlags := AWow64Context.ContextFlags or Cardinal(WOW64_CONTEXT_DEBUG_REGISTERS);
    case ASlot of
      0: AWow64Context.Dr0 := Cardinal(UIntPtr(AAddress));
      1: AWow64Context.Dr1 := Cardinal(UIntPtr(AAddress));
      2: AWow64Context.Dr2 := Cardinal(UIntPtr(AAddress));
      3: AWow64Context.Dr3 := Cardinal(UIntPtr(AAddress));
    end;
    AWow64Context.Dr7 := AWow64Context.Dr7 or Cardinal(1 shl (ASlot * 2));
    AWow64Context.Dr7 := AWow64Context.Dr7 and not Cardinal($F shl (16 + ASlot * 4));
    Exit;
  end;
  {$ENDIF}
  AContext.ContextFlags := AContext.ContextFlags or CONTEXT_DEBUG_REGISTERS;
  case ASlot of
    0: AContext.Dr0 := UIntPtr(AAddress);
    1: AContext.Dr1 := UIntPtr(AAddress);
    2: AContext.Dr2 := UIntPtr(AAddress);
    3: AContext.Dr3 := UIntPtr(AAddress);
  end;
  AContext.Dr7 := AContext.Dr7 or (1 shl (ASlot * 2));
  AContext.Dr7 := AContext.Dr7 and not ($F shl (16 + ASlot * 4));
end;

procedure TDebugger.ApplyBreakpointsToThread(AThreadHandle: THandle);
var
  BPCount: Integer;
  Context: TContext;
  {$IFDEF CPUX64}
  Wow64Context: TWow64Context;
  {$ENDIF}
begin
  if not GetTargetContext(AThreadHandle, CONTEXT_FULL or CONTEXT_DEBUG_REGISTERS, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF}) then
    Exit;

  // L0..G3, plus bits 8 / 9 (branch trap, see SetHardwareBreakpointInContext).
  {$IFDEF CPUX64}
  if FTargetIs32Bit then
    Wow64Context.Dr7 := Wow64Context.Dr7 and not Cardinal($3FF)
  else
  {$ENDIF}
    Context.Dr7 := Context.Dr7 and not $3FF;

  FBreakpointLock.Enter;
  try
    BPCount := 0;
    for var I: Integer := 0 to FBreakpoints.Count - 1 do
    begin
      if Assigned(FBreakpoints[I].Address) and (BPCount < 4) then
      begin
        FBreakpoints[I].Slot := BPCount;
        SetHardwareBreakpointInContext(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} FBreakpoints[I].Address, BPCount);
        Inc(BPCount);
      end;
    end;
  finally
    FBreakpointLock.Leave;
  end;

  SetTargetContext(AThreadHandle, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
end;

function TDebugger.EnsureCallScratch: Boolean;
var
  P      : Pointer;
  CC     : Byte;
  Written: NativeUInt;
begin
  if FCallScratch <> 0 then Exit(True);
  Result := False;
  if FProcessHandle = 0 then Exit;
  P := VirtualAllocEx(FProcessHandle, nil, 64, MEM_COMMIT or MEM_RESERVE,
    PAGE_EXECUTE_READWRITE);
  if P = nil then Exit;
  CC := $CC; // INT3 return trampoline
  if not WriteProcessMemory(FProcessHandle, P, @CC, 1, Written) then Exit;
  FCallScratch    := UIntPtr(P);
  FCallTrampoline := FCallScratch;        // INT3 at offset 0
  FCallResultSlot := FCallScratch + 16;   // managed @Result slot
  Result := True;
end;

function TDebugger.CallTargetFunction(AGetterAddr, ASelf: UIntPtr;
  AStringResult: Boolean; out AOrdinal: UInt64): Boolean;
var
  Zero   : UInt64;
  Written: NativeUInt;
begin
  Result := False;
  AOrdinal := 0;
  if (AGetterAddr = 0) or (ASelf = 0) then Exit;
  if not EnsureCallScratch then Exit;
  // Clear the managed-result slot so a stale pointer is never read back.
  Zero := 0;
  WriteProcessMemory(FProcessHandle, Pointer(FCallResultSlot), @Zero, 8, Written);
  FCallGetterAddr := AGetterAddr;
  FCallArgSelf    := ASelf;
  if AStringResult then FCallArgResultPtr := FCallResultSlot
  else FCallArgResultPtr := 0;
  FCallOk        := False;
  FCallResultReg := 0;
  FCallReturnEvent.ResetEvent;
  // Park the request and wake the debug-loop thread, which is blocked in
  // HandleException's breakpoint-pause wait on FContinueEvent.
  FCallInjectRequest := True;
  FContinueEvent.SetEvent;
  if FCallReturnEvent.WaitFor(15000) <> wrSignaled then
  begin
    FCallInjectRequest := False;
    Exit;
  end;
  AOrdinal := FCallResultReg;
  Result := FCallOk;
  // For a non-managed (ordinal / pointer / object) return the value is
  // in EAX/RAX; deposit it into the scratch slot so the caller can read
  // it back through the normal "FieldAddr -> ReadProcessMemory" path,
  // uniformly with the managed-string case (where the getter already
  // wrote the string pointer into the slot via the hidden @Result arg).
  if Result and (not AStringResult) then
    WriteProcessMemory(FProcessHandle, Pointer(FCallResultSlot),
      @FCallResultReg, 8, Written);
end;

procedure TDebugger.PerformInjectedCallOnDebugThread(AProcessId, AThreadId: Cardinal;
  AThreadHandle: THandle);
var
  Saved, Call: TContext;
  {$IFDEF CPUX64}
  SavedWow, CallWow: TWow64Context;
  RetWow           : TWow64Context;
  {$ENDIF}
  RetCtx : TContext;
  NewSp  : UIntPtr;
  Tramp  : UIntPtr;
  Written: NativeUInt;
  Ev     : TDebugEvent;
  Done   : Boolean;
  Iter   : Integer;
  C      : Cardinal;
  A      : UIntPtr;
begin
  FCallOk := False;
  if not GetTargetContext(AThreadHandle, CONTEXT_FULL or CONTEXT_DEBUG_REGISTERS,
       Saved{$IFDEF CPUX64}, SavedWow{$ENDIF}) then Exit;
  Call := Saved;
  {$IFDEF CPUX64}
  CallWow := SavedWow;
  {$ENDIF}
  Tramp := FCallTrampoline;

  // Rewrite the paused thread's context into a call frame: push the
  // trampoline return address, point the PC at the getter, load the
  // Delphi register-ABI args (Self in EAX/RCX; hidden @Result in
  // EDX/RDX for managed-return getters), clear the trap flag, and
  // disable hardware breakpoints for the duration of the call. The
  // stack is grown 16-byte aligned BELOW the live frame so the getter
  // can never clobber the paused method's locals.
  {$IFDEF CPUX64}
  if FTargetIs32Bit then
  begin
    NewSp := (UIntPtr(SavedWow.Esp) and not UIntPtr(15)) - 4;
    if not WriteProcessMemory(FProcessHandle, Pointer(NewSp), @Tramp, 4, Written) then Exit;
    CallWow.Esp := Cardinal(NewSp);
    CallWow.Eip := Cardinal(FCallGetterAddr);
    CallWow.Eax := Cardinal(FCallArgSelf);
    if FCallArgResultPtr <> 0 then CallWow.Edx := Cardinal(FCallArgResultPtr);
    CallWow.EFlags := CallWow.EFlags and not Cardinal($100);
    CallWow.Dr7 := 0;
  end
  else
  begin
    NewSp := (UIntPtr(Saved.Rsp) and not UIntPtr(15)) - 8;
    if not WriteProcessMemory(FProcessHandle, Pointer(NewSp), @Tramp, 8, Written) then Exit;
    Call.Rsp := NewSp;
    Call.Rip := FCallGetterAddr;
    Call.Rcx := FCallArgSelf;
    if FCallArgResultPtr <> 0 then Call.Rdx := FCallArgResultPtr;
    Call.EFlags := Call.EFlags and not DWORD($100);
    Call.Dr7 := 0;
  end;
  {$ELSE}
  NewSp := (UIntPtr(Saved.Esp) and not UIntPtr(15)) - 4;
  if not WriteProcessMemory(FProcessHandle, Pointer(NewSp), @Tramp, 4, Written) then Exit;
  Call.Esp := Cardinal(NewSp);
  Call.Eip := Cardinal(FCallGetterAddr);
  Call.Eax := Cardinal(FCallArgSelf);
  if FCallArgResultPtr <> 0 then Call.Edx := Cardinal(FCallArgResultPtr);
  Call.EFlags := Call.EFlags and not Cardinal($100);
  Call.Dr7 := 0;
  {$ENDIF}

  if not SetTargetContext(AThreadHandle, Call{$IFDEF CPUX64}, CallWow{$ENDIF}) then Exit;

  // Run the getter. The debuggee is frozen with the BP event pending;
  // continuing it executes the getter, which RETs into the INT3
  // trampoline and raises EXCEPTION_BREAKPOINT at FCallTrampoline.
  ContinueDebugEvent(AProcessId, AThreadId, DBG_CONTINUE);

  Done := False;
  Iter := 0;
  while (not Done) and (Iter < 20000) do
  begin
    Inc(Iter);
    if not WaitForDebugEvent(Ev, 10000) then Break;
    if Ev.dwDebugEventCode = EXCEPTION_DEBUG_EVENT then
    begin
      C := Ev.Exception.ExceptionRecord.ExceptionCode;
      A := UIntPtr(Ev.Exception.ExceptionRecord.ExceptionAddress);
      if ((C = EXCEPTION_BREAKPOINT) or (C = STATUS_WX86_BREAKPOINT)) and
         (Ev.dwThreadId = AThreadId) and (A = Tramp) then
      begin
        // Capture the getter's return value (EAX/RAX) before restoring.
        if GetTargetContext(AThreadHandle, CONTEXT_FULL,
             RetCtx{$IFDEF CPUX64}, RetWow{$ENDIF}) then
        begin
          {$IFDEF CPUX64}
          if FTargetIs32Bit then FCallResultReg := RetWow.Eax
          else FCallResultReg := RetCtx.Rax;
          {$ELSE}
          FCallResultReg := RetCtx.Eax;
          {$ENDIF}
          FCallOk := True;
        end;
        // Restore the paused context (PC back at the BP line, HW BPs
        // re-enabled). Leave the trampoline event PENDING (no
        // ContinueDebugEvent) so the target stays frozen in the
        // original paused state; the outer loop resumes from here on
        // the user's next continue.
        SetTargetContext(AThreadHandle, Saved{$IFDEF CPUX64}, SavedWow{$ENDIF});
        Done := True;
        Break;
      end;
    end;
    // Any other event while the getter runs: pass it through (let the
    // app's own SEH handle a foreign exception) so the getter proceeds.
    if Ev.dwDebugEventCode = EXCEPTION_DEBUG_EVENT then
      ContinueDebugEvent(Ev.dwProcessId, Ev.dwThreadId, DBG_EXCEPTION_NOT_HANDLED)
    else
      ContinueDebugEvent(Ev.dwProcessId, Ev.dwThreadId, DBG_CONTINUE);
  end;

  if not Done then
    // Best-effort restore so a timed-out / failed call doesn't strand
    // the thread mid-getter.
    SetTargetContext(AThreadHandle, Saved{$IFDEF CPUX64}, SavedWow{$ENDIF});
end;

function TDebugger.ReadTargetShortString(AAddr: UIntPtr; out AStr: String): Boolean;
var
  LenB, Chars: TBytes;
  Len: Integer;
begin
  Result := False;
  AStr := '';
  LenB := ReadProcessMemory(Pointer(AAddr), 1);
  if Length(LenB) < 1 then Exit;
  Len := LenB[0];
  Result := True;
  if Len = 0 then Exit;
  Chars := ReadProcessMemory(Pointer(AAddr + 1), Len);
  if Length(Chars) < Len then Exit(False);
  AStr := TEncoding.ANSI.GetString(Chars, 0, Len);
end;

function TDebugger.TryResolveRttiProperty(AObjPtr: UIntPtr;
  const APropName: String; out AIsField: Boolean; out AFieldOffset: UInt32;
  out AGetterAddr: UIntPtr; out AIsStringResult: Boolean;
  out APrimIdHint: UInt16; const AFromClass: String): Boolean;
// Delphi runtime RTTI layout (System.TypInfo): an object's VMT slot
// vmtTypeInfo points at the class TTypeInfo; for a tkClass that is
//   Kind:Byte  Name:ShortString  ClassType:ptr  ParentInfo:^PTypeInfo
//   PropCount:SmallInt  UnitName:ShortString  PropData(PropCount:Word +
//   array of TPropInfo). Each TPropInfo is
//   PropType:^PTypeInfo  GetProc:ptr  SetProc:ptr  StoredProc:ptr
//   Index:Int32  Default:Int32  NameIndex:Int16  Name:ShortString.
// GetProc's top byte/qword encodes the access: PROPSLOT_FIELD ($FF..) =
// a field offset; PROPSLOT_VIRTUAL ($FE..) = a VMT slot; else a static
// method address.
// Immediately AFTER the published PropData array comes the extended-RTTI
// PropDataEx table (PropCount:Word + array of TPropInfoEx = Flags:Byte,
// Info:PPropInfo, AttrData(Len:Word incl. itself)), which carries PUBLIC
// properties (default {$RTTI} emits public+published). This routine walks
// BOTH tables per level: a published name resolves in PropData; a public
// one (e.g. CBaseForm.IniName on TFW) resolves via Info -> TPropInfo in
// PropDataEx, gated to visibility >= public. §6.38.
const
  tkClass    = 7;
  tkLString  = 10;
  tkWString  = 11;
  tkUString  = 18;
var
  PtrSize        : Integer;
  VmtClassNameOfs: Integer;
  VmtTypeInfoOfs : Integer;
  VMT, TI, TD    : UIntPtr;
  PropData, PropOff: UIntPtr;
  Depth          : Integer;
  KindB          : TBytes;
  Name           : String;
  NameLen, UnitLen: Integer;
  PropCountW     : Integer;
  PropGuard      : Integer;
  Mask, FieldMark, VirtMark: UInt64;
  // The level of AFromClass was reached; True from the start without one.
  Counts         : Boolean;

  // Decode a matched TPropInfo (identical shape in the published PropData
  // table and the extended-RTTI PropDataEx table) into the out-params.
  // APropInfo is the TPropInfo record base. GetProc's top byte/qword encodes
  // access: PROPSLOT_FIELD ($FF..) = inline field offset; PROPSLOT_VIRTUAL
  // ($FE..) = a VMT slot resolved against the live instance VMT; else a
  // static getter address. The property type kind drives string-vs-ordinal.
  function DecodeMatchedProp(APropInfo: UIntPtr): Boolean;
  var
    GetProc, PropTypePP, PropTypeTI: UIntPtr;
    MaskedLocal: UInt64;
    PKB: TBytes;
  begin
    GetProc := ReadTargetPointer(Pointer(APropInfo + UIntPtr(PtrSize)));
    MaskedLocal := UInt64(GetProc) and Mask;
    if MaskedLocal = FieldMark then
    begin
      AIsField := True;
      AFieldOffset := UInt32(UInt64(GetProc) and not Mask);
    end
    else if MaskedLocal = VirtMark then
      AGetterAddr := ReadTargetPointer(
        Pointer(VMT + UIntPtr(UInt64(GetProc) and not Mask)))
    else
      AGetterAddr := GetProc;
    PropTypePP := ReadTargetPointer(Pointer(APropInfo));
    if PropTypePP <> 0 then
    begin
      PropTypeTI := ReadTargetPointer(Pointer(PropTypePP));
      if PropTypeTI <> 0 then
      begin
        PKB := ReadProcessMemory(Pointer(PropTypeTI), 1);
        if Length(PKB) >= 1 then
        begin
          if (PKB[0] = tkLString) or (PKB[0] = tkWString) or
             (PKB[0] = tkUString) then
          begin
            AIsStringResult := True;
            APrimIdHint := $04;   // string (matches the $31 prim id)
          end
          else
            APrimIdHint := $02;   // ordinal best-effort (Integer)
        end;
      end;
    end;
    Result := True;
  end;

begin
  Result := False;
  AIsField := False; AFieldOffset := 0; AGetterAddr := 0;
  AIsStringResult := False; APrimIdHint := 0;
  if AObjPtr = 0 then Exit;
  PtrSize := FTargetPointerSize;
  if FTargetIs32Bit then VmtClassNameOfs := 56 else VmtClassNameOfs := 136;
  VmtTypeInfoOfs := VmtClassNameOfs + 4 * PtrSize; // 72 (Win32) / 168 (Win64)
  VMT := ReadTargetPointer(Pointer(AObjPtr));
  if VMT = 0 then Exit;
  TI := ReadTargetPointer(Pointer(NativeInt(VMT) - VmtTypeInfoOfs));
  if TI = 0 then Exit;

  if FTargetIs32Bit then
  begin
    Mask := $FF000000; FieldMark := $FF000000; VirtMark := $FE000000;
  end
  else
  begin
    Mask := UInt64($FF00000000000000);
    FieldMark := UInt64($FF00000000000000);
    VirtMark := UInt64($FE00000000000000);
  end;

  Depth := 0;
  Counts := AFromClass = '';
  while (TI <> 0) and (Depth < 64) do
  begin
    Inc(Depth);
    KindB := ReadProcessMemory(Pointer(TI), 1);
    if (Length(KindB) < 1) or (KindB[0] <> tkClass) then Exit;
    // Name ShortString at TI+1 -> TypeData begins after it.
    if not ReadTargetShortString(TI + 1, Name) then Exit;
    if SameText(Name, AFromClass) then
      Counts := True;
    NameLen := Length(Name);
    TD := TI + 2 + UIntPtr(NameLen);
    // TypeData: ClassType(ptr) ParentInfo(ptr) PropCount(2) UnitName(sstr)
    var ParentInfoSlot: UIntPtr := TD + UIntPtr(PtrSize);
    var UnitNameOff: UIntPtr := TD + UIntPtr(2 * PtrSize) + 2;
    var UB: TBytes := ReadProcessMemory(Pointer(UnitNameOff), 1);
    if Length(UB) < 1 then Exit;
    UnitLen := UB[0];
    PropData := UnitNameOff + 1 + UIntPtr(UnitLen);
    var PCB: TBytes := ReadProcessMemory(Pointer(PropData), 2);
    if Length(PCB) < 2 then Exit;
    PropCountW := PCB[0] or (PCB[1] shl 8);
    PropOff := PropData + 2;
    PropGuard := 0;
    while (PropGuard < PropCountW) and (PropGuard < 8192) do
    begin
      Inc(PropGuard);
      var NameFieldOff: UIntPtr := PropOff + UIntPtr(4 * PtrSize) + 10;
      var PName: String;
      if not ReadTargetShortString(NameFieldOff, PName) then Exit;
      if Counts and SameText(PName, APropName) and DecodeMatchedProp(PropOff) then
        Exit(True);
      // Tail: advance past this TPropInfo (fixed part + ShortString name).
      PropOff := NameFieldOff + 1 + UIntPtr(Length(PName));
    end;

    // §6.38 Extended-RTTI (public) property table. Immediately after the
    // published PropData array comes PropDataEx: PropCount:Word followed by
    // PropCount x TPropInfoEx = Flags:Byte, Info:PPropInfo, AttrData(Len:Word
    // INCLUDING itself). Info targets a TPropInfo of the SAME shape decoded
    // above, so a public property (Flags and 3 = 2) resolves its getter or
    // field exactly like a published one -- collision-free, the metadata the
    // IDE reads. Default {$RTTI} emits public+published property RTTI; PropOff
    // already points at PropDataEx after the published loop.
    var ExCB: TBytes := ReadProcessMemory(Pointer(PropOff), 2);
    if Length(ExCB) = 2 then
    begin
      var ExCount: Integer := ExCB[0] or (ExCB[1] shl 8);
      var ExOff: UIntPtr := PropOff + 2;
      var ExGuard: Integer := 0;
      while (ExGuard < ExCount) and (ExGuard < 8192) do
      begin
        Inc(ExGuard);
        var FlagsB: TBytes := ReadProcessMemory(Pointer(ExOff), 1);
        if Length(FlagsB) < 1 then Break;
        var ExFlags: Byte := FlagsB[0];
        var InfoPtr: UIntPtr := ReadTargetPointer(Pointer(ExOff + 1));
        var AttrOff: UIntPtr := ExOff + 1 + UIntPtr(PtrSize);
        var AttrLenB: TBytes := ReadProcessMemory(Pointer(AttrOff), 2);
        if Length(AttrLenB) < 2 then Break;
        var AttrLen: Integer := AttrLenB[0] or (AttrLenB[1] shl 8);
        if AttrLen < 2 then AttrLen := 2;
        if InfoPtr <> 0 then
        begin
          var EName: String;
          if ReadTargetShortString(InfoPtr + UIntPtr(4 * PtrSize) + 10, EName) then
          begin
            // Visibility gate: only public/published (low 2 bits >= 2); a
            // private/protected entry stays unreachable (leakage guard).
            if Counts and ((ExFlags and 3) >= 2) and SameText(EName, APropName) and
               DecodeMatchedProp(InfoPtr) then
              Exit(True);
          end;
        end;
        ExOff := AttrOff + UIntPtr(AttrLen);
      end;
    end;

    // Ascend: ParentInfo is ^PTypeInfo -> deref once for the slot value,
    // once more for the parent TypeInfo.
    var ParentInfoField: UIntPtr := ReadTargetPointer(Pointer(ParentInfoSlot));
    if ParentInfoField = 0 then Break;
    TI := ReadTargetPointer(Pointer(ParentInfoField));
  end;
end;

function TDebugger.SetBreakpoint(const AUnitName: string; ALineNumber: Integer): Boolean;
begin
  Result := SetBreakpoint(AUnitName, ALineNumber, False);
end;

/// <summary>
///   The routines line <paramref name="ALineNumber"/> of source file
///   <paramref name="AUnitName"/> has code in, from the .map
///   (TMapFileParser.RoutinesOfSourceLine); empty without a .map.
/// </summary>
function TDebugger.RoutinesOfLine(const AUnitName: string; ALineNumber: Integer): TArray<TMapLineRoutine>;
begin
  Result := nil;
  if Assigned(FMapScanner) then
    Result := FMapScanner.RoutinesOfSourceLine(AUnitName, ALineNumber);
end;

function TDebugger.SetBreakpoint(const AUnitName: string; ALineNumber: Integer; ARequireAddress: Boolean): Boolean;
var
  Armed: Integer;
begin
  Result := SetBreakpoint(AUnitName, ALineNumber, ARequireAddress, 0, Armed);
end;

/// <summary>
///   Sets a breakpoint on line <paramref name="ALineNumber"/> of source
///   file <paramref name="AUnitName"/>: one hardware breakpoint per routine
///   the line has code in, at the lowest address of the line in it. A line
///   of a method of a generic type has code in the routine of each
///   instance. When the free slots of the four do not reach, the first
///   routines are armed, but <paramref name="AKeepFree"/> slots stay free
///   for breakpoints still to be set; one routine is armed in any case.
///   <paramref name="AArmed"/> is the number of routines armed. A line the
///   .map does not have gives a breakpoint without address and no routine,
///   unless <paramref name="ARequireAddress"/> is set and the .map is
///   loaded or the process runs; then, as when all slots are taken,
///   nothing is set.
///   The addresses are those of the .map until the process exists, then
///   they are given the base address.
/// </summary>
function TDebugger.SetBreakpoint(const AUnitName: string; ALineNumber: Integer; ARequireAddress: Boolean;
  AKeepFree: Integer; out AArmed: Integer): Boolean;
var
  BP      : TBreakpoint;
  Slots   : Integer;
  Routines: TArray<TMapLineRoutine>;
begin
  AArmed := 0;
  FBreakpointLock.Enter;
  try
    if FBreakpoints.Count >= 4 then
      Exit(False);

    Routines := RoutinesOfLine(AUnitName, ALineNumber);
    if Length(Routines) = 0 then
    begin
      if ARequireAddress and (Assigned(FMapScanner) or (FBaseAddress <> 0)) then
        Exit(False);
      FBreakpoints.Add(TBreakpoint.Create(AUnitName, ALineNumber, nil));
      Exit(True);
    end;

    Slots := 4 - FBreakpoints.Count - AKeepFree;
    if Slots < 1 then
      Slots := 1;
    for var I: Integer := 0 to High(Routines) do
    begin
      if AArmed = Slots then
        Break;
      BP := TBreakpoint.Create(AUnitName, ALineNumber, nil);
      BP.MapVA := Routines[I].VA;
      BP.RoutineName := Routines[I].Name;
      if FBaseAddress <> 0 then
        BP.Address := Pointer(FBaseAddress + $1000 + BP.MapVA);
      FBreakpoints.Add(BP);
      Inc(AArmed);
    end;
    Result := True;
  finally
    FBreakpointLock.Leave;
  end;
end;

procedure TDebugger.RemoveBreakpoint(const AUnitName: string; ALineNumber: Integer);
begin
  FBreakpointLock.Enter;
  try
    for var I: Integer := FBreakpoints.Count - 1 downto 0 do
    begin
      if SameText(FBreakpoints[I].UnitName, AUnitName) and (FBreakpoints[I].LineNumber = ALineNumber) then
        FBreakpoints.Delete(I);
    end;
  finally
    FBreakpointLock.Leave;
  end;
end;

procedure TDebugger.ClearAllBreakpoints;
begin
  FBreakpoints.Clear;
end;

procedure TDebugger.HandleCreateProcess(const ADebugEvent: TDebugEvent);
{$IFDEF CPUX64}
var
  Wow64: BOOL;
{$ENDIF}
begin
  FBaseAddress := UIntPtr(ADebugEvent.CreateProcessInfo.lpBaseOfImage);
  FProcessHandle := ADebugEvent.CreateProcessInfo.hProcess;
  FThreadHandle := ADebugEvent.CreateProcessInfo.hThread;

  {$IFDEF CPUX64}
  Wow64 := False;
  if IsWow64Process(FProcessHandle, Wow64) and Wow64 then
  begin
    FTargetIs32Bit := True;
    FTargetPointerSize := 4;
  end
  else
  begin
    FTargetIs32Bit := False;
    FTargetPointerSize := 8;
  end;
  {$ELSE}
  FTargetIs32Bit := True;
  FTargetPointerSize := 4;
  {$ENDIF}

  if ADebugEvent.CreateProcessInfo.hFile <> 0 then
    CloseHandle(ADebugEvent.CreateProcessInfo.hFile);

  FActiveThreads[ADebugEvent.dwThreadId] := ADebugEvent.CreateProcessInfo.hThread;

  for var I: Integer := 0 to FBreakpoints.Count - 1 do
  begin
    if not Assigned(FBreakpoints[I].Address) and (FBreakpoints[I].MapVA <> 0) then
      FBreakpoints[I].Address := Pointer(FBaseAddress + $1000 + FBreakpoints[I].MapVA);
  end;
end;

procedure TDebugger.HandleCreateThread(const ADebugEvent: TDebugEvent);
begin
  FActiveThreads[ADebugEvent.dwThreadId] := ADebugEvent.CreateThread.hThread;
end;

procedure TDebugger.HandleExitThread(const ADebugEvent: TDebugEvent);
begin
  FActiveThreads.Remove(ADebugEvent.dwThreadId);
end;

procedure TDebugger.HandleException(const ADebugEvent: TDebugEvent; var AContinueStatus: Cardinal);

  {$IFDEF CPUX64}
  procedure CtxSetEFlags(var AContext: TContext; var AWow64Context: TWow64Context; AValue: Cardinal);
  begin
    if FTargetIs32Bit then AWow64Context.EFlags := AValue
    else AContext.EFlags := AValue;
  end;
  function CtxGetEFlags(const AContext: TContext; const AWow64Context: TWow64Context): Cardinal;
  begin
    if FTargetIs32Bit then Result := AWow64Context.EFlags
    else Result := AContext.EFlags;
  end;
  procedure CtxClearDr6Bits(var AContext: TContext; var AWow64Context: TWow64Context);
  begin
    if FTargetIs32Bit then AWow64Context.Dr6 := AWow64Context.Dr6 and not Cardinal($F)
    else AContext.Dr6 := AContext.Dr6 and not $F;
  end;
  function CtxGetDr6(const AContext: TContext; const AWow64Context: TWow64Context): UIntPtr;
  begin
    if FTargetIs32Bit then Result := AWow64Context.Dr6
    else Result := AContext.Dr6;
  end;
  function CtxGetSp(const AContext: TContext; const AWow64Context: TWow64Context): UIntPtr;
  begin
    if FTargetIs32Bit then Result := AWow64Context.Esp
    else Result := AContext.Rsp;
  end;
  function CtxGetIp(const AContext: TContext; const AWow64Context: TWow64Context): UIntPtr;
  begin
    if FTargetIs32Bit then Result := AWow64Context.Eip
    else Result := AContext.Rip;
  end;
  {$ELSE}
  procedure CtxSetEFlags(var AContext: TContext; AValue: Cardinal);
  begin
    AContext.EFlags := AValue;
  end;
  function CtxGetEFlags(const AContext: TContext): Cardinal;
  begin
    Result := AContext.EFlags;
  end;
  procedure CtxClearDr6Bits(var AContext: TContext);
  begin
    AContext.Dr6 := AContext.Dr6 and not $F;
  end;
  function CtxGetDr6(const AContext: TContext): UIntPtr;
  begin
    Result := AContext.Dr6;
  end;
  function CtxGetSp(const AContext: TContext): UIntPtr;
  begin
    Result := AContext.Esp;
  end;
  function CtxGetIp(const AContext: TContext): UIntPtr;
  begin
    Result := AContext.Eip;
  end;
  {$ENDIF}

var
  BP           : TBreakpoint;
  Context      : TContext;
  {$IFDEF CPUX64}
  Wow64Context : TWow64Context;
  {$ENDIF}
  CurrentThread: THandle;
  EF           : Cardinal;
  ExCode       : Cardinal;
  Handled      : Boolean;
begin
  AContinueStatus := DBG_EXCEPTION_NOT_HANDLED;
  ExCode := ADebugEvent.Exception.ExceptionRecord.ExceptionCode;


  if (ExCode = EXCEPTION_BREAKPOINT) or (ExCode = STATUS_WX86_BREAKPOINT) then
  begin
    if FFirstBreak then
    begin
      FFirstBreak := False;
      FReadyEvent.SetEvent;
      FContinueEvent.WaitFor(INFINITE);
      FContinueEvent.ResetEvent;
    end;
    AContinueStatus := DBG_CONTINUE;
  end
  else if (ExCode = EXCEPTION_SINGLE_STEP) or (ExCode = STATUS_WX86_SINGLE_STEP) then
  begin
    CurrentThread := OpenThread(THREAD_GET_CONTEXT or THREAD_SET_CONTEXT, False, ADebugEvent.dwThreadId);
    if CurrentThread = 0 then Exit;
    try
      if GetTargetContext(CurrentThread, CONTEXT_FULL or CONTEXT_DEBUG_REGISTERS, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF}) then
      begin
        BP := nil;
        for var I: Integer := 0 to FBreakpoints.Count - 1 do
        begin
          if (FBreakpoints[I].Slot >= 0) and ((CtxGetDr6(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF}) and (1 shl FBreakpoints[I].Slot)) <> 0) then
          begin
            BP := FBreakpoints[I];
            Break;
          end;
        end;

        if (BP <> nil) and (BP = FStepReturnBP) then
        begin
          if (FStepCallSp <> 0) and
             ((ADebugEvent.dwThreadId <> FStepThreadId) or
              (CtxGetSp(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF}) <= FStepCallSp)) then
          begin
            // Not the return the step-over waits for: another thread ran
            // through the return address, or a deeper recursive
            // activation returned through the same call site (its stack
            // pointer is still below the stepped-over call's). Keep the
            // breakpoint armed and run on.
            EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            EF := (EF or $10000) and not $100; // RF, no TF
            CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF);
            CtxClearDr6Bits(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            AContinueStatus := DBG_CONTINUE;
            Exit;
          end;

          FBreakpointLock.Enter;
          try
            FBreakpoints.Remove(FStepReturnBP);
          finally
            FBreakpointLock.Leave;
          end;
          FStepReturnBP := nil;
          FStepCallSp := 0;
          // Single-stepping resumes from the return address.
          FStepPrevIp := CtxGetIp(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
          FStepPrevSp := CtxGetSp(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});

          var Stack := GetStackTrace(CurrentThread);
          var CurLine := 0;
          if Length(Stack) > 0 then
            CurLine := Stack[0].LineNumber;

          if CurLine > 0 then
          begin
            if (Stack[0].UnitName <> FStepStartUnit) or (CurLine <> FStepStartLine) then
            begin
              FStepType := stNone;
              EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              EF := EF and not $100;
              EF := EF or $10000; // RF
              CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF);
              CtxClearDr6Bits(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              FLastBreakpointHit := TBreakpoint.Create(Stack[0].UnitName, CurLine, Stack[0].Address);
              FLastThreadHit := CurrentThread;
              FLastThreadId := ADebugEvent.dwThreadId;
              FLastPauseWasException := False;
              FLastPauseWasStep := True;
              ClearContinueSignal;
              FBreakpointHitEvent.SetEvent;
              if Assigned(FOnStepped) then FOnStepped(Self, FLastBreakpointHit);
              FContinueEvent.WaitFor(INFINITE);
              if FStepType <> stNone then
              begin
                EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
                CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF or $100);
              end;
              SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              AContinueStatus := DBG_CONTINUE;
            end
            else
            begin
              EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              EF := EF or $10000 or $100; // RF + TF
              CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF);
              CtxClearDr6Bits(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              AContinueStatus := DBG_CONTINUE;
            end;
          end
          else
          begin
            EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            EF := EF or $10000 or $100; // RF + TF
            CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF);
            CtxClearDr6Bits(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            AContinueStatus := DBG_CONTINUE;
          end;
        end
        else if BP <> nil then
        begin
          // A user breakpoint ends a pending step (e.g. it sits inside
          // the routine being stepped over): drop the step state so the
          // armed return breakpoint cannot surface later as a phantom
          // step stop.
          CancelPendingStep;
          FLastBreakpointHit := BP;
          FLastThreadHit := CurrentThread;
          FLastThreadId := ADebugEvent.dwThreadId;
          FLastPauseWasException := False;
          FLastPauseWasStep := False;
          ClearContinueSignal;
          FBreakpointHitEvent.SetEvent;
          if Assigned(FOnBreakpoint) then
            FOnBreakpoint(Self, BP);

          FContinueEvent.WaitFor(INFINITE);
          // §6.37 getter call-injection: while paused at this BP an
          // evaluate of a getter-backed property parks a request and
          // signals FContinueEvent. Service every pending request here
          // (running the getter via a self-contained nested pump) and
          // re-wait, until a genuine continue arrives with no request.
          // Purely additive: with no request this loop is skipped and
          // the original resume below runs unchanged.
          while FCallInjectRequest do
          begin
            FCallInjectRequest := False;
            PerformInjectedCallOnDebugThread(ADebugEvent.dwProcessId,
              ADebugEvent.dwThreadId, CurrentThread);
            ClearContinueSignal;
            FCallReturnEvent.SetEvent;
            FContinueEvent.WaitFor(INFINITE);
          end;

          EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
          EF := EF or $10000; // RF
          CtxClearDr6Bits(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
          if FStepType <> stNone then
            EF := EF or $100; // TF
          CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF);

          SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
          AContinueStatus := DBG_CONTINUE;
        end
        else if FStepType <> stNone then
        begin
          var CurIp := CtxGetIp(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
          var CurSp := CtxGetSp(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});

          // Step-over must run a called routine to its return (issue #21).
          // The frame-depth test further down cannot see a call at its
          // first instruction: the callee has not pushed its frame yet,
          // so the EBP chain is exactly as deep as in the caller, and the
          // callee's first source line used to be reported as the next
          // statement. Recognise the call itself instead -- the
          // instruction just executed was a CALL and it pushed exactly
          // one return address -- and resume at that return address.
          if FStepCallRetAddr <> 0 then
          begin
            // No debug register was free for a return breakpoint: the
            // callee is single-stepped until control is back at the
            // return address with the call's stack slot popped.
            if (CurIp = FStepCallRetAddr) and (CurSp > FStepCallSp) then
            begin
              FStepCallRetAddr := 0;
              FStepCallSp := 0;
            end
            else
            begin
              EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF or $100);
              SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              AContinueStatus := DBG_CONTINUE;
              Exit;
            end;
          end
          else if (FStepType = stOver) and (FStepPrevIp <> 0) and
                  (CurSp + UIntPtr(FTargetPointerSize) = FStepPrevSp) and
                  IsCallInstructionAt(FStepPrevIp) then
          begin
            var CallRet := ReadTargetPointer(Pointer(CurSp));
            // CallRet = CurIp is the "call $+5" get-PC idiom, not a call
            // into a routine.
            if (CallRet <> 0) and (CallRet <> CurIp) then
            begin
              FStepCallSp := CurSp;
              EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              if HasFreeBreakpointSlot then
              begin
                FStepReturnBP := TBreakpoint.Create('', 0, Pointer(CallRet));
                FBreakpointLock.Enter;
                try
                  FBreakpoints.Add(FStepReturnBP);
                finally
                  FBreakpointLock.Leave;
                end;
                EF := EF and not $100;   // run freely up to the return
              end
              else
              begin
                FStepCallRetAddr := CallRet;
                EF := EF or $100;        // single-step through the callee
              end;
              CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF);
              SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              AContinueStatus := DBG_CONTINUE;
              Exit;
            end;
          end;
          FStepPrevIp := CurIp;
          FStepPrevSp := CurSp;

          var Stack := GetStackTrace(CurrentThread);
          var StopStepping := False;

          if Length(Stack) > 0 then
          begin
            var CurUnit := Stack[0].UnitName;
            var CurLine := Stack[0].LineNumber;
            var CurDepth := Length(Stack);

            if (CurUnit <> '') and (CurLine > 0) then
            begin
              case FStepType of
                stInto:
                  if (CurUnit <> FStepStartUnit) or (CurLine <> FStepStartLine) then
                    StopStepping := True;
                stOver:
                  if ((CurUnit <> FStepStartUnit) or (CurLine <> FStepStartLine)) and (CurDepth <= FStepStartDepth) then
                    StopStepping := True;
              end;
            end
            else if CurLine = 0 then
            begin
              var Sp := CtxGetSp(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
              var RetAddr := ReadTargetPointer(Pointer(Sp));
              if RetAddr <> 0 then
              begin
                // No stack-pointer ownership test for this legacy path
                // (FStepCallSp = 0): it also runs when the location is
                // not a routine entry.
                FStepCallSp := 0;
                FStepReturnBP := TBreakpoint.Create('', 0, Pointer(RetAddr));
                FBreakpointLock.Enter;
                try
                  FBreakpoints.Add(FStepReturnBP);
                finally
                  FBreakpointLock.Leave;
                end;
                EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
                CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF and not $100);
                SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
                AContinueStatus := DBG_CONTINUE;
              end
              else
              begin
                EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
                CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF or $100);
                SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
                AContinueStatus := DBG_CONTINUE;
              end;
              Exit;
            end;
          end;

          if StopStepping then
          begin
            FStepType := stNone;
            EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            EF := EF and not $100; // Clear TF

            if Length(Stack) > 0 then
              FLastBreakpointHit := TBreakpoint.Create(Stack[0].UnitName, Stack[0].LineNumber, Stack[0].Address)
            else
              FLastBreakpointHit := TBreakpoint.Create('Unknown', 0, nil);

            FLastThreadHit := CurrentThread;
            FLastThreadId := ADebugEvent.dwThreadId;
            FLastPauseWasException := False;
            FLastPauseWasStep := True;
            ClearContinueSignal;
            FBreakpointHitEvent.SetEvent;
            if Assigned(FOnStepped) then
              FOnStepped(Self, FLastBreakpointHit);
            FContinueEvent.WaitFor(INFINITE);

            if FStepType <> stNone then
              EF := EF or $100;
            CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF);
            SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            AContinueStatus := DBG_CONTINUE;
          end
          else
          begin
            EF := CtxGetEFlags(Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            CtxSetEFlags(Context, {$IFDEF CPUX64}Wow64Context,{$ENDIF} EF or $100); // Keep TF
            SetTargetContext(CurrentThread, Context{$IFDEF CPUX64}, Wow64Context{$ENDIF});
            AContinueStatus := DBG_CONTINUE;
          end;
        end
        else
          AContinueStatus := DBG_CONTINUE;
      end;
    finally
      CloseHandle(CurrentThread);
    end;
  end
  else if (ExCode <> EXCEPTION_BREAKPOINT) and (ExCode <> STATUS_WX86_BREAKPOINT) and
          (ExCode <> EXCEPTION_MS_VC_THREAD_NAME) then
  begin
    // The ignore list (FIgnoredExceptions) only ever matches Delphi
    // language exceptions ($0EEDFADE), because only those carry a Delphi
    // class name. ReadExceptionClassName returns '' for any other code,
    // so a native/OS first-chance exception (e.g. C0000005 access
    // violation, E06D7363 C++ EH) can NEVER be suppressed by class name.
    // Three suppression paths are checked, in order:
    //   1) ignored Delphi class    (ignore_exception "EPrinter")
    //   2) ignored raw code        (ignore_exception_code C0000005)
    //   3) native first-chance, when break-on-native-first-chance is off
    var LIsDelphiExc := ExCode = EXCEPTION_DELPHI_LANGUAGE;
    var ExClass      := ReadExceptionClassName(ADebugEvent.Exception.ExceptionRecord);
    var LFirstChance := ADebugEvent.Exception.dwFirstChance <> 0;

    var LIsIgnored := False;
    if LIsDelphiExc and IsExceptionIgnored(ExClass) then
      LIsIgnored := True
    else if IsExceptionCodeIgnored(ExCode) then
      LIsIgnored := True
    else if (not LIsDelphiExc) and LFirstChance and (not FBreakOnNativeFirstChance) then
      LIsIgnored := True;

    if LIsIgnored then
    begin
      AContinueStatus := DBG_EXCEPTION_NOT_HANDLED;
      Exit;
    end;

    FLastException := ADebugEvent.Exception.ExceptionRecord;
    FLastExceptionFirstChance := LFirstChance;
    FLastExceptionClassName := ExClass;
    FLastPauseWasException := True;
    FLastPauseWasStep := False;
    CurrentThread := OpenThread(THREAD_GET_CONTEXT or THREAD_SET_CONTEXT, False, ADebugEvent.dwThreadId);
    if CurrentThread <> 0 then
    begin
      FLastThreadHit := CurrentThread;
      Handled := False;
      // The handler is told of the pause first and may itself continue.
      ClearContinueSignal;
      if Assigned(FOnException) then FOnException(Self, FLastException, FLastExceptionFirstChance, Handled);
      if Handled then
      begin
        FLastBreakpointHit := nil;
        FBreakpointHitEvent.SetEvent;
        FContinueEvent.WaitFor(INFINITE);
        AContinueStatus := DBG_EXCEPTION_NOT_HANDLED;
      end
      else
        AContinueStatus := DBG_EXCEPTION_NOT_HANDLED;
      CloseHandle(CurrentThread);
    end;
  end;
end;

procedure TDebugger.AppendOutputLine(ASource: TCapturedOutputSource; const AText: String);
var
  Line: TCapturedOutputLine;
begin
  if AText = '' then
    Exit;
  FOutputLock.Enter;
  try
    Line.Index := FOutputNextIndex;
    Line.Source := ASource;
    Line.Text := AText;
    FOutputBuffer.Add(Line);
    Inc(FOutputNextIndex);
  finally
    FOutputLock.Leave;
  end;
end;

procedure TDebugger.ConsumePipeBytes(ASource: TCapturedOutputSource;
  var APartial: TBytes; const ABytes: TBytes; ALength: Integer);
// Splits incoming bytes on LF, decodes each completed line as OEM (Windows
// console default for Delphi WriteLn) into a UTF-16 string, and appends
// to the output buffer. Bytes past the last LF are stashed in <APartial>
// (which is the per-stream accumulator passed in by the caller) so a
// write that straddles a buffer boundary still produces one line.
var
  Combined : TBytes;
  Total    : Integer;
  StartIdx : Integer;
  I        : Integer;
  EndIdx   : Integer;
  LineBytes: TBytes;
  Decoded  : String;
begin
  if ALength <= 0 then
    Exit;
  Total := Length(APartial) + ALength;
  SetLength(Combined, Total);
  if Length(APartial) > 0 then
    Move(APartial[0], Combined[0], Length(APartial));
  Move(ABytes[0], Combined[Length(APartial)], ALength);

  StartIdx := 0;
  I := 0;
  while I < Total do
  begin
    if Combined[I] = 10 then // LF
    begin
      EndIdx := I;
      // strip trailing CR if present
      if (EndIdx > StartIdx) and (Combined[EndIdx - 1] = 13) then
        Dec(EndIdx);
      SetLength(LineBytes, EndIdx - StartIdx);
      if Length(LineBytes) > 0 then
        Move(Combined[StartIdx], LineBytes[0], Length(LineBytes));
      Decoded := TEncoding.GetEncoding(CP_OEMCP).GetString(LineBytes);
      AppendOutputLine(ASource, Decoded);
      StartIdx := I + 1;
    end;
    Inc(I);
  end;

  if StartIdx < Total then
  begin
    SetLength(APartial, Total - StartIdx);
    Move(Combined[StartIdx], APartial[0], Length(APartial));
  end
  else
    SetLength(APartial, 0);
end;

procedure TDebugger.StartOutputReaders;

  function MakeReaderThread(AHandle: THandle; ASource: TCapturedOutputSource;
    APartialPtr: PByte): TThread;
  // Trick: pass the per-stream Partial buffer reference as raw pointer
  // captured in the closure, then alias it back inside the thread body.
  var
    LHandle: THandle;
    LSource: TCapturedOutputSource;
  begin
    LHandle := AHandle;
    LSource := ASource;
    Result := TThread.CreateAnonymousThread(
      procedure
      var
        Buf      : TBytes;
        BytesRead: DWORD;
        Partial  : TBytes;
      begin
        SetLength(Buf, 4096);
        SetLength(Partial, 0);
        while not FTerminated do
        begin
          BytesRead := 0;
          if not Winapi.Windows.ReadFile(LHandle, Buf[0], Length(Buf), BytesRead, nil) then
            Break;
          if BytesRead = 0 then
            Break;
          ConsumePipeBytes(LSource, Partial, Buf, BytesRead);
        end;
        // Flush trailing bytes (no LF) so a final partial line survives.
        if Length(Partial) > 0 then
        begin
          var Trailing := TEncoding.GetEncoding(CP_OEMCP).GetString(Partial);
          SetLength(Partial, 0);
          if Trailing <> '' then
            AppendOutputLine(LSource, Trailing);
        end;
      end);
    Result.FreeOnTerminate := False;
  end;

begin
  if not Assigned(FOutputStdoutThread) then
  begin
    FOutputStdoutThread := MakeReaderThread(FOutputStdoutRead, cosStdout, nil);
    FOutputStdoutThread.Start;
  end;
  if not Assigned(FOutputStderrThread) then
  begin
    FOutputStderrThread := MakeReaderThread(FOutputStderrRead, cosStderr, nil);
    FOutputStderrThread.Start;
  end;
end;

procedure TDebugger.StopOutputReaders;

  procedure CloseAndJoin(var AWriteH, AReadH: THandle; var AThread: TThread);
  begin
    // Closing the write end signals EOF to the blocked ReadFile call.
    if AWriteH <> 0 then
    begin
      CloseHandle(AWriteH);
      AWriteH := 0;
    end;
    if Assigned(AThread) then
    begin
      AThread.WaitFor;
      FreeAndNil(AThread);
    end;
    if AReadH <> 0 then
    begin
      CloseHandle(AReadH);
      AReadH := 0;
    end;
  end;

begin
  CloseAndJoin(FOutputStdoutWrite, FOutputStdoutRead, FOutputStdoutThread);
  CloseAndJoin(FOutputStderrWrite, FOutputStderrRead, FOutputStderrThread);
end;

procedure TDebugger.HandleOutputDebugString(const ADebugEvent: TDebugEvent);
var
  Address  : Pointer;
  Bytes    : TBytes;
  Decoded  : String;
  Len      : Integer;
  Trim     : Integer;
begin
  Address := ADebugEvent.DebugString.lpDebugStringData;
  Len := ADebugEvent.DebugString.nDebugStringLength;
  if (Address = nil) or (Len <= 0) then
    Exit;

  if ADebugEvent.DebugString.fUnicode <> 0 then
    Bytes := ReadProcessMemory(Address, NativeUInt(Len) * SizeOf(WideChar))
  else
    Bytes := ReadProcessMemory(Address, NativeUInt(Len));

  if Length(Bytes) = 0 then
    Exit;

  if ADebugEvent.DebugString.fUnicode <> 0 then
    Decoded := TEncoding.Unicode.GetString(Bytes)
  else
    Decoded := TEncoding.GetEncoding(CP_ACP).GetString(Bytes);

  // Strip trailing nulls and CR/LF that OutputDebugString often includes.
  Trim := Length(Decoded);
  while (Trim > 0) and CharInSet(Decoded[Trim], [#0, #10, #13]) do
    Dec(Trim);
  if Trim < Length(Decoded) then
    SetLength(Decoded, Trim);

  AppendOutputLine(cosOds, Decoded);
end;

function TDebugger.GetCapturedOutput(ASinceIndex: Integer): TArray<TCapturedOutputLine>;
var
  ResultList: IList<TCapturedOutputLine>;
  I         : Integer;
begin
  FOutputLock.Enter;
  try
    ResultList := Collections.NewPlainList<TCapturedOutputLine>;
    for I := 0 to FOutputBuffer.Count - 1 do
      if FOutputBuffer[I].Index > ASinceIndex then
        ResultList.Add(FOutputBuffer[I]);
    Result := ResultList.AsArray;
  finally
    FOutputLock.Leave;
  end;
end;

function TDebugger.GetCapturedOutputCount: Integer;
begin
  FOutputLock.Enter;
  try
    Result := FOutputBuffer.Count;
  finally
    FOutputLock.Leave;
  end;
end;

procedure TDebugger.StartDebugging(const AExecutablePath: string);
var
  ContinueStatus: Cardinal;
  DebugEvent    : TDebugEvent;
  ProcessInfo   : TProcessInformation;
  Running       : Boolean;
  SA            : TSecurityAttributes;
  StartupInfo   : TStartupInfo;
begin
  SA.nLength := SizeOf(SA);
  SA.lpSecurityDescriptor := nil;
  SA.bInheritHandle := True;

  // Two anonymous pipes: target's stdout writes into FOutputStdoutWrite,
  // stderr writes into FOutputStderrWrite. Two dedicated reader threads
  // drain the read ends and tag each line with the matching source so
  // the agent can later distinguish program output from error output.
  if not CreatePipe(FOutputStdoutRead, FOutputStdoutWrite, @SA, 64 * 1024) then
    raise Exception.Create('Failed to create stdout pipe: ' + IntToStr(GetLastError));
  if not CreatePipe(FOutputStderrRead, FOutputStderrWrite, @SA, 64 * 1024) then
  begin
    CloseHandle(FOutputStdoutRead);
    CloseHandle(FOutputStdoutWrite);
    FOutputStdoutRead := 0;
    FOutputStdoutWrite := 0;
    raise Exception.Create('Failed to create stderr pipe: ' + IntToStr(GetLastError));
  end;
  // Read ends stay on this side, must NOT be inherited by the child.
  SetHandleInformation(FOutputStdoutRead, HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation(FOutputStderrRead, HANDLE_FLAG_INHERIT, 0);

  FillChar(StartupInfo, SizeOf(StartupInfo), 0);
  StartupInfo.cb := SizeOf(StartupInfo);
  StartupInfo.dwFlags := STARTF_USESTDHANDLES;
  StartupInfo.hStdInput := GetStdHandle(STD_INPUT_HANDLE);
  StartupInfo.hStdOutput := FOutputStdoutWrite;
  StartupInfo.hStdError := FOutputStderrWrite;

  FillChar(ProcessInfo, SizeOf(ProcessInfo), 0);

  if not CreateProcess(nil, PChar(AExecutablePath), nil, nil, True, // True to inherit handles
    DEBUG_ONLY_THIS_PROCESS or NORMAL_PRIORITY_CLASS, nil, nil, StartupInfo, ProcessInfo) then
  begin
    StopOutputReaders;
    raise Exception.Create('Failed to create process: ' + IntToStr(GetLastError));
  end;

  FProcessId := ProcessInfo.dwProcessId;
  FThreadId := ProcessInfo.dwThreadId;
  FProcessHandle := ProcessInfo.hProcess;
  FThreadHandle := ProcessInfo.hThread;

  StartOutputReaders;

  Running := True;
  while Running do
  begin
    if not WaitForDebugEvent(DebugEvent, INFINITE) then
      Break;
    ContinueStatus := DBG_CONTINUE;
    case DebugEvent.dwDebugEventCode of
      CREATE_PROCESS_DEBUG_EVENT: HandleCreateProcess(DebugEvent);
      CREATE_THREAD_DEBUG_EVENT: HandleCreateThread(DebugEvent);
      EXIT_THREAD_DEBUG_EVENT: HandleExitThread(DebugEvent);
      EXCEPTION_DEBUG_EVENT: HandleException(DebugEvent, ContinueStatus);
      OUTPUT_DEBUG_STRING_EVENT: HandleOutputDebugString(DebugEvent);
      LOAD_DLL_DEBUG_EVENT:
        if DebugEvent.LoadDll.hFile <> 0 then
          CloseHandle(DebugEvent.LoadDll.hFile);
      EXIT_PROCESS_DEBUG_EVENT:
      begin
        Running := False;
        FLastBreakpointHit := nil;
        FLastException.ExceptionCode := 0;
        if Assigned(FOnProcessExit) then
          FOnProcessExit(Self, DebugEvent.ExitProcess.dwExitCode);
      end;
    end;

    if Running then
    begin
      for var e in FActiveThreads do
        ApplyBreakpointsToThread(e.Value);
    end;

    if not ContinueDebugEvent(DebugEvent.dwProcessId, DebugEvent.dwThreadId, ContinueStatus) then
      Break;
  end;
  FBreakpointHitEvent.SetEvent;
  FFinishedEvent.SetEvent;
end;

// --- IEvalProcessAccess implementation --------------------------------
// No-op reference counting: TDebugger's lifetime is owned by its creator,
// not by interface references the evaluator holds.
function TDebugger.QueryInterface(const IID: TGUID; out Obj): HResult;
begin
  if GetInterface(IID, Obj) then Result := S_OK
  else Result := E_NOINTERFACE;
end;

function TDebugger._AddRef: Integer;
begin
  Result := -1;
end;

function TDebugger._Release: Integer;
begin
  Result := -1;
end;

function TDebugger.GetTargetIs32Bit: Boolean;
begin
  Result := FTargetIs32Bit;
end;

function TDebugger.GetTargetPointerSize: Integer;
begin
  Result := FTargetPointerSize;
end;

function TDebugger.GetLastThreadHit: THandle;
begin
  Result := FLastThreadHit;
end;

function TDebugger.GetBaseAddress: UIntPtr;
begin
  Result := FBaseAddress;
end;

function TDebugger.GetCallResultSlot: UIntPtr;
begin
  Result := FCallResultSlot;
end;

function TDebugger.GetLastEnumTypeId: UInt32;
begin
  Result := FLastEnumTypeId;
end;

procedure TDebugger.SetLastEnumTypeId(AValue: UInt32);
begin
  FLastEnumTypeId := AValue;
end;

function TDebugger.GetLastEnumSourceFileIdx: Integer;
begin
  Result := FLastEnumSourceFileIdx;
end;

procedure TDebugger.SetLastEnumSourceFileIdx(AValue: Integer);
begin
  FLastEnumSourceFileIdx := AValue;
end;

function TDebugger.GetLocalsReader: TRsmReader;
begin
  Result := FLocalsReader;
end;

function TDebugger.GetTd32Reader: TTd32Reader;
begin
  if FUseTd32 then
    Result := FTd32Reader
  else
    Result := nil;
end;

function TDebugger.GetFormatters: IKeyValue<String, TEvaluateFormatter>;
begin
  Result := FFormatters;
end;

function TDebugger.GetPrimitiveTypeFormatters: IKeyValue<UInt16, String>;
begin
  Result := FPrimitiveTypeFormatters;
end;

// The variable-evaluation engine now lives in TVariableEvaluator
// (DPT.Debugger.Evaluate). EvaluateVariable delegates to it; the
// evaluator calls back through Self's IEvalProcessAccess seam.
function TDebugger.EvaluateVariable(const AName: String; var AType: String;
  out AValue, AHint: String; AOnPhase: TProc<String>): Boolean;
begin
  Result := FEvaluator.Evaluate(AName, AType, AValue, AHint, AOnPhase);
end;

/// <summary>
///   What a reader of the value of the last successful EvaluateVariable
///   has to know about it -- that the variable is an inline variable and
///   the paused line is outside its scope; empty when there is nothing.
/// </summary>
function TDebugger.LastEvaluateNote: String;
begin
  Result := FEvaluator.LastNote;
end;

function TDebugger.StrictObjectClassName(ACandBase: UIntPtr;
  out AClassName: String): Boolean;
// STRICT object detector (§6.36 recovery): a slot is a genuine live object
// reference only when [slot] is a Delphi VMT whose self-pointer anchor
// (vmtSelfPtr, VMT-88 Win32 / -200 Win64: -176 and the three pointers of
// CPP_ABI_ADJUST the Win64 RTL is built with) points back to the VMT itself.
// Random heap/stack bytes that merely happen to be a readable
// pointer-to-pointer almost never satisfy the self-anchor, so this is safe to
// drive a backward scan with.
var
  VMT, SelfPtr: UIntPtr;
  SelfOfs, I  : Integer;
begin
  Result := False;
  AClassName := '';
  if ACandBase = 0 then Exit;
  VMT := ReadTargetPointer(Pointer(ACandBase));
  if VMT = 0 then Exit;
  if FTargetIs32Bit then SelfOfs := 88 else SelfOfs := 200;
  if NativeInt(VMT) <= SelfOfs then Exit;
  SelfPtr := ReadTargetPointer(Pointer(NativeInt(VMT) - SelfOfs));
  if SelfPtr <> VMT then Exit;                  // not a genuine VMT
  if not ReadClassNameFromVMT(VMT, AClassName) then Exit;
  // Plausible Delphi identifier (incl. qualified-name / generic punctuation);
  // rejects a self-anchor coincidence that yields a garbage name. Reuse the
  // shared RSM identifier-char predicate rather than an ad-hoc set -- a live
  // VMT class name is ANSI, so each char is in 0..255.
  if (Length(AClassName) < 2) or (Length(AClassName) > 200) then
  begin
    AClassName := '';
    Exit;
  end;
  for I := 1 to Length(AClassName) do
    if not RsmIsPrintableAscii(Byte(Ord(AClassName[I]))) then
    begin
      AClassName := '';
      Exit;
    end;
  Result := True;
end;

function TDebugger.TryRecoverReferenceType(ASlotPtr: UIntPtr;
  out ADesc: String): Boolean;
// Names the runtime type behind a live reference slot (§6.36). Two shapes:
// (a) a direct OBJECT reference -- [slot] is the VMT, so ASlotPtr itself is the
// instance; (b) an INTERFACE reference -- ASlotPtr points at an IMT-field slot
// inside the implementing object, whose base sits a pointer-aligned distance
// before it. Scan backward on the TARGET pointer grid for the nearest genuine
// VMT. Uses the target pointer size (NOT the debugger's: a Win64 debugger
// inspecting a Win32 target must step by 4) and aligns first, since the
// interface slot can itself be unaligned.
var
  CN   : String;
  I    : Integer;
  Cand : UIntPtr;
  PtrSz: UIntPtr;
  Base0: UIntPtr;
begin
  Result := False;
  ADesc  := '';
  if StrictObjectClassName(ASlotPtr, CN) then
  begin
    ADesc := Format('object %s @ %x', [CN, ASlotPtr]);
    Exit(True);
  end;
  PtrSz := FTargetPointerSize;
  if PtrSz = 0 then PtrSz := 4;
  Base0 := ASlotPtr and not (PtrSz - 1);        // align down to ptr grid
  for I := 0 to 255 do
  begin
    if Base0 < UIntPtr(I) * PtrSz then Break;   // underflow guard
    Cand := Base0 - UIntPtr(I) * PtrSz;
    if StrictObjectClassName(Cand, CN) then
    begin
      ADesc := Format('interface @ %x (implemented by %s @ %x)',
        [ASlotPtr, CN, Cand]);
      Exit(True);
    end;
  end;
end;

/// <summary>
///   Returns True (with the record's type name) when the type index
///   ATypeIdx of the unit ASourceFileIdx -- that of a local in the
///   numbering of its routine's unit, or of a unit-level variable in the
///   numbering of the unit that declares it -- is a record. Used by
///   EvaluateVariable's record-terminal fallback so a whole-name evaluate
///   of a record surfaces a navigable hint instead of "Failed to
///   evaluate". AClsIdx returns the index in the reader's Classes.
///
///   The index is followed to the declaration of the type
///   (TRsmReader.DescribeUnitType); that answer is final, and AConfirmed
///   tells the caller so. Only an index that cannot be followed there is
///   looked up as a raw number in the file-wide type registry, where the
///   same number can be another unit's type: the caller treats such a hit
///   as unconfirmed (the §6.36 collision guard).
/// </summary>
function TDebugger.TryGetRecordTerminalName(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  out ARecTypeName: String; out AClsIdx: Integer; out AConfirmed: Boolean): Boolean;
var
  Desc: TRsmTypeDescription;
begin
  Result := False;
  ARecTypeName := '';
  AClsIdx := -1;
  AConfirmed := False;
  if (not Assigned(FLocalsReader)) or (ATypeIdx = 0) then Exit;
  Desc := FLocalsReader.DescribeUnitType(ASourceFileIdx, ATypeIdx);
  if Desc.Located then
  begin
    AClsIdx := Desc.StructIdx;
    AConfirmed := True;
  end
  else
    AClsIdx := FLocalsReader.FindClassIdxByRsmTypeId(ATypeIdx);
  if (AClsIdx < 0) or (FLocalsReader.Classes[AClsIdx].Kind <> skRecord) then
  begin
    AClsIdx := -1;
    Exit;
  end;
  ARecTypeName := FLocalsReader.Classes[AClsIdx].Name;
  Result := True;
end;


/// <summary>
///   Reads a Delphi long string (UnicodeString / AnsiString /
///   WideString) given its dynamic-pointer payload. <c>APtrVal</c>
///   is the value stored AT the variable: 0 means empty/nil,
///   otherwise it points at the character data with a 4-byte
///   length field at offset -4. Length is in characters for
///   UnicodeString / AnsiString, in bytes for WideString
///   (<c>ALengthIsBytes</c> = True).
/// </summary>
function TDebugger.ReadLongString(APtrVal: UIntPtr; ACharSize: Integer;
  AEncoding: TEncoding; ALengthIsBytes: Boolean; out AOut: String): Boolean;
var
  LenBytes : TBytes;
  StrLen   : Integer;
  Content  : TBytes;
  ByteCount: Integer;
begin
  Result := False;
  AOut := '';
  if APtrVal = 0 then
  begin
    Result := True;
    Exit;
  end;
  LenBytes := ReadProcessMemory(Pointer(APtrVal - 4), 4);
  if Length(LenBytes) <> 4 then
    Exit;
  Move(LenBytes[0], StrLen, 4);
  if (StrLen < 0) or (StrLen > 1024 * 1024) then
    Exit;
  if StrLen = 0 then
  begin
    Result := True;
    Exit;
  end;
  if ALengthIsBytes then
    ByteCount := StrLen
  else
    ByteCount := StrLen * ACharSize;
  Content := ReadProcessMemory(Pointer(APtrVal), ByteCount);
  if Length(Content) <> ByteCount then
    Exit;
  AOut := AEncoding.GetString(Content);
  Result := True;
end;

/// <summary>
///   Read the class name pointed at by
///   <c>AVMTPtr - vmtClassName</c>. Used by the dotted-walk's VMT
///   walk and by <c>FormatObject</c>. Offsets chosen empirically to
///   match the Delphi 12 layout including the CPP_ABI_ADJUST shift
///   on Win64.
/// </summary>
function TDebugger.ReadClassNameFromVMT(AVMTPtr: UIntPtr;
  out AClassName: String): Boolean;
var
  ClassNamePtr   : UIntPtr;
  VMTClassNameOfs: Integer;
  Buf            : TBytes;
  Len            : Byte;
begin
  Result := False;
  AClassName := '';
  if AVMTPtr = 0 then Exit;
  if FTargetIs32Bit then VMTClassNameOfs := 56 else VMTClassNameOfs := 136;
  // The callers probe arbitrary slot contents for a VMT; a small integer
  // (the first field of a record a pointer leads to) lies below the
  // class-name slot and is none.
  if AVMTPtr <= UIntPtr(VMTClassNameOfs) then Exit;
  ClassNamePtr := ReadTargetPointer(Pointer(AVMTPtr - UIntPtr(VMTClassNameOfs)));
  if ClassNamePtr = 0 then Exit;
  Buf := ReadProcessMemory(Pointer(ClassNamePtr), 256);
  if Length(Buf) <= 1 then Exit;
  Len := Buf[0];
  if (Len = 0) or (1 + Integer(Len) > Length(Buf)) then Exit;
  AClassName := TEncoding.ANSI.GetString(Buf, 1, Len);
  Result := True;
end;

/// <summary>
///   Reads the name of the unit that declares the class with the VMT
///   <paramref name="AVMTPtr"/>. The slot vmtTypeInfo of the VMT -- four
///   pointers in front of vmtClassName -- points to the type information
///   of the class (System.TypInfo): the kind tkClass, the name, and in
///   the type data behind it ClassType and ParentInfo (a pointer each),
///   PropCount (two bytes) and the unit name. The symbol file has a copy
///   of the same bytes for every class (DPT.Rsm.Format.md, class
///   trailer), which is what makes name and unit the key of a class
///   there. False when no unit name could be read.
/// </summary>
function TDebugger.ReadClassUnitFromVMT(AVMTPtr: UIntPtr; out AUnitName: String): Boolean;
var
  NameLen    : TBytes;
  TypeInfoOfs: Integer;
  TypeInfoPtr: UIntPtr;
begin
  AUnitName := '';
  if FTargetIs32Bit then TypeInfoOfs := 72 else TypeInfoOfs := 168;
  TypeInfoPtr := ReadTargetPointer(Pointer(AVMTPtr - UIntPtr(TypeInfoOfs)));
  NameLen := ReadProcessMemory(Pointer(TypeInfoPtr + 1), 1);
  Result := (Length(NameLen) = 1) and
    ReadTargetShortString(
      TypeInfoPtr + 2 + UIntPtr(NameLen[0]) + UIntPtr(2 * FTargetPointerSize) + 2, AUnitName);
end;

/// <summary>
///   Read exactly <c>AFieldKnownSize</c> bytes when we know the
///   field is narrower than 4 (Boolean = 1, Word / SmallInt = 2).
///   Zero-extend to 32 bits so a Word like <c>TMdt.Id</c> at offset
///   20 returns its actual value (1) instead of getting
///   concatenated with the next field's bytes
///   (1 | (1 shl 16) = 65537). A narrow signed type (SmallInt,
///   ShortInt, a subrange with a negative bound) reaches this
///   formatter already sign-extended to four bytes: the evaluator knows
///   width and sign from the definition of the type and passes no width.
/// </summary>
function TDebugger.FormatInt(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  ReadSize: Integer;
  IntVal  : Integer;
begin
  Result := False;
  AValue := '';
  ReadSize := 4;
  if (AFieldKnownSize > 0) and (AFieldKnownSize < 4) then
    ReadSize := AFieldKnownSize;
  if Length(ARawBytes) < ReadSize then Exit;
  IntVal := 0;
  Move(ARawBytes[0], IntVal, ReadSize);
  // Decimal first (the human-readable signed value), then the raw hex
  // pattern of exactly ReadSize bytes -- so a pointer-valued int like
  // -397207008 reads as "-397207008 (0xE8531A20)" without anyone having
  // to do the two's-complement conversion by hand. IntToHex on the
  // signed Integer already renders the bit pattern, and the ReadSize*2
  // width makes a clamped Word/Byte field's true width visible
  // (Word -> 0x0001, Byte -> 0xA5).
  AValue := IntToStr(IntVal) + ' (0x' + IntToHex(IntVal, ReadSize * 2) + ')';
  Result := True;
end;

/// <summary>
///   Same clamp story as <c>FormatInt</c>, extended to 8-byte
///   targets: a Cardinal field (size 4) reported via
///   <c>type=int64</c> should read 4 bytes and zero-extend to 64,
///   not pull 8 and concatenate.
/// </summary>
function TDebugger.FormatInt64(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  ReadSize: Integer;
  Int64Val: Int64;
begin
  Result := False;
  AValue := '';
  ReadSize := 8;
  if (AFieldKnownSize > 0) and (AFieldKnownSize < 8) then
    ReadSize := AFieldKnownSize;
  if Length(ARawBytes) < ReadSize then Exit;
  Int64Val := 0;
  Move(ARawBytes[0], Int64Val, ReadSize);
  // Same decimal + raw-hex shape as FormatInt; the ReadSize*2 width
  // gives a full-width Win64 pointer 16 hex digits and a clamped
  // 4-byte Cardinal exactly 8.
  AValue := IntToStr(Int64Val) + ' (0x' + IntToHex(Int64Val, ReadSize * 2) + ')';
  Result := True;
end;

/// <summary>
///   An integer of up to four bytes without a sign: a Cardinal above
///   High(Integer) is the number it is and not a negative one. The
///   evaluator picks this formatter for a four-byte integer whose type has
///   no negative value; a narrower one (Byte, Word) reads the same either
///   way and stays with <c>FormatInt</c>. The width clamp is that of
///   FormatInt.
/// </summary>
function TDebugger.FormatUInt(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  ReadSize: Integer;
  Value   : Cardinal;
begin
  Result := False;
  AValue := '';
  ReadSize := 4;
  if (AFieldKnownSize > 0) and (AFieldKnownSize < 4) then
    ReadSize := AFieldKnownSize;
  if Length(ARawBytes) < ReadSize then Exit;
  Value := 0;
  Move(ARawBytes[0], Value, ReadSize);
  AValue := UIntToStr(Value) + ' (0x' + IntToHex(Value, ReadSize * 2) + ')';
  Result := True;
end;

/// <summary>
///   The same for eight bytes: UInt64, and NativeUInt of a 64-bit
///   program. The width clamp is that of FormatInt64.
/// </summary>
function TDebugger.FormatUInt64(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  ReadSize: Integer;
  Value   : UInt64;
begin
  Result := False;
  AValue := '';
  ReadSize := 8;
  if (AFieldKnownSize > 0) and (AFieldKnownSize < 8) then
    ReadSize := AFieldKnownSize;
  if Length(ARawBytes) < ReadSize then Exit;
  Value := 0;
  Move(ARawBytes[0], Value, ReadSize);
  AValue := UIntToStr(Value) + ' (0x' + IntToHex(Value, ReadSize * 2) + ')';
  Result := True;
end;

/// <summary>
///   UnicodeString (the Delphi <c>string</c> default since D2009):
///   pointer to UTF-16 data, 4-byte length at -4 in characters.
/// </summary>
function TDebugger.FormatString(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  PtrVal: UIntPtr;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < FTargetPointerSize then Exit;
  PtrVal := 0;
  Move(ARawBytes[0], PtrVal, FTargetPointerSize);
  Result := ReadLongString(PtrVal, 2, TEncoding.Unicode, False, AValue);
end;

/// <summary>
///   AnsiString: pointer-to-byte data, 4-byte length at -4 in
///   CHARACTERS, codepage at -12 (since D2009). Decoding uses the
///   system ANSI codepage; for non-ASCII content the codepage at
///   -12 would give a more accurate decode but ASCII content is
///   identical either way.
/// </summary>
function TDebugger.FormatAnsiString(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  PtrVal: UIntPtr;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < FTargetPointerSize then Exit;
  PtrVal := 0;
  Move(ARawBytes[0], PtrVal, FTargetPointerSize);
  Result := ReadLongString(PtrVal, 1, TEncoding.ANSI, False, AValue);
end;

/// <summary>
///   WideString is BSTR-compatible: 4-byte length at -4 in BYTES
///   (not chars), data is UTF-16.
/// </summary>
function TDebugger.FormatWideString(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  PtrVal: UIntPtr;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < FTargetPointerSize then Exit;
  PtrVal := 0;
  Move(ARawBytes[0], PtrVal, FTargetPointerSize);
  Result := ReadLongString(PtrVal, 2, TEncoding.Unicode, True, AValue);
end;

/// <summary>
///   ShortString is INLINE: the variable IS a length-prefixed
///   buffer (max 256 bytes), not a pointer. Re-read up to 256 bytes
///   from <c>AAddr</c> -- which the caller consolidated to point at
///   the actual storage regardless of whether the source was a
///   local stack slot or a global.
/// </summary>
function TDebugger.FormatShortString(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  Buf    : TBytes;
  LenByte: Byte;
begin
  Result := False;
  AValue := '';
  if not Assigned(AAddr) then Exit;
  Buf := ReadProcessMemory(AAddr, 256);
  if Length(Buf) < 1 then Exit;
  LenByte := Buf[0];
  if Integer(LenByte) + 1 > Length(Buf) then Exit;
  if LenByte = 0 then
    AValue := ''
  else
    AValue := TEncoding.ANSI.GetString(Buf, 1, LenByte);
  Result := True;
end;

/// <summary>
///   IEEE 754 single-precision (4 bytes). The RawBytes slot is at
///   least 8 bytes; we consume the first 4 and ignore the rest.
/// </summary>
function TDebugger.FormatSingle(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  SingleVal: Single;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < 4 then Exit;
  SingleVal := 0.0;
  Move(ARawBytes[0], SingleVal, 4);
  AValue := FloatToStrF(SingleVal, ffGeneral, 7, 0,
    TFormatSettings.Invariant);
  Result := True;
end;

/// <summary>
///   IEEE 754 double-precision (8 bytes). RawBytes is sized at 8.
/// </summary>
function TDebugger.FormatDouble(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  DoubleVal: Double;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < 8 then Exit;
  DoubleVal := 0.0;
  Move(ARawBytes[0], DoubleVal, 8);
  AValue := FloatToStrF(DoubleVal, ffGeneral, 15, 0,
    TFormatSettings.Invariant);
  Result := True;
end;

/// <summary>
///   <c>Extended</c> as the program has it: the 80-bit format of ten
///   bytes in a 32-bit program, a Double of eight in a 64-bit one. For a
///   value whose type is known the evaluator picks by the definition of
///   that type, which says Double for the Extended of a 64-bit program;
///   this formatter decides for a value read with <c>type=extended</c>.
/// </summary>
function TDebugger.FormatExtended(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
begin
  if FTargetIs32Bit then
    Result := FormatExtended80(ARawBytes, AAddr, AFieldKnownSize, AValue)
  else
    Result := FormatDouble(ARawBytes, AAddr, AFieldKnownSize, AValue);
end;

/// <summary>
///   Real48, the six-byte floating-point type (Real48ToDouble). Its 40
///   significant bits are 12 decimal digits; 11 are shown, so that what a
///   decimal fraction was rounded to on its way into the six bytes does
///   not show.
/// </summary>
function TDebugger.FormatReal48(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < 6 then Exit;
  AValue := FloatToStrF(Real48ToDouble(ARawBytes), ffGeneral, 11, 0, TFormatSettings.Invariant);
  Result := True;
end;

/// <summary>
///   The 80-bit floating-point format (10 bytes), whatever the program
///   is: <c>Extended</c> of a 32-bit program, and the ten bytes of a
///   <c>TExtended80Rec</c> in either.
///   Re-read 10 bytes from <c>AAddr</c> and decode the 80-bit
///   format manually into a Double for printing. The manual decode
///   avoids depending on the host DPT.exe's own
///   <c>SizeOf(Extended)</c>.
/// </summary>
/// <remarks>
///   80-bit Extended layout (LE):
///   <list type="bullet">
///     <item>bytes 0..7 = 64-bit mantissa with EXPLICIT leading 1 bit</item>
///     <item>bytes 8..9 = 1-bit sign + 15-bit biased exponent (bias $3FFF)</item>
///   </list>
/// </remarks>
function TDebugger.FormatExtended80(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  ExtBuf    : TBytes;
  Mantissa  : UInt64;
  SignExp   : UInt16;
  Sign      : UInt64;
  Exp80     : Integer;
  ExpD      : Integer;
  DoubleBits: UInt64;
  DoubleVal : Double;
begin
  Result := False;
  AValue := '';
  if not Assigned(AAddr) then Exit;
  ExtBuf := ReadProcessMemory(AAddr, 10);
  if Length(ExtBuf) <> 10 then Exit;
  Mantissa := 0;
  SignExp := 0;
  Move(ExtBuf[0], Mantissa, 8);
  Move(ExtBuf[8], SignExp, 2);
  Sign := (SignExp shr 15) and 1;
  Exp80 := SignExp and $7FFF;
  if (Exp80 = 0) and (Mantissa = 0) then
    DoubleBits := Sign shl 63       // +/- zero
  else if Exp80 = $7FFF then
    // Inf / NaN: forward to Double Inf / NaN.
    DoubleBits := (Sign shl 63) or
                  (UInt64($7FF) shl 52) or
                  (UInt64(Ord(Mantissa <> $8000000000000000)) shl 51)
  else
  begin
    // Normalized: rebias exponent (80-bit bias $3FFF -> Double
    // bias $3FF) and drop the explicit leading-1 bit by shifting
    // the mantissa right by 11.
    ExpD := Exp80 - $3FFF + $3FF;
    if ExpD <= 0 then
      DoubleBits := Sign shl 63          // underflow -> +/- zero
    else if ExpD >= $7FF then
      DoubleBits := (Sign shl 63) or
                    (UInt64($7FF) shl 52)  // overflow -> +/- Inf
    else
      DoubleBits := (Sign shl 63) or
                    (UInt64(ExpD) shl 52) or
                    ((Mantissa and $7FFFFFFFFFFFFFFF) shr 11);
  end;
  DoubleVal := 0.0;
  Move(DoubleBits, DoubleVal, 8);
  AValue := FloatToStrF(DoubleVal, ffGeneral, 18, 0,
    TFormatSettings.Invariant);
  Result := True;
end;

/// <summary>
///   Boolean field: read <c>AFieldKnownSize</c> bytes (default 1)
///   and emit <c>"True"</c> / <c>"False"</c>. Delphi's
///   <c>Boolean</c> / <c>ByteBool</c> are 1 byte, <c>WordBool</c>
///   is 2, <c>LongBool</c> is 4. Any non-zero raw value reads as
///   True; the formatter doesn't restrict itself to {0, 1} because
///   <c>LongBool(-1)</c> is the documented Win32-API True.
/// </summary>
function TDebugger.FormatBool(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  ReadSize: Integer;
  IntVal  : Integer;
begin
  Result := False;
  AValue := '';
  ReadSize := 1;
  if (AFieldKnownSize > 0) and (AFieldKnownSize <= 4) then
    ReadSize := AFieldKnownSize;
  if Length(ARawBytes) < ReadSize then Exit;
  IntVal := 0;
  Move(ARawBytes[0], IntVal, ReadSize);
  if IntVal = 0 then AValue := 'False' else AValue := 'True';
  Result := True;
end;

/// <summary>
///   Char / WideChar: the two bytes of a UTF-16 code unit, shown as
///   FormatCharCode has it. The width is that of the type, whatever the
///   caller knows about the field: the gap to the next field is no width.
/// </summary>
function TDebugger.FormatChar(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
begin
  Result := Length(ARawBytes) >= 2;
  if Result then
    AValue := FormatCharCode(ARawBytes[0] or (Word(ARawBytes[1]) shl 8), False)
  else
    AValue := '';
end;

/// <summary>
///   AnsiChar: one byte, shown as FormatCharCode has it for an AnsiChar.
/// </summary>
function TDebugger.FormatAnsiChar(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
begin
  Result := Length(ARawBytes) >= 1;
  if Result then
    AValue := FormatCharCode(ARawBytes[0], True)
  else
    AValue := '';
end;

/// <summary>
///   Enum: read the ordinal byte from the raw value, then resolve it
///   to the declared identifier via the RSM enum registry. The output
///   is <c>"Identifier (Ordinal)"</c> so the caller keeps access to
///   both the readable form and the underlying numeric value.
/// </summary>
/// <remarks>
///   <c>FLastEnumTypeId</c> is the enum type the auto-detection layer
///   matched. Without it, the formatter can't pick the right enum -- so
///   callers must populate it before dispatching; the auto-detection
///   path in <c>EvaluateVariable</c> takes care of that. With
///   <c>FLastEnumSourceFileIdx</c> at 0 or above it is a type index of
///   that unit: the unit's enumeration definition then gives the storage
///   size and tells whether the value is signed, and the value is read
///   exactly. Without one only the ordinal is shown.
/// </remarks>
function TDebugger.FormatEnum(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  EnumDef : TRsmUnitEnumDef;
  Ordinal : Integer;
  EnumName: String;
  W       : Integer;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < 1 then Exit;
  if (FLastEnumTypeId <> 0) and (FLastEnumSourceFileIdx >= 0) and Assigned(FLocalsReader) and
     FLocalsReader.TryGetEnumTypeDef(FLastEnumSourceFileIdx, FLastEnumTypeId, EnumDef) and
     (Length(ARawBytes) >= EnumDef.Size) then
  begin
    Ordinal := 0;
    Move(ARawBytes[0], Ordinal, EnumDef.Size);
    // An enumeration with a negative element is stored signed.
    if (EnumDef.MinValue < 0) and (EnumDef.Size < SizeOf(Ordinal)) and
       ((ARawBytes[EnumDef.Size - 1] and $80) <> 0) then
      Ordinal := Ordinal or Integer(Cardinal($FFFFFFFF) shl (8 * EnumDef.Size));
    if FLocalsReader.TryGetEnumElementName(FLastEnumSourceFileIdx, FLastEnumTypeId, Ordinal, EnumName) then
      AValue := Format('%s (%d)', [EnumName, Ordinal])
    else
      AValue := Format('<unknown> (%d)', [Ordinal]);
    Exit(True);
  end;
  // No enumeration definition: the enum type is not known (the caller
  // asked for the formatter by name on a variable whose type could not be
  // followed to its declaring unit), or the bytes are too few. Surface
  // the field-size ordinal so the caller still sees something useful.
  // AFieldKnownSize comes from Member.Size, the size of the field's type;
  // without it one byte is read.
  W := AFieldKnownSize;
  if W <= 0 then W := 1;
  if W > 4 then W := 4;
  if Length(ARawBytes) < W then W := Length(ARawBytes);
  Ordinal := 0;
  Move(ARawBytes[0], Ordinal, W);
  AValue := Format('<unknown> (%d)', [Ordinal]);
  Result := True;
end;

/// <summary>
///   TGUID: 16 bytes laid out as D1:LongWord, D2:Word, D3:Word,
///   D4:array[0..7] of Byte. The uniform RawBytes slot is only 8 bytes
///   wide, so the full 16 are read from the live address; output is the
///   canonical brace form, e.g. <c>{4F9A2C10-1111-2222-3333-444455556666}</c>.
/// </summary>
function TDebugger.FormatGuid(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  Buf : TBytes;
  Guid: TGUID;
begin
  Result := False;
  AValue := '';
  if Assigned(AAddr) then
    Buf := ReadProcessMemory(AAddr, SizeOf(TGUID))
  else
    Buf := ARawBytes;
  if Length(Buf) < SizeOf(TGUID) then Exit;
  Move(Buf[0], Guid, SizeOf(TGUID));
  AValue := GUIDToString(Guid);
  Result := True;
end;

/// <summary>
///   Currency: 8-byte scaled Int64 with implicit 4-decimal scaling
///   (the on-disk value is the literal Int64 of <c>Value * 10000</c>).
///   Output is fixed-point with 4 decimal places, period as decimal
///   separator (invariant formatting) so the result is locale-stable.
/// </summary>
function TDebugger.FormatCurrency(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  CurrVal: Currency;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < 8 then Exit;
  CurrVal := 0;
  Move(ARawBytes[0], CurrVal, 8);
  AValue := CurrToStrF(CurrVal, ffFixed, 4, TFormatSettings.Invariant);
  Result := True;
end;

/// <summary>
///   Read the field as an instance pointer, then walk the VMT to
///   read the runtime class name. Output is
///   <c>"ClassName @ HexAddr"</c> or <c>"nil"</c> for a null
///   pointer, or <c>"Object @ HexAddr"</c> when the pointer is
///   non-zero but the VMT walk fails (garbage pointer).
/// </summary>
function TDebugger.FormatObject(const ARawBytes: TBytes; AAddr: Pointer;
  AFieldKnownSize: Integer; out AValue: String): Boolean;
var
  PtrVal   : UIntPtr;
  VMTPtr   : UIntPtr;
  ClassName: String;
begin
  Result := False;
  AValue := '';
  if Length(ARawBytes) < FTargetPointerSize then Exit;
  PtrVal := 0;
  Move(ARawBytes[0], PtrVal, FTargetPointerSize);
  if PtrVal = 0 then
  begin
    AValue := 'nil';
    Exit(True);
  end;
  VMTPtr := ReadTargetPointer(Pointer(PtrVal));
  if (VMTPtr <> 0) and ReadClassNameFromVMT(VMTPtr, ClassName) then
    AValue := ClassName + ' @ ' +
              Format('%.*x', [FTargetPointerSize * 2, PtrVal])
  else if (VMTPtr <> 0) and TryRecoverReferenceType(PtrVal, ClassName) then
    // §6.36: [PtrVal] is a readable pointer but not a class VMT -- typically
    // an interface reference (slot -> IMT). Recover and name the implementing
    // object instead of emitting a bare "Object @ addr".
    AValue := ClassName
  else
    AValue := 'Object @ ' +
              Format('%.*x', [FTargetPointerSize * 2, PtrVal]);
  Result := True;
end;

end.
