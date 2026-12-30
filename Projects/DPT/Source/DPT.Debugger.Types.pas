// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Debugger.Types;

// Shared base types for the debugger's variable-evaluation layer.
//
// This unit exists to break the otherwise-circular reference between
// DPT.Debugger (owns TDebugger) and DPT.Debugger.Evaluate (owns
// TVariableEvaluator): the evaluator is driven through IEvalProcessAccess,
// whose signatures need TLocalVar and TEvaluateFormatter, while TDebugger
// needs to name TVariableEvaluator. Hoisting the shared types + the seam
// interface here makes the dependency chain linear:
//   DPT.Debugger.Types  <-  DPT.Debugger.Evaluate  <-  DPT.Debugger

interface

uses
  Winapi.Windows,
  System.SysUtils,

  mormot.core.collections,

  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Td32.Reader;

type

  /// <summary>
  ///   Where a code address is, seen from the scope of an inline variable
  ///   -- the code range the TD32 information records for it, from the
  ///   declaration to the end of the statement list that contains it; for
  ///   the variable of a for loop to the end of the loop.
  ///   <c>lbsNoBlock</c>: no such range is known (a local of the routine's
  ///   var section, a parameter, or no TD32 record for the local).
  ///   <c>lbsBefore</c>: the declaration is not reached, the variable is
  ///   not in scope. <c>lbsInside</c>: in scope. <c>lbsAfter</c>: the
  ///   scope is over.
  /// </summary>
  TLocalBlockScope = (lbsNoBlock, lbsBefore, lbsInside, lbsAfter);

  /// <summary>
  ///   A named local variable resolved from the live stack frame plus the
  ///   .rsm symbols. <c>RawBytes</c> are 8 little-endian bytes read at
  ///   <c>BpOffset</c> from EBP/RBP; callers interpret them per the
  ///   source-level type. <c>TypeIdx</c> is the 2-byte RSM type id used by
  ///   the auto-detection path; <c>Kind</c> records whether the local was
  ///   reached as a BP-relative stack slot or a CPU register.
  /// </summary>
  TLocalVar = record
    BpOffset: Int32;
    Name    : String;
    RawBytes: TBytes;
    TypeIdx : UInt32;
    Kind    : TRsmLocalKind;
    /// What <c>TypeIdx</c> means in the routine's unit: for
    /// <c>tioImported</c> the name of the imported type is in
    /// <c>TypeName</c> (e.g. 'Integer', 'TPoint'), for <c>tioUnitOwn</c>
    /// it is a type the unit declares itself (<c>TypeName</c> is its
    /// name, empty for a type without one), and <c>tioUnknown</c> when
    /// the index could not be resolved.
    TypeOrigin: TRsmTypeIndexOrigin;
    TypeName  : String;
    /// The unit whose numbering <c>TypeIdx</c> is in (an index into the
    /// reader's SourceFiles); only meaningful while <c>TypeOrigin</c> is
    /// not <c>tioUnknown</c>.
    TypeSourceFileIdx: Integer;
    /// True for a variable an anonymous method captured (Format.md
    /// §4.22). It has no slot in the frame: it is the field at
    /// <c>FieldOffset</c> of the instance the expression
    /// <c>CapturedIn</c> stands for ('__frame', 'Self',
    /// 'Self.___Parent' ...), <c>RawBytes</c> are read from there and
    /// <c>BpOffset</c> is 0. Only TDebugger.GetLocalsAndCaptured sets it.
    Captured   : Boolean;
    CapturedIn : String;
    FieldOffset: UInt32;
    /// Where the paused code address is, seen from the block of an inline
    /// variable; known for a local the TD32 information has a record for.
    BlockScope : TLocalBlockScope;
    /// The .rsm marks the local as belonging to a block of the routine: an
    /// inline variable (TRsmLocal.BlockScoped).
    BlockScoped: Boolean;
    /// A parameter whose register or slot -- the one <c>BpOffset</c>
    /// names -- holds the address of the value: one declared by reference
    /// (TRsmLocal.ByReference), and a value or <c>const</c> parameter the
    /// caller passes the address of, where the routine works through it
    /// or has not made its copy yet (TParamPassing.PassedAsAddress).
    /// <c>RawBytes</c> are the bytes read at that address, none where
    /// nothing can be read at it.
    ByReference : Boolean;
    /// Where the value is in the memory of the target: the slot
    /// <c>RawBytes</c> were read from, or the address the reference of a
    /// parameter passed by reference names. nil for a value read from a
    /// register and for a variable without storage.
    ValueAddress: Pointer;
  end;

  /// <summary>
  ///   Uniform contract for the per-type evaluate-output formatters.
  ///   Each formatter consumes the bytes the dotted walk (or whole-
  ///   name lookup) already fetched, plus the resolved field address
  ///   (used by formatters that need more than 8 bytes -- ShortString
  ///   re-reads up to 256, Extended re-reads 10). Returns True with
  ///   <c>AValue</c> set to the printable representation; False with
  ///   <c>AValue</c> empty to surface "Failed to evaluate variable".
  /// </summary>
  TEvaluateFormatter = function(const ARawBytes: TBytes; AAddr: Pointer;
    AFieldKnownSize: Integer; out AValue: String): Boolean of object;

  /// <summary>
  ///   The live-process / symbol seam that <c>TVariableEvaluator</c> needs
  ///   from its host (<c>TDebugger</c>). It exposes exactly the primitives
  ///   the dotted-walk evaluator calls: raw target memory + pointer reads,
  ///   the VMT class-name read, local/global address resolution, the RTTI
  ///   property + reference-type recovery services, the formatter
  ///   registries, the per-call enum-type-id side channel, and the arch
  ///   flags. Implemented by TDebugger with no-op reference counting (it is
  ///   a plain TObject whose lifetime the owner controls).
  /// </summary>
  IEvalProcessAccess = interface
    ['{9F3A2C14-7B6E-4D58-AE21-3C9D0F5B8E42}']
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
    /// Target is a 32-bit (Win32) process.
    property TargetIs32Bit: Boolean read GetTargetIs32Bit;
    /// Pointer width of the target (4 or 8).
    property TargetPointerSize: Integer read GetTargetPointerSize;
    /// Handle of the thread that last hit a breakpoint (the paused frame).
    property LastThreadHit: THandle read GetLastThreadHit;
    /// Image base of the debuggee.
    property BaseAddress: UIntPtr read GetBaseAddress;
    /// Scratch slot holding a getter's string @Result after call injection.
    property CallResultSlot: UIntPtr read GetCallResultSlot;
    /// Per-call side channel: the RSM enum type id the auto-detect layer
    /// identified, read by the 'enum' formatter to resolve the constant name.
    property LastEnumTypeId: UInt32 read GetLastEnumTypeId write SetLastEnumTypeId;
    /// Goes with LastEnumTypeId: the unit in whose numbering that id is a
    /// type index (TRsmReader.ClassifyEnumTypeIndex); -1 while no enum
    /// type was identified.
    property LastEnumSourceFileIdx: Integer read GetLastEnumSourceFileIdx write SetLastEnumSourceFileIdx;
    /// The .rsm symbol reader (always present once debug info is loaded;
    /// drives locals/frames and is the dotted-walk's heuristic FALLBACK).
    property LocalsReader: TRsmReader read GetLocalsReader;
    /// The optional TD32/CodeView reader (nil when no <c>.tds</c>/embedded
    /// TD32 is present). When non-nil it carries the AUTHORITATIVE
    /// member->type graph the reduced <c>.rsm</c> cannot (Format.md §6.45),
    /// so the dotted-walk PREFERS it and only falls back to
    /// <see cref="LocalsReader"/> when this is nil or declines.
    property Td32Reader: TTd32Reader read GetTd32Reader;
    /// Lowercased-type-name -> output formatter.
    property Formatters: IKeyValue<String, TEvaluateFormatter> read GetFormatters;
    /// Compiler primitive type id -> formatter name.
    property PrimitiveTypeFormatters: IKeyValue<UInt16, String>
      read GetPrimitiveTypeFormatters;
    /// Read ASize raw bytes from the target at AAddress.
    function ReadProcessMemory(AAddress: Pointer; ASize: NativeUInt): TBytes;
    /// Read one pointer-sized value from the target at AAddress.
    function ReadTargetPointer(AAddress: Pointer): UIntPtr;
    /// Read the class name pointed at by <c>AVMTPtr - vmtClassName</c>.
    function ReadClassNameFromVMT(AVMTPtr: UIntPtr; out AClassName: String): Boolean;
    /// Read the name of the unit that declares the class of the VMT, from
    /// the type information <c>AVMTPtr - vmtTypeInfo</c> points to.
    function ReadClassUnitFromVMT(AVMTPtr: UIntPtr; out AUnitName: String): Boolean;
    /// Enumerate the named locals of the frame on AThreadHandle.
    function GetLocals(AThreadHandle: THandle): TArray<TLocalVar>;
    /// Resolve a named local's live address on AThreadHandle.
    function GetLocalAddress(AThreadHandle: THandle; const AName: String;
      out AAddress: Pointer): Boolean;
    /// Resolve the TD32 (CodeView) type-index the <c>.tds</c> records for a
    /// named local of the procedure at the current PC (e.g. the
    /// <c>PComputer</c> pointer type for <c>Computer: PComputer</c>). Drives
    /// the TD32 dotted-walk's first hop. False when no TD32 reader is loaded
    /// or the local/proc isn't found.
    function TryGetTd32FrameLocalTypeIdx(AThreadHandle: THandle;
      const AName: String; out ATypeIdx: UInt32): Boolean;
    /// Resolve a global symbol name to its live address.
    function GetAddressFromSymbol(const ASymbolName: string): Pointer;
    /// The unit of the routine the thread is paused in, as an index into
    /// the reader's SourceFiles; -1 when the routine or its unit is not
    /// known.
    function GetPausedSourceFileIdx(AThreadHandle: THandle): Integer;
    /// Which unit-level variable AName means in the routine the thread is
    /// paused in (TRsmReader.FindUnitVariable), and its live address (nil
    /// for a variable without one). AHint says what to do when the name is
    /// ambiguous or the variable has no address.
    function ResolveUnitVariable(AThreadHandle: THandle; const AName: String;
      out AVariable: TRsmUnitVariable; out AAddress: Pointer;
      out AHint: String): TRsmUnitVariableMatch;
    /// Resolve a published/extended-RTTI property on the live instance
    /// (field-backed, static getter, or virtual getter). §6.37 / §6.38.
    /// With <c>AFromClass</c> the properties count from the class of that
    /// name upwards; those of its descendants are passed over.
    function TryResolveRttiProperty(AObjPtr: UIntPtr; const APropName: String;
      out AIsField: Boolean; out AFieldOffset: UInt32; out AGetterAddr: UIntPtr;
      out AIsStringResult: Boolean; out APrimIdHint: UInt16; const AFromClass: String = ''): Boolean;
    /// Name the runtime type behind a live reference slot (object or
    /// interface reference). §6.36.
    function TryRecoverReferenceType(ASlotPtr: UIntPtr; out ADesc: String): Boolean;
    /// Run a property getter in the target on the paused thread (call
    /// injection) and return its ordinal/string @Result. §6.37.
    function CallTargetFunction(AGetterAddr, ASelf: UIntPtr;
      AStringResult: Boolean; out AOrdinal: UInt64): Boolean;
    /// True (with the record's type name) when the type index ATypeIdx of
    /// the unit ASourceFileIdx is a record; drives EvaluateVariable's
    /// record-terminal hint. AConfirmed: the unit's own tables say so.
    function TryGetRecordTerminalName(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      out ARecTypeName: String; out AClsIdx: Integer; out AConfirmed: Boolean): Boolean;
  end;

function CharCodeLiteral(ACode: Word; AAnsi: Boolean): String;
function FormatCharCode(ACode: Word; AAnsi: Boolean): String;
function Real48ToDouble(const ABytes: TBytes): Double;
function FormatSetElements(const ABytes: TBytes; AFirstOrdinal: Integer;
  const AElementName: TFunc<Integer, String>): String;

implementation

/// <summary>
///   A set as it is written in source, from the bytes of its value: every
///   bit that is set is an element, the lowest bit of the first byte the
///   one with the ordinal value <paramref name="AFirstOrdinal"/>, the
///   others in ascending order. <paramref name="AElementName"/> gives the
///   text of an element. Three or more elements in a row are written as
///   <c>first..last</c>, two as the two of them; no bit gives <c>[]</c>.
/// </summary>
function FormatSetElements(const ABytes: TBytes; AFirstOrdinal: Integer;
  const AElementName: TFunc<Integer, String>): String;
var
  BitCount: Integer;
  I       : Integer;
  Last    : Integer;

  function Has(ABit: Integer): Boolean;
  begin
    Result := (ABit < BitCount) and (((ABytes[ABit shr 3] shr (ABit and 7)) and 1) <> 0);
  end;

begin
  Result := '';
  BitCount := Length(ABytes) * 8;
  I := 0;
  while I < BitCount do
  begin
    if not Has(I) then
    begin
      Inc(I);
      Continue;
    end;
    Last := I;
    while Has(Last + 1) do
      Inc(Last);
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + AElementName(AFirstOrdinal + I);
    if Last - I >= 2 then
      Result := Result + '..' + AElementName(AFirstOrdinal + Last)
    else if Last > I then
      Result := Result + ', ' + AElementName(AFirstOrdinal + Last);
    I := Last + 1;
  end;
  Result := '[' + Result + ']';
end;

/// <summary>
///   The value of a Real48, the six-byte floating-point type of Turbo
///   Pascal, from its bytes: byte 0 is the exponent, biased by 129 -- 0
///   means the number is zero, whatever the other bytes hold --, the top
///   bit of byte 5 the sign, and the 39 bits between them the mantissa
///   behind an implied leading 1. Every Real48 is a Double exactly: the
///   exponent fits and the mantissa is shorter. 0 for fewer than six
///   bytes.
/// </summary>
function Real48ToDouble(const ABytes: TBytes): Double;
var
  Bits    : UInt64;
  Mantissa: UInt64;
begin
  Result := 0;
  if (Length(ABytes) < 6) or (ABytes[0] = 0) then Exit;
  Mantissa := UInt64(ABytes[1]) or (UInt64(ABytes[2]) shl 8) or (UInt64(ABytes[3]) shl 16) or
    (UInt64(ABytes[4]) shl 24) or (UInt64(ABytes[5] and $7F) shl 32);
  // 2^(e - 129) in a Double is the exponent field e - 129 + 1023; the 39
  // mantissa bits become the top of its 52.
  Bits := (UInt64(ABytes[5] shr 7) shl 63) or (UInt64(Integer(ABytes[0]) + 894) shl 52) or (Mantissa shl 13);
  Move(Bits, Result, 8);
end;

/// <summary>
///   A character as it is written in source: quoted when it prints
///   (<c>'A'</c>, an apostrophe doubled) and by its code otherwise
///   (<c>#9</c>). Control characters (below 32 and 127 to 159), the
///   surrogates and the two noncharacters at the end of the plane do not
///   print. Of an AnsiChar (<paramref name="AAnsi"/>) only the ASCII range
///   prints: what a code beyond 126 stands for depends on a code page the
///   value does not carry.
/// </summary>
function CharCodeLiteral(ACode: Word; AAnsi: Boolean): String;
var
  Prints: Boolean;
begin
  if AAnsi then
    Prints := (ACode >= 32) and (ACode <= 126)
  else
    Prints := ((ACode >= 32) and (ACode <= 126)) or
      ((ACode >= 160) and ((ACode < $D800) or (ACode > $DFFF)) and (ACode < $FFFE));
  if not Prints then
    Result := '#' + IntToStr(ACode)
  else if ACode = Ord('''') then
    Result := ''''''''''
  else
    Result := '''' + Char(ACode) + '''';
end;

/// <summary>
///   How evaluate shows a character: as it is written in source
///   (CharCodeLiteral), a character that prints followed by its code in
///   parentheses -- <c>'A' (#65)</c>, and <c>#9</c> for one that does not.
/// </summary>
function FormatCharCode(ACode: Word; AAnsi: Boolean): String;
begin
  Result := CharCodeLiteral(ACode, AAnsi);
  if not Result.StartsWith('#') then
    Result := Result + ' (#' + IntToStr(ACode) + ')';
end;

end.
