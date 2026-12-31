// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Debugger.Evaluate;


interface

uses
  Winapi.Windows,
  System.SysUtils,

  mormot.core.collections,

  DPT.Identifiers,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.TypeDefs,
  DPT.Td32.Reader,
  DPT.Debugger.Types;

type

  /// <summary>
  ///   How the getter of a property hands back its value: not in a way
  ///   the call injection reads, in the result register, or as a string
  ///   through the hidden result parameter.
  /// </summary>
  TGetterResult = (grUnsupported, grRegister, grString);

  TVariableEvaluator = class
  private
    FHost: IEvalProcessAccess;
    FNote: String;
    function GetReader: TRsmReader; inline;
    function GetTd32Reader: TTd32Reader; inline;
    function GetTargetIs32Bit: Boolean; inline;
    function GetTargetPointerSize: Integer; inline;
    function GetLastThreadHit: THandle; inline;
    function GetBaseAddress: UIntPtr; inline;
    function GetCallResultSlot: UIntPtr; inline;
    function GetFormatters: IKeyValue<String, TEvaluateFormatter>; inline;
    function GetPrimitiveTypeFormatters: IKeyValue<UInt16, String>; inline;
    function GetLastEnumTypeId: UInt32; inline;
    procedure SetLastEnumTypeId(AValue: UInt32); inline;
    function GetLastEnumSourceFileIdx: Integer; inline;
    procedure SetLastEnumSourceFileIdx(AValue: Integer); inline;
    function ReadProcessMemory(AAddress: Pointer; ASize: NativeUInt): TBytes; inline;
    function ReadTargetPointer(AAddress: Pointer): UIntPtr; inline;
    function ReadClassNameFromVMT(AVMTPtr: UIntPtr; out AClassName: String): Boolean; inline;
    function ReadClassUnitFromVMT(AVMTPtr: UIntPtr; out AUnitName: String): Boolean; inline;
    function GetLocals(AThreadHandle: THandle): TArray<TLocalVar>; inline;
    function GetLocalAddress(AThreadHandle: THandle; const AName: String;
      out AAddress: Pointer): Boolean; inline;
    function GetAddressFromSymbol(const ASymbolName: string): Pointer; inline;
    function TryResolveRttiProperty(AObjPtr: UIntPtr; const APropName: String;
      out AIsField: Boolean; out AFieldOffset: UInt32; out AGetterAddr: UIntPtr;
      out AIsStringResult: Boolean; out APrimIdHint: UInt16; const AFromClass: String = ''): Boolean; inline;
    function TryRecoverReferenceType(ASlotPtr: UIntPtr; out ADesc: String): Boolean; inline;
    function CallTargetFunction(AGetterAddr, ASelf: UIntPtr;
      AStringResult: Boolean; out AOrdinal: UInt64): Boolean; inline;
    function TryGetRecordTerminalName(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      out ARecTypeName: String; out AClsIdx: Integer; out AConfirmed: Boolean): Boolean; inline;
    // --- moved cluster: live-VMT helpers ------------------------------
    function ReadRuntimeClassName(APtrVal: UIntPtr; out AClassName: String): Boolean;
    function ClassIdxOfVMT(AVMT: UIntPtr; const AClassName: String): Integer;
    function TryReadParentVMT(AVMT: UIntPtr; out AParentVMT: UIntPtr;
      out AParentName: String): Boolean;
    function FindFieldViaVmtWalk(AObjPtr: UIntPtr; const AFieldName: String;
      out AMember: TRsmClassMember): Boolean;
    function FindPropertyViaVmtWalk(AObjPtr: UIntPtr; const APropName: String;
      out AProp: TRsmClassProperty; out AOwnerIdx: Integer): Boolean;
    function DeclaresMember(AClsIdx: Integer; const AName: String): Boolean;
    function GetterResultOf(const AProp: TRsmClassProperty; out ATypeName: String): TGetterResult;
    function TryReadDeclaredProperty(ASelf: UIntPtr; AIsObject: Boolean; const AProp: TRsmClassProperty;
      AOwnerIdx: Integer; out AMember: TRsmClassMember; out AAddress: Pointer; var AHint: String): Boolean;
    function UnsupportedGetterHint(const AProp: TRsmClassProperty; AOwnerIdx: Integer; const ATypeName: String): String;
    function RttiPropertyMember(ADeclared: Boolean; const AProp: TRsmClassProperty; APrimId: UInt16): TRsmClassMember;
    function TerminalMemberResolvesToClass(ATypeIdx: UInt32): Boolean;
    // --- moved cluster: auto-detect + hint helpers --------------------
    function BuildAutoDetectHint(const AName: String;
      const ARawBytes: TBytes; AAddr: Pointer): String;
    function BuildUnresolvedHint(const AName: String): String;
    function TryProbeClassPointer(const ARawBytes: TBytes;
      out AFormatted: String): Boolean;
    function AutoDetectFormatterName(AIsLocal: Boolean;
      AMatchedLocalTypeIdx: UInt32; AMatchedLocalOrigin: TRsmTypeIndexOrigin;
      AMatchedLocalSourceFileIdx: Integer;
      AUnitVarKnown: Boolean; const AUnitVar: TRsmUnitVariable;
      const AMember: TRsmClassMember): String;
    function FormatterForTypeDef(const ADef: TRsmTypeDef; out AWidth: Integer; out ASigned: Boolean): String;
    function TryFormatSet(ASourceFileIdx: Integer; ATypeIdx: UInt32; const ARawBytes: TBytes; AAddr: Pointer;
      out ASetSize: Integer; out AValue: String): Boolean;
    function FormatterForUnitType(ASourceFileIdx: Integer; ATypeIdx: UInt32; out AWidth: Integer;
      out ASigned: Boolean): String;
    function ClosureClassOf(ASourceFileIdx: Integer; ATypeIdx: UInt32): Integer;
    function FindCapturedObject(ABodyClsIdx: Integer; const ASelfName: String; out APrefix: String;
      out AObjectField: TRsmClassMember; out ALinkOffsets: TArray<UInt32>): Boolean;
    function HoldsClosureInstance(const ARawBytes: TBytes): Boolean;
    function IsClosureInstance(AAddress: UIntPtr): Boolean;
    function NamesSeveralLocals(const ALocals: TArray<TLocalVar>; const AName: String;
      out AHint: String): Boolean;
    function OutOfScopeNote(const ALocal: TLocalVar): String;
    function OwnFieldOf(AClsIdx: Integer; const AField: String; out AMember: TRsmClassMember): Boolean;
    function TryRewriteBodySelf(const ALocals: TArray<TLocalVar>;
      const AName: String; ALocalIdx: Integer; out ARewritten: String;
      out AHint: String): Boolean;
    function TryRewriteCapturedVariable(const ALocals: TArray<TLocalVar>;
      const AName: String; ALocalIdx: Integer; out ARewritten: String;
      out AHint: String): Boolean;
    function TryRewriteMemberOfSelf(const ALocals: TArray<TLocalVar>;
      const AName: String; out ARewritten: String): Boolean;
    // --- TD32-preferred dotted walk (§6.45 follow-up) -----------------
    /// Authoritative, convention-free dotted-walk over the TD32 reader's
    /// real member->type graph. Resolves the terminal field's live address
    /// (plus its TD32 type-index and inferred byte width) by following the
    /// type-indices of the TD32 data.
    /// Returns False -- so the caller falls back to the RSM heuristic walk
    /// -- whenever the TD32 reader is absent or cannot resolve a hop
    /// authoritatively. Never raises.
    function TryTd32DottedWalk(const ASegments: TArray<String>;
      const ALocals: TArray<TLocalVar>; out AFieldAddr: Pointer;
      out ATermTypeIdx: UInt32; out ATermSize: Integer; out ATermSigned: Boolean): Boolean;
    /// Auto-detect formatter name for a TD32 terminal type-index: a struct
    /// resolves to 'object' (class) / 'record', a scalar CodeView primitive
    /// to its formatter ('int'/'uint'/'int64'/'uint64'/'single'/'double'/
    /// 'extended'/'bool'),
    /// else '' (caller falls through to the explicit-type / hint paths).
    function Td32TerminalFormatterName(ATypeIdx: UInt32): String;
    /// True when a TD32 terminal type-index resolves to a class (so a nil
    /// value is a legitimate nil object reference, not inline record data).
    function Td32TerminalIsClass(ATypeIdx: UInt32): Boolean;
    property LocalsReader: TRsmReader read GetReader;
    property Td32Reader: TTd32Reader read GetTd32Reader;
    property TargetIs32Bit: Boolean read GetTargetIs32Bit;
    property TargetPointerSize: Integer read GetTargetPointerSize;
    property LastThreadHit: THandle read GetLastThreadHit;
    property BaseAddress: UIntPtr read GetBaseAddress;
    property CallResultSlot: UIntPtr read GetCallResultSlot;
    property Formatters: IKeyValue<String, TEvaluateFormatter> read GetFormatters;
    property PrimitiveTypeFormatters: IKeyValue<UInt16, String> read GetPrimitiveTypeFormatters;
    property LastEnumTypeId: UInt32 read GetLastEnumTypeId write SetLastEnumTypeId;
    property LastEnumSourceFileIdx: Integer read GetLastEnumSourceFileIdx write SetLastEnumSourceFileIdx;
  public
    constructor Create(const AHost: IEvalProcessAccess);
    /// The whole evaluate operation (formerly TDebugger.EvaluateVariable):
    /// resolve AName (local / global / dotted path), then format the value
    /// (or auto-detect the type when AType is empty). Returns False with a
    /// recovery hint in AHint on failure.
    function Evaluate(const AName: String; var AType: String;
      out AValue, AHint: String; AOnPhase: TProc<String> = nil): Boolean;
    function WithCapturedVariables(const ALocals: TArray<TLocalVar>): TArray<TLocalVar>;
    /// What a reader of the value of the last successful Evaluate has to
    /// know about it; empty when there is nothing.
    property LastNote: String read FNote;
  end;

implementation

const
  // The local in which a routine that creates an anonymous method holds
  // the instance of its class of captured variables.
  ClosureFrameLocal = '__frame';
  // The local a method has its object in, and the body of an anonymous
  // method the instance of its class of captured variables.
  SelfLocalName = 'Self';

constructor TVariableEvaluator.Create(const AHost: IEvalProcessAccess);
begin
  inherited Create;
  FHost := AHost;
end;

function TVariableEvaluator.GetReader: TRsmReader;
begin
  Result := FHost.LocalsReader;
end;

function TVariableEvaluator.GetTd32Reader: TTd32Reader;
begin
  Result := FHost.Td32Reader;
end;

function TVariableEvaluator.GetTargetIs32Bit: Boolean;
begin 
  Result := FHost.TargetIs32Bit; 
end;

function TVariableEvaluator.GetTargetPointerSize: Integer;
begin 
  Result := FHost.TargetPointerSize; 
end;

function TVariableEvaluator.GetLastThreadHit: THandle;
begin 
  Result := FHost.LastThreadHit; 
end;

function TVariableEvaluator.GetBaseAddress: UIntPtr;
begin 
  Result := FHost.BaseAddress; 
end;

function TVariableEvaluator.GetCallResultSlot: UIntPtr;
begin 
  Result := FHost.CallResultSlot; 
end;

function TVariableEvaluator.GetFormatters: IKeyValue<String, TEvaluateFormatter>;
begin 
  Result := FHost.Formatters; 
end;

function TVariableEvaluator.GetPrimitiveTypeFormatters: IKeyValue<UInt16, String>;
begin 
  Result := FHost.PrimitiveTypeFormatters; 
end;

function TVariableEvaluator.GetLastEnumTypeId: UInt32;
begin 
  Result := FHost.LastEnumTypeId; 
end;

procedure TVariableEvaluator.SetLastEnumTypeId(AValue: UInt32);
begin 
  FHost.LastEnumTypeId := AValue; 
end;

function TVariableEvaluator.GetLastEnumSourceFileIdx: Integer;
begin
  Result := FHost.LastEnumSourceFileIdx;
end;

procedure TVariableEvaluator.SetLastEnumSourceFileIdx(AValue: Integer);
begin
  FHost.LastEnumSourceFileIdx := AValue;
end;

function TVariableEvaluator.ReadProcessMemory(AAddress: Pointer; ASize: NativeUInt): TBytes;
begin 
  Result := FHost.ReadProcessMemory(AAddress, ASize); 
end;

function TVariableEvaluator.ReadTargetPointer(AAddress: Pointer): UIntPtr;
begin 
  Result := FHost.ReadTargetPointer(AAddress); 
end;

function TVariableEvaluator.ReadClassUnitFromVMT(AVMTPtr: UIntPtr; out AUnitName: String): Boolean;
begin
  Result := FHost.ReadClassUnitFromVMT(AVMTPtr, AUnitName);
end;

function TVariableEvaluator.ReadClassNameFromVMT(AVMTPtr: UIntPtr; out AClassName: String): Boolean;
begin 
  Result := FHost.ReadClassNameFromVMT(AVMTPtr, AClassName); 
end;

function TVariableEvaluator.GetLocals(AThreadHandle: THandle): TArray<TLocalVar>;
begin 
  Result := FHost.GetLocals(AThreadHandle); 
end;

function TVariableEvaluator.GetLocalAddress(AThreadHandle: THandle; const AName: String;
  out AAddress: Pointer): Boolean;
begin 
  Result := FHost.GetLocalAddress(AThreadHandle, AName, AAddress); 
end;

function TVariableEvaluator.GetAddressFromSymbol(const ASymbolName: string): Pointer;
begin 
  Result := FHost.GetAddressFromSymbol(ASymbolName); 
end;

function TVariableEvaluator.TryResolveRttiProperty(AObjPtr: UIntPtr; const APropName: String;
  out AIsField: Boolean; out AFieldOffset: UInt32; out AGetterAddr: UIntPtr;
  out AIsStringResult: Boolean; out APrimIdHint: UInt16; const AFromClass: String): Boolean;
begin
  Result := FHost.TryResolveRttiProperty(AObjPtr, APropName, AIsField, AFieldOffset,
    AGetterAddr, AIsStringResult, APrimIdHint, AFromClass);
end;

function TVariableEvaluator.TryRecoverReferenceType(ASlotPtr: UIntPtr; out ADesc: String): Boolean;
begin 
  Result := FHost.TryRecoverReferenceType(ASlotPtr, ADesc); 
end;

function TVariableEvaluator.CallTargetFunction(AGetterAddr, ASelf: UIntPtr;
  AStringResult: Boolean; out AOrdinal: UInt64): Boolean;
begin 
  Result := FHost.CallTargetFunction(AGetterAddr, ASelf, AStringResult, AOrdinal); 
end;

function TVariableEvaluator.TryGetRecordTerminalName(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  out ARecTypeName: String; out AClsIdx: Integer; out AConfirmed: Boolean): Boolean;
begin
  Result := FHost.TryGetRecordTerminalName(ASourceFileIdx, ATypeIdx, ARecTypeName, AClsIdx,
    AConfirmed);
end;

// VMT walk: given a pointer that's expected to point at a class
// instance, follow the VMT to read the runtime class name. Returns
// False on nil pointer or any unreadable indirection.
function TVariableEvaluator.ReadRuntimeClassName(APtrVal: UIntPtr; out AClassName: String): Boolean;
var
  VMTPtr: UIntPtr;
begin
  Result := False;
  AClassName := '';
  if APtrVal = 0 then Exit;
  VMTPtr := ReadTargetPointer(Pointer(APtrVal));
  if VMTPtr = 0 then Exit;
  Result := ReadClassNameFromVMT(VMTPtr, AClassName);
end;

/// <summary>
///   The struct of the running class with the VMT <paramref name="AVMT"/>
///   and the name <paramref name="AClassName"/>, as an index into the
///   classes of the symbol file; -1 when the file lists no such class.
///   Two units can declare a class of one name. The type information of
///   the running class names its unit, and the file lists a class by its
///   name and that unit. Where the unit cannot be read the first class of
///   the name is taken.
/// </summary>
function TVariableEvaluator.ClassIdxOfVMT(AVMT: UIntPtr; const AClassName: String): Integer;
var
  UnitName: String;
begin
  if ReadClassUnitFromVMT(AVMT, UnitName) then
    Result := LocalsReader.FindClassByName(AClassName, UnitName)
  else
    Result := LocalsReader.FindClassByName(AClassName);
end;

// Resolve one VMT's parent VMT + class name. Drives the same live-VMT
// ancestor chain for BOTH the field walk (FindFieldViaVmtWalk) and the
// property walk (FindPropertyViaVmtWalk).
//
// Try ReadTargetPointer at <VMTPtr - cand> for the candidate offset;
// a non-zero pointer whose own VMT-classname slot resolves to a valid
// class name is taken as vmtParent. Delphi's layout puts vmtParent
// 8 bytes (Win32) / 16 bytes (Win64) before vmtClassName, but
// CPP_ABI_ADJUST and version-specific RTL additions shift the exact
// offset, so we probe both the direct and the indirected form.
function TVariableEvaluator.TryReadParentVMT(AVMT: UIntPtr; out AParentVMT: UIntPtr;
  out AParentName: String): Boolean;
var
  Ofs, SelfPtrOfs: Integer;
  Cand, Indirect, CandSelfPtr: UIntPtr;
  Name: String;
begin
  Result := False;
  AParentVMT := 0;
  AParentName := '';
  // Delphi 12's vmtParent slot stores an indirection address, not
  // the parent VMT directly: VMT-48 (Win32) / VMT-120 (Win64)
  // holds the address of a slot whose contents are the actual
  // parent VMT pointer. The compiler emits this indirection so
  // cross-unit class references can be patched by the linker.
  // We confirm the resolved VMT by checking its self-anchor at
  // VMT-vmtSelfPtr (-88 / -200). The Win64 RTL is built with
  // CPP_ABI_SUPPORT, which moves every VMT slot in front of the methods
  // three pointers further away (System.pas, CPP_ABI_ADJUST): vmtParent
  // from -96 to -120, vmtSelfPtr from -176 to -200.
  if TargetIs32Bit then
  begin
    Ofs        := 48;
    SelfPtrOfs := 88;
  end
  else
  begin
    Ofs        := 120;
    SelfPtrOfs := 200;
  end;
  if NativeInt(AVMT) <= Ofs then Exit;
  Indirect := ReadTargetPointer(Pointer(NativeInt(AVMT) - Ofs));
  if Indirect = 0 then Exit;
  // First try: the slot value IS the parent VMT (older Delphi
  // versions without the indirection).
  if NativeInt(Indirect) > SelfPtrOfs then
  begin
    CandSelfPtr := ReadTargetPointer(
      Pointer(NativeInt(Indirect) - SelfPtrOfs));
    if CandSelfPtr = Indirect then
      Cand := Indirect
    else
      Cand := 0;
  end
  else
    Cand := 0;
  // Second try: dereference once more (Delphi 12+ external class
  // indirection).
  if Cand = 0 then
  begin
    Cand := ReadTargetPointer(Pointer(Indirect));
    if Cand = 0 then Exit;
    if NativeInt(Cand) <= SelfPtrOfs then Exit;
    CandSelfPtr := ReadTargetPointer(Pointer(NativeInt(Cand) - SelfPtrOfs));
    if CandSelfPtr <> Cand then Exit;
  end;
  if not ReadClassNameFromVMT(Cand, Name) then Exit;
  if Length(Name) = 0 then Exit;
  AParentVMT := Cand;
  AParentName := Name;
  Result := True;
end;

// Live ancestor walk: when FindClassMember can't find AFieldName in
// AStartClassName's RSM-derived chain, follow the runtime VMT's
// vmtParent slot up through each ancestor and try the lookup again
// on each parent's class (ClassIdxOfVMT). Authoritative because the chain is
// exactly what the Delphi runtime uses for class-name reporting --
// no offset heuristics, no forward stubs. Stops when the field is
// located, when the parent VMT is nil (TObject reached), or after a
// defensive depth cap.
function TVariableEvaluator.FindFieldViaVmtWalk(AObjPtr: UIntPtr; const AFieldName: String;
  out AMember: TRsmClassMember): Boolean;
const
  MaxDepth = 32;
var
  VMTPtr     : UIntPtr;
  ParentVMT  : UIntPtr;
  ParentName : String;
  Depth      : Integer;
begin
  Result := False;
  AMember := Default(TRsmClassMember);
  if AObjPtr = 0 then Exit;
  if not Assigned(LocalsReader) then Exit;
  VMTPtr := ReadTargetPointer(Pointer(AObjPtr));
  if VMTPtr = 0 then Exit;
  Depth := 0;
  while (VMTPtr <> 0) and (Depth < MaxDepth) do
  begin
    if not TryReadParentVMT(VMTPtr, ParentVMT, ParentName) then
      Exit; // TObject reached or unresolvable
    if LocalsReader.FindClassMember(ClassIdxOfVMT(ParentVMT, ParentName), AFieldName, AMember) then
      Exit(True);
    VMTPtr := ParentVMT;
    Inc(Depth);
  end;
end;

/// <summary>
///   The property <paramref name="APropName"/> of the object at
///   <paramref name="AObjPtr"/>, as the type definitions declare it
///   (TRsmClassInfo.Properties), and the struct that declares it. The
///   class of the object and its declared ancestors are asked first
///   (TRsmReader.FindClassProperty); the running object can be of a class
///   the file has no struct of, so each ancestor the virtual method
///   tables of the process name is asked the same way, as
///   FindFieldViaVmtWalk does for a field.
/// </summary>
function TVariableEvaluator.FindPropertyViaVmtWalk(AObjPtr: UIntPtr; const APropName: String;
  out AProp: TRsmClassProperty; out AOwnerIdx: Integer): Boolean;
const
  MaxDepth = 32;
var
  ClassName        : String;
  VMTPtr, ParentVMT: UIntPtr;
  Depth            : Integer;
begin
  Result := False;
  AProp := Default(TRsmClassProperty);
  AOwnerIdx := -1;
  if not Assigned(LocalsReader) then Exit;
  if AObjPtr = 0 then Exit;
  VMTPtr := ReadTargetPointer(Pointer(AObjPtr));
  if (VMTPtr = 0) or not ReadClassNameFromVMT(VMTPtr, ClassName) then Exit;
  Depth := 0;
  while (VMTPtr <> 0) and (Depth < MaxDepth) do
  begin
    if LocalsReader.FindClassProperty(ClassIdxOfVMT(VMTPtr, ClassName), APropName, AProp, AOwnerIdx) then
      Exit(True);
    if not TryReadParentVMT(VMTPtr, ParentVMT, ClassName) then
      Exit; // TObject reached or unresolvable
    VMTPtr := ParentVMT;
    Inc(Depth);
  end;
end;

/// <summary>
///   Whether the struct <paramref name="AClsIdx"/> or one of its ancestors
///   declares a field or a property named <paramref name="AName"/>: what
///   can follow a variable of that type in a dotted name.
/// </summary>
function TVariableEvaluator.DeclaresMember(AClsIdx: Integer; const AName: String): Boolean;
var
  Member  : TRsmClassMember;
  OwnerIdx: Integer;
  Prop    : TRsmClassProperty;
begin
  Result := LocalsReader.FindClassMember(AClsIdx, AName, Member) or
    LocalsReader.FindClassProperty(AClsIdx, AName, Prop, OwnerIdx);
end;

/// <summary>
///   How a getter of the property hands back its value, by the declared
///   type of the property; <paramref name="ATypeName"/> is the name of
///   that type. The call injection (CallTargetFunction) reads the result
///   register and, for a string, the slot a hidden result parameter
///   points to. That covers an ordinal value no wider than the register
///   -- an integer, a Boolean, a character, an element of an enumeration
///   --, a pointer, an object, a class reference and a UnicodeString.
///   Every other type comes back another way (a floating-point value, a
///   64-bit integer of a 32-bit program, a record, an interface, another
///   kind of string) and is <c>grUnsupported</c>, as is a type that
///   cannot be named or followed to its definition.
/// </summary>
function TVariableEvaluator.GetterResultOf(const AProp: TRsmClassProperty; out ATypeName: String): TGetterResult;
var
  Def      : TRsmTypeDef;
  DefUnit  : Integer;
  Formatter: String;
  Signed   : Boolean;
  Width    : Integer;
begin
  Result := grUnsupported;
  LocalsReader.ResolveUnitTypeIndex(AProp.SourceFileIdx, AProp.UnitTypeIdx, ATypeName);
  Formatter := FormatterForUnitType(AProp.SourceFileIdx, AProp.UnitTypeIdx, Width, Signed);
  if (Formatter = 'int') or (Formatter = 'uint') or (Formatter = 'bool') or (Formatter = 'char') or
     (Formatter = 'ansichar') then
    Exit(grRegister);
  if (Formatter = 'int64') or (Formatter = 'uint64') then
  begin
    if not TargetIs32Bit then
      Result := grRegister;
    Exit;
  end;
  if Formatter = 'string' then
    Exit(grString);
  if Formatter <> '' then Exit;
  if not LocalsReader.TryGetTypeDef(AProp.SourceFileIdx, AProp.UnitTypeIdx, DefUnit, Def) then Exit;
  case Def.Tag of
    TRsmTypeDefTag.BOOLEAN_RANGE, TRsmTypeDefTag.CHAR_RANGE, TRsmTypeDefTag.WIDECHAR_RANGE,
    TRsmTypeDefTag.INTEGER_RANGE, TRsmTypeDefTag.ENUMERATION, TRsmTypeDefTag.POINTER,
    TRsmTypeDefTag.CLASS_TYPE, TRsmTypeDefTag.METACLASS:
      Result := grRegister;
    TRsmTypeDefTag.INT64_RANGE:
      if not TargetIs32Bit then
        Result := grRegister;
    TRsmTypeDefTag.UNICODE_STRING:
      Result := grString;
  end;
end;

/// <summary>
///   Reads the property <paramref name="AProp"/> of the object or record
///   at <paramref name="ASelf"/>; <paramref name="AOwnerIdx"/> is the
///   struct that declares it. <paramref name="AAddress"/> is where the
///   value stands, <paramref name="AMember"/> the value as a member with
///   the declared type of the property (TRsmReader.PropertyAsMember).
///   <list type="bullet">
///     <item>A property that reads a field stands in the object, at the
///       offset its definition gives.</item>
///     <item>A property that reads a method is read by calling the method
///       on the paused thread; the value then stands in the scratch slot
///       of the call. A method called directly is found by its name, the
///       type that declares it and the unit of that type
///       (TRsmReader.FindMethodProc); a virtual method is taken from the
///       virtual method table of the object, at the slot the definition
///       gives, so the method of the object's own class runs.</item>
///   </list>
///   False, with the reason in <paramref name="AHint"/>, for a property
///   that cannot be read that way: one with parameters, a class property,
///   one without a read part, one whose getter takes an index or returns
///   a type the call does not read back (GetterResultOf), and one whose
///   getter was not found or did not return.
/// </summary>
function TVariableEvaluator.TryReadDeclaredProperty(ASelf: UIntPtr; AIsObject: Boolean;
  const AProp: TRsmClassProperty; AOwnerIdx: Integer; out AMember: TRsmClassMember; out AAddress: Pointer;
  var AHint: String): Boolean;
var
  Getter    : String;
  GetterAddr: UIntPtr;
  Ordinal   : UInt64;
  OwnerName : String;
  ProcIdx   : Integer;
  ResultKind: TGetterResult;
  TypeName  : String;
  VMT       : UIntPtr;
begin
  Result := False;
  AAddress := nil;
  AMember := LocalsReader.PropertyAsMember(AProp);
  OwnerName := LocalsReader.Classes[AOwnerIdx].Name;
  if AProp.IsArray then
  begin
    AHint := Format('Property "%s" of %s has parameters; a property with parameters cannot be evaluated.',
      [AProp.Name, OwnerName]);
    Exit;
  end;
  if AProp.IsClassProperty then
  begin
    AHint := Format('"%s" of %s is a class property; a class property cannot be evaluated.',
      [AProp.Name, OwnerName]);
    Exit;
  end;
  case AProp.Read of
    prField:
    begin
      AAddress := Pointer(ASelf + AProp.FieldOffset);
      Exit(True);
    end;
    prNone:
    begin
      AHint := Format('Property "%s" of %s has no read part; it can only be written.', [AProp.Name, OwnerName]);
      Exit;
    end;
    prClassVar, prUnresolved:
    begin
      AHint := Format('What property "%s" of %s reads could not be found in the debug information.',
        [AProp.Name, OwnerName]);
      Exit;
    end;
  end;
  Getter := AProp.GetterName;
  if Getter = '' then
    Getter := '<unknown>';
  if AProp.HasIndex then
  begin
    AHint := Format('Property "%s" of %s passes the index %d to its getter %s; ' +
      'a getter with a parameter is not called.', [AProp.Name, OwnerName, AProp.Index, Getter]);
    Exit;
  end;
  ResultKind := GetterResultOf(AProp, TypeName);
  if ResultKind = grUnsupported then
  begin
    AHint := UnsupportedGetterHint(AProp, AOwnerIdx, TypeName);
    Exit;
  end;
  GetterAddr := 0;
  if AProp.Read = prVirtualMethod then
  begin
    if AIsObject then
    begin
      // The slot counts from the start of the table; a method of TObject
      // (ToString) stands before it and has a negative one.
      VMT := ReadTargetPointer(Pointer(ASelf));
      if VMT <> 0 then
        GetterAddr := ReadTargetPointer(
          Pointer(UIntPtr(Int64(VMT) + Int64(AProp.GetterSlot) * TargetPointerSize)));
    end;
  end
  else
  begin
    ProcIdx := LocalsReader.FindMethodProc(AProp.GetterClass, AProp.GetterUnit, AProp.GetterName);
    if (ProcIdx >= 0) and (LocalsReader.Procs[ProcIdx].SegmentOffset <> 0) then
      GetterAddr := BaseAddress + $1000 + LocalsReader.Procs[ProcIdx].SegmentOffset;
  end;
  if (GetterAddr = 0) or not CallTargetFunction(GetterAddr, ASelf, ResultKind = grString, Ordinal) then
  begin
    AHint := Format('Property "%s" of %s is read through the getter %s: its value is computed when the ' +
      'getter runs. DPT calls the getter on the paused thread, but that could not be completed here ' +
      '(the address of the getter was not found, or the call did not return).',
      [AProp.Name, OwnerName, Getter]);
    Exit;
  end;
  AAddress := Pointer(CallResultSlot);
  Result := True;
end;

/// <summary>
///   Why the property <paramref name="AProp"/> of the struct
///   <paramref name="AOwnerIdx"/> is not read: its getter returns a value
///   of the type <paramref name="ATypeName"/>, which the call does not
///   read back (GetterResultOf).
/// </summary>
function TVariableEvaluator.UnsupportedGetterHint(const AProp: TRsmClassProperty; AOwnerIdx: Integer;
  const ATypeName: String): String;
var
  Getter  : String;
  TypeName: String;
begin
  Getter := AProp.GetterName;
  if Getter = '' then
    Getter := '<unknown>';
  TypeName := ATypeName;
  if TypeName = '' then
    TypeName := 'a type that could not be determined';
  Result := Format('Property "%s" of %s is read through the getter %s, which returns %s. DPT calls a getter ' +
    'only when it returns an ordinal value, a pointer, an object or a string.',
    [AProp.Name, LocalsReader.Classes[AOwnerIdx].Name, Getter, TypeName]);
end;

/// <summary>
///   The member a property stands for that the run-time type information
///   of an object resolved. That information says where the value is and
///   whether it is a string, no more. When the type definitions declare
///   the property (<paramref name="ADeclared"/>, with
///   <paramref name="AProp"/>), the member has its declared type
///   (TRsmReader.PropertyAsMember) and the value is read by that: a
///   Cardinal unsigned, a Boolean as one, a Byte in its one byte.
///   Otherwise it has nothing but <paramref name="APrimId"/>, the
///   primitive type id the run-time type information stands for.
/// </summary>
function TVariableEvaluator.RttiPropertyMember(ADeclared: Boolean; const AProp: TRsmClassProperty;
  APrimId: UInt16): TRsmClassMember;
begin
  if ADeclared then
    Exit(LocalsReader.PropertyAsMember(AProp));
  Result := Default(TRsmClassMember);
  Result.PrimitiveTypeId := APrimId;
end;

// True when ATypeIdx (a Member's file-offset-based TypeIdx) resolves
// to a class-kind struct in FClasses. Used by the Pfad-2 nil-refusal
// discrimination to keep the "possible nil class pointer" hint for
// genuine class-typed terminal members. (In practice auto-detect's
// ClassLookup would already have formatted such a member as 'object'
// before we reach the discrimination site, so this is a defensive
// restatement of rule (a) rather than the load-bearing check -- the
// load-bearing check is the record-hop branch flag.)
function TVariableEvaluator.TerminalMemberResolvesToClass(ATypeIdx: UInt32): Boolean;
var
  ClsIdx: Integer;
begin
  Result := False;
  if (ATypeIdx = 0) or (not Assigned(LocalsReader)) then Exit;
  ClsIdx := LocalsReader.FindStructByTypeIdx(ATypeIdx);
  Result := (ClsIdx >= 0) and
            (LocalsReader.Classes[ClsIdx].Kind = skClass);
end;

// === TD32-preferred dotted walk (§6.45 follow-up) ====================
//
// When a .tds / embedded TD32 is present (Td32Reader <> nil), this walk
// resolves a dotted chain through the AUTHORITATIVE TD32 member->type graph
// -- a real 16-bit type-index on every member -- instead of the .rsm's
// heuristic name conventions (§6.36/§6.41/§6.43/§6.44). It is therefore
// project-independent: it never guesses a record from a T<X> name.
//
// SCOPE -- PURE INLINE-RECORD chains only. TD32 owns navigation that is
// nothing but record offsets: a record or pointer-to-record ROOT
// (e.g. Computer: PComputer = ^TComputer), then record-typed hops (inline
// sub-records, or pointer-to-record fields like FAd: PAd). That is the
// nested-record navigation the .rsm reader types from the type number of
// the field records (Format.md §4.9) only where it finds the struct, and
// where there is no VMT, spill home or inheritance to reason about. The instant a
// hop would touch a CLASS instance (a class root such as Self / a
// register-passed object param, or a class-typed field), the walk DECLINES
// (Exit False) so the mature RSM walk handles it -- that path already owns
// the §6.30/§6.35/§6.40 register/spill-home/VMT machinery this short,
// authoritative path deliberately does not duplicate. Frame/local ADDRESS
// resolution likewise stays RSM-driven (GetLocalAddress); only the
// member->type navigation is TD32's. Also declines for an unknown member, a
// global first segment (no .tds BPREL record), or a nil pointer mid-chain.
function TVariableEvaluator.TryTd32DottedWalk(const ASegments: TArray<String>;
  const ALocals: TArray<TLocalVar>; out AFieldAddr: Pointer;
  out ATermTypeIdx: UInt32; out ATermSize: Integer; out ATermSigned: Boolean): Boolean;

  // Byte width of an integer or boolean CodeView primitive and whether it
  // is signed; 0 for every other type index.
  function PrimitiveWidth(ATypeIdx: UInt32; out ASigned: Boolean): Integer;
  begin
    ASigned := False;
    case ATypeIdx of
      $0010, $0068: begin Result := 1; ASigned := True; end;
      $0011, $0072: begin Result := 2; ASigned := True; end;
      $0012, $0074: begin Result := 4; ASigned := True; end;
      $0013, $0076: begin Result := 8; ASigned := True; end;
      $0020, $0069, $0030: Result := 1;
      $0021, $0073, $0031: Result := 2;
      $0022, $0075, $0032: Result := 4;
      $0023, $0077: Result := 8;
    else
      Result := 0;
    end;
  end;

  // Byte width of member AMi within struct AStructIdx. The type of an
  // integer or boolean member says it. For every other member it is
  // inferred from the gap to the next member's offset (0 when last ->
  // caller uses the requested type's width); that gap includes alignment
  // padding, which is why it must not decide the width of a Byte in front
  // of an Int64.
  function MemberSize(AStructIdx, AMi: Integer; out ASigned: Boolean): Integer;
  var
    Members: IList<TTd32ClassMember>;
  begin
    Members := Td32Reader.Classes[AStructIdx].Members;
    Result := PrimitiveWidth(Members[AMi].TypeIdx, ASigned);
    if Result > 0 then Exit;
    if AMi + 1 < Members.Count then
      Result := Integer(Members[AMi + 1].Offset) - Integer(Members[AMi].Offset);
    if Result < 0 then Result := 0;
  end;

  // True iff ATypeIdx is a known TD32 struct AND that struct is a RECORD
  // (not a class). This is the pure-record policy gate: a class struct
  // (AIdx >= 0 but Kind = tkClass) returns False so the walk declines.
  function IsRecordStruct(ATypeIdx: UInt32; out AIdx: Integer): Boolean;
  begin
    AIdx := Td32Reader.FindStructByTypeIdx(ATypeIdx);
    Result := (AIdx >= 0) and (Td32Reader.Classes[AIdx].Kind = tkRecord);
  end;

var
  Td32      : TTd32Reader;
  Seg0      : String;
  Li, Si, Mi: Integer;
  HasRegInst: Boolean;
  RegInst   : UIntPtr;
  SlotAddr  : Pointer;
  Seg0Type  : UInt32;
  CurIdx    : Integer;
  CurAddr   : UIntPtr;
  Tgt       : UInt32;
  PtrVal    : UIntPtr;
  M         : TTd32ClassMember;
  FoundMi   : Integer;
  FieldAddr : UIntPtr;
  NextIdx   : Integer;
begin
  Result := False;
  AFieldAddr := nil;
  ATermTypeIdx := 0;
  ATermSize := 0;
  ATermSigned := False;
  Td32 := Td32Reader;
  if (Td32 = nil) or (Length(ASegments) < 2) then Exit;
  Seg0 := ASegments[0];

  // --- First segment: establish a RECORD base (CurAddr, CurIdx). ---
  HasRegInst := False;
  RegInst    := 0;
  SlotAddr   := nil;
  for Li := 0 to High(ALocals) do
    if SameIdentifier(ALocals[Li].Name, Seg0) then
    begin
      if ALocals[Li].ByReference then
      begin
        // Passed by reference: TD32 types such a parameter as a pointer
        // to its declared type, and the pointer is the reference.
        RegInst := UIntPtr(ALocals[Li].ValueAddress);
        HasRegInst := True;
      end
      else if (ALocals[Li].Kind = lkRegister) and
         (Length(ALocals[Li].RawBytes) >= TargetPointerSize) then
      begin
        Move(ALocals[Li].RawBytes[0], RegInst, TargetPointerSize);
        HasRegInst := True;
      end;
      Break;
    end;

  // The first segment's authoritative declared type comes from the .tds
  // BPREL record. A global has no such record here -> decline -> RSM.
  if not FHost.TryGetTd32FrameLocalTypeIdx(LastThreadHit, Seg0, Seg0Type) then
    Exit;
  if Seg0Type = 0 then Exit;
  if not HasRegInst then
    if not GetLocalAddress(LastThreadHit, Seg0, SlotAddr) then
      Exit;

  if IsRecordStruct(Seg0Type, CurIdx) then
  begin
    // inline record local: the slot address IS the record base.
    if HasRegInst then Exit;  // register-resident inline record: not addressable
    CurAddr := UIntPtr(SlotAddr);
  end
  else if Td32.TryGetPointerTarget(Seg0Type, Tgt) and IsRecordStruct(Tgt, CurIdx) then
  begin
    // pointer-to-record local (e.g. Computer: PComputer): deref the slot
    // (or the register value) to the pointed-at record's base.
    if HasRegInst then PtrVal := RegInst
    else PtrVal := ReadTargetPointer(SlotAddr);
    if PtrVal = 0 then Exit;   // nil pointer first segment
    CurAddr := PtrVal;
  end
  else
    // class root, pointer-to-class root, or unknown type -> RSM owns it.
    Exit;
  if CurAddr = 0 then Exit;

  // --- Walk the remaining segments (records only). ---
  for Si := 1 to High(ASegments) do
  begin
    // resolve the member by name in the current record
    FoundMi := -1;
    for Mi := 0 to Td32.Classes[CurIdx].Members.Count - 1 do
      if SameIdentifier(Td32.Classes[CurIdx].Members[Mi].Name, ASegments[Si]) then
      begin
        FoundMi := Mi;
        Break;
      end;
    if FoundMi < 0 then Exit;
    M := Td32.Classes[CurIdx].Members[FoundMi];
    // record members carry absolute offsets (no VMT slot to skip).
    FieldAddr := CurAddr + M.Offset;

    if Si = High(ASegments) then
    begin
      // terminal: hand back the field address + type for formatting
      AFieldAddr   := Pointer(FieldAddr);
      ATermTypeIdx := M.TypeIdx;
      ATermSize    := MemberSize(CurIdx, FoundMi, ATermSigned);
      Exit(True);
    end;

    // non-terminal: advance into the member's type, RECORDS ONLY.
    if IsRecordStruct(M.TypeIdx, NextIdx) then
    begin
      // inline record field: its address IS the nested record's base.
      CurAddr := FieldAddr;
      CurIdx  := NextIdx;
    end
    else if Td32.TryGetPointerTarget(M.TypeIdx, Tgt) and IsRecordStruct(Tgt, NextIdx) then
    begin
      // pointer-to-record field (e.g. FAd: PAd): deref to the target record.
      PtrVal := ReadTargetPointer(Pointer(FieldAddr));
      if PtrVal = 0 then Exit;
      CurAddr := PtrVal;
      CurIdx  := NextIdx;
    end
    else
      // a class-typed (or unknown) intermediate field -> RSM owns it.
      Exit;
  end;
end;

function TVariableEvaluator.Td32TerminalFormatterName(ATypeIdx: UInt32): String;
// Maps a TD32 terminal type-index to an auto-detect formatter name.
// Structured types resolve to 'object' (class) / 'record'; scalar CodeView
// primitives map to their formatter. Both the signed and unsigned variant
// of each width map to the same formatter (Delphi's Integer/Cardinal,
// Int64/UInt64 share one), and both the CV "basic" ($12/$13/$22/$23) and
// "extended-int" ($74..$77) encodings are covered so the result holds
// regardless of which the toolchain emits. A Char / WideChar is the CV
// wide character ($71), an AnsiChar the "Pascal char" ($61). String/array
// terminals (e.g. a ShortString[40]) fall through to '' on purpose -- the
// caller resolves those via an explicit type= like the §6.43/§6.44 residual.
var
  Idx: Integer;
begin
  Result := '';
  if (ATypeIdx = 0) or (Td32Reader = nil) then Exit;
  Idx := Td32Reader.FindStructByTypeIdx(ATypeIdx);
  if Idx >= 0 then
  begin
    if Td32Reader.Classes[Idx].Kind = tkClass then
      Result := 'object'
    // TGUID is a record but has a dedicated 16-byte formatter; name it so a
    // whole-name `evaluate G` (G: TGUID) auto-types to 'guid' rather than the
    // generic 'record' hint (§6.47 follow-up).
    else if SameText(Td32Reader.Classes[Idx].Name, 'TGUID') then
      Result := 'guid'
    else
      Result := 'record';
    Exit;
  end;
  // CodeView primitive type-indices (< $1000).
  case ATypeIdx of
    $0010, $0011, $0012, $0068, $0072, $0074,   // signed 8/16/32-bit ints
    $0020, $0021, $0069, $0073:                 // unsigned 8/16-bit ints
      Result := 'int';
    // An unsigned integer of four or eight bytes has values a signed one
    // of that width cannot show; a narrower one reads the same either way.
    $0022, $0075:
      Result := 'uint';
    $0013, $0076:
      Result := 'int64';
    $0023, $0077:
      Result := 'uint64';
    $0040: Result := 'single';
    $0041: Result := 'double';
    $0042: Result := 'extended';
    $0044: Result := 'real48';
    $0030: Result := 'bool';
    $0061: Result := 'ansichar';
    $0071: Result := 'char';
  end;
end;

function TVariableEvaluator.Td32TerminalIsClass(ATypeIdx: UInt32): Boolean;
var
  Idx: Integer;
begin
  Result := False;
  if (ATypeIdx = 0) or (Td32Reader = nil) then Exit;
  Idx := Td32Reader.FindStructByTypeIdx(ATypeIdx);
  Result := (Idx >= 0) and (Td32Reader.Classes[Idx].Kind = tkClass);
end;

function TVariableEvaluator.Evaluate(const AName: String; var AType: String;
  out AValue, AHint: String;
  AOnPhase: TProc<String>): Boolean;

  procedure Phase(const APhase: String);
  begin
    if Assigned(AOnPhase) then
      AOnPhase(APhase);
  end;

var
  Segments       : TArray<String>;
  Locals         : TArray<TLocalVar>;
  Addr           : Pointer;
  FieldAddr      : Pointer;
  I              : Integer;
  IsLocal        : Boolean;
  /// RSM 2-byte type id of the matched whole-name local. Used by
  /// the auto-detection path so <c>evaluate LocalA</c> can pick a
  /// formatter without an explicit <c>type</c>. Stays 0 for
  /// non-local lookups (globals / dotted).
  MatchedLocalTypeIdx: UInt32;
  /// What that type index means in the routine's unit
  /// (TLocalVar.TypeOrigin), and the unit it counts in.
  MatchedLocalTypeOrigin: TRsmTypeIndexOrigin;
  MatchedLocalSourceFileIdx: Integer;
  /// The unit-level variable the WHOLE name stands for, as the unit of
  /// the paused routine binds it (IEvalProcessAccess.ResolveUnitVariable):
  /// its type index counts in the numbering of UnitVar.SourceFileIdx.
  /// UnitVarKnown stays False for a local, a dotted field chain and a
  /// name only the .map knows.
  UnitVar        : TRsmUnitVariable;
  UnitVarKnown   : Boolean;
  UnitVarHint    : String;
  RawBytes       : TBytes;
  ObjPtr         : UIntPtr;
  ClsName        : String;
  Member         : TRsmClassMember;
  Formatter      : TEvaluateFormatter;
  /// Byte width of the final resolved record/class field, propagated
  /// from the dotted-walk into the int / int64 interpretation so a
  /// 1-byte Boolean or 2-byte Word doesn't get reported as a 4-byte
  /// integer that visibly carries the next field's bytes in the high
  /// part. Stays 0 for non-dotted lookups (direct global / local
  /// access) and for variant-record overlay siblings whose size can't
  /// be derived from the offset chain alone -- both cases fall back
  /// to the user-requested type's width.
  FieldKnownSize : Integer;
  /// True when the dotted walk's TERMINAL segment was resolved through
  /// the record-hop branch -- i.e. the final member is inline data
  /// sitting within a record, never a class-instance pointer slot.
  /// Drives the Pfad-2 nil-refusal discrimination (§6.20 R6-R9): a
  /// zero-valued record-field member that carries no RSM type metadata
  /// (TFW's strict-private TAd.Land -> TLandTyp is structurally
  /// undecodable per §6.20's five refuted rounds) is surfaced as a
  /// plain int instead of being mislabelled a possible nil class
  /// pointer. Stays False for non-dotted lookups and for terminal
  /// segments reached via a class-hop (where nil genuinely could be a
  /// nil object reference).
  DottedTerminalIsRecordField: Boolean;
  DottedExpr                 : String;
begin
  Result := False;
  AValue := '';
  AHint  := '';
  FNote  := '';
  FieldKnownSize := 0;
  DottedTerminalIsRecordField := False;
  DottedExpr := AName;
  LastEnumTypeId := 0;
  LastEnumSourceFileIdx := -1;
  Phase('begin');

  if LastThreadHit = 0 then Exit;

  Addr := nil;
  IsLocal := False;
  RawBytes := nil;
  MatchedLocalTypeIdx := 0;
  MatchedLocalTypeOrigin := tioUnknown;
  MatchedLocalSourceFileIdx := -1;
  UnitVar := Default(TRsmUnitVariable);
  UnitVarKnown := False;
  // Stack-allocated record fields aren't zero-initialised in Delphi
  // (especially on Win64) -- a leftover PrimitiveTypeId / TypeIdx
  // from a prior call would trip the auto-detection's Path 1 / 2
  // and route a whole-name local or global through the wrong
  // formatter. Always start from a clean slate so Path 3 / 4 see
  // the real (empty) Member context.
  Member := Default(TRsmClassMember);

  // Resolve the variable. Two paths apply, tried in order:
  // 1. Treat the WHOLE name as a single identifier (matches a local, or
  //    a global with optional Unit.VarName qualification). This keeps
  //    the existing read_global_variable / single-local behavior intact.
  // 2. If that fails AND the name contains a dot, treat it as a dotted
  //    field chain: first segment is a local or global object reference,
  //    subsequent segments are field names looked up via RSM class info.
  Locals := GetLocals(LastThreadHit);
  Phase('after GetLocals');
  // A variable an anonymous method captured is read from the instance that
  // holds it -- also a captured parameter, whose own slot the routine no
  // longer writes.
  var LeadingName: String := AName;
  if AName.IndexOf('.') > 0 then
    LeadingName := AName.Substring(0, AName.IndexOf('.'));
  var LeadingLocalIdx: Integer := -1;
  for I := 0 to High(Locals) do
    if SameIdentifier(Locals[I].Name, LeadingName) then
    begin
      LeadingLocalIdx := I;
      Break;
    end;
  // More than one local of the name is left: inline variables of
  // different blocks, and nothing says which of them the paused line
  // belongs to. Reading the first would be a guess.
  if NamesSeveralLocals(Locals, LeadingName, AHint) then Exit;
  // A parameter passed by reference whose reference leads nowhere has no
  // value, and nothing can be read behind it.
  if (LeadingLocalIdx >= 0) and Locals[LeadingLocalIdx].ByReference and
     (Length(Locals[LeadingLocalIdx].RawBytes) = 0) then
  begin
    if Locals[LeadingLocalIdx].ValueAddress = nil then
      AHint := Format('%s is passed by reference, and its reference is nil.', [LeadingName])
    else
      AHint := Format('%s is passed by reference, and its reference points at %s, where nothing can be read.',
        [LeadingName, IntToHex(NativeUInt(Locals[LeadingLocalIdx].ValueAddress), TargetPointerSize * 2)]);
    Exit;
  end;
  var CapturedHint: String;
  // Self in the body of an anonymous method is the object the source
  // means, which is a captured variable itself.
  var IsCaptured: Boolean := TryRewriteBodySelf(Locals, AName, LeadingLocalIdx, DottedExpr, CapturedHint);
  if (not IsCaptured) and (CapturedHint = '') then
    IsCaptured := TryRewriteCapturedVariable(Locals, AName, LeadingLocalIdx, DottedExpr, CapturedHint);
  if CapturedHint <> '' then
  begin
    // The name stands for more than one variable -- captured ones, or a
    // captured one and a local -- and reading any of them would be a
    // guess; or it asks the instance of a body for a member of an object
    // the body did not capture.
    AHint := CapturedHint;
    Exit;
  end;
  // A name that is no local and no captured variable is a member of the
  // object of the paused method where its class has one of that name: the
  // source lets a member be written without Self, and looks there before
  // it looks for a variable of a unit.
  var MemberName: String;
  if (not IsCaptured) and (LeadingLocalIdx < 0) and TryRewriteMemberOfSelf(Locals, AName, MemberName) then
  begin
    Result := Evaluate(MemberName, AType, AValue, AHint, AOnPhase);
    Exit;
  end;
  if not IsCaptured then
    DottedExpr := AName;
  // The only inline variable of its name is read on every line of the
  // routine; outside its scope the reader has to know what the value is.
  if (not IsCaptured) and (LeadingLocalIdx >= 0) then
    FNote := OutOfScopeNote(Locals[LeadingLocalIdx]);
  for I := 0 to High(Locals) do
  begin
    if IsCaptured then Break;
    if SameIdentifier(Locals[I].Name, AName) then
    begin
      IsLocal := True;
      RawBytes := Locals[I].RawBytes;
      MatchedLocalTypeIdx := Locals[I].TypeIdx;
      MatchedLocalTypeOrigin := Locals[I].TypeOrigin;
      if MatchedLocalTypeOrigin <> tioUnknown then
        MatchedLocalSourceFileIdx := Locals[I].TypeSourceFileIdx;
      Break;
    end;
  end;
  Phase('after match-local');

  if not IsLocal then
  begin
    // A name that starts with a local ("Local.Field") is a field chain,
    // even where a unit of the local's name declares a variable called
    // like the field.
    var StartsWithLocal: Boolean := (LeadingLocalIdx >= 0) and (AName.IndexOf('.') > 0);
    if (not StartsWithLocal) and (not IsCaptured) then
      case FHost.ResolveUnitVariable(LastThreadHit, AName, UnitVar, Addr, UnitVarHint) of
        uvmFound:
        begin
          UnitVarKnown := True;
          if not Assigned(Addr) then
          begin
            AHint := UnitVarHint;
            Exit;
          end;
        end;
        uvmAmbiguous:
        begin
          // Several units declare the name and nothing says which one
          // the paused routine means: reading any of them would be a
          // guess.
          AHint := UnitVarHint;
          Exit;
        end;
      else
        // Not a variable the symbol file knows; the .map may still have
        // the name.
        Addr := GetAddressFromSymbol(AName);
      end;
    Phase('after GetAddressFromSymbol');
    if Assigned(Addr) then
      RawBytes := ReadProcessMemory(Addr, 8);
    Phase('after global read');
  end;

  if (Length(RawBytes) = 0) and DottedExpr.Contains('.') then
  begin
    Phase('begin dotted-walk');
    // Provisional recovery hint: the walk has many early Exit points
    // (field not found, nil mid-chain, record context not establishable),
    // any of which leaves the call a failure. Seed the dotted-navigation
    // hint up front so every one of those exits carries it; it is only
    // ever surfaced on failure (the MCP layer reads AHint only when the
    // call returns False) and is overridden by the auto-detect hint when
    // the walk succeeds but typing declines.
    AHint := BuildUnresolvedHint(AName);
    // Path 2: dotted field-chain walk. The first segment must resolve
    // to an instance pointer (a local or global object reference); each
    // subsequent segment dereferences the current object, looks up the
    // named field via RSM class info, and advances to that field's
    // address. The final segment's address is then read with the
    // user-specified type. Requires RSM class layout (LoadDebugInfoFromExe).
    Segments := DottedExpr.Split(['.']);
    // The chain may start with a variable qualified by its unit
    // ("Unit.Name.Field"; the unit name can have dots of its own): the
    // qualified variable is then the first segment.
    var FirstSegVar     : TRsmUnitVariable := Default(TRsmUnitVariable);
    var FirstSegVarKnown: Boolean := False;
    if Assigned(LocalsReader) then
    begin
      var ChainStartsWithLocal: Boolean := False;
      for I := 0 to High(Locals) do
        if SameIdentifier(Locals[I].Name, Segments[0]) then
          ChainStartsWithLocal := True;
      var QualifiedVar, ChainRest: String;
      if (not ChainStartsWithLocal) and LocalsReader.SplitUnitVariablePrefix(DottedExpr,
           FHost.GetPausedSourceFileIdx(LastThreadHit), QualifiedVar, ChainRest) then
        Segments := [QualifiedVar] + ChainRest.Split(['.']);
    end;
    // §6.45 follow-up: try the AUTHORITATIVE TD32 walk FIRST when a .tds /
    // embedded TD32 is loaded. It resolves cross-unit nested-record
    // member->type edges convention-free (the .rsm structurally cannot --
    // §6.45), so it is PREFERRED; the RSM heuristic walk below runs only
    // when TD32 is absent or declines. RSM remains the locals/frame source
    // either way (both sidecars coexist).
    var Td32Resolved: Boolean := False;
    if (Length(Segments) >= 2) and Assigned(Td32Reader) then
    begin
      var TdFieldAddr: Pointer;
      var TdTermType : UInt32;
      var TdTermSize : Integer;
      var TdTermSigned: Boolean;
      if TryTd32DottedWalk(Segments, Locals, TdFieldAddr, TdTermType, TdTermSize, TdTermSigned) then
      begin
        // Accept the TD32 result only when its terminal can be FORMATTED
        // here: an explicit type= was given, or the terminal auto-detects
        // to a TD32 formatter (scalar primitive / struct). A BARE evaluate
        // whose terminal TD32 cannot type (an enum / string / set -- TD32
        // does not decode those) defers to the RSM walk, whose auto-detect
        // can still name an enum. The navigation TD32 just performed was
        // authoritative either way; this gate only governs which path
        // FORMATS the already-located value, so no convention-free win is
        // lost (the address is identical; RSM only adds the type name).
        var TdTermFmt: String := '';
        if AType = '' then
          TdTermFmt := Td32TerminalFormatterName(TdTermType);
        // "set" asked for by name: the elements of a set are in the
        // definition of its type, which the walk below has at its end.
        if ((AType <> '') and not SameText(AType, 'set')) or (TdTermFmt <> '') then
        begin
          Td32Resolved   := True;
          Addr           := TdFieldAddr;
          RawBytes       := ReadProcessMemory(TdFieldAddr, 8);
          FieldKnownSize := TdTermSize;
          // A TD32 terminal reached inside a record is inline data, never a
          // nil-able class slot -- feeds the §6.20 nil-refusal discrimination.
          DottedTerminalIsRecordField := not Td32TerminalIsClass(TdTermType);
          if AType = '' then
            AType := TdTermFmt;
          // A ShortInt / SmallInt: the integer formatter extends a narrow
          // value with zeros, so extend the sign here and let it read the
          // four bytes.
          if TdTermSigned and (TdTermSize < 4) and SameText(AType, 'int') and (Length(RawBytes) >= 4) then
          begin
            var TdFill: Byte := 0;
            if (RawBytes[TdTermSize - 1] and $80) <> 0 then
              TdFill := $FF;
            for var TdFillIdx: Integer := TdTermSize to 3 do
              RawBytes[TdFillIdx] := TdFill;
            FieldKnownSize := 0;
          end;
          Phase('td32 dotted-walk resolved');
        end;
      end;
    end;
    var FirstHopHasInstancePtr: Boolean := False;
    var FirstHopInstancePtr   : UIntPtr := 0;
    if (not Td32Resolved) and (Length(Segments) >= 2) and Assigned(LocalsReader) then
    begin
      // Step 1: locate first segment.
      //
      // Three source kinds need different handling for the first hop:
      //
      //   * Register-passed local (Self, register params): the CPU
      //     register's value IS the instance pointer; there is no
      //     stack slot to dereference. GetLocals already pulled the
      //     register value into <Locals[].RawBytes> via
      //     RegisterParamBytes. We surface that value as
      //     FirstHopInstancePtr and tell the class-hop branch below
      //     to skip the initial ReadTargetPointer.
      //
      //   * BP-relative local: BpOffset is the stack-slot address;
      //     the slot's contents are the instance pointer. Same
      //     storage shape as a global, so we keep the existing
      //     "FieldAddr = slot address, deref on first class-hop"
      //     path by handing back the slot address via Addr.
      //
      //   * Global: the symbol's VA points at the slot. Same as
      //     BPREL above. Also covers record-typed globals, which
      //     the priming block below detects and routes through the
      //     inline-record-hop path (no deref).
      var FirstLocalTypeIdx      : UInt32 := 0;
      var FirstLocalSourceFileIdx: Integer := -1;
      var FirstSegIsLocal        : Boolean := False;
      for I := 0 to High(Locals) do
        if SameIdentifier(Locals[I].Name, Segments[0]) then
        begin
          FirstLocalTypeIdx := Locals[I].TypeIdx;
          if Locals[I].TypeOrigin <> tioUnknown then
            FirstLocalSourceFileIdx := Locals[I].TypeSourceFileIdx;
          FirstSegIsLocal   := True;
          // A parameter passed by reference is a variable in memory, at
          // the address its reference names, and one stored in a slot is
          // a variable at that slot (GetLocalAddress below): only a
          // parameter kept in a register has no address, and what it holds
          // is taken for the instance pointer.
          if (Locals[I].Kind = lkRegister) and (not Locals[I].ByReference) and
             (Locals[I].ValueAddress = nil) and
             (Length(Locals[I].RawBytes) >= TargetPointerSize) then
          begin
            Move(Locals[I].RawBytes[0], FirstHopInstancePtr, TargetPointerSize);
            FirstHopHasInstancePtr := True;
            // Hand the walker a non-nil Addr sentinel so the
            // downstream "if not Assigned(Addr) then Exit" guard
            // doesn't reject this case. The pointer value itself
            // is consumed via FirstHopInstancePtr; Addr is only
            // used to seed FieldAddr, which the first class-hop
            // iteration overrides immediately.
            Addr := Pointer(FirstHopInstancePtr);
          end;
          Break;
        end;
      if (not Assigned(Addr)) and
         (not GetLocalAddress(LastThreadHit, Segments[0], Addr)) and
         (not FirstSegIsLocal) then
        // A local without an address (kept in a register the debugger
        // cannot take the address of) is not looked up as a variable: a
        // unit-level variable of the same name is another variable.
        case FHost.ResolveUnitVariable(LastThreadHit, Segments[0], FirstSegVar, Addr,
               UnitVarHint) of
          uvmFound:
          begin
            FirstSegVarKnown := True;
            if not Assigned(Addr) then
              AHint := UnitVarHint;
          end;
          uvmAmbiguous:
          begin
            AHint := UnitVarHint;
            Exit;
          end;
        else
          Addr := GetAddressFromSymbol(Segments[0]);
        end;
      if not Assigned(Addr) then Exit;

      // Step 2: walk the dotted segments. The state we carry between
      // iterations is FieldAddr (where the next field's bytes will
      // be read) and PrevContextIdx (the index in LocalsReader's
      // class/record list of the type we just resolved a member on,
      // or -1 if we don't know).
      //
      // Two hop kinds:
      //   * Class hop (default): FieldAddr holds an instance pointer.
      //     We deref, read the VMT class name, find the named member,
      //     and advance FieldAddr by Member.Offset.
      //   * Record hop (when the previous member resolved to a record
      //     type): FieldAddr already points inline within the parent
      //     record, no deref. We look up the named member in the
      //     record's member list and advance FieldAddr by its offset.
      //
      // The RSM reader populates Member.TypeIdx from the rich Format-A
      // field records (linked via the type registry), so transitions
      // between class-hop and record-hop happen via direct type-id
      // lookup rather than the older size+name heuristic.
      FieldAddr := Addr;
      var PrevContextIdx: Integer := -1;
      var ContextIsRecord : Boolean := False;
      // Prime the walk for record-typed first segments. Without this,
      // the first hop unconditionally tries class semantics on
      // Segments[0] -- it reads the record's first bytes as if they
      // were a VMT pointer, fails the VMT-class-name read, and
      // returns "Failed to evaluate" even for a fully-resolved
      // global like GGlobalMixed.FMixedInt. Two routes, tried in
      // order:
      //
      //   * Local-record (preferred when Segments[0] is a stack
      //     local). The RSM local record carries the local's
      //     declared type id, which TRsmReader stores as the
      //     file-offset-based TypeIdx -- so FindStructByTypeIdx
      //     gives us the record entry directly. This is what
      //     covers <LocalVariantHost.FInner.FLight> and
      //     <LocalEnumRec.FLight>.
      //   * Global-record (when the first segment is a global,
      //     or a local whose TypeIdx didn't resolve to a record).
      //     FindGlobalTypeIdx -> FindClassIdxByRsmTypeId is the
      //     direct route via the 2-byte registry id; the
      //     FindBestRecordForGlobalAndField fallback uses the
      //     "T<globalName>" naming convention + byte-stream
      //     proximity to recover the record for TFW-style
      //     globals whose stored id lives outside the registry
      //     id space.
      // VMT-priority override: if the first hop is a register-passed
      // local with a live instance pointer AND a VMT walk on it
      // succeeds against an FClasses entry, the local is a class
      // instance, NOT a record. Skip the record-hop priming below --
      // its RSM-TypeIdx-based resolution is unreliable across builds
      // because the 2-byte alias id can map to a different (record)
      // type in the live type registry than the live VMT reports.
      // Observed on the C:\MSE-26.04-Mongo build: Self's PARAM-record
      // TypeIdx 0x073D resolves to TMemoryPoolPos (skRecord), so the
      // priming wrongly flipped the walker to record-hop mode and
      // every Self.<field> dotted evaluate failed even though TFormAd
      // + FAd were correctly captured by the reader. For class
      // instances the VMT is authoritative and the class-hop branch
      // (which reads ClsName from the live VMT) trumps any RSM id
      // alias mismatch.
      // §6.32 generalises the §6.18 VMT-priority override from
      // register-passed locals to ALL object locals (BP-relative locals
      // and globals), because the same RSM-TypeIdx-aliases-to-a-record
      // hazard exists for them. A BP-relative inline-var local like
      //   var V := CJwksValidator.Create(...)
      // carries a per-proc reference id in its $20 record (NOT the type's
      // registry primary -- §4.2 design limit); that id can collide with
      // an unrelated record in the registry, so FindClassIdxByRsmTypeId
      // below would wrongly flip the walk to record-hop and every
      // V.<field> evaluate would fail -- even though the class
      // (CJwksValidator) and its fields are correctly discovered. The
      // live VMT is authoritative: deref the slot, and if its contents
      // VMT-resolve to a class in FClasses, this first segment is a class
      // instance -> skip record priming and let the class-hop branch use
      // the VMT-derived class name. A record-typed local/global derefs to
      // inline data whose VMT walk fails, so priming still runs for it.
      //
      // The declared type is asked first. A variable's type number is an
      // index into the types of its own unit (Format.md §4.20), so it
      // names the declared type without the collisions the override was
      // built against. Where it names a record of that unit (or a pointer
      // to one) that declares the next segment, the variable is that
      // record and the VMT is not probed: a record whose first field is an
      // object reference starts with a valid instance pointer, and a
      // pointer to a record whose first field is a small integer makes
      // that integer the "VMT".
      var FirstDesc: TRsmTypeDescription := Default(TRsmTypeDescription);
      FirstDesc.StructIdx := -1;
      FirstDesc.PointerTargetIdx := -1;
      if FirstSegIsLocal then
      begin
        if (FirstLocalSourceFileIdx >= 0) and (FirstLocalTypeIdx <> 0) then
          FirstDesc := LocalsReader.DescribeUnitType(FirstLocalSourceFileIdx, FirstLocalTypeIdx);
      end
      else if FirstSegVarKnown and (FirstSegVar.TypeIdx <> 0) then
        FirstDesc := LocalsReader.DescribeUnitType(FirstSegVar.SourceFileIdx, FirstSegVar.TypeIdx);
      var FirstDeclaredRecordIdx: Integer := -1;
      if (FirstDesc.StructIdx >= 0) and
         (LocalsReader.Classes[FirstDesc.StructIdx].Kind = skRecord) then
        FirstDeclaredRecordIdx := FirstDesc.StructIdx
      else if (FirstDesc.StructIdx < 0) and (FirstDesc.PointerTargetIdx >= 0) then
        FirstDeclaredRecordIdx := FirstDesc.PointerTargetIdx;
      if (FirstDeclaredRecordIdx >= 0) and (High(Segments) >= 1) and
         not DeclaresMember(FirstDeclaredRecordIdx, Segments[1]) then
        FirstDeclaredRecordIdx := -1;
      var SkipRecordPriming: Boolean := False;
      var ProbeInstancePtr : UIntPtr := 0;
      if FirstHopHasInstancePtr then
        ProbeInstancePtr := FirstHopInstancePtr        // register: value IS the ptr
      else if Assigned(Addr) then
        ProbeInstancePtr := ReadTargetPointer(Addr);   // BP-rel/global: slot holds the ptr
      if (ProbeInstancePtr <> 0) and (FirstDeclaredRecordIdx < 0) then
      begin
        var VmtClsName: String;
        if ReadRuntimeClassName(ProbeInstancePtr, VmtClsName) and
           (LocalsReader.FindClassByName(VmtClsName) >= 0) then
          SkipRecordPriming := True;
      end;
      var GStructIdx: Integer := -1;
      var GStructConfirmedInlineRecord: Boolean := False;
      var GStructConfirmedPointer: Boolean := False;
      if not SkipRecordPriming then
      begin
        // Per-unit type lookup first (FirstDesc, taken above): it names
        // the declared type without the collisions of the file-wide id
        // routes below. It also tells an inline record variable (whose
        // type IS the record, so its stack bytes must never be probed as
        // a pointer) from a pointer alias (PComplexRec does not resolve
        // to an skRecord). The routes below remain for variables whose
        // type number does not resolve to a discovered struct.
        var UnitStructIdx: Integer := FirstDesc.StructIdx;
        var FirstSegConfirmedClass: Boolean := False;
        if UnitStructIdx >= 0 then
        begin
          if LocalsReader.Classes[UnitStructIdx].Kind = skRecord then
          begin
            if (High(Segments) < 1) or DeclaresMember(UnitStructIdx, Segments[1]) then
            begin
              GStructIdx := UnitStructIdx;
              GStructConfirmedInlineRecord := True;
            end;
          end
          else if LocalsReader.Classes[UnitStructIdx].Kind = skClass then
            FirstSegConfirmedClass := True;
        end
        else if FirstDesc.PointerTargetIdx >= 0 then
        begin
          // The declared type is a pointer to a record of its unit: the
          // slot holds the record's address, and the record is the
          // context of the next segment.
          if (High(Segments) < 1) or DeclaresMember(FirstDesc.PointerTargetIdx, Segments[1]) then
          begin
            GStructIdx := FirstDesc.PointerTargetIdx;
            GStructConfirmedPointer := True;
          end;
        end;

        // The file-wide routes below take the type index as a raw number.
        // That number counts within one unit, so it is only tried while
        // the index could not be followed to the type's declaration --
        // once it was, the number is known to mean that type and a hit in
        // the registry of the whole file would be another unit's type.
        if (GStructIdx < 0) and (not FirstSegConfirmedClass) then
        begin
          if (FirstLocalTypeIdx <> 0) and (not FirstDesc.Located) then
            // Fallback by raw number through the registry-backed map --
            // same encoding FindGlobalTypeIdx uses below. FindStructByTypeIdx
            // would mismatch because Classes[].TypeIdx is the file-offset
            // token, a different id space.
            GStructIdx := LocalsReader.FindClassIdxByRsmTypeId(FirstLocalTypeIdx);
          // §6.41: discard a MIS-resolved alias. A record var-local's
          // type number counts within its unit and is NOT a registry
          // primary, so FindClassIdxByRsmTypeId can collide with an
          // unrelated registry record (KonsMis's $02E5 -> the unrelated
          // record TLogSharing). If the resolved record does not declare
          // the accessed field Segments[1], it is the wrong type -- drop
          // it so the routes below (the T<localName> bridge, then the
          // §6.36 field-name fallback) get a chance to recover the real
          // record. Gated to skRecord: a class alias is handled by the
          // class-hop/VMT path, not here.
          if (GStructIdx >= 0) and FirstSegIsLocal and (High(Segments) >= 1) and
             (LocalsReader.Classes[GStructIdx].Kind = skRecord) then
          begin
            var AliasM: TRsmClassMember;
            if not LocalsReader.FindClassMember(GStructIdx, Segments[1], AliasM) then
              GStructIdx := -1;
          end;
          if GStructIdx < 0 then
          begin
            // The bare name the by-name maps are keyed by.
            var FirstBareName: String := Segments[0];
            if FirstSegVarKnown then
              FirstBareName := FirstSegVar.Name;
            var GTypeIdx: UInt32 := 0;
            if not FirstDesc.Located then
            begin
              if FirstSegVarKnown then
                GTypeIdx := FirstSegVar.TypeIdx
              else
                GTypeIdx := LocalsReader.FindGlobalTypeIdx(FirstBareName);
            end;
            if GTypeIdx <> 0 then
              GStructIdx := LocalsReader.FindClassIdxByRsmTypeId(GTypeIdx);
            // §6.42: re-apply the §6.41 discard to the GLOBAL-resolved alias.
            // A $20 stack-local also republishes (name -> its number) into
            // the global map (§4.4), and that number can collide with an
            // unrelated registry record exactly like the FirstLocalTypeIdx
            // path guarded above -- TFW's Computer local republishes $F822,
            // which FindClassIdxByRsmTypeId maps to the unrelated record
            // TKlkKons (declares neither OS nor Name). Without this guard the
            // colliding record (>=0) pre-empts BOTH the
            // FindBestRecordForGlobalAndField proximity/T<global> recovery
            // (which resolves the correct TComputer) AND the T<localName>
            // bridge below, so the walk primes the wrong record and
            // Computer.OS.Name returns "Could not navigate". A record alias
            // that does not declare the accessed field is the wrong type --
            // drop it so the recoveries run.
            if (GStructIdx >= 0) and (High(Segments) >= 1) and
               (LocalsReader.Classes[GStructIdx].Kind = skRecord) then
            begin
              var GAliasM: TRsmClassMember;
              if not LocalsReader.FindClassMember(GStructIdx, Segments[1], GAliasM) then
                GStructIdx := -1;
            end;
            if GStructIdx < 0 then
              GStructIdx := LocalsReader.FindBestRecordForGlobalAndField(
                FirstBareName, Segments[1]);
            if (GStructIdx < 0) and FirstSegIsLocal and (High(Segments) >= 1) then
            begin
              // §6.41 first hop: a pointer-to-record var-local whose
              // number doesn't key the registry binds to its record by
              // the P<X>/T<X> naming convention -- a local named X of
              // type PX (= ^TX) resolves to the record TX. This is tried
              // BEFORE the §6.36 field-name fallback because it is far
              // less ambiguous: TFW's KonsMis -> the unique TKonsMis,
              // versus 321 records that all declare a "Name" field. Gated
              // to a discovered skRecord that actually declares the
              // accessed field; the live-pointer-deref probe below is the
              // structural cross-check that the slot really points at that
              // record. Class-typed locals never reach here -- the §6.32
              // VMT-priority override already set SkipRecordPriming.
              var TName: String := 'T' + Segments[0];
              var TIdx : Integer := LocalsReader.FindClassByName(TName);
              var ConvM: TRsmClassMember;
              if (TIdx >= 0) and
                 (LocalsReader.Classes[TIdx].Kind = skRecord) and
                 LocalsReader.FindClassMember(TName, Segments[1], ConvM) then
                GStructIdx := TIdx
              else
              begin
                // §6.36 first hop: a record LOCAL whose type number does
                // not resolve to a discovered struct cannot be primed by
                // any id route (locals have no $20 file offset for the
                // global-proximity fallback either). Recover by the
                // accessed field name: if exactly one skRecord declares
                // Segments[1], that record IS the local's type. The
                // unique-match guard (same as §6.18/§6.19) keeps a
                // class-instance local whose VMT probe failed from being
                // mis-primed as a record on an ambiguous field name.
                var RecHits := LocalsReader.FindRecordsByMemberName(Segments[1]);
                if Length(RecHits) = 1 then
                  GStructIdx := RecHits[0];
              end;
            end;
          end;
        end;
        if (GStructIdx >= 0) and
           (LocalsReader.Classes[GStructIdx].Kind = skRecord) then
        begin
          PrevContextIdx := GStructIdx;
          ContextIsRecord := True;
          // First-segment pointer-to-record deref. The priming above
          // resolves the record TYPE, but for a typed-pointer first
          // segment (e.g. <CxPtr: PComplexRec := @CxLoc>) the slot holds
          // a POINTER to the record, not the record inline -- so the
          // record-hop base must be *Addr, not Addr. Where the priming
          // came from a fallback route there is no type-based "this is a
          // pointer" signal, so probe at runtime instead: if the slot
          // contents (*Addr = ProbeInstancePtr) form an address from
          // which the ENTIRE record reads back, the slot is a pointer --
          // deref it. An inline record's first-field bytes (CxLoc.CxR1
          // .C1Int = $C1C1C1C1, or AdrLoc.Name's shortstring length+chars)
          // are virtually never a readable record-sized region, so the
          // inline case keeps Addr as the base.
          //
          // Not probed when the per-unit lookup CONFIRMED the declared
          // type to be the inline record itself: uninitialised padding
          // inside a small stack record (a 1- or 2-byte enum followed by
          // 2..3 bytes of stack residue) can happen to form a readable
          // address in the target and would trigger a false deref.
          //
          // Gated to FirstSegIsLocal: a record-typed GLOBAL is always
          // inline (its VA IS the record base), and some such globals have
          // a live pointer as their FIRST field (e.g. GGlobalPrim.FAnsi,
          // an AnsiString) whose readable target would otherwise trip the
          // probe. Register-passed first hops already hold the instance
          // pointer, so skip them.
          //
          // Not probed either when the declared type is a pointer to the
          // record: the slot's content is the record's address, whatever
          // it points at, for a local and for a unit-level variable.
          if GStructConfirmedPointer then
          begin
            if not FirstHopHasInstancePtr then
            begin
              if ProbeInstancePtr = 0 then
              begin
                AHint := Format('"%s" is nil.', [Segments[0]]);
                Exit;
              end;
              FieldAddr := Pointer(ProbeInstancePtr);
            end;
          end
          else if FirstSegIsLocal and (not GStructConfirmedInlineRecord) and
             (not FirstHopHasInstancePtr) and (ProbeInstancePtr <> 0) then
          begin
            var RecExtent: NativeUInt := 0;
            for var Rm: Integer := 0 to
                LocalsReader.Classes[GStructIdx].Members.Count - 1 do
            begin
              var E: NativeUInt :=
                NativeUInt(LocalsReader.Classes[GStructIdx].Members[Rm].Offset) +
                LocalsReader.Classes[GStructIdx].Members[Rm].Size;
              if E > RecExtent then RecExtent := E;
            end;
            if (RecExtent > 0) and (Length(ReadProcessMemory(
                 Pointer(ProbeInstancePtr), RecExtent)) = Integer(RecExtent)) then
              FieldAddr := Pointer(ProbeInstancePtr);
          end;
        end;
      end;
      if (not ContextIsRecord) and (FirstDesc.StructIdx >= 0) and
         (LocalsReader.Classes[FirstDesc.StructIdx].Kind = skClass) then
        PrevContextIdx := FirstDesc.StructIdx;
      for I := 1 to High(Segments) do
      begin
        // Record which branch resolves THIS segment. After the loop the
        // flag reflects the terminal segment's hop kind and feeds the
        // Pfad-2 nil-refusal discrimination below: a member reached via
        // the record-hop branch is inline record data (never a nil-able
        // class-instance pointer slot).
        DottedTerminalIsRecordField := ContextIsRecord and (PrevContextIdx >= 0);
        if ContextIsRecord and (PrevContextIdx >= 0) then
        begin
          // Own or inherited: an old-style object is listed as a record
          // and has the fields of the object it descends from, at the
          // offsets they have there.
          if not LocalsReader.FindClassMember(PrevContextIdx, Segments[I], Member) then
          begin
            // No field of that name: a property of the record, which
            // its definition declares (TRsmClassInfo.Properties).
            var RecProp: TRsmClassProperty;
            var RecOwnerIdx: Integer;
            var RecAddr: Pointer;
            if not LocalsReader.FindClassProperty(PrevContextIdx, Segments[I], RecProp, RecOwnerIdx) then Exit;
            if not TryReadDeclaredProperty(UIntPtr(FieldAddr), False, RecProp, RecOwnerIdx, Member, RecAddr,
                 AHint) then Exit;
            if RecProp.Read <> prField then
            begin
              FieldAddr := RecAddr;
              PrevContextIdx  := -1;
              ContextIsRecord := False;
              Continue;
            end;
          end;
          FieldAddr := Pointer(NativeUInt(FieldAddr) + Member.Offset);
        end
        else
        begin
          // First class-hop on a register-passed local: the instance
          // pointer is already in hand (the register value). Skip
          // the deref -- there is no slot to read from. Every later
          // class-hop runs the normal path because by then FieldAddr
          // points inside a heap object at a class-typed field slot.
          if (I = 1) and FirstHopHasInstancePtr then
            ObjPtr := FirstHopInstancePtr
          else
            ObjPtr := ReadTargetPointer(FieldAddr);
          if ObjPtr = 0 then
          begin
            if I = High(Segments) then
            begin
              AValue := 'nil';
              Result := True;
            end;
            Exit;
          end;
          if ReadRuntimeClassName(ObjPtr, ClsName) then
          begin
            // The struct of the class the object is of, by its name and
            // the unit its type information names.
            var RtClsIdx: Integer := ClassIdxOfVMT(ReadTargetPointer(Pointer(ObjPtr)), ClsName);
            var FoundOnKnown: Boolean := False;
            if (PrevContextIdx >= 0) and
               (LocalsReader.Classes[PrevContextIdx].Kind = skClass) and
               SameIdentifier(LocalsReader.Classes[PrevContextIdx].Name, ClsName) then
              for var KMi: Integer := 0 to LocalsReader.Classes[PrevContextIdx].Members.Count - 1 do
                if SameIdentifier(LocalsReader.Classes[PrevContextIdx].Members[KMi].Name, Segments[I]) then
                begin
                  Member := LocalsReader.Classes[PrevContextIdx].Members[KMi];
                  FoundOnKnown := True;
                  Break;
                end;
            if (not FoundOnKnown) and (not LocalsReader.FindClassMember(RtClsIdx, Segments[I], Member)) then
            begin
              // The runtime class doesn't declare this field and the
              // parents of its struct (TRsmReader.ParentOf) didn't have
              // it either -- or the class has no struct. Walk the
              // LIVE VMT instead: each parent VMT's class name and unit
              // come straight from the runtime, and a hit on any ancestor
              // in FClasses yields the field offset (single-inheritance
              // Delphi keeps field offsets stable across the entire
              // descent of the declaring class).
              if not FindFieldViaVmtWalk(ObjPtr, Segments[I], Member) then
              begin
                // §6.37 round 4 / §6.38 -- LIVE RTTI first. The
                // authoritative source for a PUBLISHED or PUBLIC property is
                // the running instance's runtime RTTI (VMT -> vmtTypeInfo ->
                // published PropData table AND the extended-RTTI PropDataEx
                // table), exactly what the Delphi IDE uses for Caption-style
                // (published) and IniName-style (public) properties. This is
                // collision-proof on large binaries where the RSM Format-A
                // $31/$2C/$2E id cross-references are unreliable (§6.37/§6.38).
                // Field-backed properties yield a field offset; getter-backed
                // ones yield the getter's code address, which we call-inject.
                var RIsField    : Boolean;
                var RFieldOfs   : UInt32;
                var RGetterAddr : UIntPtr;
                var RIsStr      : Boolean;
                var RPrimId     : UInt16;
                if TryResolveRttiProperty(ObjPtr, Segments[I], RIsField,
                     RFieldOfs, RGetterAddr, RIsStr, RPrimId) then
                begin
                  // The run-time type information says where the value is;
                  // its type is what the type definitions declare the
                  // property with (RttiPropertyMember).
                  var RProp    : TRsmClassProperty;
                  var ROwnerIdx: Integer;
                  var RDeclared: Boolean := FindPropertyViaVmtWalk(ObjPtr, Segments[I], RProp, ROwnerIdx) and
                    (RProp.UnitTypeIdx <> 0);
                  if RIsField then
                  begin
                    Member := RttiPropertyMember(RDeclared, RProp, RPrimId);
                    FieldAddr := Pointer(ObjPtr + RFieldOfs);
                    PrevContextIdx  := -1;
                    ContextIsRecord := False;
                    Continue;
                  end
                  else if RGetterAddr <> 0 then
                  begin
                    // A getter is called only for a value the call reads
                    // back: a floating-point number, a record or a 64-bit
                    // integer of a 32-bit program comes back another way,
                    // and the result register then holds something else.
                    var RTypeName: String;
                    if RDeclared and (GetterResultOf(RProp, RTypeName) = grUnsupported) then
                    begin
                      AHint := UnsupportedGetterHint(RProp, ROwnerIdx, RTypeName);
                      Exit;
                    end;
                    var ROrd: UInt64;
                    if CallTargetFunction(RGetterAddr, ObjPtr, RIsStr, ROrd) then
                    begin
                      FieldAddr := Pointer(CallResultSlot);
                      Member := RttiPropertyMember(RDeclared, RProp, RPrimId);
                      PrevContextIdx  := -1;
                      ContextIsRecord := False;
                      Continue;
                    end;
                  end;
                end;
                // A property the type definitions declare
                // (TRsmClassInfo.Properties): a private or protected one,
                // and any property of a class without runtime type
                // information. One that reads a field is a member at
                // the offset its definition gives, and the walk goes on
                // as for a field. One that reads a method has its value
                // in the scratch slot of the call: the slot is read at
                // the end, or holds the object the next segment is a
                // member of.
                var Prop: TRsmClassProperty;
                var PropOwnerIdx: Integer;
                var PropAddr: Pointer;
                if not FindPropertyViaVmtWalk(ObjPtr, Segments[I], Prop, PropOwnerIdx) then
                  Exit;
                if not TryReadDeclaredProperty(ObjPtr, True, Prop, PropOwnerIdx, Member, PropAddr, AHint) then
                  Exit;
                if Prop.Read <> prField then
                begin
                  FieldAddr := PropAddr;
                  PrevContextIdx  := -1;
                  ContextIsRecord := False;
                  Continue;
                end;
              end;
            end;
            FieldAddr := Pointer(ObjPtr + Member.Offset);
          end
          else
          begin
            // Class-hop's VMT walk failed -- ObjPtr does not point at
            // a Delphi class instance. The common case is that the
            // PREVIOUS field was a pointer-to-record (§4.2 / §6.18),
            // e.g. TFW's `TFormAd.FAd: PAd = ^TAd` or DebugTarget's
            // `TPtrToRecHost.FRecPtr: PMixedRec`. The RSM doesn't
            // populate a usable TypeIdx for these (the Format-A
            // linker doesn't translate the $2C payload into
            // Member.TypeIdx for record-typed fields generally), so
            // we cannot route into record-hop via the type registry
            // up front. Recover by name: search FClasses for the
            // single record whose Members contain Segments[I]; if
            // exactly one matches, treat ObjPtr as that record's
            // base address and resolve as a record-hop here.
            //
            // Pinned by
            // Test.DPT.MCP.Server.TestMcpEvaluateClassFieldPointerToRecordDeref.
            //
            // §6.19 closure: for canonical Delphi pointer aliases
            // (P<X>=^T<X>) the inter-segment context priming binds
            // Member.PointerTargetTypeIdx directly to the target
            // record's TypeIdx, so this fallback is no longer the
            // primary path -- the new branch above bypasses it
            // entirely. This fallback now serves as the backup for
            // non-canonical aliases (e.g. PFoo = ^TBar that breaks
            // the strict naming convention); the unique-match guard
            // still protects those from silent wrong-record picks.
            if ObjPtr = 0 then Exit;
            var FbFoundIdx  : Integer := -1;
            var FbMatchCount: Integer := 0;
            for var FbCi: Integer := 0 to LocalsReader.Classes.Count - 1 do
            begin
              if LocalsReader.Classes[FbCi].Kind <> skRecord then Continue;
              for var FbMi: Integer := 0 to LocalsReader.Classes[FbCi].Members.Count - 1 do
                if SameIdentifier(LocalsReader.Classes[FbCi].Members[FbMi].Name,
                            Segments[I]) then
                begin
                  if FbMatchCount = 0 then
                  begin
                    FbFoundIdx := FbCi;
                    Member := LocalsReader.Classes[FbCi].Members[FbMi];
                  end;
                  Inc(FbMatchCount);
                  Break;
                end;
            end;
            if FbMatchCount <> 1 then Exit;
            FieldAddr := Pointer(ObjPtr + Member.Offset);
          end;
        end;

        // Determine the next iteration's context purely from the
        // resolved member's TypeIdx. The field linker sets it from the
        // type number of the member's $2C record, resolved in the
        // declaring unit (Format.md §4.9), so structured-typed fields
        // carry a real TypeIdx that resolves to a record (record-hop
        // next) or a class (class-hop next); built-in-typed terminal
        // fields have TypeIdx = 0 and the loop just exits with
        // FieldAddr pointing at their bytes.
        //
        // §6.19 pointer-to-record short-circuit. When the just-
        // resolved field is a pointer-to-record bound via the
        // P<X>=^T<X> convention (Format-A linker populated
        // Member.PointerTargetTypeIdx, Member.TypeIdx stayed 0),
        // dereference FieldAddr in place so the next iteration's
        // record-hop branch operates on the pointed-to record's
        // base address. This bypasses the §6.18 name-based
        // fallback (whose unique-match guard bails on member-name
        // collisions like TFW's Land on multiple records) and
        // produces a deterministic record-hop driven by the alias's
        // declared target type.
        //
        // Only deref when the current segment is NOT terminal --
        // the deref is purely there to prime the NEXT iteration's
        // record-hop. Doing it on the last segment would point
        // FieldAddr at the dereferenced record's base instead of
        // the field's slot, and the post-loop ReadProcessMemory
        // would then read the record's first bytes for a
        // user-typed read of the pointer itself (so
        // `evaluate Self.FAd (int)` would return the record's
        // first DWORD instead of the FAd pointer value).
        if (I < High(Segments)) and
           (Member.PointerTargetTypeIdx <> 0) and
           (LocalsReader.FindStructByTypeIdx(Member.PointerTargetTypeIdx) >= 0) then
        begin
          var PtrVal: UIntPtr := ReadTargetPointer(FieldAddr);
          if PtrVal = 0 then Exit;
          FieldAddr := Pointer(PtrVal);
          PrevContextIdx := LocalsReader.FindStructByTypeIdx(Member.PointerTargetTypeIdx);
          ContextIsRecord := True;
        end
        else if (Member.TypeIdx <> 0) and
                (LocalsReader.FindStructByTypeIdx(Member.TypeIdx) >= 0) then
        begin
          PrevContextIdx := LocalsReader.FindStructByTypeIdx(Member.TypeIdx);
          ContextIsRecord :=
            LocalsReader.Classes[PrevContextIdx].Kind = skRecord;
        end
        else if ContextIsRecord and (I < High(Segments)) and
                (Member.TypeIdx = 0) and (Member.PointerTargetTypeIdx = 0) and
                (Member.Size > 0) then
        begin
          // §6.36 nested-record bridge. The just-resolved member is a
          // field WITHIN a record (this segment was a record-hop) that
          // carries no type id (§4.14 record-field-id-is-zero) yet the
          // walk continues -- so the member must itself be a nested
          // record (e.g. <TXAdresse.Anschrift: TXAnschrift>). Its Size
          // equals the nested record's total byte size; combined with
          // the next segment's field name FindRecordBySizeAndMemberName
          // resolves the nested record uniquely. FieldAddr already
          // points inline at the nested record's base (the record-hop
          // advanced it by Member.Offset, no deref), so only the
          // context needs priming for the next record-hop iteration.
          var NestedIdx: Integer :=
            LocalsReader.FindRecordBySizeAndMemberName(
              Member.Size, Segments[I + 1]);
          // §6.43 + §6.44: the size+next-field bridge above is AMBIGUOUS
          // (returns -1) when several same-size records declare the next
          // field -- common leaf names like "Name" (321 records in TFW carry
          // it) or "Version". That made Computer.OS.Name / Computer.GPU.Name
          // and User.RecHeader.Version fail while Computer.OS.MajorVersion (a
          // rare leaf -> unique) worked. The nested member carries no
          // resolvable type id at all (its $XXXX keys neither the registry
          // nor a struct offset -- the §4.2 design limit), so the only
          // leaf-name-independent signal is the Delphi NAME convention. Two
          // shapes, tried in order of specificity:
          //   §6.43  T<outerStem><member> -- a sub-record namespaced under
          //          its owner (TComputer.OS : TComputerOS, .CPU/.GPU/.DB).
          //   §6.44  T<member>            -- a SHARED record whose name IS
          //          the member name (TUser.RecHeader : TRecHeader,
          //          .RecChanges : TRecChanges); the same T<X> family as
          //          §6.19/§6.41, applied to a nested record member.
          // Each candidate is accepted only if it is a discovered skRecord
          // whose layout extent fits the member's parent slot (the same
          // <8-byte alignment tolerance FindRecordBySizeAndMemberName uses;
          // the parent may pad the slot to align the next field) AND declares
          // the next segment -- so a convention miss can never mis-prime, and
          // the more-specific §6.43 form wins when both happen to resolve.
          if NestedIdx < 0 then
          begin
            var OuterNm: String := LocalsReader.Classes[PrevContextIdx].Name;
            var Cands: array[0..1] of String;
            var NCand: Integer := 0;
            if (Length(OuterNm) >= 2) and (UpCase(OuterNm[1]) = 'T') then
            begin
              Cands[NCand] := 'T' + Copy(OuterNm, 2, MaxInt) + Member.Name;  // §6.43
              Inc(NCand);
            end;
            Cands[NCand] := 'T' + Member.Name;                               // §6.44
            Inc(NCand);
            for var Ci := 0 to NCand - 1 do
            begin
              var ConvIdx: Integer := LocalsReader.FindClassByName(Cands[Ci]);
              var ConvFld: TRsmClassMember;
              if (ConvIdx < 0) or
                 (LocalsReader.Classes[ConvIdx].Kind <> skRecord) or
                 not LocalsReader.FindClassMember(Cands[Ci], Segments[I + 1], ConvFld) then
                Continue;
              // Size leakage guard: the convention-named record's layout
              // extent must fit the member's parent slot.
              var Ext: UInt32 := 0;
              for var Cm := 0 to LocalsReader.Classes[ConvIdx].Members.Count - 1 do
              begin
                var E: UInt32 := LocalsReader.Classes[ConvIdx].Members[Cm].Offset +
                                 LocalsReader.Classes[ConvIdx].Members[Cm].Size;
                if E > Ext then Ext := E;
              end;
              if (Ext <= Member.Size) and (Member.Size - Ext < 8) then
              begin
                NestedIdx := ConvIdx;
                Break;
              end;
            end;
          end;
          if NestedIdx >= 0 then
          begin
            PrevContextIdx  := NestedIdx;
            ContextIsRecord := True;
          end
          else
          begin
            PrevContextIdx  := -1;
            ContextIsRecord := False;
          end;
        end
        else
        begin
          PrevContextIdx := -1;
          ContextIsRecord := False;
        end;
      end;

      // FieldAddr now points at the user-specified-type slot in the live
      // process. The downstream type-interpretation reads 8 bytes from
      // here for fixed-width types; ShortString re-reads 256 bytes via
      // its own dedicated path which uses Addr.
      Addr := FieldAddr;
      RawBytes := ReadProcessMemory(FieldAddr, 8);
      // Hand the field's declared width down to the int / int64
      // formatter. Member is the LAST resolved member at this point
      // (the terminal segment of the dotted path); its Size is the
      // size of its type. A non-zero Size narrower than the requested
      // type means the read should be clamped to that width instead
      // of carrying neighbour bytes into the high part of the result.
      FieldKnownSize := Integer(Member.Size);
    end;
    Phase('end dotted-walk');
  end;


  if Length(RawBytes) = 0 then
  begin
    // Nothing resolved: unknown whole name, or a dotted walk that found
    // no field / no context (the mid-walk Exits already set the dotted
    // hint provisionally; this covers the non-dotted unknown-name path).
    if AHint = '' then
      AHint := BuildUnresolvedHint(AName);
    Exit;
  end;
  Phase('format ' + AType);

  // Consolidate the address handle for IsLocal callers so the
  // ShortString / Extended formatters -- which need to re-read more
  // than RawBytes' 8 bytes -- can rely on a single Addr regardless
  // of whether the variable is local or global. A local kept in a
  // register leaves Addr at nil here (GetLocalAddress declines it),
  // which makes the > 8-byte formatters fail instead of reading
  // somewhere else.
  if IsLocal and (Addr = nil) then
    GetLocalAddress(LastThreadHit, AName, Addr);

  // The declared type of the value: that of the terminal field, of the
  // unit-level variable or of the local the whole name is.
  var ValueTypeUnit: Integer := -1;
  var ValueTypeIdx : UInt32 := 0;
  if Member.Name <> '' then
  begin
    ValueTypeUnit := Member.SourceFileIdx;
    ValueTypeIdx := Member.UnitTypeIdx;
  end
  else if UnitVarKnown then
  begin
    ValueTypeUnit := UnitVar.SourceFileIdx;
    ValueTypeIdx := UnitVar.TypeIdx;
  end
  else if MatchedLocalTypeOrigin <> tioUnknown then
  begin
    ValueTypeUnit := MatchedLocalSourceFileIdx;
    ValueTypeIdx := MatchedLocalTypeIdx;
  end;

  // Auto-detection: empty AType means the caller wants the server
  // to pick a formatter based on the RSM-derived type information.
  // The actual lookup is delegated to AutoDetectFormatterName --
  // see its summary for the full resolution order. The resolved
  // formatter name is written back into AType (var parameter) so
  // the MCP server can surface it in the response label.
  if AType = '' then
  begin
    // §6.47 / §6.46: for a whole-name LOCAL, TD32 (when a .tds / embedded
    // TD32 is loaded) is the AUTHORITATIVE type source -- the RSM compact
    // stack-local id is the §6.36 truncated LOW byte and can collide (e.g.
    // TGUID's $0E with an enum-secondary id), which is exactly what defeats
    // the RSM auto-detect. Prefer a TD32-derived formatter, but only when it
    // yields one this evaluator can actually apply: TD32 does not decode
    // enums / strings / sets (Td32TerminalFormatterName returns '' for them)
    // and 'record' is not a registered formatter, so those cases fall through
    // to the RSM auto-detect below unchanged. The canonical win is
    // `evaluate G` (G: TGUID) now auto-typing to 'guid'.
    if IsLocal and Assigned(Td32Reader) then
    begin
      var TdLocalType: UInt32 := 0;
      if FHost.TryGetTd32FrameLocalTypeIdx(LastThreadHit, AName, TdLocalType) and
         (TdLocalType <> 0) then
      begin
        var TdFmt: String := Td32TerminalFormatterName(TdLocalType);
        var TdFormatter: TEvaluateFormatter;
        if (TdFmt <> '') and Formatters.TryGetValue(LowerCase(TdFmt), TdFormatter) then
          AType := TdFmt;
      end;
    end;
    if AType = '' then
      AType := AutoDetectFormatterName(IsLocal, MatchedLocalTypeIdx,
        MatchedLocalTypeOrigin, MatchedLocalSourceFileIdx,
        UnitVarKnown, UnitVar, Member);
    // The definition of the value's type also says how wide the value is,
    // whichever source picked the formatter above. The 8 bytes read from
    // the slot reach into the neighbouring variable for a Byte / Word /
    // Boolean, so clamp the read -- and sign-extend a ShortInt /
    // SmallInt, which the integer formatter would otherwise show as 251 /
    // 65531 for -5.
    if (ValueTypeIdx <> 0) and (Length(RawBytes) > 0) then
    begin
      var TypeWidth : Integer;
      var TypeSigned: Boolean;
      if SameText(FormatterForUnitType(ValueTypeUnit, ValueTypeIdx, TypeWidth, TypeSigned), AType) and
         (TypeWidth > 0) and (Length(RawBytes) >= TypeWidth) then
      begin
        if TypeSigned and (TypeWidth < 4) and (Length(RawBytes) >= 4) then
        begin
          RawBytes := Copy(RawBytes);
          var Fill: Byte := 0;
          if (RawBytes[TypeWidth - 1] and $80) <> 0 then
            Fill := $FF;
          for var FillIdx := TypeWidth to 3 do
            RawBytes[FillIdx] := Fill;
          FieldKnownSize := 0;
        end
        else
          FieldKnownSize := TypeWidth;
      end;
    end;
  end;

  // A set is shown by its elements, and those are in the definition of
  // its type: there is no reading a set from its bytes alone, so "set"
  // is no formatter of the table and goes by the declared type of the
  // value, picked above or asked for by name.
  if SameText(AType, 'set') then
  begin
    var SetSize: Integer;
    Result := TryFormatSet(ValueTypeUnit, ValueTypeIdx, RawBytes, Addr, SetSize, AValue);
    if Result then
      Exit;
    if SetSize > 0 then
      AHint := Format('%s is a set of %d bytes that could not be read: there is no address to read it at, or ' +
        'the memory there is not readable.', [AName, SetSize])
    else
      AHint := Format('%s is not of a set type, as far as its declared type is known. "set" shows a value by ' +
        'the elements its type declares; give another type= to read its bytes.', [AName]);
    Exit;
  end;

  if Formatters.TryGetValue(LowerCase(AType), Formatter) then
  begin
    Result := Formatter(RawBytes, Addr, FieldKnownSize, AValue);
    Exit;
  end;

  // Record terminal: the whole name is a local or a unit-level variable
  // whose declared type is a record. Surface the record's type name and
  // hint at sub-navigation instead of "Failed to evaluate". The type
  // index is followed to its declaration in the numbering of its own
  // unit; when that confirms a record, the answer stands before the
  // probes below get to read the record's first bytes as a pointer.
  var RecTypeName : String := '';
  var RecClsIdx   : Integer := -1;
  var RecConfirmed: Boolean := False;
  var RecFound    : Boolean := False;
  if (AType = '') and Assigned(LocalsReader) then
  begin
    if Member.Name = '' then
    begin
      if IsLocal then
        RecFound := TryGetRecordTerminalName(MatchedLocalSourceFileIdx, MatchedLocalTypeIdx,
          RecTypeName, RecClsIdx, RecConfirmed)
      else if UnitVarKnown then
        RecFound := TryGetRecordTerminalName(UnitVar.SourceFileIdx, UnitVar.TypeIdx,
          RecTypeName, RecClsIdx, RecConfirmed);
    end
    else if Member.UnitTypeIdx <> 0 then
    begin
      // A field whose type index leads to the declaration of a record.
      // Without that declaration only the raw number is left, and a record
      // found under it can be another unit's: no answer for a field.
      RecFound := TryGetRecordTerminalName(Member.SourceFileIdx, Member.UnitTypeIdx,
        RecTypeName, RecClsIdx, RecConfirmed) and RecConfirmed;
    end;
    if RecFound and RecConfirmed then
    begin
      AValue := Format('record %s (use .FieldName to inspect fields)', [RecTypeName]);
      AType  := 'record';
      Result := True;
      Exit;
    end;
  end;

  // Class-pointer probe fallback: when the dotted walk resolved a
  // terminal Member but Format-A linking didn't populate its
  // TypeIdx (common for cross-unit / RTL-defined class types --
  // e.g. <Self.FNotification> on a VCL form, or <X.FList> where
  // FList is TStringList), the auto-detect paths above all bail
  // empty. Peek the 8 bytes as a class-instance pointer: dereference
  // to a candidate VMT and require the runtime VMT-classname read
  // to succeed. That strictness is what protects this fallback from
  // misclassifying primitive-typed fields whose value bytes happen
  // to fall in a readable memory range -- a primitive's "ptr" will
  // not yield a real class name via the VMT chain.
  if AType = '' then
  begin
    var ProbedName: String := '';
    if TryProbeClassPointer(RawBytes, ProbedName) then
    begin
      AValue := ProbedName;
      AType  := 'object';
      Result := True;
      Exit;
    end;
  end;

  // Record terminal by raw number: the type index could not be followed
  // to its declaration, and the registry of the whole file has a record
  // under the same number. That can be another unit's type, hence the
  // guard below.
  if (AType = '') and Assigned(LocalsReader) then
  begin
    if RecFound then
    begin
      // §6.36 layout-gated collision guard. The compact stack-local form
      // stores only the LOW byte of a 2-byte type id, so a cross-unit
      // reference-typed local (interface / cross-unit record) loses its
      // "page" byte and its low byte can collide with an unrelated
      // T-prefixed record's primary id (e.g. `Lst: ILazyUniqueList<TObject>`
      // -> $FA == `TICONDIR` $00FA). The record id is therefore SUSPECT for
      // a LOCAL. Trust it only when the live bytes are consistent with it;
      // detect the contradiction that proves a collision and recover the
      // live reference type instead of emitting a confidently-wrong record
      // (which `.FieldName` would then navigate into garbage). The guard is
      // principled, NOT the refuted blind slot-check: it fires ONLY when the
      // resolved record's FIRST member is a sub-pointer scalar (1-2 bytes at
      // offset 0 -- so a genuine instance's leading bytes CANNOT be a
      // pointer) yet the live slot holds a valid double-indirect reference
      // (slot -> [slot], both readable). A real scalar-first record can't
      // present that, so suppression never steals a legitimate record.
      // See DPT.Rsm.Format.md §6.36.
      var IsRefCollision: Boolean := False;
      var SlotPtr: UIntPtr := 0;
      if IsLocal and (RecClsIdx >= 0) and
         (LocalsReader.Classes[RecClsIdx].Members.Count > 0) and
         (LocalsReader.Classes[RecClsIdx].Members[0].Offset = 0) and
         (LocalsReader.Classes[RecClsIdx].Members[0].Size >= 1) and
         (LocalsReader.Classes[RecClsIdx].Members[0].Size <= 2) then
      begin
        if TargetIs32Bit then
        begin
          if Length(RawBytes) >= 4 then
            SlotPtr := PCardinal(@RawBytes[0])^;
        end
        else if Length(RawBytes) >= 8 then
          SlotPtr := UIntPtr(PUInt64(@RawBytes[0])^);
        if (SlotPtr <> 0) and (ReadTargetPointer(Pointer(SlotPtr)) <> 0) then
          IsRefCollision := True;
      end;

      if IsRefCollision then
      begin
        var RefDesc: String;
        if TryRecoverReferenceType(SlotPtr, RefDesc) then
        begin
          AValue := RefDesc;
          AType  := 'object';
          Result := True;
          Exit;
        end;
        // Provably a collision but the implementor couldn't be named.
        // Decline with a precise hint -- never emit the bogus record.
        AHint := Format('"%s" is a reference-typed local whose declared type ' +
          'is not recoverable from the .rsm (the compact stack-local type id ' +
          'collided into record %s -- see Format.md §6.36); the live slot at ' +
          '%x is an object/interface reference. Use type=object or read_memory.',
          [AName, RecTypeName, SlotPtr]);
        Exit;
      end;

      AValue := Format('record %s (use .FieldName to inspect fields)', [RecTypeName]);
      AType  := 'record';
      Result := True;
      Exit;
    end;
  end;

  // All auto-detect paths declined. Populate a context-aware hint
  // so the MCP layer can surface a helpful message instead of an
  // opaque "Failed to evaluate". The two common shapes we recognise:
  //   * value is all-zero -> probably a nil class pointer that the
  //     class-pointer probe declined (nil is ambiguous between
  //     "nil object" and "Integer 0"). Suggest type=object.
  //   * non-zero value with no usable type info -> the field exists
  //     but its type wasn't recorded in the RSM Format-A registry
  //     and the value doesn't dereference cleanly. Suggest the
  //     usual primitive types.
  // Pfad 2 (§6.20 R6-R9): lift the nil-refusal for record-field
  // primitive/enum slots that carry no RSM type metadata. The five
  // refuted investigation rounds in Format.md §6.20 established that
  // TFW's strict-private record fields (the canonical case being
  // TAd.Land: TLandTyp) are NOT structurally bound to their type --
  // such a member resolves with Member.TypeIdx = PrimitiveTypeId =
  // PointerTargetTypeIdx all zero, so every auto-detect path above
  // declines and the value bytes (0 = ordinal of the first enum
  // element) look exactly like a nil pointer. The old behaviour
  // emitted the misleading "nil class pointer" hint here.
  //
  // Discrimination rule: refuse with that hint ONLY when the member
  // could genuinely be a class reference --
  //   (a) its TypeIdx resolves to a class in FClasses, OR
  //   (b) the terminal segment was reached through a class-hop (the
  //       member is a field slot in a live class instance and nil is a
  //       legitimate nil object).
  // For a terminal member reached through the record-hop branch it is
  // inline record data, never a nil-able class slot, so we surface the
  // raw bytes as a plain int. That doesn't recover the enum NAME (the
  // encoding still doesn't bind TAd.Land -> TLandTyp -- see §6.24 for
  // the future heuristic option), but it replaces the confusing error
  // with the usable ordinal the user can interpret manually.
  if (AType = '') and DottedTerminalIsRecordField and
     (Member.PointerTargetTypeIdx = 0) and
     (not TerminalMemberResolvesToClass(Member.TypeIdx)) then
  begin
    if Formatters.TryGetValue('int', Formatter) and
       Formatter(RawBytes, Addr, FieldKnownSize, AValue) then
    begin
      AType  := 'int';
      Result := True;
      Exit;
    end;
  end;

  if AType = '' then
    AHint := BuildAutoDetectHint(AName, RawBytes, Addr)
  // Explicit but unsupported type literal (e.g. type=foo): no formatter
  // matched and the auto-detect paths were all gated off by the non-empty
  // AType. Name the allowed set rather than failing opaquely -- also for a
  // dotted name, whose walk seeded the hint for a name that cannot be
  // navigated: the name may be fine, it is the type that is not.
  else
  begin
    var UnusedFmt: TEvaluateFormatter;
    if not Formatters.TryGetValue(LowerCase(AType), UnusedFmt) then
      AHint := Format(
        'Unsupported type "%s". Allowed: int, uint, int64, uint64, string, ansistring, ' +
        'widestring, shortstring, char, ansichar, bool, single, double, extended, extended80, ' +
        'real48, currency, object, guid; set on a variable of a set type.', [AType]);
  end;
end;

function TVariableEvaluator.BuildAutoDetectHint(const AName: String;
  const ARawBytes: TBytes; AAddr: Pointer): String;
// Generates a one-line hint for the auto-detect-declined failure class:
// the walk LOCATED the field (bytes were read) but no formatter could be
// inferred from the RSM type metadata. Beyond naming the "type=" args to
// retry, it includes the resolved bytes (LE) and -- when known -- the
// field address, so the caller has the data inline: it can read_memory
// there for the full value (e.g. a ShortString longer than 8 bytes) or
// just retry with an explicit type=, without re-deriving the address.
var
  PtrVal  : UIntPtr;
  HexBytes: String;
  AddrStr : String;
  I       : Integer;
begin
  Result := '';
  if Length(ARawBytes) < TargetPointerSize then Exit;

  HexBytes := '';
  for I := 0 to Length(ARawBytes) - 1 do
    HexBytes := HexBytes + IntToHex(ARawBytes[I], 2) + ' ';
  HexBytes := Trim(HexBytes);

  AddrStr := '';
  if Assigned(AAddr) then
    AddrStr := Format(' at address %s (read_memory there for the full value)',
      [IntToHex(NativeUInt(AAddr), TargetPointerSize * 2)]);

  PtrVal := 0;
  Move(ARawBytes[0], PtrVal, TargetPointerSize);
  if PtrVal = 0 then
    // Keep the literal substrings 'nil pointer' and 'type=object' --
    // Test.DPT.Rsm.TypeIndex.TestVariablesOfForeignTypesLive asserts on
    // them (a nil variable of a procedural type).
    Result := Format(
      '%s holds 0 (nil pointer or zero-valued primitive); auto-detection ' +
      'cannot pick a formatter for nil. Resolved bytes (LE): %s%s. ' +
      'Retry with type=object (class reference), type=int, or type=string.',
      [AName, HexBytes, AddrStr])
  else
    Result := Format(
      '%s could not be auto-typed (no RSM type metadata for this field). ' +
      'Resolved bytes (LE): %s%s. Retry with an explicit type= ' +
      '(shortstring, int, uint, int64, uint64, double, object, string, guid).',
      [AName, HexBytes, AddrStr]);
end;

function TVariableEvaluator.BuildUnresolvedHint(const AName: String): String;
// Hint for the OTHER failure class: nothing was read because the name /
// field could not be resolved. Points the caller at the right next tool
// per the failure shape -- a dotted path is a navigation failure (verify
// each field name; the first segment must be an object/record), a bare
// name is an unknown-symbol failure (get_locals / Unit.VarName). Both
// note the raw read_memory fallback. Names only tools that actually
// exist on the server (no read_global_variable); addresses come from
// get_registers / get_stack_trace / evaluate <obj> type=object.
begin
  if AName.Contains('.') then
    Result := Format(
      'Could not navigate "%s". Verify each field name exists on the ' +
      'resolved type (call get_locals for the valid first-segment / local ' +
      'names); the first segment must be an object reference (pointers are ' +
      'dereferenced) or a record (navigated inline). For raw inspection, ' +
      'get the base address from get_registers (EBP/RBP + the bp_offset ' +
      'from get_locals) or evaluate the first segment with type=object ' +
      '("@ <hex addr>"), then read_memory.', [AName])
  else
    Result := Format(
      'Unknown variable "%s". Call get_locals for in-scope local names, or ' +
      'qualify a global as Unit.VarName. When no symbols are available, use ' +
      'get_stack_slots / get_stack_memory, or get_registers + read_memory.',
      [AName]);
end;

function TVariableEvaluator.TryProbeClassPointer(const ARawBytes: TBytes;
  out AFormatted: String): Boolean;
// Treats the first TargetPointerSize bytes as a class-instance
// pointer, dereferences to a candidate VMT slot, and only succeeds
// when ReadClassNameFromVMT yields a real class name (i.e. the
// pointer truly points at a class instance whose VMT layout matches
// Delphi's). Used by the dotted-walk terminal fallback to recover
// the "object" formatter when Format-A linking didn't populate the
// terminal Member's TypeIdx -- the same situation that defeats
// auto-detection of class-typed fields whose declared type lives in
// another unit (TFW: Self.FESAutoUpdate, VCL: Self.FNotification).
var
  PtrVal   : UIntPtr;
  VMTPtr   : UIntPtr;
  ClassName: String;
begin
  Result := False;
  AFormatted := '';
  if Length(ARawBytes) < TargetPointerSize then Exit;
  PtrVal := 0;
  Move(ARawBytes[0], PtrVal, TargetPointerSize);
  // Nil class pointers are ambiguous (could also be an uninitialized
  // primitive). Decline so the caller falls through to the record-
  // terminal hint / the explicit "Failed to evaluate" path -- the
  // user can still get the value with an explicit type=object.
  if PtrVal = 0 then Exit;
  VMTPtr := ReadTargetPointer(Pointer(PtrVal));
  if VMTPtr = 0 then Exit;
  if not ReadClassNameFromVMT(VMTPtr, ClassName) then Exit;
  AFormatted := ClassName + ' @ ' +
                Format('%.*x', [TargetPointerSize * 2, PtrVal]);
  Result := True;
end;

/// <summary>
///   The class of captured variables (<c>...$ActRec</c>) that the type
///   index <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> stands for, as an index into the
///   reader's classes; -1 for any other type.
/// </summary>
function TVariableEvaluator.ClosureClassOf(ASourceFileIdx: Integer; ATypeIdx: UInt32): Integer;
var
  Desc: TRsmTypeDescription;
begin
  Result := -1;
  if (ATypeIdx = 0) or not Assigned(LocalsReader) then Exit;
  Desc := LocalsReader.DescribeUnitType(ASourceFileIdx, ATypeIdx);
  if (Desc.StructIdx >= 0) and (LocalsReader.Classes[Desc.StructIdx].Kind = skClass) and
     RsmIsClosureClassName(LocalsReader.Classes[Desc.StructIdx].Name) then
    Result := Desc.StructIdx;
end;

/// <summary>
///   True when <paramref name="AAddress"/> is an instance of a class of
///   captured variables in the paused program: the class it names itself
///   as is one. The local <c>__frame</c> holds such an instance only once
///   the routine's first statements have run; on the routine's first line
///   it is whatever the stack had there.
/// </summary>
function TVariableEvaluator.IsClosureInstance(AAddress: UIntPtr): Boolean;
var
  RuntimeName: String;
begin
  Result := (AAddress <> 0) and ReadRuntimeClassName(AAddress, RuntimeName) and
    RsmIsClosureClassName(RuntimeName);
end;

/// <summary>
///   True when the reference in <paramref name="ARawBytes"/> -- the bytes
///   of a local that is typed with a class of captured variables -- is an
///   instance of such a class in the paused program (IsClosureInstance).
/// </summary>
function TVariableEvaluator.HoldsClosureInstance(const ARawBytes: TBytes): Boolean;
var
  Reference: UIntPtr;
begin
  Result := False;
  if Length(ARawBytes) < TargetPointerSize then Exit;
  if TargetPointerSize = SizeOf(Cardinal) then
    Reference := PCardinal(@ARawBytes[0])^
  else
    Reference := UIntPtr(PUInt64(@ARawBytes[0])^);
  Result := IsClosureInstance(Reference);
end;

/// <summary>
///   The list of a paused routine's variables: its locals
///   <paramref name="ALocals"/> together with the variables anonymous
///   methods captured, which are no locals but fields of an instance of a
///   class of captured variables (DPT.Rsm.Format.md, "Classes of captured
///   variables").
///   The instances are those the locals <c>__frame</c> (in the routine
///   that creates the anonymous method) and <c>Self</c> (in its body)
///   refer to, and from there those of the enclosing routines, reached
///   through the field that is typed with such a class. An instance two
///   ways lead to is listed once, under the shorter way. Every field of an
///   instance is an entry (<c>Captured</c>, with the way to the instance
///   in <c>CapturedIn</c>, its offset there and the bytes read from it),
///   except the fields that only link an instance to the enclosing one.
///   Two captured inline variables of one name are two entries.
///   A parameter that <c>__frame</c> has a field for is a captured
///   parameter: the routine copies it into the instance on entry and works
///   with the copy, so its entry is the field and the local is left out.
///   A local that is no parameter stays, also beside a field of its name:
///   that is an inline variable of another block.
///   A reference that is not an instance of such a class in the paused
///   program (IsClosureInstance) contributes nothing.
/// </summary>
function TVariableEvaluator.WithCapturedVariables(const ALocals: TArray<TLocalVar>): TArray<TLocalVar>;
const
  FrameLocalNames: array[0..1] of String = (ClosureFrameLocal, 'Self');
  // The reference that keeps the enclosing instance alive.
  ParentLifeField = '___ParentLife';
  MaxInstances    = 16;
  ReadSize        = 8;
type
  TInstance = record
    Address: UIntPtr;
    ClsIdx : Integer;
    Path   : String;
  end;
var
  Count    : Integer;
  FrameIdx : Integer;
  Instances: array[0..MaxInstances - 1] of TInstance;
  Loc      : TLocalVar;
  Member   : TRsmClassMember;
  ResultList: IList<TLocalVar>;

  procedure AddInstance(AAddress: UIntPtr; AClsIdx: Integer; const APath: String);
  begin
    if Count >= MaxInstances then Exit;
    for var K: Integer := 0 to Count - 1 do
      if Instances[K].Address = AAddress then Exit;
    if not IsClosureInstance(AAddress) then Exit;
    Instances[Count].Address := AAddress;
    Instances[Count].ClsIdx := AClsIdx;
    Instances[Count].Path := APath;
    Inc(Count);
  end;

  function ReferenceIn(const ARawBytes: TBytes): UIntPtr;
  begin
    Result := 0;
    if Length(ARawBytes) < TargetPointerSize then Exit;
    if TargetPointerSize = SizeOf(Cardinal) then
      Result := PCardinal(@ARawBytes[0])^
    else
      Result := UIntPtr(PUInt64(@ARawBytes[0])^);
  end;

  function IsLink(AClsIdx: Integer; const AMember: TRsmClassMember): Boolean;
  // The field that leads to the instance of the enclosing routine, and
  // the reference beside it that keeps that instance alive.
  begin
    Result := ClosureClassOf(AMember.SourceFileIdx, AMember.UnitTypeIdx) >= 0;
    if Result or not SameIdentifier(AMember.Name, ParentLifeField) then Exit;
    for var K: Integer := 0 to LocalsReader.Classes[AClsIdx].Members.Count - 1 do
      if ClosureClassOf(LocalsReader.Classes[AClsIdx].Members[K].SourceFileIdx,
           LocalsReader.Classes[AClsIdx].Members[K].UnitTypeIdx) >= 0 then
        Exit(True);
  end;

  function FrameHasField(const AName: String): Boolean;
  begin
    Result := False;
    if FrameIdx < 0 then Exit;
    for var K: Integer := 0 to LocalsReader.Classes[Instances[FrameIdx].ClsIdx].Members.Count - 1 do
      if SameIdentifier(LocalsReader.Classes[Instances[FrameIdx].ClsIdx].Members[K].Name, AName) and
         not IsLink(Instances[FrameIdx].ClsIdx, LocalsReader.Classes[Instances[FrameIdx].ClsIdx].Members[K]) then
        Exit(True);
  end;

begin
  Result := ALocals;
  if (Length(ALocals) = 0) or not Assigned(LocalsReader) then Exit;

  Count := 0;
  FrameIdx := -1;
  for var FrameLocal: String in FrameLocalNames do
    for var I: Integer := 0 to High(ALocals) do
      if SameIdentifier(ALocals[I].Name, FrameLocal) then
      begin
        if ALocals[I].TypeOrigin <> tioUnknown then
        begin
          var ClsIdx: Integer := ClosureClassOf(ALocals[I].TypeSourceFileIdx, ALocals[I].TypeIdx);
          if ClsIdx >= 0 then
          begin
            AddInstance(ReferenceIn(ALocals[I].RawBytes), ClsIdx, ALocals[I].Name);
            if SameIdentifier(FrameLocal, ClosureFrameLocal) and (Count > 0) then
              FrameIdx := Count - 1;
          end;
        end;
        Break;
      end;
  if Count = 0 then Exit;

  // The instances of the enclosing routines, nearest first.
  var Next: Integer := 0;
  while Next < Count do
  begin
    for var M: Integer := 0 to LocalsReader.Classes[Instances[Next].ClsIdx].Members.Count - 1 do
    begin
      Member := LocalsReader.Classes[Instances[Next].ClsIdx].Members[M];
      var LinkedIdx: Integer := ClosureClassOf(Member.SourceFileIdx, Member.UnitTypeIdx);
      if LinkedIdx >= 0 then
        AddInstance(ReadTargetPointer(Pointer(Instances[Next].Address + Member.Offset)), LinkedIdx,
          Instances[Next].Path + '.' + Member.Name);
    end;
    Inc(Next);
  end;

  ResultList := Collections.NewPlainList<TLocalVar>;
  for var I: Integer := 0 to High(ALocals) do
    if not ((ALocals[I].Kind in [lkRegister, lkStackParam]) and FrameHasField(ALocals[I].Name)) then
      ResultList.Add(ALocals[I]);
  for var I: Integer := 0 to Count - 1 do
    for var M: Integer := 0 to LocalsReader.Classes[Instances[I].ClsIdx].Members.Count - 1 do
    begin
      Member := LocalsReader.Classes[Instances[I].ClsIdx].Members[M];
      if IsLink(Instances[I].ClsIdx, Member) then Continue;
      Loc := Default(TLocalVar);
      Loc.Name := Member.Name;
      Loc.Captured := True;
      Loc.CapturedIn := Instances[I].Path;
      Loc.FieldOffset := Member.Offset;
      Loc.RawBytes := ReadProcessMemory(Pointer(Instances[I].Address + Member.Offset), ReadSize);
      Loc.TypeIdx := Member.UnitTypeIdx;
      Loc.TypeSourceFileIdx := Member.SourceFileIdx;
      if Member.UnitTypeIdx <> 0 then
        Loc.TypeOrigin := LocalsReader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx, Loc.TypeName);
      ResultList.Add(Loc);
    end;
  Result := ResultList.AsArray;
end;

/// <summary>
///   True, with <paramref name="AHint"/> set, when <paramref name="ALocals"/>
///   -- the locals as a name is resolved against them (TDebugger.GetLocals)
///   -- has more than one inline variable called <paramref name="AName"/>:
///   different blocks of the routine each declare one. Where the TD32
///   information records the blocks, GetLocals has left only the one the
///   name stands for; several are left when the blocks are not known --
///   the .rsm does not say which part of a routine's code an inline
///   variable belongs to -- or when the paused line is in the scope of
///   none of them: in front of all, or behind one and in front of the
///   next. The hint names each with its type and frame offset.
///   Locals of one name that the .rsm does not mark as inline variables
///   are the exception variables of several handlers (<c>on E: ...</c>).
///   Neither file records the code of a handler; the name is left to the
///   first of them, as before (DPT.Rsm.Format.md §6.86).
/// </summary>
function TVariableEvaluator.NamesSeveralLocals(const ALocals: TArray<TLocalVar>; const AName: String;
  out AHint: String): Boolean;
var
  AllAhead   : Boolean;
  BlocksKnown: Boolean;
  Count      : Integer;
  Described  : String;
  TypeName   : String;
begin
  AHint := '';
  Count := 0;
  Described := '';
  BlocksKnown := True;
  AllAhead := True;
  for var I: Integer := 0 to High(ALocals) do
  begin
    if not (ALocals[I].BlockScoped and SameIdentifier(ALocals[I].Name, AName)) then Continue;
    Inc(Count);
    if ALocals[I].BlockScope = lbsNoBlock then
      BlocksKnown := False;
    if ALocals[I].BlockScope <> lbsBefore then
      AllAhead := False;
    TypeName := ALocals[I].TypeName;
    if TypeName = '' then
      TypeName := 'unknown type';
    if Described <> '' then
      Described := Described + ', ';
    Described := Described + Format('%s at bp offset %d', [TypeName, ALocals[I].BpOffset]);
  end;
  Result := Count > 1;
  if not Result then Exit;
  AHint := Format('"%s" names %d local variables (%s). They are inline variables of one name from ' +
    'different blocks, ', [AName, Count, Described]);
  if BlocksKnown and AllAhead then
    AHint := AHint + 'and the paused line is in front of all of those blocks: none of them is ' +
      'declared yet.'
  else if BlocksKnown then
    AHint := AHint + 'and the paused line is outside all of those blocks: each of them is out of ' +
      'scope or not declared yet.'
  else
    AHint := AHint + 'and the .rsm does not say which block a line belongs to (the TD32 information ' +
      'of a .tds file, or of the executable itself, does; none is at hand for these variables).';
  AHint := AHint + ' get_locals lists them with their bytes.';
end;

/// <summary>
///   What a reader of the value of <paramref name="ALocal"/> has to know
///   when the paused line is outside the scope of that inline variable;
///   empty when it is in scope or no scope is known. The variable is read
///   all the same -- it is the only one of its name.
/// </summary>
function TVariableEvaluator.OutOfScopeNote(const ALocal: TLocalVar): String;
begin
  case ALocal.BlockScope of
    lbsBefore:
      Result := Format('"%s" is an inline variable, and the paused line is in front of its declaration: ' +
        'the value is what its storage holds, not one the program gave it.', [ALocal.Name]);
    lbsAfter:
      Result := Format('"%s" is an inline variable, and the paused line is behind the end of its block: ' +
        'it is out of scope, and the value is the one it had last.', [ALocal.Name]);
  else
    Result := '';
  end;
end;

/// <summary>
///   The field <paramref name="AField"/> the class
///   <paramref name="AClsIdx"/> declares itself; the fields of its
///   ancestors do not count.
/// </summary>
function TVariableEvaluator.OwnFieldOf(AClsIdx: Integer; const AField: String;
  out AMember: TRsmClassMember): Boolean;
begin
  Result := False;
  AMember := Default(TRsmClassMember);
  for var K: Integer := 0 to LocalsReader.Classes[AClsIdx].Members.Count - 1 do
    if SameIdentifier(LocalsReader.Classes[AClsIdx].Members[K].Name, AField) then
    begin
      AMember := LocalsReader.Classes[AClsIdx].Members[K];
      Exit(True);
    end;
end;

/// <summary>
///   The object an anonymous method captured, seen from its body.
///   <paramref name="ABodyClsIdx"/> is the class of captured variables
///   the body's <c>Self</c> is an instance of. The object of the method
///   the anonymous method is declared in is the field <c>Self</c> of that
///   class, or of the class of an enclosing body, which the field typed
///   with that body's class (<c>___Parent</c>) leads to.
///   <paramref name="AObjectField"/> is that field,
///   <paramref name="APrefix"/> the chain to the instance that has it,
///   beginning with <paramref name="ASelfName"/>, the name of the body's
///   local, and <paramref name="ALinkOffsets"/> the offsets of the fields
///   that chain goes through. False when no instance on the way has such
///   a field: the anonymous method captured no object.
/// </summary>
function TVariableEvaluator.FindCapturedObject(ABodyClsIdx: Integer; const ASelfName: String;
  out APrefix: String; out AObjectField: TRsmClassMember; out ALinkOffsets: TArray<UInt32>): Boolean;
const
  MaxFrameDepth = 8;
var
  CandIdx   : Integer;
  CurClsIdx : Integer;
  Member    : TRsmClassMember;
  NextClsIdx: Integer;
begin
  Result := False;
  APrefix := ASelfName;
  ALinkOffsets := nil;
  CurClsIdx := ABodyClsIdx;
  for var Depth: Integer := 1 to MaxFrameDepth do
  begin
    if OwnFieldOf(CurClsIdx, SelfLocalName, AObjectField) then
      Exit(True);
    NextClsIdx := -1;
    for var M: Integer := 0 to LocalsReader.Classes[CurClsIdx].Members.Count - 1 do
    begin
      Member := LocalsReader.Classes[CurClsIdx].Members[M];
      CandIdx := ClosureClassOf(Member.SourceFileIdx, Member.UnitTypeIdx);
      if (CandIdx >= 0) and (CandIdx <> CurClsIdx) then
      begin
        NextClsIdx := CandIdx;
        APrefix := APrefix + '.' + Member.Name;
        ALinkOffsets := ALinkOffsets + [Member.Offset];
        Break;
      end;
    end;
    if NextClsIdx < 0 then Break;
    CurClsIdx := NextClsIdx;
  end;
end;

/// <summary>
///   Rewrites a name that begins with <c>Self</c> in the body of an
///   anonymous method into the field chain that reads what the source
///   means by it. The body's own <c>Self</c> is the instance of the class
///   of captured variables (<c>...$ActRec</c>); the object of the method
///   the anonymous method is declared in is a captured variable called
///   <c>Self</c>: a field of that instance, or of the instance of an
///   enclosing body, which the field typed with that body's class
///   (<c>___Parent</c>) leads to. In the source <c>Self</c> is the object,
///   so here <c>Self</c> alone becomes the chain to that field and
///   <c>Self.X</c> the member <c>X</c> behind it.
///   One case stays what the symbol file says: a field that the class of
///   the body's instance declares and the class of the object does not
///   have is read from the instance (<c>Self.LCsLocal</c>,
///   <c>Self.___Parent</c>, and <c>Self.Self.X</c>, the chain written
///   out). A name both classes have is the member of the object; the
///   captured variable is reached by its name alone.
///   An anonymous method that does not use the object captures none, and
///   one in a routine that is no method has none to capture: the name is
///   not rewritten, <c>Self</c> stays the instance. A field behind it
///   that the instance does not have is declined, with
///   <paramref name="AHint"/> naming the reason.
///   <paramref name="ALocalIdx"/> is the routine's local the name begins
///   with, -1 when it has none.
/// </summary>
function TVariableEvaluator.TryRewriteBodySelf(const ALocals: TArray<TLocalVar>; const AName: String;
  ALocalIdx: Integer; out ARewritten: String; out AHint: String): Boolean;
var
  BodyClsIdx : Integer;
  Desc       : TRsmTypeDescription;
  Ignored    : TRsmClassMember;
  Links      : TArray<UInt32>;
  NextDot    : Integer;
  ObjectField: TRsmClassMember;
  Prefix     : String;
  Rest       : String;
  Seg        : String;
  SegInBody  : Boolean;
begin
  Result := False;
  ARewritten := '';
  AHint := '';
  if not Assigned(LocalsReader) then Exit;
  if (ALocalIdx < 0) or (ALocalIdx > High(ALocals)) then Exit;
  if not SameIdentifier(ALocals[ALocalIdx].Name, SelfLocalName) then Exit;
  if ALocals[ALocalIdx].TypeOrigin = tioUnknown then Exit;
  BodyClsIdx := ClosureClassOf(ALocals[ALocalIdx].TypeSourceFileIdx, ALocals[ALocalIdx].TypeIdx);
  if BodyClsIdx < 0 then Exit;
  if not HoldsClosureInstance(ALocals[ALocalIdx].RawBytes) then Exit;

  // The name is "Self" or "Self.<Seg>[.<more>]".
  Rest := AName.Substring(Length(SelfLocalName));
  Seg := '';
  if Rest <> '' then
  begin
    Seg := Rest.Substring(1);
    NextDot := Seg.IndexOf('.');
    if NextDot >= 0 then
      Seg := Seg.Substring(0, NextDot);
  end;
  SegInBody := (Seg <> '') and OwnFieldOf(BodyClsIdx, Seg, Ignored);

  if not FindCapturedObject(BodyClsIdx, ALocals[ALocalIdx].Name, Prefix, ObjectField, Links) then
  begin
    if (Seg <> '') and not SegInBody then
      AHint := Format('In the body of an anonymous method "Self" is the instance of the class of ' +
        'captured variables (%s), and that class has no field "%s". The anonymous method captured no ' +
        'object: its code does not use the object of the method it is declared in, or it is declared ' +
        'in a routine that is no method.', [LocalsReader.Classes[BodyClsIdx].Name, Seg]);
    Exit;
  end;

  if SegInBody then
  begin
    // A field of the instance: it is the member of the object only when
    // the class of the object has one of that name as well.
    if ObjectField.UnitTypeIdx = 0 then Exit;
    Desc := LocalsReader.DescribeUnitType(ObjectField.SourceFileIdx, ObjectField.UnitTypeIdx);
    if (Desc.StructIdx < 0) or
       not LocalsReader.FindClassMember(Desc.StructIdx, Seg, Ignored) then
      Exit;
  end;
  ARewritten := Prefix + '.' + ObjectField.Name + Rest;
  Result := True;
end;

/// <summary>
///   Rewrites a name whose first identifier is a member of the object of
///   the paused method into that member written behind <c>Self</c>. In a
///   method the source lets a name be a member of the object:
///   <c>FCount</c> for <c>Self.FCount</c>. The caller asks this for a
///   name that is no local, parameter or captured variable of the routine
///   and before it looks for a variable of a unit, which is the order of
///   the source.
///   The class the routine has its <c>Self</c> declared with decides, with
///   its ancestors. That is the class the method belongs to, not the class
///   of the object the method runs for: a member only a descendant
///   declares is no name in the method's source either. A record with
///   methods is such a class as well. The ancestors are those the
///   definitions of the classes name (TRsmReader.DeclaredClassChain). A
///   name is a member when one of these classes declares a field or a
///   property of that name (TRsmClassInfo.Properties, from the type
///   definitions), or when the object has a property of that name in its
///   runtime type information that the class or one of its ancestors
///   declares (the first class of the chain bounds the search; a record
///   has no such information and a search bound by its name finds
///   nothing).
///   In the body of an anonymous method <c>Self</c> is the instance of
///   the class of captured variables; the class that decides is the one
///   the captured object is declared with (FindCapturedObject). A body
///   that captured no object has no such names, and neither has a routine
///   without <c>Self</c> or a class method, whose <c>Self</c> is declared
///   with no class.
///   <paramref name="ARewritten"/> is <c>Self.</c> in front of the name;
///   evaluating it takes the way every name written with <c>Self</c>
///   takes, including the rewrites for a body and for a captured
///   <c>Self</c>.
/// </summary>
function TVariableEvaluator.TryRewriteMemberOfSelf(const ALocals: TArray<TLocalVar>; const AName: String;
  out ARewritten: String): Boolean;
var
  BodyClsIdx : Integer;
  Chain      : TArray<Integer>;
  Found      : Boolean;
  Ignored    : TRsmClassMember;
  IgnoredProp: TRsmClassProperty;
  Links      : TArray<UInt32>;
  ObjectField: TRsmClassMember;
  ObjPtr     : UIntPtr;
  Prefix     : String;
  RGetterAddr: UIntPtr;
  RFieldOfs  : UInt32;
  RIsField   : Boolean;
  RIsStr     : Boolean;
  RPrimId    : UInt16;
  Seg        : String;
  SelfIdx    : Integer;
  SrcIdx     : Integer;
  TypeIdx    : UInt32;
begin
  Result := False;
  ARewritten := '';
  if not Assigned(LocalsReader) then Exit;
  SelfIdx := -1;
  for var I: Integer := 0 to High(ALocals) do
    if SameIdentifier(ALocals[I].Name, SelfLocalName) then
    begin
      SelfIdx := I;
      Break;
    end;
  if SelfIdx < 0 then Exit;

  // The object, and the type it is declared with.
  ObjPtr := 0;
  if Length(ALocals[SelfIdx].RawBytes) >= TargetPointerSize then
    Move(ALocals[SelfIdx].RawBytes[0], ObjPtr, TargetPointerSize);
  SrcIdx := ALocals[SelfIdx].TypeSourceFileIdx;
  TypeIdx := ALocals[SelfIdx].TypeIdx;
  BodyClsIdx := ClosureClassOf(SrcIdx, TypeIdx);
  if BodyClsIdx >= 0 then
  begin
    if not IsClosureInstance(ObjPtr) then Exit;
    if not FindCapturedObject(BodyClsIdx, ALocals[SelfIdx].Name, Prefix, ObjectField, Links) then Exit;
    for var L: Integer := 0 to High(Links) do
      ObjPtr := ReadTargetPointer(Pointer(ObjPtr + Links[L]));
    ObjPtr := ReadTargetPointer(Pointer(ObjPtr + ObjectField.Offset));
    SrcIdx := ObjectField.SourceFileIdx;
    TypeIdx := ObjectField.UnitTypeIdx;
  end;

  Seg := AName;
  if Seg.IndexOf('.') > 0 then
    Seg := Seg.Substring(0, Seg.IndexOf('.'));
  Found := False;
  Chain := LocalsReader.DeclaredClassChain(SrcIdx, TypeIdx);
  for var C: Integer := 0 to High(Chain) do
    if OwnFieldOf(Chain[C], Seg, Ignored) then
    begin
      Found := True;
      Break;
    end;
  if not Found then
    for var C: Integer := 0 to High(Chain) do
      if LocalsReader.FindOwnProperty(Chain[C], Seg, IgnoredProp) then
      begin
        Found := True;
        Break;
      end;
  // The runtime type information names a class as the struct is named,
  // also the instance of a generic class.
  if (not Found) and (Length(Chain) > 0) then
    Found := TryResolveRttiProperty(ObjPtr, Seg, RIsField, RFieldOfs, RGetterAddr, RIsStr, RPrimId,
      LocalsReader.Classes[Chain[0]].Name);
  if not Found then Exit;
  ARewritten := ALocals[SelfIdx].Name + '.' + AName;
  Result := True;
end;

/// <summary>
///   Rewrites a name whose first identifier is a variable an anonymous
///   method captured into the field chain that reads it. Such a variable
///   is a field of the class of captured variables (<c>...$ActRec</c>): the
///   routine that creates the anonymous method holds an instance in its
///   local <c>__frame</c>, and the body of the anonymous method has the
///   instance as <c>Self</c>. The variables of an enclosing routine are
///   reached through the field that is typed with that routine's class of
///   captured variables (<c>___Parent</c>); a type is always followed in
///   the numbering of the unit its record stands in.
///   <paramref name="ALocalIdx"/> is the routine's local of the name, -1
///   when it has none. A parameter of the name is a captured parameter:
///   the routine copies it into the instance on entry and works with the
///   copy from then on, so the field is the variable and the parameter a
///   value that is no longer written. Only a field of the class of
///   <c>__frame</c> itself, and only once the instance exists
///   (IsClosureInstance), takes precedence over it.
///   A local of the name that is no parameter is another variable: an
///   inline variable of a block whose namesake in another block was
///   captured. The captured one has no block in the debug information;
///   that of the local decides where it is known
///   (<c>TLocalVar.BlockScope</c>): inside it the name is the local and
///   is not rewritten, in front of it the local is not declared yet and
///   the name is the captured variable. Otherwise -- behind the block, or
///   without TD32 information -- nothing says which of the two the line
///   belongs to: the name is not rewritten and <paramref name="AHint"/>
///   names both.
///   Two inline variables of one name that two blocks of a routine declare
///   are two fields of one name in that class, and nothing in the symbol
///   file says which block a line belongs to. Such a name -- written alone
///   or behind <c>__frame</c> / <c>Self</c> -- is not rewritten;
///   <paramref name="AHint"/> then names the fields, and the caller must
///   not read any of them.
/// </summary>
function TVariableEvaluator.TryRewriteCapturedVariable(const ALocals: TArray<TLocalVar>;
  const AName: String; ALocalIdx: Integer; out ARewritten: String;
  out AHint: String): Boolean;
const
  MaxFrameDepth = 8;

  function FieldsNamed(AClsIdx: Integer; const AField: String; out ACount: Integer): String;
  // The fields of the class AClsIdx that are called AField, each as
  // "<type> at offset <n>".
  var
    Desc    : TRsmTypeDescription;
    Field   : TRsmClassMember;
    TypeName: String;
  begin
    ACount := 0;
    Result := '';
    for var K: Integer := 0 to LocalsReader.Classes[AClsIdx].Members.Count - 1 do
    begin
      Field := LocalsReader.Classes[AClsIdx].Members[K];
      if not SameIdentifier(Field.Name, AField) then Continue;
      Inc(ACount);
      TypeName := '';
      if Field.UnitTypeIdx <> 0 then
      begin
        Desc := LocalsReader.DescribeUnitType(Field.SourceFileIdx, Field.UnitTypeIdx);
        TypeName := Desc.TypeName;
      end;
      if TypeName = '' then
        TypeName := 'unknown type';
      if Result <> '' then
        Result := Result + ', ';
      Result := Result + Format('%s at offset %d', [TypeName, Integer(Field.Offset)]);
    end;
  end;

  function NamesSeveralFields(AClsIdx: Integer; const AField: String): Boolean;
  // True, with AHint set, when the class AClsIdx has more than one field
  // called AField.
  var
    Count : Integer;
    Fields: String;
  begin
    Fields := FieldsNamed(AClsIdx, AField, Count);
    Result := Count > 1;
    if Result then
      AHint := Format('"%s" names %d variables that anonymous methods of this routine captured ' +
        '(%s). They are inline variables of one name from different blocks, and the symbol ' +
        'file does not say which block a line belongs to.', [AField, Count, Fields]);
  end;

  procedure HintLocalAndFields(AClsIdx: Integer; const AField, AFrameLocal: String);
  // The name is a local that is no parameter, and a field of the class
  // AClsIdx of the routine's own instance as well.
  var
    Count    : Integer;
    Fields   : String;
    LocalType: String;
  begin
    Fields := FieldsNamed(AClsIdx, AField, Count);
    LocalType := ALocals[ALocalIdx].TypeName;
    if LocalType = '' then
      LocalType := 'unknown type';
    AHint := Format('"%s" names a local variable (%s) and a variable that an anonymous method of ' +
      'this routine captured (%s). They are inline variables of one name from different blocks, ' +
      'and the symbol file does not say which block a line belongs to. %s.%s reads the captured ' +
      'one; get_locals lists both with their bytes.', [AField, LocalType, Fields, AFrameLocal, AField]);
  end;

  function ChainNamesSeveralFields(AClsIdx: Integer; const AChain: String): Boolean;
  // Follows the field chain AChain (".A.B") from the class of captured
  // variables AClsIdx for as long as it stays within such classes.
  var
    ClsIdx : Integer;
    Found  : Boolean;
    NextIdx: Integer;
  begin
    Result := False;
    if AClsIdx < 0 then Exit;
    ClsIdx := AClsIdx;
    for var Seg: String in AChain.Split(['.'], TStringSplitOptions.ExcludeEmpty) do
    begin
      if NamesSeveralFields(ClsIdx, Seg) then Exit(True);
      Found := False;
      NextIdx := -1;
      for var K: Integer := 0 to LocalsReader.Classes[ClsIdx].Members.Count - 1 do
        if SameIdentifier(LocalsReader.Classes[ClsIdx].Members[K].Name, Seg) then
        begin
          Found := True;
          NextIdx := ClosureClassOf(LocalsReader.Classes[ClsIdx].Members[K].SourceFileIdx,
            LocalsReader.Classes[ClsIdx].Members[K].UnitTypeIdx);
          Break;
        end;
      if (not Found) or (NextIdx < 0) then Exit;
      ClsIdx := NextIdx;
    end;
  end;

const
  FrameLocalNames: array[0..1] of String = (ClosureFrameLocal, 'Self');
var
  CandIdx    : Integer;
  CurClsIdx  : Integer;
  Depth      : Integer;
  FirstDot   : Integer;
  FrameLocal : String;
  I, M       : Integer;
  LocalIsParameter: Boolean;
  LocalOfThatName : Boolean;
  Member     : TRsmClassMember;
  NextClsIdx : Integer;
  Prefix     : String;
  Rest       : String;
  TargetField: String;
begin
  Result := False;
  ARewritten := '';
  AHint := '';
  if (AName = '') or not Assigned(LocalsReader) then Exit;
  LocalOfThatName := (ALocalIdx >= 0) and (ALocalIdx <= High(ALocals));
  LocalIsParameter := LocalOfThatName and (ALocals[ALocalIdx].Kind in [lkRegister, lkStackParam]);
  FirstDot := AName.IndexOf('.');
  if FirstDot > 0 then
  begin
    TargetField := AName.Substring(0, FirstDot);
    Rest := AName.Substring(FirstDot);
  end
  else
  begin
    TargetField := AName;
    Rest := '';
  end;
  if TargetField = '' then Exit;

  // The chain written out from the instance itself: __frame.X, Self.X.
  if Rest <> '' then
    for FrameLocal in FrameLocalNames do
      if SameIdentifier(TargetField, FrameLocal) then
        for I := 0 to High(ALocals) do
          if SameIdentifier(ALocals[I].Name, FrameLocal) and (ALocals[I].TypeOrigin <> tioUnknown) then
          begin
            CurClsIdx := ClosureClassOf(ALocals[I].TypeSourceFileIdx, ALocals[I].TypeIdx);
            if (CurClsIdx >= 0) and ChainNamesSeveralFields(CurClsIdx, Rest) then Exit;
            Break;
          end;

  for FrameLocal in FrameLocalNames do
  begin
    for I := 0 to High(ALocals) do
    begin
      if not SameIdentifier(ALocals[I].Name, FrameLocal) then Continue;
      if ALocals[I].TypeOrigin = tioUnknown then Break;
      CurClsIdx := ClosureClassOf(ALocals[I].TypeSourceFileIdx, ALocals[I].TypeIdx);
      if CurClsIdx < 0 then Break;
      if LocalOfThatName and not HoldsClosureInstance(ALocals[I].RawBytes) then Break;
      Prefix := ALocals[I].Name;
      for Depth := 1 to MaxFrameDepth do
      begin
        for M := 0 to LocalsReader.Classes[CurClsIdx].Members.Count - 1 do
          if SameIdentifier(LocalsReader.Classes[CurClsIdx].Members[M].Name, TargetField) then
          begin
            if LocalOfThatName and not LocalIsParameter then
              case ALocals[ALocalIdx].BlockScope of
                lbsInside:
                  // Paused in the block of the local: the name is the local.
                  Exit;
                lbsBefore:
                  // The local is not declared yet: the name is the captured
                  // variable.
                  ;
              else
                HintLocalAndFields(CurClsIdx, TargetField, Prefix);
                Exit;
              end;
            if NamesSeveralFields(CurClsIdx, TargetField) or
               ChainNamesSeveralFields(ClosureClassOf(LocalsReader.Classes[CurClsIdx].Members[M].SourceFileIdx,
                 LocalsReader.Classes[CurClsIdx].Members[M].UnitTypeIdx), Rest) then
              Exit;
            ARewritten := Prefix + '.' + LocalsReader.Classes[CurClsIdx].Members[M].Name + Rest;
            Exit(True);
          end;
        if LocalOfThatName then Break;
        NextClsIdx := -1;
        for M := 0 to LocalsReader.Classes[CurClsIdx].Members.Count - 1 do
        begin
          Member := LocalsReader.Classes[CurClsIdx].Members[M];
          CandIdx := ClosureClassOf(Member.SourceFileIdx, Member.UnitTypeIdx);
          if (CandIdx >= 0) and (CandIdx <> CurClsIdx) then
          begin
            NextClsIdx := CandIdx;
            Prefix := Prefix + '.' + Member.Name;
            Break;
          end;
        end;
        if NextClsIdx < 0 then Break;
        CurClsIdx := NextClsIdx;
      end;
      Break;
    end;
    // A local of the name gives way to a field of __frame only.
    if LocalOfThatName then Break;
  end;
end;

/// <summary>
///   Formatter for a value by the definition of its type
///   (DPT.Rsm.Format.md, type definitions of a unit): the tag says what
///   kind of type it is, the size how wide the value is, the lower bound
///   of an ordinal type whether it is signed and the format byte of a
///   floating-point type which one it is. <paramref name="AWidth"/> is
///   the width of an integer, Boolean or character type (0 when the
///   formatter needs none), <paramref name="ASigned"/> tells whether an
///   integer type has negative values: one of one or two bytes is then
///   sign-extended, one of four or eight has the unsigned formatter
///   otherwise. "set" for a set, which EvaluateVariable shows by the
///   elements of its type (TryFormatSet). Empty for a type no formatter
///   reads by its definition alone: an enumeration, a pointer, a class,
///   a record and an array.
/// </summary>
function TVariableEvaluator.FormatterForTypeDef(const ADef: TRsmTypeDef; out AWidth: Integer;
  out ASigned: Boolean): String;
begin
  Result := '';
  AWidth := 0;
  ASigned := False;
  case ADef.Tag of
    TRsmTypeDefTag.BOOLEAN_RANGE:
    begin
      Result := 'bool';
      AWidth := Integer(ADef.Size);
    end;
    TRsmTypeDefTag.CHAR_RANGE:
    begin
      Result := 'ansichar';
      AWidth := 1;
    end;
    TRsmTypeDefTag.WIDECHAR_RANGE:
    begin
      Result := 'char';
      AWidth := 2;
    end;
    TRsmTypeDefTag.INTEGER_RANGE, TRsmTypeDefTag.INT64_RANGE:
    begin
      // The tag names the type the bounds are of, the size what is stored.
      // A type without a negative value is unsigned; in four and in eight
      // bytes that decides how the value reads (a Cardinal above
      // High(Integer)), in fewer the integer formatter reads the width.
      ASigned := ADef.MinValue < 0;
      if ADef.Size = 8 then
      begin
        if ASigned then
          Result := 'int64'
        else
          Result := 'uint64';
      end
      else
      begin
        if ASigned or (ADef.Size < 4) then
          Result := 'int'
        else
          Result := 'uint';
        AWidth := Integer(ADef.Size);
      end;
    end;
    TRsmTypeDefTag.FLOAT:
      case ADef.FloatKind of
        TRsmFloatKind.REAL48:   Result := 'real48';
        TRsmFloatKind.SINGLE:   Result := 'single';
        TRsmFloatKind.DOUBLE:   Result := 'double';
        TRsmFloatKind.EXTENDED: Result := 'extended';
        // Comp is a 64-bit integer the floating-point unit counts with.
        TRsmFloatKind.COMP:     Result := 'int64';
        TRsmFloatKind.CURRENCY: Result := 'currency';
      end;
    TRsmTypeDefTag.SET_TYPE:
      Result := 'set';
    TRsmTypeDefTag.SHORT_STRING:
      Result := 'shortstring';
    TRsmTypeDefTag.ANSI_STRING:
      Result := 'ansistring';
    TRsmTypeDefTag.WIDE_STRING:
      Result := 'widestring';
    TRsmTypeDefTag.UNICODE_STRING:
      Result := 'string';
  end;
end;

/// <summary>
///   The value of the set type <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> as it is written in source:
///   <c>[scRed, scBlue..scBlack]</c>. The definition of the set type says
///   how many bytes the value has, which element its first bit stands for
///   and what its element type is (TRsmReader.TryGetSetType); the bytes
///   are those of <paramref name="ARawBytes"/> when the set fits in them
///   and are read at <paramref name="AAddr"/> otherwise. An element is
///   written as its type has it: by its name for an enumeration,
///   <c>False</c> / <c>True</c>, a character quoted or by its code, a
///   number. A value the element type has no name for -- one between the
///   elements of an enumeration with given values -- is written as its
///   number. <paramref name="ASetSize"/> is the size of the set, 0 when
///   the type is no set.
/// </summary>
function TVariableEvaluator.TryFormatSet(ASourceFileIdx: Integer; ATypeIdx: UInt32; const ARawBytes: TBytes;
  AAddr: Pointer; out ASetSize: Integer; out AValue: String): Boolean;
var
  Bytes: TBytes;
  Info : TRsmSetTypeInfo;
begin
  Result := False;
  AValue := '';
  ASetSize := 0;
  if not Assigned(LocalsReader) or not LocalsReader.TryGetSetType(ASourceFileIdx, ATypeIdx, Info) then Exit;
  ASetSize := Info.Size;
  if Info.Size <= Length(ARawBytes) then
    Bytes := Copy(ARawBytes, 0, Info.Size)
  else if AAddr <> nil then
    Bytes := ReadProcessMemory(AAddr, Info.Size);
  if Length(Bytes) < Info.Size then Exit;
  AValue := FormatSetElements(Bytes, Info.FirstOrdinal,
    function(AOrdinal: Integer): String
    var
      Name: String;
    begin
      Result := IntToStr(AOrdinal);
      case Info.ElementTag of
        TRsmTypeDefTag.ENUMERATION:
          if LocalsReader.TryGetEnumElementName(Info.ElementSourceFileIdx, Info.ElementTypeIdx, AOrdinal, Name) then
            Result := Name;
        TRsmTypeDefTag.BOOLEAN_RANGE:
          if AOrdinal = 0 then
            Result := 'False'
          else if AOrdinal = 1 then
            Result := 'True';
        TRsmTypeDefTag.CHAR_RANGE:
          Result := CharCodeLiteral(Word(AOrdinal), True);
      end;
    end);
  Result := True;
end;

/// <summary>
///   Formatter for a value whose type is the index
///   <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/>: the index is followed to the
///   definition of the type in the unit that declares it
///   (TRsmReader.TryGetTypeDef), and that definition decides
///   (FormatterForTypeDef). The name of the type decides nothing: another
///   unit can declare a record TDate or a string type AnsiString. One
///   record has a formatter of its own, the 16 bytes of TGUID, and a
///   record carries nothing but its name to tell it by. An index that
///   leads to no definition gives no formatter: there is no list of
///   built-in type names to fall back on.
/// </summary>
function TVariableEvaluator.FormatterForUnitType(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  out AWidth: Integer; out ASigned: Boolean): String;
var
  Def     : TRsmTypeDef;
  DefUnit : Integer;
  TypeName: String;
begin
  Result := '';
  AWidth := 0;
  ASigned := False;
  if (ATypeIdx = 0) or (not Assigned(LocalsReader)) then Exit;
  if not LocalsReader.TryGetTypeDef(ASourceFileIdx, ATypeIdx, DefUnit, Def) then Exit;
  Result := FormatterForTypeDef(Def, AWidth, ASigned);
  if (Result = '') and (Def.Tag = TRsmTypeDefTag.RECORD_TYPE) and (Def.Size = SizeOf(TGUID)) then
  begin
    LocalsReader.ResolveUnitTypeIndex(ASourceFileIdx, ATypeIdx, TypeName);
    if SameText(TypeName, 'TGUID') then
      Result := 'guid';
  end;
end;

/// <summary>
///   Resolution order for omitted <c>type</c> arguments:
///   <list type="number">
///     <item>Dotted-terminal field: by the type index of the field in the
///       numbering of the unit that declares it -- an enum of that unit's
///       tables, else the definition of the type
///       (FormatterForUnitType). A member without a type index is a
///       property the run-time type information resolved and the type
///       definitions do not declare, and has the primitive type id of
///       that.</item>
///     <item>Dotted-terminal field whose TypeIdx resolves to a class
///       -> <c>"object"</c>.</item>
///     <item>Whole-name local: by the definition of its type when the
///       type index was resolved in the routine's unit
///       (FormatterForUnitType), otherwise its TypeIdx as a primitive id;
///       then an enum or a class of the routine's unit.</item>
///     <item>Whole-name unit-level variable (AUnitVar, the declaration the
///       paused routine's unit binds the name to): the same, in the
///       numbering of the unit that declares the variable.</item>
///   </list>
///   A type index is followed to the declaration of its type; the type
///   registry of the whole file is asked with the raw number only while
///   that fails. Returns an empty string when nothing matches.
/// </summary>
function TVariableEvaluator.AutoDetectFormatterName(AIsLocal: Boolean;
  AMatchedLocalTypeIdx: UInt32; AMatchedLocalOrigin: TRsmTypeIndexOrigin;
  AMatchedLocalSourceFileIdx: Integer;
  AUnitVarKnown: Boolean; const AUnitVar: TRsmUnitVariable;
  const AMember: TRsmClassMember): String;

  function ClassLookup(ATypeIdx: UInt32; AUseRegistry: Boolean): String;
  // Returns 'object' when ATypeIdx resolves to a class in FClasses,
  // empty otherwise. AUseRegistry switches between the registry-id
  // lookup (for the 2-byte form globals carry) and the file-offset
  // lookup (for the form Member.TypeIdx carries).
  var
    ClsIdx: Integer;
  begin
    Result := '';
    if (ATypeIdx = 0) or (not Assigned(LocalsReader)) then Exit;
    if AUseRegistry then
      ClsIdx := LocalsReader.FindClassIdxByRsmTypeId(ATypeIdx)
    else
      ClsIdx := LocalsReader.FindStructByTypeIdx(ATypeIdx);
    if (ClsIdx >= 0) and (LocalsReader.Classes[ClsIdx].Kind = skClass) then
      Result := 'object';
  end;

  function DeclaredClassLookup(ASourceFileIdx: Integer; ATypeIdx: UInt32): String;
  // Returns 'object' when the type index ATypeIdx of the unit
  // ASourceFileIdx is a class. The index is followed to the declaration
  // of the type (TRsmReader.DescribeUnitType), and that answer is final.
  // Only an index that cannot be followed there is looked up as a raw
  // number in the registry of the whole file (ClassLookup), where it can
  // meet another unit's type.
  var
    Desc: TRsmTypeDescription;
  begin
    Result := '';
    if (ATypeIdx = 0) or (not Assigned(LocalsReader)) then Exit;
    Desc := LocalsReader.DescribeUnitType(ASourceFileIdx, ATypeIdx);
    if not Desc.Located then
      Exit(ClassLookup(ATypeIdx, True));
    if (Desc.StructIdx >= 0) and (LocalsReader.Classes[Desc.StructIdx].Kind = skClass) then
      Result := 'object';
  end;

  function UnitEnumLookup(ASourceFileIdx: Integer; ATypeIdx: UInt32; out ADecided: Boolean): String;
  // Returns 'enum' when the type index ATypeIdx of the unit
  // ASourceFileIdx is an enumerated type by that unit's own tables
  // (TRsmReader.ClassifyEnumTypeIndex), and stashes unit and index for
  // the 'enum' formatter. ADecided tells whether those tables could
  // answer at all. There is no other source: a type index means another
  // type in every unit, so no table of the whole file can be asked with
  // it (the former file-wide enum tables answered for a foreign type in
  // nearly every case they were consulted with a unit's index).
  begin
    Result := '';
    ADecided := False;
    if (ASourceFileIdx < 0) or (ATypeIdx = 0) or (not Assigned(LocalsReader)) then Exit;
    case LocalsReader.ClassifyEnumTypeIndex(ASourceFileIdx, ATypeIdx) of
      eaEnum:
      begin
        LastEnumTypeId := ATypeIdx;
        LastEnumSourceFileIdx := ASourceFileIdx;
        Result := 'enum';
        ADecided := True;
      end;
      eaNotEnum:
        ADecided := True;
    end;
  end;

var
  Decided     : Boolean;
  DummySigned : Boolean;
  DummyWidth  : Integer;
  GlobOrigin  : TRsmTypeIndexOrigin;
  GlobTypeIdx : UInt32;
  GlobTypeName: String;
begin
  Result := '';
  // Path 1: terminal field. Its type index, in the numbering of the unit
  // that declares the field, decides first: when that unit's tables know
  // the type as an enum, it is one. Then the definition of the type.
  if AMember.UnitTypeIdx <> 0 then
  begin
    Result := UnitEnumLookup(AMember.SourceFileIdx, AMember.UnitTypeIdx, Decided);
    if Result <> '' then Exit;
    Result := FormatterForUnitType(AMember.SourceFileIdx, AMember.UnitTypeIdx, DummyWidth, DummySigned);
    if Result <> '' then Exit;
  end
  // A member without a type index is not a field of a type definition
  // but a property the run-time type information resolved
  // (TryResolveRttiProperty) and the type definitions do not declare
  // (RttiPropertyMember); its primitive type id is keyed like the fixed
  // table of Path 3.
  else if AMember.PrimitiveTypeId <> 0 then
  begin
    if PrimitiveTypeFormatters.TryGetValue(AMember.PrimitiveTypeId, Result) then
      Exit;
  end;
  // Path 2: terminal class-typed field.
  Result := ClassLookup(AMember.TypeIdx, False);
  if Result <> '' then Exit;
  // Path 3: whole-name local. The local's encoded TypeIdx is the
  // 2-byte RSM id; try the primitive table, the enum registry,
  // then the class registry.
  if AIsLocal and (AMatchedLocalTypeIdx <> 0) then
  begin
    // The index counts through the types of the routine's unit
    // (TRsmReader.ResolveProcTypeIndex). When it was resolved there, the
    // definition of the type decides, be it imported or declared in the
    // unit -- the same number means another type in every unit. The
    // fixed table below is the import order of one particular program
    // (Integer first, string second, ...) and is only consulted while
    // the index could not be resolved.
    if AMatchedLocalOrigin <> tioUnknown then
    begin
      Result := FormatterForUnitType(AMatchedLocalSourceFileIdx, AMatchedLocalTypeIdx, DummyWidth, DummySigned);
      if Result <> '' then Exit;
    end
    else if PrimitiveTypeFormatters.TryGetValue(UInt16(AMatchedLocalTypeIdx), Result) then
      Exit;
    // Enum: by the tables of the routine's unit.
    Result := UnitEnumLookup(AMatchedLocalSourceFileIdx, AMatchedLocalTypeIdx, Decided);
    if Result <> '' then Exit;
    Result := DeclaredClassLookup(AMatchedLocalSourceFileIdx, AMatchedLocalTypeIdx);
    if Result <> '' then Exit;
  end;
  // Path 4: whole-name unit-level variable. Its type index is as local to
  // the unit that declares it as a local's is to the routine's, so the
  // same order applies: the definition of the type first, the fixed table
  // only while the index could not be resolved, then the enum and class
  // lookups. Which declaration the name means was settled by the caller
  // (ResolveUnitVariable); a name only the .map knows has no type here.
  if (not AIsLocal) and AUnitVarKnown and Assigned(LocalsReader) then
  begin
    GlobTypeIdx := AUnitVar.TypeIdx;
    GlobOrigin := LocalsReader.ResolveUnitTypeIndex(AUnitVar.SourceFileIdx, GlobTypeIdx,
      GlobTypeName);
    if GlobTypeIdx <> 0 then
    begin
      if GlobOrigin <> tioUnknown then
      begin
        Result := FormatterForUnitType(AUnitVar.SourceFileIdx, GlobTypeIdx, DummyWidth, DummySigned);
        if Result <> '' then Exit;
      end
      else if PrimitiveTypeFormatters.TryGetValue(UInt16(GlobTypeIdx), Result) then
        Exit;
      if GlobOrigin <> tioUnknown then
      begin
        Result := UnitEnumLookup(AUnitVar.SourceFileIdx, GlobTypeIdx, Decided);
        if Result <> '' then Exit;
      end;
      Result := DeclaredClassLookup(AUnitVar.SourceFileIdx, GlobTypeIdx);
    end;
  end;
end;

end.
