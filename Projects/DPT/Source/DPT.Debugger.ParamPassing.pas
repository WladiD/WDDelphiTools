// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Debugger.ParamPassing;

// How the caller of a routine passes its parameters, from what the
// symbol file says of the routine: the records of its parameters, the
// definitions of their types and its calling convention. The record of
// a parameter names the place the body of the routine reads it at. That
// is not always what the caller passes, nor where it arrives:
//
//   * a value too wide for a register is passed as its address, and the
//     routine may copy it into its frame (PassedAsAddress);
//   * before the first instruction of the routine a parameter is in the
//     register or the slot the caller put it in, whatever place of the
//     body its record names (Win32EntryRegisterPosition,
//     TryGetEntrySlot).
//
// DPT.Rsm.Format.md §4.2 has the measurements behind the rules.

interface

uses

  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.TypeDefs;

type

  TParamPassing = class
  private
    FReader: TRsmReader;
    function Is32Bit: Boolean;
    function Win32IsPushed(const AProc: TRsmProc; AIndex: Integer; AHasFrame: Boolean): Boolean;
  public
    constructor Create(AReader: TRsmReader);
    function ArrivesInXmmRegister(const AProc: TRsmProc; AIndex: Integer): Boolean;
    function IsEmptyRecord(const AProc: TRsmProc; const ALocal: TRsmLocal): Boolean;
    function IsPushedByCaller(const ALocal: TRsmLocal; AHasFrame: Boolean): Boolean;
    function PassedAsAddress(const AProc: TRsmProc; AIndex: Integer; out ACopiedByRoutine: Boolean): Boolean;
    function HasForeignConvention(const AProc: TRsmProc): Boolean;
    function HasNoBody(const AProc: TRsmProc): Boolean;
    function ReturnsThroughPointer(const AProc: TRsmProc): Boolean;
    function TryGetEntrySlot(const AProc: TRsmProc; AIndex: Integer; AHasFrame: Boolean;
      out AOffset: Integer): Boolean;
    function Win32EntryRegisterPosition(const AProc: TRsmProc; AIndex: Integer; AHasFrame: Boolean): Byte;
    function Win32PushedWidth(const AProc: TRsmProc; AIndex: Integer): Integer;
    function Win32SlotOrder(const AProc: TRsmProc): TArray<Integer>;
    function Win64EntryPosition(const AProc: TRsmProc; AIndex: Integer): Integer;
  end;

implementation

const
  // Win32: the registers the register convention passes parameters in
  // (EAX, EDX, ECX), and what one pushed slot holds.
  Win32ParamRegisters = 3;
  Win32SlotSize       = 4;
  // The slot a caller pushes its last argument to, counted from the slot
  // below the return address.
  Win32FirstPushedOffset = 8;

/// <summary>
///   AReader is the reader of the symbol file of the target; it is not
///   owned.
/// </summary>
constructor TParamPassing.Create(AReader: TRsmReader);
begin
  inherited Create;
  FReader := AReader;
end;

function TParamPassing.Is32Bit: Boolean;
begin
  Result := not FReader.Scanner.Is64Bit;
end;

/// <summary>
///   Whether the type of ALocal is a record without fields. Nothing is
///   passed for a parameter of such a type by value or as const: it
///   takes no register on Win32 and no position on Win64.
/// </summary>
function TParamPassing.IsEmptyRecord(const AProc: TRsmProc; const ALocal: TRsmLocal): Boolean;
var
  Def    : TRsmTypeDef;
  DefUnit: Integer;
begin
  Result := FReader.TryGetTypeDef(AProc.SourceFileIdx, ALocal.TypeIdx, DefUnit, Def) and
    (Def.Tag = TRsmTypeDefTag.RECORD_TYPE) and (Def.Size = 0);
end;

/// <summary>
///   Win32: whether the parameter record ALocal is that of a parameter
///   the caller pushed: an offset of the caller's slots, +8 and above,
///   in a routine with a frame. That is the classic stack parameter and
///   the one with the form of a parameter the routine stored alike (only
///   a record with a place in memory has an offset). In a routine without
///   a frame such an offset counts from ESP and names a slot of the
///   routine.
/// </summary>
function TParamPassing.IsPushedByCaller(const ALocal: TRsmLocal; AHasFrame: Boolean): Boolean;
begin
  Result := AHasFrame and (ALocal.BpOffset >= Win32FirstPushedOffset);
end;

/// <summary>
///   Whether AProc has one of the calling conventions routines of other
///   languages are called with: cdecl, stdcall or safecall. The compiler
///   passes structured values by other rules under them than under its
///   own conventions, register and pascal:
///   <para>Win32: the caller pushes the last parameter first, so the
///   parameters are in the order they are declared in, the first at the
///   lowest address (under register and pascal the first is pushed first
///   and is at the highest), and it pushes a record and a Variant passed
///   by value whole.</para>
///   <para>Win64: a record and an array of eight bytes are passed as
///   they are, in a register or a slot, where register and pascal pass
///   their address.</para>
/// </summary>
function TParamPassing.HasForeignConvention(const AProc: TRsmProc): Boolean;
begin
  Result := AProc.CallingConvention in [ccCdecl, ccStdCall, ccSafeCall];
end;

/// <summary>
///   Whether AProc is a method without a body (abstract). Its code is a
///   jump to the routine that reports the call, and its parameter records
///   are those of the declaration: a pushed parameter names its slot,
///   counted from the slot below the return address, no other parameter
///   names a place, and the pointer a result is returned through has no
///   record.
/// </summary>
function TParamPassing.HasNoBody(const AProc: TRsmProc): Boolean;
begin
  Result := (AProc.Attributes and TRsmProcAttribute.ABSTRACT) <> 0;
end;

/// <summary>
///   Whether the caller of AProc passes the address the result is to be
///   written to, by the type of the result and the calling convention.
///   A routine with a body has a record for that parameter; this is for
///   the routine that has none (HasNoBody).
///   <para>Under safecall every result goes that way. Otherwise: a long
///   string, a short string, a Variant, an interface and a dynamic
///   array; a method pointer; a record, an object, an array or a set
///   that does not fit a register -- one whose size is none a register
///   has (1, 2, 4 and, on Win64, 8 bytes) or whose value the compiler
///   initialises, finalises or copies by a routine; and on Win64 a
///   Real48, which the processor has no register for there.</para>
/// </summary>
function TParamPassing.ReturnsThroughPointer(const AProc: TRsmProc): Boolean;
var
  Def    : TRsmTypeDef;
  DefUnit: Integer;
  PtrSize: Cardinal;
begin
  Result := False;
  if not FReader.TryGetTypeDef(AProc.SourceFileIdx, AProc.ResultTypeIdx, DefUnit, Def) then Exit;
  if (Def.Tag = TRsmTypeDefTag.GENERIC_INSTANCE) and
     not FReader.Scanner.ReadTypeDef(DefUnit, Def.InstanceNumber, Def) then Exit;
  if Def.Tag = TRsmTypeDefTag.UNTYPED then Exit;
  if AProc.CallingConvention = ccSafeCall then Exit(True);
  if Is32Bit then
    PtrSize := 4
  else
    PtrSize := 8;
  case Def.Tag of
    TRsmTypeDefTag.ANSI_STRING, TRsmTypeDefTag.WIDE_STRING, TRsmTypeDefTag.UNICODE_STRING,
    TRsmTypeDefTag.SHORT_STRING, TRsmTypeDefTag.VARIANT, TRsmTypeDefTag.INTERFACE_TYPE,
    TRsmTypeDefTag.DYNAMIC_ARRAY:
      Result := True;
    TRsmTypeDefTag.PROCEDURAL:
      Result := Def.Size > PtrSize;
    TRsmTypeDefTag.FLOAT:
      Result := (Def.FloatKind = TRsmFloatKind.REAL48) and not Is32Bit;
    TRsmTypeDefTag.RECORD_TYPE, TRsmTypeDefTag.OBJECT_TYPE, TRsmTypeDefTag.ARRAY_TYPE, TRsmTypeDefTag.SET_TYPE:
      Result := not ((Def.Size = 1) or (Def.Size = 2) or (Def.Size = 4) or (Def.Size = PtrSize)) or
        FReader.TypeNeedsFinalization(AProc.SourceFileIdx, AProc.ResultTypeIdx);
  end;
end;

/// <summary>
///   Win32: the position among the parameter registers (0 = EAX, 1 = EDX,
///   2 = ECX) of the parameter AIndex of AProc, counted over the records
///   in front of it. A parameter the caller pushed takes no register
///   (IsPushedByCaller), and neither does a record without fields
///   unless its address is passed (var, out). TRsmLocal.RegParamIdx
///   counts the pushed parameter with the stored form and the empty
///   record (DPT.Rsm.Format.md §6.61).
/// </summary>
function TParamPassing.Win32EntryRegisterPosition(const AProc: TRsmProc; AIndex: Integer; AHasFrame: Boolean): Byte;
var
  L: TRsmLocal;
begin
  Result := 0;
  for var K: Integer := 0 to AIndex - 1 do
  begin
    L := AProc.Locals[K];
    if IsPushedByCaller(L, AHasFrame) then Continue;
    if (not L.ByReference) and IsEmptyRecord(AProc, L) then Continue;
    Inc(Result);
  end;
end;

/// <summary>
///   Win64: the position (0-based) in the argument list of the parameter
///   AIndex of AProc. TRsmLocal.RegParamIdx is the position by the order
///   of the records, which gives a record without fields a position
///   although nothing is passed for it; the parameters counted on from
///   it are one position earlier. A record that names a home slot says
///   the position, of its parameter and of those counted on from it.
///   The pointer for a result stands in front of the declared parameters
///   (under safecall behind them, like one of them). A method without a
///   body has no record for it, so the list was laid out without: where
///   its result goes through a pointer, every parameter behind the first
///   -- Self, which such a method always has -- that is not counted on
///   from a home slot is one position later.
/// </summary>
function TParamPassing.Win64EntryPosition(const AProc: TRsmProc; AIndex: Integer): Integer;
var
  L: TRsmLocal;
begin
  L := AProc.Locals[AIndex];
  Result := L.RegParamIdx;
  if (FReader.Scanner.ByteAt(NativeInt(L.StreamOffset)) = TRsmTag.RESULT_TAG) and
     (AProc.CallingConvention <> ccSafeCall) then Exit;
  if FReader.Scanner.Win64HomeSlotPosition(L) >= 0 then Exit;
  for var K: Integer := AIndex - 1 downto 0 do
  begin
    L := AProc.Locals[K];
    if FReader.Scanner.Win64HomeSlotPosition(L) >= 0 then Exit;
    if (not L.ByReference) and IsEmptyRecord(AProc, L) then
      Dec(Result);
  end;
  if HasNoBody(AProc) and (AIndex > 0) and (AProc.CallingConvention <> ccSafeCall) and
     ReturnsThroughPointer(AProc) then
    Inc(Result);
end;

/// <summary>
///   Win64: whether the caller passes the parameter AIndex of AProc in an
///   XMM register -- a value of a floating-point type the processor
///   computes in one (Single and Double, which Extended is as well on
///   this platform; Comp and Currency are integers).
/// </summary>
function TParamPassing.ArrivesInXmmRegister(const AProc: TRsmProc; AIndex: Integer): Boolean;
var
  Def    : TRsmTypeDef;
  DefUnit: Integer;
begin
  Result := (not AProc.Locals[AIndex].ByReference) and
    FReader.TryGetTypeDef(AProc.SourceFileIdx, AProc.Locals[AIndex].TypeIdx, DefUnit, Def) and
    (Def.Tag = TRsmTypeDefTag.FLOAT) and
    (Def.FloatKind in [TRsmFloatKind.SINGLE, TRsmFloatKind.DOUBLE]);
end;

/// <summary>
///   Whether the caller passes the address of the value for the parameter
///   AIndex of AProc although its record has the tag of a value
///   parameter, and whether the routine makes a copy of the value in its
///   own frame (<paramref name="ACopiedByRoutine"/>), which is what the
///   record of the parameter then names. The record says neither; kind
///   and size of the type's definition do, whether the parameter is
///   <c>const</c> -- its form is not assignable then -- and the calling
///   convention. The caller passes the address of
///   <list type="bullet">
///     <item>a record, an object, a set or an array of more than four
///       bytes, and on Win64 of one of three bytes as well, which a
///       32-bit caller pushes; an instance of a generic record is a
///       record;</item>
///     <item>a Variant;</item>
///     <item>a short string;</item>
///     <item>on Win64 a method pointer, which is two pointers wide;</item>
///     <item>an open array.</item>
///   </list>
///   The routine copies every one of them that is passed by value, and a
///   <c>const</c> short string shorter than the longest. The copy of an
///   open array is not in the frame the record counts in: there the
///   place of the parameter holds the address before and after.
///   <para>Win32, cdecl, stdcall and safecall: a record and a Variant
///   passed by value are pushed whole, and the record of the parameter
///   names the pushed bytes. A set, an array, an object and a short
///   string are passed as their address under these conventions too,
///   and under pascal everything is passed as under register.</para>
///   <para>Win64, cdecl, stdcall and safecall: a record and an array of
///   eight bytes are passed as they are, by value and <c>const</c>.</para>
///   <para>Win64, an object of eight bytes: the routine takes what
///   arrives for the object itself under every convention, and the
///   record of the parameter names the home slot it stores that in.
///   Under cdecl, stdcall and safecall that is what the caller passes.
///   Under register and pascal the caller passes the address, as it
///   does for a record: the routine then computes with the bytes of the
///   address (measured on DebugTarget.EntryParams; the compiler's two
///   sides disagree). The parameter is read as the routine reads it.</para>
/// </summary>
function TParamPassing.PassedAsAddress(const AProc: TRsmProc; AIndex: Integer; out ACopiedByRoutine: Boolean): Boolean;
const
  // The widest structured value a caller passes as it is.
  WidestPassedAsItIs = 4;
  // Win64: a value of this size has no register part of its width.
  OddSize            = 3;
  // The size of ShortString and of string[255].
  LongestShortString = 256;
  // Win64: code and data pointer. (Win32 has no type of this kind and
  // size; its method pointer of eight bytes is pushed.)
  MethodPointer64    = 16;
  // Win64: the width of a register.
  RegisterWidth64    = 8;
var
  ByValue     : Boolean;
  Def         : TRsmTypeDef;
  DefUnit     : Integer;
  Foreign     : Boolean;
  IndexDef    : TRsmTypeDef;
  L           : TRsmLocal;
  PushedWhole : Boolean;
  RegisterWide: Boolean;
  TooWide     : Boolean;
begin
  Result := False;
  L := AProc.Locals[AIndex];
  ByValue := (L.Form and TRsmLocalForm.ASSIGNABLE) <> 0;
  ACopiedByRoutine := ByValue;
  if not FReader.TryGetTypeDef(AProc.SourceFileIdx, L.TypeIdx, DefUnit, Def) then Exit;
  // What an instance of a generic type is -- a record, a class, a
  // dynamic array -- is in the definition the instance has of its own.
  if (Def.Tag = TRsmTypeDefTag.GENERIC_INSTANCE) and
     not FReader.Scanner.ReadTypeDef(DefUnit, Def.InstanceNumber, Def) then Exit;
  // Whether a structured value of this size fits a register or a slot.
  TooWide := (Def.Size > WidestPassedAsItIs) or ((Def.Size = OddSize) and not Is32Bit);
  Foreign := HasForeignConvention(AProc);
  // Win32: the caller of these conventions pushes such a value itself.
  PushedWhole := ByValue and Is32Bit and Foreign;
  // Win64: a value as wide as a register.
  RegisterWide := (not Is32Bit) and (Def.Size = RegisterWidth64);
  case Def.Tag of
    TRsmTypeDefTag.ARRAY_TYPE:
      // An open array has an index type without a value.
      if FReader.Scanner.ReadTypeDef(DefUnit, Def.IndexNumber, IndexDef) and
         (IndexDef.MaxValue < IndexDef.MinValue) then
      begin
        ACopiedByRoutine := False;
        Result := True;
      end
      else
        Result := TooWide and not (RegisterWide and Foreign);
    TRsmTypeDefTag.SET_TYPE:
      Result := TooWide;
    TRsmTypeDefTag.OBJECT_TYPE:
      // The routine reads an object as wide as a register in the place
      // of the parameter under every convention.
      Result := TooWide and not RegisterWide;
    TRsmTypeDefTag.RECORD_TYPE:
      Result := TooWide and not PushedWhole and not (RegisterWide and Foreign);
    TRsmTypeDefTag.VARIANT:
      Result := not PushedWhole;
    TRsmTypeDefTag.SHORT_STRING:
    begin
      ACopiedByRoutine := ACopiedByRoutine or (Def.Size < LongestShortString);
      Result := True;
    end;
    TRsmTypeDefTag.PROCEDURAL:
      Result := Def.Size = MethodPointer64;
  end;
end;

/// <summary>
///   Win32: whether the caller pushes the parameter AIndex of AProc -- its
///   value or its address -- instead of passing it in a register: every
///   parameter of a convention without registers, and under the register
///   convention the one whose record names a slot of the caller and the
///   one that comes behind the three registers.
/// </summary>
function TParamPassing.Win32IsPushed(const AProc: TRsmProc; AIndex: Integer; AHasFrame: Boolean): Boolean;
begin
  Result := (AProc.CallingConvention <> ccRegister) or
    IsPushedByCaller(AProc.Locals[AIndex], AHasFrame) or
    (Win32EntryRegisterPosition(AProc, AIndex, AHasFrame) >= Win32ParamRegisters);
end;

/// <summary>
///   Win32: how many bytes the caller pushes for the parameter AIndex of
///   AProc: one slot for an address -- a parameter passed by reference
///   and one whose value the caller passes the address of
///   (PassedAsAddress) --, and the size of the type, rounded up to whole
///   slots, for a value: 8 for an Int64, a Double and a method pointer,
///   12 for an Extended, and all of a record or Variant that is pushed
///   whole.
/// </summary>
function TParamPassing.Win32PushedWidth(const AProc: TRsmProc; AIndex: Integer): Integer;
var
  Copied: Boolean;
  L     : TRsmLocal;
begin
  L := AProc.Locals[AIndex];
  if L.ByReference or PassedAsAddress(AProc, AIndex, Copied) then
    Result := Win32SlotSize
  else
    Result := (Integer(FReader.TypeSizeOf(AProc.SourceFileIdx, L.TypeIdx)) + Win32SlotSize - 1) and
      not (Win32SlotSize - 1);
end;

/// <summary>
///   Win32: the parameters of AProc -- their indexes in its locals -- in
///   the order of their slots where the caller pushed them, the one at
///   the lowest address first. That is the reverse of the order of the
///   records under the register convention and pascal, whose caller
///   pushes the first parameter first, and the order of the records under
///   cdecl, stdcall and safecall (HasForeignConvention). The record of
///   the pointer a function returns its result through is the last of
///   the parameters in every case; under cdecl and stdcall the pointer
///   is the first argument, at the lowest address.
/// </summary>
function TParamPassing.Win32SlotOrder(const AProc: TRsmProc): TArray<Integer>;
var
  Count : Integer;
  Hidden: Integer;
  Tmp   : Integer;
begin
  SetLength(Result, AProc.Locals.Count);
  Count := 0;
  Hidden := -1;
  for var K: Integer := 0 to AProc.Locals.Count - 1 do
    if AProc.Locals[K].Kind in [lkRegister, lkStackParam] then
    begin
      if FReader.Scanner.ByteAt(NativeInt(AProc.Locals[K].StreamOffset)) = TRsmTag.RESULT_TAG then
        Hidden := Count;
      Result[Count] := K;
      Inc(Count);
    end;
  SetLength(Result, Count);
  if not HasForeignConvention(AProc) then
    for var I: Integer := 0 to Count div 2 - 1 do
    begin
      Tmp := Result[I];
      Result[I] := Result[Count - 1 - I];
      Result[Count - 1 - I] := Tmp;
    end
  else if (Hidden >= 0) and (AProc.CallingConvention <> ccSafeCall) then
  begin
    Tmp := Result[Hidden];
    for var I: Integer := Hidden downto 1 do
      Result[I] := Result[I - 1];
    Result[0] := Tmp;
  end;
end;

/// <summary>
///   Before the first instruction of AProc: the slot the caller passed
///   the parameter AIndex in where the record of the parameter does not
///   name it, as an offset from the slot below the return address. False
///   for a parameter that arrives in a register and for one whose record
///   names the slot (IsPushedByCaller).
///   <para>Such a parameter is one the routine is about to copy or move:
///   its record names the place of the body -- a copy in the frame of a
///   value the caller passed the address of (PassedAsAddress).</para>
///   <para>Win64: every parameter has the slot of its position, 16 + 8 *
///   position; the first four arrive in registers.</para>
///   <para>Win32: the slots are counted from the lowest, +8, in the
///   order of the slots (Win32SlotOrder), each as wide as
///   Win32PushedWidth says. Under the register convention the parameters
///   in the three registers have no slot, and none of them stands below
///   a parameter in question: its address would fit a register, so the
///   three were taken when it was reached, and every parameter declared
///   behind it -- below it -- is pushed as well.</para>
/// </summary>
function TParamPassing.TryGetEntrySlot(const AProc: TRsmProc; AIndex: Integer; AHasFrame: Boolean;
  out AOffset: Integer): Boolean;
const
  Win64ParamRegisters = 4;
  Win64FirstSlot      = 16;
  Win64SlotSize       = 8;
var
  Cur: Integer;
  L  : TRsmLocal;
  Pos: Integer;
begin
  Result := False;
  AOffset := 0;
  L := AProc.Locals[AIndex];
  if not Is32Bit then
  begin
    Pos := Win64EntryPosition(AProc, AIndex);
    Result := Pos >= Win64ParamRegisters;
    if Result then
      AOffset := Win64FirstSlot + Win64SlotSize * Pos;
    Exit;
  end;
  if IsPushedByCaller(L, AHasFrame) or not Win32IsPushed(AProc, AIndex, AHasFrame) then Exit;
  Cur := Win32FirstPushedOffset;
  for var K: Integer in Win32SlotOrder(AProc) do
  begin
    if K = AIndex then
    begin
      AOffset := Cur;
      Exit(True);
    end;
    Inc(Cur, Win32PushedWidth(AProc, K));
  end;
end;

end.
