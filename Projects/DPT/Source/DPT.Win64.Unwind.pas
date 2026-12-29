// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Win64.Unwind;

// The frame of a routine of a 64-bit image, taken from the unwind
// information the image carries for every routine, whatever the
// compiler options (the exception directory: one RUNTIME_FUNCTION per
// routine, each pointing to an UNWIND_INFO with the steps of the
// prologue, which may be none). It says how many
// registers the prologue pushes, how much it allocates, whether it sets
// a frame pointer, and at which code offset each of these steps is done
// -- so the slot of the return address is known at every address of the
// routine, with or without a frame pointer and inside the prologue too.

interface

uses

  System.SysUtils;

type

  /// <summary>
  ///   Reads ASize bytes at AAddress of the process the image is loaded
  ///   in; fewer, or none, where the memory cannot be read.
  /// </summary>
  TWin64ReadMemory = reference to function(AAddress: UInt64; ASize: Cardinal): TBytes;

  /// <summary>
  ///   The registers an unwind step reads and restores, numbered as the
  ///   processor encodes them: 0 = RAX, 1 = RCX, 2 = RDX, 3 = RBX,
  ///   4 = RSP, 5 = RBP, 6 = RSI, 7 = RDI, 8..15 = R8..R15.
  /// </summary>
  TWin64Registers = record
  const
    RSP = 4;
    RBP = 5;
  var
    Rip: UInt64;
    Gpr: array[0..15] of UInt64;
  end;

  /// <summary>
  ///   The frame of the routine a thread is in.
  /// </summary>
  TWin64Frame = record
    /// Address of the routine's first instruction.
    RoutineStart: UInt64;
    /// Address of the slot the return address is in.
    ReturnSlot  : UInt64;
    /// Where RSP stands once the prologue is through: the lowest address
    /// of the frame, and what a frame pointer the prologue sets is equal
    /// to (less its distance, which is 0 in compiled Pascal).
    Bottom      : UInt64;
    /// Bytes the prologue allocates below the registers it pushes.
    AllocSize   : Cardinal;
  end;

  /// <summary>
  ///   The unwind information of one loaded 64-bit image.
  /// </summary>
  TWin64UnwindTable = class
  private
    FEntries  : TBytes;
    FImageBase: UInt64;
    FLoaded   : Boolean;
    FRead     : TWin64ReadMemory;
    function  FindEntry(ARva: Cardinal; out ABegin, AUnwindInfo: Cardinal): Boolean;
    procedure Load;
    function  ReadQword(AAddress: UInt64): UInt64;
  public
    constructor Create(AImageBase: UInt64; const ARead: TWin64ReadMemory);
    function Unwind(var ARegisters: TWin64Registers; out AFrame: TWin64Frame): Boolean;
  end;

implementation

const
  RuntimeFunctionSize = 12;

  // Unwind operation codes (the low four bits of a slot's second byte).
  UWOP_PUSH_NONVOL     = 0;
  UWOP_ALLOC_LARGE     = 1;
  UWOP_ALLOC_SMALL     = 2;
  UWOP_SET_FPREG       = 3;
  UWOP_SAVE_NONVOL     = 4;
  UWOP_SAVE_NONVOL_FAR = 5;
  UWOP_SAVE_XMM128     = 8;
  UWOP_SAVE_XMM128_FAR = 9;

{ TWin64UnwindTable }

constructor TWin64UnwindTable.Create(AImageBase: UInt64; const ARead: TWin64ReadMemory);
begin
  inherited Create;
  FImageBase := AImageBase;
  FRead := ARead;
end;

/// <summary>
///   Reads the exception directory of the image: the table of
///   RUNTIME_FUNCTION entries (begin, end, unwind information; each a
///   32-bit offset from the image base), sorted by the begin address. It
///   is the fourth data directory of the PE32+ optional header.
/// </summary>
procedure TWin64UnwindTable.Load;
const
  PeOffsetAt          = $3C;
  OptionalHeaderAt    = 24;
  // PE32+: the data directories begin 112 bytes into the optional header.
  ExceptionDirectoryAt = OptionalHeaderAt + 112 + 3 * 8;
var
  Dir   : TBytes;
  Header: TBytes;
begin
  FLoaded := True;
  Header := FRead(FImageBase, PeOffsetAt + 4);
  if Length(Header) < PeOffsetAt + 4 then
    Exit;
  Dir := FRead(FImageBase + PCardinal(@Header[PeOffsetAt])^ + ExceptionDirectoryAt, 8);
  if Length(Dir) < 8 then
    Exit;
  FEntries := FRead(FImageBase + PCardinal(@Dir[0])^, PCardinal(@Dir[4])^);
end;

/// <summary>
///   The entry of the routine the image offset ARva lies in: the offset
///   of its first instruction and that of its unwind information. False
///   where no routine of the table covers the offset.
/// </summary>
function TWin64UnwindTable.FindEntry(ARva: Cardinal; out ABegin, AUnwindInfo: Cardinal): Boolean;
var
  Entry: PCardinal;
  Hi   : Integer;
  Lo   : Integer;
  Mid  : Integer;
begin
  if not FLoaded then
    Load;
  // The last entry that begins at or below the offset.
  Lo := 0;
  Hi := Length(FEntries) div RuntimeFunctionSize - 1;
  while Lo <= Hi do
  begin
    Mid := (Lo + Hi) shr 1;
    if PCardinal(@FEntries[Mid * RuntimeFunctionSize])^ <= ARva then
      Lo := Mid + 1
    else
      Hi := Mid - 1;
  end;
  if Hi < 0 then
    Exit(False);
  Entry := PCardinal(@FEntries[Hi * RuntimeFunctionSize]);
  ABegin := Entry^;
  Inc(Entry);
  Result := ARva < Entry^;
  Inc(Entry);
  AUnwindInfo := Entry^;
end;

function TWin64UnwindTable.ReadQword(AAddress: UInt64): UInt64;
var
  Bytes: TBytes;
begin
  Bytes := FRead(AAddress, SizeOf(UInt64));
  if Length(Bytes) = SizeOf(UInt64) then
    Result := PUInt64(@Bytes[0])^
  else
    Result := 0;
end;

/// <summary>
///   Takes the frame of the routine ARegisters.Rip lies in off the stack:
///   afterwards the registers are those of its caller right behind the
///   call -- Rip the return address, RSP above the slot it was in, and
///   every register the routine had pushed as the caller left it. AFrame
///   describes the frame that was taken off.
///   <para>The steps of the prologue are listed in the unwind information
///   from the last to the first, each with the code offset behind which
///   it is done; only those the thread has passed are undone, so the
///   result holds inside the prologue as well. Where a frame pointer has
///   been set, RSP is taken from it. A register the prologue saves with
///   a store instead of a push is read back from the slot, whose offset
///   counts from RSP behind the prologue or, once set, from the frame
///   pointer less its distance. The XMM registers a prologue saves are
///   not kept here.</para>
///   <para>False where the table has no routine at that address, or its
///   unwind information is of another version than 1, continues in that
///   of another routine or has a step this unit does not know; the
///   registers are unchanged then.</para>
///   <para>Not handled: a thread paused inside an epilogue, behind the
///   instruction that gives the frame back. The unwind information does
///   not describe the epilogue; the system recognises it by its
///   instructions.</para>
/// </summary>
function TWin64UnwindTable.Unwind(var ARegisters: TWin64Registers; out AFrame: TWin64Frame): Boolean;
const
  ChainedFlag = $04 shl 3;
  VersionMask = $07;
var
  BeginRva   : Cardinal;
  Code       : Byte;
  CodeCount  : Integer;
  CodeOffset : Cardinal;
  Depth      : UInt64;
  FrameBase  : UInt64;
  FrameOffset: Cardinal;
  FrameReg   : Byte;
  I          : Integer;
  Info       : TBytes;
  InfoRva    : Cardinal;
  OpInfo     : Byte;
  Passed     : Boolean;
  Regs       : TWin64Registers;
  Rsp        : UInt64;
  Size       : Cardinal;
  Slots      : Integer;

  /// The slots a step takes in the unwind information: one, and one or
  /// two more where a size or an offset follows. 0 for a step that is
  /// not known.
  function SlotsOfStep(ACode, AOpInfo: Byte): Integer;
  begin
    case ACode of
      UWOP_PUSH_NONVOL, UWOP_ALLOC_SMALL, UWOP_SET_FPREG:
        Result := 1;
      UWOP_ALLOC_LARGE:
        if AOpInfo = 0 then Result := 2 else Result := 3;
      UWOP_SAVE_NONVOL, UWOP_SAVE_XMM128:
        Result := 2;
      UWOP_SAVE_NONVOL_FAR, UWOP_SAVE_XMM128_FAR:
        Result := 3;
    else
      Result := 0;
    end;
  end;

begin
  AFrame := Default(TWin64Frame);
  if (ARegisters.Rip < FImageBase) or (ARegisters.Rip - FImageBase > High(Cardinal)) then
    Exit(False);
  if not FindEntry(Cardinal(ARegisters.Rip - FImageBase), BeginRva, InfoRva) then
    Exit(False);
  Info := FRead(FImageBase + InfoRva, 4);
  if (Length(Info) < 4) or ((Info[0] and VersionMask) <> 1) or ((Info[0] and ChainedFlag) <> 0) then
    Exit(False);
  CodeCount := Info[2];
  FrameReg := Info[3] and $0F;
  FrameOffset := (Info[3] shr 4) * 16;
  Info := FRead(FImageBase + InfoRva + 4, CodeCount * 2);
  if Length(Info) < CodeCount * 2 then
    Exit(False);

  CodeOffset := Cardinal(ARegisters.Rip - FImageBase) - BeginRva;
  Regs := ARegisters;
  Rsp := Regs.Gpr[TWin64Registers.RSP];
  // Where the offsets of the stored registers count from.
  FrameBase := Rsp;
  I := 0;
  while I < CodeCount do
  begin
    Code := Info[I * 2 + 1] and $0F;
    Slots := SlotsOfStep(Code, Info[I * 2 + 1] shr 4);
    if Slots = 0 then
      Exit(False);
    if (Code = UWOP_SET_FPREG) and (Info[I * 2] <= CodeOffset) then
      FrameBase := Regs.Gpr[FrameReg] - FrameOffset;
    Inc(I, Slots);
  end;
  // What the whole prologue puts between the return address and RSP.
  Depth := 0;
  I := 0;
  while I < CodeCount do
  begin
    Passed := Info[I * 2] <= CodeOffset;
    Code := Info[I * 2 + 1] and $0F;
    OpInfo := Info[I * 2 + 1] shr 4;
    case Code of
      UWOP_PUSH_NONVOL:
        begin
          Inc(Depth, 8);
          if Passed then
          begin
            Regs.Gpr[OpInfo] := ReadQword(Rsp);
            Inc(Rsp, 8);
          end;
        end;
      UWOP_ALLOC_LARGE, UWOP_ALLOC_SMALL:
        begin
          if Code = UWOP_ALLOC_SMALL then
            Size := OpInfo * 8 + 8
          else if OpInfo = 0 then
            Size := PWord(@Info[(I + 1) * 2])^ * 8
          else
            Size := PCardinal(@Info[(I + 1) * 2])^;
          Inc(AFrame.AllocSize, Size);
          Inc(Depth, Size);
          if Passed then
            Inc(Rsp, Size);
        end;
      UWOP_SET_FPREG:
        if Passed then
          Rsp := FrameBase;
      UWOP_SAVE_NONVOL:
        if Passed then
          Regs.Gpr[OpInfo] := ReadQword(FrameBase + PWord(@Info[(I + 1) * 2])^ * 8);
      UWOP_SAVE_NONVOL_FAR:
        if Passed then
          Regs.Gpr[OpInfo] := ReadQword(FrameBase + PCardinal(@Info[(I + 1) * 2])^);
    end;
    Inc(I, SlotsOfStep(Code, OpInfo));
  end;
  AFrame.RoutineStart := FImageBase + BeginRva;
  AFrame.ReturnSlot := Rsp;
  AFrame.Bottom := Rsp - Depth;
  Regs.Rip := ReadQword(Rsp);
  Regs.Gpr[TWin64Registers.RSP] := Rsp + 8;
  ARegisters := Regs;
  Result := True;
end;

end.
