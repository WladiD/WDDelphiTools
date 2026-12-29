// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Win64.Unwind;

// TWin64UnwindTable against the unwinder of the operating system: for
// every routine of the 64-bit fixture image, and at every step of its
// prologue, taking the frame off the stack must leave the registers
// RtlVirtualUnwind leaves. The image is laid out in a buffer as the
// loader would map it and the stack is a buffer of numbered slots, so
// nothing of the image is run. The same for the image of this test
// program, which is built with other options than the fixture.
//
// Only in the 64-bit test program: the reference is the 64-bit
// unwinder.

interface

uses

  System.SysUtils,

  DUnitX.TestFramework;

type

{$IFDEF CPUX64}
  /// <summary>
  ///   What the unwind information of an image holds: how often each
  ///   kind of prologue step occurs (by its number), how many routines
  ///   set their frame pointer with a distance to RSP, and in how many
  ///   the code right behind the prologue is the epilogue already, as
  ///   the system's unwinder tells from its bytes.
  /// </summary>
  TUnwindCensus = record
    Steps                          : array[0..15] of Integer;
    FramePointersWithDistance      : Integer;
    EpiloguesRightBehindThePrologue: Integer;
  end;
{$ENDIF}

  [TestFixture]
  TWin64UnwindTests = class
{$IFDEF CPUX64}
  private
    procedure CompareWithTheSystemUnwinder(const AImage: TBytes; const AWhat: String;
      out ACensus: TUnwindCensus);
  public
    [Test]
    procedure TestEveryPrologueStepAgainstTheSystemUnwinder;
    [Test]
    procedure TestTheImageOfThisProgramAgainstTheSystemUnwinder;
    [Test]
    procedure TestStepsNotInTheFixtureAgainstTheSystemUnwinder;
    [Test]
    procedure TestAnEpilogueRightBehindThePrologue;
    [Test]
    procedure TestUnknownUnwindInformationIsDeclined;
{$ENDIF}
  end;

implementation

{$IFDEF CPUX64}

uses

  Winapi.Windows,

  System.Classes,
  System.IOUtils,

  DPT.Win64.Unwind;

function RtlVirtualUnwind(AHandlerType: ULONG; AImageBase, AControlPc: UInt64; AFunctionEntry: Pointer;
  AContext: PContext; AHandlerData: PPointer; AEstablisherFrame: PUInt64;
  AContextPointers: Pointer): Pointer; stdcall; external kernel32;

function FixtureImagePath: String;
begin
  Result := ExpandFileName('Projects\DPT\Test\Win64\DebugTarget.exe');
  if not TFile.Exists(Result) then
    Result := ExpandFileName('Win64\DebugTarget.exe');
end;

/// <summary>
///   The image file laid out as the loader maps it: the headers at
///   offset 0 and every section at its virtual address.
/// </summary>
function MapImage(const AFile: TBytes): TBytes;
var
  Optional   : PByte;
  Pe         : PByte;
  RawOffset  : Cardinal;
  RawSize    : Cardinal;
  Section    : PByte;
  VirtualAddr: Cardinal;
begin
  Pe := @AFile[PCardinal(@AFile[$3C])^];
  Optional := Pe + 24;
  SetLength(Result, PCardinal(Optional + 56)^);
  Move(AFile[0], Result[0], PCardinal(Optional + 60)^);
  Section := Optional + PWord(Pe + 20)^;
  for var I: Integer := 0 to PWord(Pe + 6)^ - 1 do
  begin
    VirtualAddr := PCardinal(Section + 12)^;
    RawSize := PCardinal(Section + 16)^;
    RawOffset := PCardinal(Section + 20)^;
    if RawSize > 0 then
      Move(AFile[RawOffset], Result[VirtualAddr], RawSize);
    Inc(Section, 40);
  end;
end;

/// <summary>
///   An image made up for the test: headers with an exception directory,
///   and for each unwind information given one routine of 128 bytes that
///   points to it. A routine begins with the code given for it and is
///   NOPs otherwise.
/// </summary>
function MadeUpImage(const AUnwindInfos, ACode: array of TBytes): TBytes; overload;
const
  PeAt                 = $40;
  ExceptionDirectoryAt = PeAt + 24 + 112 + 3 * 8;
  EntriesAt            = $200;
  InfosAt              = $400;
  InfoRoom             = $40;
  CodeAt               = $1000;
  CodeRoom             = $100;
  RoutineSize          = $80;
  Nop                  = $90;
begin
  SetLength(Result, CodeAt + Length(AUnwindInfos) * CodeRoom);
  FillChar(Result[CodeAt], Length(Result) - CodeAt, Nop);
  PCardinal(@Result[$3C])^ := PeAt;
  PCardinal(@Result[ExceptionDirectoryAt])^ := EntriesAt;
  PCardinal(@Result[ExceptionDirectoryAt + 4])^ := Length(AUnwindInfos) * 12;
  for var I: Integer := 0 to High(AUnwindInfos) do
  begin
    PCardinal(@Result[EntriesAt + I * 12])^ := CodeAt + I * CodeRoom;
    PCardinal(@Result[EntriesAt + I * 12 + 4])^ := CodeAt + I * CodeRoom + RoutineSize;
    PCardinal(@Result[EntriesAt + I * 12 + 8])^ := InfosAt + I * InfoRoom;
    Move(AUnwindInfos[I][0], Result[InfosAt + I * InfoRoom], Length(AUnwindInfos[I]));
    if I <= High(ACode) then
      Move(ACode[I][0], Result[CodeAt + I * CodeRoom], Length(ACode[I]));
  end;
end;

function MadeUpImage(const AUnwindInfos: array of TBytes): TBytes; overload;
begin
  Result := MadeUpImage(AUnwindInfos, []);
end;

function ReadOwnMemory(AAddress: UInt64; ASize: Cardinal): TBytes;
begin
  SetLength(Result, ASize);
  if ASize > 0 then
    Move(Pointer(AAddress)^, Result[0], ASize);
end;

/// <summary>
///   For every routine in the exception directory of the fixture image,
///   paused before its first instruction and behind each step of its
///   prologue, TWin64UnwindTable.Unwind leaves the return address, RSP
///   and the registers a prologue saves as RtlVirtualUnwind does -- and
///   reports as the bottom of the frame where RSP stands once the
///   prologue is through.
/// </summary>
procedure TWin64UnwindTests.TestEveryPrologueStepAgainstTheSystemUnwinder;
var
  Census: TUnwindCensus;
begin
  CompareWithTheSystemUnwinder(MapImage(TFile.ReadAllBytes(FixtureImagePath)), 'the fixture image', Census);
end;

/// <summary>
///   The same for the image of this test program, read from its file.
///   It is built with other options than the fixture (stack frames in
///   every routine of the project, the runtime library with debug
///   information) and is several times its size, so the reader is not
///   held against one way of building only. It also has what the
///   fixture image lacks or has in four routines only: an XMM register
///   stored with a short offset, and frame pointers set with a
///   distance to RSP.
/// </summary>
procedure TWin64UnwindTests.TestTheImageOfThisProgramAgainstTheSystemUnwinder;
const
  StoreXmmRegister = 8;
var
  Census: TUnwindCensus;
begin
  CompareWithTheSystemUnwinder(MapImage(TFile.ReadAllBytes(ParamStr(0))), 'the image of this program', Census);
  Assert.IsTrue(Census.Steps[StoreXmmRegister] > 0,
    'the image of this program stores no XMM register with a short offset any more');
  Assert.IsTrue(Census.FramePointersWithDistance > 0,
    'the image of this program sets no frame pointer with a distance any more');
end;

/// <summary>
///   The steps the unwind information of the fixture image does not
///   have, in a made-up image: an allocation of more than 512 KB, whose
///   size takes two slots; a register stored to a slot instead of
///   pushed, with a short and with a long offset, counted from RSP and
///   -- in a routine that sets a frame pointer with a distance -- from
///   the frame pointer less the distance, once it is set; and a stored
///   XMM register, which only takes its slots.
/// </summary>
procedure TWin64UnwindTests.TestStepsNotInTheFixtureAgainstTheSystemUnwinder;
var
  Census: TUnwindCensus;
begin
  CompareWithTheSystemUnwinder(MadeUpImage([
    // sub rsp, $90000
    TBytes.Create(1, 7, 3, 0,  7, $11, $00, $00, $09, $00),
    // sub rsp, $28; mov [rsp+$20], rbx
    TBytes.Create(1, 9, 3, 0,  9, $34, $04, $00,  4, $42),
    // sub rsp, $28; mov [rsp+$20], rsi -- the offset as 32 bits
    TBytes.Create(1, 12, 4, 0,  12, $65, $20, $00, $00, $00,  4, $42),
    // sub rsp, $38; movaps [rsp+$20], xmm6
    TBytes.Create(1, 9, 3, 0,  9, $68, $02, $00,  4, $62),
    // push rbp; sub rsp, $30; lea rbp, [rsp+$20]; mov [rbp-$18], rbx
    TBytes.Create(1, 14, 5, $25,  14, $34, $01, $00,  10, $03,  5, $52,  1, $50),
    // sub rsp, $28; mov [rsp+$20], rbx; lea rbp, [rsp+$10] -- between
    // the last two the offset of the stored register counts from RSP
    TBytes.Create(1, 14, 4, $15,  14, $03,  9, $34, $04, $00,  4, $42)]), 'the made-up image', Census);
end;

/// <summary>
///   The system's unwinder does not go by the unwind information where
///   the code at the address is the routine's epilogue -- pops and a
///   return or a jump away, which it tells from the bytes --: it takes
///   off what the epilogue has left, counted from RSP. TWin64UnwindTable
///   does not know epilogues (a pause inside one is read wrongly), but
///   at an epilogue's first instruction the two agree, RSP being where
///   the frame pointer left it. The routine is a jump to an imported
///   routine as the image of this program has two:
///   push rbp; mov rbp, rsp; pop rbp; jmp [rip+0] -- its epilogue begins
///   right behind its prologue.
/// </summary>
procedure TWin64UnwindTests.TestAnEpilogueRightBehindThePrologue;
var
  Census: TUnwindCensus;
begin
  CompareWithTheSystemUnwinder(MadeUpImage(
    [TBytes.Create(1, 4, 2, 5,  4, $03,  1, $50)],
    [TBytes.Create($55, $48, $89, $E5, $5D, $48, $FF, $25, 0, 0, 0, 0)]), 'the made-up routine', Census);
  Assert.AreEqual(1, Census.EpiloguesRightBehindThePrologue,
    'the system does not take the code behind the prologue for an epilogue');
end;

/// <summary>
///   Unwind information this unit does not read is declined, and the
///   registers stay as they were: another version than 1, information
///   that continues in that of another routine, a step that is not
///   known -- and an address no routine of the table covers.
/// </summary>
procedure TWin64UnwindTests.TestUnknownUnwindInformationIsDeclined;
const
  Names: array[0..3] of String = ('version 2', 'chained', 'unknown step', 'no routine');
  CodeAt   = $1000;
  CodeRoom = $100;
var
  Before: TWin64Registers;
  Frame : TWin64Frame;
  Image : TBytes;
  Regs  : TWin64Registers;
  Stack : TArray<UInt64>;
  Table : TWin64UnwindTable;
begin
  Image := MadeUpImage([
    TBytes.Create(2, 4, 1, 0,  4, $42),
    TBytes.Create(1 or $20, 4, 1, 0,  4, $42),
    TBytes.Create(1, 4, 2, 0,  4, $0A,  2, $42),
    // The last is unwind information that is read: it shows that the
    // three before are declined for what they are.
    TBytes.Create(1, 4, 1, 0,  4, $42)]);
  SetLength(Stack, 64);
  Table := TWin64UnwindTable.Create(UInt64(@Image[0]), ReadOwnMemory);
  try
    for var I: Integer := 0 to High(Names) do
    begin
      for var R: Integer := 0 to 15 do
        Regs.Gpr[R] := UInt64($1100000000000000) + UInt64(R);
      Regs.Gpr[TWin64Registers.RSP] := UInt64(@Stack[8]);
      Regs.Rip := UInt64(@Image[0]) + CodeAt + Cardinal(I) * CodeRoom + 8;
      if I = High(Names) then
        // Behind the last routine of the table.
        Inc(Regs.Rip, CodeRoom);
      Before := Regs;
      Assert.IsFalse(Table.Unwind(Regs, Frame), Names[I]);
      Assert.IsTrue(CompareMem(@Before, @Regs, SizeOf(Regs)), Names[I] + ': the registers were changed');
    end;
    Regs.Rip := UInt64(@Image[0]) + CodeAt + 3 * CodeRoom + 8;
    Assert.IsTrue(Table.Unwind(Regs, Frame), 'the routine with known unwind information');
    Assert.AreEqual(UInt64(@Stack[8]) + 40 + 8, Regs.Gpr[TWin64Registers.RSP], 'RSP of its caller');
  finally
    Table.Free;
  end;
end;

/// <summary>
///   Compares TWin64UnwindTable.Unwind with RtlVirtualUnwind for every
///   routine in the exception directory of AImage, before its first
///   instruction and behind each step of its prologue. The stack is a
///   buffer whose slots hold their own number, so a register restored
///   from the wrong slot shows; where the prologue has set a frame
///   pointer, that register is given the value the prologue gives it
///   and RSP another one, as in a routine that has moved RSP since --
///   except where the system itself goes by RSP there (see
///   TestAnEpilogueRightBehindThePrologue).
///   ACensus tells what the unwind information of the image holds.
/// </summary>
procedure TWin64UnwindTests.CompareWithTheSystemUnwinder(const AImage: TBytes; const AWhat: String;
  out ACensus: TUnwindCensus);
const
  ExceptionDirectoryAt = 24 + 112 + 3 * 8;
  StackSize            = 1024 * 1024;
  SlotMark             = UInt64($5700000000000000);
  UNW_FLAG_NHANDLER    = 0;
  SetFrameRegister     = 3;
var
  Compared  : Integer;
  Context   : PContext;
  Entries   : PCardinal;
  EntryCount: Integer;
  Establish : UInt64;
  Frame     : TWin64Frame;
  FrameSetAt: Integer;
  Handler   : Pointer;
  Image     : TBytes;
  ImageBase : UInt64;
  Steps     : Integer;
  Info      : PByte;
  Mismatches: TStringList;
  Offsets   : TArray<Byte>;
  Regs      : TWin64Registers;
  Rsp       : UInt64;
  Slot      : Integer;
  Stack     : TArray<UInt64>;
  Table     : TWin64UnwindTable;
  Lowered   : UInt64;
  SystemRsp : UInt64;
  Theirs    : array[0..15] of UInt64;

  function ContextRegister(AIndex: Integer): PUInt64;
  begin
    // Rax, Rcx, Rdx, Rbx, Rsp, Rbp, Rsi, Rdi, R8..R15 lie in this order.
    Result := PUInt64(PByte(@Context.Rax) + AIndex * SizeOf(UInt64));
  end;

  /// Sets the registers up for a thread paused AOffset bytes into the
  /// routine of AEntry -- RSP lowered by ALowered where the frame
  /// pointer is set by then --, keeps them in Regs and lets the system
  /// take the frame off: Context and Theirs hold what it leaves.
  procedure AskTheSystem(AEntry: PByte; AOffset: Byte; ALowered: UInt64);
  begin
    FillChar(Context^, SizeOf(TContext), 0);
    for var R: Integer := 0 to 15 do
      ContextRegister(R)^ := UInt64($1100000000000000) + UInt64(R);
    Context.Rip := ImageBase + PCardinal(AEntry)^ + AOffset;
    Context.Rsp := Rsp;
    if (FrameSetAt >= 0) and (AOffset >= FrameSetAt) then
    begin
      ContextRegister(Info[3] and $0F)^ := Rsp + UInt64(Info[3] shr 4) * 16;
      Context.Rsp := Rsp - ALowered;
    end;

    Regs.Rip := Context.Rip;
    for var R: Integer := 0 to 15 do
      Regs.Gpr[R] := ContextRegister(R)^;

    Handler := nil;
    Establish := 0;
    RtlVirtualUnwind(UNW_FLAG_NHANDLER, ImageBase, Context.Rip, AEntry, Context, @Handler, @Establish, nil);
    for var R: Integer := 0 to 15 do
      Theirs[R] := ContextRegister(R)^;
  end;

begin
  ACensus := Default(TUnwindCensus);
  Image := AImage;
  ImageBase := UInt64(@Image[0]);
  SetLength(Stack, StackSize div SizeOf(UInt64));
  for var I: Integer := 0 to High(Stack) do
    Stack[I] := SlotMark + UInt64(I);
  Rsp := UInt64(@Stack[16]);

  Entries := PCardinal(@Image[PCardinal(@Image[PCardinal(@Image[$3C])^ + ExceptionDirectoryAt])^]);
  EntryCount := PCardinal(@Image[PCardinal(@Image[$3C])^ + ExceptionDirectoryAt + 4])^ div 12;

  Context := VirtualAlloc(nil, SizeOf(TContext), MEM_COMMIT, PAGE_READWRITE);
  Mismatches := TStringList.Create;
  Table := TWin64UnwindTable.Create(ImageBase, ReadOwnMemory);
  try
    Compared := 0;
    Steps := 0;
    for var E: Integer := 0 to EntryCount - 1 do
    begin
      Info := @Image[PCardinal(PByte(Entries) + E * 12 + 8)^];
      // Before the first instruction, and behind each step the unwind
      // information lists. A step takes one slot, or two or three where a
      // size or an offset follows it.
      Offsets := [0];
      FrameSetAt := -1;
      Slot := 0;
      while Slot < Info[2] do
      begin
        Inc(Steps);
        Inc(ACensus.Steps[Info[5 + Slot * 2] and $0F]);
        Offsets := Offsets + [Info[4 + Slot * 2]];
        case Info[5 + Slot * 2] and $0F of
          1: if (Info[5 + Slot * 2] shr 4) = 0 then Inc(Slot, 2) else Inc(Slot, 3);
          SetFrameRegister:
            begin
              FrameSetAt := Info[4 + Slot * 2];
              Inc(Slot);
            end;
          4, 8: Inc(Slot, 2);
          5, 9: Inc(Slot, 3);
        else
          Inc(Slot);
        end;
      end;
      if (Info[3] shr 4) <> 0 then
        Inc(ACensus.FramePointersWithDistance);
      for var Offset: Byte in Offsets do
      begin
        // The frame pointer the prologue sets is RSP plus the distance in
        // the unwind information; RSP itself is given 64 bytes less
        // behind that step, so that only the frame pointer leads back.
        // Not where the system goes by RSP all the same, which shows in
        // its answer moving with RSP: the code there is the routine's
        // epilogue, in which RSP is where the frame pointer left it, so
        // the comparison is made with RSP in that place.
        Lowered := 64;
        if (FrameSetAt >= 0) and (Offset >= FrameSetAt) then
        begin
          AskTheSystem(PByte(Entries) + E * 12, Offset, 96);
          SystemRsp := Context.Rsp;
          AskTheSystem(PByte(Entries) + E * 12, Offset, Lowered);
          if Context.Rsp <> SystemRsp then
          begin
            Inc(ACensus.EpiloguesRightBehindThePrologue);
            Lowered := 0;
          end;
        end;
        AskTheSystem(PByte(Entries) + E * 12, Offset, Lowered);

        Inc(Compared);
        if not Table.Unwind(Regs, Frame) then
          Mismatches.Add(Format('routine at +%x, offset %d: no frame', [PCardinal(PByte(Entries) + E * 12)^,
            Offset]))
        else
        begin
          if Regs.Rip <> Context.Rip then
            Mismatches.Add(Format('routine at +%x, offset %d: return address %x, the system %x',
              [PCardinal(PByte(Entries) + E * 12)^, Offset, Regs.Rip, Context.Rip]));
          for var R: Integer := 0 to 15 do
            if Regs.Gpr[R] <> Theirs[R] then
              Mismatches.Add(Format('routine at +%x, offset %d: register %d is %x, the system %x',
                [PCardinal(PByte(Entries) + E * 12)^, Offset, R, Regs.Gpr[R], Theirs[R]]));
          if (Offset = Info[1]) and (Frame.Bottom <> Rsp) then
            Mismatches.Add(Format('routine at +%x: bottom of the frame %x, RSP behind the prologue %x',
              [PCardinal(PByte(Entries) + E * 12)^, Frame.Bottom, Rsp]));
        end;
        if Mismatches.Count > 20 then Break;
      end;
      if Mismatches.Count > 20 then Break;
    end;
    Assert.IsTrue(EntryCount > 0, AWhat + ' has no exception directory');
    Assert.AreEqual('', Mismatches.Text.Trim, Format('%s, %d comparisons', [AWhat, Compared]));
    Assert.AreEqual(EntryCount + Steps, Compared, AWhat + ': comparisons');
  finally
    Table.Free;
    Mismatches.Free;
    VirtualFree(Context, 0, MEM_RELEASE);
  end;
end;

{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TWin64UnwindTests);

end.
