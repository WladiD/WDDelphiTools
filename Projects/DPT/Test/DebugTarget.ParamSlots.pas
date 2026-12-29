unit DebugTarget.ParamSlots;

// Fixture unit for Test.DPT.RefParams (TParamSlotTests): parameters whose
// record names the slot they are in, in routines where that slot is not
// the one a count of the register parameters leads to.
//
// Declared here:
//
//   * PsAddressed -- a Double, which a 32-bit caller pushes, whose
//     address the routine takes, in front of an Integer. The Integer is
//     the first register parameter.
//   * PsEmptyFirst -- a record without fields in front of an Integer: it
//     takes no register.
//   * PsCopied, PsCopiedWide -- a record of eight and one of twenty-four
//     bytes passed by value. The routine works on a copy of its own and
//     changes it; the caller's record stays as it was.
//   * PsModified -- an Int64, pushed by a 32-bit caller, in front of a
//     Boolean: the classic shape, which was read before.
//   * PsAddressedOpt, PsCopiedOpt, PsCopiedWideOpt -- the same as the
//     three above, compiled with optimisation.
//   * PsFrameless -- a routine without a frame that takes the address of
//     its second and its third parameter.
//   * PsFramelessOne -- the same with one such parameter: the 32-bit
//     compiler then makes room for it with a push, not by moving ESP.
//   * PsFramelessLocal -- a routine without a frame with a local whose
//     address it takes.
//   * PsFramelessFive -- five parameters in a routine compiled like the
//     three above: more than the registers of either convention take.
//   * PsFramelessMany -- more values alive across a call than there are
//     registers that survive one.
//   * PsFramelessNoParam -- a record as the only variable of a routine
//     without parameters.
//   * PsFramelessWide -- the same with an array of 256 bytes.
//   * PsAtBegin -- an Integer, a Currency, a Single and an Extended, to
//     stop on the `begin` of the routine: before it has built its frame
//     and stored a parameter. PsAddressed, PsEmptyFirst, PsCopied,
//     PsModified, PsFramelessFive and PsTouch (a Double by reference)
//     have a marker there as well, and PsFramelessThree, a routine
//     without a frame that stores all three of its parameters.
//   * PsTouchSpan -- a routine without a frame that is called by one
//     without a frame.
//   * ParamSlotsProbe -- the routine DebugTarget.dpr calls.
//
// Every value follows from the argument of ParamSlotsProbe; the tests
// repeat the rules.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type

  TPsSpan = record
    PsTicks: Int64;
  end;

  TPsWide = record
    PsA: Integer;
    PsB: Integer;
    PsC: Integer;
    PsD: Integer;
    PsE: Integer;
    PsF: Integer;
  end;

  TPsEmpty = record
  end;

  TPsPad = array[0..63] of Integer;

procedure ParamSlotsProbe(ASeed: Integer);

implementation

var
  GPsSeed: Integer;
  GPsSink: Integer;

procedure PsSink(AValue: Integer);
begin
  Inc(GPsSink, AValue);
end;

procedure PsTouch(var AValue: Double);
begin // PS-BP: TouchBegin
  AValue := AValue + 1;
end;

function PsAddressed(AValue: Double; ASeed: Integer): Integer;
begin // PS-BP: AddressedBegin
  PsTouch(AValue);
  Result := Trunc(AValue) + ASeed;
  PsSink(Result); // PS-BP: Addressed
end;

procedure PsEmptyFirst(const AEmpty: TPsEmpty; ATwin: Integer);
begin // PS-BP: EmptyFirstBegin
  PsSink(ATwin + SizeOf(AEmpty)); // PS-BP: EmptyFirst
end;

function PsCopied(ASpan: TPsSpan; ASeed: Integer): Integer;
begin // PS-BP: CopiedBegin
  Inc(ASpan.PsTicks, ASeed);
  Result := Integer(ASpan.PsTicks);
  PsSink(Result); // PS-BP: Copied
end;

function PsCopiedWide(AWide: TPsWide; ASeed: Integer): Integer;
begin
  Inc(AWide.PsA, ASeed);
  Result := AWide.PsA + AWide.PsF;
  PsSink(Result); // PS-BP: CopiedWide
end;

function PsModified(AValue: Int64; AFlag: Boolean): Integer;
begin // PS-BP: ModifiedBegin
  if AFlag then
    AValue := -AValue;
  Result := Integer(AValue);
  PsSink(Result); // PS-BP: Modified
end;

{$O+}
function PsAddressedOpt(AValue: Double; ASeed: Integer): Integer;
begin
  PsTouch(AValue);
  Result := Trunc(AValue) + ASeed;
  PsSink(Result); // PS-BP: AddressedOpt
  Inc(Result, ASeed);
end;

function PsCopiedOpt(ASpan: TPsSpan; ASeed: Integer): Integer;
begin
  Inc(ASpan.PsTicks, ASeed);
  Result := Integer(ASpan.PsTicks);
  PsSink(Result); // PS-BP: CopiedOpt
  Inc(Result, ASeed);
end;

function PsCopiedWideOpt(AWide: TPsWide; ASeed: Integer): Integer;
begin
  Inc(AWide.PsA, ASeed);
  Result := AWide.PsA + AWide.PsF;
  PsSink(Result); // PS-BP: CopiedWideOpt
  Inc(Result, ASeed);
end;

{$STACKFRAMES OFF}
procedure PsBump(var AValue: Integer);
begin
  Inc(AValue);
end;

function PsFrameless(ASkip, ASeed, AStep: Integer): Integer;
begin
  PsBump(ASeed);
  PsBump(AStep);
  Result := ASkip + ASeed + AStep;
  PsSink(Result); // PS-BP: Frameless
  Inc(Result, ASkip);
end;

function PsFramelessOne(ASkip, ASeed: Integer): Integer;
begin
  PsBump(ASeed);
  Result := ASkip + ASeed;
  PsSink(Result); // PS-BP: FramelessOne
  Inc(Result, ASkip);
end;

function PsFramelessLocal(ASkip, ASeed: Integer): Integer;
var
  LMid: Integer;
begin
  LMid := ASeed + 5;
  PsBump(LMid);
  Result := ASkip + LMid;
  PsSink(Result); // PS-BP: FramelessLocal
  Inc(Result, ASkip + LMid);
end;

function PsFramelessFive(AOne, ATwo, AThree, AFour, AFive: Integer): Integer;
begin // PS-BP: FiveBegin
  PsBump(ATwo);
  Result := AOne + ATwo + AThree + AFour + AFive;
  PsSink(Result); // PS-BP: FramelessFive
  Inc(Result, AOne + AThree + AFour + AFive);
end;

procedure PsTouchSpan(var ASpan: TPsSpan);
begin
  Inc(ASpan.PsTicks); // PS-BP: TouchSpan
end;

function PsFramelessMany(AOne, ATwo, AThree: Integer): Integer;
var
  LFour: Integer;
  LFive: Integer;
  LSix : Integer;
begin
  LFour := AOne xor ATwo;
  LFive := ATwo xor AThree;
  LSix := AOne xor AThree;
  PsSink(LFour);
  Result := AOne + ATwo + AThree + LFour + LFive + LSix;
  PsSink(Result); // PS-BP: FramelessMany
  Inc(Result, AOne * 3 + ATwo * 5 + AThree * 7 + LFour * 11 + LFive * 13 + LSix * 17);
end;

function PsFramelessNoParam: Integer;
var
  LSpan: TPsSpan;
begin
  LSpan.PsTicks := GPsSeed + 9;
  PsTouchSpan(LSpan);
  Result := Integer(LSpan.PsTicks);
  PsSink(Result); // PS-BP: FramelessNoParam
  Inc(Result, Integer(LSpan.PsTicks));
end;

procedure PsFill(var APad: TPsPad; AValue: Integer);
begin
  APad[Low(APad)] := AValue;
  APad[High(APad)] := AValue + High(APad);
end;

function PsFramelessWide: Integer;
var
  LPad: TPsPad;
begin
  PsFill(LPad, GPsSeed + 11);
  Result := LPad[Low(LPad)] + LPad[High(LPad)];
  PsSink(Result); // PS-BP: FramelessWide
  Inc(Result, LPad[High(LPad)]);
end;
function PsFramelessThree(AOne, ATwo, AThree: Integer): Integer;
begin // PS-BP: ThreeBegin
  PsBump(AOne);
  PsBump(ATwo);
  PsBump(AThree);
  Result := AOne + ATwo + AThree;
  PsSink(Result);
end;

{$STACKFRAMES ON}
{$O-}

function PsAtBegin(ASeed: Integer; AMoney: Currency; ARatio: Single; AWide: Extended): Integer;
begin // PS-BP: AtBegin
  Result := ASeed + Trunc(AMoney) + Trunc(ARatio) + Trunc(AWide);
  PsSink(Result);
end;

procedure ParamSlotsProbe(ASeed: Integer);
var
  LEmpty: TPsEmpty;
  LSpan : TPsSpan;
  LWide : TPsWide;
begin
  LSpan.PsTicks := ASeed + 1000;
  LWide.PsA := ASeed + 1;
  LWide.PsB := ASeed + 2;
  LWide.PsC := ASeed + 3;
  LWide.PsD := ASeed + 4;
  LWide.PsE := ASeed + 5;
  LWide.PsF := ASeed + 6;
  PsSink(PsAddressed(ASeed + 20, ASeed));
  PsEmptyFirst(LEmpty, ASeed + 30);
  PsSink(PsCopied(LSpan, ASeed));
  PsSink(PsCopiedWide(LWide, ASeed));
  PsSink(PsModified(ASeed + 10, True));
  PsSink(PsAddressedOpt(ASeed + 50, ASeed));
  PsSink(PsCopiedOpt(LSpan, ASeed));
  PsSink(PsCopiedWideOpt(LWide, ASeed));
  PsSink(PsFrameless(ASeed + 60, ASeed, ASeed + 70));
  PsSink(PsFramelessOne(ASeed + 90, ASeed));
  PsSink(PsFramelessLocal(ASeed + 100, ASeed));
  PsSink(PsFramelessFive(ASeed + 110, ASeed + 120, ASeed + 130, ASeed + 140, ASeed + 150));
  PsSink(PsFramelessMany(ASeed + 160, ASeed + 170, ASeed + 180));
  PsSink(PsAtBegin(ASeed, ASeed + 200, ASeed + 300, ASeed + 400));
  GPsSeed := ASeed;
  PsSink(PsFramelessNoParam);
  PsSink(PsFramelessWide);
  PsSink(PsFramelessThree(ASeed + 210, ASeed + 220, ASeed + 230));
  PsSink(Integer(LSpan.PsTicks) + LWide.PsA);
end;

end.
