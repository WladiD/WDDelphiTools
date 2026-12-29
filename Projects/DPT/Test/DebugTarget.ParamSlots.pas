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

procedure ParamSlotsProbe(ASeed: Integer);

implementation

var
  GPsSink: Integer;

procedure PsSink(AValue: Integer);
begin
  Inc(GPsSink, AValue);
end;

procedure PsTouch(var AValue: Double);
begin
  AValue := AValue + 1;
end;

function PsAddressed(AValue: Double; ASeed: Integer): Integer;
begin
  PsTouch(AValue);
  Result := Trunc(AValue) + ASeed;
  PsSink(Result); // PS-BP: Addressed
end;

procedure PsEmptyFirst(const AEmpty: TPsEmpty; ATwin: Integer);
begin
  PsSink(ATwin + SizeOf(AEmpty)); // PS-BP: EmptyFirst
end;

function PsCopied(ASpan: TPsSpan; ASeed: Integer): Integer;
begin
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
begin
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
{$STACKFRAMES ON}
{$O-}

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
  PsSink(Integer(LSpan.PsTicks) + LWide.PsA);
end;

end.
