unit DebugTarget.RefParams;

// Fixture unit for Test.DPT.RefParams: parameters the caller passes a
// reference for. The register or the slot of such a parameter holds the
// address of the value, not the value.
//
// Declared here:
//
//   * RpScalars -- eight var parameters of simple types, more than there
//     are parameter registers, so that some arrive on the stack. ACount
//     is changed before the line the tests pause on.
//   * RpTexts -- strings of each kind and a character by var, and a
//     string by out that the routine assigns.
//   * RpStructs -- a record, an object, a narrow and a wide set and a
//     pointer to a record by var, and a record by out.
//   * RpValues -- the same kinds by value: an object and a pointer are
//     references themselves, and what is in the slot of such a parameter
//     is the value. Nothing of it is to be read through.
//   * RpUntyped -- var, out and const parameters without a type.
//   * RpConstRef -- const parameters with the attribute [Ref].
//   * RpArrays -- open arrays, var and const, with a value parameter
//     behind them.
//   * RpOptimized -- var parameters of a routine compiled with
//     optimisation, which keeps the references in registers.
//   * RpNamed -- var parameters of a function that returns a string: the
//     result takes a hidden parameter of its own.
//   * RpOuter -- a nested routine with a var parameter; it receives the
//     frame of the routine around it as a hidden parameter.
//   * TRpCounter.Advance -- a method of a record, whose Self is a
//     reference to the record, with a var parameter.
//   * TRpHost.Take -- a method of a class with var and out parameters.
//   * RpNowhere -- var parameters called with references that lead
//     nowhere: nil, and an address nothing is at. The routine does not
//     touch them.
//   * RefParamsProbe -- the routine DebugTarget.dpr calls.
//
// Every value follows from the argument of RefParamsProbe; the tests
// repeat the rules.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type

  TRpColor  = (rcRed, rcGreen, rcBlue, rcBlack);
  TRpColors = set of TRpColor;
  TRpFar    = set of 100..200;

  TRpPoint = record
    RpX: Integer;
    RpY: Integer;
  end;
  PRpPoint = ^TRpPoint;

  TRpBox = class
  public
    FRpWidth: Integer;
    FRpLabel: string;
  end;

  TRpCounter = record
    RpCount: Integer;
    RpStep : Integer;
    function Advance(var ATotal: Integer): Integer;
  end;

  TRpHost = class
  public
    FRpBase: Integer;
    function Take(var ACount: Integer; out AText: string; var APoint: TRpPoint; var ABox: TRpBox): Integer;
  end;

procedure RefParamsProbe(ASeed: Integer);

implementation

var
  GRpSink: Integer;

procedure RpSink(AValue: Integer);
begin
  Inc(GRpSink, AValue);
end;

function RpDigits(AValue: Integer): string;
var
  Digits: ShortString;
begin
  Str(AValue, Digits);
  Result := string(Digits);
end;

function RpScalars(var AByte: Byte; var ACount: Integer; var ABig: Int64; var ARatio: Double; var AFlag: Boolean;
  var AColor: TRpColor; var ACard: Cardinal; var ASmall: SmallInt): Integer;
begin
  Inc(ACount);
  Result := AByte + ACount + Integer(ABig mod 7) + Trunc(ARatio) + Ord(AFlag) + Ord(AColor) + // RP-BP: Scalars
    Integer(ACard and 1) + ASmall;
end;

function RpTexts(var AText: string; var AAnsi: AnsiString; var AShort: ShortString; var AChar: Char;
  out AOut: string): Integer;
begin
  AOut := AText + '!';
  Result := Length(AText) + Length(AAnsi) + Length(AShort) + Ord(AChar) + Length(AOut); // RP-BP: Texts
end;

function RpStructs(var APoint: TRpPoint; var ABox: TRpBox; var AColors: TRpColors; var AFar: TRpFar;
  var ARef: PRpPoint; out AMade: TRpPoint): Integer;
begin
  AMade.RpX := APoint.RpX * 2;
  AMade.RpY := APoint.RpY * 2;
  Result := APoint.RpX + ABox.FRpWidth + Ord(rcRed in AColors) + Ord(100 in AFar) + ARef.RpY + AMade.RpX; // RP-BP: Structs
end;

function RpValues(ABox: TRpBox; ARef: PRpPoint; ACount: Integer; const AText: string; AColors: TRpColors): Integer;
begin
  Result := ABox.FRpWidth + ARef.RpX + ACount + Length(AText) + Ord(rcRed in AColors); // RP-BP: Values
end;

function RpUntyped(var AAny; out AAnyOut; const AAnyConst): Integer;
begin
  Integer(AAnyOut) := Integer(AAny) + 1;
  Result := Integer(AAny) + Integer(AAnyOut) + Integer(AAnyConst); // RP-BP: Untyped
end;

function RpConstRef(const [Ref] ACount: Integer; const [Ref] APoint: TRpPoint; const [Ref] AText: string): Integer;
begin
  Result := ACount + APoint.RpX + Length(AText); // RP-BP: ConstRef
end;

function RpArrays(var AItems: array of Integer; const AFixed: array of Integer; AFactor: Integer): Integer;
begin
  Inc(AItems[0], AFactor);
  Result := AItems[0] + AItems[High(AItems)] + AFixed[0] + AFixed[High(AFixed)]; // RP-BP: Arrays
end;

{$O+}
function RpOptimized(var ACount: Integer; var APoint: TRpPoint): Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 1 to 3 do
  begin
    Inc(ACount, I);
    Inc(APoint.RpX, I);
    RpSink(ACount);
    Inc(Result, APoint.RpY);
  end;
  RpSink(Result); // RP-BP: Optimized
  Inc(Result, ACount + APoint.RpX);
end;
{$O-}

function RpNamed(var ACount: Integer; var ALabel: string): string;
begin
  Inc(ACount, 2);
  Result := ALabel + RpDigits(ACount); // RP-BP: Named
end;

function RpOuter(ASeed: Integer): Integer;
var
  LStep : Integer;
  LTotal: Integer;

  procedure Inner(var AStep: Integer; AAdd: Integer);
  begin
    Inc(AStep, AAdd);
    Inc(LTotal, AStep); // RP-BP: Nested
  end;

begin
  LStep := ASeed + 40;
  LTotal := ASeed;
  Inner(LStep, 5);
  Result := LTotal + LStep;
end;

{ TRpCounter }

function TRpCounter.Advance(var ATotal: Integer): Integer;
begin
  Inc(RpCount, RpStep);
  Inc(ATotal, RpCount);
  Result := ATotal; // RP-BP: RecordMethod
end;

{ TRpHost }

function TRpHost.Take(var ACount: Integer; out AText: string; var APoint: TRpPoint; var ABox: TRpBox): Integer;
begin
  AText := 'taken';
  Inc(ACount, FRpBase);
  Result := ACount + APoint.RpX + ABox.FRpWidth + Length(AText); // RP-BP: Method
end;

function RpNowhere(var ACount: Integer; var APoint: TRpPoint; AUse: Boolean): Integer;
begin
  Result := Ord(AUse); // RP-BP: Nowhere
  if AUse then
    Inc(Result, ACount + APoint.RpX);
end;

function RpCallScalars(ASeed: Integer): Integer;
var
  LBig  : Int64;
  LByte : Byte;
  LCard : Cardinal;
  LColor: TRpColor;
  LCount: Integer;
  LFlag : Boolean;
  LRatio: Double;
  LSmall: SmallInt;
begin
  LByte := ASeed mod 200 + 1;
  LCount := -(ASeed * 3);
  LBig := Int64(ASeed) * 10000000000 + 7;
  LRatio := ASeed / 8;
  LFlag := True;
  LColor := TRpColor(ASeed mod 4);
  LCard := $F0000000 + Cardinal(ASeed);
  LSmall := -ASeed;
  Result := RpScalars(LByte, LCount, LBig, LRatio, LFlag, LColor, LCard, LSmall);
end;

function RpCallTexts(ASeed: Integer): Integer;
var
  LAnsi : AnsiString;
  LChar : Char;
  LOut  : string;
  LShort: ShortString;
  LText : string;
begin
  LText := 'text' + RpDigits(ASeed);
  LAnsi := AnsiString('ansi' + RpDigits(ASeed + 1));
  LShort := ShortString('short' + RpDigits(ASeed + 2));
  LChar := Char(Ord('A') + ASeed mod 26);
  LOut := 'before';
  Result := RpTexts(LText, LAnsi, LShort, LChar, LOut);
end;

function RpCallStructs(ASeed: Integer): Integer;
var
  B      : Integer;
  LBox   : TRpBox;
  LColors: TRpColors;
  LFar   : TRpFar;
  LMade  : TRpPoint;
  LPoint : TRpPoint;
  LRef   : PRpPoint;
  LTarget: TRpPoint;
begin
  LPoint.RpX := ASeed + 1;
  LPoint.RpY := ASeed + 2;
  LTarget.RpX := ASeed + 3;
  LTarget.RpY := ASeed + 4;
  LRef := @LTarget;
  LMade.RpX := 0;
  LMade.RpY := 0;
  LColors := [rcGreen, rcBlack];
  LFar := [];
  for B := 100 to 200 do
    if (B + ASeed) mod 9 = 0 then
      Include(LFar, B);
  LBox := TRpBox.Create;
  try
    LBox.FRpWidth := ASeed + 5;
    LBox.FRpLabel := 'box' + RpDigits(ASeed);
    Result := RpStructs(LPoint, LBox, LColors, LFar, LRef, LMade);
    Inc(Result, RpValues(LBox, LRef, ASeed + 6, LBox.FRpLabel, LColors));
  finally
    LBox.Free;
  end;
end;

function RpCallOthers(ASeed: Integer): Integer;
var
  LAny    : Integer;
  LAnyOut : Integer;
  LConst  : Integer;
  LCount  : Integer;
  LCounter: TRpCounter;
  LFixed  : array[0..2] of Integer;
  LItems  : array[0..3] of Integer;
  LLabel  : string;
  LPoint  : TRpPoint;
  LText   : string;
  LTotal  : Integer;
begin
  LAny := ASeed + 10;
  LAnyOut := 0;
  LConst := ASeed + 11;
  Result := RpUntyped(LAny, LAnyOut, LConst);

  LCount := ASeed + 12;
  LPoint.RpX := ASeed + 13;
  LPoint.RpY := ASeed + 14;
  LText := 'ref' + RpDigits(ASeed);
  Inc(Result, RpConstRef(LCount, LPoint, LText));

  LItems[0] := ASeed + 20;
  LItems[1] := ASeed + 21;
  LItems[2] := ASeed + 22;
  LItems[3] := ASeed + 23;
  LFixed[0] := ASeed + 30;
  LFixed[1] := ASeed + 31;
  LFixed[2] := ASeed + 32;
  Inc(Result, RpArrays(LItems, LFixed, 7));

  LCount := ASeed + 15;
  LPoint.RpX := ASeed + 16;
  LPoint.RpY := ASeed + 17;
  Inc(Result, RpOptimized(LCount, LPoint));

  LCount := ASeed + 18;
  LLabel := 'named';
  Inc(Result, Length(RpNamed(LCount, LLabel)));

  Inc(Result, RpOuter(ASeed));

  LCounter.RpCount := ASeed + 50;
  LCounter.RpStep := 3;
  LTotal := ASeed + 60;
  Inc(Result, LCounter.Advance(LTotal));
end;

function RpCallMethod(ASeed: Integer): Integer;
var
  LBox  : TRpBox;
  LCount: Integer;
  LHost : TRpHost;
  LPoint: TRpPoint;
  LText : string;
begin
  LHost := TRpHost.Create;
  LBox := TRpBox.Create;
  try
    LHost.FRpBase := 9;
    LBox.FRpWidth := ASeed + 70;
    LBox.FRpLabel := 'host' + RpDigits(ASeed);
    LCount := ASeed + 71;
    LPoint.RpX := ASeed + 72;
    LPoint.RpY := ASeed + 73;
    LText := 'before';
    Result := LHost.Take(LCount, LText, LPoint, LBox);
  finally
    LBox.Free;
    LHost.Free;
  end;
end;

procedure RefParamsProbe(ASeed: Integer);
begin
  RpSink(RpCallScalars(ASeed));
  RpSink(RpCallTexts(ASeed));
  RpSink(RpCallStructs(ASeed));
  RpSink(RpCallOthers(ASeed));
  RpSink(RpCallMethod(ASeed));
  RpSink(RpNowhere(PInteger(nil)^, PRpPoint(Pointer(8))^, False));
end;

end.
