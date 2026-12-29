unit DebugTarget.Results;

// Fixture unit for Test.DPT.RefParams (TResultTests): functions that
// return their result through a hidden parameter. The caller passes the
// address the result is to be written to, and the register or the slot of
// that parameter holds the address, not the result.
//
// Declared here:
//
//   * RsText, RsAnsi, RsShort, RsWide -- a string of each kind.
//   * RsNone -- a string result without a declared parameter: the record
//     of the hidden one is the first of the routine.
//   * RsChars -- a parameter in front whose type is declared under
//     another name of it (MarshaledAString): the record of such a
//     parameter is followed by an attribute record that names the type
//     as it was declared.
//   * RsTriple -- a record of twelve bytes.
//   * RsFar -- a set of fourteen bytes.
//   * RsItems -- a dynamic array.
//   * RsFixed -- an array of four integers.
//   * RsThree -- a string result behind three parameters, which take all
//     the parameter registers of a 32-bit program.
//   * TRsHost.Name, TRsHost.Describe -- methods: the result behind Self,
//     and behind Self and two parameters.
//   * TRsHost.Make -- a class method that returns a record.
//   * RsOuter -- a nested function, which receives the frame of the
//     routine around it as a hidden parameter as well.
//   * RsOptimized -- a string result of a function compiled with
//     optimisation, which keeps the address in a register.
//   * RsLeaf, TRsHost.Corner -- a record result of a function and of a
//     method compiled with optimisation that call nothing: the address
//     stays in the register it arrived in.
//   * RsNarrow -- compiled with optimisation, with a Byte, a Word and a
//     var parameter in front of the string result: parameters that are
//     narrower than the place a register is stored to.
//   * RsPair -- a record of eight bytes: through a hidden parameter in a
//     32-bit program, in a register in a 64-bit one.
//   * RsPlain -- an Integer, which is returned in a register. Its Result
//     is a local like any other.
//   * RsSafe -- a safecall function: what it returns to its caller is
//     the code of an error, and even an Integer result goes through a
//     hidden parameter.
//   * RsOdd -- a record of three bytes as a const parameter in front of
//     the string result: too odd a size for a register, so the caller
//     passes its address.
//   * RsIntf, RsVariant, RsEvent -- an interface, a Variant and a method
//     pointer; the tests only look at their records.
//   * ResultsProbe -- the routine DebugTarget.dpr calls.
//
// Every value follows from the argument of ResultsProbe; the tests repeat
// the rules.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type

  TRsFar = set of 100..200;

  TRsOdd = packed record
    RsX: Byte;
    RsY: Byte;
    RsZ: Byte;
  end;

  TRsTriple = record
    RsA: Integer;
    RsB: Integer;
    RsC: Integer;
  end;

  TRsPair = record
    RsLow : Integer;
    RsHigh: Integer;
  end;

  TRsFixed = array[0..3] of Integer;
  TRsItems = array of Integer;
  TRsEvent = procedure(AValue: Integer) of object;

  TRsHost = class
  public
    FRsBase: Integer;
    function Name: string;
    function Describe(AFirst, ASecond: Integer): string;
    function Corner: TRsTriple;
    procedure Take(AValue: Integer);
    class function Make(ASeed: Integer): TRsTriple;
  end;

procedure ResultsProbe(ASeed: Integer);

implementation

uses

  System.Variants;

var
  GRsSink: Integer;

procedure RsSink(AValue: Integer);
begin
  Inc(GRsSink, AValue);
end;

function RsDigits(AValue: Integer): string;
var
  Digits: ShortString;
begin
  Str(AValue, Digits);
  Result := string(Digits);
end;

function RsText(ASeed: Integer): string;
begin
  Result := 'text' + RsDigits(ASeed);
  RsSink(Length(Result)); // RS-BP: Text
end;

function RsAnsi(ASeed: Integer): AnsiString;
begin
  Result := AnsiString('ansi' + RsDigits(ASeed + 1));
  RsSink(Length(Result)); // RS-BP: Ansi
end;

function RsShort(ASeed: Integer): ShortString;
begin
  Result := ShortString('short' + RsDigits(ASeed + 2));
  RsSink(Length(Result)); // RS-BP: Short
end;

function RsWide(ASeed: Integer): WideString;
begin
  Result := WideString('wide' + RsDigits(ASeed + 3));
  RsSink(Length(Result)); // RS-BP: Wide
end;

function RsNone: string;
begin
  Result := 'none';
  RsSink(Length(Result));
end;

function RsChars(AChars: MarshaledAString; ASeed: Integer): string;
var
  LCount: Integer;
begin
  LCount := ASeed + 90;
  Result := string(AnsiString(AChars)) + RsDigits(LCount);
  RsSink(Length(Result) + LCount); // RS-BP: Chars
end;

function RsOdd(const AOdd: TRsOdd; ASeed: Integer): string;
begin
  Result := 'odd' + RsDigits(AOdd.RsX + AOdd.RsY + AOdd.RsZ + ASeed);
  RsSink(Length(Result)); // RS-BP: Odd
end;

function RsTriple(ASeed: Integer): TRsTriple;
begin
  Result.RsA := ASeed + 4;
  Result.RsB := ASeed + 5;
  Result.RsC := ASeed + 6;
  RsSink(Result.RsA); // RS-BP: Triple
end;

function RsFar(ASeed: Integer): TRsFar;
var
  N: Integer;
begin
  Result := [];
  for N := 100 to 200 do
    if (N + ASeed) mod 9 = 0 then
      Include(Result, N);
  RsSink(Ord(100 in Result)); // RS-BP: Far
end;

function RsItems(ASeed: Integer): TRsItems;
begin
  SetLength(Result, 3);
  Result[0] := ASeed + 7;
  Result[1] := ASeed + 8;
  Result[2] := ASeed + 9;
  RsSink(Length(Result)); // RS-BP: Items
end;

function RsFixed(ASeed: Integer): TRsFixed;
begin
  Result[0] := ASeed + 10;
  Result[1] := ASeed + 11;
  Result[2] := ASeed + 12;
  Result[3] := ASeed + 13;
  RsSink(Result[0]); // RS-BP: Fixed
end;

function RsThree(AFirst, ASecond, AThird: Integer): string;
begin
  Result := 'three' + RsDigits(AFirst + ASecond + AThird);
  RsSink(Length(Result)); // RS-BP: Three
end;

function RsOuter(ASeed: Integer): Integer;
var
  LBase: Integer;

  function Inner(AAdd: Integer): string;
  begin
    Result := 'inner' + RsDigits(LBase + AAdd);
    RsSink(Length(Result)); // RS-BP: Nested
  end;

begin
  LBase := ASeed + 20;
  Result := Length(Inner(3));
end;

{$O+}
function RsOptimized(ASeed: Integer): string;
var
  I: Integer;
begin
  Result := 'opt';
  for I := 1 to 3 do
    Result := Result + RsDigits(ASeed + I);
  RsSink(Length(Result)); // RS-BP: Optimized
  Result := Result + '.';
end;

function RsLeaf(ASeed: Integer): TRsTriple;
begin
  Result.RsA := ASeed + 70;
  Result.RsB := ASeed + 71;
  Result.RsC := ASeed + 72; // RS-BP: Leaf
end;

function TRsHost.Corner: TRsTriple;
begin
  Result.RsA := FRsBase + 80;
  Result.RsB := FRsBase + 81;
  Result.RsC := FRsBase + 82; // RS-BP: MethodLeaf
end;

function RsNarrow(AByte: Byte; AWord: Word; var ACount: Integer): string;
var
  I: Integer;
begin
  Result := 'narrow';
  for I := 1 to 2 do
    Result := Result + RsDigits(AByte + AWord + I);
  Inc(ACount, AByte);
  RsSink(Length(Result)); // RS-BP: Narrow
  Result := Result + '.';
end;
{$O-}

function RsPair(ASeed: Integer): TRsPair;
begin
  Result.RsLow := ASeed + 30;
  Result.RsHigh := ASeed + 31;
  RsSink(Result.RsLow); // RS-BP: Pair
end;

function RsPlain(ASeed: Integer): Integer;
begin
  Result := ASeed + 40;
  RsSink(Result); // RS-BP: Plain
end;

function RsSafe(ASeed: Integer): Integer; safecall;
begin
  Result := ASeed + 100;
  RsSink(Result); // RS-BP: Safe
end;

function RsIntf(ASeed: Integer): IInterface;
begin
  Result := nil;
  RsSink(ASeed);
end;

function RsVariant(ASeed: Integer): Variant;
begin
  Result := ASeed + 50;
  RsSink(ASeed);
end;

function RsEvent(AHost: TRsHost): TRsEvent;
begin
  Result := AHost.Take;
  RsSink(AHost.FRsBase);
end;

{ TRsHost }

function TRsHost.Name: string;
begin
  Result := 'host' + RsDigits(FRsBase);
  RsSink(Length(Result)); // RS-BP: MethodName
end;

function TRsHost.Describe(AFirst, ASecond: Integer): string;
begin
  Result := 'desc' + RsDigits(FRsBase + AFirst + ASecond);
  RsSink(Length(Result)); // RS-BP: MethodDescribe
end;

procedure TRsHost.Take(AValue: Integer);
begin
  RsSink(AValue + FRsBase);
end;

class function TRsHost.Make(ASeed: Integer): TRsTriple;
begin
  Result.RsA := ASeed + 60;
  Result.RsB := ASeed + 61;
  Result.RsC := ASeed + 62;
  RsSink(Result.RsC); // RS-BP: ClassMethod
end;

function RsCallTexts(ASeed: Integer): Integer;
var
  LOdd: TRsOdd;
begin
  Result := Length(RsText(ASeed));
  Inc(Result, Length(RsAnsi(ASeed)));
  Inc(Result, Length(RsShort(ASeed)));
  Inc(Result, Length(RsWide(ASeed)));
  Inc(Result, Length(RsNone));
  Inc(Result, Length(RsChars('chars', ASeed)));
  LOdd.RsX := Byte(ASeed + 1);
  LOdd.RsY := Byte(ASeed + 2);
  LOdd.RsZ := Byte(ASeed + 3);
  Inc(Result, Length(RsOdd(LOdd, ASeed)));
end;

function RsCallStructs(ASeed: Integer): Integer;
var
  LFar   : TRsFar;
  LFixed : TRsFixed;
  LItems : TRsItems;
  LTriple: TRsTriple;
begin
  LTriple := RsTriple(ASeed);
  LFar := RsFar(ASeed);
  LItems := RsItems(ASeed);
  LFixed := RsFixed(ASeed);
  Result := LTriple.RsB + Ord(109 in LFar) + LItems[1] + LFixed[3];
end;

function RsCallPlaces(ASeed: Integer): Integer;
var
  LHost: TRsHost;
begin
  LHost := TRsHost.Create;
  try
    LHost.FRsBase := ASeed + 14;
    Result := Length(RsThree(ASeed, 1, 2));
    Inc(Result, Length(LHost.Name));
    Inc(Result, Length(LHost.Describe(4, 5)));
    Inc(Result, RsOuter(ASeed));
  finally
    LHost.Free;
  end;
end;

function RsCallOthers(ASeed: Integer): Integer;
var
  LCount  : Integer;
  LEvent  : TRsEvent;
  LHost   : TRsHost;
  LPair   : TRsPair;
  LTriple : TRsTriple;
  LVariant: Variant;
begin
  LHost := TRsHost.Create;
  try
    LHost.FRsBase := ASeed;
    LPair := RsPair(ASeed);
    LTriple := TRsHost.Make(ASeed);
    LVariant := RsVariant(ASeed);
    LEvent := RsEvent(LHost);
    LEvent(Ord(RsIntf(ASeed) = nil));
    Result := Length(RsOptimized(ASeed));
    Inc(Result, RsPlain(ASeed));
    Inc(Result, RsSafe(ASeed));
    Inc(Result, LPair.RsHigh + LTriple.RsA + Integer(LVariant));
    LTriple := RsLeaf(ASeed);
    Inc(Result, LTriple.RsB);
    LTriple := LHost.Corner;
    Inc(Result, LTriple.RsC);
    LCount := ASeed + 300;
    Inc(Result, Length(RsNarrow(Byte(ASeed + 100), Word(ASeed + 5000), LCount)));
    Inc(Result, LCount);
  finally
    LHost.Free;
  end;
end;

procedure ResultsProbe(ASeed: Integer);
begin
  RsSink(RsCallTexts(ASeed));
  RsSink(RsCallStructs(ASeed));
  RsSink(RsCallPlaces(ASeed));
  RsSink(RsCallOthers(ASeed));
end;

end.
