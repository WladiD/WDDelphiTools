unit DebugTarget.Sets;

// Fixture unit for Test.DPT.Sets: values of set types. A set is a row of
// bits, one for each value its element type can have; which bit is which
// element, and what the elements are called, is in the definition of the
// set type and of its element type.
//
// Declared here:
//
//   * TSeColors -- a set of an enumeration of five elements: one byte.
//   * TSeTones -- a set of a subrange of that enumeration.
//   * TSeSteps -- a set of an enumeration of twenty elements: three
//     bytes of bits. TSeForty -- a set of 0..39: five bytes of bits.
//   * TSeModes -- a set of a scoped enumeration.
//   * TSeGaps -- a set of an enumeration with given values (2, 9, 17):
//     the values between them are elements without a name.
//   * TSeHighBits, TSeFar -- sets of integer subranges that do not start
//     at 0 (8..15, 100..200): the first byte of the set is not the one
//     of the element 0.
//   * TSeBytes, TSeChars -- the sets of 256 elements, of a number and of
//     a character; TSeLetters -- a set of a subrange of AnsiChar;
//     TSeWideLetters -- a set of 'a'..'z', a subrange of Char, which the
//     compiler makes a set of all 256 AnsiChar; TSeBools -- a set of
//     Boolean. FSeBoolsOdd is one with a bit that no value of Boolean
//     stands for, as memory that was never written can have it.
//   * TSeRecord -- a record with two sets, as a field and as a local;
//     SeBefore and SeAfter stand around them with every bit set.
//   * TSeHolder -- a class with a field of each kind, one of a set type
//     without a name (FSeAnon), one of a set type of the other unit
//     (FSeKinds), one of a set declared here of an enumeration of the
//     other unit (FSeOwnKinds), and one of the other unit's TSeColors,
//     which has the name of the set here and other elements. FSeEmpty is
//     the empty set, FSeFull has every element. SeColorsProp reads a set
//     field, SeColorsCalc goes through a getter. Check is the routine
//     the tests pause in.
//   * SeStepPicks -- a set constant, whose elements are all in the
//     second byte of a TSeSteps: the compiler gives it a set type of its
//     own that has that byte alone.
//   * GSe... -- unit variables. SeLocals -- a routine with locals, which
//     also tests for the constant and for a set written in place;
//     SeParams -- one with set parameters: by value in a register, by
//     value too wide for one, const, var.
//   * SetsProbe -- the routine DebugTarget.dpr calls.
//
// Which elements a set has follows from the argument of SetsProbe: the
// element with the ordinal value N is in a set filled with the seed S
// when bit (N mod 10) of S is set (SeTakes). Each variable takes the seed
// plus a number of its own, so that the sets differ.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

uses

  DebugTarget.Sets.Other;

const
  // A subrange written 'a'..'z' is one of Char; these bounds are AnsiChar.
  SeLetterLow  = AnsiChar('a');
  SeLetterHigh = AnsiChar('z');

type
  TSeColor = (scRed, scGreen, scBlue, scYellow, scBlack);
  TSeColors = set of TSeColor;

  TSeTone = scGreen..scYellow;
  TSeTones = set of TSeTone;

  TSeStep = (st00, st01, st02, st03, st04, st05, st06, st07, st08, st09,
    st10, st11, st12, st13, st14, st15, st16, st17, st18, st19);
  TSeSteps = set of TSeStep;

{$SCOPEDENUMS ON}
  TSeMode = (Idle, Busy, Done);
{$SCOPEDENUMS OFF}
  TSeModes = set of TSeMode;

  TSeGap = (sgLow = 2, sgMid = 9, sgHigh = 17);
  TSeGaps = set of TSeGap;

  TSeForty = set of 0..39;
  TSeHighBits = set of 8..15;
  TSeFar = set of 100..200;
  TSeBytes = set of Byte;
  TSeChars = set of AnsiChar;
  TSeLetter = SeLetterLow..SeLetterHigh;
  TSeLetters = set of TSeLetter;
  TSeWideLetters = set of 'a'..'z';
  TSeBools = set of Boolean;

  TSeRecord = record
    SeBefore: Byte;
    SeColors: TSeColors;
    SeFar   : TSeFar;
    SeAfter : Byte;
  end;

  TSeHolder = class
  private
    FSeBefore     : Byte;
    FSeColors     : TSeColors;
    FSeEmpty      : TSeColors;
    FSeFull       : TSeColors;
    FSeTones      : TSeTones;
    FSeSteps      : TSeSteps;
    FSeModes      : TSeModes;
    FSeGaps       : TSeGaps;
    FSeForty      : TSeForty;
    FSeHighBits   : TSeHighBits;
    FSeFar        : TSeFar;
    FSeBytes      : TSeBytes;
    FSeChars      : TSeChars;
    FSeLetters    : TSeLetters;
    FSeWideLetters: TSeWideLetters;
    FSeBools      : TSeBools;
    FSeBoolsOdd   : TSeBools;
    FSeAnon       : set of (saOne, saTwo, saThree);
    FSeKinds      : TSeOtherKinds;
    FSeOwnKinds   : set of TSeOtherKind;
    FSeOtherColors: DebugTarget.Sets.Other.TSeColors;
    FSeRec        : TSeRecord;
    FSeAfter      : Byte;
    function GetSeColorsCalc: TSeColors;
  public
    constructor Create(ASeed: Integer);
    function Check: Integer;
    property SeColorsProp: TSeColors read FSeColors;
    property SeColorsCalc: TSeColors read GetSeColorsCalc;
  end;

const
  SeStepPicks = [st09, st11, st13];

var
  GSeColors: TSeColors;
  GSeFar   : TSeFar;
  GSeKinds : TSeOtherKinds;

function SeTakes(ASeed, AOrdinal: Integer): Boolean;
function SeColorsOf(ASeed: Integer): TSeColors;
function SeFarOf(ASeed: Integer): TSeFar;
function SeKindsOf(ASeed: Integer): TSeOtherKinds;
function SeLettersOf(ASeed: Integer): TSeLetters;
function SeRecordOf(ASeed: Integer): TSeRecord;
function SeParams(AColors: TSeColors; AFar: TSeFar; const AChars: TSeChars; var AVar: TSeColors): Integer;
function SeLocals(ASeed: Integer): Integer;
procedure SetsProbe(ASeed: Integer);

implementation

function SeTakes(ASeed, AOrdinal: Integer): Boolean;
begin
  Result := Odd(ASeed shr (AOrdinal mod 10));
end;

function SeColorsOf(ASeed: Integer): TSeColors;
var
  C: TSeColor;
begin
  Result := [];
  for C := Low(TSeColor) to High(TSeColor) do
    if SeTakes(ASeed, Ord(C)) then
      Include(Result, C);
end;

function SeFarOf(ASeed: Integer): TSeFar;
var
  I: Integer;
begin
  Result := [];
  for I := 100 to 200 do
    if SeTakes(ASeed, I) then
      Include(Result, I);
end;

function SeKindsOf(ASeed: Integer): TSeOtherKinds;
var
  K: TSeOtherKind;
begin
  Result := [];
  for K := Low(TSeOtherKind) to High(TSeOtherKind) do
    if SeTakes(ASeed, Ord(K)) then
      Include(Result, K);
end;

function SeLettersOf(ASeed: Integer): TSeLetters;
var
  Ch: AnsiChar;
begin
  Result := [];
  for Ch := 'a' to 'z' do
    if SeTakes(ASeed, Ord(Ch)) then
      Include(Result, Ch);
end;

function SeRecordOf(ASeed: Integer): TSeRecord;
begin
  Result.SeBefore := 255;
  Result.SeColors := SeColorsOf(ASeed + 4);
  Result.SeFar := SeFarOf(ASeed + 1);
  Result.SeAfter := 255;
end;

constructor TSeHolder.Create(ASeed: Integer);
var
  B   : Byte;
  Ch  : AnsiChar;
  Flag: Boolean;
  Step: TSeStep;
  Tone: TSeTone;
begin
  inherited Create;
  FSeBefore := 255;
  FSeColors := SeColorsOf(ASeed);
  FSeEmpty := [];
  FSeFull := [Low(TSeColor)..High(TSeColor)];
  for Tone := Low(TSeTone) to High(TSeTone) do
    if SeTakes(ASeed + 1, Ord(Tone)) then
      Include(FSeTones, Tone);
  for Step := Low(TSeStep) to High(TSeStep) do
    if SeTakes(ASeed + 2, Ord(Step)) then
      Include(FSeSteps, Step);
  if SeTakes(ASeed + 3, Ord(TSeMode.Idle)) then Include(FSeModes, TSeMode.Idle);
  if SeTakes(ASeed + 3, Ord(TSeMode.Busy)) then Include(FSeModes, TSeMode.Busy);
  if SeTakes(ASeed + 3, Ord(TSeMode.Done)) then Include(FSeModes, TSeMode.Done);
  // Two elements with a name and one without: 4, 5 or 6.
  FSeGaps := [sgLow, sgHigh];
  Include(FSeGaps, TSeGap(4 + ASeed mod 3));
  for B := 0 to 39 do
    if SeTakes(ASeed + 9, B) then
      Include(FSeForty, B);
  for B := 8 to 15 do
    if SeTakes(ASeed + 4, B) then
      Include(FSeHighBits, B);
  FSeFar := SeFarOf(ASeed);
  for B := Low(Byte) to High(Byte) do
    if SeTakes(ASeed + 5, B) then
      Include(FSeBytes, B);
  for Ch := Low(AnsiChar) to High(AnsiChar) do
    if SeTakes(ASeed + 6, Ord(Ch)) then
      Include(FSeChars, Ch);
  FSeLetters := SeLettersOf(ASeed + 7);
  for Ch := 'a' to 'z' do
    if SeTakes(ASeed + 8, Ord(Ch)) then
      Include(FSeWideLetters, Ch);
  for Flag := False to True do
    if SeTakes(ASeed + 2, Ord(Flag)) then
      Include(FSeBools, Flag);
  // The bits of True and of the value 2.
  PByte(@FSeBoolsOdd)^ := $06;
  if SeTakes(ASeed + 4, Ord(saOne)) then Include(FSeAnon, saOne);
  if SeTakes(ASeed + 4, Ord(saTwo)) then Include(FSeAnon, saTwo);
  if SeTakes(ASeed + 4, Ord(saThree)) then Include(FSeAnon, saThree);
  FSeKinds := SeKindsOf(ASeed + 2);
  FSeOwnKinds := SeKindsOf(ASeed + 4);
  if SeTakes(ASeed + 4, Ord(ocCyan)) then Include(FSeOtherColors, ocCyan);
  if SeTakes(ASeed + 4, Ord(ocMagenta)) then Include(FSeOtherColors, ocMagenta);
  if SeTakes(ASeed + 4, Ord(ocAmber)) then Include(FSeOtherColors, ocAmber);
  FSeRec := SeRecordOf(ASeed);
  FSeAfter := 255;
end;

function TSeHolder.GetSeColorsCalc: TSeColors;
begin
  Result := FSeColors + [scBlack];
end;

function TSeHolder.Check: Integer;
begin
  Result := FSeBefore + FSeAfter + Ord(scRed in SeColorsCalc); // SE-BP: Check
end;

function SeParams(AColors: TSeColors; AFar: TSeFar; const AChars: TSeChars; var AVar: TSeColors): Integer;
begin
  Result := Ord(scRed in AColors) + Ord(100 in AFar) + Ord('a' in AChars) + Ord(scRed in AVar); // SE-BP: Params
end;

function SeLocals(ASeed: Integer): Integer;
var
  Ch      : AnsiChar;
  LChars  : TSeChars;
  LColors : TSeColors;
  LEmpty  : TSeColors;
  LFar    : TSeFar;
  LKinds  : TSeOtherKinds;
  LLetters: TSeLetters;
  LRec    : TSeRecord;
  LVar    : TSeColors;
begin
  LChars := [];
  for Ch := Low(AnsiChar) to High(AnsiChar) do
    if SeTakes(ASeed + 9, Ord(Ch)) then
      Include(LChars, Ch);
  LColors := SeColorsOf(ASeed + 2);
  LEmpty := [];
  LFar := SeFarOf(ASeed + 3);
  LKinds := SeKindsOf(ASeed + 1);
  LLetters := SeLettersOf(ASeed + 5);
  LRec := SeRecordOf(ASeed + 6);
  LVar := SeColorsOf(ASeed + 8);
  Result := SeParams(LColors, LFar, LChars, LVar);
  // The constant has a set type of its own; the set written in place,
  // of elements in the third byte, has none.
  if TSeStep(ASeed mod 20) in SeStepPicks then
    Inc(Result);
  if TSeStep(ASeed mod 20) in [st16, st18] then
    Inc(Result);
  Result := Result + Ord(scRed in LColors) + Ord(LEmpty = []) + Ord(100 in LFar) + Ord(okFirst in LKinds) + // SE-BP: Locals
    Ord('a' in LLetters) + LRec.SeBefore + Ord(scRed in LVar);
end;

procedure SetsProbe(ASeed: Integer);
var
  Holder: TSeHolder;
begin
  GSeColors := SeColorsOf(ASeed + 1);
  GSeFar := SeFarOf(ASeed + 2);
  GSeKinds := SeKindsOf(ASeed + 3);
  Holder := TSeHolder.Create(ASeed);
  try
    Holder.Check;
    SeLocals(ASeed);
  finally
    Holder.Free;
  end;
end;

end.
