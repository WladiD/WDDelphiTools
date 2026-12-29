unit DebugTarget.RecordParams;

// Fixture unit for Test.DPT.RecordParams: records passed by value and as
// `const`, of the sizes at which the calling conventions change what the
// caller passes -- the bytes of the record, or its address.
//
// Declared here:
//
//   * TRvOne .. TRvWide -- packed records of 1, 2, 3, 4, 5, 8, 12, 16 and
//     24 bytes; TRvNest, a record with a record in it; TRvNamed and
//     TRvText, records with a string.
//   * TRvQuad, TRvPtr, TRvPair, TRvReal, TRvSingle -- records as wide as
//     a register or half of one, of one field or two, with integers, a
//     pointer and floating-point numbers; TRvSix and TRvSeven, the sizes
//     between.
//   * RvConstSmall, RvConstBig -- `const` records in the parameter
//     registers. RvConstBig and RvValueBig have a marker on their
//     `begin` as well: there no parameter is stored or copied yet.
//   * RvConstStack -- `const` records behind four Integers, so that both
//     platforms pass them on the stack.
//   * RvValueSmall, RvValueBig, RvValueStack -- the same by value. Each
//     routine changes what it got; the caller's records stay as they
//     were.
//   * RvConstShapes, RvConstShapesMore, RvValueShapes,
//     RvValueShapesMore -- the records of the second list, `const` and
//     by value.
//   * RvStd, RvCdecl, RvPascal, RvSafecall -- both kinds with the
//     conventions that pass every parameter on the stack.
//   * TRvHost.Take -- a method: Self takes the first register.
//   * RvConstOpt -- compiled with optimisation, where a parameter stays
//     in its register.
//   * RecordParamsProbe -- the routine DebugTarget.dpr calls.
//
// Every value follows from the argument of RecordParamsProbe; the tests
// repeat the rules.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type

  TRvOne = packed record
    RvB1: Byte;
  end;

  TRvTwo = packed record
    RvW2: Word;
  end;

  TRvThree = packed record
    RvB3a: Byte;
    RvB3b: Byte;
    RvB3c: Byte;
  end;

  TRvFour = packed record
    RvW4a: Word;
    RvW4b: Word;
  end;

  TRvFive = packed record
    RvI5: Integer;
    RvB5: Byte;
  end;

  TRvEight = packed record
    RvI8a: Integer;
    RvI8b: Integer;
  end;

  TRvTwelve = packed record
    RvI12a: Integer;
    RvW12 : Word;
    RvB12 : Byte;
    RvPad : Byte;
    RvI12b: Integer;
  end;

  TRvSixteen = packed record
    RvQ16a: Int64;
    RvQ16b: Int64;
  end;

  TRvWide = packed record
    RvA: Integer;
    RvB: Integer;
    RvC: Integer;
    RvD: Integer;
    RvE: Integer;
    RvF: Integer;
  end;

  TRvNest = packed record
    RvHead : Integer;
    RvInner: TRvEight;
    RvTail : Integer;
  end;

  TRvNamed = record
    RvName : string;
    RvCount: Integer;
  end;

  TRvText = record
    RvText: string;
  end;

  TRvQuad = record
    RvQ: Int64;
  end;

  TRvPtr = record
    RvP: Pointer;
  end;

  TRvPair = record
    RvP1: Integer;
    RvP2: Integer;
  end;

  TRvReal = record
    RvReal: Double;
  end;

  TRvSingle = record
    RvSingle: Single;
  end;

  TRvSix = packed record
    RvS6a: Integer;
    RvS6b: Word;
  end;

  TRvSeven = packed record
    RvS7a: Integer;
    RvS7b: Word;
    RvS7c: Byte;
  end;

  TRvHost = class
  public
    RvBias: Integer;
    function Take(const ATwelve: TRvTwelve; ANest: TRvNest; const ANamed: TRvNamed; AText: TRvText): Integer;
  end;

procedure RecordParamsProbe(ASeed: Integer);

implementation

uses

  System.SysUtils;

var
  GRvSink: Integer;

procedure RvSink(AValue: Integer);
begin
  Inc(GRvSink, AValue);
end;

function RvConstSmall(const AOne: TRvOne; const ATwo: TRvTwo; const AThree: TRvThree;
  const AFour: TRvFour): Integer;
begin
  Result := AOne.RvB1 + ATwo.RvW2 + AThree.RvB3c + AFour.RvW4b;
  RvSink(Result); // RV-BP: ConstSmall
end;

function RvConstBig(const AFive: TRvFive; const AEight: TRvEight; const ATwelve: TRvTwelve;
  const AWide: TRvWide): Integer;
begin // RV-BP: ConstBigBegin
  Result := AFive.RvB5 + AEight.RvI8b + ATwelve.RvI12b + AWide.RvF;
  RvSink(Result); // RV-BP: ConstBig
end;

function RvConstStack(AFirst, ASecond, AThird, AFourth: Integer; const ASixteen: TRvSixteen;
  const AEight: TRvEight; const AThree: TRvThree): Integer;
begin
  Result := AFirst + ASecond + AThird + AFourth + Integer(ASixteen.RvQ16b) + AEight.RvI8b + AThree.RvB3c;
  RvSink(Result); // RV-BP: ConstStack
end;

function RvValueSmall(AOne: TRvOne; ATwo: TRvTwo; AThree: TRvThree; AFour: TRvFour): Integer;
begin
  Inc(AOne.RvB1, 50);
  Inc(ATwo.RvW2, 500);
  Inc(AThree.RvB3a, 50);
  Inc(AFour.RvW4a, 500);
  Result := AOne.RvB1 + ATwo.RvW2 + AThree.RvB3a + AFour.RvW4a;
  RvSink(Result); // RV-BP: ValueSmall
end;

function RvValueBig(AFive: TRvFive; AEight: TRvEight; ATwelve: TRvTwelve; AWide: TRvWide): Integer;
begin // RV-BP: ValueBigBegin
  Inc(AFive.RvI5, 1000);
  Inc(AEight.RvI8a, 1000);
  Inc(ATwelve.RvI12a, 1000);
  Inc(AWide.RvA, 1000);
  Result := AFive.RvI5 + AEight.RvI8a + ATwelve.RvI12a + AWide.RvA;
  RvSink(Result); // RV-BP: ValueBig
end;

function RvValueStack(AFirst, ASecond, AThird, AFourth: Integer; ASixteen: TRvSixteen; AEight: TRvEight;
  AThree: TRvThree): Integer;
begin
  Inc(ASixteen.RvQ16a, 1000);
  Inc(AEight.RvI8a, 1000);
  Inc(AThree.RvB3a, 50);
  Result := AFirst + ASecond + AThird + AFourth + Integer(ASixteen.RvQ16a) + AEight.RvI8a + AThree.RvB3a;
  RvSink(Result); // RV-BP: ValueStack
end;

function RvStd(const ACFive: TRvFive; AVFive: TRvFive; const ACThree: TRvThree; AVThree: TRvThree;
  const ACWide: TRvWide; AVWide: TRvWide): Integer; stdcall;
begin
  Inc(AVFive.RvI5, 1000);
  Inc(AVThree.RvB3a, 50);
  Inc(AVWide.RvA, 1000);
  Result := ACFive.RvI5 + AVFive.RvI5 + ACThree.RvB3a + AVThree.RvB3a + ACWide.RvA + AVWide.RvA;
  RvSink(Result); // RV-BP: Std
end;

function RvCdecl(const ACFive: TRvFive; AVFive: TRvFive; const ACThree: TRvThree; AVThree: TRvThree;
  const ACWide: TRvWide; AVWide: TRvWide): Integer; cdecl;
begin
  Inc(AVFive.RvI5, 1000);
  Inc(AVThree.RvB3a, 50);
  Inc(AVWide.RvA, 1000);
  Result := ACFive.RvI5 + AVFive.RvI5 + ACThree.RvB3a + AVThree.RvB3a + ACWide.RvA + AVWide.RvA;
  RvSink(Result); // RV-BP: Cdecl
end;

function RvPascal(const ACFive: TRvFive; AVFive: TRvFive; const ACThree: TRvThree; AVThree: TRvThree;
  const ACWide: TRvWide; AVWide: TRvWide): Integer; pascal;
begin
  Inc(AVFive.RvI5, 1000);
  Inc(AVThree.RvB3a, 50);
  Inc(AVWide.RvA, 1000);
  Result := ACFive.RvI5 + AVFive.RvI5 + ACThree.RvB3a + AVThree.RvB3a + ACWide.RvA + AVWide.RvA;
  RvSink(Result); // RV-BP: Pascal
end;

function RvSafecall(const ACFive: TRvFive; AVFive: TRvFive; const ACThree: TRvThree; AVThree: TRvThree;
  const ACWide: TRvWide; AVWide: TRvWide): Integer; safecall;
begin
  Inc(AVFive.RvI5, 1000);
  Inc(AVThree.RvB3a, 50);
  Inc(AVWide.RvA, 1000);
  Result := ACFive.RvI5 + AVFive.RvI5 + ACThree.RvB3a + AVThree.RvB3a + ACWide.RvA + AVWide.RvA;
  RvSink(Result); // RV-BP: Safecall
end;

function TRvHost.Take(const ATwelve: TRvTwelve; ANest: TRvNest; const ANamed: TRvNamed; AText: TRvText): Integer;
begin
  Inc(ANest.RvHead, 1000);
  AText.RvText := AText.RvText + '!';
  Result := RvBias + ATwelve.RvI12b + ANest.RvHead + ANamed.RvCount + Length(AText.RvText);
  RvSink(Result); // RV-BP: Method
end;

function RvConstShapes(const AQuad: TRvQuad; const APtr: TRvPtr; const APair: TRvPair;
  const AReal: TRvReal): Integer;
begin
  Result := Integer(AQuad.RvQ) + Integer(NativeUInt(APtr.RvP)) + APair.RvP2 + Trunc(AReal.RvReal);
  RvSink(Result); // RV-BP: ConstShapes
end;

function RvConstShapesMore(const ASingle: TRvSingle; const AText: TRvText; const ASix: TRvSix;
  const ASeven: TRvSeven): Integer;
begin
  Result := Trunc(ASingle.RvSingle) + Length(AText.RvText) + ASix.RvS6b + ASeven.RvS7c;
  RvSink(Result); // RV-BP: ConstShapesMore
end;

function RvValueShapes(AQuad: TRvQuad; APtr: TRvPtr; APair: TRvPair; AReal: TRvReal): Integer;
begin
  Inc(AQuad.RvQ, 1000);
  APtr.RvP := Pointer(NativeUInt(APtr.RvP) + 1000);
  Inc(APair.RvP1, 1000);
  AReal.RvReal := AReal.RvReal + 1000;
  Result := Integer(AQuad.RvQ) + Integer(NativeUInt(APtr.RvP)) + APair.RvP1 + Trunc(AReal.RvReal);
  RvSink(Result); // RV-BP: ValueShapes
end;

function RvValueShapesMore(ASingle: TRvSingle; AText: TRvText; ASix: TRvSix; ASeven: TRvSeven): Integer;
begin
  ASingle.RvSingle := ASingle.RvSingle + 1000;
  AText.RvText := AText.RvText + '!';
  Inc(ASix.RvS6a, 1000);
  Inc(ASeven.RvS7a, 1000);
  Result := Trunc(ASingle.RvSingle) + Length(AText.RvText) + ASix.RvS6a + ASeven.RvS7a;
  RvSink(Result); // RV-BP: ValueShapesMore
end;

{$O+}
function RvConstOpt(const ATwelve: TRvTwelve; const ANest: TRvNest; AWide: TRvWide): Integer;
begin
  RvSink(ATwelve.RvI12a); // RV-BP: ConstOpt
  Result := ATwelve.RvI12b + ANest.RvTail + AWide.RvF;
end;
{$O-}

procedure RecordParamsProbe(ASeed: Integer);
var
  LEight  : TRvEight;
  LFive   : TRvFive;
  LFour   : TRvFour;
  LHost   : TRvHost;
  LNamed  : TRvNamed;
  LNest   : TRvNest;
  LOne    : TRvOne;
  LPair   : TRvPair;
  LPtr    : TRvPtr;
  LQuad   : TRvQuad;
  LReal   : TRvReal;
  LSeven  : TRvSeven;
  LSingle : TRvSingle;
  LSix    : TRvSix;
  LSixteen: TRvSixteen;
  LText   : TRvText;
  LThree  : TRvThree;
  LTwelve : TRvTwelve;
  LTwo    : TRvTwo;
  LWide   : TRvWide;
begin
  LOne.RvB1 := Byte(ASeed + 1);
  LTwo.RvW2 := ASeed + 2;
  LThree.RvB3a := Byte(ASeed + 3);
  LThree.RvB3b := Byte(ASeed + 4);
  LThree.RvB3c := Byte(ASeed + 5);
  LFour.RvW4a := ASeed + 6;
  LFour.RvW4b := ASeed + 7;
  LFive.RvI5 := ASeed + 8;
  LFive.RvB5 := Byte(ASeed + 9);
  LEight.RvI8a := ASeed + 10;
  LEight.RvI8b := ASeed + 11;
  LTwelve.RvI12a := ASeed + 12;
  LTwelve.RvW12 := ASeed + 13;
  LTwelve.RvB12 := Byte(ASeed + 14);
  LTwelve.RvPad := 0;
  LTwelve.RvI12b := ASeed + 15;
  LSixteen.RvQ16a := ASeed + 16;
  LSixteen.RvQ16b := ASeed + 17;
  LWide.RvA := ASeed + 18;
  LWide.RvB := ASeed + 19;
  LWide.RvC := ASeed + 20;
  LWide.RvD := ASeed + 21;
  LWide.RvE := ASeed + 22;
  LWide.RvF := ASeed + 23;
  LNest.RvHead := ASeed + 24;
  LNest.RvInner.RvI8a := ASeed + 25;
  LNest.RvInner.RvI8b := ASeed + 26;
  LNest.RvTail := ASeed + 27;
  LNamed.RvName := 'rv' + IntToStr(ASeed);
  LNamed.RvCount := ASeed + 28;
  LText.RvText := 'tx' + IntToStr(ASeed);
  LQuad.RvQ := ASeed + 40;
  LPtr.RvP := Pointer(NativeUInt(ASeed + 41));
  LPair.RvP1 := ASeed + 42;
  LPair.RvP2 := ASeed + 43;
  LReal.RvReal := ASeed + 44;
  LSingle.RvSingle := ASeed + 45;
  LSix.RvS6a := ASeed + 46;
  LSix.RvS6b := ASeed + 47;
  LSeven.RvS7a := ASeed + 48;
  LSeven.RvS7b := ASeed + 49;
  LSeven.RvS7c := Byte(ASeed + 50);

  RvSink(RvConstSmall(LOne, LTwo, LThree, LFour));
  RvSink(RvConstBig(LFive, LEight, LTwelve, LWide));
  RvSink(RvConstStack(ASeed + 30, ASeed + 31, ASeed + 32, ASeed + 33, LSixteen, LEight, LThree));
  RvSink(RvValueSmall(LOne, LTwo, LThree, LFour));
  RvSink(RvValueBig(LFive, LEight, LTwelve, LWide));
  RvSink(RvValueStack(ASeed + 30, ASeed + 31, ASeed + 32, ASeed + 33, LSixteen, LEight, LThree));
  RvSink(RvStd(LFive, LFive, LThree, LThree, LWide, LWide));
  RvSink(RvCdecl(LFive, LFive, LThree, LThree, LWide, LWide));
  RvSink(RvPascal(LFive, LFive, LThree, LThree, LWide, LWide));
  RvSink(RvSafecall(LFive, LFive, LThree, LThree, LWide, LWide));
  LHost := TRvHost.Create;
  try
    LHost.RvBias := ASeed + 29;
    RvSink(LHost.Take(LTwelve, LNest, LNamed, LText));
  finally
    LHost.Free;
  end;
  RvSink(RvConstOpt(LTwelve, LNest, LWide));
  RvSink(RvConstShapes(LQuad, LPtr, LPair, LReal));
  RvSink(RvConstShapesMore(LSingle, LText, LSix, LSeven));
  RvSink(RvValueShapes(LQuad, LPtr, LPair, LReal));
  RvSink(RvValueShapesMore(LSingle, LText, LSix, LSeven));
  RvSink(LOne.RvB1 + LEight.RvI8a + LWide.RvA + LNest.RvHead + Length(LText.RvText));
end;

end.
