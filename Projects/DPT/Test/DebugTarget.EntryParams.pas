unit DebugTarget.EntryParams;

// Fixture unit for Test.DPT.EntryParams: routines paused on their
// `begin`, where the caller has passed every parameter and the routine
// has stored or copied none. The question is where a parameter is then
// whose address the caller pushed and whose record names the copy the
// routine is about to make, and what the calling convention of the
// routine says about it.
//
// Declared here:
//
//   * TEpWide (a record of 24 bytes), TEpSet32 (a set of 32 bytes),
//     TEpArr8 (an array of 8 bytes), TEpShort7 (a short string of 8
//     bytes), TEpObj (an object of 12 bytes) -- types whose value a
//     caller passes the address of, beside a Variant.
//   * EpRegBehind, EpRegBetween, EpRegAlone, TEpHost.Take, EpRegResult,
//     EpRegWidths -- the register convention: parameters passed by
//     value behind the registers, with a pushed parameter behind them,
//     between two, with none, in a method, beside the pointer to the
//     result, and above a pushed Extended.
//   * EpOuter with the nested EpInner -- a routine that gets the frame
//     of the one around it.
//   * EpStd, EpCdecl, EpPascal, EpSafecall -- the same parameter list
//     under the conventions that pass nothing in a register on Win32.
//   * EpStdConst, EpPascalConst -- `const` parameters under two of them.
//   * EpStdShort, EpCdeclVar -- one parameter and no other to go by.
//   * EpStdOpen -- an open array passed by value under stdcall.
//   * EpStdWidths, EpStdAfterWide -- under stdcall, a parameter above a
//     pushed Extended and one above a record and a Variant pushed whole.
//   * TEpRec8, TEpSet8, TEpObj8 (a record, a set and an object of 8
//     bytes, the width of a 64-bit register), TEpArr4, TEpArr5, TEpArr16
//     (arrays that fit a 32-bit register, fit none and need two), and
//     EpStdEights, EpStdEightsConst, EpRegEights, EpRegEightsConst,
//     EpPascalEights, EpPascalEightsConst -- parameters of these types
//     by value and `const` under stdcall, the register convention and
//     pascal. EpCdeclEights and EpSafecallEights have the same list by
//     value under the two other conventions and no marker: what their
//     records name is compared with the rule.
//   * EpStdResult, EpCdeclResult, EpPascalResult, EpSafecallResult,
//     EpRegFirstResult, TEpHost.Make -- functions that return a record
//     and take a short string by value as their first parameter: where
//     the pointer for the result stands under each convention.
//   * TEpObj3, TEpObj5 (objects of a size no register has) and
//     EpStdObjects, EpRegObjects -- objects by value.
//   * EpOuterFirst with the nested EpInnerFirst -- a short string by
//     value as the first parameter behind the frame of the routine
//     around.
//   * TEpRec1, TEpRec2, TEpRec4 (records that fit a register on both
//     platforms), TEpEvent (a method pointer) and EpStdSmall,
//     EpStdSmallConst -- parameters of these types under stdcall.
//   * EpOptText, TEpHost.OptName, EpOptOuter with the nested EpOptInner
//     and EpOptInnerText, TEpHost.OptMake, EpOptCopy -- compiled with
//     optimisation: a function with a pointer for its result, a method
//     like it, a nested routine and a nested function, a static class
//     function, and a function with a record passed by value in front.
//     The routine keeps its parameters where it likes, so that their
//     records say nothing of the place they arrive in.
//   * TEpEmpty (a record without fields) and EpOptEmpty, EpOptEmptyText,
//     EpOptEmptySafe (compiled with optimisation), EpEmptyConst,
//     EpEmptyStd, EpEmptyText -- a parameter of that type by value, as
//     const and under stdcall and safecall, in front of and between
//     other parameters, in procedures and in functions with a pointer
//     for their result. EpOptEmptyVar has it as var, where its address
//     is passed, and EpEmptyFar twice, in front of four integers and
//     behind them, with a record the routine copies as the last
//     parameter.
//   * EpAsmStd (written in assembler) and EpAlignedStd, EpAligned8Std,
//     EpAligned2Std, EpAligned1Std (the same body under {$CODEALIGN 16},
//     8, 2 and 1) -- stdcall functions whose proc records differ in the
//     byte of the code alignment alone.
//   * EntryParamsProbe -- the routine DebugTarget.dpr calls.
//
// Every routine has a marker on its `begin`; those of the conventions
// that pass nothing in a register have one in their body as well,
// behind a change of each parameter passed by value. A routine has a
// number, and the value of its parameter J follows from that number, J
// and the argument of EntryParamsProbe (EpInt, EpStart). The tests
// repeat the rules.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type

  TEpEmpty = record
  end;

  TEpWide = packed record
    EpA: Integer;
    EpB: Integer;
    EpC: Integer;
    EpD: Integer;
    EpE: Integer;
    EpF: Integer;
  end;

  TEpSet32  = set of Byte;
  TEpArr8   = array[0..7] of Byte;
  TEpShort7 = string[7];

  TEpObj = object
    EoA: Integer;
    EoB: Integer;
    EoC: Integer;
  end;

  // Structured types of eight bytes, the width of a 64-bit register,
  // and arrays that fit a 32-bit one, fit no register and need two.
  TEpRec8 = packed record
    ErA: Integer;
    ErB: Integer;
  end;

  TEpSet8  = set of 0..63;
  TEpArr4  = array[0..3] of Byte;
  TEpArr5  = array[0..4] of Byte;
  TEpArr16 = array[0..15] of Byte;

  TEpObj8 = object
    E8A: Integer;
    E8B: Integer;
  end;

  // Objects of a size no register has.
  TEpObj3 = packed object
    E3A: Byte;
    E3B: Byte;
    E3C: Byte;
  end;

  TEpObj5 = packed object
    E5A: Byte;
    E5B: Integer;
  end;

  // Records that fit a register on both platforms, and a method pointer.
  TEpRec1 = packed record
    R1A: Byte;
  end;

  TEpRec2 = packed record
    R2A: Word;
  end;

  TEpRec4 = packed record
    R4A: Integer;
  end;

  TEpEvent = procedure(ASender: Integer) of object;

  TEpHost = class
  public
    function Take(AOne, ATwo: Integer; AArr: TEpArr8; ASet: TEpSet32): Integer;
    function Make(AShort: TEpShort7; ALast: Integer): TEpWide;
    function OptName(AFirst, ASecond: Integer): string;
    class function OptMake(AFirst, ASecond: Integer): TEpWide; static;
  end;

procedure EntryParamsProbe(ASeed: Integer);

implementation

uses

  System.SysUtils,
  System.Variants;

var
  GEpSeed: Integer;
  GEpSink: Integer;

procedure EpSink(AValue: Integer);
begin
  Inc(GEpSink, AValue);
end;

// The value of the Integer parameter AParam of the routine ARoutine.
function EpInt(ARoutine, AParam: Integer): Integer;
begin
  Result := GEpSeed + 100 * ARoutine + AParam;
end;

// The first of the consecutive bytes a structured parameter is filled
// with.
function EpStart(ARoutine, AParam: Integer): Integer;
begin
  Result := GEpSeed + 16 * ARoutine + 3 * AParam;
end;

procedure EpFill(var ADest; ASize, AStart: Integer);
var
  P: PByte;
begin
  P := @ADest;
  for var I: Integer := 0 to ASize - 1 do
  begin
    P^ := Byte(AStart + I);
    Inc(P);
  end;
end;

// What a routine does to a parameter passed by value: one more in its
// first byte.
procedure EpTouch(var ADest);
begin
  Inc(PByte(@ADest)^);
end;

function EpWideOf(ARoutine, AParam: Integer): TEpWide;
begin
  EpFill(Result, SizeOf(Result), EpStart(ARoutine, AParam));
end;

function EpSetOf(ARoutine, AParam: Integer): TEpSet32;
begin
  EpFill(Result, SizeOf(Result), EpStart(ARoutine, AParam));
end;

function EpArrOf(ARoutine, AParam: Integer): TEpArr8;
begin
  EpFill(Result, SizeOf(Result), EpStart(ARoutine, AParam));
end;

// 'e', a letter for the routine, a digit for the parameter.
function EpShortOf(ARoutine, AParam: Integer): TEpShort7;
begin
  Result[0] := #3;
  Result[1] := 'e';
  Result[2] := AnsiChar(Ord('a') + ARoutine);
  Result[3] := AnsiChar(Ord('0') + AParam);
end;

function EpObjOf(ARoutine, AParam: Integer): TEpObj;
begin
  EpFill(Result, SizeOf(Result), EpStart(ARoutine, AParam));
end;

function EpVarOf(ARoutine, AParam: Integer): Variant;
begin
  Result := EpInt(ARoutine, AParam);
end;

function EpInt64Of(ARoutine, AParam: Integer): Int64;
begin
  Result := (Int64(AParam + 1) shl 32) + EpInt(ARoutine, AParam);
end;

function EpDoubleOf(ARoutine, AParam: Integer): Double;
begin
  Result := EpInt(ARoutine, AParam) + 0.5;
end;

// Routine 0.
function EpRegBehind(AOne, ATwo, AThree: Integer; AWide: TEpWide; ALast: Integer): Integer;
begin // EP-BP: RegBehindBegin
  EpTouch(AWide);
  Result := AOne + ATwo + AThree + AWide.EpA + ALast;
  EpSink(Result);
end;

// Routine 1.
function EpRegBetween(AOne, ATwo, AThree: Integer; AFirst: Int64; AWide: TEpWide; ASet: TEpSet32;
  ALast: Double): Integer;
begin // EP-BP: RegBetweenBegin
  EpTouch(AWide);
  EpTouch(ASet);
  Result := AOne + ATwo + AThree + Integer(AFirst) + AWide.EpA + Ord(1 in ASet) + Trunc(ALast);
  EpSink(Result);
end;

// Routine 2.
function EpRegAlone(AOne, ATwo, AThree: Integer; AWide: TEpWide; AVar: Variant; AShort: TEpShort7): Integer;
begin // EP-BP: RegAloneBegin
  EpTouch(AWide);
  AVar := AVar + 1;
  AShort[1] := Succ(AShort[1]);
  Result := AOne + ATwo + AThree + AWide.EpA + Integer(AVar) + Length(AShort);
  EpSink(Result);
end;

// Routine 3.
function TEpHost.Take(AOne, ATwo: Integer; AArr: TEpArr8; ASet: TEpSet32): Integer;
begin // EP-BP: TakeBegin
  EpTouch(AArr);
  EpTouch(ASet);
  Result := AOne + ATwo + AArr[0] + Ord(1 in ASet);
  EpSink(Result);
end;

// Routine 4.
function EpRegResult(AOne, ATwo, AThree: Integer; AWide: TEpWide): TEpWide;
begin // EP-BP: RegResultBegin
  EpTouch(AWide);
  Result := AWide;
  Result.EpF := AOne + ATwo + AThree;
  EpSink(Result.EpF);
end;

// Routine 5: EpInner.
function EpOuter(ABase: Integer; const AWide: TEpWide): Integer;
var
  LBase: Integer;

  function EpInner(AOne, ATwo, AThree: Integer; AWide: TEpWide; ALast: Integer): Integer;
  begin // EP-BP: InnerBegin
    EpTouch(AWide);
    Result := LBase + AOne + ATwo + AThree + AWide.EpA + ALast;
    EpSink(Result);
  end;

begin
  LBase := ABase;
  Result := EpInner(EpInt(5, 0), EpInt(5, 1), EpInt(5, 2), AWide, EpInt(5, 4));
end;

// Routine 6.
function EpStd(AFirst: Integer; AWide: TEpWide; ASet: TEpSet32; AArr: TEpArr8; AShort: TEpShort7; AVar: Variant;
  AObj: TEpObj; ALast: Integer): Integer; stdcall;
begin // EP-BP: StdBegin
  EpTouch(AWide);
  EpTouch(ASet);
  EpTouch(AArr);
  AShort[1] := Succ(AShort[1]);
  AVar := AVar + 1;
  EpTouch(AObj);
  Result := AFirst + AWide.EpA + Ord(1 in ASet) + AArr[0] + Length(AShort) + Integer(AVar) + AObj.EoA + ALast;
  EpSink(Result); // EP-BP: Std
end;

// Routine 7.
function EpCdecl(AFirst: Integer; AWide: TEpWide; ASet: TEpSet32; AArr: TEpArr8; AShort: TEpShort7; AVar: Variant;
  AObj: TEpObj; ALast: Integer): Integer; cdecl;
begin // EP-BP: CdeclBegin
  EpTouch(AWide);
  EpTouch(ASet);
  EpTouch(AArr);
  AShort[1] := Succ(AShort[1]);
  AVar := AVar + 1;
  EpTouch(AObj);
  Result := AFirst + AWide.EpA + Ord(1 in ASet) + AArr[0] + Length(AShort) + Integer(AVar) + AObj.EoA + ALast;
  EpSink(Result); // EP-BP: Cdecl
end;

// Routine 8.
function EpPascal(AFirst: Integer; AWide: TEpWide; ASet: TEpSet32; AArr: TEpArr8; AShort: TEpShort7; AVar: Variant;
  AObj: TEpObj; ALast: Integer): Integer; pascal;
begin // EP-BP: PascalBegin
  EpTouch(AWide);
  EpTouch(ASet);
  EpTouch(AArr);
  AShort[1] := Succ(AShort[1]);
  AVar := AVar + 1;
  EpTouch(AObj);
  Result := AFirst + AWide.EpA + Ord(1 in ASet) + AArr[0] + Length(AShort) + Integer(AVar) + AObj.EoA + ALast;
  EpSink(Result); // EP-BP: Pascal
end;

// Routine 9.
function EpSafecall(AFirst: Integer; AWide: TEpWide; ASet: TEpSet32; AArr: TEpArr8; AShort: TEpShort7; AVar: Variant;
  AObj: TEpObj; ALast: Integer): Integer; safecall;
begin // EP-BP: SafecallBegin
  EpTouch(AWide);
  EpTouch(ASet);
  EpTouch(AArr);
  AShort[1] := Succ(AShort[1]);
  AVar := AVar + 1;
  EpTouch(AObj);
  Result := AFirst + AWide.EpA + Ord(1 in ASet) + AArr[0] + Length(AShort) + Integer(AVar) + AObj.EoA + ALast;
  EpSink(Result); // EP-BP: Safecall
end;

// Routine 10.
function EpStdConst(const ASet: TEpSet32; const AArr: TEpArr8; const AShort: TEpShort7; const ALong: ShortString;
  const AVar: Variant): Integer; stdcall;
begin // EP-BP: StdConstBegin
  Result := Ord(1 in ASet) + AArr[0] + Length(AShort) + Length(ALong) + Integer(AVar);
  EpSink(Result); // EP-BP: StdConst
end;

// Routine 11.
function EpPascalConst(const ASet: TEpSet32; const AArr: TEpArr8; const AShort: TEpShort7; const ALong: ShortString;
  const AVar: Variant): Integer; pascal;
begin // EP-BP: PascalConstBegin
  Result := Ord(1 in ASet) + AArr[0] + Length(AShort) + Length(ALong) + Integer(AVar);
  EpSink(Result); // EP-BP: PascalConst
end;

// Routine 12.
function EpStdShort(AShort: TEpShort7): Integer; stdcall;
begin // EP-BP: StdShortBegin
  AShort[1] := Succ(AShort[1]);
  Result := Length(AShort) + Ord(AShort[1]);
  EpSink(Result); // EP-BP: StdShort
end;

// Routine 13.
function EpCdeclVar(AVar: Variant): Integer; cdecl;
begin // EP-BP: CdeclVarBegin
  AVar := AVar + 1;
  Result := Integer(AVar);
  EpSink(Result); // EP-BP: CdeclVar
end;

// Routine 14.
function EpStdOpen(AFirst: Integer; AOpen: array of Integer; ALast: Integer): Integer; stdcall;
begin // EP-BP: StdOpenBegin
  Inc(AOpen[0]);
  Result := AFirst + AOpen[0] + AOpen[High(AOpen)] + ALast;
  EpSink(Result); // EP-BP: StdOpen
end;

// Routine 15.
function EpRegWidths(AOne, ATwo, AThree: Integer; AWide: TEpWide; AExt: Extended): Integer;
begin // EP-BP: RegWidthsBegin
  EpTouch(AWide);
  Result := AOne + ATwo + AThree + AWide.EpA + Trunc(AExt);
  EpSink(Result);
end;

// Routine 16.
function EpStdWidths(AExt: Extended; AShort: TEpShort7): Integer; stdcall;
begin // EP-BP: StdWidthsBegin
  AShort[1] := Succ(AShort[1]);
  Result := Trunc(AExt) + Length(AShort);
  EpSink(Result);
end;

// Routine 17.
function EpStdAfterWide(AWide: TEpWide; AVar: Variant; AArr: TEpArr8): Integer; stdcall;
begin // EP-BP: StdAfterWideBegin
  EpTouch(AArr);
  Result := AWide.EpA + Integer(AVar) + AArr[0];
  EpSink(Result);
end;

// Routine 18.
function EpStdEights(ARec8: TEpRec8; ASet8: TEpSet8; AObj8: TEpObj8; AArr8: TEpArr8; AArr4: TEpArr4;
  AArr5: TEpArr5; AArr16: TEpArr16): Integer; stdcall;
begin // EP-BP: StdEightsBegin
  EpTouch(ARec8);
  EpTouch(ASet8);
  EpTouch(AObj8);
  EpTouch(AArr8);
  EpTouch(AArr4);
  EpTouch(AArr5);
  EpTouch(AArr16);
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result); // EP-BP: StdEights
end;

// Routine 19.
function EpStdEightsConst(const ARec8: TEpRec8; const ASet8: TEpSet8; const AObj8: TEpObj8;
  const AArr8: TEpArr8; const AArr4: TEpArr4; const AArr5: TEpArr5; const AArr16: TEpArr16): Integer; stdcall;
begin // EP-BP: StdEightsConstBegin
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result); // EP-BP: StdEightsConst
end;

// Routine 20.
function EpRegEights(ARec8: TEpRec8; ASet8: TEpSet8; AObj8: TEpObj8; AArr8: TEpArr8; AArr4: TEpArr4;
  AArr5: TEpArr5; AArr16: TEpArr16): Integer;
begin // EP-BP: RegEightsBegin
  EpTouch(ARec8);
  EpTouch(ASet8);
  EpTouch(AObj8);
  EpTouch(AArr8);
  EpTouch(AArr4);
  EpTouch(AArr5);
  EpTouch(AArr16);
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result); // EP-BP: RegEights
end;

// Routine 21.
function EpRegEightsConst(const ARec8: TEpRec8; const ASet8: TEpSet8; const AObj8: TEpObj8;
  const AArr8: TEpArr8; const AArr4: TEpArr4; const AArr5: TEpArr5; const AArr16: TEpArr16): Integer;
begin // EP-BP: RegEightsConstBegin
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result); // EP-BP: RegEightsConst
end;

// Routine 22.
function EpStdResult(AShort: TEpShort7; ALast: Integer): TEpWide; stdcall;
begin // EP-BP: StdResultBegin
  AShort[1] := Succ(AShort[1]);
  EpFill(Result, SizeOf(Result), ALast + Ord(AShort[1]));
end;

// Routine 23.
function EpCdeclResult(AShort: TEpShort7; ALast: Integer): TEpWide; cdecl;
begin // EP-BP: CdeclResultBegin
  AShort[1] := Succ(AShort[1]);
  EpFill(Result, SizeOf(Result), ALast + Ord(AShort[1]));
end;

// Routine 24.
function EpPascalResult(AShort: TEpShort7; ALast: Integer): TEpWide; pascal;
begin // EP-BP: PascalResultBegin
  AShort[1] := Succ(AShort[1]);
  EpFill(Result, SizeOf(Result), ALast + Ord(AShort[1]));
end;

// Routine 25.
function EpSafecallResult(AShort: TEpShort7; ALast: Integer): TEpWide; safecall;
begin // EP-BP: SafecallResultBegin
  AShort[1] := Succ(AShort[1]);
  EpFill(Result, SizeOf(Result), ALast + Ord(AShort[1]));
end;

// Routine 26.
function EpRegFirstResult(AShort: TEpShort7; ALast: Integer): TEpWide;
begin // EP-BP: RegFirstResultBegin
  AShort[1] := Succ(AShort[1]);
  EpFill(Result, SizeOf(Result), ALast + Ord(AShort[1]));
end;

// Routine 27.
function TEpHost.Make(AShort: TEpShort7; ALast: Integer): TEpWide;
begin // EP-BP: MakeBegin
  AShort[1] := Succ(AShort[1]);
  EpFill(Result, SizeOf(Result), ALast + Ord(AShort[1]));
end;

// Routine 28.
function EpStdObjects(AObj3: TEpObj3; AObj5: TEpObj5; AObj8: TEpObj8): Integer; stdcall;
begin // EP-BP: StdObjectsBegin
  EpTouch(AObj3);
  EpTouch(AObj5);
  EpTouch(AObj8);
  Result := AObj3.E3A + AObj5.E5A + AObj8.E8A;
  EpSink(Result); // EP-BP: StdObjects
end;

// Routine 29.
function EpRegObjects(AObj3: TEpObj3; AObj5: TEpObj5; AObj8: TEpObj8): Integer;
begin // EP-BP: RegObjectsBegin
  EpTouch(AObj3);
  EpTouch(AObj5);
  EpTouch(AObj8);
  Result := AObj3.E3A + AObj5.E5A + AObj8.E8A;
  EpSink(Result); // EP-BP: RegObjects
end;

// Routine 30: EpInnerFirst.
function EpOuterFirst(ABase: Integer): Integer;
var
  LBase: Integer;

  function EpInnerFirst(AShort: TEpShort7; ALast: Integer): Integer;
  begin // EP-BP: InnerFirstBegin
    AShort[1] := Succ(AShort[1]);
    Result := LBase + Ord(AShort[1]) + ALast;
    EpSink(Result);
  end;

begin
  LBase := ABase;
  Result := EpInnerFirst(EpShortOf(30, 0), EpInt(30, 1));
end;

// Routine 31.
function EpPascalEights(ARec8: TEpRec8; ASet8: TEpSet8; AObj8: TEpObj8; AArr8: TEpArr8; AArr4: TEpArr4;
  AArr5: TEpArr5; AArr16: TEpArr16): Integer; pascal;
begin // EP-BP: PascalEightsBegin
  EpTouch(ARec8);
  EpTouch(ASet8);
  EpTouch(AObj8);
  EpTouch(AArr8);
  EpTouch(AArr4);
  EpTouch(AArr5);
  EpTouch(AArr16);
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result); // EP-BP: PascalEights
end;

// Routine 32.
function EpPascalEightsConst(const ARec8: TEpRec8; const ASet8: TEpSet8; const AObj8: TEpObj8;
  const AArr8: TEpArr8; const AArr4: TEpArr4; const AArr5: TEpArr5; const AArr16: TEpArr16): Integer; pascal;
begin // EP-BP: PascalEightsConstBegin
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result); // EP-BP: PascalEightsConst
end;

// Routine 33.
function EpStdSmall(ARec1: TEpRec1; ARec2: TEpRec2; ARec4: TEpRec4; AEvent: TEpEvent;
  ALast: Integer): Integer; stdcall;
begin // EP-BP: StdSmallBegin
  EpTouch(ARec1);
  EpTouch(ARec2);
  EpTouch(ARec4);
  EpTouch(TMethod(AEvent));
  Result := ARec1.R1A + ARec2.R2A + ARec4.R4A + PByte(@TMethod(AEvent))^ + ALast;
  EpSink(Result); // EP-BP: StdSmall
end;

// Routine 34.
function EpStdSmallConst(const ARec1: TEpRec1; const ARec2: TEpRec2; const ARec4: TEpRec4;
  const AEvent: TEpEvent; ALast: Integer): Integer; stdcall;
begin // EP-BP: StdSmallConstBegin
  Result := ARec1.R1A + ARec2.R2A + ARec4.R4A + PByte(@TMethod(AEvent))^ + ALast;
  EpSink(Result); // EP-BP: StdSmallConst
end;

// Routine 35.
function EpCdeclEights(ARec8: TEpRec8; ASet8: TEpSet8; AObj8: TEpObj8; AArr8: TEpArr8; AArr4: TEpArr4;
  AArr5: TEpArr5; AArr16: TEpArr16): Integer; cdecl;
begin
  EpTouch(ARec8);
  EpTouch(ASet8);
  EpTouch(AObj8);
  EpTouch(AArr8);
  EpTouch(AArr4);
  EpTouch(AArr5);
  EpTouch(AArr16);
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result);
end;

// Routine 36.
function EpSafecallEights(ARec8: TEpRec8; ASet8: TEpSet8; AObj8: TEpObj8; AArr8: TEpArr8; AArr4: TEpArr4;
  AArr5: TEpArr5; AArr16: TEpArr16): Integer; safecall;
begin
  EpTouch(ARec8);
  EpTouch(ASet8);
  EpTouch(AObj8);
  EpTouch(AArr8);
  EpTouch(AArr4);
  EpTouch(AArr5);
  EpTouch(AArr16);
  Result := ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A + AArr8[0] + AArr4[0] + AArr5[0] + AArr16[0];
  EpSink(Result);
end;

// 37: written in assembler.
function EpAsmStd(AFirst, ASecond: Integer): Integer; stdcall;
asm
{$IFDEF CPUX64}
  lea eax, [rcx + rdx]
{$ELSE}
  mov eax, AFirst
  add eax, ASecond
{$ENDIF}
end;

// 38 .. 41: their code aligned to 16, 8, 2 bytes and not at all; the
// bodies follow the probe, so that the directives apply to nothing else.
function EpAlignedStd(AFirst, ASecond: Integer): Integer; stdcall; forward;
function EpAligned8Std(AFirst, ASecond: Integer): Integer; stdcall; forward;
function EpAligned2Std(AFirst, ASecond: Integer): Integer; stdcall; forward;
function EpAligned1Std(AFirst, ASecond: Integer): Integer; stdcall; forward;

{$O+}
// Routine 42.
function EpOptText(AFirst, ASecond: Integer): string;
begin // EP-BP: OptTextBegin
  Result := IntToStr(AFirst);
  Result := Result + IntToStr(ASecond);
  EpSink(Length(Result));
end;

// Routine 43.
function TEpHost.OptName(AFirst, ASecond: Integer): string;
begin // EP-BP: OptNameBegin
  Result := IntToStr(AFirst);
  Result := Result + IntToStr(ASecond);
  EpSink(Length(Result));
end;

// Routines 44 and 45: EpOptInner and EpOptInnerText.
function EpOptOuter(ABase: Integer): Integer;
var
  LBase: Integer;

  function EpOptInner(AFirst, ASecond: Integer): Integer;
  begin // EP-BP: OptInnerBegin
    EpSink(AFirst);
    EpSink(ASecond);
    Result := LBase + AFirst + ASecond;
  end;

  function EpOptInnerText(AFirst, ASecond: Integer): string;
  begin // EP-BP: OptInnerTextBegin
    Result := IntToStr(LBase + AFirst);
    Result := Result + IntToStr(ASecond);
    EpSink(Length(Result));
  end;

begin
  LBase := ABase;
  Result := EpOptInner(EpInt(44, 0), EpInt(44, 1));
  Result := Result + Length(EpOptInnerText(EpInt(45, 0), EpInt(45, 1)));
end;

// Routine 46.
class function TEpHost.OptMake(AFirst, ASecond: Integer): TEpWide;
begin // EP-BP: OptMakeBegin
  EpSink(AFirst);
  EpSink(ASecond);
  Result.EpA := AFirst;
  Result.EpB := ASecond;
  Result.EpC := 0;
  Result.EpD := 0;
  Result.EpE := 0;
  Result.EpF := AFirst + ASecond;
end;

// Routine 47.
function EpOptCopy(AWide: TEpWide; AFirst, ASecond: Integer): string;
begin // EP-BP: OptCopyBegin
  Inc(AWide.EpA);
  Result := IntToStr(AWide.EpA + AFirst);
  Result := Result + IntToStr(ASecond);
  EpSink(Length(Result));
end;

// Routine 48.
function EpOptEmpty(AEmpty: TEpEmpty; AFirst, ASecond: Integer): Integer;
begin // EP-BP: OptEmptyBegin
  Result := AFirst + ASecond;
  EpSink(Result);
end;

// Routine 49.
function EpOptEmptyText(AFirst: Integer; const AEmpty: TEpEmpty; ASecond: Integer): string;
begin // EP-BP: OptEmptyTextBegin
  Result := IntToStr(AFirst);
  Result := Result + IntToStr(ASecond);
  EpSink(Length(Result));
end;

// Routine 52.
function EpOptEmptySafe(AEmpty: TEpEmpty; AFirst, ASecond: Integer): string; safecall;
begin // EP-BP: OptEmptySafeBegin
  Result := IntToStr(AFirst);
  Result := Result + IntToStr(ASecond);
  EpSink(Length(Result));
end;

// Routine 54.
function EpOptEmptyVar(var AEmpty: TEpEmpty; AFirst, ASecond: Integer): Integer;
begin // EP-BP: OptEmptyVarBegin
  Result := AFirst + ASecond;
  EpSink(Result);
end;
{$O-}

// Routine 50.
function EpEmptyConst(const AEmpty: TEpEmpty; AFirst, ASecond: Integer): Integer;
begin // EP-BP: EmptyConstBegin
  Result := AFirst + ASecond;
  EpSink(Result);
end;

// Routine 51.
function EpEmptyStd(AEmpty: TEpEmpty; AFirst, ASecond: Integer): Integer; stdcall;
begin // EP-BP: EmptyStdBegin
  Result := AFirst + ASecond;
  EpSink(Result);
end;

// Routine 53.
function EpEmptyText(AEmpty: TEpEmpty; AFirst, ASecond: Integer): string;
begin // EP-BP: EmptyTextBegin
  Result := IntToStr(AFirst);
  Result := Result + IntToStr(ASecond);
  EpSink(Length(Result));
end;

// Routine 55.
function EpEmptyFar(AEmpty: TEpEmpty; AOne, ATwo, AThree, AFour: Integer; AOther: TEpEmpty; AWide: TEpWide): Integer;
begin // EP-BP: EmptyFarBegin
  Inc(AWide.EpA);
  Result := AOne + ATwo + AThree + AFour + AWide.EpA;
  EpSink(Result);
end;

procedure EntryParamsProbe(ASeed: Integer);
var
  LArr4 : TEpArr4;
  LArr5 : TEpArr5;
  LArr8 : TEpArr8;
  LArr16: TEpArr16;
  LEvent: TEpEvent;
  LHost : TEpHost;
  LLong : ShortString;
  LObj3 : TEpObj3;
  LObj5 : TEpObj5;
  LObj8 : TEpObj8;
  LRec1 : TEpRec1;
  LRec2 : TEpRec2;
  LRec4 : TEpRec4;
  LRec8 : TEpRec8;
  LSet8 : TEpSet8;
  LEmpty: TEpEmpty;
  LWide : TEpWide;

  // The arguments of the routine ARoutine that takes the structured
  // types of eight bytes and the arrays.
  procedure FillEights(ARoutine: Integer);
  begin
    EpFill(LRec8, SizeOf(LRec8), EpStart(ARoutine, 0));
    EpFill(LSet8, SizeOf(LSet8), EpStart(ARoutine, 1));
    EpFill(LObj8, SizeOf(LObj8), EpStart(ARoutine, 2));
    EpFill(LArr8, SizeOf(LArr8), EpStart(ARoutine, 3));
    EpFill(LArr4, SizeOf(LArr4), EpStart(ARoutine, 4));
    EpFill(LArr5, SizeOf(LArr5), EpStart(ARoutine, 5));
    EpFill(LArr16, SizeOf(LArr16), EpStart(ARoutine, 6));
  end;

  // The arguments of the routine ARoutine that takes the small records
  // and the method pointer.
  procedure FillSmall(ARoutine: Integer);
  begin
    EpFill(LRec1, SizeOf(LRec1), EpStart(ARoutine, 0));
    EpFill(LRec2, SizeOf(LRec2), EpStart(ARoutine, 1));
    EpFill(LRec4, SizeOf(LRec4), EpStart(ARoutine, 2));
    EpFill(TMethod(LEvent), SizeOf(TMethod), EpStart(ARoutine, 3));
  end;

begin
  GEpSeed := ASeed;
  EpSink(EpRegBehind(EpInt(0, 0), EpInt(0, 1), EpInt(0, 2), EpWideOf(0, 3), EpInt(0, 4)));
  EpSink(EpRegBetween(EpInt(1, 0), EpInt(1, 1), EpInt(1, 2), EpInt64Of(1, 3), EpWideOf(1, 4), EpSetOf(1, 5),
    EpDoubleOf(1, 6)));
  EpSink(EpRegAlone(EpInt(2, 0), EpInt(2, 1), EpInt(2, 2), EpWideOf(2, 3), EpVarOf(2, 4), EpShortOf(2, 5)));
  LHost := TEpHost.Create;
  try
    EpSink(LHost.Take(EpInt(3, 0), EpInt(3, 1), EpArrOf(3, 2), EpSetOf(3, 3)));
  finally
    LHost.Free;
  end;
  LWide := EpRegResult(EpInt(4, 0), EpInt(4, 1), EpInt(4, 2), EpWideOf(4, 3));
  EpSink(LWide.EpF);
  EpSink(EpOuter(ASeed, EpWideOf(5, 3)));
  EpSink(EpRegWidths(EpInt(15, 0), EpInt(15, 1), EpInt(15, 2), EpWideOf(15, 3), EpInt(15, 4)));
  EpSink(EpStd(EpInt(6, 0), EpWideOf(6, 1), EpSetOf(6, 2), EpArrOf(6, 3), EpShortOf(6, 4), EpVarOf(6, 5),
    EpObjOf(6, 6), EpInt(6, 7)));
  EpSink(EpCdecl(EpInt(7, 0), EpWideOf(7, 1), EpSetOf(7, 2), EpArrOf(7, 3), EpShortOf(7, 4), EpVarOf(7, 5),
    EpObjOf(7, 6), EpInt(7, 7)));
  EpSink(EpPascal(EpInt(8, 0), EpWideOf(8, 1), EpSetOf(8, 2), EpArrOf(8, 3), EpShortOf(8, 4), EpVarOf(8, 5),
    EpObjOf(8, 6), EpInt(8, 7)));
  EpSink(EpSafecall(EpInt(9, 0), EpWideOf(9, 1), EpSetOf(9, 2), EpArrOf(9, 3), EpShortOf(9, 4), EpVarOf(9, 5),
    EpObjOf(9, 6), EpInt(9, 7)));
  LLong := EpShortOf(10, 3);
  EpSink(EpStdConst(EpSetOf(10, 0), EpArrOf(10, 1), EpShortOf(10, 2), LLong, EpVarOf(10, 4)));
  LLong := EpShortOf(11, 3);
  EpSink(EpPascalConst(EpSetOf(11, 0), EpArrOf(11, 1), EpShortOf(11, 2), LLong, EpVarOf(11, 4)));
  EpSink(EpStdShort(EpShortOf(12, 0)));
  EpSink(EpCdeclVar(EpVarOf(13, 0)));
  EpSink(EpStdOpen(EpInt(14, 0), [EpInt(14, 1), EpInt(14, 1) + 1, EpInt(14, 1) + 2, EpInt(14, 1) + 3],
    EpInt(14, 2)));
  EpSink(EpStdWidths(EpInt(16, 0), EpShortOf(16, 1)));
  EpSink(EpStdAfterWide(EpWideOf(17, 0), EpVarOf(17, 1), EpArrOf(17, 2)));
  FillEights(18);
  EpSink(EpStdEights(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  FillEights(19);
  EpSink(EpStdEightsConst(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  FillEights(20);
  EpSink(EpRegEights(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  FillEights(21);
  EpSink(EpRegEightsConst(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  LWide := EpStdResult(EpShortOf(22, 0), EpInt(22, 1));
  EpSink(LWide.EpA);
  LWide := EpCdeclResult(EpShortOf(23, 0), EpInt(23, 1));
  EpSink(LWide.EpA);
  LWide := EpPascalResult(EpShortOf(24, 0), EpInt(24, 1));
  EpSink(LWide.EpA);
  LWide := EpSafecallResult(EpShortOf(25, 0), EpInt(25, 1));
  EpSink(LWide.EpA);
  LWide := EpRegFirstResult(EpShortOf(26, 0), EpInt(26, 1));
  EpSink(LWide.EpA);
  LHost := TEpHost.Create;
  try
    LWide := LHost.Make(EpShortOf(27, 0), EpInt(27, 1));
    EpSink(LWide.EpA);
  finally
    LHost.Free;
  end;
  EpFill(LObj3, SizeOf(LObj3), EpStart(28, 0));
  EpFill(LObj5, SizeOf(LObj5), EpStart(28, 1));
  EpFill(LObj8, SizeOf(LObj8), EpStart(28, 2));
  EpSink(EpStdObjects(LObj3, LObj5, LObj8));
  EpFill(LObj3, SizeOf(LObj3), EpStart(29, 0));
  EpFill(LObj5, SizeOf(LObj5), EpStart(29, 1));
  EpFill(LObj8, SizeOf(LObj8), EpStart(29, 2));
  EpSink(EpRegObjects(LObj3, LObj5, LObj8));
  EpSink(EpOuterFirst(ASeed));
  FillEights(31);
  EpSink(EpPascalEights(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  FillEights(32);
  EpSink(EpPascalEightsConst(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  FillSmall(33);
  EpSink(EpStdSmall(LRec1, LRec2, LRec4, LEvent, EpInt(33, 4)));
  FillSmall(34);
  EpSink(EpStdSmallConst(LRec1, LRec2, LRec4, LEvent, EpInt(34, 4)));
  FillEights(35);
  EpSink(EpCdeclEights(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  FillEights(36);
  EpSink(EpSafecallEights(LRec8, LSet8, LObj8, LArr8, LArr4, LArr5, LArr16));
  EpSink(EpAsmStd(EpInt(37, 0), EpInt(37, 1)));
  EpSink(EpAlignedStd(EpInt(38, 0), EpInt(38, 1)));
  EpSink(EpAligned8Std(EpInt(39, 0), EpInt(39, 1)));
  EpSink(EpAligned2Std(EpInt(40, 0), EpInt(40, 1)));
  EpSink(EpAligned1Std(EpInt(41, 0), EpInt(41, 1)));
  EpSink(Length(EpOptText(EpInt(42, 0), EpInt(42, 1))));
  LHost := TEpHost.Create;
  try
    EpSink(Length(LHost.OptName(EpInt(43, 0), EpInt(43, 1))));
  finally
    LHost.Free;
  end;
  EpSink(EpOptOuter(ASeed));
  LWide := TEpHost.OptMake(EpInt(46, 0), EpInt(46, 1));
  EpSink(LWide.EpF);
  EpSink(Length(EpOptCopy(EpWideOf(47, 0), EpInt(47, 1), EpInt(47, 2))));
  EpSink(EpOptEmpty(LEmpty, EpInt(48, 1), EpInt(48, 2)));
  EpSink(Length(EpOptEmptyText(EpInt(49, 0), LEmpty, EpInt(49, 2))));
  EpSink(EpEmptyConst(LEmpty, EpInt(50, 1), EpInt(50, 2)));
  EpSink(EpEmptyStd(LEmpty, EpInt(51, 1), EpInt(51, 2)));
  EpSink(Length(EpOptEmptySafe(LEmpty, EpInt(52, 1), EpInt(52, 2))));
  EpSink(Length(EpEmptyText(LEmpty, EpInt(53, 1), EpInt(53, 2))));
  EpSink(EpOptEmptyVar(LEmpty, EpInt(54, 1), EpInt(54, 2)));
  EpSink(EpEmptyFar(LEmpty, EpInt(55, 1), EpInt(55, 2), EpInt(55, 3), EpInt(55, 4), LEmpty, EpWideOf(55, 6)));
end;

{$CODEALIGN 16}
function EpAlignedStd(AFirst, ASecond: Integer): Integer; stdcall;
begin
  Result := AFirst + ASecond;
end;

{$CODEALIGN 8}
function EpAligned8Std(AFirst, ASecond: Integer): Integer; stdcall;
begin
  Result := AFirst + ASecond;
end;

{$CODEALIGN 2}
function EpAligned2Std(AFirst, ASecond: Integer): Integer; stdcall;
begin
  Result := AFirst + ASecond;
end;

{$CODEALIGN 1}
function EpAligned1Std(AFirst, ASecond: Integer): Integer; stdcall;
begin
  Result := AFirst + ASecond;
end;

end.
