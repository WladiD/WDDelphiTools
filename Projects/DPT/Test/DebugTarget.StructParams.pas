unit DebugTarget.StructParams;

// Fixture unit for Test.DPT.RecordParams (TStructParamTests): parameters
// of the types that are no record and can be wider than a register --
// sets, arrays, short strings, a Variant, an Extended, a method pointer
// -- passed by value and as `const`, and beside them the types that are
// values whatever their width. As in DebugTarget.RecordParams the
// question is whether the place the parameter's record names holds the
// value or its address.
//
// Declared here:
//
//   * TSvSet1 .. TSvSet32 -- sets of 1, 2, 4, 5, 8 and 32 bytes.
//   * TSvArr1 .. TSvArr16 -- arrays of 1, 2, 3, 4, 5, 8 and 16 bytes.
//   * TSvShort1, TSvShort7, TSvShort200, TSvShort255 -- short strings
//     of a declared length: 2, 8, 201 and 256 bytes.
//   * TSvSmallObj, TSvObj3, TSvObj4, TSvObj5, TSvObj16 -- objects of
//     the old kind, of 2, 3, 4, 5 and 16 bytes. None of eight bytes: the
//     64-bit compiler passes the address of such an object, `const` or
//     by value, while the routine it compiles reads the object itself
//     from the register -- such a routine computes with the address,
//     and there is nothing a debugger could show rightly.
//   * TSvHolder<T> -- a generic class: its instance is a reference, as a
//     dynamic array and an interface are.
//   * TSvEvent, TSvProc -- a method pointer and a procedure pointer.
//   * TSvCell<T>, TSvBox<T> -- generic records; the parameters have
//     instances of 1, 4, 8 and 16 bytes.
//   * SvConstSets, SvConstArrays, SvConstStrings (two short strings, a
//     ShortString and a Variant), SvConstScalars (Extended, the two
//     pointers, Int64, Double, Currency), SvConstCells -- `const`.
//   * SvValueSets .. SvValueCells -- the same by value. Each routine
//     changes what it got where the type has something to change.
//   * SvConstShorts -- the two long short strings as `const`.
//   * SvObjects, SvMoreObjects -- the objects, `const` and by value.
//   * SvConstRefs -- `const` parameters that are references themselves:
//     an instance of the generic class, a dynamic array, an interface, a
//     string. Nothing is to be followed there.
//   * SvOpenValue -- an open array passed by value, which the routine
//     copies as well.
//   * StructParamsProbe -- the routine DebugTarget.dpr calls.
//
// SvConstStrings, SvValueStrings, SvValueArrays, SvValueScalars and
// SvOpenValue have a marker on their `begin` as well: there no parameter
// is stored or copied yet.
//
// A set and an array are filled with consecutive bytes from a start that
// follows from the argument of StructParamsProbe (SvFill); every other
// value follows from that argument as well. The tests repeat the rules.

{$O-}            // keep params/locals addressable (spill home, no reg-only elision)
{$D+}
{$STACKFRAMES ON}

interface

type

  TSvSet1  = set of 0..7;
  TSvSet2  = set of 0..15;
  TSvSet4  = set of 0..31;
  TSvSet5  = set of 0..39;
  TSvSet8  = set of 0..63;
  TSvSet32 = set of Byte;

  TSvArr1  = array[0..0] of Byte;
  TSvArr2  = array[0..1] of Byte;
  TSvArr3  = array[0..2] of Byte;
  TSvArr4  = array[0..3] of Byte;
  TSvArr5  = array[0..4] of Byte;
  TSvArr8  = array[0..1] of Integer;
  TSvArr16 = array[0..3] of Integer;

  TSvShort1 = string[1];
  TSvShort7 = string[7];
  TSvShort200 = string[200];
  TSvShort255 = string[255];

  TSvSmallObj = object
    SvS: Word;
  end;

  TSvObj3 = object
    SvA: Byte;
    SvB: Byte;
    SvC: Byte;
  end;

  TSvObj4 = object
    SvI: Integer;
  end;

  TSvObj5 = packed object
    SvI5: Integer;
    SvB5: Byte;
  end;

  TSvObj16 = object
    SvQ1: Int64;
    SvQ2: Int64;
  end;

  TSvHolder<T> = class
    SvHeld: T;
  end;

  TSvEvent = procedure(ASender: Integer) of object;
  TSvProc  = procedure(ASender: Integer);

  TSvCell<T> = record
    SvCell: T;
  end;

  TSvBox<T> = record
    SvValue: T;
    SvExtra: Integer;
  end;

procedure StructParamsProbe(ASeed: Integer);

implementation

uses

  System.SysUtils,
  System.Variants;

var
  GSvSink: Integer;

procedure SvSink(AValue: Integer);
begin
  Inc(GSvSink, AValue);
end;

procedure SvFill(var ADest; ASize, AStart: Integer);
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

function SvConstSets(const AOne: TSvSet1; const ATwo: TSvSet2; const AFour: TSvSet4; const AFive: TSvSet5;
  const AEight: TSvSet8; const AWide: TSvSet32): Integer;
begin
  Result := Ord(1 in AOne) + Ord(2 in ATwo) + Ord(3 in AFour) + Ord(4 in AFive) + Ord(5 in AEight) +
    Ord(6 in AWide);
  SvSink(Result); // SV-BP: ConstSets
end;

function SvValueSets(AOne: TSvSet1; ATwo: TSvSet2; AFour: TSvSet4; AFive: TSvSet5; AEight: TSvSet8;
  AWide: TSvSet32): Integer;
begin
  Include(AOne, 0);
  Include(ATwo, 0);
  Include(AFour, 0);
  Include(AFive, 0);
  Include(AEight, 0);
  Include(AWide, 0);
  Result := Ord(1 in AOne) + Ord(2 in ATwo) + Ord(3 in AFour) + Ord(4 in AFive) + Ord(5 in AEight) +
    Ord(6 in AWide);
  SvSink(Result); // SV-BP: ValueSets
end;

function SvConstArrays(const AOne: TSvArr1; const ATwo: TSvArr2; const AThree: TSvArr3; const AFour: TSvArr4;
  const AFive: TSvArr5; const AEight: TSvArr8; const AWide: TSvArr16): Integer;
begin
  Result := AOne[0] + ATwo[1] + AThree[2] + AFour[3] + AFive[4] + AEight[1] + AWide[3];
  SvSink(Result); // SV-BP: ConstArrays
end;

function SvValueArrays(AOne: TSvArr1; ATwo: TSvArr2; AThree: TSvArr3; AFour: TSvArr4; AFive: TSvArr5;
  AEight: TSvArr8; AWide: TSvArr16): Integer;
begin // SV-BP: ValueArraysBegin
  Inc(AOne[0]);
  Inc(ATwo[0]);
  Inc(AThree[0]);
  Inc(AFour[0]);
  Inc(AFive[0]);
  Inc(AEight[0]);
  Inc(AWide[0]);
  Result := AOne[0] + ATwo[1] + AThree[2] + AFour[3] + AFive[4] + AEight[1] + AWide[3];
  SvSink(Result); // SV-BP: ValueArrays
end;

function SvConstStrings(const AShort1: TSvShort1; const AShort7: TSvShort7; const ALong: ShortString;
  const AVar: Variant): Integer;
begin // SV-BP: ConstStringsBegin
  Result := Length(AShort1) + Length(AShort7) + Length(ALong) + Integer(AVar);
  SvSink(Result); // SV-BP: ConstStrings
end;

function SvValueStrings(AShort1: TSvShort1; AShort7: TSvShort7; ALong: ShortString; AVar: Variant): Integer;
begin // SV-BP: ValueStringsBegin
  AShort1[1] := Succ(AShort1[1]);
  AShort7[1] := Succ(AShort7[1]);
  ALong[1] := Succ(ALong[1]);
  AVar := AVar + 1;
  Result := Length(AShort1) + Length(AShort7) + Length(ALong) + Integer(AVar);
  SvSink(Result); // SV-BP: ValueStrings
end;

function SvConstScalars(const AExt: Extended; const AEvent: TSvEvent; const AProc: TSvProc; const AWide: Int64;
  const AReal: Double; const AMoney: Currency): Integer;
begin
  Result := Trunc(AExt) + Ord(Assigned(AEvent)) + Ord(Assigned(AProc)) + Integer(AWide) + Trunc(AReal) +
    Trunc(AMoney);
  SvSink(Result); // SV-BP: ConstScalars
end;

function SvValueScalars(AExt: Extended; AEvent: TSvEvent; AProc: TSvProc; AWide: Int64; AReal: Double;
  AMoney: Currency): Integer;
begin // SV-BP: ValueScalarsBegin
  AExt := AExt + 1;
  Inc(AWide);
  AReal := AReal + 1;
  AMoney := AMoney + 1;
  Result := Trunc(AExt) + Ord(Assigned(AEvent)) + Ord(Assigned(AProc)) + Integer(AWide) + Trunc(AReal) +
    Trunc(AMoney);
  SvSink(Result); // SV-BP: ValueScalars
end;

function SvConstCells(const AByte: TSvCell<Byte>; const AInt: TSvCell<Integer>; const AQuad: TSvCell<Int64>;
  const ABox: TSvBox<Int64>): Integer;
begin
  Result := AByte.SvCell + AInt.SvCell + Integer(AQuad.SvCell) + Integer(ABox.SvValue) + ABox.SvExtra;
  SvSink(Result); // SV-BP: ConstCells
end;

function SvValueCells(AByte: TSvCell<Byte>; AInt: TSvCell<Integer>; AQuad: TSvCell<Int64>;
  ABox: TSvBox<Int64>): Integer;
begin
  Inc(AByte.SvCell);
  Inc(AInt.SvCell);
  Inc(AQuad.SvCell);
  Inc(ABox.SvValue);
  Result := AByte.SvCell + AInt.SvCell + Integer(AQuad.SvCell) + Integer(ABox.SvValue) + ABox.SvExtra;
  SvSink(Result); // SV-BP: ValueCells
end;

function SvConstShorts(const A200: TSvShort200; const A255: TSvShort255): Integer;
begin
  Result := Length(A200) + Length(A255);
  SvSink(Result); // SV-BP: ConstShorts
end;

function SvObjects(const ACSmall: TSvSmallObj; AVSmall: TSvSmallObj; const AC5: TSvObj5; AV5: TSvObj5): Integer;
begin
  Inc(AVSmall.SvS, 500);
  Inc(AV5.SvI5, 1000);
  Result := ACSmall.SvS + AVSmall.SvS + AC5.SvI5 + AV5.SvI5;
  SvSink(Result); // SV-BP: Objects
end;

function SvMoreObjects(const AC3: TSvObj3; AV3: TSvObj3; const AC4: TSvObj4; AV4: TSvObj4; const AC16: TSvObj16;
  AV16: TSvObj16): Integer;
begin
  Inc(AV3.SvA, 50);
  Inc(AV4.SvI, 1000);
  Inc(AV16.SvQ1, 1000);
  Result := AC3.SvA + AV3.SvA + AC4.SvI + AV4.SvI + Integer(AC16.SvQ1) + Integer(AV16.SvQ1);
  SvSink(Result); // SV-BP: MoreObjects
end;

function SvConstRefs(const AHolder: TSvHolder<Int64>; const ABytes: TBytes; const AIntf: IInterface;
  const AText: String): Integer;
begin
  Result := Integer(AHolder.SvHeld) + Length(ABytes) + Ord(AIntf <> nil) + Length(AText);
  SvSink(Result); // SV-BP: ConstRefs
end;

function SvOpenValue(AOpen: array of Integer): Integer;
begin // SV-BP: OpenValueBegin
  Inc(AOpen[0], 1000);
  Result := AOpen[0] + AOpen[High(AOpen)];
  SvSink(Result); // SV-BP: OpenValue
end;

procedure StructParamsProbe(ASeed: Integer);
var
  LBytes   : TBytes;
  LHolder  : TSvHolder<Int64>;
  LIntf    : IInterface;
  LObj16   : TSvObj16;
  LObj3    : TSvObj3;
  LObj4    : TSvObj4;
  LObj5    : TSvObj5;
  LShort200: TSvShort200;
  LShort255: TSvShort255;
  LSmallObj: TSvSmallObj;
  LArr1  : TSvArr1;
  LArr16 : TSvArr16;
  LArr2  : TSvArr2;
  LArr3  : TSvArr3;
  LArr4  : TSvArr4;
  LArr5  : TSvArr5;
  LArr8  : TSvArr8;
  LBox   : TSvBox<Int64>;
  LByte  : TSvCell<Byte>;
  LEvent : TSvEvent;
  LInt   : TSvCell<Integer>;
  LLong  : ShortString;
  LProc  : TSvProc;
  LQuad  : TSvCell<Int64>;
  LSet1  : TSvSet1;
  LSet2  : TSvSet2;
  LSet32 : TSvSet32;
  LSet4  : TSvSet4;
  LSet5  : TSvSet5;
  LSet8  : TSvSet8;
  LShort1: TSvShort1;
  LShort7: TSvShort7;
  LVar   : Variant;
begin
  SvFill(LSet1, SizeOf(LSet1), ASeed);
  SvFill(LSet2, SizeOf(LSet2), ASeed + 2);
  SvFill(LSet4, SizeOf(LSet4), ASeed + 4);
  SvFill(LSet5, SizeOf(LSet5), ASeed + 8);
  SvFill(LSet8, SizeOf(LSet8), ASeed + 14);
  SvFill(LSet32, SizeOf(LSet32), ASeed + 22);
  SvFill(LArr1, SizeOf(LArr1), ASeed + 56);
  SvFill(LArr2, SizeOf(LArr2), ASeed + 58);
  SvFill(LArr3, SizeOf(LArr3), ASeed + 60);
  SvFill(LArr4, SizeOf(LArr4), ASeed + 64);
  SvFill(LArr5, SizeOf(LArr5), ASeed + 68);
  SvFill(LArr8, SizeOf(LArr8), ASeed + 74);
  SvFill(LArr16, SizeOf(LArr16), ASeed + 82);
  LShort1 := TSvShort1(AnsiChar(Ord('A') + ASeed mod 20));
  LShort7 := TSvShort7(ShortString('sv' + IntToStr(ASeed)));
  LLong := ShortString('long' + IntToStr(ASeed));
  LVar := ASeed + 100;
  TMethod(LEvent).Code := Pointer(NativeUInt(ASeed + 102));
  TMethod(LEvent).Data := Pointer(NativeUInt(ASeed + 103));
  LProc := TSvProc(Pointer(NativeUInt(ASeed + 104)));
  LByte.SvCell := Byte(ASeed + 108);
  LInt.SvCell := ASeed + 109;
  LQuad.SvCell := ASeed + 110;
  LBox.SvValue := ASeed + 111;
  LBox.SvExtra := ASeed + 112;

  SvSink(SvConstSets(LSet1, LSet2, LSet4, LSet5, LSet8, LSet32));
  SvSink(SvValueSets(LSet1, LSet2, LSet4, LSet5, LSet8, LSet32));
  SvSink(SvConstArrays(LArr1, LArr2, LArr3, LArr4, LArr5, LArr8, LArr16));
  SvSink(SvValueArrays(LArr1, LArr2, LArr3, LArr4, LArr5, LArr8, LArr16));
  SvSink(SvConstStrings(LShort1, LShort7, LLong, LVar));
  SvSink(SvValueStrings(LShort1, LShort7, LLong, LVar));
  SvSink(SvConstScalars(ASeed + 101, LEvent, LProc, ASeed + 105, ASeed + 106, ASeed + 107));
  SvSink(SvValueScalars(ASeed + 101, LEvent, LProc, ASeed + 105, ASeed + 106, ASeed + 107));
  SvSink(SvConstCells(LByte, LInt, LQuad, LBox));
  SvSink(SvValueCells(LByte, LInt, LQuad, LBox));
  SvSink(LArr1[0] + Ord(1 in LSet1) + Length(LLong) + Integer(LQuad.SvCell));

  LShort200 := ShortString('two' + IntToStr(ASeed));
  LShort255 := ShortString('max' + IntToStr(ASeed));
  LSmallObj.SvS := ASeed + 115;
  LObj3.SvA := Byte(ASeed + 123);
  LObj3.SvB := Byte(ASeed + 124);
  LObj3.SvC := Byte(ASeed + 125);
  LObj4.SvI := ASeed + 126;
  LObj5.SvI5 := ASeed + 129;
  LObj5.SvB5 := Byte(ASeed + 130);
  LObj16.SvQ1 := ASeed + 127;
  LObj16.SvQ2 := ASeed + 128;
  SetLength(LBytes, 6);
  SvFill(LBytes[0], Length(LBytes), ASeed + 117);
  LIntf := TInterfacedObject.Create;
  LHolder := TSvHolder<Int64>.Create;
  try
    LHolder.SvHeld := ASeed + 116;
    SvSink(SvConstShorts(LShort200, LShort255));
    SvSink(SvObjects(LSmallObj, LSmallObj, LObj5, LObj5));
    SvSink(SvMoreObjects(LObj3, LObj3, LObj4, LObj4, LObj16, LObj16));
    // The callers' objects are as they were.
    SvSink(LObj3.SvA + LObj4.SvI + LObj5.SvI5 + Integer(LObj16.SvQ1));
    SvSink(SvConstRefs(LHolder, LBytes, LIntf, 'ref' + IntToStr(ASeed)));
    SvSink(SvOpenValue(LArr16));
    // The caller's array is as it was.
    SvSink(LArr16[0]);
  finally
    LHolder.Free;
  end;
end;

end.
