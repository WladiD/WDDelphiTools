// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.RecordParams;

// Parameters passed by value and as `const` of the types a caller
// passes the address of: whether the place the parameter's record names
// holds the value or its address. TRecordParamTests has the records, on
// the fixture unit DebugTarget.RecordParams; TStructParamTests the sets,
// arrays, objects, short strings, a Variant, method pointers, generic
// records and an open array, on DebugTarget.StructParams.
//
// The record of such a parameter has the tag of a value parameter in
// every case. A `const` one that does not fit a register is passed as
// its address, and the bytes of the caller's variable are read there;
// one passed by value is where the routine works on it -- the slot the
// caller filled, or the copy the routine made. Either way the value has
// an address, and the fields of a record are reached through it. On the
// `begin` of a routine no copy is made yet, and the address is in the
// register for both.
//
// Every value follows from the arguments DebugTarget.dpr passes to
// RecordParamsProbe and StructParamsProbe and the rules of the
// fixtures, which are repeated here.

interface

uses

  System.Classes,
  System.Generics.Collections,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.TypeDefs,

  Test.DPT.RefParams;

type

  [TestFixture]
  TRecordParamTests = class(TReferenceTests)
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  private
    FNoted: Integer;
    function  ConstHoldsReference(ASize: Integer): Boolean;
    procedure DoTestConst(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestValue(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestStackConventions(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestShapes(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestAtBegin(AUse64Bit, AUseTd32: Boolean);
    procedure ExpectRecord(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>; const AName: String;
      AByReference: Boolean; const AValue: TBytes);
    procedure NoteRoutine(const ARoutine: String);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestConst32;
    [Test]
    procedure TestConstRsmOnly32;
    [Test]
    procedure TestValue32;
    [Test]
    procedure TestValueRsmOnly32;
    [Test]
    procedure TestStackConventions32;
    [Test]
    procedure TestStackConventionsRsmOnly32;
    [Test]
    procedure TestShapes32;
    [Test]
    procedure TestShapesRsmOnly32;
    [Test]
    procedure TestAtBegin32;
    [Test]
    procedure TestAtBeginRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestConst64;
    [Test]
    procedure TestConstRsmOnly64;
    [Test]
    procedure TestValue64;
    [Test]
    procedure TestValueRsmOnly64;
    [Test]
    procedure TestStackConventions64;
    [Test]
    procedure TestStackConventionsRsmOnly64;
    [Test]
    procedure TestShapes64;
    [Test]
    procedure TestShapesRsmOnly64;
    [Test]
    procedure TestAtBegin64;
    [Test]
    procedure TestAtBeginRsmOnly64;
{$ENDIF}
  end;

  [TestFixture]
  TStructParamTests = class(TReferenceTests)
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  private
    FNoted: Integer;
    function  ConstHoldsReference(ASize: Integer): Boolean;
    function  PointerSize: Integer;
    procedure DoTestSetsAndArrays(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestStringsAndScalars(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestGenericRecords(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestOthers(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestAtBegin(AUse64Bit, AUseTd32: Boolean);
    procedure ExpectArrival(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>; const AName: String;
      AAsAddress: Boolean; const AValue: TBytes);
    procedure ExpectNothing(const ALocals: TArray<TLocalVar>; const AName: String);
    procedure ExpectPlace(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>; const AName: String;
      AByReference: Boolean; const AValue: TBytes);
    procedure NoteRoutine(const ARoutine: String);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestSlotWidthsOfTheWholeFile32;
    [Test]
    procedure TestSetsAndArrays32;
    [Test]
    procedure TestSetsAndArraysRsmOnly32;
    [Test]
    procedure TestStringsAndScalars32;
    [Test]
    procedure TestStringsAndScalarsRsmOnly32;
    [Test]
    procedure TestGenericRecords32;
    [Test]
    procedure TestGenericRecordsRsmOnly32;
    [Test]
    procedure TestOthers32;
    [Test]
    procedure TestOthersRsmOnly32;
    [Test]
    procedure TestAtBegin32;
    [Test]
    procedure TestAtBeginRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestSetsAndArrays64;
    [Test]
    procedure TestSetsAndArraysRsmOnly64;
    [Test]
    procedure TestStringsAndScalars64;
    [Test]
    procedure TestStringsAndScalarsRsmOnly64;
    [Test]
    procedure TestGenericRecords64;
    [Test]
    procedure TestGenericRecordsRsmOnly64;
    [Test]
    procedure TestOthers64;
    [Test]
    procedure TestOthersRsmOnly64;
    [Test]
    procedure TestAtBegin64;
    [Test]
    procedure TestAtBeginRsmOnly64;
{$ENDIF}
  end;

implementation

const
  // The argument DebugTarget.dpr passes to RecordParamsProbe.
  Seed = 140;
  // The argument DebugTarget.dpr passes to StructParamsProbe.
  StructSeed = 120;
  // What a routine of the fixture adds to the first field of a record it
  // got by value: to a Byte, to a Word and to an Integer or Int64.
  ByteDelta = 50;
  WordDelta = 500;
  IntDelta  = 1000;

/// <summary>
///   The lowest ASize bytes of AValue, lowest first: an integer as it is
///   in memory.
/// </summary>
function IntBytes(AValue: Int64; ASize: Integer): TBytes;
begin
  SetLength(Result, ASize);
  Move(AValue, Result[0], ASize);
end;

// The records RecordParamsProbe fills, as they are in memory; ADelta is
// what a routine has added to the first field.

function OneBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 1 + ADelta, 1);
end;

function TwoBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 2 + ADelta, 2);
end;

function ThreeBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 3 + ADelta, 1) + IntBytes(Seed + 4, 1) + IntBytes(Seed + 5, 1);
end;

function FourBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 6 + ADelta, 2) + IntBytes(Seed + 7, 2);
end;

function FiveBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 8 + ADelta, 4) + IntBytes(Seed + 9, 1);
end;

function EightBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 10 + ADelta, 4) + IntBytes(Seed + 11, 4);
end;

function TwelveBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 12 + ADelta, 4) + IntBytes(Seed + 13, 2) + IntBytes(Seed + 14, 1) + IntBytes(0, 1) +
    IntBytes(Seed + 15, 4);
end;

function SixteenBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 16 + ADelta, 8) + IntBytes(Seed + 17, 8);
end;

function WideBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 18 + ADelta, 4);
  for var I: Integer := 19 to 23 do
    Result := Result + IntBytes(Seed + I, 4);
end;

function NestBytes(ADelta: Integer): TBytes;
begin
  Result := IntBytes(Seed + 24 + ADelta, 4) + IntBytes(Seed + 25, 4) + IntBytes(Seed + 26, 4) +
    IntBytes(Seed + 27, 4);
end;

function DoubleBytes(AValue: Double): TBytes;
begin
  SetLength(Result, SizeOf(AValue));
  Move(AValue, Result[0], SizeOf(AValue));
end;

function SingleBytes(AValue: Single): TBytes;
begin
  SetLength(Result, SizeOf(AValue));
  Move(AValue, Result[0], SizeOf(AValue));
end;

/// <summary>
///   ASize consecutive bytes from AStart, as SvFill of the fixture writes
///   them; AFirstDelta is added to the first.
/// </summary>
function PatternBytes(AStart, ASize: Integer; AFirstDelta: Integer = 0): TBytes;
begin
  SetLength(Result, ASize);
  for var I: Integer := 0 to ASize - 1 do
    Result[I] := Byte(AStart + I);
  Result[0] := Byte(Result[0] + AFirstDelta);
end;

/// <summary>
///   A short string as it is in memory: the length, then the characters.
/// </summary>
function ShortBytes(const AText: AnsiString): TBytes;
begin
  SetLength(Result, Length(AText) + 1);
  Result[0] := Length(AText);
  if Length(AText) > 0 then
    Move(AText[1], Result[1], Length(AText));
end;

/// <summary>
///   The ten bytes of a small positive integer as an 80-bit Extended: the
///   leading bit of the value at the top of the mantissa, and the
///   exponent that puts it back.
/// </summary>
function Extended80Bytes(AValue: Cardinal): TBytes;
var
  Exponent: Word;
  Mantissa: UInt64;
begin
  Mantissa := AValue;
  Exponent := 16383 + 63;
  while (Mantissa and UInt64($8000000000000000)) = 0 do
  begin
    Mantissa := Mantissa shl 1;
    Dec(Exponent);
  end;
  SetLength(Result, 10);
  Move(Mantissa, Result[0], 8);
  Move(Exponent, Result[8], 2);
end;

{ TRecordParamTests }

function TRecordParamTests.FixtureFile: String;
begin
  Result := 'DebugTarget.RecordParams.pas';
end;

function TRecordParamTests.MarkerPrefix: String;
begin
  Result := 'RV-BP';
end;

procedure TRecordParamTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TRecordParamTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

/// <summary>
///   Whether the caller passes the address of a `const` record of ASize
///   bytes instead of the record: where it has more than four bytes --
///   on Win64 too, a record of eight bytes included --, and on Win64 one
///   of three bytes, which a 32-bit caller pushes.
/// </summary>
function TRecordParamTests.ConstHoldsReference(ASize: Integer): Boolean;
begin
  Result := (ASize > 4) or (FUse64Bit and (ASize = 3));
end;

/// <summary>
///   Notes a mismatch unless the local AName is reported as passed by
///   reference or not, as AByReference says, its bytes begin with those
///   of AValue, and the address reported for its value leads to all of
///   AValue.
/// </summary>
procedure TRecordParamTests.ExpectRecord(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>;
  const AName: String; AByReference: Boolean; const AValue: TBytes);
var
  Bytes: TBytes;
  Hex  : String;
begin
  if Length(AValue) > 8 then
    ExpectLocal(ALocals, AName, AByReference, Copy(AValue, 0, 8))
  else
    ExpectLocal(ALocals, AName, AByReference, AValue);
  for var L: TLocalVar in ALocals do
    if SameText(L.Name, AName) then
    begin
      if L.ValueAddress = nil then
      begin
        FMismatches.Add(Format('%s: no address of the value', [AName]));
        Exit;
      end;
      Bytes := ADebugger.ReadProcessMemory(L.ValueAddress, Length(AValue));
      if (Length(Bytes) <> Length(AValue)) or not CompareMem(@Bytes[0], @AValue[0], Length(AValue)) then
      begin
        Hex := '';
        for var B: Byte in Bytes do
          Hex := Hex + IntToHex(B, 2);
        FMismatches.Add(Format('%s: at the address of the value %p are %s', [AName, L.ValueAddress, Hex]));
      end;
      Exit;
    end;
end;

/// <summary>
///   Puts the routine in front of the mismatches noted since the last
///   call, so that one session reports those of all its routines.
/// </summary>
procedure TRecordParamTests.NoteRoutine(const ARoutine: String);
begin
  while FNoted < FMismatches.Count do
  begin
    FMismatches[FNoted] := ARoutine + '.' + FMismatches[FNoted];
    Inc(FNoted);
  end;
end;

/// <summary>
///   Live: `const` records. One that fits a register is in the place its
///   record names -- a record of three bytes too on Win32, where the
///   caller pushes it. Of every other one the place holds the address:
///   the parameter is reported as passed by reference, with the bytes of
///   the caller's record, and its fields are read there -- from the
///   parameter registers (RvConstSmall, RvConstBig), from the stack
///   (RvConstStack) and from the register an optimised routine keeps the
///   address in (RvConstOpt).
/// </summary>
procedure TRecordParamTests.DoTestConst(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['ConstSmall', 'ConstBig', 'ConstStack', 'ConstOpt']);
  try
    WaitForMarker(Debugger, 'ConstSmall');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AOne', ConstHoldsReference(1), OneBytes(0));
    ExpectRecord(Debugger, Locals, 'ATwo', ConstHoldsReference(2), TwoBytes(0));
    ExpectRecord(Debugger, Locals, 'AThree', ConstHoldsReference(3), ThreeBytes(0));
    ExpectRecord(Debugger, Locals, 'AFour', ConstHoldsReference(4), FourBytes(0));
    Expect(Debugger, 'AOne.RvB1', IntToStr(Seed + 1));
    Expect(Debugger, 'ATwo.RvW2', IntToStr(Seed + 2));
    Expect(Debugger, 'AThree.RvB3c', IntToStr(Seed + 5));
    Expect(Debugger, 'AFour.RvW4b', IntToStr(Seed + 7));
    NoteRoutine('RvConstSmall');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstBig');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AFive', ConstHoldsReference(5), FiveBytes(0));
    ExpectRecord(Debugger, Locals, 'AEight', ConstHoldsReference(8), EightBytes(0));
    ExpectRecord(Debugger, Locals, 'ATwelve', ConstHoldsReference(12), TwelveBytes(0));
    ExpectRecord(Debugger, Locals, 'AWide', ConstHoldsReference(24), WideBytes(0));
    Expect(Debugger, 'AFive.RvB5', IntToStr(Seed + 9));
    Expect(Debugger, 'AEight.RvI8b', IntToStr(Seed + 11), 'int');
    Expect(Debugger, 'ATwelve.RvW12', IntToStr(Seed + 13));
    Expect(Debugger, 'ATwelve.RvI12b', IntToStr(Seed + 15), 'int');
    Expect(Debugger, 'AWide.RvA', IntToStr(Seed + 18), 'int');
    Expect(Debugger, 'AWide.RvF', IntToStr(Seed + 23), 'int');
    NoteRoutine('RvConstBig');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstStack');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'ASixteen', ConstHoldsReference(16), SixteenBytes(0));
    ExpectRecord(Debugger, Locals, 'AEight', ConstHoldsReference(8), EightBytes(0));
    ExpectRecord(Debugger, Locals, 'AThree', ConstHoldsReference(3), ThreeBytes(0));
    Expect(Debugger, 'AFourth', IntToStr(Seed + 33), 'int');
    Expect(Debugger, 'ASixteen.RvQ16b', IntToStr(Seed + 17));
    Expect(Debugger, 'AEight.RvI8a', IntToStr(Seed + 10), 'int');
    Expect(Debugger, 'AThree.RvB3b', IntToStr(Seed + 4));
    NoteRoutine('RvConstStack');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstOpt');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'ATwelve', ConstHoldsReference(12), TwelveBytes(0));
    ExpectRecord(Debugger, Locals, 'ANest', ConstHoldsReference(16), NestBytes(0));
    ExpectRecord(Debugger, Locals, 'AWide', False, WideBytes(0));
    Expect(Debugger, 'ATwelve.RvI12b', IntToStr(Seed + 15), 'int');
    Expect(Debugger, 'ANest.RvInner.RvI8b', IntToStr(Seed + 26), 'int');
    Expect(Debugger, 'ANest.RvTail', IntToStr(Seed + 27), 'int');
    Expect(Debugger, 'AWide.RvF', IntToStr(Seed + 23), 'int');
    NoteRoutine('RvConstOpt');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('RecordParamsProbe');
end;

/// <summary>
///   Live: records passed by value. The place the record names holds the
///   record itself -- what the caller put in a register or pushed, or
///   the copy the routine made of a record whose address it got -- so
///   none is reported as passed by reference, the bytes are those the
///   routine has changed, and the fields are reached. In the method, a
///   `const` record beside them, and records with a string.
/// </summary>
procedure TRecordParamTests.DoTestValue(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['ValueSmall', 'ValueBig', 'ValueStack', 'Method']);
  try
    WaitForMarker(Debugger, 'ValueSmall');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AOne', False, OneBytes(ByteDelta));
    ExpectRecord(Debugger, Locals, 'ATwo', False, TwoBytes(WordDelta));
    ExpectRecord(Debugger, Locals, 'AThree', False, ThreeBytes(ByteDelta));
    ExpectRecord(Debugger, Locals, 'AFour', False, FourBytes(WordDelta));
    Expect(Debugger, 'AOne.RvB1', IntToStr(Seed + 1 + ByteDelta));
    Expect(Debugger, 'ATwo.RvW2', IntToStr(Seed + 2 + WordDelta));
    Expect(Debugger, 'AThree.RvB3a', IntToStr(Seed + 3 + ByteDelta));
    Expect(Debugger, 'AThree.RvB3c', IntToStr(Seed + 5));
    Expect(Debugger, 'AFour.RvW4a', IntToStr(Seed + 6 + WordDelta));
    Expect(Debugger, 'AFour.RvW4b', IntToStr(Seed + 7));
    NoteRoutine('RvValueSmall');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueBig');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AFive', False, FiveBytes(IntDelta));
    ExpectRecord(Debugger, Locals, 'AEight', False, EightBytes(IntDelta));
    ExpectRecord(Debugger, Locals, 'ATwelve', False, TwelveBytes(IntDelta));
    ExpectRecord(Debugger, Locals, 'AWide', False, WideBytes(IntDelta));
    Expect(Debugger, 'AFive.RvI5', IntToStr(Seed + 8 + IntDelta), 'int');
    Expect(Debugger, 'AFive.RvB5', IntToStr(Seed + 9));
    Expect(Debugger, 'AEight.RvI8a', IntToStr(Seed + 10 + IntDelta), 'int');
    Expect(Debugger, 'AEight.RvI8b', IntToStr(Seed + 11), 'int');
    Expect(Debugger, 'ATwelve.RvI12a', IntToStr(Seed + 12 + IntDelta), 'int');
    Expect(Debugger, 'ATwelve.RvI12b', IntToStr(Seed + 15), 'int');
    Expect(Debugger, 'AWide.RvA', IntToStr(Seed + 18 + IntDelta), 'int');
    Expect(Debugger, 'AWide.RvF', IntToStr(Seed + 23), 'int');
    NoteRoutine('RvValueBig');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueStack');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'ASixteen', False, SixteenBytes(IntDelta));
    ExpectRecord(Debugger, Locals, 'AEight', False, EightBytes(IntDelta));
    ExpectRecord(Debugger, Locals, 'AThree', False, ThreeBytes(ByteDelta));
    Expect(Debugger, 'AFourth', IntToStr(Seed + 33), 'int');
    Expect(Debugger, 'ASixteen.RvQ16a', IntToStr(Seed + 16 + IntDelta));
    Expect(Debugger, 'ASixteen.RvQ16b', IntToStr(Seed + 17));
    Expect(Debugger, 'AEight.RvI8a', IntToStr(Seed + 10 + IntDelta), 'int');
    Expect(Debugger, 'AThree.RvB3a', IntToStr(Seed + 3 + ByteDelta));
    NoteRoutine('RvValueStack');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Method');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'ATwelve', ConstHoldsReference(12), TwelveBytes(0));
    ExpectRecord(Debugger, Locals, 'ANest', False, NestBytes(IntDelta));
    // A string and an Integer: eight bytes on Win32, sixteen on Win64.
    ExpectLocal(Locals, 'ANamed', True, nil);
    ExpectLocal(Locals, 'AText', False, nil);
    Expect(Debugger, 'Self.RvBias', IntToStr(Seed + 29), 'int');
    Expect(Debugger, 'ATwelve.RvI12a', IntToStr(Seed + 12), 'int');
    Expect(Debugger, 'ANest.RvHead', IntToStr(Seed + 24 + IntDelta), 'int');
    Expect(Debugger, 'ANest.RvInner.RvI8b', IntToStr(Seed + 26), 'int');
    Expect(Debugger, 'ANamed.RvCount', IntToStr(Seed + 28), 'int');
    Expect(Debugger, 'ANamed.RvName', 'rv' + IntToStr(Seed), 'string');
    Expect(Debugger, 'AText.RvText', 'tx' + IntToStr(Seed) + '!', 'string');
    NoteRoutine('TRvHost.Take');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('RecordParamsProbe');
end;

/// <summary>
///   Live: both kinds with stdcall, cdecl, pascal and safecall, which
///   pass every parameter on the stack (on Win64 they are the one
///   convention there is). A `const` record that does not fit a register
///   is passed as its address there too; one passed by value is pushed
///   whole.
/// </summary>
procedure TRecordParamTests.DoTestStackConventions(AUse64Bit, AUseTd32: Boolean);
const
  Markers : array[0..3] of String = ('Std', 'Cdecl', 'Pascal', 'Safecall');
  Routines: array[0..3] of String = ('RvStd', 'RvCdecl', 'RvPascal', 'RvSafecall');
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, Markers);
  try
    for var M: Integer := 0 to High(Markers) do
    begin
      if M > 0 then
        Debugger.ResumeExecution;
      WaitForMarker(Debugger, Markers[M]);
      Locals := Debugger.GetLocals(Debugger.LastThreadHit);
      ExpectRecord(Debugger, Locals, 'ACFive', ConstHoldsReference(5), FiveBytes(0));
      ExpectRecord(Debugger, Locals, 'AVFive', False, FiveBytes(IntDelta));
      ExpectRecord(Debugger, Locals, 'ACThree', ConstHoldsReference(3), ThreeBytes(0));
      ExpectRecord(Debugger, Locals, 'AVThree', False, ThreeBytes(ByteDelta));
      ExpectRecord(Debugger, Locals, 'ACWide', ConstHoldsReference(24), WideBytes(0));
      ExpectRecord(Debugger, Locals, 'AVWide', False, WideBytes(IntDelta));
      Expect(Debugger, 'ACFive.RvB5', IntToStr(Seed + 9));
      Expect(Debugger, 'AVFive.RvI5', IntToStr(Seed + 8 + IntDelta), 'int');
      Expect(Debugger, 'ACThree.RvB3c', IntToStr(Seed + 5));
      Expect(Debugger, 'AVThree.RvB3a', IntToStr(Seed + 3 + ByteDelta));
      Expect(Debugger, 'ACWide.RvF', IntToStr(Seed + 23), 'int');
      Expect(Debugger, 'AVWide.RvA', IntToStr(Seed + 18 + IntDelta), 'int');
      NoteRoutine(Routines[M]);
    end;
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('RecordParamsProbe');
end;

/// <summary>
///   Live: records as wide as a register or half of one, in other
///   shapes than two integers -- one Int64, one pointer, one Double, one
///   Single, one string --, and the sizes of six and seven bytes;
///   `const` and by value.
/// </summary>
procedure TRecordParamTests.DoTestShapes(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
  PtrSize : Integer;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  if AUse64Bit then PtrSize := 8 else PtrSize := 4;
  Debugger := StartSession(AUseTd32, ['ConstShapes', 'ConstShapesMore', 'ValueShapes', 'ValueShapesMore']);
  try
    WaitForMarker(Debugger, 'ConstShapes');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AQuad', ConstHoldsReference(8), IntBytes(Seed + 40, 8));
    ExpectRecord(Debugger, Locals, 'APtr', ConstHoldsReference(PtrSize), IntBytes(Seed + 41, PtrSize));
    ExpectRecord(Debugger, Locals, 'APair', ConstHoldsReference(8), IntBytes(Seed + 42, 4) + IntBytes(Seed + 43, 4));
    ExpectRecord(Debugger, Locals, 'AReal', ConstHoldsReference(8), DoubleBytes(Seed + 44));
    Expect(Debugger, 'AQuad.RvQ', IntToStr(Seed + 40));
    Expect(Debugger, 'APair.RvP2', IntToStr(Seed + 43), 'int');
    Expect(Debugger, 'AReal.RvReal', IntToStr(Seed + 44));
    NoteRoutine('RvConstShapes');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstShapesMore');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'ASingle', ConstHoldsReference(4), SingleBytes(Seed + 45));
    ExpectLocal(Locals, 'AText', ConstHoldsReference(PtrSize), nil);
    ExpectRecord(Debugger, Locals, 'ASix', ConstHoldsReference(6), IntBytes(Seed + 46, 4) + IntBytes(Seed + 47, 2));
    ExpectRecord(Debugger, Locals, 'ASeven', ConstHoldsReference(7),
      IntBytes(Seed + 48, 4) + IntBytes(Seed + 49, 2) + IntBytes(Seed + 50, 1));
    Expect(Debugger, 'ASingle.RvSingle', IntToStr(Seed + 45));
    Expect(Debugger, 'AText.RvText', 'tx' + IntToStr(Seed), 'string');
    Expect(Debugger, 'ASix.RvS6b', IntToStr(Seed + 47));
    Expect(Debugger, 'ASeven.RvS7c', IntToStr(Seed + 50));
    NoteRoutine('RvConstShapesMore');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueShapes');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AQuad', False, IntBytes(Seed + 40 + IntDelta, 8));
    ExpectRecord(Debugger, Locals, 'APtr', False, IntBytes(Seed + 41 + IntDelta, PtrSize));
    ExpectRecord(Debugger, Locals, 'APair', False, IntBytes(Seed + 42 + IntDelta, 4) + IntBytes(Seed + 43, 4));
    ExpectRecord(Debugger, Locals, 'AReal', False, DoubleBytes(Seed + 44 + IntDelta));
    Expect(Debugger, 'AQuad.RvQ', IntToStr(Seed + 40 + IntDelta));
    Expect(Debugger, 'APair.RvP1', IntToStr(Seed + 42 + IntDelta), 'int');
    Expect(Debugger, 'AReal.RvReal', IntToStr(Seed + 44 + IntDelta));
    NoteRoutine('RvValueShapes');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueShapesMore');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'ASingle', False, SingleBytes(Seed + 45 + IntDelta));
    ExpectLocal(Locals, 'AText', False, nil);
    ExpectRecord(Debugger, Locals, 'ASix', False, IntBytes(Seed + 46 + IntDelta, 4) + IntBytes(Seed + 47, 2));
    ExpectRecord(Debugger, Locals, 'ASeven', False,
      IntBytes(Seed + 48 + IntDelta, 4) + IntBytes(Seed + 49, 2) + IntBytes(Seed + 50, 1));
    Expect(Debugger, 'ASingle.RvSingle', IntToStr(Seed + 45 + IntDelta));
    Expect(Debugger, 'AText.RvText', 'tx' + IntToStr(Seed) + '!', 'string');
    Expect(Debugger, 'ASix.RvS6a', IntToStr(Seed + 46 + IntDelta), 'int');
    Expect(Debugger, 'ASeven.RvS7c', IntToStr(Seed + 50));
    NoteRoutine('RvValueShapesMore');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('RecordParamsProbe');
end;

procedure TRecordParamTests.TestShapes32;
begin
  DoTestShapes(False, True);
end;

procedure TRecordParamTests.TestShapesRsmOnly32;
begin
  DoTestShapes(False, False);
end;

{$IFDEF CPUX64}
procedure TRecordParamTests.TestShapes64;
begin
  DoTestShapes(True, True);
end;

procedure TRecordParamTests.TestShapesRsmOnly64;
begin
  DoTestShapes(True, False);
end;
{$ENDIF}

/// <summary>
///   Live: routines paused on their <c>begin</c>, where a step into a
///   routine stops as well and no parameter is stored or copied yet. A
///   record that is passed as its address is read behind the register
///   or the pushed slot it arrived in -- a `const` one, and one passed
///   by value all the same: the copy its record names is not made yet,
///   and what the register holds is the address of the caller's record.
///   The fourth record of a 32-bit routine arrives as an address the
///   caller pushed; the record of the parameter names the copy and not
///   that slot, so it has no value there (DPT.Rsm.Format.md §6.105).
/// </summary>
procedure TRecordParamTests.DoTestAtBegin(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['ConstBigBegin', 'ValueBigBegin']);
  try
    WaitForMarker(Debugger, 'ConstBigBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AFive', True, FiveBytes(0));
    ExpectRecord(Debugger, Locals, 'AEight', True, EightBytes(0));
    ExpectRecord(Debugger, Locals, 'ATwelve', True, TwelveBytes(0));
    ExpectRecord(Debugger, Locals, 'AWide', True, WideBytes(0));
    Expect(Debugger, 'AEight.RvI8b', IntToStr(Seed + 11), 'int');
    Expect(Debugger, 'AWide.RvF', IntToStr(Seed + 23), 'int');
    NoteRoutine('RvConstBig');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueBigBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectRecord(Debugger, Locals, 'AFive', True, FiveBytes(0));
    ExpectRecord(Debugger, Locals, 'AEight', True, EightBytes(0));
    ExpectRecord(Debugger, Locals, 'ATwelve', True, TwelveBytes(0));
    if AUse64Bit then
      ExpectRecord(Debugger, Locals, 'AWide', True, WideBytes(0))
    else
      for var L: TLocalVar in Locals do
        if SameText(L.Name, 'AWide') and (L.ByReference or (Length(L.RawBytes) > 0)) then
          FMismatches.Add('AWide: a value where the address is in a slot the record does not name');
    Expect(Debugger, 'AEight.RvI8a', IntToStr(Seed + 10), 'int');
    NoteRoutine('RvValueBig');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('RecordParamsProbe');
end;

procedure TRecordParamTests.TestAtBegin32;
begin
  DoTestAtBegin(False, True);
end;

procedure TRecordParamTests.TestAtBeginRsmOnly32;
begin
  DoTestAtBegin(False, False);
end;

{$IFDEF CPUX64}
procedure TRecordParamTests.TestAtBegin64;
begin
  DoTestAtBegin(True, True);
end;

procedure TRecordParamTests.TestAtBeginRsmOnly64;
begin
  DoTestAtBegin(True, False);
end;
{$ENDIF}

procedure TRecordParamTests.TestConst32;
begin
  DoTestConst(False, True);
end;

procedure TRecordParamTests.TestConstRsmOnly32;
begin
  DoTestConst(False, False);
end;

procedure TRecordParamTests.TestValue32;
begin
  DoTestValue(False, True);
end;

procedure TRecordParamTests.TestValueRsmOnly32;
begin
  DoTestValue(False, False);
end;

procedure TRecordParamTests.TestStackConventions32;
begin
  DoTestStackConventions(False, True);
end;

procedure TRecordParamTests.TestStackConventionsRsmOnly32;
begin
  DoTestStackConventions(False, False);
end;

{$IFDEF CPUX64}
procedure TRecordParamTests.TestConst64;
begin
  DoTestConst(True, True);
end;

procedure TRecordParamTests.TestConstRsmOnly64;
begin
  DoTestConst(True, False);
end;

procedure TRecordParamTests.TestValue64;
begin
  DoTestValue(True, True);
end;

procedure TRecordParamTests.TestValueRsmOnly64;
begin
  DoTestValue(True, False);
end;

procedure TRecordParamTests.TestStackConventions64;
begin
  DoTestStackConventions(True, True);
end;

procedure TRecordParamTests.TestStackConventionsRsmOnly64;
begin
  DoTestStackConventions(True, False);
end;
{$ENDIF}

{ TStructParamTests }

function TStructParamTests.FixtureFile: String;
begin
  Result := 'DebugTarget.StructParams.pas';
end;

function TStructParamTests.MarkerPrefix: String;
begin
  Result := 'SV-BP';
end;

procedure TStructParamTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TStructParamTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

/// <summary>
///   Whether the place of a `const` set, array or object of ASize bytes
///   holds its address: the rule measured for records.
/// </summary>
function TStructParamTests.ConstHoldsReference(ASize: Integer): Boolean;
begin
  Result := (ASize > 4) or (FUse64Bit and (ASize = 3));
end;

function TStructParamTests.PointerSize: Integer;
begin
  if FUse64Bit then Result := 8 else Result := 4;
end;

procedure TStructParamTests.NoteRoutine(const ARoutine: String);
begin
  while FNoted < FMismatches.Count do
  begin
    FMismatches[FNoted] := ARoutine + '.' + FMismatches[FNoted];
    Inc(FNoted);
  end;
end;

/// <summary>
///   Notes a mismatch unless the local AName is reported as passed by
///   reference or not, as AByReference says, its bytes begin with those
///   of AValue, and the address reported for its value leads to all of
///   AValue.
/// </summary>
procedure TStructParamTests.ExpectPlace(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>;
  const AName: String; AByReference: Boolean; const AValue: TBytes);
var
  Bytes: TBytes;
  Hex  : String;
begin
  if Length(AValue) > 8 then
    ExpectLocal(ALocals, AName, AByReference, Copy(AValue, 0, 8))
  else
    ExpectLocal(ALocals, AName, AByReference, AValue);
  for var L: TLocalVar in ALocals do
    if SameText(L.Name, AName) then
    begin
      if L.ValueAddress = nil then
      begin
        FMismatches.Add(Format('%s: no address of the value', [AName]));
        Exit;
      end;
      Bytes := ADebugger.ReadProcessMemory(L.ValueAddress, Length(AValue));
      if (Length(Bytes) <> Length(AValue)) or not CompareMem(@Bytes[0], @AValue[0], Length(AValue)) then
      begin
        Hex := '';
        for var B: Byte in Bytes do
          Hex := Hex + IntToHex(B, 2);
        FMismatches.Add(Format('%s: at the address of the value %p are %s', [AName, L.ValueAddress, Hex]));
      end;
      Exit;
    end;
end;

procedure TStructParamTests.DoTestSetsAndArrays(AUse64Bit, AUseTd32: Boolean);
const
  SetNames : array[0..5] of String = ('AOne', 'ATwo', 'AFour', 'AFive', 'AEight', 'AWide');
  SetSizes : array[0..5] of Integer = (1, 2, 4, 5, 8, 32);
  SetStarts: array[0..5] of Integer = (0, 2, 4, 8, 14, 22);
  ArrNames : array[0..6] of String = ('AOne', 'ATwo', 'AThree', 'AFour', 'AFive', 'AEight', 'AWide');
  ArrSizes : array[0..6] of Integer = (1, 2, 3, 4, 5, 8, 16);
  ArrStarts: array[0..6] of Integer = (56, 58, 60, 64, 68, 74, 82);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['ConstSets', 'ValueSets', 'ConstArrays', 'ValueArrays']);
  try
    WaitForMarker(Debugger, 'ConstSets');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    for var I: Integer := 0 to High(SetNames) do
      ExpectPlace(Debugger, Locals, SetNames[I], ConstHoldsReference(SetSizes[I]),
        PatternBytes(StructSeed + SetStarts[I], SetSizes[I]));
    NoteRoutine('SvConstSets');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueSets');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    for var I: Integer := 0 to High(SetNames) do
      ExpectPlace(Debugger, Locals, SetNames[I], False, PatternBytes(StructSeed + SetStarts[I], SetSizes[I], 1));
    NoteRoutine('SvValueSets');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstArrays');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    for var I: Integer := 0 to High(ArrNames) do
      ExpectPlace(Debugger, Locals, ArrNames[I], ConstHoldsReference(ArrSizes[I]),
        PatternBytes(StructSeed + ArrStarts[I], ArrSizes[I]));
    NoteRoutine('SvConstArrays');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueArrays');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    for var I: Integer := 0 to High(ArrNames) do
      ExpectPlace(Debugger, Locals, ArrNames[I], False, PatternBytes(StructSeed + ArrStarts[I], ArrSizes[I], 1));
    NoteRoutine('SvValueArrays');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('StructParamsProbe');
end;

procedure TStructParamTests.DoTestStringsAndScalars(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;

  function ExtendedBytes(AValue: Integer): TBytes;
  var
    D: Double;
  begin
    // Extended is a Double in a 64-bit program.
    if FUse64Bit then
    begin
      D := AValue;
      SetLength(Result, SizeOf(D));
      Move(D, Result[0], SizeOf(D));
    end
    else
      Result := Extended80Bytes(AValue);
  end;

  function VariantBytes(AValue: Integer): TBytes;
  begin
    // varInteger, three reserved words, the value.
    Result := IntBytes(3, 8) + IntBytes(AValue, 4);
  end;

  procedure Scalars(const ARoutine: String; ADelta: Integer; AConst: Boolean);
  begin
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'AExt', False, ExtendedBytes(StructSeed + 101 + ADelta));
    // Two pointers: pushed by a 32-bit caller, too wide for a register.
    ExpectPlace(Debugger, Locals, 'AEvent', AConst and FUse64Bit,
      IntBytes(StructSeed + 102, PointerSize) + IntBytes(StructSeed + 103, PointerSize));
    ExpectPlace(Debugger, Locals, 'AProc', False, IntBytes(StructSeed + 104, PointerSize));
    ExpectPlace(Debugger, Locals, 'AWide', False, IntBytes(StructSeed + 105 + ADelta, 8));
    ExpectPlace(Debugger, Locals, 'AReal', False, DoubleBytes(StructSeed + 106 + ADelta));
    ExpectPlace(Debugger, Locals, 'AMoney', False, IntBytes(Int64(StructSeed + 107 + ADelta) * 10000, 8));
    NoteRoutine(ARoutine);
  end;

begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['ConstStrings', 'ValueStrings', 'ConstScalars', 'ValueScalars']);
  try
    WaitForMarker(Debugger, 'ConstStrings');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    // The routine copies a short string shorter than the longest.
    ExpectPlace(Debugger, Locals, 'AShort1', False, ShortBytes('A'));
    ExpectPlace(Debugger, Locals, 'AShort7', False, ShortBytes('sv120'));
    ExpectPlace(Debugger, Locals, 'ALong', True, ShortBytes('long120'));
    ExpectPlace(Debugger, Locals, 'AVar', True, VariantBytes(StructSeed + 100));
    NoteRoutine('SvConstStrings');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueStrings');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'AShort1', False, ShortBytes('B'));
    ExpectPlace(Debugger, Locals, 'AShort7', False, ShortBytes('tv120'));
    ExpectPlace(Debugger, Locals, 'ALong', False, ShortBytes('mong120'));
    ExpectPlace(Debugger, Locals, 'AVar', False, VariantBytes(StructSeed + 101));
    NoteRoutine('SvValueStrings');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstScalars');
    Scalars('SvConstScalars', 0, True);

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueScalars');
    Scalars('SvValueScalars', 1, False);
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('StructParamsProbe');
end;

procedure TStructParamTests.DoTestGenericRecords(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Elements: TBytes;
  First   : Integer;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['ConstCells', 'ValueCells', 'OpenValueBegin', 'OpenValue']);
  try
    WaitForMarker(Debugger, 'ConstCells');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'AByte', False, IntBytes(StructSeed + 108, 1));
    ExpectPlace(Debugger, Locals, 'AInt', False, IntBytes(StructSeed + 109, 4));
    ExpectPlace(Debugger, Locals, 'AQuad', True, IntBytes(StructSeed + 110, 8));
    ExpectPlace(Debugger, Locals, 'ABox', True, IntBytes(StructSeed + 111, 8) + IntBytes(StructSeed + 112, 4));
    NoteRoutine('SvConstCells');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueCells');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'AByte', False, IntBytes(StructSeed + 108 + 1, 1));
    ExpectPlace(Debugger, Locals, 'AInt', False, IntBytes(StructSeed + 109 + 1, 4));
    ExpectPlace(Debugger, Locals, 'AQuad', False, IntBytes(StructSeed + 110 + 1, 8));
    ExpectPlace(Debugger, Locals, 'ABox', False, IntBytes(StructSeed + 111 + 1, 8) + IntBytes(StructSeed + 112, 4));
    NoteRoutine('SvValueCells');

    // An open array passed by value: the routine copies the elements,
    // and the parameter is the reference to the caller's elements
    // before and to the copy after.
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'OpenValueBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'AOpen', True, PatternBytes(StructSeed + 82, 16));

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'OpenValue');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Elements := PatternBytes(StructSeed + 82, 16);
    Move(Elements[0], First, SizeOf(First));
    Inc(First, 1000);
    Move(First, Elements[0], SizeOf(First));
    ExpectPlace(Debugger, Locals, 'AOpen', True, Elements);
    NoteRoutine('SvOpenValue');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('StructParamsProbe');
end;

/// <summary>
///   Live: short strings of a declared length near the longest, objects
///   of the old kind, and `const` parameters that are references
///   themselves -- an instance of a generic class, a dynamic array, an
///   interface, a string. The last are the guard: nothing is followed
///   there, although the definition of the first is that of a generic
///   instance, as a generic record has one.
/// </summary>
procedure TStructParamTests.DoTestOthers(AUse64Bit, AUseTd32: Boolean);
var
  Bytes   : TBytes;
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
  Target  : NativeUInt;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['ConstShorts', 'Objects', 'MoreObjects', 'ConstRefs']);
  try
    WaitForMarker(Debugger, 'ConstShorts');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'A200', False, ShortBytes('two120'));
    // As long as ShortString: not copied.
    ExpectPlace(Debugger, Locals, 'A255', True, ShortBytes('max120'));
    NoteRoutine('SvConstShorts');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Objects');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'ACSmall', False, IntBytes(StructSeed + 115, 2));
    ExpectPlace(Debugger, Locals, 'AVSmall', False, IntBytes(StructSeed + 115 + 500, 2));
    ExpectPlace(Debugger, Locals, 'AC5', True, IntBytes(StructSeed + 129, 4) + IntBytes(StructSeed + 130, 1));
    ExpectPlace(Debugger, Locals, 'AV5', False,
      IntBytes(StructSeed + 129 + 1000, 4) + IntBytes(StructSeed + 130, 1));
    NoteRoutine('SvObjects');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'MoreObjects');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectPlace(Debugger, Locals, 'AC3', ConstHoldsReference(3), PatternBytes(StructSeed + 123, 3));
    ExpectPlace(Debugger, Locals, 'AV3', False, PatternBytes(StructSeed + 123, 3, 50));
    ExpectPlace(Debugger, Locals, 'AC4', False, IntBytes(StructSeed + 126, 4));
    ExpectPlace(Debugger, Locals, 'AV4', False, IntBytes(StructSeed + 126 + 1000, 4));
    ExpectPlace(Debugger, Locals, 'AC16', True, IntBytes(StructSeed + 127, 8) + IntBytes(StructSeed + 128, 8));
    ExpectPlace(Debugger, Locals, 'AV16', False,
      IntBytes(StructSeed + 127 + 1000, 8) + IntBytes(StructSeed + 128, 8));
    NoteRoutine('SvMoreObjects');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstRefs');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    for var L: TLocalVar in Locals do
      if SameText(L.Name, 'AHolder') or SameText(L.Name, 'ABytes') or SameText(L.Name, 'AIntf') or
         SameText(L.Name, 'AText') then
      begin
        if L.ByReference then
          FMismatches.Add(L.Name + ': reported as passed by reference');
        if SameText(L.Name, 'ABytes') then
        begin
          // The parameter is the pointer to the first element.
          Target := 0;
          Move(L.RawBytes[0], Target, PointerSize);
          Bytes := Debugger.ReadProcessMemory(Pointer(Target), 6);
          if (Length(Bytes) <> 6) or not CompareMem(@Bytes[0], @PatternBytes(StructSeed + 117, 6)[0], 6) then
            FMismatches.Add(Format('ABytes: its value %x does not lead to the elements', [Target]));
        end;
      end;
    Expect(Debugger, 'AHolder.SvHeld', IntToStr(StructSeed + 116));
    Expect(Debugger, 'AText', 'ref' + IntToStr(StructSeed), 'string');
    NoteRoutine('SvConstRefs');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('StructParamsProbe');
end;

/// <summary>
///   Notes a mismatch unless the local AName is read as it arrived: as a
///   value in a register or a pushed slot, whose bytes begin with AValue,
///   or as an address (AAsAddress), behind which all of AValue is.
/// </summary>
procedure TStructParamTests.ExpectArrival(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>;
  const AName: String; AAsAddress: Boolean; const AValue: TBytes);
begin
  if AAsAddress then
    ExpectPlace(ADebugger, ALocals, AName, True, AValue)
  else if Length(AValue) > 8 then
    ExpectLocal(ALocals, AName, False, Copy(AValue, 0, 8))
  else
    ExpectLocal(ALocals, AName, False, AValue);
end;

/// <summary>
///   Notes a mismatch unless the local AName has no value and is not
///   reported as passed by reference.
/// </summary>
procedure TStructParamTests.ExpectNothing(const ALocals: TArray<TLocalVar>; const AName: String);
begin
  for var L: TLocalVar in ALocals do
    if SameText(L.Name, AName) then
    begin
      if L.ByReference or (Length(L.RawBytes) > 0) then
        FMismatches.Add(AName + ': a value where none can be read');
      Exit;
    end;
  FMismatches.Add(AName + ': not among the locals');
end;

/// <summary>
///   Live: routines paused on their <c>begin</c>, where no parameter is
///   stored or copied yet. What the caller passes the address of is read
///   behind the register it arrived in, also where the routine is about
///   to copy it: short strings of every length, `const` and by value, a
///   Variant, an array of three bytes in a 64-bit routine, a method
///   pointer there. What arrives as a value is that value. A parameter
///   whose address the caller pushed and whose record names the copy has
///   no value (DPT.Rsm.Format.md §6.105).
/// </summary>
procedure TStructParamTests.DoTestAtBegin(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
  Money   : TBytes;
  Variant : TBytes;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  // varInteger, three reserved words, the value.
  Variant := IntBytes(3, 8) + IntBytes(StructSeed + 100, 4);
  Debugger := StartSession(AUseTd32, ['ConstStringsBegin', 'ValueStringsBegin', 'ValueArraysBegin',
    'ValueScalarsBegin']);
  try
    WaitForMarker(Debugger, 'ValueArraysBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectArrival(Debugger, Locals, 'AOne', False, PatternBytes(StructSeed + 56, 1));
    ExpectArrival(Debugger, Locals, 'ATwo', False, PatternBytes(StructSeed + 58, 2));
    ExpectArrival(Debugger, Locals, 'AThree', AUse64Bit, PatternBytes(StructSeed + 60, 3));
    ExpectArrival(Debugger, Locals, 'AFour', False, PatternBytes(StructSeed + 64, 4));
    ExpectNothing(Locals, 'AFive');
    ExpectNothing(Locals, 'AEight');
    ExpectNothing(Locals, 'AWide');
    NoteRoutine('SvValueArrays');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstStringsBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectArrival(Debugger, Locals, 'AShort1', True, ShortBytes('A'));
    ExpectArrival(Debugger, Locals, 'AShort7', True, ShortBytes('sv120'));
    ExpectArrival(Debugger, Locals, 'ALong', True, ShortBytes('long120'));
    ExpectArrival(Debugger, Locals, 'AVar', True, Variant);
    NoteRoutine('SvConstStrings');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueStringsBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectArrival(Debugger, Locals, 'AShort1', True, ShortBytes('A'));
    ExpectArrival(Debugger, Locals, 'AShort7', True, ShortBytes('sv120'));
    ExpectArrival(Debugger, Locals, 'ALong', True, ShortBytes('long120'));
    if AUse64Bit then
      ExpectArrival(Debugger, Locals, 'AVar', True, Variant)
    else
      ExpectNothing(Locals, 'AVar');
    NoteRoutine('SvValueStrings');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ValueScalarsBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Money := IntBytes(Int64(StructSeed + 107) * 10000, 8);
    ExpectArrival(Debugger, Locals, 'AEvent', AUse64Bit,
      IntBytes(StructSeed + 102, PointerSize) + IntBytes(StructSeed + 103, PointerSize));
    ExpectArrival(Debugger, Locals, 'AProc', False, IntBytes(StructSeed + 104, PointerSize));
    ExpectArrival(Debugger, Locals, 'AWide', False, IntBytes(StructSeed + 105, 8));
    ExpectArrival(Debugger, Locals, 'AMoney', False, Money);
    NoteRoutine('SvValueScalars');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('StructParamsProbe');
end;

procedure TStructParamTests.TestAtBegin32;
begin
  DoTestAtBegin(False, True);
end;

procedure TStructParamTests.TestAtBeginRsmOnly32;
begin
  DoTestAtBegin(False, False);
end;

{$IFDEF CPUX64}
procedure TStructParamTests.TestAtBegin64;
begin
  DoTestAtBegin(True, True);
end;

procedure TStructParamTests.TestAtBeginRsmOnly64;
begin
  DoTestAtBegin(True, False);
end;
{$ENDIF}

procedure TStructParamTests.TestOthers32;
begin
  DoTestOthers(False, True);
end;

procedure TStructParamTests.TestOthersRsmOnly32;
begin
  DoTestOthers(False, False);
end;

{$IFDEF CPUX64}
procedure TStructParamTests.TestOthers64;
begin
  DoTestOthers(True, True);
end;

procedure TStructParamTests.TestOthersRsmOnly64;
begin
  DoTestOthers(True, False);
end;
{$ENDIF}

/// <summary>
///   Static, over every routine of the Win32 symbol file -- the RTL as
///   the compiler built it, beside the fixtures: how wide the slot of a
///   parameter is that the caller pushed, which is the distance to the
///   parameter pushed in front of it. A `const` one whose place holds an
///   address -- a record, set, array or object of more than four bytes
///   -- takes the four bytes of an address, however wide its type is;
///   a `const` floating-point number, Int64 and method pointer take the
///   width of their type, rounded to a slot: they are pushed as they
///   are, although they are wider than four bytes too. A record, set or
///   object of more than four bytes that is passed by value and has a
///   pushed place is there whole. (A 64-bit file says nothing here:
///   every slot is eight bytes wide.)
/// </summary>
procedure TStructParamTests.TestSlotWidthsOfTheWholeFile32;
const
  AddressWidth = 4;
  // Fewer than the file has of each kind; the fixtures alone are fewer
  // of the first two.
  LeastAddresses = 30;
  LeastValues    = 40;
  LeastWhole     = 5;
var
  Addresses: Integer;
  ByValue  : Boolean;
  Whole    : Integer;
  Def      : TRsmTypeDef;
  DefUnit  : Integer;
  Expected : Integer;
  Loc      : TRsmLocal;
  Offs     : TList<Integer>;
  Proc     : TRsmProc;
  Reader   : TRsmReader;
  Slots    : TDictionary<Integer, Integer>;
  Values   : Integer;
  Wrong    : TStringList;
begin
  Reader := TRsmReader.Create;
  Wrong := TStringList.Create;
  Offs := TList<Integer>.Create;
  Slots := TDictionary<Integer, Integer>.Create;
  try
    Reader.LoadFromFile(ExePath(False));
    Addresses := 0;
    Values := 0;
    Whole := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      // The parameters the caller pushed, by their offsets.
      Offs.Clear;
      Slots.Clear;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
      begin
        Loc := Proc.Locals[I];
        if not (Reader.Scanner.ByteAt(Loc.StreamOffset) in
             [TRsmTag.REGVAR_TAG, TRsmTag.PARAM_TAG, TRsmTag.RESULT_TAG]) or
           ((Loc.Form and TRsmLocalForm.IN_REGISTER) <> 0) or ((Loc.Form and TRsmLocalForm.IN_MEMORY) = 0) or
           (Loc.BpOffset < 2 * AddressWidth) or Slots.ContainsKey(Loc.BpOffset) then Continue;
        Slots.Add(Loc.BpOffset, I);
        Offs.Add(Loc.BpOffset);
      end;
      Offs.Sort;
      for var O: Integer := 0 to Offs.Count - 2 do
      begin
        Loc := Proc.Locals[Slots[Offs[O]]];
        if (Reader.Scanner.ByteAt(Loc.StreamOffset) <> TRsmTag.REGVAR_TAG) or
           not Reader.TryGetTypeDef(Proc.SourceFileIdx, Loc.TypeIdx, DefUnit, Def) then Continue;
        ByValue := (Loc.Form and TRsmLocalForm.ASSIGNABLE) <> 0;
        if (Def.Tag = TRsmTypeDefTag.GENERIC_INSTANCE) and
           not Reader.Scanner.ReadTypeDef(DefUnit, Def.InstanceNumber, Def) then Continue;
        Expected := (Integer(Def.Size) + AddressWidth - 1) and not (AddressWidth - 1);
        case Def.Tag of
          TRsmTypeDefTag.RECORD_TYPE, TRsmTypeDefTag.OBJECT_TYPE, TRsmTypeDefTag.SET_TYPE,
          TRsmTypeDefTag.ARRAY_TYPE:
          begin
            // An open array has no size to go by.
            if (Def.Size <= 4) or (ByValue and (Def.Tag = TRsmTypeDefTag.ARRAY_TYPE)) then Continue;
            if ByValue then
              Inc(Whole)
            else
            begin
              Expected := AddressWidth;
              Inc(Addresses);
            end;
          end;
          TRsmTypeDefTag.FLOAT, TRsmTypeDefTag.INT64_RANGE, TRsmTypeDefTag.PROCEDURAL:
          begin
            if ByValue then Continue;
            Inc(Values);
          end;
        else
          Continue;
        end;
        if Offs[O + 1] - Offs[O] <> Expected then
          Wrong.Add(Format('%s.%s: a slot of %d bytes for a type of %d (definition $%.2x), expected %d',
            [Proc.Name, Loc.Name, Offs[O + 1] - Offs[O], Def.Size, Def.Tag, Expected]));
      end;
    end;
    Assert.AreEqual('', Wrong.Text.Trim, 'slot widths');
    Assert.IsTrue(Addresses >= LeastAddresses, Format('only %d const parameters passed as an address', [Addresses]));
    Assert.IsTrue(Values >= LeastValues, Format('only %d const parameters pushed as they are', [Values]));
    Assert.IsTrue(Whole >= LeastWhole, Format('only %d parameters passed by value pushed whole', [Whole]));
  finally
    Slots.Free;
    Offs.Free;
    Wrong.Free;
    Reader.Free;
  end;
end;

procedure TStructParamTests.TestSetsAndArrays32;
begin
  DoTestSetsAndArrays(False, True);
end;

procedure TStructParamTests.TestSetsAndArraysRsmOnly32;
begin
  DoTestSetsAndArrays(False, False);
end;

procedure TStructParamTests.TestStringsAndScalars32;
begin
  DoTestStringsAndScalars(False, True);
end;

procedure TStructParamTests.TestStringsAndScalarsRsmOnly32;
begin
  DoTestStringsAndScalars(False, False);
end;

procedure TStructParamTests.TestGenericRecords32;
begin
  DoTestGenericRecords(False, True);
end;

procedure TStructParamTests.TestGenericRecordsRsmOnly32;
begin
  DoTestGenericRecords(False, False);
end;

{$IFDEF CPUX64}
procedure TStructParamTests.TestSetsAndArrays64;
begin
  DoTestSetsAndArrays(True, True);
end;

procedure TStructParamTests.TestSetsAndArraysRsmOnly64;
begin
  DoTestSetsAndArrays(True, False);
end;

procedure TStructParamTests.TestStringsAndScalars64;
begin
  DoTestStringsAndScalars(True, True);
end;

procedure TStructParamTests.TestStringsAndScalarsRsmOnly64;
begin
  DoTestStringsAndScalars(True, False);
end;

procedure TStructParamTests.TestGenericRecords64;
begin
  DoTestGenericRecords(True, True);
end;

procedure TStructParamTests.TestGenericRecordsRsmOnly64;
begin
  DoTestGenericRecords(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRecordParamTests);
  TDUnitX.RegisterTestFixture(TStructParamTests);

end.
