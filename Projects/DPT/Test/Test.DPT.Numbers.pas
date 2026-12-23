// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Numbers;

// How evaluate shows a number, on the fixture unit DebugTarget.Numbers:
//
//   * an integer of four or eight bytes whose type has no negative value
//     is shown unsigned (formatters "uint" and "uint64"); the lower bound
//     in the definition of the type says which it is, and with TD32 the
//     CodeView type does. Signed neighbours stay negative.
//   * a Real48 is read by its six bytes (formatter "real48").
//   * "extended", asked for by name, reads what Extended is in the
//     program: ten bytes in a 32-bit one, a Double in a 64-bit one.
//     "extended80" reads the ten bytes in either.
//   * a type argument that names no formatter is answered with the list
//     of those there are, also for a dotted name.
//   * a property found in the run-time type information is read by the
//     type the definitions declare it with, also in a class of a unit
//     compiled without debug information (DebugTarget.Numbers.Plain); a
//     getter whose result the call cannot read back is declined.
//
// Every expected value follows from the argument DebugTarget.dpr passes
// to NumbersProbe.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.TypeDefs;

type

  [TestFixture]
  TNumberTests = class
  private
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
    function  Evaluated(ADebugger: TDebugger; const AName: String; var AType: String; out AHint: String): String;
    function  ExePath(AUse64Bit: Boolean): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpectedType, AExpected: String);
    procedure ExpectAs(ADebugger: TDebugger; const AName, AType, AExpected: String);
    procedure ExpectHint(ADebugger: TDebugger; const AName, AType, AHintStart: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(const AMarker: String): Integer;
    function  NativeOf(ASubtract: UInt64): String;
    function  StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
    procedure DoTestDefinitions(AUse64Bit: Boolean);
    procedure DoTestFields(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestUnitVariables(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestLocals(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestTypeArguments(AUse64Bit: Boolean);
    procedure DoTestTd32Types(AUse64Bit: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestReal48ToDouble;
    [Test]
    procedure TestDefinitions32;
    [Test]
    procedure TestFields32;
    [Test]
    procedure TestFieldsRsmOnly32;
    [Test]
    procedure TestUnitVariables32;
    [Test]
    procedure TestUnitVariablesRsmOnly32;
    [Test]
    procedure TestLocals32;
    [Test]
    procedure TestLocalsRsmOnly32;
    [Test]
    procedure TestTypeArguments32;
    [Test]
    procedure TestTd32Types32;
{$IFDEF CPUX64}
    [Test]
    procedure TestDefinitions64;
    [Test]
    procedure TestFields64;
    [Test]
    procedure TestFieldsRsmOnly64;
    [Test]
    procedure TestUnitVariables64;
    [Test]
    procedure TestUnitVariablesRsmOnly64;
    [Test]
    procedure TestLocals64;
    [Test]
    procedure TestLocalsRsmOnly64;
    [Test]
    procedure TestTypeArguments64;
    [Test]
    procedure TestTd32Types64;
{$ENDIF}
  end;

implementation

const
  FixtureFile    = 'DebugTarget.Numbers.pas';
  Holder         = 'TNuHolder';
  PlainClass     = 'TNuPlain';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to NumbersProbe; every value
  // below is what the fixture makes of it.
  Seed           = 815;
  HolderMinus    = -Seed;
  HolderBig      : Cardinal = $F0000000 + Seed;
  HolderHandle   : Cardinal = $FFFFFFFF - Seed;
  HolderRange    : Cardinal = 3000000000 - Seed;
  HolderNativeS  = -Seed * 3;
  HolderHuge     : UInt64 = UInt64($F000000000000000) + Seed;
  HolderMinus64  : Int64 = -Int64(Seed) * 1000000007;
  HolderWord     = 65000 + Seed mod 500;
  HolderByte     = 200 + Seed mod 50;
  HolderByteNext = 100 + Seed mod 100;
  HolderLast     = -Seed - 7;
  UnitBig        : Cardinal = $C0000000 + Seed;
  UnitHuge       : UInt64 = UInt64($C000000000000000) + Seed;
  UnitMinus      = -Seed - 11;
  LocalBig       : Cardinal = $D0000000 + Seed;
  LocalHuge      : UInt64 = UInt64($D000000000000000) + Seed;
  LocalMinus     = -Seed - 3;
  LocalMinus64   : Int64 = -Int64(Seed) * 1000000021;
  LocalWord      = 63000 + Seed mod 1000;

/// <summary>
///   What the fixture's NuRecordOf gives for ASeed, field by field, as
///   evaluate shows it.
/// </summary>
function RecBefore(ASeed: Integer): String;
begin
  Result := IntToStr(-ASeed - 1);
end;

function RecBig(ASeed: Integer): String;
begin
  Result := UIntToStr(Cardinal($E0000000) + Cardinal(ASeed));
end;

function RecHuge(ASeed: Integer): String;
begin
  Result := UIntToStr(UInt64($E000000000000000) + UInt64(ASeed));
end;

function RecMinus(ASeed: Integer): String;
begin
  Result := IntToStr(-Int64(ASeed) * 1000000009);
end;

function RecReal(ASeed: Integer): String;
begin
  Result := IntToStr(ASeed) + '.75';
end;

function RecAfter(ASeed: Integer): String;
begin
  Result := IntToStr(64000 + ASeed mod 1000);
end;

{ TNumberTests }

procedure TNumberTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TNumberTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

function TNumberTests.ExePath(AUse64Bit: Boolean): String;
var
  Dir: String;
begin
  if AUse64Bit then
    Dir := 'Win64\'
  else
    Dir := 'Win32\';
  Result := ExpandFileName('Projects\DPT\Test\' + Dir + 'DebugTarget.exe');
  if not FileExists(Result) then
    Result := ExpandFileName(Dir + 'DebugTarget.exe');
end;

procedure TNumberTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   The line of the fixture that ends in the marker comment of AMarker.
/// </summary>
function TNumberTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// NU-BP: ' + AMarker;
  Source := ExpandFileName(ExtractFilePath(ExePath(FUse64Bit)) + '..\' + FixtureFile);
  Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Source);
    for var I: Integer := 0 to Lines.Count - 1 do
      if Lines[I].TrimRight.EndsWith(Suffix) then
      begin
        Assert.AreEqual(0, Result, 'Marker is not unique in the fixture: ' + AMarker);
        Result := I + 1;
      end;
  finally
    Lines.Free;
  end;
  Assert.IsTrue(Result > 0, 'Marker not found in the fixture: ' + AMarker);
end;

/// <summary>
///   The highest value of NativeUInt in the fixture program less
///   ASubtract, as evaluate shows it.
/// </summary>
function TNumberTests.NativeOf(ASubtract: UInt64): String;
begin
  if FUse64Bit then
    Result := UIntToStr(High(UInt64) - ASubtract)
  else
    Result := UIntToStr(UInt64(High(Cardinal)) - ASubtract);
end;

/// <summary>
///   Starts the fixture under a fresh debugger with a breakpoint on the
///   line of each of AMarkers and resumes it from the entry point. The
///   caller owns the debugger. AUseTd32 False makes the session ignore the
///   TD32 information of the fixture, as for an executable built without
///   it.
/// </summary>
function TNumberTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
var
  Marker: String;
  Path  : String;
begin
  Path := ExePath(FUse64Bit);
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(Path, '.map'));
    Result.LoadDebugInfoFromExe(Path);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    for Marker in AMarkers do
      Assert.IsTrue(Result.SetBreakpoint(FixtureFile, MarkerLine(Marker)),
        'Could not set the breakpoint for marker ' + Marker);
    TDebuggerThread.Create(Result, Path);
    Result.WaitForReady(5000);
    Result.ResumeExecution;
  except
    Result.Free;
    raise;
  end;
end;

/// <summary>
///   Blocks until the target pauses and checks that it stopped on the line
///   of AMarker.
/// </summary>
procedure TNumberTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AMarker), Stack[0].LineNumber, 'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   What evaluate AName yields with the type argument AType (empty: the
///   debugger picks, and AType is what it picked); empty, with the hint in
///   AHint, when it declines the name.
/// </summary>
function TNumberTests.Evaluated(ADebugger: TDebugger; const AName: String; var AType: String;
  out AHint: String): String;
var
  EvalValue: String;
begin
  Result := '';
  AHint := '';
  try
    if ADebugger.EvaluateVariable(AName, AType, EvalValue, AHint) then
    begin
      Result := EvalValue;
      AHint := '';
    end
    else if AHint = '' then
      AHint := '(declined without a hint)';
  except
    on E: Exception do
      AHint := E.ClassName + ': ' + E.Message;
  end;
end;

/// <summary>
///   Notes a mismatch unless evaluate AName, without a type argument,
///   picks the formatter AExpectedType and yields AExpected, alone or
///   followed by a blank and more (the integer formatters append the
///   hexadecimal form).
/// </summary>
procedure TNumberTests.Expect(ADebugger: TDebugger; const AName, AExpectedType, AExpected: String);
var
  Actual: String;
  Hint  : String;
  Picked: String;
begin
  Picked := '';
  Actual := Evaluated(ADebugger, AName, Picked, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint + '>';
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s" (as %s)', [AName, AExpected, Actual, Picked]))
  else if not SameText(Picked, AExpectedType) then
    FMismatches.Add(Format('%s: expected to be read as %s, was read as %s', [AName, AExpectedType, Picked]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName with the type argument AType
///   yields AExpected, alone or followed by a blank and more.
/// </summary>
procedure TNumberTests.ExpectAs(ADebugger: TDebugger; const AName, AType, AExpected: String);
var
  Actual: String;
  Asked : String;
  Hint  : String;
begin
  Asked := AType;
  Actual := Evaluated(ADebugger, AName, Asked, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint + '>';
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s as %s: expected "%s", got "%s"', [AName, AType, AExpected, Actual]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName with the type argument AType
///   (empty: the debugger picks) is declined with a hint that starts with
///   AHintStart.
/// </summary>
procedure TNumberTests.ExpectHint(ADebugger: TDebugger; const AName, AType, AHintStart: String);
var
  Actual: String;
  Asked : String;
  Hint  : String;
begin
  Asked := AType;
  Actual := Evaluated(ADebugger, AName, Asked, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s as %s: expected to be declined, got "%s"', [AName, AType, Actual]))
  else if not Hint.StartsWith(AHintStart) then
    FMismatches.Add(Format('%s as %s: expected a hint starting with "%s", got "%s"', [AName, AType, AHintStart, Hint]));
end;

/// <summary>
///   The six bytes of a Real48 as a Double: against what the compiler of
///   this test makes of the same number, for zero, both signs, fractions,
///   small and large exponents; and one layout written out, so that the
///   two sides cannot be wrong together -- 1 is the exponent byte $81 and
///   an empty mantissa, -1 the same with the top bit of the last byte.
/// </summary>
procedure TNumberTests.TestReal48ToDouble;
const
  Values: array[0..11] of Double = (0, 1, -1, 0.5, -0.5, 815.25, -815.5, 123456789.125, 1E-10, -1E-10, 1E30, 3.0517578125E-5);
  One     : array[0..5] of Byte = ($81, $00, $00, $00, $00, $00);
  MinusOne: array[0..5] of Byte = ($81, $00, $00, $00, $00, $80);
  // An exponent byte of zero is zero whatever the mantissa holds.
  ZeroWithBits: array[0..5] of Byte = ($00, $12, $34, $56, $78, $7F);
var
  Bytes   : TBytes;
  Expected: Double;
  R       : Real48;
begin
  SetLength(Bytes, 6);
  for var I: Integer := Low(Values) to High(Values) do
  begin
    R := Values[I];
    Expected := R;
    Move(R, Bytes[0], 6);
    Assert.AreEqual<Double>(Expected, Real48ToDouble(Bytes), Format('value %d (%g)', [I, Values[I]]));
  end;
  Move(One[0], Bytes[0], 6);
  Assert.AreEqual<Double>(1.0, Real48ToDouble(Bytes), 'the bytes of 1');
  Move(MinusOne[0], Bytes[0], 6);
  Assert.AreEqual<Double>(-1.0, Real48ToDouble(Bytes), 'the bytes of -1');
  Move(ZeroWithBits[0], Bytes[0], 6);
  Assert.AreEqual<Double>(0.0, Real48ToDouble(Bytes), 'an exponent byte of zero');
  SetLength(Bytes, 5);
  Assert.AreEqual<Double>(0.0, Real48ToDouble(Bytes), 'fewer than six bytes');
end;

/// <summary>
///   What the definitions of the fixture's types say: Cardinal, the new
///   type of it and the subrange beyond High(Integer) are integer ranges
///   of four bytes without a negative value, UInt64 one of eight; Integer
///   and Int64 have a negative lower bound; NativeUInt and NativeInt are
///   as wide as a pointer; Real48 is a floating-point type of six bytes in
///   the format 0. And TNuPlain, a class of a unit compiled without debug
///   information (no line of it is in the .map), has its definition with
///   its properties and their types all the same.
/// </summary>
procedure TNumberTests.DoTestDefinitions(AUse64Bit: Boolean);
var
  PtrSize: UInt64;
  R      : TRsmReader;

  procedure ExpectDef(const AField: String; ASize: UInt64; ASigned: Boolean);
  var
    Def    : TRsmTypeDef;
    DefUnit: Integer;
    M      : TRsmClassMember;
  begin
    if not R.FindClassMember(Holder, AField, M) then
    begin
      FMismatches.Add(AField + ': not a field of ' + Holder);
      Exit;
    end;
    if not R.TryGetTypeDef(M.SourceFileIdx, M.UnitTypeIdx, DefUnit, Def) then
      FMismatches.Add(AField + ': its type has no definition')
    else if not ((Def.Tag = TRsmTypeDefTag.INTEGER_RANGE) or (Def.Tag = TRsmTypeDefTag.INT64_RANGE)) then
      FMismatches.Add(Format('%s: expected an integer range, got the tag $%.2x', [AField, Def.Tag]))
    else if (Def.Size <> ASize) or ((Def.MinValue < 0) <> ASigned) then
      FMismatches.Add(Format('%s: expected %d bytes and signed %s; got %d bytes and a lowest value of %d',
        [AField, ASize, BoolToStr(ASigned, True), Def.Size, Def.MinValue]));
  end;

  procedure ExpectReal48(const AField: String);
  var
    Def    : TRsmTypeDef;
    DefUnit: Integer;
    M      : TRsmClassMember;
  begin
    if not (R.FindClassMember(Holder, AField, M) and R.TryGetTypeDef(M.SourceFileIdx, M.UnitTypeIdx, DefUnit, Def)) then
      FMismatches.Add(AField + ': no field of ' + Holder + ' with a type definition')
    else if (Def.Tag <> TRsmTypeDefTag.FLOAT) or (Def.Size <> 6) or (Def.FloatKind <> TRsmFloatKind.REAL48) then
      FMismatches.Add(Format('%s: expected a floating-point type of 6 bytes in the format 0; got the tag $%.2x, %d bytes, format %d',
        [AField, Def.Tag, Def.Size, Def.FloatKind]));
  end;

  procedure ExpectDeclaredProperty(const AProp: String; ATag: Byte);
  var
    Def     : TRsmTypeDef;
    DefUnit : Integer;
    OwnerIdx: Integer;
    Prop    : TRsmClassProperty;
  begin
    if not R.FindClassProperty(R.FindClassByName(PlainClass), AProp, Prop, OwnerIdx) then
      FMismatches.Add(Format('%s: not a property the definitions of %s declare', [AProp, PlainClass]))
    else if not R.TryGetTypeDef(Prop.SourceFileIdx, Prop.UnitTypeIdx, DefUnit, Def) then
      FMismatches.Add(AProp + ': its type has no definition')
    else if Def.Tag <> ATag then
      FMismatches.Add(Format('%s: expected a type with the tag $%.2x, got $%.2x', [AProp, ATag, Def.Tag]));
  end;

begin
  R := TRsmReader.Create;
  try
    R.LoadFromFile(ExePath(AUse64Bit));
    if AUse64Bit then
      PtrSize := 8
    else
      PtrSize := 4;
    ExpectDef('FNuMinus', 4, True);
    ExpectDef('FNuBig', 4, False);
    ExpectDef('FNuHandle', 4, False);
    ExpectDef('FNuRange', 4, False);
    ExpectDef('FNuNative', PtrSize, False);
    ExpectDef('FNuNativeS', PtrSize, True);
    ExpectDef('FNuHuge', 8, False);
    ExpectDef('FNuMinus64', 8, True);
    ExpectDef('FNuWord', 2, False);
    ExpectDef('FNuByte', 1, False);
    ExpectReal48('FNuReal');
    ExpectDeclaredProperty('NpCount', TRsmTypeDefTag.INTEGER_RANGE);
    ExpectDeclaredProperty('NpTwice', TRsmTypeDefTag.INTEGER_RANGE);
    ExpectDeclaredProperty('NpText', TRsmTypeDefTag.UNICODE_STRING);
    ExpectNoMismatch('the definitions of the number types');
  finally
    R.Free;
  end;
end;

/// <summary>
///   evaluate shows each field of the holder as its type has it, with and
///   without Self: the unsigned integers of four and eight bytes, all with
///   their highest bit set, as the positive numbers they are -- Cardinal,
///   a new type of it, a subrange beyond High(Integer), NativeUInt, UInt64
///   --, properties that read a method or a field among them; the three
///   Real48, positive,
///   negative and zero; the fields of a record field. Leakage guards: the
///   signed integers beside them stay negative, a Word and a Byte with
///   their highest bit set stay what they are, Extended is read by what
///   its definition says -- the 80-bit format in a 32-bit program, a
///   Double in a 64-bit one --, and an array of bytes, which no formatter
///   reads, is declined.
/// </summary>
procedure TNumberTests.DoTestFields(AUse64Bit, AUseTd32: Boolean);
var
  Debugger    : TDebugger;
  ExtendedType: String;
  NativeS     : String;
  NativeType  : String;
begin
  FUse64Bit := AUse64Bit;
  if AUse64Bit then
  begin
    NativeType := 'uint64';
    NativeS := 'int64';
    ExtendedType := 'double';
  end
  else
  begin
    NativeType := 'uint';
    NativeS := 'int';
    ExtendedType := 'extended';
  end;
  Debugger := StartSession(AUseTd32, ['Check']);
  try
    WaitForMarker(Debugger, 'Check');
    Expect(Debugger, 'Self.FNuMinus', 'int', IntToStr(HolderMinus));
    Expect(Debugger, 'Self.FNuBig', 'uint', UIntToStr(HolderBig));
    Expect(Debugger, 'Self.FNuHandle', 'uint', UIntToStr(HolderHandle));
    Expect(Debugger, 'Self.FNuRange', 'uint', UIntToStr(HolderRange));
    Expect(Debugger, 'Self.FNuNative', NativeType, NativeOf(Seed));
    Expect(Debugger, 'Self.FNuNativeS', NativeS, IntToStr(HolderNativeS));
    Expect(Debugger, 'Self.FNuHuge', 'uint64', UIntToStr(HolderHuge));
    Expect(Debugger, 'Self.FNuMinus64', 'int64', IntToStr(HolderMinus64));
    Expect(Debugger, 'Self.FNuWord', 'int', IntToStr(HolderWord));
    Expect(Debugger, 'Self.FNuByte', 'int', IntToStr(HolderByte));
    Expect(Debugger, 'Self.FNuByteNext', 'int', IntToStr(HolderByteNext));
    Expect(Debugger, 'Self.FNuReal', 'real48', IntToStr(Seed) + '.25');
    Expect(Debugger, 'Self.FNuRealNeg', 'real48', '-' + IntToStr(Seed) + '.5');
    Expect(Debugger, 'Self.FNuRealZero', 'real48', '0');
    Expect(Debugger, 'Self.FNuExtended', ExtendedType, IntToStr(Seed) + '.125');
    Expect(Debugger, 'Self.FNuRec.NuBefore', 'int', RecBefore(Seed));
    Expect(Debugger, 'Self.FNuRec.NuBig', 'uint', RecBig(Seed));
    Expect(Debugger, 'Self.FNuRec.NuHuge', 'uint64', RecHuge(Seed));
    Expect(Debugger, 'Self.FNuRec.NuMinus', 'int64', RecMinus(Seed));
    Expect(Debugger, 'Self.FNuRec.NuReal', 'real48', RecReal(Seed));
    Expect(Debugger, 'Self.FNuRec.NuAfter', 'int', RecAfter(Seed));
    Expect(Debugger, 'Self.FNuLast', 'int', IntToStr(HolderLast));
    Expect(Debugger, 'Self.NuCalc', 'uint', UIntToStr(HolderBig - 1));
    Expect(Debugger, 'FNuBig', 'uint', UIntToStr(HolderBig));
    Expect(Debugger, 'FNuHuge', 'uint64', UIntToStr(HolderHuge));
    Expect(Debugger, 'FNuMinus', 'int', IntToStr(HolderMinus));
    Expect(Debugger, 'FNuRealNeg', 'real48', '-' + IntToStr(Seed) + '.5');
    Expect(Debugger, 'NuCalc', 'uint', UIntToStr(HolderBig - 1));
    // Properties the run-time type information resolves: they are read by
    // their declared type, like the field behind them -- the Byte in its
    // one byte, with another Byte standing behind it.
    Expect(Debugger, 'Self.NuBigProp', 'uint', UIntToStr(HolderBig));
    Expect(Debugger, 'Self.NuByteProp', 'int', IntToStr(HolderByte));
    Expect(Debugger, 'Self.NuHugeProp', 'uint64', UIntToStr(HolderHuge));
    // An object of a class whose unit was compiled without debug
    // information: its properties are found in the run-time type
    // information and typed by the definitions the class has all the same.
    Expect(Debugger, 'Self.FNuPlain.NpCount', 'int', IntToStr(Seed * 3));
    Expect(Debugger, 'Self.FNuPlain.NpTwice', 'int', IntToStr(Seed * 6));
    Expect(Debugger, 'Self.FNuPlain.NpText', 'string', 'plain' + IntToStr(Seed));
    // What no formatter reads is not shown as something else.
    ExpectHint(Debugger, 'Self.FNuExt80', '', 'Self.FNuExt80 ');
    // A getter that returns a Double is not called: its value comes back
    // in a floating-point register, and what the result register holds
    // then is not it.
    ExpectHint(Debugger, 'Self.NuRatio', '', 'Property "NuRatio" of TNuHolder is read through the getter GetNuRatio, which returns Double.');
    // An eight-byte integer comes back in the result register of a 64-bit
    // program only.
    if AUse64Bit then
      Expect(Debugger, 'Self.NuCalcHuge', 'uint64', UIntToStr(HolderHuge - 1))
    else
      ExpectHint(Debugger, 'Self.NuCalcHuge', '', 'Property "NuCalcHuge" of TNuHolder is read through the getter GetNuCalcHuge, which returns UInt64.');
    ExpectNoMismatch('TNuHolder.Check');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The same for unit variables.
/// </summary>
procedure TNumberTests.DoTestUnitVariables(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Check']);
  try
    WaitForMarker(Debugger, 'Check');
    Expect(Debugger, 'GNuBig', 'uint', UIntToStr(UnitBig));
    Expect(Debugger, 'GNuHuge', 'uint64', UIntToStr(UnitHuge));
    Expect(Debugger, 'GNuMinus', 'int', IntToStr(UnitMinus));
    Expect(Debugger, 'GNuReal', 'real48', IntToStr(Seed) + '.5');
    ExpectNoMismatch('the unit variables at TNuHolder.Check');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The same for the locals of a routine and the fields of a record
///   local. With TD32 the type of a local comes from there, so this is
///   also the pin of what the CodeView types of the unsigned integers are
///   read as.
/// </summary>
procedure TNumberTests.DoTestLocals(AUse64Bit, AUseTd32: Boolean);
var
  Debugger  : TDebugger;
  NativeType: String;
begin
  FUse64Bit := AUse64Bit;
  if AUse64Bit then
    NativeType := 'uint64'
  else
    NativeType := 'uint';
  Debugger := StartSession(AUseTd32, ['Locals']);
  try
    WaitForMarker(Debugger, 'Locals');
    Expect(Debugger, 'LBig', 'uint', UIntToStr(LocalBig));
    Expect(Debugger, 'LHuge', 'uint64', UIntToStr(LocalHuge));
    Expect(Debugger, 'LMinus', 'int', IntToStr(LocalMinus));
    Expect(Debugger, 'LMinus64', 'int64', IntToStr(LocalMinus64));
    Expect(Debugger, 'LNative', NativeType, NativeOf(Seed + 5));
    Expect(Debugger, 'LReal', 'real48', '-' + IntToStr(Seed) + '.125');
    Expect(Debugger, 'LWord', 'int', IntToStr(LocalWord));
    Expect(Debugger, 'LRec.NuBefore', 'int', RecBefore(Seed + 1));
    Expect(Debugger, 'LRec.NuBig', 'uint', RecBig(Seed + 1));
    Expect(Debugger, 'LRec.NuHuge', 'uint64', RecHuge(Seed + 1));
    Expect(Debugger, 'LRec.NuMinus', 'int64', RecMinus(Seed + 1));
    Expect(Debugger, 'LRec.NuReal', 'real48', RecReal(Seed + 1));
    Expect(Debugger, 'LRec.NuAfter', 'int', RecAfter(Seed + 1));
    ExpectNoMismatch('NuLocals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A type argument is what the caller asks for, whatever the type of
///   the value is: "int" shows an unsigned value signed and "uint" a
///   signed one unsigned, in four and in eight bytes; "uint" of a Word
///   reads its two bytes and "uint64" of a Cardinal its four, not the
///   field behind. "extended" reads what Extended is in the
///   program -- ten bytes in a 32-bit one, the eight of a Double in a
///   64-bit one --, "extended80" the ten bytes of the 80-bit format in
///   either (a field the fixture fills by hand), and "real48" six bytes.
///   A type argument that names no formatter is answered with the list of
///   the formatters, for a whole name and for a dotted one.
/// </summary>
procedure TNumberTests.DoTestTypeArguments(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(True, ['Check']);
  try
    WaitForMarker(Debugger, 'Check');
    ExpectAs(Debugger, 'Self.FNuBig', 'int', IntToStr(Integer(HolderBig)));
    // The whole text: the number, then its bytes in hexadecimal, as many
    // digits as bytes were read.
    ExpectAs(Debugger, 'Self.FNuBig', 'uint', Format('%u (0x%.8x)', [HolderBig, HolderBig]));
    ExpectAs(Debugger, 'Self.FNuMinus', 'uint', UIntToStr(Cardinal(HolderMinus)));
    ExpectAs(Debugger, 'Self.FNuHuge', 'int64', IntToStr(Int64(HolderHuge)));
    ExpectAs(Debugger, 'Self.FNuHuge', 'uint64', UIntToStr(HolderHuge) + ' (0x' + IntToHex(HolderHuge, 16) + ')');
    ExpectAs(Debugger, 'Self.FNuMinus64', 'uint64', UIntToStr(UInt64(HolderMinus64)));
    ExpectAs(Debugger, 'Self.FNuWord', 'uint', Format('%d (0x%.4x)', [HolderWord, HolderWord]));
    ExpectAs(Debugger, 'Self.FNuBig', 'uint64', Format('%u (0x%.8x)', [HolderBig, HolderBig]));
    ExpectAs(Debugger, 'Self.FNuExtended', 'extended', IntToStr(Seed) + '.125');
    ExpectAs(Debugger, 'GNuExtended', 'extended', IntToStr(Seed) + '.375');
    ExpectAs(Debugger, 'Self.FNuExt80', 'extended80', IntToStr(Seed) + '.125');
    if not AUse64Bit then
    begin
      ExpectAs(Debugger, 'Self.FNuExtended', 'extended80', IntToStr(Seed) + '.125');
      ExpectAs(Debugger, 'Self.FNuExt80', 'extended', IntToStr(Seed) + '.125');
    end;
    ExpectAs(Debugger, 'Self.FNuReal', 'real48', IntToStr(Seed) + '.25');
    ExpectAs(Debugger, 'GNuBig', 'uint', UIntToStr(UnitBig));
    ExpectAs(Debugger, 'GNuReal', 'real48', IntToStr(Seed) + '.5');
    ExpectHint(Debugger, 'GNuBig', 'cardinal', 'Unsupported type "cardinal". Allowed: int, uint, ');
    ExpectHint(Debugger, 'Self.FNuBig', 'cardinal', 'Unsupported type "cardinal". Allowed: int, uint, ');
    ExpectNoMismatch('the type arguments at TNuHolder.Check');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   What TD32 says about the numbers: a Cardinal is one of the two
///   CodeView types of an unsigned 32-bit integer, a UInt64 one of the
///   two of an unsigned 64-bit one, the signed types are the signed
///   ones, and a Real48 is the type $44 -- as locals and as fields of the
///   record. With these the walk through TD32 shows an unsigned field and
///   a Real48 field of a record local by itself.
/// </summary>
procedure TNumberTests.DoTestTd32Types(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  Phases  : TStringList;

  function MemberType(const AStruct, AMember: String): UInt32;
  begin
    Result := 0;
    for var I: Integer := 0 to Debugger.Td32Reader.Classes.Count - 1 do
      if SameText(Debugger.Td32Reader.Classes[I].Name, AStruct) then
        for var M: Integer := 0 to Debugger.Td32Reader.Classes[I].Members.Count - 1 do
          if SameText(Debugger.Td32Reader.Classes[I].Members[M].Name, AMember) then
            Result := Debugger.Td32Reader.Classes[I].Members[M].TypeIdx;
  end;

  function LocalType(const AProc, ALocal: String): UInt32;
  begin
    Result := 0;
    for var I: Integer := 0 to Debugger.Td32Reader.Procs.Count - 1 do
      if Debugger.Td32Reader.Procs[I].Name.EndsWith(AProc) then
        for var L: Integer := 0 to Debugger.Td32Reader.Procs[I].Locals.Count - 1 do
          if SameText(Debugger.Td32Reader.Procs[I].Locals[L].Name, ALocal) then
            Result := Debugger.Td32Reader.Procs[I].Locals[L].TypeIdx;
  end;

  procedure ExpectOneOf(const AWhat: String; AType: UInt32; const AAllowed: array of UInt32);
  begin
    for var I: Integer := Low(AAllowed) to High(AAllowed) do
      if AType = AAllowed[I] then Exit;
    FMismatches.Add(Format('%s: TD32 type $%x is none of the expected ones', [AWhat, AType]));
  end;

  procedure ExpectByTd32(const AName, AExpectedType, AExpected: String);
  var
    EvalHint : String;
    EvalType : String;
    EvalValue: String;
  begin
    Phases.Clear;
    EvalType := '';
    if not Debugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint,
         procedure(APhase: String)
         begin
           Phases.Add(APhase);
         end) then
      FMismatches.Add(AName + ': ' + EvalHint)
    else if (EvalValue <> AExpected) and not EvalValue.StartsWith(AExpected + ' ') then
      FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, EvalValue]))
    else if not SameText(EvalType, AExpectedType) then
      FMismatches.Add(Format('%s: expected to be read as %s, was read as %s', [AName, AExpectedType, EvalType]))
    else if Phases.IndexOf('td32 dotted-walk resolved') < 0 then
      FMismatches.Add(AName + ': not resolved by the walk through TD32');
  end;

const
  // CodeView: the "basic" and the "extended integer" form of each.
  Signed32  : array[0..1] of UInt32 = ($12, $74);
  Unsigned32: array[0..1] of UInt32 = ($22, $75);
  Signed64  : array[0..1] of UInt32 = ($13, $76);
  Unsigned64: array[0..1] of UInt32 = ($23, $77);
  Real48Type: array[0..0] of UInt32 = ($44);
begin
  FUse64Bit := AUse64Bit;
  Phases := TStringList.Create;
  Debugger := StartSession(True, ['Locals']);
  try
    ExpectOneOf('LBig', LocalType('NuLocals', 'LBig'), Unsigned32);
    ExpectOneOf('LMinus', LocalType('NuLocals', 'LMinus'), Signed32);
    ExpectOneOf('LHuge', LocalType('NuLocals', 'LHuge'), Unsigned64);
    ExpectOneOf('LMinus64', LocalType('NuLocals', 'LMinus64'), Signed64);
    ExpectOneOf('TNuRecord.NuBig', MemberType('TNuRecord', 'NuBig'), Unsigned32);
    ExpectOneOf('TNuRecord.NuBefore', MemberType('TNuRecord', 'NuBefore'), Signed32);
    ExpectOneOf('TNuRecord.NuHuge', MemberType('TNuRecord', 'NuHuge'), Unsigned64);
    ExpectOneOf('TNuRecord.NuMinus', MemberType('TNuRecord', 'NuMinus'), Signed64);
    ExpectOneOf('LReal', LocalType('NuLocals', 'LReal'), Real48Type);
    ExpectOneOf('TNuRecord.NuReal', MemberType('TNuRecord', 'NuReal'), Real48Type);
    ExpectNoMismatch('the TD32 types');

    WaitForMarker(Debugger, 'Locals');
    ExpectByTd32('LRec.NuBig', 'uint', RecBig(Seed + 1));
    ExpectByTd32('LRec.NuHuge', 'uint64', RecHuge(Seed + 1));
    ExpectByTd32('LRec.NuBefore', 'int', RecBefore(Seed + 1));
    ExpectByTd32('LRec.NuMinus', 'int64', RecMinus(Seed + 1));
    ExpectByTd32('LRec.NuReal', 'real48', RecReal(Seed + 1));
    ExpectNoMismatch('the record local through TD32');
  finally
    Debugger.Free;
    Phases.Free;
  end;
end;

procedure TNumberTests.TestDefinitions32;
begin
  DoTestDefinitions(False);
end;

procedure TNumberTests.TestFields32;
begin
  DoTestFields(False, True);
end;

procedure TNumberTests.TestFieldsRsmOnly32;
begin
  DoTestFields(False, False);
end;

procedure TNumberTests.TestUnitVariables32;
begin
  DoTestUnitVariables(False, True);
end;

procedure TNumberTests.TestUnitVariablesRsmOnly32;
begin
  DoTestUnitVariables(False, False);
end;

procedure TNumberTests.TestLocals32;
begin
  DoTestLocals(False, True);
end;

procedure TNumberTests.TestLocalsRsmOnly32;
begin
  DoTestLocals(False, False);
end;

procedure TNumberTests.TestTypeArguments32;
begin
  DoTestTypeArguments(False);
end;

procedure TNumberTests.TestTd32Types32;
begin
  DoTestTd32Types(False);
end;

{$IFDEF CPUX64}
procedure TNumberTests.TestDefinitions64;
begin
  DoTestDefinitions(True);
end;

procedure TNumberTests.TestFields64;
begin
  DoTestFields(True, True);
end;

procedure TNumberTests.TestFieldsRsmOnly64;
begin
  DoTestFields(True, False);
end;

procedure TNumberTests.TestUnitVariables64;
begin
  DoTestUnitVariables(True, True);
end;

procedure TNumberTests.TestUnitVariablesRsmOnly64;
begin
  DoTestUnitVariables(True, False);
end;

procedure TNumberTests.TestLocals64;
begin
  DoTestLocals(True, True);
end;

procedure TNumberTests.TestLocalsRsmOnly64;
begin
  DoTestLocals(True, False);
end;

procedure TNumberTests.TestTypeArguments64;
begin
  DoTestTypeArguments(True);
end;

procedure TNumberTests.TestTd32Types64;
begin
  DoTestTd32Types(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TNumberTests);

end.
