// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.EntryParams;

// Where a parameter is before the first instruction of a routine -- on
// its `begin` --, on the fixture unit DebugTarget.EntryParams, and what
// the calling convention in the proc record has to do with it.
//
// On the `begin` no parameter is stored or copied yet. One the caller
// passes the address of and the routine is about to copy has a record
// that names the copy; the address is in a register or in a slot the
// caller pushed, and no record names that slot. It follows from the
// order the convention pushes in and from the widths of the pushed
// parameters around it (Win32), or from the position of the parameter
// (Win64). Under cdecl, stdcall and safecall a record and a Variant
// passed by value are pushed whole on Win32, while a set, an array, an
// object and a short string are passed as their address there too.
//
// Every value follows from the argument DebugTarget.dpr passes to
// EntryParamsProbe, the number of the routine and the position of the
// parameter, by the rules of the fixture, which are repeated here.

interface

uses

  System.Classes,
  System.IOUtils,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.ParamPassing,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,

  Test.DPT.RefParams;

type

  [TestFixture]
  TEntryParamTests = class(TReferenceTests)
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  private
    FDebugger: TDebugger;
    FKept    : TBytes;
    FLocals  : TArray<TLocalVar>;
    FNoted   : Integer;
    FPaused  : Boolean;
    FRoutine : Integer;
    procedure Arrives(const AName: String; AAsAddress: Boolean; const AValue: TBytes);
    procedure DoTestCallingConventions(AUse64Bit: Boolean);
    procedure DoTestCopiesOfTheWholeFile(AUse64Bit: Boolean);
    procedure DoTestEights(AUse64Bit, AUseTd32: Boolean; AConvention: TRsmCallingConvention);
    procedure DoTestFirstBehindHiddenArguments(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestObjects(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestOptimised(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestOptimisedOthers(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestEmptyRecords(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestEmptyRecordsOthers(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestResultPointer(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestConstUnderStackConventions(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestRegisterConvention(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestRegisterConventionOthers(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestSingleParameter(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestSmallUnderStdcall(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestStackConventions(AUse64Bit, AUseTd32: Boolean; const AFirst, ASecond: String;
      AFirstRoutine, ASecondRoutine: Integer; AFirstIsForeign, ASecondIsForeign: Boolean);
    procedure DoTestWidthsUnderStdcall(AUse64Bit, AUseTd32: Boolean);
    procedure Int(const AName: String; AParam: Integer);
    procedure KeepAddressOf(const AName: String; const AObject: TBytes);
    procedure Note(const ARoutine: String);
    procedure Nothing(const AName: String);
    procedure OpenSession(AUse64Bit, AUseTd32: Boolean; const AMarkers: array of String);
    function  Pattern(AParam, ASize: Integer; AFirstDelta: Integer = 0): TBytes;
    procedure PauseAt(const AMarker: String; ARoutine: Integer);
    procedure Scalar(const AName: String; const AValue: TBytes);
    function  ShortOf(AParam: Integer; ATouched: Boolean = False): TBytes;
    procedure StackList(const AName: String; ARoutine: Integer; AForeign: Boolean);
    procedure Value(const AName: String; AByReference: Boolean; const AValue: TBytes);
    function  VariantOf(AParam: Integer; ADelta: Integer = 0): TBytes;
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestCallingConventions32;
    [Test]
    procedure TestConventionInSyntheticStream;
    [Test]
    procedure TestPositionsInSyntheticStream64;
    [Test]
    procedure TestPushedSlotsOfTheWholeFile32;
    [Test]
    procedure TestRegisterPositionsOfTheWholeFile32;
    [Test]
    procedure TestCopiesOfTheWholeFile32;
    [Test]
    procedure TestRegisterConvention32;
    [Test]
    procedure TestRegisterConventionRsmOnly32;
    [Test]
    procedure TestRegisterConventionOthers32;
    [Test]
    procedure TestRegisterConventionOthersRsmOnly32;
    [Test]
    procedure TestStdcallAndCdecl32;
    [Test]
    procedure TestStdcallAndCdeclRsmOnly32;
    [Test]
    procedure TestPascalAndSafecall32;
    [Test]
    procedure TestPascalAndSafecallRsmOnly32;
    [Test]
    procedure TestConstUnderStackConventions32;
    [Test]
    procedure TestConstUnderStackConventionsRsmOnly32;
    [Test]
    procedure TestSingleParameter32;
    [Test]
    procedure TestSingleParameterRsmOnly32;
    [Test]
    procedure TestWidthsUnderStdcall32;
    [Test]
    procedure TestWidthsUnderStdcallRsmOnly32;
    [Test]
    procedure TestEightsUnderStdcall32;
    [Test]
    procedure TestEightsUnderStdcallRsmOnly32;
    [Test]
    procedure TestEightsUnderRegister32;
    [Test]
    procedure TestEightsUnderRegisterRsmOnly32;
    [Test]
    procedure TestEightsUnderPascal32;
    [Test]
    procedure TestEightsUnderPascalRsmOnly32;
    [Test]
    procedure TestSmallUnderStdcall32;
    [Test]
    procedure TestSmallUnderStdcallRsmOnly32;
    [Test]
    procedure TestResultPointer32;
    [Test]
    procedure TestResultPointerRsmOnly32;
    [Test]
    procedure TestOptimised32;
    [Test]
    procedure TestOptimisedRsmOnly32;
    [Test]
    procedure TestOptimisedOthers32;
    [Test]
    procedure TestOptimisedOthersRsmOnly32;
    [Test]
    procedure TestEmptyRecords32;
    [Test]
    procedure TestEmptyRecordsRsmOnly32;
    [Test]
    procedure TestEmptyRecordsOthers32;
    [Test]
    procedure TestEmptyRecordsOthersRsmOnly32;
    [Test]
    procedure TestFirstBehindHiddenArguments32;
    [Test]
    procedure TestFirstBehindHiddenArgumentsRsmOnly32;
    [Test]
    procedure TestObjects32;
    [Test]
    procedure TestObjectsRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestCallingConventions64;
    [Test]
    procedure TestSlotsBehindTheRegistersOfTheWholeFile64;
    [Test]
    procedure TestParameterPositionsOfTheWholeFile64;
    [Test]
    procedure TestCopiesOfTheWholeFile64;
    [Test]
    procedure TestRegisterConvention64;
    [Test]
    procedure TestRegisterConventionRsmOnly64;
    [Test]
    procedure TestRegisterConventionOthers64;
    [Test]
    procedure TestRegisterConventionOthersRsmOnly64;
    [Test]
    procedure TestStdcallAndCdecl64;
    [Test]
    procedure TestStdcallAndCdeclRsmOnly64;
    [Test]
    procedure TestPascalAndSafecall64;
    [Test]
    procedure TestPascalAndSafecallRsmOnly64;
    [Test]
    procedure TestConstUnderStackConventions64;
    [Test]
    procedure TestConstUnderStackConventionsRsmOnly64;
    [Test]
    procedure TestSingleParameter64;
    [Test]
    procedure TestSingleParameterRsmOnly64;
    [Test]
    procedure TestWidthsUnderStdcall64;
    [Test]
    procedure TestWidthsUnderStdcallRsmOnly64;
    [Test]
    procedure TestEightsUnderStdcall64;
    [Test]
    procedure TestEightsUnderStdcallRsmOnly64;
    [Test]
    procedure TestEightsUnderRegister64;
    [Test]
    procedure TestEightsUnderRegisterRsmOnly64;
    [Test]
    procedure TestEightsUnderPascal64;
    [Test]
    procedure TestEightsUnderPascalRsmOnly64;
    [Test]
    procedure TestSmallUnderStdcall64;
    [Test]
    procedure TestSmallUnderStdcallRsmOnly64;
    [Test]
    procedure TestResultPointer64;
    [Test]
    procedure TestResultPointerRsmOnly64;
    [Test]
    procedure TestOptimised64;
    [Test]
    procedure TestOptimisedRsmOnly64;
    [Test]
    procedure TestOptimisedOthers64;
    [Test]
    procedure TestOptimisedOthersRsmOnly64;
    [Test]
    procedure TestEmptyRecords64;
    [Test]
    procedure TestEmptyRecordsRsmOnly64;
    [Test]
    procedure TestEmptyRecordsOthers64;
    [Test]
    procedure TestEmptyRecordsOthersRsmOnly64;
    [Test]
    procedure TestLayoutOfTheWholeFile64;
    [Test]
    procedure TestPositionsByDeclaration64;
    [Test]
    procedure TestFirstBehindHiddenArguments64;
    [Test]
    procedure TestFirstBehindHiddenArgumentsRsmOnly64;
    [Test]
    procedure TestObjects64;
    [Test]
    procedure TestObjectsRsmOnly64;
{$ENDIF}
  end;

implementation

const
  // The argument DebugTarget.dpr passes to EntryParamsProbe.
  EntrySeed = 60;
  // Sizes of the types of the fixture.
  WideSize = 24;
  SetSize  = 32;
  ArrSize  = 8;
  ObjSize  = 12;
  // The numbers the fixture gives its routines.
  RegBehind    = 0;
  RegBetween   = 1;
  RegAlone     = 2;
  Take         = 3;
  RegResult    = 4;
  Inner        = 5;
  Std          = 6;
  Cdecl        = 7;
  Pascal       = 8;
  Safecall     = 9;
  StdConst     = 10;
  PascalConst  = 11;
  StdShort     = 12;
  CdeclVar     = 13;
  StdOpen      = 14;
  RegWidths    = 15;
  StdWidths    = 16;
  StdAfterWide = 17;
  StdEights      = 18;
  StdEightsConst = 19;
  RegEights      = 20;
  RegEightsConst = 21;
  StdResult      = 22;
  CdeclResult    = 23;
  PascalResult   = 24;
  SafecallResult = 25;
  RegFirstResult = 26;
  Make           = 27;
  StdObjects     = 28;
  RegObjects     = 29;
  InnerFirst     = 30;
  PascalEights      = 31;
  PascalEightsConst = 32;
  StdSmall          = 33;
  StdSmallConst     = 34;
  OptText      = 42;
  OptName      = 43;
  OptInner     = 44;
  OptInnerText = 45;
  OptMake      = 46;
  OptCopy      = 47;
  OptEmpty     = 48;
  OptEmptyText = 49;
  EmptyConst   = 50;
  EmptyStd     = 51;
  OptEmptySafe = 52;
  EmptyText    = 53;
  OptEmptyVar  = 54;
  EmptyFar     = 55;

type

  /// <summary>
  ///   The code of the Win32 fixture image, to tell whether a routine
  ///   builds a frame.
  /// </summary>
  TWin32Code = record
  private
    FImage  : TBytes;
    FTextRaw: Integer;
  public
    function  HasEbpFrame(ASegmentOffset: NativeUInt): Boolean;
    procedure Load(const AExePath: String);
  end;

/// <summary>
///   As TDebugger.ProcUsesEbpFrame reads the code of the process: pushes,
///   then mov ebp, esp.
/// </summary>
function TWin32Code.HasEbpFrame(ASegmentOffset: NativeUInt): Boolean;
var
  P: Integer;
begin
  P := FTextRaw + Integer(ASegmentOffset);
  if (P < 0) or (P >= Length(FImage) - 16) then
    Exit(False);
  while FImage[P] in [$50..$57] do
    Inc(P);
  Result := ((FImage[P] = $8B) and (FImage[P + 1] = $EC)) or ((FImage[P] = $89) and (FImage[P + 1] = $E5));
end;

procedure TWin32Code.Load(const AExePath: String);
var
  Header: Integer;
begin
  FImage := TFile.ReadAllBytes(AExePath);
  Header := PInteger(@FImage[$3C])^;
  // The file offset of the first section, the code.
  FTextRaw := PInteger(@FImage[Header + 24 + PWord(@FImage[Header + 20])^ + 20])^;
end;

// The value of the Integer parameter AParam of the routine ARoutine
// (EpInt of the fixture).
function EpInt(ARoutine, AParam: Integer): Integer;
begin
  Result := EntrySeed + 100 * ARoutine + AParam;
end;

function IntBytes(AValue: Int64; ASize: Integer): TBytes;
begin
  SetLength(Result, ASize);
  Move(AValue, Result[0], ASize);
end;

function Int32At(const ABytes: TBytes): Integer;
begin
  Move(ABytes[0], Result, SizeOf(Result));
end;

function DoubleBytes(AValue: Double): TBytes;
begin
  SetLength(Result, SizeOf(AValue));
  Move(AValue, Result[0], SizeOf(AValue));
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

{ TEntryParamTests }

function TEntryParamTests.FixtureFile: String;
begin
  Result := 'DebugTarget.EntryParams.pas';
end;

function TEntryParamTests.MarkerPrefix: String;
begin
  Result := 'EP-BP';
end;

procedure TEntryParamTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TEntryParamTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

/// <summary>
///   Starts a session with a breakpoint on each of AMarkers; PauseAt
///   takes the pauses in the order of the fixture.
/// </summary>
procedure TEntryParamTests.OpenSession(AUse64Bit, AUseTd32: Boolean; const AMarkers: array of String);
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  FPaused := False;
  FDebugger := nil;
  FDebugger := StartSession(AUseTd32, AMarkers);
end;

/// <summary>
///   Runs to the marker AMarker and reads the locals there; what is
///   expected from then on are the values of the routine ARoutine.
/// </summary>
procedure TEntryParamTests.PauseAt(const AMarker: String; ARoutine: Integer);
begin
  if FPaused then
    FDebugger.ResumeExecution;
  FPaused := True;
  WaitForMarker(FDebugger, AMarker);
  FLocals := FDebugger.GetLocals(FDebugger.LastThreadHit);
  FRoutine := ARoutine;
end;

/// <summary>
///   Puts the routine in front of the mismatches noted since the last
///   call, so that one session reports those of all its routines.
/// </summary>
procedure TEntryParamTests.Note(const ARoutine: String);
begin
  while FNoted < FMismatches.Count do
  begin
    FMismatches[FNoted] := ARoutine + '.' + FMismatches[FNoted];
    Inc(FNoted);
  end;
end;

/// <summary>
///   ASize consecutive bytes from the start the fixture gives the
///   parameter AParam of the routine (EpStart, EpFill); AFirstDelta is
///   added to the first, as EpTouch does.
/// </summary>
function TEntryParamTests.Pattern(AParam, ASize: Integer; AFirstDelta: Integer): TBytes;
var
  Start: Integer;
begin
  Start := EntrySeed + 16 * FRoutine + 3 * AParam;
  SetLength(Result, ASize);
  for var I: Integer := 0 to ASize - 1 do
    Result[I] := Byte(Start + I);
  Result[0] := Byte(Result[0] + AFirstDelta);
end;

/// <summary>
///   The short string of the parameter AParam as it is in memory: the
///   length, then 'e', a letter for the routine and a digit for the
///   parameter (EpShortOf). A routine that got it by value makes the 'e'
///   an 'f'.
/// </summary>
function TEntryParamTests.ShortOf(AParam: Integer; ATouched: Boolean): TBytes;
begin
  SetLength(Result, 4);
  Result[0] := 3;
  Result[1] := Ord('e') + Ord(ATouched);
  Result[2] := Ord('a') + FRoutine;
  Result[3] := Ord('0') + AParam;
end;

/// <summary>
///   The Variant of the parameter AParam as it is in memory: varInteger,
///   three reserved words, the value (EpVarOf); a routine that got it by
///   value adds 1.
/// </summary>
function TEntryParamTests.VariantOf(AParam: Integer; ADelta: Integer): TBytes;
begin
  Result := IntBytes(3, 8) + IntBytes(EpInt(FRoutine, AParam) + ADelta, 4);
end;

/// <summary>
///   Notes a mismatch unless the local AName is an Integer with the value
///   of the parameter AParam.
/// </summary>
procedure TEntryParamTests.Int(const AName: String; AParam: Integer);
begin
  ExpectLocal(FLocals, AName, False, IntBytes(EpInt(FRoutine, AParam), 4));
end;

/// <summary>
///   An object of eight bytes under the register convention on Win64, on
///   the `begin` of the routine: the caller passes the address of its
///   object, and the routine takes the eight bytes that arrive for the
///   object itself. Notes a mismatch unless the parameter AName is
///   reported as those bytes, not read behind them, and they are the
///   address of AObject; keeps them, for what the routine has in its
///   body (FKept).
/// </summary>
procedure TEntryParamTests.KeepAddressOf(const AName: String; const AObject: TBytes);
var
  Behind: TBytes;
begin
  FKept := nil;
  for var L: TLocalVar in FLocals do
    if SameText(L.Name, AName) then
      FKept := Copy(L.RawBytes, 0, 8);
  ExpectLocal(FLocals, AName, False, nil);
  if Length(FKept) <> 8 then
  begin
    FMismatches.Add(AName + ': not eight bytes');
    FKept := IntBytes(0, 8);
    Exit;
  end;
  Behind := FDebugger.ReadProcessMemory(Pointer(PNativeUInt(@FKept[0])^), Length(AObject));
  if (Length(Behind) <> Length(AObject)) or not CompareMem(@Behind[0], @AObject[0], Length(AObject)) then
    FMismatches.Add(AName + ': what arrived is not the address of the object the caller passed');
end;

/// <summary>
///   Notes a mismatch unless the local AName, a parameter that is its
///   value itself and may be in a register, has the bytes AValue.
/// </summary>
procedure TEntryParamTests.Scalar(const AName: String; const AValue: TBytes);
begin
  ExpectLocal(FLocals, AName, False, AValue);
end;

/// <summary>
///   Notes a mismatch unless the local AName has no value and is not
///   reported as passed by reference.
/// </summary>
procedure TEntryParamTests.Nothing(const AName: String);
begin
  for var L: TLocalVar in FLocals do
    if SameText(L.Name, AName) then
    begin
      if L.ByReference or (Length(L.RawBytes) > 0) then
        FMismatches.Add(AName + ': a value where none can be read');
      Exit;
    end;
  FMismatches.Add(AName + ': not among the locals');
end;

/// <summary>
///   Notes a mismatch unless the local AName is reported as read behind
///   an address or not, as AByReference says, its bytes begin with those
///   of AValue, and the address reported for its value leads to all of
///   AValue.
/// </summary>
procedure TEntryParamTests.Value(const AName: String; AByReference: Boolean; const AValue: TBytes);
var
  Bytes: TBytes;
  Hex  : String;
begin
  if Length(AValue) > 8 then
    ExpectLocal(FLocals, AName, AByReference, Copy(AValue, 0, 8))
  else
    ExpectLocal(FLocals, AName, AByReference, AValue);
  for var L: TLocalVar in FLocals do
    if SameText(L.Name, AName) then
    begin
      if L.ValueAddress = nil then
      begin
        FMismatches.Add(Format('%s: no address of the value', [AName]));
        Exit;
      end;
      Bytes := FDebugger.ReadProcessMemory(L.ValueAddress, Length(AValue));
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
///   What is expected of the parameter AName on the `begin` of its
///   routine: its bytes behind the address the caller passed, or its
///   bytes themselves where the caller passed those -- in a slot, all
///   of them, or in a register.
/// </summary>
procedure TEntryParamTests.Arrives(const AName: String; AAsAddress: Boolean; const AValue: TBytes);
begin
  if not AAsAddress then
    for var L: TLocalVar in FLocals do
      if SameText(L.Name, AName) and (L.ValueAddress = nil) then
      begin
        ExpectLocal(FLocals, AName, False, Copy(AValue, 0, 8));
        Exit;
      end;
  Value(AName, AAsAddress, AValue);
end;

/// <summary>
///   Static: the calling convention the reader takes from the proc
///   record of routines of the fixture -- every convention, a method, a
///   nested routine -- and of routines of the RTL: the API of Windows is
///   declared stdcall, and the helpers the compiler calls with a variable
///   number of arguments are cdecl.
///   <para>EpAsmStd is written in assembler. EpAlignedStd, EpAligned8Std,
///   EpAligned2Std and EpAligned1Std have their code aligned to 16, 8
///   and 2 bytes and not at all, which is the byte in front of the
///   signature block: the convention is read behind every one.</para>
/// </summary>
procedure TEntryParamTests.DoTestCallingConventions(AUse64Bit: Boolean);
const
  Names: array[0..22] of String = ('EpRegBehind', 'TEpHost.Take', 'EpRegResult', 'EpInner', 'EpStd', 'EpCdecl',
    'EpPascal', 'EpSafecall', 'EpStdConst', 'EpPascalConst', 'EpStdShort', 'EpCdeclVar', 'EntryParamsProbe',
    'EpStdResult', 'EpPascalResult', 'EpSafecallResult', 'CloseHandle', 'WriteFile', 'EpAsmStd', 'EpAlignedStd',
    'EpAligned8Std', 'EpAligned2Std', 'EpAligned1Std');
  Conventions: array[0..22] of TRsmCallingConvention = (ccRegister, ccRegister, ccRegister, ccRegister, ccStdCall,
    ccCdecl, ccPascal, ccSafeCall, ccStdCall, ccPascal, ccStdCall, ccCdecl, ccRegister, ccStdCall, ccPascal,
    ccSafeCall, ccStdCall, ccStdCall, ccStdCall, ccStdCall, ccStdCall, ccStdCall, ccStdCall);
  // The helper for an indexed read of a variant array is cdecl in the
  // 32-bit RTL only, the one that concatenates strings in the 64-bit.
  CdeclHelper: array[Boolean] of String = ('@VarArrayGet', '@UStrCatN');
var
  Reader: TRsmReader;
  Wrong : TStringList;

  procedure Check(const AName: String; AConvention: TRsmCallingConvention);
  var
    Idx: Integer;
  begin
    Idx := Reader.FindProcByName(AName);
    if Idx < 0 then
      Wrong.Add(AName + ': no such routine')
    else if Reader.Procs[Idx].CallingConvention <> AConvention then
      Wrong.Add(Format('%s: convention %d, expected %d',
        [AName, Ord(Reader.Procs[Idx].CallingConvention), Ord(AConvention)]));
  end;

begin
  Reader := TRsmReader.Create;
  Wrong := TStringList.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    for var I: Integer := 0 to High(Names) do
      Check(Names[I], Conventions[I]);
    Check(CdeclHelper[AUse64Bit], ccCdecl);
    Assert.AreEqual('', Wrong.Text.Trim, 'calling conventions');
  finally
    Wrong.Free;
    Reader.Free;
  end;
end;

procedure TEntryParamTests.TestCallingConventions32;
begin
  DoTestCallingConventions(False);
end;

/// <summary>
///   Synthetic: the byte of the calling convention behind the signature
///   block of a routine. The bytes are those of EpStdShort in the 32-bit
///   fixture, under a shorter name. Only the four bytes $81 .. $84 name
///   a convention. And the definition of a routine that a record without
///   an address referred to before -- which the scanner then completes
///   instead of adding a routine -- has its convention read as well.
/// </summary>
procedure TEntryParamTests.TestConventionInSyntheticStream;
const
  // Tag, name, payload header with an address slot, the address and the
  // code size of the routine.
  Head: array[0..12] of Byte = ($28, $03, Ord('F'), Ord('o'), Ord('o'), $20, $00, $00, $C7, $EB, $FB, $04, $88);
  // Attributes, result type, owner class; the calling convention
  // follows.
  Tail: array[0..2] of Byte = ($04, $02, $00);
  // Tag, name and the payload header of a cross reference, which has no
  // address slot.
  Reference: array[0..7] of Byte = ($28, $03, Ord('F'), Ord('o'), Ord('o'), $00, $00, $00);
  StdCall = $83;
  // The exponent of the code alignment: 4 bytes.
  Alignment = $02;

  function ConventionOf(AConvention: Byte; AReferencedBefore: Boolean): TRsmCallingConvention;
  var
    At   : Integer;
    Buf  : TBytes;
    Found: Boolean;
    S    : TRsmScanner;
  begin
    Result := ccRegister;
    SetLength(Buf, 64);
    Buf[0] := $43; Buf[1] := $53; Buf[2] := $48; Buf[3] := $37;
    At := 4;
    if AReferencedBefore then
    begin
      Move(Reference[0], Buf[At], Length(Reference));
      Inc(At, Length(Reference));
    end;
    Move(Head[0], Buf[At], Length(Head));
    Inc(At, Length(Head));
    Buf[At] := Alignment;
    Move(Tail[0], Buf[At + 1], Length(Tail));
    Buf[At + 1 + Length(Tail)] := AConvention;
    S := TRsmScanner.Create;
    try
      S.LoadFromBytes(Buf);
      Found := False;
      for var P: Integer := 0 to S.Procs.Count - 1 do
        if S.Procs[P].Name = 'Foo' then
        begin
          Found := True;
          Result := S.Procs[P].CallingConvention;
        end;
      Assert.IsTrue(Found, 'the synthetic proc record was not read');
    finally
      S.Free;
    end;
  end;

begin
  Assert.AreEqual(Ord(ccStdCall), Ord(ConventionOf(StdCall, False)), 'the definition of a routine');
  Assert.AreEqual(Ord(ccRegister), Ord(ConventionOf($85, False)), 'the byte behind the four conventions');
  Assert.AreEqual(Ord(ccStdCall), Ord(ConventionOf(StdCall, True)),
    'the definition of a routine a record referred to before');
end;

/// <summary>
///   Synthetic, scanned as a 64-bit stream: the positions the scanner
///   gives the parameters of a method whose Self the optimiser keeps in
///   a register. The records are those of TList&lt;IInterface&gt;.ExtractItem
///   in the 64-bit fixture file, in a routine with a shorter name: Self
///   in RCX, Value in the home slot of position 2, Direction in R9, and
///   behind them the pointer for the result in the home slot of position
///   1. Self is the first argument, the pointer the second, and the
///   declared parameters follow in the order of their records.
///   <para>The same records in front of every routine, where they
///   belong to none, are passed over.</para>
///   <para>A second routine has the records of the function _StrLong of
///   the 64-bit RTL -- val in RAX, width in R8, registers the routine
///   chose --, with the pointer for the result in the home slot of
///   position 0 instead of in RCX: val and width are the second and the
///   third argument, behind the pointer.</para>
/// </summary>
procedure TEntryParamTests.TestPositionsInSyntheticStream64;
const
  Signature: array[0..3] of Byte = ($43, $53, $48, $37);
  // Tag, name, payload header with an address slot, address, code size,
  // code alignment of a 64-bit unit, attributes, result type, owner class.
  Routine: array[0..15] of Byte = ($28, $03, Ord('F'), Ord('o'), Ord('o'), $20, $00, $00, $C7, $EB, $FB, $04, $88,
    $04, $02, $00);
  // Self: register form, register 1 (RCX).
  SelfInRcx: array[0..11] of Byte = ($21, $04, Ord('S'), Ord('e'), Ord('l'), Ord('f'), $16, $00, $00, $85, $08, $02);
  // Value: memory form, +32.
  ValueAt32: array[0..11] of Byte = ($21, $05, Ord('V'), Ord('a'), Ord('l'), Ord('u'), Ord('e'), $62, $00, $00, $18,
    $40);
  // Direction: register form, register 9 (R9).
  DirectionInR9: array[0..16] of Byte = ($21, $09, Ord('D'), Ord('i'), Ord('r'), Ord('e'), Ord('c'), Ord('t'),
    Ord('i'), Ord('o'), Ord('n'), $16, $00, $00, $8D, $02, $12);
  // The pointer for the result: memory form, +24.
  ResultAt24: array[0..12] of Byte = ($23, $06, Ord('R'), Ord('e'), Ord('s'), Ord('u'), Ord('l'), Ord('t'), $66, $00,
    $00, $18, $30);
  // The second routine, at another address.
  Other: array[0..15] of Byte = ($28, $03, Ord('B'), Ord('a'), Ord('r'), $20, $00, $00, $C7, $ED, $FB, $04, $88,
    $04, $02, $00);
  // val: register form, register 0 (RAX).
  ValInRax: array[0..9] of Byte = ($21, $03, Ord('v'), Ord('a'), Ord('l'), $16, $00, $00, $0C, $00);
  // width: register form, register 8 (R8).
  WidthInR8: array[0..11] of Byte = ($21, $05, Ord('w'), Ord('i'), Ord('d'), Ord('t'), Ord('h'), $16, $00, $00, $0C,
    $10);
  // The pointer for the result: memory form, +16.
  ResultAt16: array[0..12] of Byte = ($23, $06, Ord('R'), Ord('e'), Ord('s'), Ord('u'), Ord('l'), Ord('t'), $66, $00,
    $00, $2A, $20);
  Padding = 32;
var
  Buf       : TBytes;
  Found     : Boolean;
  FoundOther: Boolean;
  Scanner   : TRsmScanner;

  procedure Add(const ABytes: array of Byte);
  var
    At: Integer;
  begin
    At := Length(Buf);
    SetLength(Buf, At + Length(ABytes));
    Move(ABytes[0], Buf[At], Length(ABytes));
  end;

  procedure AddParams;
  begin
    Add(SelfInRcx);
    Add(ValueAt32);
    Add(DirectionInR9);
    Add(ResultAt24);
  end;

begin
  Buf := nil;
  Add(Signature);
  // Belonging to no routine.
  AddParams;
  Add(Routine);
  AddParams;
  Add(Other);
  Add(ValInRax);
  Add(WidthInR8);
  Add(ResultAt16);
  SetLength(Buf, Length(Buf) + Padding);
  Scanner := TRsmScanner.Create;
  try
    Scanner.Is64Bit := True;
    Scanner.LoadFromBytes(Buf);
    Found := False;
    FoundOther := False;
    for var P: Integer := 0 to Scanner.Procs.Count - 1 do
      if Scanner.Procs[P].Name = 'Foo' then
      begin
        Found := True;
        Assert.AreEqual(4, Integer(Scanner.Procs[P].Locals.Count), 'the parameters of the synthetic routine');
        Assert.IsTrue(Scanner.Procs[P].Locals[0].Name = 'Self', 'the first parameter');
        Assert.AreEqual(0, Integer(Scanner.Procs[P].Locals[0].RegParamIdx), 'Self, in front of the pointer');
        Assert.AreEqual(2, Integer(Scanner.Procs[P].Locals[1].RegParamIdx), 'Value, by its home slot');
        Assert.AreEqual(3, Integer(Scanner.Procs[P].Locals[2].RegParamIdx), 'Direction');
        Assert.AreEqual(1, Integer(Scanner.Procs[P].Locals[3].RegParamIdx), 'the pointer for the result');
      end
      else if Scanner.Procs[P].Name = 'Bar' then
      begin
        FoundOther := True;
        Assert.AreEqual(3, Integer(Scanner.Procs[P].Locals.Count), 'the parameters of the second routine');
        Assert.AreEqual(1, Integer(Scanner.Procs[P].Locals[0].RegParamIdx), 'val, behind the pointer');
        Assert.AreEqual(2, Integer(Scanner.Procs[P].Locals[1].RegParamIdx), 'width');
        Assert.AreEqual(0, Integer(Scanner.Procs[P].Locals[2].RegParamIdx), 'the pointer for the result');
      end;
    Assert.IsTrue(Found, 'the synthetic proc record was not read');
    Assert.IsTrue(FoundOther, 'the second synthetic proc record was not read');
  finally
    Scanner.Free;
  end;
end;

/// <summary>
///   Static, over every routine of the Win32 symbol file that builds a
///   frame -- the RTL as the compiler built it, beside the fixtures: the
///   slots of the pushed parameters as TParamPassing works them out
///   against the slots the records name. Going up from the lowest slot,
///   +8, a parameter whose record names its slot is expected where the
///   one below it ends -- its slot plus Win32PushedWidth -- plus what
///   is pushed for each parameter between them whose slot no record
///   names (TryGetEntrySlot). That holds only where the order the
///   convention pushes in is the one the proc record says, the widths
///   are right for every type that occurs, a parameter the routine
///   copies takes the one slot of its address, and a record without
///   fields takes none.
///   <para>No slot is worked out for a parameter whose record names it
///   -- the record says it -- nor for one that arrives in a
///   register.</para>
/// </summary>
procedure TEntryParamTests.TestPushedSlotsOfTheWholeFile32;
const
  LowestSlot = 8;
  SlotSize   = 4;
  // EAX, EDX and ECX.
  ParamRegisters = 3;
  // Fewer than the file has: parameters whose record names the pushed
  // slot, by convention, and those of them above a parameter whose
  // record does not.
  LeastChecked: array[TRsmCallingConvention] of Integer = (1000, 15, 8, 100, 10);
  LeastAboveCopies = 80;
var
  Between  : Integer;
  Checked  : array[TRsmCallingConvention] of Integer;
  Code     : TWin32Code;
  Expected : Integer;
  L        : TRsmLocal;
  Off      : Integer;
  Passing  : TParamPassing;
  Proc     : TRsmProc;
  Reader   : TRsmReader;
  WithCopy : Integer;
  Wrong    : TStringList;
begin
  Reader := TRsmReader.Create;
  Passing := TParamPassing.Create(Reader);
  Wrong := TStringList.Create;
  try
    Reader.LoadFromFile(ExePath(False));
    Code.Load(ExePath(False));
    FillChar(Checked, SizeOf(Checked), 0);
    WithCopy := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      if (Proc.SegmentOffset = 0) or Proc.ReferenceOnly or not Code.HasEbpFrame(Proc.SegmentOffset) then Continue;
      Expected := LowestSlot;
      Between := 0;
      for var K: Integer in Passing.Win32SlotOrder(Proc) do
      begin
        L := Proc.Locals[K];
        if Passing.IsPushedByCaller(L, True) then
        begin
          if Passing.TryGetEntrySlot(Proc, K, True, Off) then
            Wrong.Add(Format('%s.%s: its record names the slot, and one was worked out', [Proc.Name, L.Name]));
          if L.BpOffset <> Expected + Between then
            Wrong.Add(Format('%s.%s: at +%d, expected at +%d (convention %d, %d bytes without a named slot below)',
              [Proc.Name, L.Name, L.BpOffset, Expected + Between, Ord(Proc.CallingConvention), Between]));
          Inc(Checked[Proc.CallingConvention]);
          if Between > 0 then
            Inc(WithCopy);
          Expected := L.BpOffset + Passing.Win32PushedWidth(Proc, K);
          Between := 0;
        end
        else if (Proc.CallingConvention = ccRegister) and
                (Passing.Win32EntryRegisterPosition(Proc, K, True) < ParamRegisters) then
        begin
          if Passing.TryGetEntrySlot(Proc, K, True, Off) then
            Wrong.Add(Format('%s.%s: arrives in a register, and a slot was worked out', [Proc.Name, L.Name]));
        end
        else if Passing.TryGetEntrySlot(Proc, K, True, Off) then
        begin
          if Off <> Expected + Between then
            Wrong.Add(Format('%s.%s: worked out at +%d, expected at +%d',
              [Proc.Name, L.Name, Off, Expected + Between]));
          Inc(Between, Passing.Win32PushedWidth(Proc, K));
        end;
      end;
    end;
    Assert.AreEqual('', Copy(Wrong.Text, 1, 4000).Trim, Format('%d pushed parameters not where expected',
      [Wrong.Count]));
    for var C: TRsmCallingConvention := Low(TRsmCallingConvention) to High(TRsmCallingConvention) do
      Assert.IsTrue(Checked[C] >= LeastChecked[C], Format('only %d parameters of convention %d checked',
        [Checked[C], Ord(C)]));
    Assert.IsTrue(WithCopy >= LeastAboveCopies, Format('only %d parameters above a copied one checked', [WithCopy]));
  finally
    Wrong.Free;
    Passing.Free;
    Reader.Free;
  end;
end;

/// <summary>
///   Static, over every routine of the Win32 symbol file: the position
///   the scanner gives a parameter that is not pushed
///   (TRsmLocal.RegParamIdx) is the number of such parameters in front
///   of it, in the order of the records. Nothing else moves it on
///   Win32: the frame of the routine around a nested one is pushed, the
///   pointer for a result is the last argument, as its record is the
///   last, a pushed parameter takes no register, and an offset of +16
///   and above is that of a pushed parameter, not a home slot. (Which
///   register a parameter arrives in is counted again where it is read,
///   TParamPassing.Win32EntryRegisterPosition.)
/// </summary>
procedure TEntryParamTests.TestRegisterPositionsOfTheWholeFile32;
const
  // Bit of the first byte of the payload header: a nested routine.
  NestedRoutine = $01;
  // The lowest offset a Win64 record names a home slot with.
  LikeHomeSlot  = 16;
  // Fewer than the file has: parameters checked, those of them in
  // nested routines, in front of a pointer for a result, and behind a
  // pushed parameter with an offset a home slot could have.
  LeastChecked      = 10000;
  LeastNested       = 100;
  LeastWithResult   = 500;
  LeastBehindPushed = 100;
var
  BehindPushed: Integer;
  Checked     : Integer;
  Count       : Integer;
  HasResult   : Boolean;
  Header      : NativeInt;
  L           : TRsmLocal;
  Nested      : Integer;
  Proc        : TRsmProc;
  Pushed      : Boolean;
  Reader      : TRsmReader;
  WithResult  : Integer;
  Wrong       : TStringList;
begin
  Reader := TRsmReader.Create;
  Wrong := TStringList.Create;
  try
    Reader.LoadFromFile(ExePath(False));
    BehindPushed := 0;
    Checked := 0;
    Nested := 0;
    WithResult := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      Header := NativeInt(Proc.StreamOffset);
      Header := Header + 2 + Reader.Scanner.ByteAt(Header + 1);
      HasResult := False;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
        HasResult := HasResult or ((Proc.Locals[I].Kind in [lkRegister, lkStackParam]) and
          (Reader.Scanner.ByteAt(NativeInt(Proc.Locals[I].StreamOffset)) = TRsmTag.RESULT_TAG));
      Count := 0;
      Pushed := False;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
      begin
        L := Proc.Locals[I];
        if L.Kind = lkStackParam then
          Pushed := Pushed or (L.BpOffset >= LikeHomeSlot);
        if L.Kind <> lkRegister then Continue;
        if L.RegParamIdx <> Count then
          Wrong.Add(Format('%s.%s: position %d, and %d parameters in front of it are not pushed',
            [Proc.Name, L.Name, L.RegParamIdx, Count]));
        Inc(Checked);
        if (Reader.Scanner.ByteAt(Header) and NestedRoutine) <> 0 then
          Inc(Nested);
        if HasResult then
          Inc(WithResult);
        if Pushed then
          Inc(BehindPushed);
        Inc(Count);
      end;
    end;
    Assert.AreEqual('', Copy(Wrong.Text, 1, 4000).Trim, 'positions of the parameters that are not pushed');
    Assert.IsTrue(Checked >= LeastChecked, Format('only %d parameters checked', [Checked]));
    Assert.IsTrue(Nested >= LeastNested, Format('only %d parameters of nested routines', [Nested]));
    Assert.IsTrue(WithResult >= LeastWithResult,
      Format('only %d parameters of routines with a pointer for the result', [WithResult]));
    Assert.IsTrue(BehindPushed >= LeastBehindPushed,
      Format('only %d parameters behind a pushed one at +16 or above', [BehindPushed]));
  finally
    Wrong.Free;
    Reader.Free;
  end;
end;

/// <summary>
///   Static, over the routines of a symbol file: which parameters a
///   routine copies. A routine compiled without optimisation leaves a
///   parameter that arrives as its value in the slot the caller has for
///   it -- on Win64 the home slot of its position, on Win32 the slot the
///   caller pushed --, and the record names that slot. Of a value the
///   caller passes the address of it makes a copy among its locals
///   where the parameter is passed by value, and the record names the
///   copy. So the record of a value parameter names a slot of the caller
///   unless TParamPassing.PassedAsAddress says that the address is
///   passed and the value copied -- for every type and under every
///   calling convention the file has.
///   <para>That a parameter is a copy is taken from a record that names
///   no slot of the caller only in the units of the fixture program,
///   and there in a routine that has no variable in a register: an
///   optimised routine keeps a parameter where it likes. On Win32 the
///   routine must have a convention that passes nothing in a register
///   as well, since a parameter that arrives in a register is stored
///   among the locals. That a slot of the caller is no copy holds in
///   every routine (on Win32: every one that builds a frame).</para>
///   <para>Left out is a record without fields: nothing is passed for
///   it, and the place its record names under stdcall on Win32 is one
///   the routine has for something else (AEmpty of EpEmptyStd).</para>
/// </summary>
procedure TEntryParamTests.DoTestCopiesOfTheWholeFile(AUse64Bit: Boolean);
const
  FirstSlot: array[Boolean] of Integer = (8, 16);
  SlotSize : array[Boolean] of Integer = (4, 8);
  // The units of the fixture program.
  OwnUnits = 'DebugTarget';
  // Fewer than the file has: parameters checked, copies among them, and
  // copies in routines of cdecl, stdcall and safecall.
  LeastChecked: array[Boolean] of Integer = (1000, 4000);
  LeastCopies : array[Boolean] of Integer = (30, 100);
  LeastForeign: array[Boolean] of Integer = (15, 30);
var
  AsAddress: Boolean;
  Checked  : Integer;
  Code     : TWin32Code;
  Copied   : Boolean;
  Copies   : Integer;
  Expect   : Boolean;
  Foreign  : Integer;
  L        : TRsmLocal;
  Passing  : TParamPassing;
  Plainly  : Boolean;
  Proc     : TRsmProc;
  Reader   : TRsmReader;
  Wrong    : TStringList;

  function InMemory(const ALocal: TRsmLocal): Boolean;
  begin
    Result := (ALocal.Kind in [lkRegister, lkStackParam]) and (not ALocal.ByReference) and
      ((ALocal.Form and TRsmLocalForm.IN_MEMORY) <> 0);
  end;

  function InSlotOfCaller(const ALocal: TRsmLocal): Boolean;
  begin
    Result := (ALocal.BpOffset >= FirstSlot[AUse64Bit]) and ((ALocal.BpOffset and (SlotSize[AUse64Bit] - 1)) = 0);
  end;

begin
  Reader := TRsmReader.Create;
  Passing := TParamPassing.Create(Reader);
  Wrong := TStringList.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    if not AUse64Bit then
      Code.Load(ExePath(False));
    Checked := 0;
    Copies := 0;
    Foreign := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      if (not AUse64Bit) and
         ((Proc.SegmentOffset = 0) or Proc.ReferenceOnly or not Code.HasEbpFrame(Proc.SegmentOffset)) then Continue;
      Plainly := (Proc.SourceFileIdx >= 0) and
        Reader.Scanner.SourceFiles[Proc.SourceFileIdx].UnitName.StartsWith(OwnUnits, True) and
        (AUse64Bit or (Proc.CallingConvention <> ccRegister));
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
        if (Proc.Locals[I].Form and TRsmLocalForm.IN_REGISTER) <> 0 then
          Plainly := False;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
      begin
        L := Proc.Locals[I];
        if not InMemory(L) then Continue;
        if not (Plainly or InSlotOfCaller(L)) then Continue;
        if Passing.IsEmptyRecord(Proc, L) then Continue;
        AsAddress := Passing.PassedAsAddress(Proc, I, Copied);
        // The copy of an open array passed by value is not among the
        // locals: the place of the parameter holds the address of the
        // array before and of the copy after, and is a slot of the
        // caller (meths of _MakeExtInstance, Win64) or a local (AOpen
        // of EpStdOpen, Win64).
        if AsAddress and (not Copied) and ((L.Form and TRsmLocalForm.ASSIGNABLE) <> 0) then Continue;
        Expect := AsAddress and Copied;
        Inc(Checked);
        if not InSlotOfCaller(L) then
        begin
          Inc(Copies);
          if Passing.HasForeignConvention(Proc) then
            Inc(Foreign);
        end;
        if InSlotOfCaller(L) = Expect then
          Wrong.Add(Format('%s.%s: at %d, copied by the rule: %s', [Proc.Name, L.Name, L.BpOffset,
            BoolToStr(Expect, True)]));
      end;
    end;
    Assert.AreEqual('', Copy(Wrong.Text, 1, 4000).Trim,
      Format('%d of %d parameters, %d copies, %d under cdecl, stdcall and safecall',
        [Wrong.Count, Checked, Copies, Foreign]));
    Assert.IsTrue(Checked >= LeastChecked[AUse64Bit], Format('only %d parameters checked', [Checked]));
    Assert.IsTrue(Copies >= LeastCopies[AUse64Bit], Format('only %d copies', [Copies]));
    Assert.IsTrue(Foreign >= LeastForeign[AUse64Bit],
      Format('only %d copies under cdecl, stdcall and safecall', [Foreign]));
  finally
    Wrong.Free;
    Passing.Free;
    Reader.Free;
  end;
end;

procedure TEntryParamTests.TestCopiesOfTheWholeFile32;
begin
  DoTestCopiesOfTheWholeFile(False);
end;

/// <summary>
///   Live, the register convention: routines paused on their `begin`
///   with parameters passed by value behind the registers. The caller
///   pushed the address of each, the routine has not made its copy, and
///   the value is read behind the address in the slot -- with a pushed
///   parameter behind it, between two, with none to go by, and in a
///   method.
/// </summary>
procedure TEntryParamTests.DoTestRegisterConvention(AUse64Bit, AUseTd32: Boolean);
begin
  OpenSession(AUse64Bit, AUseTd32, ['RegBehindBegin', 'RegBetweenBegin', 'RegAloneBegin', 'TakeBegin']);
  try
    PauseAt('RegBehindBegin', RegBehind);
    Int('AOne', 0);
    Int('ATwo', 1);
    Int('AThree', 2);
    Value('AWide', True, Pattern(3, WideSize));
    Int('ALast', 4);
    Note('EpRegBehind');

    PauseAt('RegBetweenBegin', RegBetween);
    Int('AOne', 0);
    Int('ATwo', 1);
    Int('AThree', 2);
    Scalar('AFirst', IntBytes((Int64(4) shl 32) + EpInt(RegBetween, 3), 8));
    Value('AWide', True, Pattern(4, WideSize));
    Value('ASet', True, Pattern(5, SetSize));
    Scalar('ALast', DoubleBytes(EpInt(RegBetween, 6) + 0.5));
    Note('EpRegBetween');

    PauseAt('RegAloneBegin', RegAlone);
    Int('AOne', 0);
    Int('ATwo', 1);
    Int('AThree', 2);
    Value('AWide', True, Pattern(3, WideSize));
    Value('AVar', True, VariantOf(4));
    Value('AShort', True, ShortOf(5));
    Note('EpRegAlone');

    PauseAt('TakeBegin', Take);
    Int('AOne', 0);
    Int('ATwo', 1);
    Value('AArr', True, Pattern(2, ArrSize));
    Value('ASet', True, Pattern(3, SetSize));
    Note('TEpHost.Take');
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live, the register convention: a function whose result the caller
///   passes a pointer for, pushed below the parameter; a nested routine,
///   which gets the frame of the routine around it pushed above; and a
///   parameter above a pushed Extended, which takes three slots.
/// </summary>
procedure TEntryParamTests.DoTestRegisterConventionOthers(AUse64Bit, AUseTd32: Boolean);
begin
  OpenSession(AUse64Bit, AUseTd32, ['RegResultBegin', 'InnerBegin', 'RegWidthsBegin']);
  try
    PauseAt('RegResultBegin', RegResult);
    Int('AOne', 0);
    Int('ATwo', 1);
    Int('AThree', 2);
    Value('AWide', True, Pattern(3, WideSize));
    Note('EpRegResult');

    PauseAt('InnerBegin', Inner);
    Int('AOne', 0);
    Int('ATwo', 1);
    Int('AThree', 2);
    Value('AWide', True, Pattern(3, WideSize));
    Int('ALast', 4);
    Note('EpInner');

    PauseAt('RegWidthsBegin', RegWidths);
    Int('AOne', 0);
    Int('ATwo', 1);
    Int('AThree', 2);
    Value('AWide', True, Pattern(3, WideSize));
    // Extended is a Double in a 64-bit program.
    if AUse64Bit then
      Scalar('AExt', DoubleBytes(EpInt(RegWidths, 4)))
    else
      Value('AExt', False, Extended80Bytes(EpInt(RegWidths, 4)));
    Note('EpRegWidths');
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   The parameter list the four routines EpStd, EpCdecl, EpPascal and
///   EpSafecall share, on the `begin` of the routine AName and in its
///   body. AForeign: the convention is cdecl, stdcall or safecall. A
///   32-bit caller of those pushes the record and the Variant
///   themselves, and the place of each is that from the start; a 64-bit
///   one passes the array of eight bytes as it is. Every other
///   structured parameter arrives as its address and is a copy in the
///   body, changed by the routine.
/// </summary>
procedure TEntryParamTests.StackList(const AName: String; ARoutine: Integer; AForeign: Boolean);
var
  PushedWhole: Boolean;
begin
  PushedWhole := AForeign and not FUse64Bit;
  PauseAt(AName + 'Begin', ARoutine);
  Int('AFirst', 0);
  Arrives('AWide', not PushedWhole, Pattern(1, WideSize));
  Value('ASet', True, Pattern(2, SetSize));
  Arrives('AArr', not (AForeign and FUse64Bit), Pattern(3, ArrSize));
  Value('AShort', True, ShortOf(4));
  Arrives('AVar', not PushedWhole, VariantOf(5));
  Value('AObj', True, Pattern(6, ObjSize));
  Int('ALast', 7);
  Note('Ep' + AName + ' on its begin');

  PauseAt(AName, ARoutine);
  Int('AFirst', 0);
  Value('AWide', False, Pattern(1, WideSize, 1));
  Value('ASet', False, Pattern(2, SetSize, 1));
  Value('AArr', False, Pattern(3, ArrSize, 1));
  Value('AShort', False, ShortOf(4, True));
  Value('AVar', False, VariantOf(5, 1));
  Value('AObj', False, Pattern(6, ObjSize, 1));
  Int('ALast', 7);
  Note('Ep' + AName);
end;

/// <summary>
///   Live: two of the conventions that pass nothing in a register on
///   Win32. On Win64 the registers and slots are those of the one
///   convention of the platform, but what arrives in them still depends
///   on the convention declared.
/// </summary>
procedure TEntryParamTests.DoTestStackConventions(AUse64Bit, AUseTd32: Boolean; const AFirst, ASecond: String;
  AFirstRoutine, ASecondRoutine: Integer; AFirstIsForeign, ASecondIsForeign: Boolean);
begin
  OpenSession(AUse64Bit, AUseTd32, [AFirst + 'Begin', AFirst, ASecond + 'Begin', ASecond]);
  try
    StackList(AFirst, AFirstRoutine, AFirstIsForeign);
    StackList(ASecond, ASecondRoutine, ASecondIsForeign);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live: `const` parameters under stdcall and pascal. Each arrives as
///   its address -- but the array of eight bytes under stdcall on Win64
///   --; the short string of a declared length is the one the routine
///   copies.
/// </summary>
procedure TEntryParamTests.DoTestConstUnderStackConventions(AUse64Bit, AUseTd32: Boolean);

  procedure ConstList(const AName: String; ARoutine: Integer; AForeign: Boolean);
  begin
    PauseAt(AName + 'Begin', ARoutine);
    Value('ASet', True, Pattern(0, SetSize));
    Arrives('AArr', not (AForeign and AUse64Bit), Pattern(1, ArrSize));
    Value('AShort', True, ShortOf(2));
    Value('ALong', True, ShortOf(3));
    Value('AVar', True, VariantOf(4));
    Note('Ep' + AName + ' on its begin');

    PauseAt(AName, ARoutine);
    Value('ASet', True, Pattern(0, SetSize));
    Arrives('AArr', not (AForeign and AUse64Bit), Pattern(1, ArrSize));
    Value('AShort', False, ShortOf(2));
    Value('ALong', True, ShortOf(3));
    Value('AVar', True, VariantOf(4));
    Note('Ep' + AName);
  end;

begin
  OpenSession(AUse64Bit, AUseTd32, ['StdConstBegin', 'StdConst', 'PascalConstBegin', 'PascalConst']);
  try
    ConstList('StdConst', StdConst, True);
    ConstList('PascalConst', PascalConst, False);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live: a routine with one parameter, so that no other says where it
///   is -- a short string under stdcall, whose address is in the lowest
///   slot, and a Variant under cdecl, which is pushed whole on Win32.
/// </summary>
procedure TEntryParamTests.DoTestSingleParameter(AUse64Bit, AUseTd32: Boolean);
begin
  OpenSession(AUse64Bit, AUseTd32, ['StdShortBegin', 'StdShort', 'CdeclVarBegin', 'CdeclVar']);
  try
    PauseAt('StdShortBegin', StdShort);
    Value('AShort', True, ShortOf(0));
    Note('EpStdShort on its begin');
    PauseAt('StdShort', StdShort);
    Value('AShort', False, ShortOf(0, True));
    Note('EpStdShort');

    PauseAt('CdeclVarBegin', CdeclVar);
    Value('AVar', AUse64Bit, VariantOf(0));
    Note('EpCdeclVar on its begin');
    PauseAt('CdeclVar', CdeclVar);
    Value('AVar', False, VariantOf(0, 1));
    Note('EpCdeclVar');
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live, stdcall: an open array passed by value, whose record names
///   its slot; a short string above a pushed Extended; and an array
///   above a record and a Variant that are pushed whole -- 24 and 16
///   bytes on Win32.
/// </summary>
procedure TEntryParamTests.DoTestWidthsUnderStdcall(AUse64Bit, AUseTd32: Boolean);

  function Elements(AFirstDelta: Integer): TBytes;
  begin
    Result := IntBytes(EpInt(StdOpen, 1) + AFirstDelta, 4) + IntBytes(EpInt(StdOpen, 1) + 1, 4) +
      IntBytes(EpInt(StdOpen, 1) + 2, 4) + IntBytes(EpInt(StdOpen, 1) + 3, 4);
  end;

begin
  OpenSession(AUse64Bit, AUseTd32, ['StdOpenBegin', 'StdOpen', 'StdWidthsBegin', 'StdAfterWideBegin']);
  try
    PauseAt('StdOpenBegin', StdOpen);
    Int('AFirst', 0);
    Value('AOpen', True, Elements(0));
    Int('ALast', 2);
    Note('EpStdOpen on its begin');
    PauseAt('StdOpen', StdOpen);
    Int('AFirst', 0);
    Value('AOpen', True, Elements(1));
    Int('ALast', 2);
    Note('EpStdOpen');

    PauseAt('StdWidthsBegin', StdWidths);
    if AUse64Bit then
      // In an XMM register, which is not read.
      Nothing('AExt')
    else
      Value('AExt', False, Extended80Bytes(EpInt(StdWidths, 0)));
    Value('AShort', True, ShortOf(1));
    Note('EpStdWidths');

    PauseAt('StdAfterWideBegin', StdAfterWide);
    Value('AWide', AUse64Bit, Pattern(0, WideSize));
    Value('AVar', AUse64Bit, VariantOf(1));
    Arrives('AArr', not AUse64Bit, Pattern(2, ArrSize));
    Note('EpStdAfterWide');
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live: structured values of eight bytes -- the width of a 64-bit
///   register -- and arrays of four, five and sixteen bytes, by value
///   and `const`, under stdcall, the register convention or pascal,
///   which passes as the register convention does (AConvention).
///   On the `begin` each is where the caller passed it, in the body the
///   ones passed by value are the copies the routine changed. The result
///   of the routine, a sum over all of them, says that these are the
///   values it computed with.
///   <para>The object of eight bytes under the register convention and
///   pascal on Win64 is the exception the compiler makes: the caller passes its
///   address, the routine takes that for the object (KeepAddressOf), and
///   the sum has the bytes of the address in it.</para>
/// </summary>
procedure TEntryParamTests.DoTestEights(AUse64Bit, AUseTd32: Boolean; AConvention: TRsmCallingConvention);
type
  TKind = (kRecord, kSet, kObject, kArray);
const
  Names: array[0..6] of String = ('ARec8', 'ASet8', 'AObj8', 'AArr8', 'AArr4', 'AArr5', 'AArr16');
  Kinds: array[0..6] of TKind = (kRecord, kSet, kObject, kArray, kArray, kArray, kArray);
  Sizes: array[0..6] of Integer = (8, 8, 8, 8, 4, 5, 16);
  ObjectAt = 2;
var
  First  : Integer;
  Foreign: Boolean;
  Prefix : String;

  // Whether the caller passes the address of the parameter AParam and
  // the routine reads the parameter behind it.
  function AsAddress(AParam: Integer; AConst: Boolean): Boolean;
  begin
    if Sizes[AParam] <= 4 then
      Exit(False);
    if Sizes[AParam] <> 8 then
      Exit(True);
    if not AUse64Bit then
      // A 32-bit caller of stdcall pushes a record passed by value.
      Exit(not (Foreign and (Kinds[AParam] = kRecord) and not AConst));
    case Kinds[AParam] of
      kSet   : Result := True;
      kObject: Result := False;
    else
      Result := not Foreign;
    end;
  end;

  // The bytes the routine has of the parameter AParam in its body.
  function Seen(AParam: Integer; AConst: Boolean): TBytes;
  begin
    if (AParam = ObjectAt) and AUse64Bit and not Foreign then
      Result := Copy(FKept)
    else
      Result := Pattern(AParam, Sizes[AParam]);
    if not AConst then
      Result[0] := Byte(Result[0] + 1);
  end;

  procedure List(const AName: String; ARoutine: Integer; AConst: Boolean);
  var
    Sum: Int64;
  begin
    PauseAt(AName + 'Begin', ARoutine);
    for var I: Integer := 0 to High(Names) do
      if (I = ObjectAt) and AUse64Bit and not Foreign then
        KeepAddressOf(Names[I], Pattern(I, Sizes[I]))
      else
        Arrives(Names[I], AsAddress(I, AConst), Pattern(I, Sizes[I]));
    Note('Ep' + AName + ' on its begin');

    PauseAt(AName, ARoutine);
    for var I: Integer := 0 to High(Names) do
      if AConst then
        Arrives(Names[I], AsAddress(I, True), Seen(I, True))
      else
        Value(Names[I], False, Seen(I, False));
    // ARec8.ErA + Ord(1 in ASet8) + AObj8.E8A and the first element of
    // each array.
    Sum := Int64(Int32At(Seen(0, AConst))) + ((Seen(1, AConst)[0] shr 1) and 1) +
      Int32At(Seen(ObjectAt, AConst));
    for var I: Integer := 3 to High(Names) do
      Inc(Sum, Seen(I, AConst)[0]);
    Scalar('Result', IntBytes(Sum, 4));
    Note('Ep' + AName);
  end;

begin
  Foreign := AConvention = ccStdCall;
  case AConvention of
    ccStdCall:
    begin
      Prefix := 'Std';
      First := StdEights;
    end;
    ccPascal:
    begin
      Prefix := 'Pascal';
      First := PascalEights;
    end;
  else
    Prefix := 'Reg';
    First := RegEights;
  end;
  OpenSession(AUse64Bit, AUseTd32, [Prefix + 'EightsBegin', Prefix + 'Eights', Prefix + 'EightsConstBegin',
    Prefix + 'EightsConst']);
  try
    List(Prefix + 'Eights', First, False);
    List(Prefix + 'EightsConst', First + 1, True);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live: records of one, two and four bytes and a method pointer, by
///   value and `const`, under stdcall, with an Integer behind them. The
///   records are passed as they are on both platforms. The method
///   pointer is pushed whole by a 32-bit caller, where it takes two
///   slots, and passed as its address by a 64-bit one. In the body the
///   ones passed by value are what the routine changed, and its result,
///   a sum over all parameters, says that it computed with these values.
/// </summary>
procedure TEntryParamTests.DoTestSmallUnderStdcall(AUse64Bit, AUseTd32: Boolean);
const
  Names: array[0..3] of String = ('ARec1', 'ARec2', 'ARec4', 'AEvent');
  EventAt = 3;
  LastAt  = 4;
var
  Sizes: array[0..3] of Integer;

  procedure List(const AName: String; ARoutine: Integer; AConst: Boolean);
  var
    Delta: Integer;
    Sum  : Int64;
    Two  : TBytes;
  begin
    PauseAt(AName + 'Begin', ARoutine);
    for var I: Integer := 0 to High(Names) do
      Arrives(Names[I], (I = EventAt) and AUse64Bit, Pattern(I, Sizes[I]));
    Int('ALast', LastAt);
    Note('Ep' + AName + ' on its begin');

    PauseAt(AName, ARoutine);
    Delta := Ord(not AConst);
    for var I: Integer := 0 to High(Names) do
      if AConst then
        Arrives(Names[I], (I = EventAt) and AUse64Bit, Pattern(I, Sizes[I]))
      else
        Value(Names[I], False, Pattern(I, Sizes[I], 1));
    Int('ALast', LastAt);
    // ARec1.R1A + ARec2.R2A + ARec4.R4A, the first byte of the method
    // pointer and ALast.
    Two := Pattern(1, 2, Delta);
    Sum := Int64(Pattern(0, 1, Delta)[0]) + Two[0] + 256 * Two[1] + Int32At(Pattern(2, 4, Delta)) +
      Pattern(EventAt, 1, Delta)[0] + EpInt(ARoutine, LastAt);
    Scalar('Result', IntBytes(Sum, 4));
    Note('Ep' + AName);
  end;

begin
  Sizes[0] := 1;
  Sizes[1] := 2;
  Sizes[2] := 4;
  if AUse64Bit then Sizes[EventAt] := 16 else Sizes[EventAt] := 8;
  OpenSession(AUse64Bit, AUseTd32, ['StdSmallBegin', 'StdSmall', 'StdSmallConstBegin', 'StdSmallConst']);
  try
    List('StdSmall', StdSmall, False);
    List('StdSmallConst', StdSmallConst, True);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live: functions that return a record, with a short string passed by
///   value as the first parameter. The caller passes a pointer for the
///   result, for which the record stands behind those of the parameters:
///   it is the first argument under cdecl and stdcall, the last pushed
///   -- at the lowest address -- under pascal, and the last argument
///   under safecall. On Win64 it takes the first position under every
///   convention but safecall, and the declared parameters follow it.
/// </summary>
procedure TEntryParamTests.DoTestResultPointer(AUse64Bit, AUseTd32: Boolean);

  procedure Check(const AName: String; ARoutine: Integer);
  begin
    PauseAt(AName + 'Begin', ARoutine);
    Value('AShort', True, ShortOf(0));
    Int('ALast', 1);
    Note('Ep' + AName);
  end;

begin
  OpenSession(AUse64Bit, AUseTd32, ['StdResultBegin', 'CdeclResultBegin', 'PascalResultBegin',
    'SafecallResultBegin']);
  try
    Check('StdResult', StdResult);
    Check('CdeclResult', CdeclResult);
    Check('PascalResult', PascalResult);
    Check('SafecallResult', SafecallResult);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live, the register convention: a parameter the routine copies as the
///   first one, behind an argument the declaration does not have -- the
///   pointer for the result of a function, that pointer behind the Self
///   of a method, and the frame of the routine around a nested one. On
///   Win64 each of them takes a position in front of the parameter,
///   which no record of the parameter itself says.
/// </summary>
procedure TEntryParamTests.DoTestFirstBehindHiddenArguments(AUse64Bit, AUseTd32: Boolean);

  procedure Check(const AMarker, AName: String; ARoutine: Integer);
  begin
    PauseAt(AMarker, ARoutine);
    Value('AShort', True, ShortOf(0));
    Int('ALast', 1);
    Note(AName);
  end;

begin
  OpenSession(AUse64Bit, AUseTd32, ['RegFirstResultBegin', 'MakeBegin', 'InnerFirstBegin']);
  try
    Check('RegFirstResultBegin', 'EpRegFirstResult', RegFirstResult);
    Check('MakeBegin', 'TEpHost.Make', Make);
    Check('InnerFirstBegin', 'EpInnerFirst', InnerFirst);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live: objects of three, five and eight bytes passed by value, under
///   stdcall and the register convention. The one of three bytes fits a
///   32-bit register or slot, the one of eight a 64-bit one; the others
///   arrive as their address. The result of the routine is the sum of
///   the first field of each. (For the one of eight bytes under the
///   register convention on Win64 see DoTestEights.)
/// </summary>
procedure TEntryParamTests.DoTestObjects(AUse64Bit, AUseTd32: Boolean);

  procedure List(const AName: String; ARoutine: Integer; AForeign: Boolean);
  var
    Eight: TBytes;
    Sum  : Int64;
  begin
    PauseAt(AName + 'Begin', ARoutine);
    Arrives('AObj3', AUse64Bit, Pattern(0, 3));
    Arrives('AObj5', True, Pattern(1, 5));
    if AUse64Bit and not AForeign then
      KeepAddressOf('AObj8', Pattern(2, 8))
    else
      Arrives('AObj8', not AUse64Bit, Pattern(2, 8));
    Note('Ep' + AName + ' on its begin');

    PauseAt(AName, ARoutine);
    if AUse64Bit and not AForeign then
      Eight := Copy(FKept)
    else
      Eight := Pattern(2, 8);
    Eight[0] := Byte(Eight[0] + 1);
    Value('AObj3', False, Pattern(0, 3, 1));
    Value('AObj5', False, Pattern(1, 5, 1));
    Value('AObj8', False, Eight);
    Sum := Int64(Pattern(0, 3, 1)[0]) + Pattern(1, 5, 1)[0] + Int32At(Eight);
    Scalar('Result', IntBytes(Sum, 4));
    Note('Ep' + AName);
  end;

begin
  OpenSession(AUse64Bit, AUseTd32, ['StdObjectsBegin', 'StdObjects', 'RegObjectsBegin', 'RegObjects']);
  try
    List('StdObjects', StdObjects, True);
    List('RegObjects', RegObjects, False);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

procedure TEntryParamTests.TestEightsUnderStdcall32;
begin
  DoTestEights(False, True, ccStdCall);
end;

procedure TEntryParamTests.TestEightsUnderStdcallRsmOnly32;
begin
  DoTestEights(False, False, ccStdCall);
end;

procedure TEntryParamTests.TestEightsUnderRegister32;
begin
  DoTestEights(False, True, ccRegister);
end;

procedure TEntryParamTests.TestEightsUnderRegisterRsmOnly32;
begin
  DoTestEights(False, False, ccRegister);
end;

procedure TEntryParamTests.TestEightsUnderPascal32;
begin
  DoTestEights(False, True, ccPascal);
end;

procedure TEntryParamTests.TestEightsUnderPascalRsmOnly32;
begin
  DoTestEights(False, False, ccPascal);
end;

procedure TEntryParamTests.TestSmallUnderStdcall32;
begin
  DoTestSmallUnderStdcall(False, True);
end;

procedure TEntryParamTests.TestSmallUnderStdcallRsmOnly32;
begin
  DoTestSmallUnderStdcall(False, False);
end;

procedure TEntryParamTests.TestResultPointer32;
begin
  DoTestResultPointer(False, True);
end;

procedure TEntryParamTests.TestResultPointerRsmOnly32;
begin
  DoTestResultPointer(False, False);
end;

/// <summary>
///   Live: routines compiled with optimisation, paused on their `begin`.
///   Such a routine keeps a parameter in a register of its choice or in
///   a slot of its own, and the record names that place; where the
///   parameter arrives follows from the routine alone -- the frame of
///   the routine around a nested one comes first, Self first, the
///   pointer for a result in front of the declared parameters, which
///   follow in the order of their records. Here: a function that
///   returns a string, a method like it, and a nested routine and a
///   nested function.
/// </summary>
procedure TEntryParamTests.DoTestOptimised(AUse64Bit, AUseTd32: Boolean);

  procedure Check(const AMarker, AName: String; ARoutine: Integer);
  begin
    PauseAt(AMarker, ARoutine);
    Int('AFirst', 0);
    Int('ASecond', 1);
    Note(AName);
  end;

begin
  OpenSession(AUse64Bit, AUseTd32, ['OptTextBegin', 'OptNameBegin', 'OptInnerBegin', 'OptInnerTextBegin']);
  try
    Check('OptTextBegin', 'EpOptText', OptText);
    Check('OptNameBegin', 'TEpHost.OptName', OptName);
    Check('OptInnerBegin', 'EpOptInner', OptInner);
    Check('OptInnerTextBegin', 'EpOptInnerText', OptInnerText);
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live, as DoTestOptimised: a static class function that returns a
///   record -- no Self, the pointer for the result is the first argument
///   --, and a function with a record passed by value in front, of which
///   the address arrives and the routine makes a copy.
/// </summary>
procedure TEntryParamTests.DoTestOptimisedOthers(AUse64Bit, AUseTd32: Boolean);
begin
  OpenSession(AUse64Bit, AUseTd32, ['OptMakeBegin', 'OptCopyBegin']);
  try
    PauseAt('OptMakeBegin', OptMake);
    Int('AFirst', 0);
    Int('ASecond', 1);
    Note('TEpHost.OptMake');
    PauseAt('OptCopyBegin', OptCopy);
    Arrives('AWide', True, Pattern(0, WideSize));
    Int('AFirst', 1);
    Int('ASecond', 2);
    Note('EpOptCopy');
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live, on the begin of routines with a parameter of a record without
///   fields: nothing is passed for it, so that the parameters behind it
///   arrive one place earlier than their order says. Two of the routines
///   are compiled with optimisation, where no record names a home slot
///   that would say so -- one has the empty record by value in front,
///   one as const between two parameters and returns a string --, one has
///   it as const in front and one by value under stdcall.
/// </summary>
procedure TEntryParamTests.DoTestEmptyRecords(AUse64Bit, AUseTd32: Boolean);
begin
  OpenSession(AUse64Bit, AUseTd32, ['OptEmptyBegin', 'OptEmptyTextBegin', 'EmptyConstBegin', 'EmptyStdBegin']);
  try
    PauseAt('OptEmptyBegin', OptEmpty);
    Int('AFirst', 1);
    Int('ASecond', 2);
    Note('EpOptEmpty');
    PauseAt('OptEmptyTextBegin', OptEmptyText);
    Int('AFirst', 0);
    Int('ASecond', 2);
    Note('EpOptEmptyText');
    PauseAt('EmptyConstBegin', EmptyConst);
    Int('AFirst', 1);
    Int('ASecond', 2);
    Note('EpEmptyConst');
    PauseAt('EmptyStdBegin', EmptyStd);
    Int('AFirst', 1);
    Int('ASecond', 2);
    Note('EpEmptyStd');
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

/// <summary>
///   Live, as DoTestEmptyRecords:
///   <list type="bullet">
///     <item>two functions that return a string, with a record without
///     fields by value in front: one compiled with optimisation under
///     safecall, where the pointer for the result is the last argument,
///     and one without, whose records name the home slots of the
///     parameters behind the pointer;</item>
///     <item>a routine compiled with optimisation that has the record as
///     var: its address is passed, so it takes a position like any
///     other;</item>
///     <item>a routine with such a record in front of four integers,
///     whose records name their places, and one behind them, in front
///     of a record the routine copies: on Win64 that one is the fifth
///     argument, in the slot behind the four registers.</item>
///   </list>
/// </summary>
procedure TEntryParamTests.DoTestEmptyRecordsOthers(AUse64Bit, AUseTd32: Boolean);
begin
  OpenSession(AUse64Bit, AUseTd32, ['OptEmptySafeBegin', 'EmptyTextBegin', 'OptEmptyVarBegin', 'EmptyFarBegin']);
  try
    PauseAt('OptEmptySafeBegin', OptEmptySafe);
    Int('AFirst', 1);
    Int('ASecond', 2);
    Note('EpOptEmptySafe');
    PauseAt('EmptyTextBegin', EmptyText);
    Int('AFirst', 1);
    Int('ASecond', 2);
    Note('EpEmptyText');
    PauseAt('OptEmptyVarBegin', OptEmptyVar);
    Int('AFirst', 1);
    Int('ASecond', 2);
    Note('EpOptEmptyVar');
    PauseAt('EmptyFarBegin', EmptyFar);
    Int('AOne', 1);
    Int('AFour', 4);
    Arrives('AWide', True, Pattern(6, WideSize));
    Note('EpEmptyFar');
  finally
    FreeAndNil(FDebugger);
  end;
  ExpectNoMismatch('EntryParamsProbe');
end;

procedure TEntryParamTests.TestEmptyRecordsOthers32;
begin
  DoTestEmptyRecordsOthers(False, True);
end;

procedure TEntryParamTests.TestEmptyRecordsOthersRsmOnly32;
begin
  DoTestEmptyRecordsOthers(False, False);
end;

procedure TEntryParamTests.TestEmptyRecords32;
begin
  DoTestEmptyRecords(False, True);
end;

procedure TEntryParamTests.TestEmptyRecordsRsmOnly32;
begin
  DoTestEmptyRecords(False, False);
end;

procedure TEntryParamTests.TestOptimised32;
begin
  DoTestOptimised(False, True);
end;

procedure TEntryParamTests.TestOptimisedRsmOnly32;
begin
  DoTestOptimised(False, False);
end;

procedure TEntryParamTests.TestOptimisedOthers32;
begin
  DoTestOptimisedOthers(False, True);
end;

procedure TEntryParamTests.TestOptimisedOthersRsmOnly32;
begin
  DoTestOptimisedOthers(False, False);
end;

procedure TEntryParamTests.TestFirstBehindHiddenArguments32;
begin
  DoTestFirstBehindHiddenArguments(False, True);
end;

procedure TEntryParamTests.TestFirstBehindHiddenArgumentsRsmOnly32;
begin
  DoTestFirstBehindHiddenArguments(False, False);
end;

procedure TEntryParamTests.TestObjects32;
begin
  DoTestObjects(False, True);
end;

procedure TEntryParamTests.TestObjectsRsmOnly32;
begin
  DoTestObjects(False, False);
end;

procedure TEntryParamTests.TestRegisterConvention32;
begin
  DoTestRegisterConvention(False, True);
end;

procedure TEntryParamTests.TestRegisterConventionRsmOnly32;
begin
  DoTestRegisterConvention(False, False);
end;

procedure TEntryParamTests.TestRegisterConventionOthers32;
begin
  DoTestRegisterConventionOthers(False, True);
end;

procedure TEntryParamTests.TestRegisterConventionOthersRsmOnly32;
begin
  DoTestRegisterConventionOthers(False, False);
end;

procedure TEntryParamTests.TestStdcallAndCdecl32;
begin
  DoTestStackConventions(False, True, 'Std', 'Cdecl', Std, Cdecl, True, True);
end;

procedure TEntryParamTests.TestStdcallAndCdeclRsmOnly32;
begin
  DoTestStackConventions(False, False, 'Std', 'Cdecl', Std, Cdecl, True, True);
end;

procedure TEntryParamTests.TestPascalAndSafecall32;
begin
  DoTestStackConventions(False, True, 'Pascal', 'Safecall', Pascal, Safecall, False, True);
end;

procedure TEntryParamTests.TestPascalAndSafecallRsmOnly32;
begin
  DoTestStackConventions(False, False, 'Pascal', 'Safecall', Pascal, Safecall, False, True);
end;

procedure TEntryParamTests.TestConstUnderStackConventions32;
begin
  DoTestConstUnderStackConventions(False, True);
end;

procedure TEntryParamTests.TestConstUnderStackConventionsRsmOnly32;
begin
  DoTestConstUnderStackConventions(False, False);
end;

procedure TEntryParamTests.TestSingleParameter32;
begin
  DoTestSingleParameter(False, True);
end;

procedure TEntryParamTests.TestSingleParameterRsmOnly32;
begin
  DoTestSingleParameter(False, False);
end;

procedure TEntryParamTests.TestWidthsUnderStdcall32;
begin
  DoTestWidthsUnderStdcall(False, True);
end;

procedure TEntryParamTests.TestWidthsUnderStdcallRsmOnly32;
begin
  DoTestWidthsUnderStdcall(False, False);
end;

{$IFDEF CPUX64}
procedure TEntryParamTests.TestCallingConventions64;
begin
  DoTestCallingConventions(True);
end;

/// <summary>
///   Static, over every routine of the Win64 symbol file: a parameter
///   behind the four registers whose record does not name the slot the
///   caller passed it in -- it names the copy the routine makes -- has
///   the slot of its position, 16 + 8 * position (TryGetEntrySlot). The
///   record of the parameter behind it, where that one names a slot of
///   the caller, names the slot above.
/// </summary>
procedure TEntryParamTests.TestSlotsBehindTheRegistersOfTheWholeFile64;
const
  SlotSize = 8;
  // Fewer than the file has.
  LeastChecked = 5;
var
  Checked: Integer;
  Off    : Integer;
  Passing: TParamPassing;
  Proc   : TRsmProc;
  Reader : TRsmReader;
  Wrong  : TStringList;
begin
  Reader := TRsmReader.Create;
  Passing := TParamPassing.Create(Reader);
  Wrong := TStringList.Create;
  try
    Reader.LoadFromFile(ExePath(True));
    Checked := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      for var I: Integer := 1 to Proc.Locals.Count - 1 do
        if (Proc.Locals[I].Kind = lkStackParam) and (Proc.Locals[I - 1].Kind = lkRegister) and
           Passing.TryGetEntrySlot(Proc, I - 1, True, Off) then
        begin
          Inc(Checked);
          if Proc.Locals[I].BpOffset <> Off + SlotSize then
            Wrong.Add(Format('%s.%s: slot +%d worked out, but %s behind it is at +%d',
              [Proc.Name, Proc.Locals[I - 1].Name, Off, Proc.Locals[I].Name, Proc.Locals[I].BpOffset]));
        end;
    end;
    Assert.AreEqual('', Copy(Wrong.Text, 1, 4000).Trim, 'slots behind the registers');
    Assert.IsTrue(Checked >= LeastChecked, Format('only %d parameters checked', [Checked]));
  finally
    Wrong.Free;
    Passing.Free;
    Reader.Free;
  end;
end;

/// <summary>
///   Static, over every routine of the Win64 symbol file: the positions
///   the parameters of a routine have in the argument list
///   (TParamPassing.Win64EntryPosition). The declared parameters have
///   ascending positions in the order of their records, and the pointer
///   for the result of a function, whose record stands behind them, has
///   a position none of them has. A record that names a home slot says
///   the position by itself.
///   <para>Left out is a record without a place, which is that of a
///   record without fields -- it takes no position -- and of a parameter
///   the routine never reads.</para>
/// </summary>
procedure TEntryParamTests.TestParameterPositionsOfTheWholeFile64;
const
  FirstHomeSlot = 16;
  SlotSize      = 8;
  HasPlace      = TRsmLocalForm.IN_REGISTER or TRsmLocalForm.IN_MEMORY;
  // Fewer than the file has: parameters checked, and copies directly
  // behind the pointer for a result.
  LeastChecked      = 15000;
  LeastBehindResult = 80;
var
  BehindResult: Integer;
  Checked     : Integer;
  L           : TRsmLocal;
  Passing     : TParamPassing;
  Pos         : Integer;
  Prev        : Integer;
  Proc        : TRsmProc;
  Reader      : TRsmReader;
  ResultPos   : Integer;
  Wrong       : TStringList;

  function PositionOf(AIndex: Integer): Integer;
  begin
    if Proc.Locals[AIndex].Kind = lkStackParam then
      Result := (Proc.Locals[AIndex].BpOffset - FirstHomeSlot) div SlotSize
    else
      Result := Passing.Win64EntryPosition(Proc, AIndex);
  end;

begin
  Reader := TRsmReader.Create;
  Passing := TParamPassing.Create(Reader);
  Wrong := TStringList.Create;
  try
    Reader.LoadFromFile(ExePath(True));
    Checked := 0;
    BehindResult := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      ResultPos := -1;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
        if (Proc.Locals[I].Kind in [lkRegister, lkStackParam]) and
           (Reader.Scanner.ByteAt(NativeInt(Proc.Locals[I].StreamOffset)) = TRsmTag.RESULT_TAG) then
          ResultPos := PositionOf(I);
      Prev := -1;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
      begin
        L := Proc.Locals[I];
        if not (L.Kind in [lkRegister, lkStackParam]) or ((L.Form and HasPlace) = 0) then Continue;
        if Reader.Scanner.ByteAt(NativeInt(L.StreamOffset)) = TRsmTag.RESULT_TAG then Continue;
        Pos := PositionOf(I);
        Inc(Checked);
        if (L.Kind = lkRegister) and ((L.Form and TRsmLocalForm.IN_MEMORY) <> 0) and
           (L.BpOffset >= FirstHomeSlot) and (Pos <> (L.BpOffset - FirstHomeSlot) div SlotSize) then
          Wrong.Add(Format('%s.%s: position %d, and its record names the home slot at +%d',
            [Proc.Name, L.Name, Pos, L.BpOffset]));
        if (Pos <= Prev) or (Pos = ResultPos) then
          Wrong.Add(Format('%s.%s: position %d behind %d, result at %d', [Proc.Name, L.Name, Pos, Prev, ResultPos]));
        // A copy directly behind the pointer for the result.
        if (ResultPos >= 0) and (Pos = ResultPos + 1) and (L.Kind = lkRegister) and (L.BpOffset < 0) then
          Inc(BehindResult);
        Prev := Pos;
      end;
    end;
    Assert.AreEqual('', Copy(Wrong.Text, 1, 4000).Trim, 'positions of the parameters');
    Assert.IsTrue(Checked >= LeastChecked, Format('only %d parameters checked', [Checked]));
    Assert.IsTrue(BehindResult >= LeastBehindResult,
      Format('only %d copies behind the pointer for a result', [BehindResult]));
  finally
    Wrong.Free;
    Passing.Free;
    Reader.Free;
  end;
end;

/// <summary>
///   Static, over every routine of the Win64 symbol file: the argument
///   list of a routine as its records say it, laid out here from the
///   rule alone -- the frame of the routine around a nested one, Self,
///   the pointer for a result (under safecall the last argument), then
///   the declared parameters in the order of their records, of which a
///   record without fields passed by value takes no position -- against
///   <list type="bullet">
///     <item>the home slot a record names, which says the position
///     without the rule: the evidence that the rule is the compiler's,
///     and</item>
///     <item>the position the reader and TParamPassing give the
///     parameter (Win64EntryPosition), for every parameter in a
///     register.</item>
///   </list>
///   <para>A method without a body has no record of the pointer for its
///   result; whether there is one follows from the type of the result
///   (TParamPassing.ReturnsThroughPointer). The home slots such methods
///   name behind it are the evidence for that
///   (TRttiInvokableType.Invoke, and the abstract methods of
///   DebugTarget.ReturnTypes).</para>
/// </summary>
procedure TEntryParamTests.TestLayoutOfTheWholeFile64;
const
  // Bit of the first byte of the payload header: a nested routine.
  NestedRoutine = $01;
  SelfName      = 'Self';
  // Fewer than the file has: parameters laid out, records among them
  // that name a home slot, nested routines, pointers for a result in
  // front of the declared parameters, and records without fields.
  LeastChecked = 25000;
  LeastAnchors = 5000;
  LeastNested  = 150;
  LeastResults = 800;
  LeastEmpties = 5;
  // Fewer than the file has: methods without a body whose result goes
  // through a pointer, and the home slots their records name behind it.
  LeastUnrecorded    = 8;
  LeastBehindPointer = 4;
var
  Anchors      : Integer;
  BehindPtr    : Integer;
  Checked      : Integer;
  Empties      : Integer;
  First        : Integer;
  Header       : NativeInt;
  L            : TRsmLocal;
  Nested       : Integer;
  Next         : Integer;
  Params       : TArray<Integer>;
  Passing      : TParamPassing;
  Proc         : TRsmProc;
  Reader       : TRsmReader;
  ResultIdx    : Integer;
  Results      : Integer;
  Unrecorded   : Integer;
  WithoutRecord: Boolean;
  Wrong        : TStringList;

  procedure Check(AIndex: Integer);
  var
    Home: Integer;
    Read: Integer;
  begin
    Home := Reader.Scanner.Win64HomeSlotPosition(Proc.Locals[AIndex]);
    if Home >= 0 then
    begin
      Inc(Anchors);
      if WithoutRecord then
        Inc(BehindPtr);
      if Home <> Next then
        Wrong.Add(Format('%s.%s: laid out at %d, and its record names the home slot of %d',
          [Proc.Name, Proc.Locals[AIndex].Name, Next, Home]));
    end;
    if Proc.Locals[AIndex].Kind = lkRegister then
    begin
      Read := Passing.Win64EntryPosition(Proc, AIndex);
      if Read <> Next then
        Wrong.Add(Format('%s.%s: laid out at %d, read at %d', [Proc.Name, Proc.Locals[AIndex].Name, Next, Read]));
    end;
    Inc(Checked);
    Inc(Next);
  end;

begin
  Reader := TRsmReader.Create;
  Passing := TParamPassing.Create(Reader);
  Wrong := TStringList.Create;
  try
    Reader.LoadFromFile(ExePath(True));
    Anchors := 0;
    BehindPtr := 0;
    Checked := 0;
    Unrecorded := 0;
    Empties := 0;
    Nested := 0;
    Results := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      Params := nil;
      ResultIdx := -1;
      for var I: Integer := 0 to Proc.Locals.Count - 1 do
        if Proc.Locals[I].Kind in [lkRegister, lkStackParam] then
          if Reader.Scanner.ByteAt(NativeInt(Proc.Locals[I].StreamOffset)) = TRsmTag.RESULT_TAG then
            ResultIdx := I
          else
            Params := Params + [I];
      if (Params = nil) and (ResultIdx < 0) then Continue;
      Header := NativeInt(Proc.StreamOffset);
      Header := Header + 2 + Reader.Scanner.ByteAt(Header + 1);
      WithoutRecord := False;
      Next := 0;
      if (Reader.Scanner.ByteAt(Header) and NestedRoutine) <> 0 then
      begin
        Next := 1;
        Inc(Nested);
      end;
      First := 0;
      if (Params <> nil) and (Proc.Locals[Params[0]].Name = SelfName) then
      begin
        Check(Params[0]);
        First := 1;
      end;
      if (ResultIdx >= 0) and (Proc.CallingConvention <> ccSafeCall) then
      begin
        Check(ResultIdx);
        Inc(Results);
      end
      else if (ResultIdx < 0) and Passing.HasNoBody(Proc) and (Proc.CallingConvention <> ccSafeCall) and
              Passing.ReturnsThroughPointer(Proc) then
      begin
        // The pointer has no record; its position is taken all the same.
        WithoutRecord := True;
        Inc(Next);
        Inc(Unrecorded);
      end;
      for var I: Integer := First to High(Params) do
      begin
        L := Proc.Locals[Params[I]];
        if (not L.ByReference) and Passing.IsEmptyRecord(Proc, L) then
          Inc(Empties)
        else
          Check(Params[I]);
      end;
      if (ResultIdx >= 0) and (Proc.CallingConvention = ccSafeCall) then
        Check(ResultIdx);
    end;
    Assert.AreEqual('', Copy(Wrong.Text, 1, 4000).Trim, 'the argument lists');
    Assert.IsTrue(Checked >= LeastChecked, Format('only %d parameters laid out', [Checked]));
    Assert.IsTrue(Anchors >= LeastAnchors, Format('only %d records that name a home slot', [Anchors]));
    Assert.IsTrue(Nested >= LeastNested, Format('only %d nested routines', [Nested]));
    Assert.IsTrue(Results >= LeastResults, Format('only %d pointers for a result', [Results]));
    Assert.IsTrue(Empties >= LeastEmpties, Format('only %d records without fields', [Empties]));
    Assert.IsTrue(Unrecorded >= LeastUnrecorded, Format('only %d pointers without a record', [Unrecorded]));
    Assert.IsTrue(BehindPtr >= LeastBehindPointer,
      Format('only %d home slots behind a pointer without a record', [BehindPtr]));
  finally
    Wrong.Free;
    Passing.Free;
    Reader.Free;
  end;
end;

/// <summary>
///   Static, the Win64 symbol file: the positions of the parameters of
///   fixture routines as their declarations say them -- the frame of
///   the routine around in front of a nested one, Self, the pointer for
///   a result in front of the declared parameters and under safecall
///   behind them, and no position for a record without fields unless it
///   is passed as var. All but the last two are compiled with
///   optimisation, so that their records name no home slot.
/// </summary>
procedure TEntryParamTests.TestPositionsByDeclaration64;
var
  Passing: TParamPassing;
  Reader : TRsmReader;

  procedure Expect(const ARoutine: String; const ANames: array of String; const APositions: array of Integer);
  var
    Found: Integer;
    Proc : TRsmProc;
  begin
    Found := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
      if Reader.Procs[P].Name = ARoutine then
      begin
        Proc := Reader.Procs[P];
        for var N: Integer := 0 to High(ANames) do
          for var I: Integer := 0 to Proc.Locals.Count - 1 do
            if (Proc.Locals[I].Kind = lkRegister) and (Proc.Locals[I].Name = ANames[N]) then
            begin
              Assert.AreEqual(APositions[N], Passing.Win64EntryPosition(Proc, I), ARoutine + '.' + ANames[N]);
              Inc(Found);
            end;
      end;
    Assert.AreEqual(Integer(Length(ANames)), Found, 'parameters found of ' + ARoutine);
  end;

begin
  Reader := TRsmReader.Create;
  Passing := TParamPassing.Create(Reader);
  try
    Reader.LoadFromFile(ExePath(True));
    Expect('EpOptText', ['Result', 'AFirst', 'ASecond'], [0, 1, 2]);
    Expect('TEpHost.OptName', ['Self', 'Result', 'AFirst', 'ASecond'], [0, 1, 2, 3]);
    Expect('EpOptInner', ['AFirst', 'ASecond'], [1, 2]);
    Expect('EpOptInnerText', ['Result', 'AFirst', 'ASecond'], [1, 2, 3]);
    Expect('TEpHost.OptMake', ['Result', 'AFirst', 'ASecond'], [0, 1, 2]);
    Expect('EpOptCopy', ['Result', 'AWide', 'AFirst', 'ASecond'], [0, 1, 2, 3]);
    Expect('EpOptEmpty', ['AFirst', 'ASecond'], [0, 1]);
    Expect('EpOptEmptyText', ['Result', 'AFirst', 'ASecond'], [0, 1, 2]);
    Expect('EpOptEmptySafe', ['AFirst', 'ASecond', 'Result'], [0, 1, 2]);
    Expect('EpOptEmptyVar', ['AEmpty', 'AFirst', 'ASecond'], [0, 1, 2]);
    // Not optimised: the records of the declared parameters name their
    // home slots.
    Expect('EpEmptyText', ['Result', 'AFirst', 'ASecond'], [0, 1, 2]);
    Expect('EpEmptyFar', ['AOne', 'AFour', 'AWide'], [0, 3, 4]);
  finally
    Passing.Free;
    Reader.Free;
  end;
end;

procedure TEntryParamTests.TestCopiesOfTheWholeFile64;
begin
  DoTestCopiesOfTheWholeFile(True);
end;

procedure TEntryParamTests.TestRegisterConvention64;
begin
  DoTestRegisterConvention(True, True);
end;

procedure TEntryParamTests.TestRegisterConventionRsmOnly64;
begin
  DoTestRegisterConvention(True, False);
end;

procedure TEntryParamTests.TestRegisterConventionOthers64;
begin
  DoTestRegisterConventionOthers(True, True);
end;

procedure TEntryParamTests.TestRegisterConventionOthersRsmOnly64;
begin
  DoTestRegisterConventionOthers(True, False);
end;

procedure TEntryParamTests.TestStdcallAndCdecl64;
begin
  DoTestStackConventions(True, True, 'Std', 'Cdecl', Std, Cdecl, True, True);
end;

procedure TEntryParamTests.TestStdcallAndCdeclRsmOnly64;
begin
  DoTestStackConventions(True, False, 'Std', 'Cdecl', Std, Cdecl, True, True);
end;

procedure TEntryParamTests.TestPascalAndSafecall64;
begin
  DoTestStackConventions(True, True, 'Pascal', 'Safecall', Pascal, Safecall, False, True);
end;

procedure TEntryParamTests.TestPascalAndSafecallRsmOnly64;
begin
  DoTestStackConventions(True, False, 'Pascal', 'Safecall', Pascal, Safecall, False, True);
end;

procedure TEntryParamTests.TestConstUnderStackConventions64;
begin
  DoTestConstUnderStackConventions(True, True);
end;

procedure TEntryParamTests.TestConstUnderStackConventionsRsmOnly64;
begin
  DoTestConstUnderStackConventions(True, False);
end;

procedure TEntryParamTests.TestSingleParameter64;
begin
  DoTestSingleParameter(True, True);
end;

procedure TEntryParamTests.TestSingleParameterRsmOnly64;
begin
  DoTestSingleParameter(True, False);
end;

procedure TEntryParamTests.TestWidthsUnderStdcall64;
begin
  DoTestWidthsUnderStdcall(True, True);
end;

procedure TEntryParamTests.TestWidthsUnderStdcallRsmOnly64;
begin
  DoTestWidthsUnderStdcall(True, False);
end;

procedure TEntryParamTests.TestEightsUnderStdcall64;
begin
  DoTestEights(True, True, ccStdCall);
end;

procedure TEntryParamTests.TestEightsUnderStdcallRsmOnly64;
begin
  DoTestEights(True, False, ccStdCall);
end;

procedure TEntryParamTests.TestEightsUnderRegister64;
begin
  DoTestEights(True, True, ccRegister);
end;

procedure TEntryParamTests.TestEightsUnderRegisterRsmOnly64;
begin
  DoTestEights(True, False, ccRegister);
end;

procedure TEntryParamTests.TestEightsUnderPascal64;
begin
  DoTestEights(True, True, ccPascal);
end;

procedure TEntryParamTests.TestEightsUnderPascalRsmOnly64;
begin
  DoTestEights(True, False, ccPascal);
end;

procedure TEntryParamTests.TestSmallUnderStdcall64;
begin
  DoTestSmallUnderStdcall(True, True);
end;

procedure TEntryParamTests.TestSmallUnderStdcallRsmOnly64;
begin
  DoTestSmallUnderStdcall(True, False);
end;

procedure TEntryParamTests.TestResultPointer64;
begin
  DoTestResultPointer(True, True);
end;

procedure TEntryParamTests.TestResultPointerRsmOnly64;
begin
  DoTestResultPointer(True, False);
end;

procedure TEntryParamTests.TestOptimised64;
begin
  DoTestOptimised(True, True);
end;

procedure TEntryParamTests.TestOptimisedRsmOnly64;
begin
  DoTestOptimised(True, False);
end;

procedure TEntryParamTests.TestOptimisedOthers64;
begin
  DoTestOptimisedOthers(True, True);
end;

procedure TEntryParamTests.TestOptimisedOthersRsmOnly64;
begin
  DoTestOptimisedOthers(True, False);
end;

procedure TEntryParamTests.TestEmptyRecordsOthers64;
begin
  DoTestEmptyRecordsOthers(True, True);
end;

procedure TEntryParamTests.TestEmptyRecordsOthersRsmOnly64;
begin
  DoTestEmptyRecordsOthers(True, False);
end;

procedure TEntryParamTests.TestEmptyRecords64;
begin
  DoTestEmptyRecords(True, True);
end;

procedure TEntryParamTests.TestEmptyRecordsRsmOnly64;
begin
  DoTestEmptyRecords(True, False);
end;

procedure TEntryParamTests.TestFirstBehindHiddenArguments64;
begin
  DoTestFirstBehindHiddenArguments(True, True);
end;

procedure TEntryParamTests.TestFirstBehindHiddenArgumentsRsmOnly64;
begin
  DoTestFirstBehindHiddenArguments(True, False);
end;

procedure TEntryParamTests.TestObjects64;
begin
  DoTestObjects(True, True);
end;

procedure TEntryParamTests.TestObjectsRsmOnly64;
begin
  DoTestObjects(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TEntryParamTests);

end.
