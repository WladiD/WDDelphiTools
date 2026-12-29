// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.RefParams;

// Parameters the caller passes a reference for, on the fixture unit
// DebugTarget.RefParams: var and out parameters, parameters without a
// type, const [Ref] ones, open arrays and the Self of a method of a
// record. The register or the slot of such a parameter holds the address
// of the value. get_locals and evaluate show the value: they follow the
// reference once, and a field of a record or of an object passed that way
// is read through it.
//
// TResultTests does the same for the hidden parameter a function returns
// a string, a record or another value through that does not fit a
// register, on the fixture unit DebugTarget.Results: its record has a tag
// of its own, and Result is read where that parameter points.
//
// TParamSlotTests is about where a parameter is read from, on the
// fixture unit DebugTarget.ParamSlots: the slot its record names, in
// routines where a count of the register parameters leads elsewhere.
//
// Every value follows from the argument DebugTarget.dpr passes to
// RefParamsProbe, to ResultsProbe and to ParamSlotsProbe and the rules of
// the fixtures, which are repeated here.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner;

type

  /// <summary>
  ///   What the two fixtures share: a live session of a fixture unit with
  ///   breakpoints on marker comments, and expectations that are noted and
  ///   asserted together.
  /// </summary>
  TReferenceTests = class
  protected
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
    /// File name of the fixture unit the markers are in.
    function  FixtureFile: String; virtual; abstract;
    /// What a marker comment starts with: "// <prefix>: <marker>".
    function  MarkerPrefix: String; virtual; abstract;
    function  Evaluated(ADebugger: TDebugger; const AName: String; var AType: String; out AHint: String): String;
    function  ExePath(AUse64Bit: Boolean): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String; const AExpectedType: String = '');
    procedure ExpectAs(ADebugger: TDebugger; const AName, AType, AExpected: String);
    procedure ExpectHint(ADebugger: TDebugger; const AName, AHintStart: String; const AHintPart: String = '');
    procedure ExpectStart(ADebugger: TDebugger; const AName, AExpectedStart: String);
    procedure ExpectLocal(const ALocals: TArray<TLocalVar>; const AName: String; AByReference: Boolean;
      const AValue: TBytes);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(const AMarker: String): Integer;
    function  StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
  end;

  [TestFixture]
  TRefParamTests = class(TReferenceTests)
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  private
    procedure DoTestRecords(AUse64Bit: Boolean);
    procedure DoTestSimpleTypes(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestOtherForms(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestRoutineKinds(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestReferenceToNowhere(AUse64Bit, AUseTd32: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestRecords32;
    [Test]
    procedure TestSimpleTypes32;
    [Test]
    procedure TestSimpleTypesRsmOnly32;
    [Test]
    procedure TestOtherForms32;
    [Test]
    procedure TestOtherFormsRsmOnly32;
    [Test]
    procedure TestRoutineKinds32;
    [Test]
    procedure TestRoutineKindsRsmOnly32;
    [Test]
    procedure TestReferenceToNowhere32;
    [Test]
    procedure TestReferenceToNowhereRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestRecords64;
    [Test]
    procedure TestSimpleTypes64;
    [Test]
    procedure TestSimpleTypesRsmOnly64;
    [Test]
    procedure TestOtherForms64;
    [Test]
    procedure TestOtherFormsRsmOnly64;
    [Test]
    procedure TestRoutineKinds64;
    [Test]
    procedure TestRoutineKindsRsmOnly64;
    [Test]
    procedure TestReferenceToNowhere64;
    [Test]
    procedure TestReferenceToNowhereRsmOnly64;
{$ENDIF}
  end;

  [TestFixture]
  TResultTests = class(TReferenceTests)
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  private
    procedure DoTestRecords(AUse64Bit: Boolean);
    procedure DoTestBehindText(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestOddSize(AUse64Bit, AUseTd32: Boolean);
    procedure ExpectSlot(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>; const AName: String;
      AHoldsReference: Boolean);
    procedure DoTestTexts(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestStructs(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestPlaces(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestOthers(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestRegisters(AUse64Bit, AUseTd32: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestRecords32;
    [Test]
    procedure TestBehindText32;
    [Test]
    procedure TestBehindTextRsmOnly32;
    [Test]
    procedure TestOddSize32;
    [Test]
    procedure TestOddSizeRsmOnly32;
    [Test]
    procedure TestTexts32;
    [Test]
    procedure TestTextsRsmOnly32;
    [Test]
    procedure TestStructs32;
    [Test]
    procedure TestStructsRsmOnly32;
    [Test]
    procedure TestPlaces32;
    [Test]
    procedure TestPlacesRsmOnly32;
    [Test]
    procedure TestOthers32;
    [Test]
    procedure TestOthersRsmOnly32;
    [Test]
    procedure TestRegisters32;
    [Test]
    procedure TestRegistersRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestRecords64;
    [Test]
    procedure TestBehindText64;
    [Test]
    procedure TestBehindTextRsmOnly64;
    [Test]
    procedure TestOddSize64;
    [Test]
    procedure TestOddSizeRsmOnly64;
    [Test]
    procedure TestTexts64;
    [Test]
    procedure TestTextsRsmOnly64;
    [Test]
    procedure TestStructs64;
    [Test]
    procedure TestStructsRsmOnly64;
    [Test]
    procedure TestPlaces64;
    [Test]
    procedure TestPlacesRsmOnly64;
    [Test]
    procedure TestOthers64;
    [Test]
    procedure TestOthersRsmOnly64;
    [Test]
    procedure TestRegisters64;
    [Test]
    procedure TestRegistersRsmOnly64;
{$ENDIF}
  end;

  [TestFixture]
  TParamSlotTests = class(TReferenceTests)
  protected
    function  FixtureFile: String; override;
    function  MarkerPrefix: String; override;
  private
    FNoted: Integer;
    procedure DoTestRecords(AUse64Bit: Boolean);
    procedure DoTestSlots(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestOptimized(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestFrameless(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestFramelessLocals(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestAtBegin(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestCallees(AUse64Bit, AUseTd32: Boolean);
    procedure ExpectCallers(ADebugger: TDebugger; const ACallers: array of String);
    procedure ExpectNoValue(const ALocals: TArray<TLocalVar>; const AName: String);
    procedure ExpectCaller(ADebugger: TDebugger; const ACaller: String);
    procedure ExpectOffset(const ALocals: TArray<TLocalVar>; const AName: String; AOffset: Integer);
    procedure ExpectAtReportedOffset(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>; const AName: String;
      AFromStackPointer: Boolean; const AValue: TBytes);
    procedure NoteRoutine(const ARoutine: String);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestRecords32;
    [Test]
    procedure TestSlots32;
    [Test]
    procedure TestSlotsRsmOnly32;
    [Test]
    procedure TestOptimized32;
    [Test]
    procedure TestOptimizedRsmOnly32;
    [Test]
    procedure TestFrameless32;
    [Test]
    procedure TestFramelessRsmOnly32;
    [Test]
    procedure TestFramelessLocals32;
    [Test]
    procedure TestFramelessLocalsRsmOnly32;
    [Test]
    procedure TestAtBegin32;
    [Test]
    procedure TestAtBeginRsmOnly32;
    [Test]
    procedure TestCallees32;
    [Test]
    procedure TestCalleesRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestRecords64;
    [Test]
    procedure TestSlots64;
    [Test]
    procedure TestSlotsRsmOnly64;
    [Test]
    procedure TestOptimized64;
    [Test]
    procedure TestOptimizedRsmOnly64;
    [Test]
    procedure TestFrameless64;
    [Test]
    procedure TestFramelessRsmOnly64;
    [Test]
    procedure TestFramelessLocals64;
    [Test]
    procedure TestFramelessLocalsRsmOnly64;
    [Test]
    procedure TestAtBegin64;
    [Test]
    procedure TestAtBeginRsmOnly64;
    [Test]
    procedure TestCallees64;
    [Test]
    procedure TestCalleesRsmOnly64;
{$ENDIF}
  end;

implementation

const
  FixtureUnit    = 'DebugTarget.RefParams';
  ResultsUnit    = 'DebugTarget.Results';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to RefParamsProbe.
  Seed           = 517;
  // The argument DebugTarget.dpr passes to ResultsProbe.
  ResultSeed     = 268;
  ParamSlotsUnit = 'DebugTarget.ParamSlots';
  // The argument DebugTarget.dpr passes to ParamSlotsProbe.
  SlotSeed       = 291;
  ColorNames     : array[0..3] of String = ('rcRed', 'rcGreen', 'rcBlue', 'rcBlack');

/// <summary>
///   The lowest ASize bytes of AValue, lowest first: an integer as it is
///   in memory.
/// </summary>
function IntBytes(AValue: Int64; ASize: Integer): TBytes;
begin
  SetLength(Result, ASize);
  Move(AValue, Result[0], ASize);
end;

function DoubleBytes(AValue: Double): TBytes;
begin
  SetLength(Result, SizeOf(AValue));
  Move(AValue, Result[0], SizeOf(AValue));
end;

function DoubleText(AValue: Double): String;
begin
  Result := FloatToStrF(AValue, ffGeneral, 15, 0, TFormatSettings.Invariant);
end;

/// <summary>
///   ABytes as the hints of evaluate write bytes: two hexadecimal digits
///   each, a blank between them.
/// </summary>
function HexText(const ABytes: TBytes): String;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to High(ABytes) do
  begin
    if I > 0 then
      Result := Result + ' ';
    Result := Result + IntToHex(ABytes[I], 2);
  end;
end;

/// <summary>
///   The set the fixtures make of a seed -- RpCallStructs passes it as
///   AFar, RsFar returns it --, as evaluate writes it: of 100..200 the
///   numbers N with (N + seed) mod 9 = 0, none of which follow one
///   another.
/// </summary>
function FarText(ASeed: Integer): String;
var
  N    : Integer;
  Parts: TStringBuilder;
begin
  Parts := TStringBuilder.Create;
  try
    for N := 100 to 200 do
      if (N + ASeed) mod 9 = 0 then
      begin
        if Parts.Length > 0 then
          Parts.Append(', ');
        Parts.Append(N);
      end;
    Result := '[' + Parts.ToString + ']';
  finally
    Parts.Free;
  end;
end;

{ TRefParamTests }

function TRefParamTests.FixtureFile: String;
begin
  Result := FixtureUnit + '.pas';
end;

function TRefParamTests.MarkerPrefix: String;
begin
  Result := 'RP-BP';
end;

procedure TRefParamTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TRefParamTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

{ TReferenceTests }

function TReferenceTests.ExePath(AUse64Bit: Boolean): String;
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

procedure TReferenceTests.ExpectNoMismatch(const AWhere: String);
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
function TReferenceTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// ' + MarkerPrefix + ': ' + AMarker;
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
///   Starts the fixture under a fresh debugger with a breakpoint on the
///   line of each of AMarkers -- at most four, one for each debug register
///   -- and resumes it from the entry point. The caller owns the debugger.
///   AUseTd32 False makes the session ignore the TD32 information of the
///   fixture, as for an executable built without it.
/// </summary>
function TReferenceTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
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
procedure TReferenceTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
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
function TReferenceTests.Evaluated(ADebugger: TDebugger; const AName: String; var AType: String;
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
///   yields AExpected -- alone, or followed by the hexadecimal form an
///   integer is shown with -- and, where AExpectedType is given, says it
///   read the value as that.
/// </summary>
procedure TReferenceTests.Expect(ADebugger: TDebugger; const AName, AExpected: String;
  const AExpectedType: String = '');
var
  Actual: String;
  Hint  : String;
  Picked: String;
begin
  Picked := '';
  Actual := Evaluated(ADebugger, AName, Picked, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint + '>';
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' (0x') then
    FMismatches.Add(Format('%s: expected "%s", got "%s" (as %s)', [AName, AExpected, Actual, Picked]))
  else if (AExpectedType <> '') and not SameText(Picked, AExpectedType) then
    FMismatches.Add(Format('%s: expected to be read as %s, was read as %s', [AName, AExpectedType, Picked]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName with the type argument AType
///   yields AExpected, alone or followed by the hexadecimal form.
/// </summary>
procedure TReferenceTests.ExpectAs(ADebugger: TDebugger; const AName, AType, AExpected: String);
var
  Actual: String;
  Asked : String;
  Hint  : String;
begin
  Asked := AType;
  Actual := Evaluated(ADebugger, AName, Asked, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint + '>';
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' (0x') then
    FMismatches.Add(Format('%s as %s: expected "%s", got "%s"', [AName, AType, AExpected, Actual]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName, without a type argument, is
///   declined with a hint that starts with AHintStart and has AHintPart
///   in it.
/// </summary>
procedure TReferenceTests.ExpectHint(ADebugger: TDebugger; const AName, AHintStart: String;
  const AHintPart: String = '');
var
  Actual: String;
  Hint  : String;
  Picked: String;
begin
  Picked := '';
  Actual := Evaluated(ADebugger, AName, Picked, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s: expected to be declined, got "%s" (as %s)', [AName, Actual, Picked]))
  else if not Hint.StartsWith(AHintStart) then
    FMismatches.Add(Format('%s: expected a hint starting with "%s", got "%s"', [AName, AHintStart, Hint]))
  else if (AHintPart <> '') and not Hint.Contains(AHintPart) then
    FMismatches.Add(Format('%s: expected a hint with "%s" in it, got "%s"', [AName, AHintPart, Hint]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName, without a type argument,
///   yields a text that starts with AExpectedStart.
/// </summary>
procedure TReferenceTests.ExpectStart(ADebugger: TDebugger; const AName, AExpectedStart: String);
var
  Actual: String;
  Hint  : String;
  Picked: String;
begin
  Picked := '';
  Actual := Evaluated(ADebugger, AName, Picked, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint + '>';
  if not Actual.StartsWith(AExpectedStart) then
    FMismatches.Add(Format('%s: expected a text starting with "%s", got "%s" (as %s)',
      [AName, AExpectedStart, Actual, Picked]));
end;

/// <summary>
///   Notes a mismatch unless the local AName of ALocals is marked as
///   passed by reference or not, as AByReference says, has the address of
///   its value exactly when it is, and its bytes begin with AValue.
/// </summary>
procedure TReferenceTests.ExpectLocal(const ALocals: TArray<TLocalVar>; const AName: String;
  AByReference: Boolean; const AValue: TBytes);
var
  Hex: String;
  I  : Integer;
  L  : Integer;
begin
  L := -1;
  for I := 0 to High(ALocals) do
    if SameText(ALocals[I].Name, AName) then
    begin
      L := I;
      Break;
    end;
  if L < 0 then
  begin
    FMismatches.Add(Format('%s: not among the locals', [AName]));
    Exit;
  end;
  if ALocals[L].ByReference <> AByReference then
    FMismatches.Add(Format('%s: by reference expected %s, is %s',
      [AName, BoolToStr(AByReference, True), BoolToStr(ALocals[L].ByReference, True)]));
  if (ALocals[L].ValueAddress <> nil) <> AByReference then
    FMismatches.Add(Format('%s: address of the value is %p', [AName, ALocals[L].ValueAddress]));
  Hex := '';
  for I := 0 to High(ALocals[L].RawBytes) do
    Hex := Hex + IntToHex(ALocals[L].RawBytes[I], 2);
  if (Length(ALocals[L].RawBytes) < Length(AValue)) or
     ((Length(AValue) > 0) and not CompareMem(@ALocals[L].RawBytes[0], @AValue[0], Length(AValue))) then
  begin
    var Wanted: String := '';
    for I := 0 to High(AValue) do
      Wanted := Wanted + IntToHex(AValue[I], 2);
    FMismatches.Add(Format('%s: bytes expected to begin with %s, are %s', [AName, Wanted, Hex]));
  end;
end;

/// <summary>
///   The records: which parameters of the fixture's routines the reader
///   marks as passed by reference -- var and out, without a type, const
///   [Ref], open arrays, the Self of a record's method -- and which not:
///   value parameters, also those that hold a reference themselves (an
///   object, a pointer, a string), the hidden parameters behind an open
///   array and an open string, the Self of a class's method. Over the
///   whole file: only a parameter is marked, and every out parameter is.
/// </summary>
procedure TRefParamTests.DoTestRecords(AUse64Bit: Boolean);
var
  Reader : TRsmReader;
  UnitIdx: Integer;

  procedure ExpectParams(const ARoutine: String; const ANames: array of String; AByReference: Boolean);
  var
    Found: Boolean;
    L    : TRsmLocal;
    Name : String;
    P    : Integer;
    Proc : TRsmProc;
    Seen : Integer;
  begin
    Found := False;
    for P := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      if (Proc.SourceFileIdx <> UnitIdx) or not SameText(Proc.Name, ARoutine) then Continue;
      Found := True;
      for Name in ANames do
      begin
        Seen := 0;
        for var K: Integer := 0 to Proc.Locals.Count - 1 do
        begin
          L := Proc.Locals[K];
          if SameText(L.Name, Name) and (L.Kind in [lkRegister, lkStackParam]) then
          begin
            Inc(Seen);
            if L.ByReference <> AByReference then
              FMismatches.Add(Format('%s.%s: by reference expected %s, is %s',
                [ARoutine, Name, BoolToStr(AByReference, True), BoolToStr(L.ByReference, True)]));
          end;
        end;
        if Seen = 0 then
          FMismatches.Add(Format('%s.%s: no such parameter', [ARoutine, Name]));
      end;
    end;
    if not Found then
      FMismatches.Add(Format('%s: no such routine in %s', [ARoutine, FixtureUnit]));
  end;

var
  ByRef     : Integer;
  L         : TRsmLocal;
  NotParam  : Integer;
  OutNotRef : Integer;
  OutParams : Integer;
begin
  FUse64Bit := AUse64Bit;
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    UnitIdx := Reader.Scanner.FindSourceFileByUnitName(FixtureUnit);
    Assert.IsTrue(UnitIdx >= 0, 'unit ' + FixtureUnit);

    ExpectParams('RpScalars', ['AByte', 'ACount', 'ABig', 'ARatio', 'AFlag', 'AColor', 'ACard', 'ASmall'], True);
    ExpectParams('RpTexts', ['AText', 'AAnsi', 'AShort', 'AChar', 'AOut'], True);
    // The hidden length of the open string AShort.
    ExpectParams('RpTexts', ['.'], False);
    ExpectParams('RpStructs', ['APoint', 'ABox', 'AColors', 'AFar', 'ARef', 'AMade'], True);
    ExpectParams('RpValues', ['ABox', 'ARef', 'ACount', 'AText', 'AColors'], False);
    ExpectParams('RpUntyped', ['AAny', 'AAnyOut', 'AAnyConst'], True);
    ExpectParams('RpConstRef', ['ACount', 'APoint', 'AText'], True);
    ExpectParams('RpArrays', ['AItems', 'AFixed'], True);
    // The hidden high indexes of the two open arrays, and the value
    // parameter behind them.
    ExpectParams('RpArrays', ['.', 'AFactor'], False);
    ExpectParams('RpOptimized', ['ACount', 'APoint'], True);
    ExpectParams('RpNamed', ['ACount', 'ALabel'], True);
    ExpectParams('Inner', ['AStep'], True);
    ExpectParams('Inner', ['AAdd'], False);
    ExpectParams('TRpCounter.Advance', ['Self', 'ATotal'], True);
    ExpectParams('TRpHost.Take', ['Self'], False);
    ExpectParams('TRpHost.Take', ['ACount', 'AText', 'APoint', 'ABox'], True);
    ExpectParams('RpNowhere', ['ACount', 'APoint'], True);
    ExpectParams('RpNowhere', ['AUse'], False);
    ExpectNoMismatch('the records of ' + FixtureUnit);

    ByRef := 0;
    NotParam := 0;
    OutParams := 0;
    OutNotRef := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
      for var K: Integer := 0 to Reader.Procs[P].Locals.Count - 1 do
      begin
        L := Reader.Procs[P].Locals[K];
        if L.ByReference then
        begin
          Inc(ByRef);
          if not (L.Kind in [lkRegister, lkStackParam]) then
            Inc(NotParam);
        end;
        if (L.Form and TRsmLocalForm.OUT_PARAM) <> 0 then
        begin
          Inc(OutParams);
          if not L.ByReference then
            Inc(OutNotRef);
        end;
      end;
    Writeln(Format('  by reference: %d parameters, %d of them out', [ByRef, OutParams]));
    Assert.IsTrue(ByRef > 1000, Format('only %d parameters by reference in the whole file', [ByRef]));
    Assert.AreEqual(0, NotParam, 'locals marked as passed by reference that are no parameters');
    Assert.IsTrue(OutParams > 100, Format('only %d out parameters in the whole file', [OutParams]));
    Assert.AreEqual(0, OutNotRef, 'out parameters not marked as passed by reference');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Live: var and out parameters of the simple types, of the strings, of
///   a record, an object, sets and a pointer. Each is listed with the
///   bytes of its value and evaluated to it, a field through the
///   reference as well. ACount is changed by the routine before the
///   pause; AOut and AMade are assigned by it. The parameters of RpValues
///   are passed by value, an object and a pointer among them: they are
///   read as before.
/// </summary>
procedure TRefParamTests.DoTestSimpleTypes(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Letter  : Char;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Scalars', 'Texts', 'Structs', 'Values']);
  try
    WaitForMarker(Debugger, 'Scalars');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AByte', True, IntBytes(Seed mod 200 + 1, 1));
    ExpectLocal(Locals, 'ACount', True, IntBytes(-(Seed * 3) + 1, 4));
    ExpectLocal(Locals, 'ABig', True, IntBytes(Int64(Seed) * 10000000000 + 7, 8));
    ExpectLocal(Locals, 'ARatio', True, DoubleBytes(Seed / 8));
    ExpectLocal(Locals, 'AFlag', True, IntBytes(1, 1));
    ExpectLocal(Locals, 'AColor', True, IntBytes(Seed mod 4, 1));
    ExpectLocal(Locals, 'ACard', True, IntBytes(Int64($F0000000) + Seed, 4));
    ExpectLocal(Locals, 'ASmall', True, IntBytes(-Seed, 2));
    Expect(Debugger, 'AByte', IntToStr(Seed mod 200 + 1), 'int');
    Expect(Debugger, 'ACount', IntToStr(-(Seed * 3) + 1), 'int');
    Expect(Debugger, 'ABig', IntToStr(Int64(Seed) * 10000000000 + 7), 'int64');
    Expect(Debugger, 'ARatio', DoubleText(Seed / 8), 'double');
    Expect(Debugger, 'AFlag', 'True', 'bool');
    Expect(Debugger, 'AColor', Format('%s (%d)', [ColorNames[Seed mod 4], Seed mod 4]), 'enum');
    Expect(Debugger, 'ACard', IntToStr(Int64($F0000000) + Seed), 'uint');
    Expect(Debugger, 'ASmall', IntToStr(-Seed), 'int');
    ExpectNoMismatch('RpScalars');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Texts');
    Letter := Char(Ord('A') + Seed mod 26);
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AText', True, nil);
    ExpectLocal(Locals, 'AShort', True, IntBytes(Length('short') + Length(IntToStr(Seed + 2)), 1));
    ExpectLocal(Locals, 'AChar', True, IntBytes(Ord(Letter), 2));
    ExpectLocal(Locals, 'AOut', True, nil);
    Expect(Debugger, 'AText', 'text' + IntToStr(Seed), 'string');
    Expect(Debugger, 'AAnsi', 'ansi' + IntToStr(Seed + 1), 'ansistring');
    Expect(Debugger, 'AShort', 'short' + IntToStr(Seed + 2), 'shortstring');
    Expect(Debugger, 'AChar', Format('''%s'' (#%d)', [Letter, Ord(Letter)]), 'char');
    Expect(Debugger, 'AOut', 'text' + IntToStr(Seed) + '!', 'string');
    ExpectNoMismatch('RpTexts');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Structs');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'APoint', True, IntBytes(Seed + 1, 4) + IntBytes(Seed + 2, 4));
    ExpectLocal(Locals, 'ABox', True, nil);
    ExpectLocal(Locals, 'AColors', True, IntBytes($0A, 1));
    ExpectLocal(Locals, 'AMade', True, IntBytes((Seed + 1) * 2, 4) + IntBytes((Seed + 2) * 2, 4));
    Expect(Debugger, 'APoint', 'record TRpPoint (use .FieldName to inspect fields)');
    Expect(Debugger, 'APoint.RpX', IntToStr(Seed + 1), 'int');
    Expect(Debugger, 'APoint.RpY', IntToStr(Seed + 2), 'int');
    ExpectStart(Debugger, 'ABox', 'TRpBox @ ');
    Expect(Debugger, 'ABox.FRpWidth', IntToStr(Seed + 5), 'int');
    Expect(Debugger, 'ABox.FRpLabel', 'box' + IntToStr(Seed), 'string');
    Expect(Debugger, 'AColors', '[rcGreen, rcBlack]', 'set');
    Expect(Debugger, 'AFar', FarText(Seed), 'set');
    Expect(Debugger, 'ARef.RpX', IntToStr(Seed + 3), 'int');
    Expect(Debugger, 'ARef.RpY', IntToStr(Seed + 4), 'int');
    Expect(Debugger, 'AMade.RpX', IntToStr((Seed + 1) * 2), 'int');
    Expect(Debugger, 'AMade.RpY', IntToStr((Seed + 2) * 2), 'int');
    ExpectNoMismatch('RpStructs');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Values');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ABox', False, nil);
    ExpectLocal(Locals, 'ARef', False, nil);
    ExpectLocal(Locals, 'ACount', False, IntBytes(Seed + 6, 4));
    ExpectLocal(Locals, 'AText', False, nil);
    ExpectLocal(Locals, 'AColors', False, IntBytes($0A, 1));
    ExpectStart(Debugger, 'ABox', 'TRpBox @ ');
    Expect(Debugger, 'ABox.FRpWidth', IntToStr(Seed + 5), 'int');
    Expect(Debugger, 'ARef.RpX', IntToStr(Seed + 3), 'int');
    Expect(Debugger, 'ACount', IntToStr(Seed + 6), 'int');
    Expect(Debugger, 'AText', 'box' + IntToStr(Seed), 'string');
    Expect(Debugger, 'AColors', '[rcGreen, rcBlack]', 'set');
    ExpectNoMismatch('RpValues');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: the other parameters with a reference in their slot -- without
///   a type (read with a type argument), const [Ref], open arrays (the
///   bytes are those of the first element; the hidden high index and the
///   value parameter behind it are read as before) -- and var parameters
///   of a routine compiled with optimisation, whose references are in
///   registers.
/// </summary>
procedure TRefParamTests.DoTestOtherForms(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Untyped', 'ConstRef', 'Arrays', 'Optimized']);
  try
    WaitForMarker(Debugger, 'Untyped');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AAny', True, IntBytes(Seed + 10, 4));
    ExpectLocal(Locals, 'AAnyOut', True, IntBytes(Seed + 11, 4));
    ExpectLocal(Locals, 'AAnyConst', True, IntBytes(Seed + 11, 4));
    ExpectAs(Debugger, 'AAny', 'int', IntToStr(Seed + 10));
    ExpectAs(Debugger, 'AAnyOut', 'int', IntToStr(Seed + 11));
    ExpectAs(Debugger, 'AAnyConst', 'int', IntToStr(Seed + 11));
    // Without a type argument there is nothing to read the value as; the
    // hint has its bytes.
    ExpectHint(Debugger, 'AAny', 'AAny could not be auto-typed',
      'Resolved bytes (LE): ' + HexText(IntBytes(Seed + 10, 4)) + ' ');
    ExpectNoMismatch('RpUntyped');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ConstRef');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ACount', True, IntBytes(Seed + 12, 4));
    ExpectLocal(Locals, 'APoint', True, IntBytes(Seed + 13, 4) + IntBytes(Seed + 14, 4));
    ExpectLocal(Locals, 'AText', True, nil);
    Expect(Debugger, 'ACount', IntToStr(Seed + 12), 'int');
    Expect(Debugger, 'APoint.RpX', IntToStr(Seed + 13), 'int');
    Expect(Debugger, 'APoint.RpY', IntToStr(Seed + 14), 'int');
    Expect(Debugger, 'AText', 'ref' + IntToStr(Seed), 'string');
    ExpectNoMismatch('RpConstRef');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Arrays');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    // The routine added AFactor to the first element.
    ExpectLocal(Locals, 'AItems', True, IntBytes(Seed + 20 + 7, 4) + IntBytes(Seed + 21, 4));
    ExpectLocal(Locals, 'AFixed', True, IntBytes(Seed + 30, 4) + IntBytes(Seed + 31, 4));
    ExpectLocal(Locals, 'AFactor', False, IntBytes(7, 4));
    Expect(Debugger, 'AFactor', '7', 'int');
    // An array has no formatter yet; the hint has the bytes of its first
    // two elements.
    ExpectHint(Debugger, 'AItems', 'AItems could not be auto-typed',
      'Resolved bytes (LE): ' + HexText(IntBytes(Seed + 20 + 7, 4) + IntBytes(Seed + 21, 4)) + ' at address');
    ExpectHint(Debugger, 'AFixed', 'AFixed could not be auto-typed',
      'Resolved bytes (LE): ' + HexText(IntBytes(Seed + 30, 4) + IntBytes(Seed + 31, 4)) + ' at address');
    ExpectNoMismatch('RpArrays');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Optimized');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ACount', True, IntBytes(Seed + 15 + 1 + 2 + 3, 4));
    ExpectLocal(Locals, 'APoint', True, IntBytes(Seed + 16 + 1 + 2 + 3, 4) + IntBytes(Seed + 17, 4));
    Expect(Debugger, 'ACount', IntToStr(Seed + 15 + 1 + 2 + 3), 'int');
    Expect(Debugger, 'APoint.RpX', IntToStr(Seed + 16 + 1 + 2 + 3), 'int');
    Expect(Debugger, 'APoint.RpY', IntToStr(Seed + 17), 'int');
    ExpectNoMismatch('RpOptimized');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: var and out parameters of the routines that have a hidden
///   parameter next to them -- the result of a function that returns a
///   string, the frame of the routine around a nested one, the Self of a
///   method. The Self of a record's method is a reference to the record:
///   its fields are read with and without Self. The Self of a class's
///   method is the object, as before.
/// </summary>
procedure TRefParamTests.DoTestRoutineKinds(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Named', 'Nested', 'RecordMethod', 'Method']);
  try
    WaitForMarker(Debugger, 'Named');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ACount', True, IntBytes(Seed + 18 + 2, 4));
    ExpectLocal(Locals, 'ALabel', True, nil);
    Expect(Debugger, 'ACount', IntToStr(Seed + 18 + 2), 'int');
    Expect(Debugger, 'ALabel', 'named', 'string');
    ExpectNoMismatch('RpNamed');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Nested');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AStep', True, IntBytes(Seed + 40 + 5, 4));
    ExpectLocal(Locals, 'AAdd', False, IntBytes(5, 4));
    Expect(Debugger, 'AStep', IntToStr(Seed + 40 + 5), 'int');
    Expect(Debugger, 'AAdd', '5', 'int');
    ExpectNoMismatch('Inner of RpOuter');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'RecordMethod');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    // The record itself: RpCount, already advanced by RpStep, and RpStep.
    ExpectLocal(Locals, 'Self', True, IntBytes(Seed + 50 + 3, 4) + IntBytes(3, 4));
    ExpectLocal(Locals, 'ATotal', True, IntBytes(Seed + 60 + Seed + 50 + 3, 4));
    Expect(Debugger, 'Self', 'record TRpCounter (use .FieldName to inspect fields)');
    Expect(Debugger, 'Self.RpCount', IntToStr(Seed + 50 + 3), 'int');
    Expect(Debugger, 'Self.RpStep', '3', 'int');
    Expect(Debugger, 'RpCount', IntToStr(Seed + 50 + 3), 'int');
    Expect(Debugger, 'ATotal', IntToStr(Seed + 60 + Seed + 50 + 3), 'int');
    ExpectNoMismatch('TRpCounter.Advance');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Method');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Self', False, nil);
    ExpectLocal(Locals, 'ACount', True, IntBytes(Seed + 71 + 9, 4));
    ExpectLocal(Locals, 'APoint', True, IntBytes(Seed + 72, 4) + IntBytes(Seed + 73, 4));
    Expect(Debugger, 'ACount', IntToStr(Seed + 71 + 9), 'int');
    Expect(Debugger, 'AText', 'taken', 'string');
    Expect(Debugger, 'APoint.RpX', IntToStr(Seed + 72), 'int');
    Expect(Debugger, 'APoint.RpY', IntToStr(Seed + 73), 'int');
    ExpectStart(Debugger, 'ABox', 'TRpBox @ ');
    Expect(Debugger, 'ABox.FRpWidth', IntToStr(Seed + 70), 'int');
    Expect(Debugger, 'ABox.FRpLabel', 'host' + IntToStr(Seed), 'string');
    Expect(Debugger, 'Self.FRpBase', '9', 'int');
    Expect(Debugger, 'FRpBase', '9', 'int');
    ExpectNoMismatch('TRpHost.Take');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: var parameters whose references lead nowhere -- nil, and an
///   address nothing is at. They are listed as passed by reference, with
///   the address and without bytes, and evaluate says where the reference
///   points instead of calling the name unknown, for a field behind it as
///   well. The value parameter next to them is read.
/// </summary>
procedure TRefParamTests.DoTestReferenceToNowhere(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Digits  : Integer;
  L       : TLocalVar;
  Seen    : Integer;
begin
  FUse64Bit := AUse64Bit;
  if AUse64Bit then
    Digits := 16
  else
    Digits := 8;
  Debugger := StartSession(AUseTd32, ['Nowhere']);
  try
    WaitForMarker(Debugger, 'Nowhere');
    Seen := 0;
    for L in Debugger.GetLocals(Debugger.LastThreadHit) do
      if SameText(L.Name, 'ACount') or SameText(L.Name, 'APoint') then
      begin
        Inc(Seen);
        Assert.IsTrue(L.ByReference, L.Name + ' is passed by reference');
        Assert.AreEqual(0, Integer(Length(L.RawBytes)), L.Name + ' has bytes');
        if SameText(L.Name, 'ACount') then
          Assert.IsTrue(L.ValueAddress = nil, Format('ACount: the reference is %p', [L.ValueAddress]))
        else
          Assert.IsTrue(L.ValueAddress = Pointer(8), Format('APoint: the reference is %p', [L.ValueAddress]));
      end;
    Assert.AreEqual(2, Seen, 'ACount and APoint among the locals');
    ExpectHint(Debugger, 'ACount', 'ACount is passed by reference, and its reference is nil.');
    ExpectHint(Debugger, 'APoint', Format('APoint is passed by reference, and its reference points at %s, ' +
      'where nothing can be read.', [IntToHex(8, Digits)]));
    ExpectHint(Debugger, 'APoint.RpX', 'APoint is passed by reference, and its reference points at ');
    Expect(Debugger, 'AUse', 'False', 'bool');
    ExpectNoMismatch('RpNowhere');
  finally
    Debugger.Free;
  end;
end;

procedure TRefParamTests.TestRecords32;
begin
  DoTestRecords(False);
end;

procedure TRefParamTests.TestSimpleTypes32;
begin
  DoTestSimpleTypes(False, True);
end;

procedure TRefParamTests.TestSimpleTypesRsmOnly32;
begin
  DoTestSimpleTypes(False, False);
end;

procedure TRefParamTests.TestOtherForms32;
begin
  DoTestOtherForms(False, True);
end;

procedure TRefParamTests.TestOtherFormsRsmOnly32;
begin
  DoTestOtherForms(False, False);
end;

procedure TRefParamTests.TestRoutineKinds32;
begin
  DoTestRoutineKinds(False, True);
end;

procedure TRefParamTests.TestRoutineKindsRsmOnly32;
begin
  DoTestRoutineKinds(False, False);
end;

procedure TRefParamTests.TestReferenceToNowhere32;
begin
  DoTestReferenceToNowhere(False, True);
end;

procedure TRefParamTests.TestReferenceToNowhereRsmOnly32;
begin
  DoTestReferenceToNowhere(False, False);
end;

{$IFDEF CPUX64}
procedure TRefParamTests.TestReferenceToNowhere64;
begin
  DoTestReferenceToNowhere(True, True);
end;

procedure TRefParamTests.TestReferenceToNowhereRsmOnly64;
begin
  DoTestReferenceToNowhere(True, False);
end;

procedure TRefParamTests.TestRecords64;
begin
  DoTestRecords(True);
end;

procedure TRefParamTests.TestSimpleTypes64;
begin
  DoTestSimpleTypes(True, True);
end;

procedure TRefParamTests.TestSimpleTypesRsmOnly64;
begin
  DoTestSimpleTypes(True, False);
end;

procedure TRefParamTests.TestOtherForms64;
begin
  DoTestOtherForms(True, True);
end;

procedure TRefParamTests.TestOtherFormsRsmOnly64;
begin
  DoTestOtherForms(True, False);
end;

procedure TRefParamTests.TestRoutineKinds64;
begin
  DoTestRoutineKinds(True, True);
end;

procedure TRefParamTests.TestRoutineKindsRsmOnly64;
begin
  DoTestRoutineKinds(True, False);
end;
{$ENDIF}

{ TResultTests }

function TResultTests.FixtureFile: String;
begin
  Result := ResultsUnit + '.pas';
end;

function TResultTests.MarkerPrefix: String;
begin
  Result := 'RS-BP';
end;

procedure TResultTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TResultTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

/// <summary>
///   The bytes of a text of one-byte characters.
/// </summary>
function AsciiBytes(const AText: String): TBytes;
begin
  Result := TEncoding.ASCII.GetBytes(AText);
end;

/// <summary>
///   The records: a function that returns through a hidden parameter has
///   a record with the tag $23 for it, named Result and behind the
///   declared parameters. The reader lists it as a parameter passed by
///   reference. A function that returns in a register has its Result as a
///   local -- a record of eight bytes in a 64-bit program, an Integer in
///   both. The declared parameters next to the hidden one are by value as
///   before. Over the whole file: each such record is a parameter passed
///   by reference and named Result (that none is left out behind a
///   parameter that is read: Test.DPT.Rsm.SubRecords.AuditSubRecords).
/// </summary>
procedure TResultTests.DoTestRecords(AUse64Bit: Boolean);
const
  ResultTag = $23;
var
  Reader : TRsmReader;
  UnitIdx: Integer;

  procedure ExpectResult(const ARoutine: String; AHidden: Boolean);
  var
    Found: Boolean;
    L    : TRsmLocal;
    P    : Integer;
    Proc : TRsmProc;
    Seen : Integer;
  begin
    Found := False;
    for P := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      if (Proc.SourceFileIdx <> UnitIdx) or not SameText(Proc.Name, ARoutine) then Continue;
      Found := True;
      Seen := 0;
      for var K: Integer := 0 to Proc.Locals.Count - 1 do
      begin
        L := Proc.Locals[K];
        if SameText(L.Name, 'Result') then
        begin
          Inc(Seen);
          if L.ByReference <> AHidden then
            FMismatches.Add(Format('%s.Result: by reference expected %s, is %s',
              [ARoutine, BoolToStr(AHidden, True), BoolToStr(L.ByReference, True)]));
          if (L.Kind in [lkRegister, lkStackParam]) <> AHidden then
            FMismatches.Add(Format('%s.Result: kind %d', [ARoutine, Ord(L.Kind)]));
          if (Reader.Scanner.ByteAt(NativeInt(L.StreamOffset)) = ResultTag) <> AHidden then
            FMismatches.Add(Format('%s.Result: the record has the tag $%.2x',
              [ARoutine, Reader.Scanner.ByteAt(NativeInt(L.StreamOffset))]));
        end
        else if L.ByReference then
          FMismatches.Add(Format('%s.%s: by reference', [ARoutine, L.Name]));
      end;
      if Seen <> 1 then
        FMismatches.Add(Format('%s: %d locals named Result', [ARoutine, Seen]));
    end;
    if not Found then
      FMismatches.Add(Format('%s: no such routine in %s', [ARoutine, ResultsUnit]));
  end;

var
  L        : TRsmLocal;
  NotResult: Integer;
  Records  : Integer;
  Scanner  : TRsmScanner;
begin
  FUse64Bit := AUse64Bit;
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    UnitIdx := Reader.Scanner.FindSourceFileByUnitName(ResultsUnit);
    Assert.IsTrue(UnitIdx >= 0, 'unit ' + ResultsUnit);

    ExpectResult('RsText', True);
    ExpectResult('RsAnsi', True);
    ExpectResult('RsShort', True);
    ExpectResult('RsWide', True);
    // No declared parameter: the record is the first of the routine.
    ExpectResult('RsNone', True);
    // Behind a parameter whose record is followed by an attribute record.
    ExpectResult('RsChars', True);
    ExpectResult('RsOdd', True);
    ExpectResult('RsTriple', True);
    ExpectResult('RsFar', True);
    ExpectResult('RsItems', True);
    ExpectResult('RsFixed', True);
    ExpectResult('RsThree', True);
    ExpectResult('Inner', True);
    ExpectResult('RsOptimized', True);
    ExpectResult('RsLeaf', True);
    ExpectResult('TRsHost.Corner', True);
    ExpectResult('RsIntf', True);
    ExpectResult('RsVariant', True);
    ExpectResult('RsEvent', True);
    ExpectResult('TRsHost.Name', True);
    ExpectResult('TRsHost.Describe', True);
    ExpectResult('TRsHost.Make', True);
    // Eight bytes fit the result register of a 64-bit program.
    ExpectResult('RsPair', not AUse64Bit);
    ExpectResult('RsPlain', False);
    ExpectResult('RsSafe', True);
    ExpectResult('RsOuter', False);
    ExpectNoMismatch('the records of ' + ResultsUnit);

    Scanner := Reader.Scanner;
    Records := 0;
    NotResult := 0;
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
      for var K: Integer := 0 to Reader.Procs[P].Locals.Count - 1 do
      begin
        L := Reader.Procs[P].Locals[K];
        if Scanner.ByteAt(NativeInt(L.StreamOffset)) <> ResultTag then Continue;
        Inc(Records);
        if (L.Name <> 'Result') or (not L.ByReference) or not (L.Kind in [lkRegister, lkStackParam]) then
          Inc(NotResult);
      end;
    Writeln(Format('  result records: %d', [Records]));
    Assert.IsTrue(Records > 1000, Format('only %d result records in the whole file', [Records]));
    Assert.AreEqual(0, NotResult, 'result records that are not a by-reference parameter named Result');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Live: the records behind a parameter whose own record is followed by
///   an attribute record (its type is declared under another name). The
///   attribute record is passed over as a whole, and the parameter behind
///   it, the Result and the local are read where they stand. (That the
///   bytes of an attribute record end no scope is checked over the whole
///   file: Test.DPT.Rsm.SubRecords.AuditSubRecords.)
/// </summary>
procedure TResultTests.DoTestBehindText(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Chars']);
  try
    WaitForMarker(Debugger, 'Chars');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASeed', False, IntBytes(ResultSeed, 4));
    ExpectLocal(Locals, 'Result', True, nil);
    ExpectLocal(Locals, 'LCount', False, IntBytes(ResultSeed + 90, 4));
    Expect(Debugger, 'ASeed', IntToStr(ResultSeed), 'int');
    Expect(Debugger, 'Result', 'chars' + IntToStr(ResultSeed + 90), 'string');
    Expect(Debugger, 'LCount', IntToStr(ResultSeed + 90), 'int');
    ExpectNoMismatch('RsChars');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: a const parameter of three bytes (AOdd of RsOdd), which is no
///   size a register takes. A 64-bit caller passes the address of the
///   record, and the parameter's place holds that address, whole -- the
///   three bytes of the type say nothing about how wide the place is. Its
///   record has the tag of a value parameter, so the bytes shown are the
///   address (DPT.Rsm.Format.md §6.101); the record itself is read at
///   that address here. A 32-bit caller pushes the three bytes
///   themselves. The Integer behind it is as wide as its type, and the
///   Result is found behind both.
/// </summary>
procedure TResultTests.DoTestOddSize(AUse64Bit, AUseTd32: Boolean);
const
  OddSize = 3;
var
  Address : UInt64;
  Debugger: TDebugger;
  Fields  : TBytes;
  Found   : Boolean;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Odd']);
  try
    WaitForMarker(Debugger, 'Odd');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    Found := False;
    for var L: TLocalVar in Locals do
    begin
      if not SameText(L.Name, 'AOdd') then Continue;
      Found := True;
      Assert.IsFalse(L.ByReference, 'AOdd: its record has the tag of a value parameter');
      Assert.IsTrue(Length(L.RawBytes) >= SizeOf(Address), 'AOdd: bytes read');
      if AUse64Bit then
      begin
        Move(L.RawBytes[0], Address, SizeOf(Address));
        Fields := Debugger.ReadProcessMemory(Pointer(NativeUInt(Address)), OddSize);
        Assert.AreEqual(OddSize, Integer(Length(Fields)), Format('AOdd: nothing to read at %x', [Address]));
      end
      else
        Fields := Copy(L.RawBytes, 0, OddSize);
      for var F := 0 to OddSize - 1 do
        Assert.AreEqual<Byte>(Byte(ResultSeed + 1 + F), Fields[F], Format('AOdd: byte %d', [F]));
    end;
    Assert.IsTrue(Found, 'AOdd among the locals');
    ExpectLocal(Locals, 'ASeed', False, IntBytes(ResultSeed, 8));
    ExpectLocal(Locals, 'Result', True, nil);
    Expect(Debugger, 'ASeed', IntToStr(ResultSeed), 'int');
    Expect(Debugger, 'Result', 'odd' + IntToStr(Byte(ResultSeed + 1) + Byte(ResultSeed + 2) +
      Byte(ResultSeed + 3) + ResultSeed), 'string');
    ExpectNoMismatch('RsOdd');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: the Result of functions that return a string of each kind.
///   The line each pauses on is behind the assignment.
/// </summary>
procedure TResultTests.DoTestTexts(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
  Short   : String;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Text', 'Ansi', 'Short', 'Wide']);
  try
    WaitForMarker(Debugger, 'Text');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    ExpectLocal(Locals, 'ASeed', False, IntBytes(ResultSeed, 4));
    Expect(Debugger, 'Result', 'text' + IntToStr(ResultSeed), 'string');
    Expect(Debugger, 'ASeed', IntToStr(ResultSeed), 'int');
    ExpectNoMismatch('RsText');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Ansi');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    Expect(Debugger, 'Result', 'ansi' + IntToStr(ResultSeed + 1), 'ansistring');
    ExpectNoMismatch('RsAnsi');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Short');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    // A ShortString is its length byte and its characters, in place.
    Short := 'short' + IntToStr(ResultSeed + 2);
    ExpectLocal(Locals, 'Result', True, IntBytes(Length(Short), 1) + AsciiBytes(Short.Substring(0, 7)));
    Expect(Debugger, 'Result', Short, 'shortstring');
    ExpectNoMismatch('RsShort');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Wide');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    Expect(Debugger, 'Result', 'wide' + IntToStr(ResultSeed + 3), 'widestring');
    ExpectNoMismatch('RsWide');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: the Result of functions that return a record, a wide set, a
///   dynamic array and an array. The fields of the record are read
///   through the hidden parameter; the arrays have no formatter, and the
///   hint has the bytes -- of the first elements of the array, and of the
///   reference a dynamic array is.
/// </summary>
procedure TResultTests.DoTestStructs(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Triple', 'Far', 'Items', 'Fixed']);
  try
    WaitForMarker(Debugger, 'Triple');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, IntBytes(ResultSeed + 4, 4) + IntBytes(ResultSeed + 5, 4));
    Expect(Debugger, 'Result', 'record TRsTriple (use .FieldName to inspect fields)');
    Expect(Debugger, 'Result.RsA', IntToStr(ResultSeed + 4), 'int');
    Expect(Debugger, 'Result.RsB', IntToStr(ResultSeed + 5), 'int');
    Expect(Debugger, 'Result.RsC', IntToStr(ResultSeed + 6), 'int');
    ExpectNoMismatch('RsTriple');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Far');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    Expect(Debugger, 'Result', FarText(ResultSeed), 'set');
    ExpectNoMismatch('RsFar');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Items');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    ExpectHint(Debugger, 'Result', 'Result could not be auto-typed', 'Resolved bytes (LE): ');
    ExpectNoMismatch('RsItems');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Fixed');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, IntBytes(ResultSeed + 10, 4) + IntBytes(ResultSeed + 11, 4));
    ExpectHint(Debugger, 'Result', 'Result could not be auto-typed',
      'Resolved bytes (LE): ' + HexText(IntBytes(ResultSeed + 10, 4) + IntBytes(ResultSeed + 11, 4)) +
      ' at address');
    ExpectNoMismatch('RsFixed');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: where the hidden parameter is. Behind three parameters, which
///   leaves no register for it in a 32-bit program; behind the Self of a
///   method, and behind Self and two parameters; in a nested function,
///   next to the frame of the routine around it. The declared parameters
///   are read as before.
/// </summary>
procedure TResultTests.DoTestPlaces(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Three', 'MethodName', 'MethodDescribe', 'Nested']);
  try
    WaitForMarker(Debugger, 'Three');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    ExpectLocal(Locals, 'AFirst', False, IntBytes(ResultSeed, 4));
    ExpectLocal(Locals, 'ASecond', False, IntBytes(1, 4));
    ExpectLocal(Locals, 'AThird', False, IntBytes(2, 4));
    Expect(Debugger, 'Result', 'three' + IntToStr(ResultSeed + 3), 'string');
    Expect(Debugger, 'AThird', '2', 'int');
    ExpectNoMismatch('RsThree');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'MethodName');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    ExpectLocal(Locals, 'Self', False, nil);
    Expect(Debugger, 'Result', 'host' + IntToStr(ResultSeed + 14), 'string');
    Expect(Debugger, 'Self.FRsBase', IntToStr(ResultSeed + 14), 'int');
    Expect(Debugger, 'FRsBase', IntToStr(ResultSeed + 14), 'int');
    ExpectNoMismatch('TRsHost.Name');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'MethodDescribe');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    ExpectLocal(Locals, 'Self', False, nil);
    ExpectLocal(Locals, 'AFirst', False, IntBytes(4, 4));
    ExpectLocal(Locals, 'ASecond', False, IntBytes(5, 4));
    Expect(Debugger, 'Result', 'desc' + IntToStr(ResultSeed + 14 + 4 + 5), 'string');
    Expect(Debugger, 'Self.FRsBase', IntToStr(ResultSeed + 14), 'int');
    ExpectNoMismatch('TRsHost.Describe');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Nested');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    ExpectLocal(Locals, 'AAdd', False, IntBytes(3, 4));
    Expect(Debugger, 'Result', 'inner' + IntToStr(ResultSeed + 20 + 3), 'string');
    Expect(Debugger, 'AAdd', '3', 'int');
    ExpectNoMismatch('Inner of RsOuter');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Live: a record of eight bytes, which has a hidden parameter in a
///   32-bit program and is a local in a 64-bit one, read the same either
///   way; the record a class method returns; and an Integer, whose Result
///   is a local and nothing to read through.
/// </summary>
procedure TResultTests.DoTestOthers(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Pair', 'ClassMethod', 'Plain', 'Safe']);
  try
    WaitForMarker(Debugger, 'Pair');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', not AUse64Bit, IntBytes(ResultSeed + 30, 4) + IntBytes(ResultSeed + 31, 4));
    Expect(Debugger, 'Result', 'record TRsPair (use .FieldName to inspect fields)');
    Expect(Debugger, 'Result.RsLow', IntToStr(ResultSeed + 30), 'int');
    Expect(Debugger, 'Result.RsHigh', IntToStr(ResultSeed + 31), 'int');
    ExpectNoMismatch('RsPair');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ClassMethod');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, IntBytes(ResultSeed + 60, 4) + IntBytes(ResultSeed + 61, 4));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(ResultSeed, 4));
    Expect(Debugger, 'Result.RsA', IntToStr(ResultSeed + 60), 'int');
    Expect(Debugger, 'Result.RsC', IntToStr(ResultSeed + 62), 'int');
    ExpectNoMismatch('TRsHost.Make');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Plain');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', False, IntBytes(ResultSeed + 40, 4));
    Expect(Debugger, 'Result', IntToStr(ResultSeed + 40), 'int');
    ExpectNoMismatch('RsPlain');

    // A safecall function hands its caller the code of an error; the
    // Integer goes through a hidden parameter.
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Safe');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, IntBytes(ResultSeed + 100, 4));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(ResultSeed, 4));
    Expect(Debugger, 'Result', IntToStr(ResultSeed + 100), 'int');
    Expect(Debugger, 'ASeed', IntToStr(ResultSeed), 'int');
    ExpectNoMismatch('RsSafe');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The offset reported for a parameter that is in a frame slot leads
///   from the frame pointer to that slot: the slot holds the first bytes
///   of the value or, for a parameter passed by reference, the address of
///   the value. (The offset is not the one of the record, which counts
///   from the top of the routine's locals: the frame pointer of a 64-bit
///   routine is at their bottom.)
/// </summary>
procedure TResultTests.ExpectSlot(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>; const AName: String;
  AHoldsReference: Boolean);
const
  ValueBytes = 4;
var
  InSlot: TBytes;
  Wanted: TBytes;
begin
  for var L: TLocalVar in ALocals do
  begin
    if not SameText(L.Name, AName) then Continue;
    if AHoldsReference then
    begin
      SetLength(Wanted, SizeOf(Pointer));
      Move(L.ValueAddress, Wanted[0], SizeOf(Pointer));
    end
    else
      Wanted := Copy(L.RawBytes, 0, ValueBytes);
    InSlot := ADebugger.ReadProcessMemory(
      Pointer(NativeInt(ADebugger.GetRegisters(ADebugger.LastThreadHit).Ebp) + L.BpOffset), Length(Wanted));
    if (Length(Wanted) = 0) or (Length(InSlot) <> Length(Wanted)) or
       not CompareMem(@InSlot[0], @Wanted[0], Length(Wanted)) then
      FMismatches.Add(Format('%s: the slot at offset %d does not hold it', [AName, L.BpOffset]));
    Exit;
  end;
  FMismatches.Add(Format('%s: not among the locals', [AName]));
end;

/// <summary>
///   Live: functions compiled with optimisation, whose hidden parameter
///   is in a register -- one the routine moved it to because it calls
///   others, and, in the two that call nothing, the one it arrived in:
///   behind the declared parameter in a 32-bit program, in front of it in
///   a 64-bit one, and behind Self in both. The pause is on the line that
///   assigns the third field.
/// </summary>
procedure TResultTests.DoTestRegisters(AUse64Bit, AUseTd32: Boolean);
const
  // The arguments RsCallOthers passes to RsNarrow.
  NarrowByte = (ResultSeed + 100) and $FF;
  NarrowWord = ResultSeed + 5000;
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Optimized', 'Leaf', 'MethodLeaf', 'Narrow']);
  try
    WaitForMarker(Debugger, 'Optimized');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, nil);
    // All eight bytes: the four of the Integer, and nothing of what
    // stands behind it in its slot.
    ExpectLocal(Locals, 'ASeed', False, IntBytes(ResultSeed, 8));
    Expect(Debugger, 'Result',
      'opt' + IntToStr(ResultSeed + 1) + IntToStr(ResultSeed + 2) + IntToStr(ResultSeed + 3), 'string');
    Expect(Debugger, 'ASeed', IntToStr(ResultSeed), 'int');
    // 64-bit: the routine keeps both in slots of its own, and the offset
    // reported for each leads from the frame pointer to that slot.
    if AUse64Bit then
    begin
      ExpectSlot(Debugger, Locals, 'ASeed', False);
      ExpectSlot(Debugger, Locals, 'Result', True);
    end;
    ExpectNoMismatch('RsOptimized');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Leaf');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, IntBytes(ResultSeed + 70, 4) + IntBytes(ResultSeed + 71, 4));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(ResultSeed, 4));
    Expect(Debugger, 'Result.RsA', IntToStr(ResultSeed + 70), 'int');
    Expect(Debugger, 'Result.RsB', IntToStr(ResultSeed + 71), 'int');
    Expect(Debugger, 'ASeed', IntToStr(ResultSeed), 'int');
    ExpectNoMismatch('RsLeaf');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'MethodLeaf');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'Result', True, IntBytes(ResultSeed + 80, 4) + IntBytes(ResultSeed + 81, 4));
    ExpectLocal(Locals, 'Self', False, nil);
    Expect(Debugger, 'Result.RsA', IntToStr(ResultSeed + 80), 'int');
    Expect(Debugger, 'Result.RsB', IntToStr(ResultSeed + 81), 'int');
    Expect(Debugger, 'Self.FRsBase', IntToStr(ResultSeed), 'int');
    ExpectNoMismatch('TRsHost.Corner');

    // Parameters narrower than a register: each is as wide as its type,
    // whatever stands beside it in the register or the slot.
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Narrow');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AByte', False, IntBytes(NarrowByte, 8));
    ExpectLocal(Locals, 'AWord', False, IntBytes(NarrowWord, 8));
    ExpectLocal(Locals, 'ACount', True, IntBytes(ResultSeed + 300 + NarrowByte, 4));
    ExpectLocal(Locals, 'Result', True, nil);
    Expect(Debugger, 'AByte', IntToStr(NarrowByte));
    Expect(Debugger, 'AWord', IntToStr(NarrowWord));
    Expect(Debugger, 'ACount', IntToStr(ResultSeed + 300 + NarrowByte), 'int');
    Expect(Debugger, 'Result',
      'narrow' + IntToStr(NarrowByte + NarrowWord + 1) + IntToStr(NarrowByte + NarrowWord + 2), 'string');
    if AUse64Bit then
    begin
      ExpectSlot(Debugger, Locals, 'ACount', True);
      ExpectSlot(Debugger, Locals, 'Result', True);
    end;
    ExpectNoMismatch('RsNarrow');
  finally
    Debugger.Free;
  end;
end;

procedure TResultTests.TestRecords32;
begin
  DoTestRecords(False);
end;

procedure TResultTests.TestBehindText32;
begin
  DoTestBehindText(False, True);
end;

procedure TResultTests.TestBehindTextRsmOnly32;
begin
  DoTestBehindText(False, False);
end;

procedure TResultTests.TestOddSize32;
begin
  DoTestOddSize(False, True);
end;

procedure TResultTests.TestOddSizeRsmOnly32;
begin
  DoTestOddSize(False, False);
end;

procedure TResultTests.TestTexts32;
begin
  DoTestTexts(False, True);
end;

procedure TResultTests.TestTextsRsmOnly32;
begin
  DoTestTexts(False, False);
end;

procedure TResultTests.TestStructs32;
begin
  DoTestStructs(False, True);
end;

procedure TResultTests.TestStructsRsmOnly32;
begin
  DoTestStructs(False, False);
end;

procedure TResultTests.TestPlaces32;
begin
  DoTestPlaces(False, True);
end;

procedure TResultTests.TestPlacesRsmOnly32;
begin
  DoTestPlaces(False, False);
end;

procedure TResultTests.TestOthers32;
begin
  DoTestOthers(False, True);
end;

procedure TResultTests.TestOthersRsmOnly32;
begin
  DoTestOthers(False, False);
end;

procedure TResultTests.TestRegisters32;
begin
  DoTestRegisters(False, True);
end;

procedure TResultTests.TestRegistersRsmOnly32;
begin
  DoTestRegisters(False, False);
end;

{$IFDEF CPUX64}
procedure TResultTests.TestRecords64;
begin
  DoTestRecords(True);
end;

procedure TResultTests.TestBehindText64;
begin
  DoTestBehindText(True, True);
end;

procedure TResultTests.TestBehindTextRsmOnly64;
begin
  DoTestBehindText(True, False);
end;

procedure TResultTests.TestOddSize64;
begin
  DoTestOddSize(True, True);
end;

procedure TResultTests.TestOddSizeRsmOnly64;
begin
  DoTestOddSize(True, False);
end;

procedure TResultTests.TestTexts64;
begin
  DoTestTexts(True, True);
end;

procedure TResultTests.TestTextsRsmOnly64;
begin
  DoTestTexts(True, False);
end;

procedure TResultTests.TestStructs64;
begin
  DoTestStructs(True, True);
end;

procedure TResultTests.TestStructsRsmOnly64;
begin
  DoTestStructs(True, False);
end;

procedure TResultTests.TestPlaces64;
begin
  DoTestPlaces(True, True);
end;

procedure TResultTests.TestPlacesRsmOnly64;
begin
  DoTestPlaces(True, False);
end;

procedure TResultTests.TestOthers64;
begin
  DoTestOthers(True, True);
end;

procedure TResultTests.TestOthersRsmOnly64;
begin
  DoTestOthers(True, False);
end;

procedure TResultTests.TestRegisters64;
begin
  DoTestRegisters(True, True);
end;

procedure TResultTests.TestRegistersRsmOnly64;
begin
  DoTestRegisters(True, False);
end;
{$ENDIF}

{ TParamSlotTests }

function TParamSlotTests.FixtureFile: String;
begin
  Result := ParamSlotsUnit + '.pas';
end;

function TParamSlotTests.MarkerPrefix: String;
begin
  Result := 'PS-BP';
end;

procedure TParamSlotTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TParamSlotTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

/// <summary>
///   Notes a mismatch unless the local AName of ALocals is reported with
///   the offset AOffset.
/// </summary>
procedure TParamSlotTests.ExpectOffset(const ALocals: TArray<TLocalVar>; const AName: String; AOffset: Integer);
begin
  for var L: TLocalVar in ALocals do
    if SameText(L.Name, AName) then
    begin
      if L.BpOffset <> AOffset then
        FMismatches.Add(Format('%s: offset expected %d, is %d', [AName, AOffset, L.BpOffset]));
      Exit;
    end;
  FMismatches.Add(Format('%s: not among the locals', [AName]));
end;

/// <summary>
///   Notes a mismatch unless the stack trace of the paused thread names
///   the routine ACaller as the caller of the paused one.
/// </summary>
procedure TParamSlotTests.ExpectCaller(ADebugger: TDebugger; const ACaller: String);
begin
  ExpectCallers(ADebugger, [ACaller]);
end;

/// <summary>
///   Notes a mismatch unless the stack trace names, behind the routine
///   the thread is paused in, the routines ACallers in this order and
///   behind them, with nothing but routines by name in between, the main
///   block of the program, which calls the probe. The 64-bit trace ends
///   with the one frame outside the image that called the program.
/// </summary>
procedure TParamSlotTests.ExpectCallers(ADebugger: TDebugger; const ACallers: array of String);
const
  ProgramUnit = 'DebugTarget';
var
  Listed: String;
  Stack : TArray<TStackFrame>;
begin
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Listed := '';
  for var F: TStackFrame in Stack do
    Listed := Listed + ' <' + F.UnitName + '|' + F.ProcedureName + '>';
  for var I: Integer := 0 to High(ACallers) do
    if (Length(Stack) < I + 2) or not Stack[I + 1].ProcedureName.EndsWith(ACallers[I], True) then
    begin
      FMismatches.Add(Format('caller %d expected %s, stack trace:%s', [I + 1, ACallers[I], Listed]));
      Exit;
    end;
  for var I: Integer := Length(ACallers) + 1 to High(Stack) do
    if Stack[I].ProcedureName = '' then
      Break
    else if SameText(Stack[I].UnitName, ProgramUnit) then
    begin
      if FUse64Bit and ((I <> High(Stack) - 1) or (Stack[I + 1].UnitName <> '')) then
        FMismatches.Add(Format('expected one frame outside the image behind the program, stack trace:%s',
          [Listed]));
      Exit;
    end;
  FMismatches.Add(Format('no frame of the program behind the callers, stack trace:%s', [Listed]));
end;

/// <summary>
///   Win64: notes a mismatch unless the offset reported for the local
///   AName leads to AValue when it is added to the bottom of the frame --
///   RBP in a routine that sets it, RSP in one that does not
///   (AFromStackPointer).
/// </summary>
procedure TParamSlotTests.ExpectAtReportedOffset(ADebugger: TDebugger; const ALocals: TArray<TLocalVar>;
  const AName: String; AFromStackPointer: Boolean; const AValue: TBytes);
var
  Bottom: UIntPtr;
  Bytes : TBytes;
  Regs  : TRegisters;
begin
  Regs := ADebugger.GetRegisters(ADebugger.LastThreadHit);
  if AFromStackPointer then
    Bottom := Regs.Esp
  else
    Bottom := Regs.Ebp;
  for var L: TLocalVar in ALocals do
    if SameText(L.Name, AName) then
    begin
      Bytes := ADebugger.ReadProcessMemory(Pointer(Bottom + UIntPtr(NativeInt(L.BpOffset))), Length(AValue));
      if (Length(Bytes) <> Length(AValue)) or not CompareMem(@Bytes[0], @AValue[0], Length(AValue)) then
        FMismatches.Add(Format('%s: the reported offset %d does not lead to the value', [AName, L.BpOffset]));
      Exit;
    end;
  FMismatches.Add(Format('%s: not among the locals', [AName]));
end;

/// <summary>
///   Notes a mismatch unless the local AName of ALocals is listed
///   without a value.
/// </summary>
procedure TParamSlotTests.ExpectNoValue(const ALocals: TArray<TLocalVar>; const AName: String);
begin
  for var L: TLocalVar in ALocals do
    if SameText(L.Name, AName) then
    begin
      if Length(L.RawBytes) > 0 then
        FMismatches.Add(Format('%s: expected no value, has %d bytes', [AName, Length(L.RawBytes)]));
      Exit;
    end;
  FMismatches.Add(Format('%s: not among the locals', [AName]));
end;

/// <summary>
///   Puts the routine in front of the mismatches noted since the last
///   call, so that one session reports those of all its routines.
/// </summary>
procedure TParamSlotTests.NoteRoutine(const ARoutine: String);
begin
  while FNoted < FMismatches.Count do
  begin
    FMismatches[FNoted] := ARoutine + '.' + FMismatches[FNoted];
    Inc(FNoted);
  end;
end;

/// <summary>
///   The records of the fixture's parameters: each names its slot.
///   <para>Win32: the Double a caller pushes has, in a routine that takes
///   its address, the form of a parameter the routine stored itself
///   (memory with bit $040) and the offset of the pushed slot, +8; the
///   Integer behind it a slot below EBP. A record passed by value is
///   recorded as the copy: not by reference, as large as the record, in
///   a slot of the routine. In the routine without a frame the two
///   stored parameters have the offsets 0 and 4, counted from ESP, and
///   the third a register. Where such a routine keeps more values than
///   the other registers hold, one of them is in register 6, EBP.</para>
///   <para>Win64: the home slots in the order of the declaration, +16
///   and +24, and the copies of the records in slots of the routine. A
///   routine without a frame pointer names the home slots by the same
///   offsets; where it keeps a parameter in a slot of its own instead,
///   the record has a negative offset and not the bit $040.</para>
/// </summary>
procedure TParamSlotTests.DoTestRecords(AUse64Bit: Boolean);
const
  // Set on what a routine stores itself; not decoded (§6.60).
  StoredByRoutine = $040;
var
  Reader : TRsmReader;
  UnitIdx: Integer;

  function Param(const ARoutine, AName: String; out ALocal: TRsmLocal): Boolean;
  var
    Proc: TRsmProc;
  begin
    for var P: Integer := 0 to Reader.Procs.Count - 1 do
    begin
      Proc := Reader.Procs[P];
      if (Proc.SourceFileIdx <> UnitIdx) or not SameText(Proc.Name, ARoutine) then Continue;
      for var K: Integer := 0 to Proc.Locals.Count - 1 do
        if SameText(Proc.Locals[K].Name, AName) then
        begin
          ALocal := Proc.Locals[K];
          Exit(True);
        end;
    end;
    FMismatches.Add(Format('%s.%s: no such parameter in %s', [ARoutine, AName, ParamSlotsUnit]));
    Result := False;
  end;

  procedure ExpectSlot(const ARoutine, AName: String; AOffset: Integer);
  var
    L: TRsmLocal;
  begin
    if not Param(ARoutine, AName, L) then Exit;
    if ((L.Form and TRsmLocalForm.IN_MEMORY) = 0) or ((L.Form and StoredByRoutine) = 0) or
       (L.Kind <> lkRegister) or L.ByReference or (L.BpOffset <> AOffset) then
      FMismatches.Add(Format('%s.%s: form $%.3x, kind %d, by reference %s, offset %d (expected %d)',
        [ARoutine, AName, L.Form, Ord(L.Kind), BoolToStr(L.ByReference, True), L.BpOffset, AOffset]));
  end;

  procedure ExpectOwnSlot(const ARoutine, AName: String; ASize: UInt32);
  var
    L   : TRsmLocal;
    Size: UInt32;
  begin
    if not Param(ARoutine, AName, L) then Exit;
    Size := Reader.TypeSizeOf(UnitIdx, L.TypeIdx);
    if ((L.Form and TRsmLocalForm.IN_MEMORY) = 0) or (L.Kind <> lkRegister) or L.ByReference or
       (L.BpOffset >= 0) or (Size <> ASize) then
      FMismatches.Add(Format('%s.%s: form $%.3x, kind %d, by reference %s, offset %d, a type of %d bytes ' +
        '(expected %d)', [ARoutine, AName, L.Form, Ord(L.Kind), BoolToStr(L.ByReference, True), L.BpOffset,
        Size, ASize]));
  end;

  procedure ExpectRegister(const ARoutine, AName: String);
  var
    L: TRsmLocal;
  begin
    if not Param(ARoutine, AName, L) then Exit;
    if ((L.Form and TRsmLocalForm.IN_REGISTER) = 0) or (L.Kind <> lkRegister) then
      FMismatches.Add(Format('%s.%s: form $%.3x, kind %d', [ARoutine, AName, L.Form, Ord(L.Kind)]));
  end;

  procedure ExpectRegisterNumber(const ARoutine, AName: String; ANumber: Byte);
  var
    L: TRsmLocal;
  begin
    if not Param(ARoutine, AName, L) then Exit;
    if ((L.Form and TRsmLocalForm.IN_REGISTER) = 0) or (L.CpuRegIndex <> ANumber) then
      FMismatches.Add(Format('%s.%s: form $%.3x, register %d (expected %d)',
        [ARoutine, AName, L.Form, L.CpuRegIndex, ANumber]));
  end;

const
  // The slot a 32-bit caller pushes its last argument to: behind the
  // saved EBP and the return address.
  Win32LastPushed = 8;
  // The number the 32-bit records have for EBP.
  Win32Ebp        = 6;
  // The home slots of the first two arguments of a 64-bit routine.
  Win64FirstHome  = 16;
  Win64SecondHome = 24;
begin
  FUse64Bit := AUse64Bit;
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ExePath(AUse64Bit));
    UnitIdx := Reader.Scanner.FindSourceFileByUnitName(ParamSlotsUnit);
    Assert.IsTrue(UnitIdx >= 0, 'unit ' + ParamSlotsUnit);

    if AUse64Bit then
    begin
      ExpectSlot('PsAddressed', 'AValue', Win64FirstHome);
      ExpectSlot('PsAddressed', 'ASeed', Win64SecondHome);
      ExpectSlot('PsAddressedOpt', 'AValue', Win64FirstHome);
      ExpectSlot('PsEmptyFirst', 'ATwin', Win64FirstHome);
      ExpectSlot('PsCopied', 'ASeed', Win64SecondHome);
      ExpectSlot('PsFrameless', 'ASeed', Win64SecondHome);
      ExpectSlot('PsFrameless', 'AStep', Win64SecondHome + SizeOf(Int64));
      ExpectOwnSlot('PsFramelessMany', 'AOne', SizeOf(Integer));
      ExpectOwnSlot('PsFramelessMany', 'ATwo', SizeOf(Integer));
    end
    else
    begin
      ExpectSlot('PsAddressed', 'AValue', Win32LastPushed);
      ExpectOwnSlot('PsAddressed', 'ASeed', SizeOf(Integer));
      ExpectSlot('PsAddressedOpt', 'AValue', Win32LastPushed);
      ExpectOwnSlot('PsEmptyFirst', 'ATwin', SizeOf(Integer));
      ExpectOwnSlot('PsCopied', 'ASeed', SizeOf(Integer));
      ExpectRegister('PsFrameless', 'ASkip');
      ExpectSlot('PsFrameless', 'ASeed', 0);
      ExpectSlot('PsFrameless', 'AStep', SizeOf(Integer));
      ExpectRegisterNumber('PsFramelessMany', 'LFour', Win32Ebp);
      ExpectSlot('PsFramelessThree', 'AOne', 0);
      ExpectSlot('PsFramelessThree', 'ATwo', SizeOf(Integer));
      ExpectSlot('PsFramelessThree', 'AThree', Win32LastPushed);
    end;
    ExpectRegister('PsAddressedOpt', 'ASeed');
    ExpectOwnSlot('PsCopied', 'ASpan', SizeOf(Int64));
    ExpectOwnSlot('PsCopiedWide', 'AWide', 6 * SizeOf(Integer));
    ExpectOwnSlot('PsCopiedOpt', 'ASpan', SizeOf(Int64));
    ExpectOwnSlot('PsCopiedWideOpt', 'AWide', 6 * SizeOf(Integer));
  finally
    Reader.Free;
  end;
  ExpectNoMismatch(ParamSlotsUnit);
end;

/// <summary>
///   Live: parameters that are in the slot their record names, where the
///   count of the register parameters in front of them is another one
///   than the records suggest. A Double whose address the routine takes
///   is pushed by a 32-bit caller and takes no register, so the Integer
///   behind it is the first register parameter; a record without fields
///   takes none either. A record passed by value is worked on in a copy
///   of the routine's own: the bytes are those of the copy, which the
///   routine has changed, not those of the caller's record.
/// </summary>
procedure TParamSlotTests.DoTestSlots(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['Addressed', 'EmptyFirst', 'Copied', 'CopiedWide']);
  try
    WaitForMarker(Debugger, 'Addressed');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AValue', False, DoubleBytes(SlotSeed + 21));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    // The offset reported is the one of the record: the slot the 32-bit
    // caller pushed its last argument to.
    if not AUse64Bit then
      ExpectOffset(Locals, 'AValue', 8)
    else
      // Win64: the displacement of the home slot from the frame pointer.
      ExpectAtReportedOffset(Debugger, Locals, 'ASeed', False, IntBytes(SlotSeed, 4));
    Expect(Debugger, 'AValue', DoubleText(SlotSeed + 21));
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsAddressed');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'EmptyFirst');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ATwin', False, IntBytes(SlotSeed + 30, 8));
    Expect(Debugger, 'ATwin', IntToStr(SlotSeed + 30), 'int');
    NoteRoutine('PsEmptyFirst');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'Copied');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASpan', False, IntBytes(SlotSeed + 1000 + SlotSeed, 8));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed), 'int');
    NoteRoutine('PsCopied');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'CopiedWide');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AWide', False, IntBytes(SlotSeed + 1 + SlotSeed, 4) + IntBytes(SlotSeed + 2, 4));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed), 'int');
    NoteRoutine('PsCopiedWide');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('ParamSlotsProbe');
end;

/// <summary>
///   Live: the same parameters in routines compiled with optimisation,
///   where the Integer behind them is kept in a register -- and, as the
///   guard, the shape that was read before: an Int64 the routine changes
///   in place, pushed by a 32-bit caller, in front of a Boolean.
/// </summary>
procedure TParamSlotTests.DoTestOptimized(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['Modified', 'AddressedOpt', 'CopiedOpt', 'CopiedWideOpt']);
  try
    WaitForMarker(Debugger, 'Modified');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AValue', False, IntBytes(-(SlotSeed + 10), 8));
    ExpectLocal(Locals, 'AFlag', False, IntBytes(1, 8));
    Expect(Debugger, 'AValue', IntToStr(-(SlotSeed + 10)));
    NoteRoutine('PsModified');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'AddressedOpt');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AValue', False, DoubleBytes(SlotSeed + 51));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    Expect(Debugger, 'AValue', DoubleText(SlotSeed + 51));
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed), 'int');
    NoteRoutine('PsAddressedOpt');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'CopiedOpt');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASpan', False, IntBytes(SlotSeed + 1000 + SlotSeed, 8));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    NoteRoutine('PsCopiedOpt');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'CopiedWideOpt');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AWide', False, IntBytes(SlotSeed + 1 + SlotSeed, 4) + IntBytes(SlotSeed + 2, 4));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    NoteRoutine('PsCopiedWideOpt');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('ParamSlotsProbe');
end;

/// <summary>
///   Live: routines without a frame pointer, whose parameters are in
///   slots because the routine takes their address. Win32: the offsets of
///   the records count from ESP there. The first routine makes room for
///   two slots by moving ESP, the second for one slot with a push -- a
///   routine has a frame only when it sets EBP. Win64: the routines save
///   two registers and allocate, and do not set RBP; the home slots of
///   the parameters, a local and a parameter the caller passes on the
///   stack are found from RSP, and the caller in the stack trace as well.
///   The routine with five parameters has a frame on Win32, where two of
///   them are pushed.
/// </summary>
procedure TParamSlotTests.DoTestFrameless(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['Frameless', 'FramelessOne', 'FramelessLocal', 'FramelessFive']);
  try
    WaitForMarker(Debugger, 'Frameless');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASkip', False, IntBytes(SlotSeed + 60, 8));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed + 1, 8));
    ExpectLocal(Locals, 'AStep', False, IntBytes(SlotSeed + 71, 8));
    if not AUse64Bit then
    begin
      // Counted from ESP, like the locals of a routine without a frame.
      ExpectOffset(Locals, 'ASeed', 0);
      ExpectOffset(Locals, 'AStep', SizeOf(Integer));
    end
    else
    begin
      // Win64: the displacement from RSP, which is the bottom of the
      // frame of a routine that sets no frame pointer.
      ExpectAtReportedOffset(Debugger, Locals, 'ASeed', True, IntBytes(SlotSeed + 1, 4));
      ExpectAtReportedOffset(Debugger, Locals, 'AStep', True, IntBytes(SlotSeed + 71, 4));
    end;
    Expect(Debugger, 'ASkip', IntToStr(SlotSeed + 60), 'int');
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed + 1), 'int');
    Expect(Debugger, 'AStep', IntToStr(SlotSeed + 71), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFrameless');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'FramelessOne');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASkip', False, IntBytes(SlotSeed + 90, 8));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed + 1, 8));
    Expect(Debugger, 'ASkip', IntToStr(SlotSeed + 90), 'int');
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed + 1), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessOne');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'FramelessLocal');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASkip', False, IntBytes(SlotSeed + 100, 8));
    ExpectLocal(Locals, 'LMid', False, IntBytes(SlotSeed + 6, 4));
    Expect(Debugger, 'ASkip', IntToStr(SlotSeed + 100), 'int');
    Expect(Debugger, 'LMid', IntToStr(SlotSeed + 6), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessLocal');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'FramelessFive');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AOne', False, IntBytes(SlotSeed + 110, 8));
    ExpectLocal(Locals, 'ATwo', False, IntBytes(SlotSeed + 121, 8));
    ExpectLocal(Locals, 'AThree', False, IntBytes(SlotSeed + 130, 8));
    ExpectLocal(Locals, 'AFour', False, IntBytes(SlotSeed + 140, 4));
    ExpectLocal(Locals, 'AFive', False, IntBytes(SlotSeed + 150, 4));
    if AUse64Bit then
      // The same for a parameter the caller put on the stack.
      ExpectAtReportedOffset(Debugger, Locals, 'AFive', True, IntBytes(SlotSeed + 150, 4));
    Expect(Debugger, 'AOne', IntToStr(SlotSeed + 110), 'int');
    Expect(Debugger, 'ATwo', IntToStr(SlotSeed + 121), 'int');
    Expect(Debugger, 'AThree', IntToStr(SlotSeed + 130), 'int');
    Expect(Debugger, 'AFour', IntToStr(SlotSeed + 140), 'int');
    Expect(Debugger, 'AFive', IntToStr(SlotSeed + 150), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessFive');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('ParamSlotsProbe');
end;

/// <summary>
///   Live: locals of routines without a frame pointer -- the variables
///   of a routine that keeps more values across a call than registers
///   survive one (the 32-bit compiler uses EBP for one of them), a
///   record, and an array of 256 bytes, for which the prologue allocates
///   with the long form of its instruction. Behind them the parameters
///   of such a routine on its <c>begin</c>.
/// </summary>
procedure TParamSlotTests.DoTestFramelessLocals(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['FramelessMany', 'FramelessNoParam', 'FramelessWide', 'ThreeBegin']);
  try
    WaitForMarker(Debugger, 'FramelessMany');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AOne', False, IntBytes(SlotSeed + 160, 4));
    ExpectLocal(Locals, 'ATwo', False, IntBytes(SlotSeed + 170, 4));
    ExpectLocal(Locals, 'AThree', False, IntBytes(SlotSeed + 180, 4));
    ExpectLocal(Locals, 'LFour', False, IntBytes((SlotSeed + 160) xor (SlotSeed + 170), 4));
    ExpectLocal(Locals, 'LFive', False, IntBytes((SlotSeed + 170) xor (SlotSeed + 180), 4));
    ExpectLocal(Locals, 'LSix', False, IntBytes((SlotSeed + 160) xor (SlotSeed + 180), 4));
    Expect(Debugger, 'AThree', IntToStr(SlotSeed + 180), 'int');
    Expect(Debugger, 'LFour', IntToStr((SlotSeed + 160) xor (SlotSeed + 170)), 'int');
    Expect(Debugger, 'LSix', IntToStr((SlotSeed + 160) xor (SlotSeed + 180)), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessMany');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'FramelessNoParam');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'LSpan', False, IntBytes(SlotSeed + 10, 8));
    Expect(Debugger, 'LSpan.PsTicks', IntToStr(SlotSeed + 10));
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessNoParam');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'FramelessWide');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'LPad', False, IntBytes(SlotSeed + 11, 4));
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessWide');

    // On the `begin` of a routine without a frame that stores its three
    // parameters: they are in the registers of their positions, not yet
    // in the slots their records name -- the third of which has, on
    // Win32, an offset a pushed parameter of a routine with a frame has
    // as well.
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ThreeBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AOne', False, IntBytes(SlotSeed + 210, 8));
    ExpectLocal(Locals, 'ATwo', False, IntBytes(SlotSeed + 220, 8));
    ExpectLocal(Locals, 'AThree', False, IntBytes(SlotSeed + 230, 8));
    Expect(Debugger, 'AOne', IntToStr(SlotSeed + 210), 'int');
    Expect(Debugger, 'AThree', IntToStr(SlotSeed + 230), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessThree');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('ParamSlotsProbe');
end;

/// <summary>
///   Live: routines paused on their <c>begin</c>, which is before their
///   first instruction -- where a step into a routine stops as well. The
///   frame is not built and no parameter is stored or moved yet, so a
///   parameter is where the caller passed it, whatever place its record
///   names: in the register of its position, or in the slot the caller
///   pushed. The position counts the parameters that take a register: a
///   Double a 32-bit caller pushes and a record without fields take
///   none. A Single, Double or Extended of a 64-bit routine arrives in
///   an XMM register and has no value here; a Currency is an integer.
///   The caller in the stack trace is the routine that called.
/// </summary>
procedure TParamSlotTests.DoTestAtBegin(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
  Ratio   : Single;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['AddressedBegin', 'EmptyFirstBegin', 'FiveBegin', 'AtBegin']);
  try
    WaitForMarker(Debugger, 'AddressedBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    if AUse64Bit then
      ExpectNoValue(Locals, 'AValue')
    else
      ExpectLocal(Locals, 'AValue', False, DoubleBytes(SlotSeed + 20));
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsAddressed');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'EmptyFirstBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ATwin', False, IntBytes(SlotSeed + 30, 8));
    Expect(Debugger, 'ATwin', IntToStr(SlotSeed + 30), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsEmptyFirst');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'FiveBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AOne', False, IntBytes(SlotSeed + 110, 8));
    ExpectLocal(Locals, 'ATwo', False, IntBytes(SlotSeed + 120, 8));
    ExpectLocal(Locals, 'AThree', False, IntBytes(SlotSeed + 130, 8));
    ExpectLocal(Locals, 'AFour', False, IntBytes(SlotSeed + 140, 4));
    ExpectLocal(Locals, 'AFive', False, IntBytes(SlotSeed + 150, 4));
    Expect(Debugger, 'ATwo', IntToStr(SlotSeed + 120), 'int');
    Expect(Debugger, 'AFive', IntToStr(SlotSeed + 150), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsFramelessFive');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'AtBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    ExpectLocal(Locals, 'AMoney', False, IntBytes(Int64(SlotSeed + 200) * 10000, 8));
    if AUse64Bit then
    begin
      ExpectNoValue(Locals, 'ARatio');
      ExpectNoValue(Locals, 'AWide');
    end
    else
    begin
      Ratio := SlotSeed + 300;
      ExpectLocal(Locals, 'ARatio', False, IntBytes(PInteger(@Ratio)^, 4));
    end;
    Expect(Debugger, 'ASeed', IntToStr(SlotSeed), 'int');
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsAtBegin');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('ParamSlotsProbe');
end;

/// <summary>
///   Live: on its <c>begin</c>, a Double passed by reference is a
///   pointer in the register of its position, on a 64-bit target as
///   well; a record passed by value takes a register, so the Integer
///   behind it is in the second; an Int64 a 32-bit caller pushes takes
///   none, so the Boolean behind it is in the first.
///   And a routine without a frame that is called by one without a
///   frame: the 64-bit stack trace names both callers; the 32-bit one the
///   routine that called, and not the caller of that (the open point
///   6.57 of the format reference).
/// </summary>
procedure TParamSlotTests.DoTestCallees(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  Locals  : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  FNoted := 0;
  Debugger := StartSession(AUseTd32, ['TouchBegin', 'CopiedBegin', 'ModifiedBegin', 'TouchSpan']);
  try
    WaitForMarker(Debugger, 'TouchBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AValue', True, DoubleBytes(SlotSeed + 20));
    ExpectCallers(Debugger, ['PsAddressed', 'ParamSlotsProbe']);
    NoteRoutine('PsTouch');

    Debugger.RemoveBreakpoint(FixtureFile, MarkerLine('TouchBegin'));
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'CopiedBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'ASeed', False, IntBytes(SlotSeed, 8));
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsCopied');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'ModifiedBegin');
    Locals := Debugger.GetLocals(Debugger.LastThreadHit);
    ExpectLocal(Locals, 'AValue', False, IntBytes(SlotSeed + 10, 8));
    ExpectLocal(Locals, 'AFlag', False, IntBytes(1, 8));
    ExpectCaller(Debugger, 'ParamSlotsProbe');
    NoteRoutine('PsModified');

    Debugger.ResumeExecution;
    WaitForMarker(Debugger, 'TouchSpan');
    if AUse64Bit then
      ExpectCallers(Debugger, ['PsFramelessNoParam', 'ParamSlotsProbe'])
    else
      ExpectCallers(Debugger, ['PsFramelessNoParam']);
    NoteRoutine('PsTouchSpan');
  finally
    Debugger.Free;
  end;
  ExpectNoMismatch('ParamSlotsProbe');
end;

procedure TParamSlotTests.TestRecords32;
begin
  DoTestRecords(False);
end;

procedure TParamSlotTests.TestSlots32;
begin
  DoTestSlots(False, True);
end;

procedure TParamSlotTests.TestSlotsRsmOnly32;
begin
  DoTestSlots(False, False);
end;

procedure TParamSlotTests.TestOptimized32;
begin
  DoTestOptimized(False, True);
end;

procedure TParamSlotTests.TestOptimizedRsmOnly32;
begin
  DoTestOptimized(False, False);
end;

procedure TParamSlotTests.TestFrameless32;
begin
  DoTestFrameless(False, True);
end;

procedure TParamSlotTests.TestFramelessRsmOnly32;
begin
  DoTestFrameless(False, False);
end;

procedure TParamSlotTests.TestFramelessLocals32;
begin
  DoTestFramelessLocals(False, True);
end;

procedure TParamSlotTests.TestFramelessLocalsRsmOnly32;
begin
  DoTestFramelessLocals(False, False);
end;

procedure TParamSlotTests.TestAtBegin32;
begin
  DoTestAtBegin(False, True);
end;

procedure TParamSlotTests.TestAtBeginRsmOnly32;
begin
  DoTestAtBegin(False, False);
end;

procedure TParamSlotTests.TestCallees32;
begin
  DoTestCallees(False, True);
end;

procedure TParamSlotTests.TestCalleesRsmOnly32;
begin
  DoTestCallees(False, False);
end;

{$IFDEF CPUX64}
procedure TParamSlotTests.TestRecords64;
begin
  DoTestRecords(True);
end;

procedure TParamSlotTests.TestSlots64;
begin
  DoTestSlots(True, True);
end;

procedure TParamSlotTests.TestSlotsRsmOnly64;
begin
  DoTestSlots(True, False);
end;

procedure TParamSlotTests.TestOptimized64;
begin
  DoTestOptimized(True, True);
end;

procedure TParamSlotTests.TestOptimizedRsmOnly64;
begin
  DoTestOptimized(True, False);
end;

procedure TParamSlotTests.TestFrameless64;
begin
  DoTestFrameless(True, True);
end;

procedure TParamSlotTests.TestFramelessRsmOnly64;
begin
  DoTestFrameless(True, False);
end;

procedure TParamSlotTests.TestFramelessLocals64;
begin
  DoTestFramelessLocals(True, True);
end;

procedure TParamSlotTests.TestFramelessLocalsRsmOnly64;
begin
  DoTestFramelessLocals(True, False);
end;

procedure TParamSlotTests.TestAtBegin64;
begin
  DoTestAtBegin(True, True);
end;

procedure TParamSlotTests.TestAtBeginRsmOnly64;
begin
  DoTestAtBegin(True, False);
end;

procedure TParamSlotTests.TestCallees64;
begin
  DoTestCallees(True, True);
end;

procedure TParamSlotTests.TestCalleesRsmOnly64;
begin
  DoTestCallees(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRefParamTests);
  TDUnitX.RegisterTestFixture(TResultTests);
  TDUnitX.RegisterTestFixture(TParamSlotTests);

end.
