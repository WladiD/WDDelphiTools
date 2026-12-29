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
// Every value follows from the argument DebugTarget.dpr passes to
// RefParamsProbe and the rules of the fixture, which are repeated here.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader;

type

  [TestFixture]
  TRefParamTests = class
  private
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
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

implementation

const
  FixtureFile    = 'DebugTarget.RefParams.pas';
  FixtureUnit    = 'DebugTarget.RefParams';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to RefParamsProbe.
  Seed           = 517;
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
///   The set the fixture's RpCallStructs passes as AFar, as evaluate
///   writes it: of 100..200 the numbers N with (N + seed) mod 9 = 0, none
///   of which follow one another.
/// </summary>
function FarText: String;
var
  N    : Integer;
  Parts: TStringBuilder;
begin
  Parts := TStringBuilder.Create;
  try
    for N := 100 to 200 do
      if (N + Seed) mod 9 = 0 then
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

procedure TRefParamTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TRefParamTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

function TRefParamTests.ExePath(AUse64Bit: Boolean): String;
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

procedure TRefParamTests.ExpectNoMismatch(const AWhere: String);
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
function TRefParamTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// RP-BP: ' + AMarker;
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
function TRefParamTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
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
procedure TRefParamTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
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
function TRefParamTests.Evaluated(ADebugger: TDebugger; const AName: String; var AType: String;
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
procedure TRefParamTests.Expect(ADebugger: TDebugger; const AName, AExpected: String;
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
procedure TRefParamTests.ExpectAs(ADebugger: TDebugger; const AName, AType, AExpected: String);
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
procedure TRefParamTests.ExpectHint(ADebugger: TDebugger; const AName, AHintStart: String;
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
procedure TRefParamTests.ExpectStart(ADebugger: TDebugger; const AName, AExpectedStart: String);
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
procedure TRefParamTests.ExpectLocal(const ALocals: TArray<TLocalVar>; const AName: String;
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
    Expect(Debugger, 'AFar', FarText, 'set');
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

initialization
  TDUnitX.RegisterTestFixture(TRefParamTests);

end.
