// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Sets;

// How evaluate shows a value of a set type, on the fixture unit
// DebugTarget.Sets: as the elements it has, written as in source --
// [scRed, scBlue..scBlack] --, each by the name or the form its element
// type gives it. The definition of the set type says how many bytes the
// value has and what its element type is; the definition of that type
// says which values there are, and with them which bit is which element.
//
// Which elements a set of the fixture has follows from the argument
// DebugTarget.dpr passes to SetsProbe and the rule of the fixture's
// SeTakes, which Takes repeats here.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.TypeDefs,

  Test.DPT.Rsm.TypeDefs;

type

  [TestFixture]
  TSetTests = class
  private
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
    function  Evaluated(ADebugger: TDebugger; const AName: String; var AType: String; out AHint: String): String;
    function  ExePath(AUse64Bit: Boolean): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectAs(ADebugger: TDebugger; const AName, AType, AExpected: String);
    procedure ExpectHint(ADebugger: TDebugger; const AName, AType, AHintStart: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(const AMarker: String): Integer;
    function  StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
    procedure DoTestDefinitions(AUse64Bit: Boolean);
    procedure DoTestFields(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestUnitVariables(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestLocals(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestParameters(AUse64Bit, AUseTd32: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestSetElementsText;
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
    procedure TestParameters32;
    [Test]
    procedure TestParametersRsmOnly32;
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
    procedure TestParameters64;
    [Test]
    procedure TestParametersRsmOnly64;
{$ENDIF}
  end;

implementation

const
  FixtureFile    = 'DebugTarget.Sets.pas';
  Holder         = 'TSeHolder';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to SetsProbe.
  Seed           = 743;
  ColorNames     : array[0..4] of String = ('scRed', 'scGreen', 'scBlue', 'scYellow', 'scBlack');
  ModeNames      : array[0..2] of String = ('Idle', 'Busy', 'Done');
  AnonNames      : array[0..2] of String = ('saOne', 'saTwo', 'saThree');
  KindNames      : array[0..3] of String = ('okFirst', 'okSecond', 'okThird', 'okFourth');
  OtherColorNames: array[0..2] of String = ('ocCyan', 'ocMagenta', 'ocAmber');

/// <summary>
///   The rule of the fixture's SeTakes: whether a set filled with the seed
///   ASeed has the element with the ordinal value AOrdinal.
/// </summary>
function Takes(ASeed, AOrdinal: Integer): Boolean;
begin
  Result := Odd(ASeed shr (AOrdinal mod 10));
end;

/// <summary>
///   A set of the elements ALow..AHigh that the fixture filled with the
///   seed ASeed, as evaluate writes it: the elements in ascending order
///   between square brackets, three or more in a row as first..last.
///   Written from the elements, not from the bits of a value.
/// </summary>
function SetText(ASeed, ALow, AHigh: Integer; const AName: TFunc<Integer, String>): String;
var
  I    : Integer;
  Last : Integer;
  Parts: TStringBuilder;

  procedure Add(const AText: String);
  begin
    if Parts.Length > 0 then
      Parts.Append(', ');
    Parts.Append(AText);
  end;

begin
  Parts := TStringBuilder.Create;
  try
    I := ALow;
    while I <= AHigh do
    begin
      if not Takes(ASeed, I) then
      begin
        Inc(I);
        Continue;
      end;
      Last := I;
      while (Last < AHigh) and Takes(ASeed, Last + 1) do
        Inc(Last);
      if Last - I >= 2 then
        Add(AName(I) + '..' + AName(Last))
      else
        for var K: Integer := I to Last do
          Add(AName(K));
      I := Last + 1;
    end;
    Result := '[' + Parts.ToString + ']';
  finally
    Parts.Free;
  end;
end;

function ColorName(AOrdinal: Integer): String;
begin
  Result := ColorNames[AOrdinal];
end;

function StepName(AOrdinal: Integer): String;
begin
  Result := Format('st%.2d', [AOrdinal]);
end;

function ModeName(AOrdinal: Integer): String;
begin
  Result := ModeNames[AOrdinal];
end;

function AnonName(AOrdinal: Integer): String;
begin
  Result := AnonNames[AOrdinal];
end;

function KindName(AOrdinal: Integer): String;
begin
  Result := KindNames[AOrdinal];
end;

function OtherColorName(AOrdinal: Integer): String;
begin
  Result := OtherColorNames[AOrdinal];
end;

function NumberName(AOrdinal: Integer): String;
begin
  Result := IntToStr(AOrdinal);
end;

function BoolName(AOrdinal: Integer): String;
begin
  if AOrdinal = 0 then
    Result := 'False'
  else
    Result := 'True';
end;

/// <summary>
///   A character as an element of a set: quoted when it prints, an
///   apostrophe doubled, and by its code otherwise.
/// </summary>
function CharName(AOrdinal: Integer): String;
begin
  if AOrdinal = Ord('''') then
    Result := ''''''''''
  else if (AOrdinal >= 32) and (AOrdinal <= 126) then
    Result := '''' + Char(AOrdinal) + ''''
  else
    Result := '#' + IntToStr(AOrdinal);
end;

{ TSetTests }

procedure TSetTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
end;

procedure TSetTests.TearDownFixture;
begin
  FreeAndNil(FMismatches);
end;

function TSetTests.ExePath(AUse64Bit: Boolean): String;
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

procedure TSetTests.ExpectNoMismatch(const AWhere: String);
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
function TSetTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// SE-BP: ' + AMarker;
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
///   line of each of AMarkers and resumes it from the entry point. The
///   caller owns the debugger. AUseTd32 False makes the session ignore the
///   TD32 information of the fixture, as for an executable built without
///   it.
/// </summary>
function TSetTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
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
procedure TSetTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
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
function TSetTests.Evaluated(ADebugger: TDebugger; const AName: String; var AType: String;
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
///   yields exactly AExpected and says it read a set.
/// </summary>
procedure TSetTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
  Hint  : String;
  Picked: String;
begin
  Picked := '';
  Actual := Evaluated(ADebugger, AName, Picked, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint + '>';
  if Actual <> AExpected then
    FMismatches.Add(Format('%s: expected "%s", got "%s" (as %s)', [AName, AExpected, Actual, Picked]))
  else if not SameText(Picked, 'set') then
    FMismatches.Add(Format('%s: expected to be read as set, was read as %s', [AName, Picked]));
end;

/// <summary>
///   Notes a mismatch unless evaluate AName with the type argument AType
///   yields AExpected, alone or followed by a blank and more.
/// </summary>
procedure TSetTests.ExpectAs(ADebugger: TDebugger; const AName, AType, AExpected: String);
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
///   is declined with a hint that starts with AHintStart.
/// </summary>
procedure TSetTests.ExpectHint(ADebugger: TDebugger; const AName, AType, AHintStart: String);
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
///   The text of a set from its bytes: every bit that is set is an
///   element, the lowest bit of the first byte the one with the first
///   ordinal value; three or more elements in a row are written as
///   first..last, two are not; no bit gives the empty set.
/// </summary>
procedure TSetTests.TestSetElementsText;

  function Text(const ABytes: array of Byte; AFirstOrdinal: Integer): String;
  var
    Bytes: TBytes;
  begin
    SetLength(Bytes, Length(ABytes));
    for var I: Integer := 0 to High(ABytes) do
      Bytes[I] := ABytes[I];
    Result := FormatSetElements(Bytes, AFirstOrdinal,
      function(AOrdinal: Integer): String
      begin
        Result := 'e' + IntToStr(AOrdinal);
      end);
  end;

begin
  Assert.AreEqual('[]', Text([0, 0], 0), 'no bit');
  Assert.AreEqual('[]', Text([], 0), 'no byte');
  Assert.AreEqual('[e0]', Text([$01], 0), 'the lowest bit');
  Assert.AreEqual('[e7]', Text([$80], 0), 'the highest bit of a byte');
  Assert.AreEqual('[e8]', Text([$00, $01], 0), 'the lowest bit of the second byte');
  Assert.AreEqual('[e0, e1]', Text([$03], 0), 'two in a row are listed');
  Assert.AreEqual('[e0..e2]', Text([$07], 0), 'three in a row are a range');
  Assert.AreEqual('[e0, e2..e4, e6, e7]', Text([$DD], 0), 'single, range and pair');
  Assert.AreEqual('[e6..e9]', Text([$C0, $03], 0), 'a range across two bytes');
  Assert.AreEqual('[e0..e15]', Text([$FF, $FF], 0), 'every bit');
  Assert.AreEqual('[e100..e102, e105]', Text([$70, $02], 96), 'a first byte that is not that of the value 0');
end;

/// <summary>
///   What the reader says about the set types of the fixture: the size of
///   a value, the element the first bit stands for, and the element type
///   with the kind of its definition and its lowest and highest value.
///   <para>A set has a bit for every value from the lowest to the highest
///   of its element type, and its first byte is the one the lowest value
///   falls in when the bits are counted from the value 0, eight to a
///   byte: a set of 100..200 starts with the byte of the values 96 to 103
///   and has the 14 bytes up to that of 200. A set is filled up to a
///   size the processor has a register for: three bytes of bits are
///   stored in four, and in a 64-bit program five to seven in eight. A
///   set of 'a'..'z' -- a subrange of Char -- is a set of all 256
///   AnsiChar.</para>
///   <para>That holds for every set of the fixture that is declared under
///   a name, those of the run-time library included
///   (AuditTypeDefinitions). A set constant (const X = [a, b]) has a set
///   type of its own, without a symbol, that has only the bytes its
///   elements need, somewhere within those of the element type -- which
///   byte the first one is, is in the definition alone. A few
///   definitions name no element type: 32 bytes without a symbol.</para>
/// </summary>
procedure TSetTests.DoTestDefinitions(AUse64Bit: Boolean);
var
  R: TRsmReader;

  function StoredSize(ABytes: Int64): Integer;
  begin
    if ABytes = 3 then
      Result := 4
    else if AUse64Bit and (ABytes >= 5) and (ABytes <= 7) then
      Result := 8
    else
      Result := Integer(ABytes);
  end;

  procedure ExpectSet(const AField: String; ASize, AFirstOrdinal: Integer; ATag: Byte; AMin, AMax: Int64);
  var
    Element    : TRsmTypeDef;
    ElementUnit: Integer;
    Info       : TRsmSetTypeInfo;
    M          : TRsmClassMember;
  begin
    if not R.FindClassMember(Holder, AField, M) then
      FMismatches.Add(AField + ': not a field of ' + Holder)
    else if not R.TryGetSetType(M.SourceFileIdx, M.UnitTypeIdx, Info) then
      FMismatches.Add(AField + ': its type is not read as a set')
    else if not R.TryGetTypeDef(Info.ElementSourceFileIdx, Info.ElementTypeIdx, ElementUnit, Element) then
      FMismatches.Add(AField + ': the element type is not followed to its definition')
    else if (Info.Size <> ASize) or (Integer(M.Size) <> ASize) or (Info.FirstOrdinal <> AFirstOrdinal) or
            (Info.ElementTag <> ATag) or (Element.Tag <> ATag) or (Element.MinValue <> AMin) or
            (Element.MaxValue <> AMax) then
      FMismatches.Add(Format('%s: expected %d bytes from the element %d on, elements of the tag $%.2x from %d ' +
        'to %d; got %d bytes (the field: %d) from %d on, $%.2x (the definition: $%.2x), %d to %d', [AField, ASize,
        AFirstOrdinal, ATag, AMin, AMax, Info.Size, M.Size, Info.FirstOrdinal, Info.ElementTag, Element.Tag,
        Element.MinValue, Element.MaxValue]))
    // The rule the sizes and first elements above follow.
    else if (Info.FirstOrdinal <> (AMin div 8) * 8) or (ASize <> StoredSize(AMax div 8 - AMin div 8 + 1)) then
      FMismatches.Add(AField + ': the expectation does not follow the rule of the first and the last byte');
  end;

  // The sets without a symbol among the definitions of the fixture unit
  // whose element type is the enumeration of twenty elements, each as
  // "bytes@first byte".
  function UnnamedSetsOfSteps: String;
  var
    Def     : TRsmTypeDef;
    ElemUnit: Integer;
    Element : TRsmTypeDef;
    U       : Integer;
  begin
    Result := '';
    U := R.Scanner.FindSourceFileByUnitName('DebugTarget.Sets');
    Assert.IsTrue(U >= 0, 'the fixture unit is not in the reader');
    for var N: Integer := 0 to R.Scanner.UnitTypes.TypeDefCount(U) - 1 do
      if R.Scanner.ReadTypeDef(U, R.Scanner.UnitTypes.TypeDefFirstNumber(U) + UInt32(N), Def) and
         (Def.Tag = TRsmTypeDefTag.SET_TYPE) and (Def.Symbol = 0) and
         R.TryGetTypeDef(U, EncodeTypeIndex(Def.RefNumber), ElemUnit, Element) and
         (Element.Tag = TRsmTypeDefTag.ENUMERATION) and (Element.MaxValue = 19) then
        Result := Result + Format(' %d@%d', [Def.Size, Def.FirstByte]);
  end;

var
  Audit: TTypeDefAudit;
  Info : TRsmSetTypeInfo;
  M    : TRsmClassMember;
begin
  R := TRsmReader.Create;
  try
    R.LoadFromFile(ExePath(AUse64Bit));
    // One: the type of the constant SeStepPicks = [st09, st11, st13], the
    // second byte of a TSeSteps alone. The set written in an "in" test
    // ([st16, st18], the third byte) has no definition.
    Assert.AreEqual(' 1@1', UnnamedSetsOfSteps,
      'sets without a symbol whose elements are of TSeStep, as bytes@first byte');
    // Every set of the fixture, those of the run-time library included.
    Audit := AuditTypeDefinitions(R);
    Assert.AreEqual(Audit.Sets, Audit.SetsFollowed + Audit.SetsNoElement,
      'every set that names an element type is followed to the definition of an ordinal type');
    Assert.AreEqual(0, Audit.SetsNoElementOdd,
      'a set without an element type has 32 bytes from the first one on and no symbol');
    Assert.IsTrue(Audit.SetsNamed > 50, Format('only %d sets with a symbol whose element type was followed (of %d)',
      [Audit.SetsNamed, Audit.Sets]));
    Assert.IsTrue(Audit.SetsShort > 30, Format('only %d sets with fewer bytes than their element type spans',
      [Audit.SetsShort]));
    Assert.AreEqual(0, Audit.SetsNamedOffRule + Audit.SetsOutside, Format('sets with a symbol that do not have ' +
      'the bytes from their lowest to their highest element (%d), sets with a byte outside (%d):%s',
      [Audit.SetsNamedOffRule, Audit.SetsOutside, Audit.FirstSetOffRule]));
    Writeln('  ' + Audit.Summary);
    ExpectSet('FSeColors', 1, 0, TRsmTypeDefTag.ENUMERATION, 0, 4);
    ExpectSet('FSeTones', 1, 0, TRsmTypeDefTag.ENUMERATION, 1, 3);
    ExpectSet('FSeSteps', 4, 0, TRsmTypeDefTag.ENUMERATION, 0, 19);
    ExpectSet('FSeModes', 1, 0, TRsmTypeDefTag.ENUMERATION, 0, 2);
    ExpectSet('FSeGaps', 4, 0, TRsmTypeDefTag.ENUMERATION, 2, 17);
    if AUse64Bit then
      ExpectSet('FSeForty', 8, 0, TRsmTypeDefTag.INTEGER_RANGE, 0, 39)
    else
      ExpectSet('FSeForty', 5, 0, TRsmTypeDefTag.INTEGER_RANGE, 0, 39);
    ExpectSet('FSeHighBits', 1, 8, TRsmTypeDefTag.INTEGER_RANGE, 8, 15);
    ExpectSet('FSeFar', 14, 96, TRsmTypeDefTag.INTEGER_RANGE, 100, 200);
    ExpectSet('FSeBytes', 32, 0, TRsmTypeDefTag.INTEGER_RANGE, 0, 255);
    ExpectSet('FSeChars', 32, 0, TRsmTypeDefTag.CHAR_RANGE, 0, 255);
    ExpectSet('FSeLetters', 4, 96, TRsmTypeDefTag.CHAR_RANGE, Ord('a'), Ord('z'));
    ExpectSet('FSeWideLetters', 32, 0, TRsmTypeDefTag.CHAR_RANGE, 0, 255);
    ExpectSet('FSeBools', 1, 0, TRsmTypeDefTag.BOOLEAN_RANGE, 0, 1);
    ExpectSet('FSeAnon', 1, 0, TRsmTypeDefTag.ENUMERATION, 0, 2);
    ExpectSet('FSeKinds', 1, 0, TRsmTypeDefTag.ENUMERATION, 0, 3);
    ExpectSet('FSeOwnKinds', 1, 0, TRsmTypeDefTag.ENUMERATION, 0, 3);
    ExpectSet('FSeOtherColors', 1, 0, TRsmTypeDefTag.ENUMERATION, 0, 2);
    // Leakage guard: a field that is no set.
    if not R.FindClassMember(Holder, 'FSeBefore', M) then
      FMismatches.Add('FSeBefore: not a field of ' + Holder)
    else if R.TryGetSetType(M.SourceFileIdx, M.UnitTypeIdx, Info) then
      FMismatches.Add('FSeBefore: a Byte is read as a set');
    ExpectNoMismatch('the definitions of the set types');
  finally
    R.Free;
  end;
end;

/// <summary>
///   evaluate shows each set field of the holder by its elements, with
///   and without Self: sets of an enumeration, of a subrange of it, of one
///   of three bytes, of a scoped one, and of one with values between its
///   elements (such a value is shown as its number); a set of five bytes,
///   which a 64-bit program stores in eight; sets of numbers and
///   characters whose first byte is not that of the value 0; the sets of
///   256 elements; a set of 'a'..'z'; a set of Boolean, and one with a bit
///   no Boolean stands for (shown as its number); a set type without a
///   name; a set type of another unit and a set of another unit's
///   enumeration; the empty set and the full one; the sets of a record
///   field; a property that reads a set field. A property with a getter
///   is declined: the call does not read a set back.
///   <para>Leakage guards: the other unit's TSeColors is shown with its
///   own elements, not with those of the type of the same name here; the
///   bytes around the sets are read as the numbers they are; a type
///   argument still decides -- "int" on a set field reads its byte as a
///   number --, and "set" on a field that is no set is declined.</para>
/// </summary>
procedure TSetTests.DoTestFields(AUse64Bit, AUseTd32: Boolean);
var
  Asked   : String;
  Debugger: TDebugger;
  Hint    : String;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Check']);
  try
    WaitForMarker(Debugger, 'Check');
    Expect(Debugger, 'Self.FSeColors', SetText(Seed, 0, 4, ColorName));
    // Written out once, so that SetText and the debugger cannot be wrong
    // together.
    Expect(Debugger, 'Self.FSeColors', '[scRed..scBlue]');
    Expect(Debugger, 'Self.FSeEmpty', '[]');
    Expect(Debugger, 'Self.FSeFull', '[scRed..scBlack]');
    Expect(Debugger, 'Self.FSeTones', SetText(Seed + 1, 1, 3, ColorName));
    Expect(Debugger, 'Self.FSeSteps', SetText(Seed + 2, 0, 19, StepName));
    Expect(Debugger, 'Self.FSeModes', SetText(Seed + 3, 0, 2, ModeName));
    Expect(Debugger, 'Self.FSeGaps', '[sgLow, ' + IntToStr(4 + Seed mod 3) + ', sgHigh]');
    Expect(Debugger, 'Self.FSeForty', SetText(Seed + 9, 0, 39, NumberName));
    Expect(Debugger, 'Self.FSeHighBits', SetText(Seed + 4, 8, 15, NumberName));
    Expect(Debugger, 'Self.FSeHighBits', '[9..11, 13, 15]');
    Expect(Debugger, 'Self.FSeFar', SetText(Seed, 100, 200, NumberName));
    Expect(Debugger, 'Self.FSeBytes', SetText(Seed + 5, 0, 255, NumberName));
    Expect(Debugger, 'Self.FSeChars', SetText(Seed + 6, 0, 255, CharName));
    Expect(Debugger, 'Self.FSeLetters', SetText(Seed + 7, Ord('a'), Ord('z'), CharName));
    Expect(Debugger, 'Self.FSeWideLetters', SetText(Seed + 8, Ord('a'), Ord('z'), CharName));
    Expect(Debugger, 'Self.FSeBools', SetText(Seed + 2, 0, 1, BoolName));
    Expect(Debugger, 'Self.FSeBoolsOdd', '[True, 2]');
    Expect(Debugger, 'Self.FSeAnon', SetText(Seed + 4, 0, 2, AnonName));
    Expect(Debugger, 'Self.FSeKinds', SetText(Seed + 2, 0, 3, KindName));
    Expect(Debugger, 'Self.FSeOwnKinds', SetText(Seed + 4, 0, 3, KindName));
    Expect(Debugger, 'Self.FSeOtherColors', SetText(Seed + 4, 0, 2, OtherColorName));
    Expect(Debugger, 'Self.FSeRec.SeColors', SetText(Seed + 4, 0, 4, ColorName));
    Expect(Debugger, 'Self.FSeRec.SeColors', '[scRed, scGreen, scYellow]');
    Expect(Debugger, 'Self.FSeRec.SeFar', SetText(Seed + 1, 100, 200, NumberName));
    Expect(Debugger, 'Self.SeColorsProp', SetText(Seed, 0, 4, ColorName));
    Expect(Debugger, 'FSeColors', SetText(Seed, 0, 4, ColorName));
    Expect(Debugger, 'FSeFar', SetText(Seed, 100, 200, NumberName));
    ExpectAs(Debugger, 'Self.FSeBefore', '', '255');
    ExpectAs(Debugger, 'Self.FSeAfter', '', '255');
    ExpectAs(Debugger, 'Self.FSeRec.SeBefore', '', '255');
    ExpectAs(Debugger, 'Self.FSeRec.SeAfter', '', '255');
    ExpectAs(Debugger, 'Self.FSeColors', 'int', '7 (0x07)');
    ExpectAs(Debugger, 'Self.FSeColors', 'set', '[scRed..scBlue]');
    ExpectHint(Debugger, 'Self.FSeBefore', 'set', 'Self.FSeBefore is not of a set type');
    // The list of type names an unknown one is answered with has "set".
    Asked := 'colors';
    Evaluated(Debugger, 'Self.FSeColors', Asked, Hint);
    if not Hint.StartsWith('Unsupported type "colors".') or not Hint.Contains('set on a variable of a set type') then
      FMismatches.Add('Self.FSeColors as colors: expected the list of type names with "set", got "' + Hint + '"');
    // A getter is called only for a result the call can read back.
    ExpectHint(Debugger, 'Self.SeColorsCalc', '', 'Property "SeColorsCalc" of TSeHolder is read through the getter');
    ExpectNoMismatch('TSeHolder.Check');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The same for unit variables.
/// </summary>
procedure TSetTests.DoTestUnitVariables(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Check']);
  try
    WaitForMarker(Debugger, 'Check');
    Expect(Debugger, 'GSeColors', SetText(Seed + 1, 0, 4, ColorName));
    Expect(Debugger, 'GSeFar', SetText(Seed + 2, 100, 200, NumberName));
    Expect(Debugger, 'GSeKinds', SetText(Seed + 3, 0, 3, KindName));
    ExpectNoMismatch('the unit variables at TSeHolder.Check');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The same for the locals of a routine and the sets of a record local,
///   also when "set" is asked for by name.
/// </summary>
procedure TSetTests.DoTestLocals(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Locals']);
  try
    WaitForMarker(Debugger, 'Locals');
    Expect(Debugger, 'LColors', SetText(Seed + 2, 0, 4, ColorName));
    Expect(Debugger, 'LEmpty', '[]');
    Expect(Debugger, 'LFar', SetText(Seed + 3, 100, 200, NumberName));
    Expect(Debugger, 'LKinds', SetText(Seed + 1, 0, 3, KindName));
    Expect(Debugger, 'LLetters', SetText(Seed + 5, Ord('a'), Ord('z'), CharName));
    Expect(Debugger, 'LChars', SetText(Seed + 9, 0, 255, CharName));
    Expect(Debugger, 'LVar', SetText(Seed + 8, 0, 4, ColorName));
    Expect(Debugger, 'LRec.SeColors', SetText(Seed + 10, 0, 4, ColorName));
    Expect(Debugger, 'LRec.SeFar', SetText(Seed + 7, 100, 200, NumberName));
    ExpectAs(Debugger, 'LRec.SeBefore', '', '255');
    ExpectAs(Debugger, 'LRec.SeAfter', '', '255');
    // "set" asked for by name on a field of a record local: the TD32
    // information walks such a name and has no elements for a set.
    ExpectAs(Debugger, 'LRec.SeColors', 'set', SetText(Seed + 10, 0, 4, ColorName));
    ExpectAs(Debugger, 'LColors', 'set', SetText(Seed + 2, 0, 4, ColorName));
    ExpectHint(Debugger, 'LRec.SeBefore', 'set', 'LRec.SeBefore is not of a set type');
    ExpectNoMismatch('SeLocals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A set parameter that is passed by value in a register is shown by
///   its elements, and so is a var parameter, whose reference is
///   followed. A set too wide for a register that is passed by value or
///   as const is not: it has a reference in its slot as well, but its
///   record does not say so, and that reference is not followed
///   (DPT.Rsm.Format.md §6.101) -- evaluate says so instead of showing
///   the bytes of the reference as elements.
/// </summary>
procedure TSetTests.DoTestParameters(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['Params']);
  try
    WaitForMarker(Debugger, 'Params');
    Expect(Debugger, 'AColors', SetText(Seed + 2, 0, 4, ColorName));
    // Passed by var: read through the reference.
    Expect(Debugger, 'AVar', SetText(Seed + 8, 0, 4, ColorName));
    ExpectHint(Debugger, 'AFar', '', 'AFar is a set of 14 bytes that could not be read');
    ExpectHint(Debugger, 'AChars', '', 'AChars is a set of 32 bytes that could not be read');
    ExpectNoMismatch('SeParams');
  finally
    Debugger.Free;
  end;
end;

procedure TSetTests.TestDefinitions32;
begin
  DoTestDefinitions(False);
end;

procedure TSetTests.TestFields32;
begin
  DoTestFields(False, True);
end;

procedure TSetTests.TestFieldsRsmOnly32;
begin
  DoTestFields(False, False);
end;

procedure TSetTests.TestUnitVariables32;
begin
  DoTestUnitVariables(False, True);
end;

procedure TSetTests.TestUnitVariablesRsmOnly32;
begin
  DoTestUnitVariables(False, False);
end;

procedure TSetTests.TestLocals32;
begin
  DoTestLocals(False, True);
end;

procedure TSetTests.TestLocalsRsmOnly32;
begin
  DoTestLocals(False, False);
end;

procedure TSetTests.TestParameters32;
begin
  DoTestParameters(False, True);
end;

procedure TSetTests.TestParametersRsmOnly32;
begin
  DoTestParameters(False, False);
end;

{$IFDEF CPUX64}
procedure TSetTests.TestDefinitions64;
begin
  DoTestDefinitions(True);
end;

procedure TSetTests.TestFields64;
begin
  DoTestFields(True, True);
end;

procedure TSetTests.TestFieldsRsmOnly64;
begin
  DoTestFields(True, False);
end;

procedure TSetTests.TestUnitVariables64;
begin
  DoTestUnitVariables(True, True);
end;

procedure TSetTests.TestUnitVariablesRsmOnly64;
begin
  DoTestUnitVariables(True, False);
end;

procedure TSetTests.TestLocals64;
begin
  DoTestLocals(True, True);
end;

procedure TSetTests.TestLocalsRsmOnly64;
begin
  DoTestLocals(True, False);
end;

procedure TSetTests.TestParameters64;
begin
  DoTestParameters(True, True);
end;

procedure TSetTests.TestParametersRsmOnly64;
begin
  DoTestParameters(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TSetTests);

end.
