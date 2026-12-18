// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.Closures;

// Pins for anonymous methods and the classes of their captured variables
// (DPT.Rsm.Format.md, "Classes of captured variables").
//
// The compiler moves every variable an anonymous method captures into a
// class named after the routine, with "$ActRec" behind the name. The
// routine keeps an instance in a local named __frame; the body of the
// anonymous method is a method "$N$Body" of the class, so Self is the
// instance there. A captured variable is therefore no local of either
// routine: it is a field, described by a field record whose bytes behind
// the name differ from those of a declared field.
//
// The fixtures DebugTarget.Closures.pas and DebugTarget.Closures.Other.pas
// declare the routines. Breakpoint lines are looked up through the
// "// CL-BP: <name>" marker comments; the expected values follow from the
// seeds DebugTarget.dpr passes to the two probes.
//
// The list of a paused routine's variables (TDebugger.GetLocalsAndCaptured,
// what get_locals answers with) names the captured variables as well: the
// TestList... tests.

interface

uses

  System.Classes,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.UnitTypes;

type

  [TestFixture]
  TRsmClosureTests = class
  private
    FMismatches: TStringList;
    FReader    : TRsmReader;
    FUnitIdx   : Integer;
    FUse64Bit  : Boolean;
    procedure CheckListAgainstLocals(ADebugger: TDebugger; const AList: TArray<TLocalVar>);
    procedure ExpectCapturedCount(const AList: TArray<TLocalVar>; ACount: Integer);
    procedure ExpectListed(const AList: TArray<TLocalVar>; const AName, ACapturedIn, ATypeName: String;
      AValue: Int64; AWidth: Integer);
    procedure ExpectNoPlain(const AList: TArray<TLocalVar>; const ANames: array of String);
    procedure ExpectPlain(const AList: TArray<TLocalVar>; const ANames: array of String);
    function  ListAt(ADebugger: TDebugger; const AMarker: String): TArray<TLocalVar>;
    function  BodyStructs(const AClassName: String): TArray<Integer>;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectMembers(AStructIdx: Integer; const ANames: array of String);
    procedure ExpectMemberType(AStructIdx: Integer; const AField, ATypeName: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  FieldRecordLead(const AField: String): String;
    function  FrameStruct(const ARoutine, AParameter: String): Integer;
    function  HeaderSize(AUse64Bit: Boolean): UInt32;
    procedure LoadFixtureUnit(AUse64Bit: Boolean; const AUnitName: String);
    function  MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
    function  MemberOf(AStructIdx: Integer; const AField: String; out AMember: TRsmClassMember): Boolean;
    function  ResolveExePath(AUse64Bit: Boolean): String;
    function  StartSession(AUse64Bit, AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    function  StructName(AStructIdx: Integer): String;
    function  TryEvaluate(ADebugger: TDebugger; const AName: String): String;
    procedure WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
    procedure DoTestCapturedVariablesAreFields(AUse64Bit: Boolean);
    procedure DoTestFieldRecordLeads(AUse64Bit: Boolean);
    procedure DoTestSameNamedClasses(AUse64Bit: Boolean);
    procedure DoTestSameNamedClassInTwoUnits(AUse64Bit: Boolean);
    procedure DoTestNestedAndGeneric(AUse64Bit: Boolean);
    procedure DoTestLeakageGuards(AUse64Bit: Boolean);
    procedure DoTestTwinInlineVariables(AUse64Bit: Boolean);
    procedure DoTestClosureClassInvariants(AUse64Bit: Boolean);
    procedure DoTestTwinLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestCapturedLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestInlineLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestSameNamedLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestNestedLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestMethodAndGenericLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestListCaptured(AUse64Bit: Boolean);
    procedure DoTestListNested(AUse64Bit: Boolean);
    procedure DoTestListTwins(AUse64Bit: Boolean);
    procedure DoTestListMixed(AUse64Bit, AUseTd32: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestCapturedVariablesAreFields32;
    [Test]
    procedure TestFieldRecordLeads32;
    [Test]
    procedure TestSameNamedClasses32;
    [Test]
    procedure TestSameNamedClassInTwoUnits32;
    [Test]
    procedure TestNestedAndGeneric32;
    [Test]
    procedure TestLeakageGuards32;
    [Test]
    procedure TestTwinInlineVariables32;
    [Test]
    procedure TestClosureClassInvariants32;
    [Test]
    procedure TestTwinLive32;
    [Test]
    procedure TestTwinLiveRsmOnly32;
    [Test]
    procedure TestCapturedLive32;
    [Test]
    procedure TestCapturedLiveRsmOnly32;
    [Test]
    procedure TestInlineLive32;
    [Test]
    procedure TestInlineLiveRsmOnly32;
    [Test]
    procedure TestSameNamedLive32;
    [Test]
    procedure TestSameNamedLiveRsmOnly32;
    [Test]
    procedure TestNestedLive32;
    [Test]
    procedure TestNestedLiveRsmOnly32;
    [Test]
    procedure TestMethodAndGenericLive32;
    [Test]
    procedure TestMethodAndGenericLiveRsmOnly32;
    [Test]
    procedure TestListCaptured32;
    [Test]
    procedure TestListNested32;
    [Test]
    procedure TestListTwins32;
    [Test]
    procedure TestListMixed32;
    [Test]
    procedure TestListMixedRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestCapturedVariablesAreFields64;
    [Test]
    procedure TestFieldRecordLeads64;
    [Test]
    procedure TestSameNamedClasses64;
    [Test]
    procedure TestSameNamedClassInTwoUnits64;
    [Test]
    procedure TestNestedAndGeneric64;
    [Test]
    procedure TestLeakageGuards64;
    [Test]
    procedure TestTwinInlineVariables64;
    [Test]
    procedure TestClosureClassInvariants64;
    [Test]
    procedure TestTwinLive64;
    [Test]
    procedure TestTwinLiveRsmOnly64;
    [Test]
    procedure TestCapturedLive64;
    [Test]
    procedure TestCapturedLiveRsmOnly64;
    [Test]
    procedure TestInlineLive64;
    [Test]
    procedure TestInlineLiveRsmOnly64;
    [Test]
    procedure TestSameNamedLive64;
    [Test]
    procedure TestSameNamedLiveRsmOnly64;
    [Test]
    procedure TestNestedLive64;
    [Test]
    procedure TestNestedLiveRsmOnly64;
    [Test]
    procedure TestMethodAndGenericLive64;
    [Test]
    procedure TestMethodAndGenericLiveRsmOnly64;
    [Test]
    procedure TestListCaptured64;
    [Test]
    procedure TestListNested64;
    [Test]
    procedure TestListTwins64;
    [Test]
    procedure TestListMixed64;
    [Test]
    procedure TestListMixedRsmOnly64;
{$ENDIF}
  end;

implementation

const
  FixtureUnit      = 'DebugTarget.Closures';
  FixtureOtherUnit = 'DebugTarget.Closures.Other';
  FixtureUnitFile  = 'DebugTarget.Closures.pas';
  FixtureOtherFile = 'DebugTarget.Closures.Other.pas';
  PauseTimeoutMs   = 10000;
  // The arguments DebugTarget.dpr passes to the two probes.
  Seed      = 110;  // ClosuresProbe
  OtherSeed = 140;  // ClosuresOtherProbe
  ClosureMark  = '$ActRec';
  FrameLocal   = '__frame';
  BoxOfInt     = '{DebugTarget.Closures}TClBox<System.Integer>';
  BoxClosure   = '{DebugTarget.Closures}@TClBox`1.ClGetter$ActRec<System.Integer>';
  // The bytes between the name of a field record and its type number.
  LeadCaptured = '04 00 00';
  LeadInline   = '04 00 01 04';
  // The inline variable two blocks of ClTwins declare.
  TwinField    = 'LClTwin';
  // The inline variable two blocks of ClMixed declare; only the first is
  // captured.
  MixField     = 'LClMix';
  // The fields that lead from a class of captured variables to that of
  // the enclosing routine; no variables of the program.
  ParentField     = '___Parent';
  ParentLifeField = '___ParentLife';

/// <summary>
///   The bytes a record carries for the type number ANumber: the prefix
///   varint, least significant byte first (DPT.Rsm.Format.md, prefix
///   varint).
/// </summary>
function EncodeTypeIndex(ANumber: UInt32): UInt32;
begin
  if ANumber < (1 shl 7) then
    Result := ANumber shl 1
  else if ANumber < (1 shl 14) then
    Result := (ANumber shl 2) or $01
  else if ANumber < (1 shl 21) then
    Result := (ANumber shl 3) or $03
  else
    Result := (ANumber shl 4) or $07;
end;

{ TRsmClosureTests }

procedure TRsmClosureTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TRsmClosureTests.TearDown;
begin
  FreeAndNil(FReader);
  FreeAndNil(FMismatches);
end;

function TRsmClosureTests.ResolveExePath(AUse64Bit: Boolean): String;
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

/// <summary>
///   Loads the fixture's .rsm into FReader (once per test) and makes
///   AUnitName the unit the helpers below look routines up in.
/// </summary>
procedure TRsmClosureTests.LoadFixtureUnit(AUse64Bit: Boolean; const AUnitName: String);
begin
  if FReader = nil then
  begin
    FReader := TRsmReader.Create;
    FReader.LoadFromFile(ResolveExePath(AUse64Bit));
  end;
  FUnitIdx := FReader.Scanner.FindSourceFileByUnitName(AUnitName);
  Assert.IsTrue(FUnitIdx >= 0, 'Unit ' + AUnitName + ' not in the reader');
  Assert.IsTrue(FReader.Scanner.SourceFiles[FUnitIdx].TypeImportsComplete,
    'The type imports of ' + AUnitName + ' were not read to the end');
end;

/// <summary>
///   Size of what an instance of a class of captured variables starts
///   with: the fields of TInterfacedObject and the pointer to the
///   interface table of the class.
/// </summary>
function TRsmClosureTests.HeaderSize(AUse64Bit: Boolean): UInt32;
begin
  if AUse64Bit then
    Result := 24
  else
    Result := 12;
end;

function TRsmClosureTests.StructName(AStructIdx: Integer): String;
begin
  if AStructIdx >= 0 then
    Result := FReader.Classes[AStructIdx].Name
  else
    Result := '(no struct)';
end;

/// <summary>
///   The class of captured variables of the routine ARoutine of the
///   current fixture unit, as an index into the reader's Classes: what
///   the type index of the routine's local __frame stands for. Overloads
///   share a name; AParameter names a parameter only the wanted one has
///   ('' for a routine without overloads). -1, with a mismatch noted,
///   when the routine, its __frame or the class is not found.
/// </summary>
function TRsmClosureTests.FrameStruct(const ARoutine, AParameter: String): Integer;
var
  Found   : Integer;
  HasParam: Boolean;
  Proc    : TRsmProc;
  TypeIdx : UInt32;
begin
  Result := -1;
  Found := 0;
  for var I: Integer := 0 to FReader.Procs.Count - 1 do
  begin
    Proc := FReader.Procs[I];
    if (Proc.SourceFileIdx <> FUnitIdx) or Proc.ReferenceOnly or (Proc.Locals = nil) or
       not SameText(Proc.Name, ARoutine) then Continue;
    HasParam := AParameter = '';
    TypeIdx := 0;
    for var L: Integer := 0 to Proc.Locals.Count - 1 do
    begin
      if SameText(Proc.Locals[L].Name, AParameter) then
        HasParam := True;
      if SameText(Proc.Locals[L].Name, FrameLocal) then
        TypeIdx := Proc.Locals[L].TypeIdx;
    end;
    if not HasParam then Continue;
    Inc(Found);
    if TypeIdx = 0 then
    begin
      FMismatches.Add(ARoutine + ': no local ' + FrameLocal);
      Continue;
    end;
    Result := FReader.DescribeUnitType(FUnitIdx, TypeIdx).StructIdx;
    if Result < 0 then
      FMismatches.Add(Format('%s(%s): the type of %s is no listed class', [ARoutine, AParameter, FrameLocal]));
  end;
  if Found <> 1 then
  begin
    FMismatches.Add(Format('%s(%s): %d routines match', [ARoutine, AParameter, Found]));
    Result := -1;
  end;
end;

/// <summary>
///   The classes the Self of the routines named "AClassName.$0$Body" of
///   the current fixture unit stands for, one entry per routine.
/// </summary>
function TRsmClosureTests.BodyStructs(const AClassName: String): TArray<Integer>;
var
  Proc: TRsmProc;
begin
  Result := nil;
  for var I: Integer := 0 to FReader.Procs.Count - 1 do
  begin
    Proc := FReader.Procs[I];
    if (Proc.SourceFileIdx <> FUnitIdx) or Proc.ReferenceOnly or (Proc.Locals = nil) or
       not SameText(Proc.Name, AClassName + '.$0$Body') then Continue;
    for var L: Integer := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[L].Name, 'Self') then
        Result := Result + [FReader.DescribeUnitType(FUnitIdx, Proc.Locals[L].TypeIdx).StructIdx];
  end;
end;

function TRsmClosureTests.MemberOf(AStructIdx: Integer; const AField: String;
  out AMember: TRsmClassMember): Boolean;
begin
  AMember := Default(TRsmClassMember);
  Result := False;
  if AStructIdx < 0 then Exit;
  for var I: Integer := 0 to FReader.Classes[AStructIdx].Members.Count - 1 do
    if SameText(FReader.Classes[AStructIdx].Members[I].Name, AField) then
    begin
      AMember := FReader.Classes[AStructIdx].Members[I];
      Exit(True);
    end;
end;

/// <summary>
///   Notes a mismatch unless the struct lists exactly the members ANames,
///   in any order: none missing, none more.
/// </summary>
procedure TRsmClosureTests.ExpectMembers(AStructIdx: Integer; const ANames: array of String);
var
  Actual  : TStringList;
  Expected: TStringList;
begin
  if AStructIdx < 0 then
  begin
    FMismatches.Add('no struct to list the members ' + String.Join(', ', ANames) + ' of');
    Exit;
  end;
  Actual := TStringList.Create;
  Expected := TStringList.Create;
  try
    for var I: Integer := 0 to FReader.Classes[AStructIdx].Members.Count - 1 do
      Actual.Add(FReader.Classes[AStructIdx].Members[I].Name);
    for var Name: String in ANames do
      Expected.Add(Name);
    Actual.Sort;
    Expected.Sort;
    if Actual.CommaText <> Expected.CommaText then
      FMismatches.Add(Format('%s: members %s, expected %s', [StructName(AStructIdx), Actual.CommaText,
        Expected.CommaText]));
  finally
    Expected.Free;
    Actual.Free;
  end;
end;

/// <summary>
///   Notes a mismatch unless the member AField of the struct carries a
///   type index that the unit of its field record resolves to ATypeName.
/// </summary>
procedure TRsmClosureTests.ExpectMemberType(AStructIdx: Integer; const AField, ATypeName: String);
var
  Desc  : TRsmTypeDescription;
  Member: TRsmClassMember;
begin
  if not MemberOf(AStructIdx, AField, Member) then
  begin
    FMismatches.Add(StructName(AStructIdx) + '.' + AField + ': not listed as a member');
    Exit;
  end;
  if Member.UnitTypeIdx = 0 then
  begin
    FMismatches.Add(StructName(AStructIdx) + '.' + AField + ': no type index');
    Exit;
  end;
  Desc := FReader.DescribeUnitType(Member.SourceFileIdx, Member.UnitTypeIdx);
  if not SameText(Desc.TypeName, ATypeName) then
    FMismatches.Add(Format('%s.%s: type "%s", expected "%s"', [StructName(AStructIdx), AField, Desc.TypeName,
      ATypeName]));
end;

/// <summary>
///   The bytes between the name of the field record of AField and its
///   type number, as hexadecimal text; the record is looked up by its tag
///   and name within the bytes of the current fixture unit. The name must
///   have one field record there. Three forms are told apart: a declared
///   field (zero, a byte of flags, zero), a captured variable and a
///   captured inline variable. '' with a mismatch noted otherwise.
/// </summary>
function TRsmClosureTests.FieldRecordLead(const AField: String): String;
var
  After  : NativeInt;
  B0     : Byte;
  B1     : Byte;
  B2     : Byte;
  B3     : Byte;
  EndOff : NativeUInt;
  Hits   : Integer;
  Match  : Boolean;
  Name   : AnsiString;
  Scan   : TRsmScanner;
  Start  : NativeUInt;
begin
  Result := '';
  Scan := FReader.Scanner;
  Name := AnsiString(AField);
  Start := Scan.SourceFiles[FUnitIdx].StartOffset;
  EndOff := NativeUInt(Scan.Sz);
  for var U: Integer := 0 to Scan.SourceFiles.Count - 1 do
    if (Scan.SourceFiles[U].StartOffset > Start) and (Scan.SourceFiles[U].StartOffset < EndOff) then
      EndOff := Scan.SourceFiles[U].StartOffset;
  Hits := 0;
  for var P: NativeInt := NativeInt(Start) to NativeInt(EndOff) - Length(Name) - 8 do
  begin
    if (Scan.ByteAt(P) <> $2C) or (Scan.ByteAt(P + 1) <> Length(Name)) then Continue;
    Match := True;
    for var K: Integer := 1 to Length(Name) do
      if Scan.ByteAt(P + 1 + K) <> Byte(Name[K]) then
      begin
        Match := False;
        Break;
      end;
    if not Match then Continue;
    After := P + 2 + Length(Name);
    B0 := Scan.ByteAt(After);
    B1 := Scan.ByteAt(After + 1);
    B2 := Scan.ByteAt(After + 2);
    B3 := Scan.ByteAt(After + 3);
    if (B0 = $00) and (B2 = $00) then
    begin
      Inc(Hits);
      Result := Format('00 %.2X 00', [B1]);
    end
    else if (B0 = $04) and (B1 = $00) and (B2 = $00) then
    begin
      Inc(Hits);
      Result := LeadCaptured;
    end
    else if (B0 = $04) and (B1 = $00) and (B2 = $01) and (B3 = $04) then
    begin
      Inc(Hits);
      Result := LeadInline;
    end;
  end;
  if Hits <> 1 then
  begin
    FMismatches.Add(Format('%s: %d field records in the unit', [AField, Hits]));
    Result := '';
  end;
end;

/// <summary>
///   Source line of the fixture statement that carries the trailing
///   "// CL-BP: AMarker" comment, and the fixture unit it stands in.
/// </summary>
function TRsmClosureTests.MarkerLine(AUse64Bit: Boolean; const AMarker: String; out AUnitFile: String): Integer;
const
  Files: array[0..1] of String = (FixtureUnitFile, FixtureOtherFile);
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  AUnitFile := '';
  Suffix := '// CL-BP: ' + AMarker;
  Lines := TStringList.Create;
  try
    for var F: Integer := Low(Files) to High(Files) do
    begin
      Source := ExpandFileName(ExtractFilePath(ResolveExePath(AUse64Bit)) + '..\' + Files[F]);
      Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
      Lines.LoadFromFile(Source);
      for var I: Integer := 0 to Lines.Count - 1 do
        if Lines[I].TrimRight.EndsWith(Suffix) then
        begin
          Assert.AreEqual(0, Result, 'Marker is not unique in the fixtures: ' + AMarker);
          Result := I + 1;
          AUnitFile := Files[F];
        end;
    end;
  finally
    Lines.Free;
  end;
  Assert.IsTrue(Result > 0, 'Marker not found in the fixtures: ' + AMarker);
end;

/// <summary>
///   Starts the fixture under a fresh debugger with one breakpoint per
///   marker and resumes it from the entry point. The caller owns the
///   debugger. AUseTd32 False makes the session ignore the TD32
///   information of the fixture, so that every name resolves through the
///   .rsm alone, as it does for an executable built without TD32.
/// </summary>
function TRsmClosureTests.StartSession(AUse64Bit, AUseTd32: Boolean;
  const AMarkers: array of String): TDebugger;
var
  ExePath : String;
  Line    : Integer;
  Marker  : String;
  UnitFile: String;
begin
  ExePath := ResolveExePath(AUse64Bit);
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Result.LoadDebugInfoFromExe(ExePath);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    for Marker in AMarkers do
    begin
      Line := MarkerLine(AUse64Bit, Marker, UnitFile);
      Assert.IsTrue(Result.SetBreakpoint(UnitFile, Line), 'Could not set the breakpoint for marker ' + Marker);
    end;
    TDebuggerThread.Create(Result, ExePath);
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
procedure TRsmClosureTests.WaitForMarker(ADebugger: TDebugger; AUse64Bit: Boolean; const AMarker: String);
var
  Stack   : TArray<TStackFrame>;
  UnitFile: String;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AUse64Bit, AMarker, UnitFile), Stack[0].LineNumber,
    'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   evaluate without a type argument; the value, or a text in angle
///   brackets when the call fails.
/// </summary>
function TRsmClosureTests.TryEvaluate(ADebugger: TDebugger; const AName: String): String;
var
  EvalHint : String;
  EvalType : String;
  EvalValue: String;
begin
  EvalType := '';
  try
    if ADebugger.EvaluateVariable(AName, EvalType, EvalValue, EvalHint) then
      Result := EvalValue
    else
      Result := '<failed: ' + EvalHint + '>';
  except
    on E: Exception do
      Result := '<' + E.ClassName + ': ' + E.Message + '>';
  end;
end;

/// <summary>
///   Notes a mismatch unless evaluate AName yields AExpected, alone or
///   followed by a blank and more (the integer formatter appends the
///   hexadecimal form).
/// </summary>
procedure TRsmClosureTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
begin
  Actual := TryEvaluate(ADebugger, AName);
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
end;

/// <summary>
///   Fails with every mismatch noted since the last call.
/// </summary>
procedure TRsmClosureTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   The little-endian signed value of the first AWidth bytes of ABytes.
/// </summary>
function RawValue(const ABytes: TBytes; AWidth: Integer): Int64;
var
  Value: UInt64;
begin
  Value := 0;
  for var I: Integer := AWidth - 1 downto 0 do
    Value := (Value shl 8) or ABytes[I];
  case AWidth of
    1: Result := ShortInt(Value);
    2: Result := SmallInt(Value);
    4: Result := Integer(Value);
  else
    Result := Int64(Value);
  end;
end;

function SameBytes(const ALeft, ARight: TBytes): Boolean;
begin
  Result := Length(ALeft) = Length(ARight);
  if Result and (Length(ALeft) > 0) then
    Result := CompareMem(@ALeft[0], @ARight[0], Length(ALeft));
end;

/// <summary>
///   The list of variables at the pause on AMarker, checked against the
///   plain list of locals.
/// </summary>
function TRsmClosureTests.ListAt(ADebugger: TDebugger; const AMarker: String): TArray<TLocalVar>;
begin
  WaitForMarker(ADebugger, FUse64Bit, AMarker);
  Result := ADebugger.GetLocalsAndCaptured(ADebugger.LastThreadHit);
  CheckListAgainstLocals(ADebugger, Result);
end;

/// <summary>
///   What the list of variables and the list of locals have in common:
///   an entry that is no captured variable is a local, unchanged; every
///   local is in the list, as itself or -- a captured parameter -- as the
///   field of __frame that took its place; and the fields that only link
///   one class of captured variables to the next are no entries.
/// </summary>
procedure TRsmClosureTests.CheckListAgainstLocals(ADebugger: TDebugger; const AList: TArray<TLocalVar>);
var
  Found : Boolean;
  Locals: TArray<TLocalVar>;
  Plain : Integer;
begin
  Locals := ADebugger.GetLocals(ADebugger.LastThreadHit);
  Plain := 0;
  for var Entry: TLocalVar in AList do
  begin
    if SameText(Entry.Name, ParentField) or SameText(Entry.Name, ParentLifeField) then
      FMismatches.Add(Format('%s is listed as a variable', [Entry.Name]));
    if Entry.Captured then
    begin
      if Entry.CapturedIn = '' then
        FMismatches.Add(Format('%s: captured, but not said where', [Entry.Name]));
      Continue;
    end;
    Inc(Plain);
    if (Entry.CapturedIn <> '') or (Entry.FieldOffset <> 0) then
      FMismatches.Add(Format('%s: a local with the marks of a captured variable', [Entry.Name]));
    Found := False;
    for var Local: TLocalVar in Locals do
      if (Local.Name = Entry.Name) and (Local.BpOffset = Entry.BpOffset) then
      begin
        Found := True;
        if not SameBytes(Local.RawBytes, Entry.RawBytes) then
          FMismatches.Add(Format('%s: other bytes than the local has', [Entry.Name]));
        if Local.TypeName <> Entry.TypeName then
          FMismatches.Add(Format('%s: type "%s", the local has "%s"', [Entry.Name, Entry.TypeName, Local.TypeName]));
        Break;
      end;
    if not Found then
      FMismatches.Add(Format('%s: listed as a local, but the routine has no such local', [Entry.Name]));
  end;
  for var Local: TLocalVar in Locals do
  begin
    Found := False;
    for var Entry: TLocalVar in AList do
      if SameText(Entry.Name, Local.Name) and
         ((not Entry.Captured) or (Entry.CapturedIn = FrameLocal)) then
      begin
        Found := True;
        Break;
      end;
    if not Found then
      FMismatches.Add(Format('%s: a local that the list lacks', [Local.Name]));
  end;
  if Plain > Length(Locals) then
    FMismatches.Add(Format('%d entries that are no captured variables, the routine has %d locals',
      [Plain, Length(Locals)]));
end;

/// <summary>
///   Notes a mismatch unless AList has exactly one captured variable
///   AName: a field, behind what an instance begins with, of the instance
///   ACapturedIn stands for, of the type ATypeName, with no place in the
///   frame, whose first AWidth bytes are AValue. AWidth 0 is a reference:
///   the bytes are then only expected not to be nil.
/// </summary>
procedure TRsmClosureTests.ExpectListed(const AList: TArray<TLocalVar>; const AName, ACapturedIn,
  ATypeName: String; AValue: Int64; AWidth: Integer);
var
  Entry  : TLocalVar;
  Hits   : Integer;
  PtrSize: Integer;
begin
  Hits := 0;
  for var Candidate: TLocalVar in AList do
    if Candidate.Captured and SameText(Candidate.Name, AName) then
    begin
      Inc(Hits);
      Entry := Candidate;
    end;
  if Hits <> 1 then
  begin
    FMismatches.Add(Format('%s: %d captured variables of that name, expected 1', [AName, Hits]));
    Exit;
  end;
  if Entry.CapturedIn <> ACapturedIn then
    FMismatches.Add(Format('%s: captured in "%s", expected "%s"', [AName, Entry.CapturedIn, ACapturedIn]));
  if Entry.TypeName <> ATypeName then
    FMismatches.Add(Format('%s: type "%s", expected "%s"', [AName, Entry.TypeName, ATypeName]));
  if Entry.FieldOffset < HeaderSize(FUse64Bit) then
    FMismatches.Add(Format('%s: field offset %d lies in what an instance begins with', [AName, Entry.FieldOffset]));
  if Entry.BpOffset <> 0 then
    FMismatches.Add(Format('%s: frame offset %d, a captured variable has none', [AName, Entry.BpOffset]));
  if FUse64Bit then
    PtrSize := 8
  else
    PtrSize := 4;
  if AWidth = 0 then
  begin
    if (Length(Entry.RawBytes) < PtrSize) or (RawValue(Entry.RawBytes, PtrSize) = 0) then
      FMismatches.Add(Format('%s: no reference read (%d bytes)', [AName, Length(Entry.RawBytes)]));
  end
  else if Length(Entry.RawBytes) < AWidth then
    FMismatches.Add(Format('%s: %d bytes read, expected at least %d', [AName, Length(Entry.RawBytes), AWidth]))
  else if RawValue(Entry.RawBytes, AWidth) <> AValue then
    FMismatches.Add(Format('%s: value %d, expected %d', [AName, RawValue(Entry.RawBytes, AWidth), AValue]));
end;

/// <summary>
///   Notes a mismatch unless AList has exactly ACount captured variables.
/// </summary>
procedure TRsmClosureTests.ExpectCapturedCount(const AList: TArray<TLocalVar>; ACount: Integer);
var
  Count: Integer;
  Names: String;
begin
  Count := 0;
  Names := '';
  for var Entry: TLocalVar in AList do
    if Entry.Captured then
    begin
      Inc(Count);
      Names := Names + ' ' + Entry.CapturedIn + '.' + Entry.Name;
    end;
  if Count <> ACount then
    FMismatches.Add(Format('%d captured variables listed, expected %d:%s', [Count, ACount, Names]));
end;

/// <summary>
///   Notes a mismatch for every name in ANames that AList does not have
///   exactly once as a local.
/// </summary>
procedure TRsmClosureTests.ExpectPlain(const AList: TArray<TLocalVar>; const ANames: array of String);
var
  Hits: Integer;
begin
  for var Name: String in ANames do
  begin
    Hits := 0;
    for var Entry: TLocalVar in AList do
      if (not Entry.Captured) and SameText(Entry.Name, Name) then
        Inc(Hits);
    if Hits <> 1 then
      FMismatches.Add(Format('%s: listed %d times as a local, expected 1', [Name, Hits]));
  end;
end;

/// <summary>
///   Notes a mismatch for every name in ANames that AList has as a local.
/// </summary>
procedure TRsmClosureTests.ExpectNoPlain(const AList: TArray<TLocalVar>; const ANames: array of String);
begin
  for var Name: String in ANames do
    for var Entry: TLocalVar in AList do
      if (not Entry.Captured) and SameText(Entry.Name, Name) then
        FMismatches.Add(Format('%s: listed as a local, although the routine works with the captured copy', [Name]));
end;

/// <summary>
///   The variables an anonymous method captures are the fields of the
///   class the type index of __frame stands for -- each with the type it
///   was declared with -- and no locals of the routine any more; what the
///   anonymous method does not use stays a local. A captured parameter is
///   both: the parameter the routine was called with, and the field the
///   routine works with from then on. The fields start behind what an
///   instance of the class begins with. The Self of the anonymous method's
///   body stands for the same class.
/// </summary>
procedure TRsmClosureTests.DoTestCapturedVariablesAreFields(AUse64Bit: Boolean);
const
  Captured: array[0..6] of String = ('AStep', 'LClByte', 'LClColor', 'LClCount', 'LClPoint', 'LClShort', 'LClText');
  Types   : array[0..6] of String = ('Integer', 'Byte', 'TClColor', 'Integer', 'TClPoint', 'ShortInt',
    'UnicodeString');
  Plain   : array[0..3] of String = ('AText', 'LClFunc', 'LClNarrow', 'LClPlain');
var
  Bodies : TArray<Integer>;
  Frame  : Integer;
  Listed : Boolean;
  Lowest : UInt32;
  Member : TRsmClassMember;
  Proc   : TRsmProc;
  ProcIdx: Integer;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  Frame := FrameStruct('ClCaptures', '');
  ExpectNoMismatch('frame of ClCaptures');
  Assert.AreEqual('ClCaptures' + ClosureMark, StructName(Frame), 'name of the class');
  Assert.IsTrue(FReader.Classes[Frame].Kind = skClass, 'the frame is a class');
  ExpectMembers(Frame, Captured);
  for var I: Integer := Low(Captured) to High(Captured) do
    ExpectMemberType(Frame, Captured[I], Types[I]);
  ExpectNoMismatch('fields of the class');

  // The record field leads to the record, the enumeration to its type.
  Assert.IsTrue(MemberOf(Frame, 'LClPoint', Member));
  Assert.AreEqual(FReader.FindClassByName('TClPoint'),
    FReader.DescribeUnitType(Member.SourceFileIdx, Member.UnitTypeIdx).StructIdx, 'struct of LClPoint');

  Lowest := High(UInt32);
  for var I: Integer := 0 to FReader.Classes[Frame].Members.Count - 1 do
    if FReader.Classes[Frame].Members[I].Offset < Lowest then
      Lowest := FReader.Classes[Frame].Members[I].Offset;
  Assert.AreEqual(Integer(HeaderSize(AUse64Bit)), Integer(Lowest), 'offset of the first captured variable');

  ProcIdx := FReader.FindProcByName('ClCaptures');
  Assert.IsTrue(ProcIdx >= 0, 'ClCaptures not in the reader');
  Proc := FReader.Procs[ProcIdx];
  for var Name: String in Captured do
  begin
    Listed := False;
    for var L: Integer := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[L].Name, Name) then
        Listed := True;
    // AStep is the parameter as well.
    Assert.IsTrue((Name = 'AStep') = Listed, Name + ' as a local of ClCaptures');
  end;
  for var Name: String in Plain do
  begin
    Listed := False;
    for var L: Integer := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[L].Name, Name) then
        Listed := True;
    Assert.IsTrue(Listed, Name + ' must stay a local of ClCaptures');
  end;

  Bodies := BodyStructs('ClCaptures' + ClosureMark);
  Assert.AreEqual(1, Integer(Length(Bodies)), 'bodies of the anonymous method of ClCaptures');
  Assert.AreEqual(Frame, Bodies[0], 'the Self of the body is the class of __frame');
end;

/// <summary>
///   The bytes between the name and the type number of a field record say
///   what kind of field it is: zero, a byte of flags and zero for a
///   declared field; 04 00 00 for a captured variable, parameter or Self;
///   04 00 01 04 for a captured inline variable, whether it is declared in
///   the outer block of the routine or in a nested one.
/// </summary>
procedure TRsmClosureTests.DoTestFieldRecordLeads(AUse64Bit: Boolean);
var
  Frame: Integer;
  Lead : String;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  Assert.AreEqual(LeadCaptured, FieldRecordLead('LClCount'), 'a captured local');
  Assert.AreEqual(LeadCaptured, FieldRecordLead('AStep'), 'a captured parameter');
  Assert.AreEqual(LeadCaptured, FieldRecordLead('LClLocal'), 'a captured local of a method');
  Assert.AreEqual(LeadCaptured, FieldRecordLead('___Parent'), 'the link of a nested class to its parent');
  Assert.AreEqual(LeadInline, FieldRecordLead('LClTop'), 'a captured inline variable of the outer block');
  Assert.AreEqual(LeadInline, FieldRecordLead('LClBlock'), 'a captured inline variable of a nested block');
  Lead := FieldRecordLead('FClBase');
  ExpectNoMismatch('field records');
  Assert.IsTrue(Lead.StartsWith('00 ') and Lead.EndsWith(' 00'), 'a declared field: ' + Lead);

  // A record of either captured form gives a field with a type, as the
  // record of a declared field does.
  Frame := FrameStruct('ClInline', '');
  ExpectNoMismatch('frame of ClInline');
  ExpectMembers(Frame, ['LClBlock', 'LClTop']);
  ExpectMemberType(Frame, 'LClTop', 'Integer');
  ExpectMemberType(Frame, 'LClBlock', 'Integer');
  ExpectNoMismatch('fields of the class of ClInline');
end;

/// <summary>
///   Routines of one unit can have classes of captured variables under
///   the same name: the first two overloads here. They are separate
///   classes with separate type numbers; each routine's __frame and each
///   body's Self stands for its own, with its own fields. Guard: no class
///   has a field of another.
/// </summary>
procedure TRsmClosureTests.DoTestSameNamedClasses(AUse64Bit: Boolean);
var
  Bodies: TArray<Integer>;
  First : Integer;
  Member: TRsmClassMember;
  Second: Integer;
  Third : Integer;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  First := FrameStruct('ClOverload', 'AValue');
  Second := FrameStruct('ClOverload', 'AText');
  Third := FrameStruct('ClOverload', 'AFlag');
  ExpectNoMismatch('frames of the overloads');
  Assert.AreEqual(StructName(First), StructName(Second), 'the first two classes share a name');
  Assert.IsTrue(StructName(First).EndsWith(ClosureMark), 'name of the classes: ' + StructName(First));
  Assert.IsTrue((First <> Second) and (First <> Third) and (Second <> Third),
    Format('three separate classes expected, got #%d, #%d, #%d', [First, Second, Third]));

  ExpectMembers(First, ['AValue', 'LClPick']);
  ExpectMembers(Second, ['AText', 'LClPick', 'LClWide']);
  ExpectMembers(Third, ['AFlag', 'LClA', 'LClB', 'LClPick']);
  ExpectMemberType(First, 'AValue', 'Integer');
  ExpectMemberType(Second, 'AText', 'UnicodeString');
  ExpectMemberType(Second, 'LClWide', 'Int64');
  ExpectMemberType(Third, 'AFlag', 'Boolean');
  ExpectNoMismatch('fields of the overloads'' classes');

  // LClPick stands behind an Int64 in the second class.
  Assert.IsTrue(MemberOf(First, 'LClPick', Member));
  Assert.AreEqual(Integer(HeaderSize(AUse64Bit)) + 4, Integer(Member.Offset), 'LClPick in the first class');
  Assert.IsTrue(MemberOf(Second, 'LClPick', Member));
  Assert.IsTrue(Member.Offset > HeaderSize(AUse64Bit) + 4, 'LClPick in the second class stands behind LClWide');

  Bodies := BodyStructs(StructName(First));
  Assert.AreEqual(2, Integer(Length(Bodies)), 'bodies named after the shared class name');
  Assert.IsTrue(((Bodies[0] = First) and (Bodies[1] = Second)) or ((Bodies[0] = Second) and (Bodies[1] = First)),
    Format('each body''s Self must stand for its own class: #%d, #%d', [Bodies[0], Bodies[1]]));
  Bodies := BodyStructs(StructName(Third));
  Assert.AreEqual(1, Integer(Length(Bodies)), 'bodies of the third class');
  Assert.AreEqual(Third, Bodies[0], 'Self of the third body');
end;

/// <summary>
///   Two units can each have a class of captured variables under the same
///   name. Each is listed, stands in its unit, and has the fields of its
///   unit's routine -- LClShared is an Integer in one and an Int64 in the
///   other.
/// </summary>
procedure TRsmClosureTests.DoTestSameNamedClassInTwoUnits(AUse64Bit: Boolean);
var
  Mine    : Integer;
  OtherIdx: Integer;
  Theirs  : Integer;
  UnitIdx : Integer;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  UnitIdx := FUnitIdx;
  Mine := FrameStruct('ClSameName', '');
  ExpectNoMismatch('frame of ClSameName');
  ExpectMembers(Mine, ['LClMine', 'LClShared']);
  ExpectMemberType(Mine, 'LClShared', 'Integer');

  LoadFixtureUnit(AUse64Bit, FixtureOtherUnit);
  OtherIdx := FUnitIdx;
  Theirs := FrameStruct('ClSameName', '');
  ExpectNoMismatch('frame of the other ClSameName');
  ExpectMembers(Theirs, ['LClShared', 'LClTheirs']);
  ExpectMemberType(Theirs, 'LClShared', 'Int64');
  ExpectMemberType(Theirs, 'LClTheirs', 'UnicodeString');
  ExpectNoMismatch('fields of the two classes');

  Assert.AreNotEqual(Mine, Theirs, 'one class per unit');
  Assert.AreEqual(StructName(Mine), StructName(Theirs), 'the classes share a name');
  Assert.AreEqual(UnitIdx, FReader.Scanner.FindSourceFileAt(FReader.Classes[Mine].TypeIdx),
    'unit the first class stands in');
  Assert.AreEqual(OtherIdx, FReader.Scanner.FindSourceFileAt(FReader.Classes[Theirs].TypeIdx),
    'unit the second class stands in');
end;

/// <summary>
///   An anonymous method inside an anonymous method has a class of its
///   own; its field ___Parent is of the type of the enclosing routine's
///   class, which is where the variables of that routine are read from.
///   A method captures Self as a field of the type of its class. The
///   class of a method of a generic class is an instance like the class
///   itself: every unit that instantiates it registers it, the struct is
///   listed once.
/// </summary>
procedure TRsmClosureTests.DoTestNestedAndGeneric(AUse64Bit: Boolean);
var
  Entry  : TRsmUnitTypeEntry;
  Generic: Integer;
  Inner  : Integer;
  Member : TRsmClassMember;
  Method : Integer;
  Outer  : Integer;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  Outer := FrameStruct('ClNested', '');
  Inner := FrameStruct('ClNested' + ClosureMark + '.$0$Body', '');
  ExpectNoMismatch('frames of ClNested');
  Assert.AreNotEqual(Outer, Inner, 'the nested anonymous method has a class of its own');
  ExpectMembers(Outer, ['ASeed', 'LClOuterVar']);
  ExpectMembers(Inner, ['LClInnerVar', '___Parent', '___ParentLife']);
  ExpectMemberType(Inner, '___Parent', StructName(Outer));
  ExpectNoMismatch('fields of the nested classes');
  Assert.IsTrue(MemberOf(Inner, '___Parent', Member));
  Assert.AreEqual(Outer, FReader.DescribeUnitType(Member.SourceFileIdx, Member.UnitTypeIdx).StructIdx,
    'the class ___Parent leads to');

  Method := FrameStruct('TClHost.ClMake', '');
  ExpectNoMismatch('frame of TClHost.ClMake');
  ExpectMembers(Method, ['AAdd', 'LClLocal', 'Self']);
  ExpectMemberType(Method, 'Self', 'TClHost');
  ExpectNoMismatch('fields of the method''s class');
  Assert.IsTrue(MemberOf(Method, 'Self', Member));
  Assert.AreEqual(FReader.FindClassByName('TClHost'),
    FReader.DescribeUnitType(Member.SourceFileIdx, Member.UnitTypeIdx).StructIdx, 'the class Self leads to');

  Generic := FrameStruct(BoxOfInt + '.ClGetter', '');
  ExpectNoMismatch('frame of the generic method');
  ExpectMembers(Generic, ['ACount', 'Self']);
  ExpectMemberType(Generic, 'Self', BoxOfInt);
  ExpectMemberType(Generic, 'ACount', 'Integer');
  ExpectNoMismatch('fields of the generic method''s class');

  // The other unit registers the instance as a type of its own; its
  // number leads to the same struct.
  LoadFixtureUnit(AUse64Bit, FixtureOtherUnit);
  Assert.IsTrue(FReader.Scanner.UnitTypes.FindTypeByName(FUnitIdx, BoxClosure, Entry),
    FixtureOtherUnit + ' must register ' + BoxClosure);
  Assert.AreEqual(Generic, FReader.DescribeUnitType(FUnitIdx, EncodeTypeIndex(Entry.Number)).StructIdx,
    'the instance as the other unit numbers it');
end;

/// <summary>
///   Guards for what the reader now takes in. An anonymous method that
///   captures nothing has a class without fields. The declared classes
///   and records next to the classes of captured variables keep exactly
///   their own fields, and the two fixture units list exactly the classes
///   of captured variables their routines have. A field of an interface
///   type keeps leading to the interface.
/// </summary>
procedure TRsmClosureTests.DoTestLeakageGuards(AUse64Bit: Boolean);
const
  // Routines of DebugTarget.Closures with an anonymous method, one class
  // each: ClMake, ClGetter (the Integer instance), ClCaptures, ClInline,
  // ClOverload (three), ClSameName, ClNested and its body, ClNoCapture,
  // ClTwins, ClMixed.
  ClassesInUnit      = 13;
  ClassesInOtherUnit = 1;   // ClSameName
var
  Cls       : TRsmClassInfo;
  Count     : Integer;
  Empty     : Integer;
  Iface     : Integer;
  Member    : TRsmClassMember;
  OtherCount: Integer;
  OtherIdx  : Integer;
  Src       : Integer;
  Target    : Integer;
begin
  LoadFixtureUnit(AUse64Bit, FixtureOtherUnit);
  OtherIdx := FUnitIdx;
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  Empty := FrameStruct('ClNoCapture', '');
  ExpectNoMismatch('frame of ClNoCapture');
  ExpectMembers(Empty, []);
  ExpectMembers(FReader.FindClassByName('TClHost'), ['FClBase', 'FClColor', 'FClPoint']);
  ExpectMembers(FReader.FindClassByName('TClPoint'), ['ClX', 'ClY']);
  ExpectMembers(FReader.FindClassByName('TClNarrow'), ['ClByte', 'ClShort', 'ClSmall', 'ClWord']);
  ExpectMembers(FReader.FindClassByName('TClBox<System.Integer>'), ['FClItem']);
  ExpectNoMismatch('members');

  Count := 0;
  OtherCount := 0;
  for var I: Integer := 0 to FReader.Classes.Count - 1 do
  begin
    Cls := FReader.Classes[I];
    if not Cls.Name.Contains(ClosureMark) then Continue;
    Src := FReader.Scanner.FindSourceFileAt(Cls.TypeIdx);
    if Src = FUnitIdx then
      Inc(Count)
    else if Src = OtherIdx then
      Inc(OtherCount);
  end;
  Assert.AreEqual(ClassesInUnit, Count, 'classes of captured variables in ' + FixtureUnit);
  Assert.AreEqual(ClassesInOtherUnit, OtherCount, 'classes of captured variables in ' + FixtureOtherUnit);

  Iface := FReader.FindClassByName('IInterface');
  Assert.IsTrue((Iface >= 0) and (FReader.Classes[Iface].Kind = skInterface), 'IInterface must be listed as an interface');
  Assert.IsTrue(FReader.FindClassMember('TAggregatedObject', 'FController', Member),
    'TAggregatedObject.FController must be listed');
  Target := -1;
  if Member.TypeIdx <> 0 then
    Target := FReader.FindStructByTypeIdx(Member.TypeIdx);
  Assert.AreEqual(Iface, Target, 'the type TAggregatedObject.FController leads to');
end;

/// <summary>
///   A routine has one class of captured variables, whatever the number
///   of its anonymous methods: ClTwins has two, "$0$Body" and "$1$Body",
///   and the Self of both stands for the class of the routine's __frame.
///   Two inline variables of one name that two blocks declare are two
///   fields of that one name in it -- each with its own type and offset,
///   each from a field record of its own. The bytes between name and type
///   number are those of any captured inline variable in both records:
///   they do not say which block a field belongs to.
/// </summary>
procedure TRsmClosureTests.DoTestTwinInlineVariables(AUse64Bit: Boolean);
const
  Bodies: array[0..1] of String = ('$0$Body', '$1$Body');
var
  After    : NativeInt;
  Cls      : TRsmClassInfo;
  EndOff   : NativeUInt;
  Frame    : Integer;
  Found    : Integer;
  Int64At  : Int64;
  IntegerAt: Int64;
  Member   : TRsmClassMember;
  Name     : AnsiString;
  Proc     : TRsmProc;
  Records  : Integer;
  Scan     : TRsmScanner;
  Start    : NativeUInt;
  TypeName : String;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  Frame := FrameStruct('ClTwins', '');
  ExpectNoMismatch('frame of ClTwins');
  Cls := FReader.Classes[Frame];
  Assert.AreEqual(2, Integer(Cls.Members.Count), 'fields of ' + Cls.Name);
  Int64At := -1;
  IntegerAt := -1;
  for var I: Integer := 0 to Cls.Members.Count - 1 do
  begin
    Member := Cls.Members[I];
    Assert.AreEqual(TwinField, Member.Name, 'name of field ' + IntToStr(I));
    Assert.IsTrue(Member.UnitTypeIdx <> 0, Format('field %d has no type index', [I]));
    Assert.IsTrue(Member.Offset >= HeaderSize(AUse64Bit), Format('field %d lies at offset %d, within what an ' +
      'instance begins with', [I, Member.Offset]));
    TypeName := FReader.DescribeUnitType(Member.SourceFileIdx, Member.UnitTypeIdx).TypeName;
    if SameText(TypeName, 'Int64') then
      Int64At := Member.Offset
    else if SameText(TypeName, 'Integer') then
      IntegerAt := Member.Offset
    else
      Assert.Fail(Format('field %d has the type "%s"', [I, TypeName]));
  end;
  Assert.IsTrue(Int64At >= 0, 'no field of the type Int64');
  Assert.IsTrue(IntegerAt >= 0, 'no field of the type Integer');
  Assert.AreNotEqual(Int64At, IntegerAt, 'the two fields must not share an offset');

  // One class, two bodies.
  for var Body: String in Bodies do
  begin
    Found := 0;
    for var I: Integer := 0 to FReader.Procs.Count - 1 do
    begin
      Proc := FReader.Procs[I];
      if (Proc.SourceFileIdx <> FUnitIdx) or Proc.ReferenceOnly or (Proc.Locals = nil) or
         not SameText(Proc.Name, Cls.Name + '.' + Body) then Continue;
      for var L: Integer := 0 to Proc.Locals.Count - 1 do
        if SameText(Proc.Locals[L].Name, 'Self') then
        begin
          Inc(Found);
          Assert.AreEqual(Frame, FReader.DescribeUnitType(FUnitIdx, Proc.Locals[L].TypeIdx).StructIdx,
            'the class Self of ' + Proc.Name + ' stands for');
        end;
    end;
    Assert.AreEqual(1, Found, 'routines named ' + Cls.Name + '.' + Body + ' with a Self');
  end;

  // Both field records begin as that of a captured inline variable.
  Scan := FReader.Scanner;
  Name := AnsiString(TwinField);
  Start := Scan.SourceFiles[FUnitIdx].StartOffset;
  EndOff := NativeUInt(Scan.Sz);
  for var U: Integer := 0 to Scan.SourceFiles.Count - 1 do
    if (Scan.SourceFiles[U].StartOffset > Start) and (Scan.SourceFiles[U].StartOffset < EndOff) then
      EndOff := Scan.SourceFiles[U].StartOffset;
  Records := 0;
  for var P: NativeInt := NativeInt(Start) to NativeInt(EndOff) - Length(Name) - 8 do
  begin
    if (Scan.ByteAt(P) <> $2C) or (Scan.ByteAt(P + 1) <> Length(Name)) then Continue;
    Found := 1;
    for var K: Integer := 1 to Length(Name) do
      if Scan.ByteAt(P + 1 + K) <> Byte(Name[K]) then
        Found := 0;
    if Found = 0 then Continue;
    After := P + 2 + Length(Name);
    Inc(Records);
    Assert.AreEqual(LeadInline, Format('%.2X %.2X %.2X %.2X', [Scan.ByteAt(After), Scan.ByteAt(After + 1),
      Scan.ByteAt(After + 2), Scan.ByteAt(After + 3)]), Format('lead of field record %d of %s', [Records, TwinField]));
  end;
  Assert.AreEqual(2, Records, 'field records of ' + TwinField + ' in the unit');
end;

/// <summary>
///   What holds for every class of captured variables of the fixture, the
///   run-time library's included. It has no parent: the parent of a class
///   is derived from the layout, and such a class derives from
///   TInterfacedObject, which the layout cannot tell from any class that
///   ends at the same offset. Every field has the type index of its field
///   record, and no two fields share name and offset -- the fields are
///   read from the field records alone, so nothing of a neighbouring class
///   is among them. Guard: no declared class or record has a class of
///   captured variables as its parent.
/// </summary>
procedure TRsmClosureTests.DoTestClosureClassInvariants(AUse64Bit: Boolean);
var
  Cls     : TRsmClassInfo;
  Closures: Integer;
  Fields  : Integer;
begin
  LoadFixtureUnit(AUse64Bit, FixtureUnit);
  Closures := 0;
  Fields := 0;
  for var I: Integer := 0 to FReader.Classes.Count - 1 do
  begin
    Cls := FReader.Classes[I];
    if not Cls.Name.Contains(ClosureMark) then
    begin
      if Cls.ParentName.Contains(ClosureMark) then
        FMismatches.Add(Format('%s: parent %s', [Cls.Name, Cls.ParentName]));
      Continue;
    end;
    Inc(Closures);
    if Cls.ParentName <> '' then
      FMismatches.Add(Format('%s: parent %s', [Cls.Name, Cls.ParentName]));
    for var M: Integer := 0 to Cls.Members.Count - 1 do
    begin
      Inc(Fields);
      if Cls.Members[M].UnitTypeIdx = 0 then
        FMismatches.Add(Format('%s.%s: no type index', [Cls.Name, Cls.Members[M].Name]));
      for var N: Integer := 0 to M - 1 do
        if SameText(Cls.Members[N].Name, Cls.Members[M].Name) and
           (Cls.Members[N].Offset = Cls.Members[M].Offset) then
          FMismatches.Add(Format('%s.%s: listed twice at offset %d', [Cls.Name, Cls.Members[M].Name,
            Cls.Members[M].Offset]));
    end;
  end;
  ExpectNoMismatch('classes of captured variables');
  // The two fixture units alone have 13 of them, with more than 30 fields.
  Assert.IsTrue(Closures >= 13, Format('only %d classes of captured variables', [Closures]));
  Assert.IsTrue(Fields >= 30, Format('only %d fields in classes of captured variables', [Fields]));
end;

/// <summary>
///   Two captured inline variables of one name in a paused program. The
///   name stands for two fields and nothing says which one a line means,
///   so evaluate declines it -- alone and behind __frame or Self -- and
///   names both fields with their types instead of reading one of them.
///   What the routine does not capture is read as before.
/// </summary>
procedure TRsmClosureTests.DoTestTwinLive(AUse64Bit, AUseTd32: Boolean);
const
  // In the order the program reaches them.
  Markers: array[0..3] of String = ('twin first outer', 'twin first body', 'twin second outer', 'twin second body');
var
  Debugger: TDebugger;

  procedure ExpectDeclined(const AName: String);
  var
    Actual: String;
  begin
    Actual := TryEvaluate(Debugger, AName);
    if not (Actual.StartsWith('<failed: "' + TwinField + '" names 2 variables') and
            Actual.Contains('Integer at offset ') and Actual.Contains('Int64 at offset ')) then
      FMismatches.Add(Format('%s: expected to be declined with both fields named, got "%s"', [AName, Actual]));
  end;

begin
  Debugger := StartSession(AUse64Bit, AUseTd32, Markers);
  try
    for var Marker: String in Markers do
    begin
      WaitForMarker(Debugger, AUse64Bit, Marker);
      ExpectDeclined(TwinField);
      if Marker.EndsWith('outer') then
      begin
        ExpectDeclined(FrameLocal + '.' + TwinField);
        Expect(Debugger, 'ASeed', IntToStr(Seed));
      end
      else
        ExpectDeclined('Self.' + TwinField);
      ExpectNoMismatch(Marker);
      Debugger.ResumeExecution;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The values of captured variables in a paused program, read by their
///   plain names: in the routine that created the anonymous method they
///   are fields of __frame, in the body of the anonymous method fields of
///   Self. The captured parameter was changed after the routine was
///   entered; its value is that of the field. What is not captured is
///   read as the local it is. With and without the TD32 information of
///   the fixture.
/// </summary>
procedure TRsmClosureTests.DoTestCapturedLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;

  procedure ExpectCaptured;
  begin
    Expect(Debugger, 'LClCount', IntToStr(Seed + 1));
    Expect(Debugger, 'LClPoint.ClX', IntToStr(Seed + 2));
    Expect(Debugger, 'LClPoint.ClY', IntToStr(Seed + 3));
    Expect(Debugger, 'LClColor', 'clcGreen (1)');
    Expect(Debugger, 'LClShort', IntToStr(-Seed - 4));
    Expect(Debugger, 'LClByte', IntToStr(Seed + 5));
    Expect(Debugger, 'LClText', 'closure!');
    Expect(Debugger, 'AStep', IntToStr(Seed + 7 + 1000));
    Expect(Debugger, 'LClPoint', 'record TClPoint (use .FieldName to inspect fields)');
  end;

begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['outer', 'body']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'outer');
    ExpectCaptured;
    Expect(Debugger, '__frame.LClCount', IntToStr(Seed + 1));
    Expect(Debugger, 'LClPlain', IntToStr(Seed + 6));
    // A signed narrow field directly in front of the next field.
    Expect(Debugger, 'LClNarrow.ClShort', IntToStr(-Seed - 8));
    Expect(Debugger, 'LClNarrow.ClByte', IntToStr(Seed + 9));
    Expect(Debugger, 'LClNarrow.ClSmall', IntToStr(-Seed - 10));
    Expect(Debugger, 'LClNarrow.ClWord', IntToStr(Seed + 11));
    ExpectNoMismatch('outer');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'body');
    ExpectCaptured;
    Expect(Debugger, 'Self.LClCount', IntToStr(Seed + 1));
    ExpectNoMismatch('body');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Captured inline variables in a paused program, in the routine and in
///   the body of the anonymous method, in both passes of the loop the
///   inner one is declared in.
/// </summary>
procedure TRsmClosureTests.DoTestInlineLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['inline outer', 'inline body']);
  try
    for var Pass: Integer := 1 to 2 do
    begin
      WaitForMarker(Debugger, AUse64Bit, 'inline outer');
      Expect(Debugger, 'LClTop', IntToStr(Seed + 21));
      Expect(Debugger, 'LClBlock', IntToStr(Seed + 22 + Pass));
      Expect(Debugger, 'LClIndex', IntToStr(Pass));
      ExpectNoMismatch(Format('inline outer, pass %d', [Pass]));
      Debugger.ResumeExecution;
      WaitForMarker(Debugger, AUse64Bit, 'inline body');
      Expect(Debugger, 'LClTop', IntToStr(Seed + 21));
      Expect(Debugger, 'LClBlock', IntToStr(Seed + 22 + Pass));
      ExpectNoMismatch(Format('inline body, pass %d', [Pass]));
      Debugger.ResumeExecution;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Classes of captured variables under one name in a paused program:
///   the three overloads, whose LClPick has another value and, in the
///   second, another offset, and the routine both fixture units declare.
///   Every value is right only when the fields of that routine's own
///   class are read. A session takes four breakpoints, hence three
///   sessions.
/// </summary>
procedure TRsmClosureTests.DoTestSameNamedLive(AUse64Bit, AUseTd32: Boolean);
const
  TextArg = 'text';   // the argument ClosuresProbe passes to the second overload
var
  Debugger: TDebugger;
  Where   : String;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['overload first outer', 'overload first body',
    'overload second outer', 'overload second body']);
  try
    for Where in TArray<String>.Create('outer', 'body') do
    begin
      WaitForMarker(Debugger, AUse64Bit, 'overload first ' + Where);
      Expect(Debugger, 'LClPick', IntToStr(Seed + 41));
      Expect(Debugger, 'AValue', IntToStr(Seed));
      ExpectNoMismatch('overload first ' + Where);
      Debugger.ResumeExecution;
    end;
    for Where in TArray<String>.Create('outer', 'body') do
    begin
      WaitForMarker(Debugger, AUse64Bit, 'overload second ' + Where);
      Expect(Debugger, 'LClPick', IntToStr(Length(TextArg) + 42));
      Expect(Debugger, 'LClWide', IntToStr(Length(TextArg) + 1));
      Expect(Debugger, 'AText', TextArg);
      ExpectNoMismatch('overload second ' + Where);
      Debugger.ResumeExecution;
    end;
  finally
    Debugger.Free;
  end;

  Debugger := StartSession(AUse64Bit, AUseTd32, ['overload third outer', 'overload third body',
    'same name outer', 'same name body']);
  try
    for Where in TArray<String>.Create('outer', 'body') do
    begin
      WaitForMarker(Debugger, AUse64Bit, 'overload third ' + Where);
      Expect(Debugger, 'LClPick', IntToStr(Ord(True) + 43));
      Expect(Debugger, 'LClA', IntToStr(Ord(True) + 1));
      Expect(Debugger, 'LClB', IntToStr(Ord(True) + 2));
      Expect(Debugger, 'AFlag', 'True');
      ExpectNoMismatch('overload third ' + Where);
      Debugger.ResumeExecution;
    end;
    for Where in TArray<String>.Create('outer', 'body') do
    begin
      WaitForMarker(Debugger, AUse64Bit, 'same name ' + Where);
      Expect(Debugger, 'LClMine', IntToStr(Seed + 51));
      Expect(Debugger, 'LClShared', IntToStr(Seed + 52));
      ExpectNoMismatch('same name ' + Where);
      Debugger.ResumeExecution;
    end;
  finally
    Debugger.Free;
  end;

  Debugger := StartSession(AUse64Bit, AUseTd32, ['other same name outer', 'other same name body']);
  try
    for Where in TArray<String>.Create('outer', 'body') do
    begin
      WaitForMarker(Debugger, AUse64Bit, 'other same name ' + Where);
      Expect(Debugger, 'LClShared', IntToStr(OtherSeed + 53));
      Expect(Debugger, 'LClTheirs', 'theirs');
      ExpectNoMismatch('other same name ' + Where);
      Debugger.ResumeExecution;
    end;
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   An anonymous method inside an anonymous method in a paused program.
///   The variables of the enclosing routine are reached through the field
///   ___Parent of the inner class; a plain name finds them.
/// </summary>
procedure TRsmClosureTests.DoTestNestedLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['nested outer', 'nested middle', 'nested inner']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'nested outer');
    Expect(Debugger, 'LClOuterVar', IntToStr(Seed + 61));
    ExpectNoMismatch('nested outer');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'nested middle');
    Expect(Debugger, 'LClInnerVar', IntToStr(Seed + 62));
    Expect(Debugger, 'LClOuterVar', IntToStr(Seed + 61));
    Expect(Debugger, 'Self.LClOuterVar', IntToStr(Seed + 61));
    Expect(Debugger, '__frame.___Parent.LClOuterVar', IntToStr(Seed + 61));
    ExpectNoMismatch('nested middle');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'nested inner');
    Expect(Debugger, 'LClInnerVar', IntToStr(Seed + 62));
    Expect(Debugger, 'LClOuterVar', IntToStr(Seed + 61));
    Expect(Debugger, 'Self.___Parent.LClOuterVar', IntToStr(Seed + 61));
    ExpectNoMismatch('nested inner');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A method with an anonymous method in a paused program: in the method
///   Self is the object. In the body of the anonymous method the Self of
///   the symbol file is the instance of the class of captured variables,
///   whose field Self is the object; evaluate reads a member of the object
///   behind Self there as well, and the chain written out still works
///   (Test.DPT.ClosureSelf has the cases). And the body of an anonymous
///   method of a generic class's method.
/// </summary>
procedure TRsmClosureTests.DoTestMethodAndGenericLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, ['method outer', 'method body', 'generic body']);
  try
    WaitForMarker(Debugger, AUse64Bit, 'method outer');
    Expect(Debugger, 'LClLocal', IntToStr(Seed + 73));
    Expect(Debugger, 'AAdd', IntToStr(Seed + 72));
    Expect(Debugger, 'Self.FClBase', IntToStr(Seed + 71));
    Expect(Debugger, 'Self.FClPoint.ClY', IntToStr(Seed + 73));
    Expect(Debugger, 'Self.FClColor', 'clcBlue (2)');
    ExpectNoMismatch('method outer');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'method body');
    Expect(Debugger, 'LClLocal', IntToStr(Seed + 73));
    Expect(Debugger, 'AAdd', IntToStr(Seed + 72));
    Expect(Debugger, 'Self.Self.FClBase', IntToStr(Seed + 71));
    Expect(Debugger, 'Self.Self.FClPoint.ClY', IntToStr(Seed + 73));
    Expect(Debugger, 'Self.Self.FClColor', 'clcBlue (2)');
    Expect(Debugger, 'Self.FClBase', IntToStr(Seed + 71));
    Expect(Debugger, 'Self.FClColor', 'clcBlue (2)');
    ExpectNoMismatch('method body');
    Debugger.ResumeExecution;
    WaitForMarker(Debugger, AUse64Bit, 'generic body');
    Expect(Debugger, 'ACount', IntToStr(Seed + 82));
    Expect(Debugger, 'Self.Self.FClItem', IntToStr(Seed + 81));
    Expect(Debugger, 'Self.FClItem', IntToStr(Seed + 81));
    ExpectNoMismatch('generic body');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The list of variables of a paused routine names what an anonymous
///   method captured. In the routine that creates the anonymous method
///   these are the fields of the instance in __frame, in the body of the
///   anonymous method those of Self, each with its declared type and the
///   bytes read from the instance. A captured parameter is listed once,
///   with the value of the field the routine works with and not with the
///   value it was called with. What is not captured stays the local it
///   is. In a method the class captures Self: in the method that is the
///   one Self of the list, in the body there are two -- the instance of
///   the class, a local, and the object, captured.
/// </summary>
procedure TRsmClosureTests.DoTestListCaptured(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  List    : TArray<TLocalVar>;

  procedure ExpectCapturesOf(const ACapturedIn: String);
  begin
    ExpectListed(List, 'LClCount', ACapturedIn, 'Integer', Seed + 1, 4);
    ExpectListed(List, 'LClPoint', ACapturedIn, 'TClPoint', Seed + 2, 4);
    ExpectListed(List, 'LClColor', ACapturedIn, 'TClColor', 1, 1);
    ExpectListed(List, 'LClShort', ACapturedIn, 'ShortInt', -Seed - 4, 1);
    ExpectListed(List, 'LClByte', ACapturedIn, 'Byte', Seed + 5, 1);
    ExpectListed(List, 'LClText', ACapturedIn, 'UnicodeString', 0, 0);
    ExpectListed(List, 'AStep', ACapturedIn, 'Integer', Seed + 7 + 1000, 4);
    ExpectCapturedCount(List, 7);
  end;

  procedure ExpectCapturesOfMethod(const ACapturedIn: String);
  begin
    ExpectListed(List, 'Self', ACapturedIn, 'TClHost', 0, 0);
    ExpectListed(List, 'AAdd', ACapturedIn, 'Integer', Seed + 72, 4);
    ExpectListed(List, 'LClLocal', ACapturedIn, 'Integer', Seed + 73, 4);
    ExpectCapturedCount(List, 3);
  end;

begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUse64Bit, True, ['outer', 'body', 'method outer', 'method body']);
  try
    List := ListAt(Debugger, 'outer');
    ExpectCapturesOf(FrameLocal);
    ExpectPlain(List, ['ASeed', 'AText', 'LClFunc', 'LClNarrow', 'LClPlain', FrameLocal, '$life']);
    ExpectNoPlain(List, ['AStep', 'LClCount']);
    ExpectNoMismatch('outer');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'body');
    ExpectCapturesOf('Self');
    ExpectPlain(List, ['Self']);
    ExpectNoMismatch('body');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'method outer');
    ExpectCapturesOfMethod(FrameLocal);
    ExpectPlain(List, [FrameLocal]);
    ExpectNoPlain(List, ['Self', 'AAdd']);
    ExpectNoMismatch('method outer');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'method body');
    ExpectCapturesOfMethod('Self');
    ExpectPlain(List, ['Self']);
    for var Entry: TLocalVar in List do
      if SameText(Entry.Name, 'Self') and not Entry.Captured then
      begin
        if not Entry.TypeName.Contains(ClosureMark) then
          FMismatches.Add(Format('The local Self has the type "%s", expected a class of captured variables',
            [Entry.TypeName]));
        for var Other: TLocalVar in List do
          if SameText(Other.Name, 'Self') and Other.Captured and SameBytes(Other.RawBytes, Entry.RawBytes) then
            FMismatches.Add('The captured Self and the local Self are the same reference');
      end;
    ExpectNoMismatch('method body');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The list of variables where anonymous methods are nested, and for
///   captured inline variables. The variables of an enclosing routine are
///   listed too, each once, with the shortest way to the instance that
///   holds them: in the body in the middle through Self, in the innermost
///   body through the field of Self that leads to the enclosing class.
///   That field itself is no variable and no entry.
/// </summary>
procedure TRsmClosureTests.DoTestListNested(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  List    : TArray<TLocalVar>;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUse64Bit, True, ['inline outer', 'nested outer', 'nested middle', 'nested inner']);
  try
    for var Pass: Integer := 1 to 2 do
    begin
      List := ListAt(Debugger, 'inline outer');
      ExpectListed(List, 'LClTop', FrameLocal, 'Integer', Seed + 21, 4);
      ExpectListed(List, 'LClBlock', FrameLocal, 'Integer', Seed + 22 + Pass, 4);
      ExpectCapturedCount(List, 2);
      ExpectPlain(List, ['ASeed', 'LClFunc', 'LClIndex', FrameLocal]);
      ExpectNoMismatch(Format('inline outer, pass %d', [Pass]));
      Debugger.ResumeExecution;
    end;

    List := ListAt(Debugger, 'nested outer');
    ExpectListed(List, 'LClOuterVar', FrameLocal, 'Integer', Seed + 61, 4);
    ExpectListed(List, 'ASeed', FrameLocal, 'Integer', Seed, 4);
    ExpectCapturedCount(List, 2);
    ExpectPlain(List, ['LClOuterFunc', FrameLocal]);
    ExpectNoPlain(List, ['ASeed']);
    ExpectNoMismatch('nested outer');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'nested middle');
    ExpectListed(List, 'LClInnerVar', FrameLocal, 'Integer', Seed + 62, 4);
    ExpectListed(List, 'LClOuterVar', 'Self', 'Integer', Seed + 61, 4);
    ExpectListed(List, 'ASeed', 'Self', 'Integer', Seed, 4);
    ExpectCapturedCount(List, 3);
    ExpectPlain(List, ['LClInnerFunc', 'Self', FrameLocal]);
    ExpectNoMismatch('nested middle');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'nested inner');
    ExpectListed(List, 'LClInnerVar', 'Self', 'Integer', Seed + 62, 4);
    ExpectListed(List, 'LClOuterVar', 'Self.' + ParentField, 'Integer', Seed + 61, 4);
    ExpectListed(List, 'ASeed', 'Self.' + ParentField, 'Integer', Seed, 4);
    ExpectCapturedCount(List, 3);
    ExpectPlain(List, ['Self']);
    ExpectNoMismatch('nested inner');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Two captured inline variables of one name are two entries of the
///   list, told apart by type and field offset, each with its own value:
///   listing both is no guess. And the guard: a routine whose anonymous
///   method captures nothing has the list of its locals, nothing more.
///   On the way there, the body of an anonymous method that a method of
///   a generic class creates.
/// </summary>
procedure TRsmClosureTests.DoTestListTwins(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  List    : TArray<TLocalVar>;

  procedure ExpectTwins(const ACapturedIn: String);
  var
    Narrow: Integer;
    Wide  : Integer;
  begin
    Narrow := -1;
    Wide := -1;
    for var I: Integer := 0 to High(List) do
      if List[I].Captured and SameText(List[I].Name, TwinField) and (List[I].CapturedIn = ACapturedIn) then
        if List[I].TypeName = 'Integer' then
          Narrow := I
        else if List[I].TypeName = 'Int64' then
          Wide := I;
    ExpectCapturedCount(List, 2);
    if (Narrow < 0) or (Wide < 0) then
    begin
      FMismatches.Add(Format('%s: expected an Integer and an Int64 captured in %s', [TwinField, ACapturedIn]));
      Exit;
    end;
    if List[Narrow].FieldOffset = List[Wide].FieldOffset then
      FMismatches.Add(TwinField + ': both entries have the same field offset');
    if (Length(List[Narrow].RawBytes) < 4) or (RawValue(List[Narrow].RawBytes, 4) <> Seed + 31) then
      FMismatches.Add(TwinField + ': the Integer does not have the value of the first block');
    if (Length(List[Wide].RawBytes) < 8) or (RawValue(List[Wide].RawBytes, 8) <> Seed + 32) then
      FMismatches.Add(TwinField + ': the Int64 does not have the value of the second block');
  end;

begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUse64Bit, True, ['generic body', 'no capture', 'twin second outer',
    'twin second body']);
  try
    // The body of an anonymous method of a generic class's method.
    List := ListAt(Debugger, 'generic body');
    ExpectListed(List, 'Self', 'Self', BoxOfInt, 0, 0);
    ExpectListed(List, 'ACount', 'Self', 'Integer', Seed + 82, 4);
    ExpectCapturedCount(List, 2);
    ExpectPlain(List, ['Self']);
    ExpectNoMismatch('generic body');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'no capture');
    ExpectCapturedCount(List, 0);
    ExpectPlain(List, ['LClFunc']);
    if Length(List) <> Length(Debugger.GetLocals(Debugger.LastThreadHit)) then
      FMismatches.Add('The list is not the list of the locals');
    ExpectNoMismatch('no capture');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'twin second outer');
    ExpectTwins(FrameLocal);
    ExpectPlain(List, ['ASeed', 'LClFunc', FrameLocal]);
    ExpectNoMismatch('twin second outer');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'twin second body');
    ExpectTwins('Self');
    ExpectPlain(List, ['Self']);
    ExpectNoMismatch('twin second body');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A captured inline variable and an inline variable of the same name
///   that another block declares and no anonymous method captures: a field
///   and a local. The local is no parameter, so the field does not take
///   its place -- the list has both. The .rsm does not say which block a
///   line belongs to, so without TD32 evaluate does not choose between
///   them. The TD32 information records the block of the local (the
///   captured variable has none): in front of it the local is not declared
///   yet and the name is the captured variable, inside it the name is the
///   local (Test.DPT.InlineBlocks has the blocks themselves).
///   Written behind __frame the name is the field. In the body of the
///   anonymous method there is only the field. And on the first line of a
///   routine, before the instance exists, nothing is listed as captured.
/// </summary>
procedure TRsmClosureTests.DoTestListMixed(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
  List    : TArray<TLocalVar>;

  procedure ExpectBoth(const AWhere: String; ALocalAssigned: Boolean);
  const
    // Where the paused line is, seen from the block of the local: in
    // front of it in the first block, inside it in the second.
    LocalScope: array[Boolean] of TLocalBlockScope = (lbsBefore, lbsInside);
    ReadValue : array[Boolean] of Integer = (Seed + 91, Seed + 92);
  var
    Actual  : String;
    Expected: TLocalBlockScope;
  begin
    Expected := lbsNoBlock;
    if AUseTd32 then
      Expected := LocalScope[ALocalAssigned];
    ExpectListed(List, MixField, FrameLocal, 'Integer', Seed + 91, 4);
    ExpectCapturedCount(List, 1);
    ExpectPlain(List, [MixField, 'ASeed', 'LClFunc', FrameLocal]);
    for var Entry: TLocalVar in List do
      if SameText(Entry.Name, MixField) and not Entry.Captured then
      begin
        if Entry.TypeName <> 'Int64' then
          FMismatches.Add(Format('The local %s has the type "%s", expected Int64', [MixField, Entry.TypeName]));
        if ALocalAssigned and ((Length(Entry.RawBytes) < 8) or (RawValue(Entry.RawBytes, 8) <> Seed + 92)) then
          FMismatches.Add(Format('The local %s does not have the value of the second block', [MixField]));
        if Entry.BlockScope <> Expected then
          FMismatches.Add(Format('The local %s is listed with another position relative to its block ' +
            'than expected (%d / %d)', [MixField, Ord(Entry.BlockScope), Ord(Expected)]));
      end;
    if AUseTd32 then
      Expect(Debugger, MixField, IntToStr(ReadValue[ALocalAssigned]))
    else
    begin
      Actual := TryEvaluate(Debugger, MixField);
      if not (Actual.StartsWith('<failed: "' + MixField + '" names ') and Actual.Contains('Int64') and
              Actual.Contains('Integer') and Actual.Contains(FrameLocal + '.' + MixField)) then
        FMismatches.Add(Format('%s: expected to be declined with the local and the field named, got "%s"',
          [MixField, Actual]));
    end;
    Expect(Debugger, FrameLocal + '.' + MixField, IntToStr(Seed + 91));
    Expect(Debugger, 'ASeed', IntToStr(Seed));
    ExpectNoMismatch(AWhere);
  end;

begin
  FUse64Bit := AUse64Bit;
  // In the order the program reaches them.
  Debugger := StartSession(AUse64Bit, AUseTd32, ['entry', 'mixed first', 'mixed body', 'mixed second']);
  try
    List := ListAt(Debugger, 'entry');
    ExpectCapturedCount(List, 0);
    ExpectPlain(List, ['ASeed', 'AStep', 'AText', 'LClPlain', FrameLocal]);
    // evaluate reads the parameter as the list has it, and not a field of
    // whatever __frame holds before the routine has made its instance.
    for var Entry: TLocalVar in List do
      if SameText(Entry.Name, 'AStep') and (not Entry.Captured) and (Length(Entry.RawBytes) >= 4) then
        Expect(Debugger, 'AStep', IntToStr(RawValue(Entry.RawBytes, 4)));
    ExpectNoMismatch('entry');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'mixed first');
    ExpectBoth('mixed first', False);
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'mixed body');
    ExpectListed(List, MixField, 'Self', 'Integer', Seed + 91, 4);
    ExpectCapturedCount(List, 1);
    ExpectNoPlain(List, [MixField]);
    Expect(Debugger, MixField, IntToStr(Seed + 91));
    ExpectNoMismatch('mixed body');
    Debugger.ResumeExecution;

    List := ListAt(Debugger, 'mixed second');
    ExpectBoth('mixed second', True);
  finally
    Debugger.Free;
  end;
end;

procedure TRsmClosureTests.TestCapturedVariablesAreFields32;
begin
  DoTestCapturedVariablesAreFields(False);
end;

procedure TRsmClosureTests.TestFieldRecordLeads32;
begin
  DoTestFieldRecordLeads(False);
end;

procedure TRsmClosureTests.TestSameNamedClasses32;
begin
  DoTestSameNamedClasses(False);
end;

procedure TRsmClosureTests.TestSameNamedClassInTwoUnits32;
begin
  DoTestSameNamedClassInTwoUnits(False);
end;

procedure TRsmClosureTests.TestNestedAndGeneric32;
begin
  DoTestNestedAndGeneric(False);
end;

procedure TRsmClosureTests.TestLeakageGuards32;
begin
  DoTestLeakageGuards(False);
end;

procedure TRsmClosureTests.TestTwinInlineVariables32;
begin
  DoTestTwinInlineVariables(False);
end;

procedure TRsmClosureTests.TestClosureClassInvariants32;
begin
  DoTestClosureClassInvariants(False);
end;

procedure TRsmClosureTests.TestTwinLive32;
begin
  DoTestTwinLive(False, True);
end;

procedure TRsmClosureTests.TestTwinLiveRsmOnly32;
begin
  DoTestTwinLive(False, False);
end;

procedure TRsmClosureTests.TestCapturedLive32;
begin
  DoTestCapturedLive(False, True);
end;

procedure TRsmClosureTests.TestCapturedLiveRsmOnly32;
begin
  DoTestCapturedLive(False, False);
end;

procedure TRsmClosureTests.TestInlineLive32;
begin
  DoTestInlineLive(False, True);
end;

procedure TRsmClosureTests.TestInlineLiveRsmOnly32;
begin
  DoTestInlineLive(False, False);
end;

procedure TRsmClosureTests.TestSameNamedLive32;
begin
  DoTestSameNamedLive(False, True);
end;

procedure TRsmClosureTests.TestSameNamedLiveRsmOnly32;
begin
  DoTestSameNamedLive(False, False);
end;

procedure TRsmClosureTests.TestNestedLive32;
begin
  DoTestNestedLive(False, True);
end;

procedure TRsmClosureTests.TestNestedLiveRsmOnly32;
begin
  DoTestNestedLive(False, False);
end;

procedure TRsmClosureTests.TestMethodAndGenericLive32;
begin
  DoTestMethodAndGenericLive(False, True);
end;

procedure TRsmClosureTests.TestMethodAndGenericLiveRsmOnly32;
begin
  DoTestMethodAndGenericLive(False, False);
end;

procedure TRsmClosureTests.TestListCaptured32;
begin
  DoTestListCaptured(False);
end;

procedure TRsmClosureTests.TestListNested32;
begin
  DoTestListNested(False);
end;

procedure TRsmClosureTests.TestListTwins32;
begin
  DoTestListTwins(False);
end;

procedure TRsmClosureTests.TestListMixed32;
begin
  DoTestListMixed(False, True);
end;

procedure TRsmClosureTests.TestListMixedRsmOnly32;
begin
  DoTestListMixed(False, False);
end;

{$IFDEF CPUX64}
procedure TRsmClosureTests.TestCapturedVariablesAreFields64;
begin
  DoTestCapturedVariablesAreFields(True);
end;

procedure TRsmClosureTests.TestFieldRecordLeads64;
begin
  DoTestFieldRecordLeads(True);
end;

procedure TRsmClosureTests.TestSameNamedClasses64;
begin
  DoTestSameNamedClasses(True);
end;

procedure TRsmClosureTests.TestSameNamedClassInTwoUnits64;
begin
  DoTestSameNamedClassInTwoUnits(True);
end;

procedure TRsmClosureTests.TestNestedAndGeneric64;
begin
  DoTestNestedAndGeneric(True);
end;

procedure TRsmClosureTests.TestLeakageGuards64;
begin
  DoTestLeakageGuards(True);
end;

procedure TRsmClosureTests.TestTwinInlineVariables64;
begin
  DoTestTwinInlineVariables(True);
end;

procedure TRsmClosureTests.TestClosureClassInvariants64;
begin
  DoTestClosureClassInvariants(True);
end;

procedure TRsmClosureTests.TestTwinLive64;
begin
  DoTestTwinLive(True, True);
end;

procedure TRsmClosureTests.TestTwinLiveRsmOnly64;
begin
  DoTestTwinLive(True, False);
end;

procedure TRsmClosureTests.TestCapturedLive64;
begin
  DoTestCapturedLive(True, True);
end;

procedure TRsmClosureTests.TestCapturedLiveRsmOnly64;
begin
  DoTestCapturedLive(True, False);
end;

procedure TRsmClosureTests.TestInlineLive64;
begin
  DoTestInlineLive(True, True);
end;

procedure TRsmClosureTests.TestInlineLiveRsmOnly64;
begin
  DoTestInlineLive(True, False);
end;

procedure TRsmClosureTests.TestSameNamedLive64;
begin
  DoTestSameNamedLive(True, True);
end;

procedure TRsmClosureTests.TestSameNamedLiveRsmOnly64;
begin
  DoTestSameNamedLive(True, False);
end;

procedure TRsmClosureTests.TestNestedLive64;
begin
  DoTestNestedLive(True, True);
end;

procedure TRsmClosureTests.TestNestedLiveRsmOnly64;
begin
  DoTestNestedLive(True, False);
end;

procedure TRsmClosureTests.TestMethodAndGenericLive64;
begin
  DoTestMethodAndGenericLive(True, True);
end;

procedure TRsmClosureTests.TestMethodAndGenericLiveRsmOnly64;
begin
  DoTestMethodAndGenericLive(True, False);
end;

procedure TRsmClosureTests.TestListCaptured64;
begin
  DoTestListCaptured(True);
end;

procedure TRsmClosureTests.TestListNested64;
begin
  DoTestListNested(True);
end;

procedure TRsmClosureTests.TestListTwins64;
begin
  DoTestListTwins(True);
end;

procedure TRsmClosureTests.TestListMixed64;
begin
  DoTestListMixed(True, True);
end;

procedure TRsmClosureTests.TestListMixedRsmOnly64;
begin
  DoTestListMixed(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmClosureTests);

end.
