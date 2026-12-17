// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.InlineBlocks;

// Pins for inline variables that several blocks of one routine declare
// under the same name (DPT.Rsm.Format.md, "Inline variables and their
// blocks").
//
// Such a routine has two locals of one name. The .rsm writes a record
// for each, in the order of the blocks, and marks both as inline
// variables -- but nothing in the record says which part of the
// routine's code a variable belongs to. The TD32 information does: every
// block with a variable of its own is a block record with a code range,
// and the variable's record stands inside it.
//
// A block there is the scope of one inline variable: its range begins at
// the declaration and ends with the block that contains it. The range of
// a for loop's variable is the exception -- it ends where the body of the
// loop begins, so a line of the body is behind it.
//
// With TD32 the debugger therefore reads a name as the variable whose
// block began last at the paused line; the others of the name give way.
// Without it, it does not choose: evaluate declines the name and names
// the candidates. The list of variables always has all of them.
//
// The fixture DebugTarget.InlineBlocks.pas declares the routines.
// Breakpoint lines are looked up through the "// IB-BP: <name>" marker
// comments; the expected values follow from the seed DebugTarget.dpr
// passes to the probe.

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
  DPT.Td32.Reader;

type

  [TestFixture]
  TInlineBlockTests = class
  private
    FMismatches: TStringList;
    FUse64Bit  : Boolean;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectDeclined(ADebugger: TDebugger; const AName: String; const AParts: array of String);
    procedure ExpectListed(ADebugger: TDebugger; const AName, ATypeName: String; AScope: TLocalBlockScope);
    procedure ExpectNoMismatch(const AWhere: String);
    procedure ExpectResolved(ADebugger: TDebugger; const AName: String; ACount: Integer);
    procedure ExpectTd32Block(ADebugger: TDebugger; const AName: String; AOrdinal: Integer;
      AExpected: TLocalBlockScope);
    function  MarkerLine(const AMarker: String): Integer;
    function  PausedSegmentOffset(ADebugger: TDebugger): UInt32;
    function  ResolveExePath: String;
    function  StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
    function  TryEvaluate(ADebugger: TDebugger; const AName: String): String;
    procedure WaitForMarker(ADebugger: TDebugger; const AMarker: String);
    procedure DoTestRecordsCarryNoBlock(AUse64Bit: Boolean);
    procedure DoTestTd32BlocksOfTheFile(AUse64Bit: Boolean);
    procedure DoTestSiblings(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestNested(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestLoops(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestRecords(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestHandlerVariables(AUse64Bit: Boolean);
    procedure DoTestDeepNesting(AUse64Bit: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestRecordsCarryNoBlock32;
    [Test]
    procedure TestTd32BlocksOfTheFile32;
    [Test]
    procedure TestSiblings32;
    [Test]
    procedure TestSiblingsRsmOnly32;
    [Test]
    procedure TestNested32;
    [Test]
    procedure TestNestedRsmOnly32;
    [Test]
    procedure TestLoops32;
    [Test]
    procedure TestLoopsRsmOnly32;
    [Test]
    procedure TestRecords32;
    [Test]
    procedure TestRecordsRsmOnly32;
    [Test]
    procedure TestHandlerVariables32;
    [Test]
    procedure TestDeepNesting32;
{$IFDEF CPUX64}
    [Test]
    procedure TestRecordsCarryNoBlock64;
    [Test]
    procedure TestTd32BlocksOfTheFile64;
    [Test]
    procedure TestSiblings64;
    [Test]
    procedure TestSiblingsRsmOnly64;
    [Test]
    procedure TestNested64;
    [Test]
    procedure TestNestedRsmOnly64;
    [Test]
    procedure TestLoops64;
    [Test]
    procedure TestLoopsRsmOnly64;
    [Test]
    procedure TestRecords64;
    [Test]
    procedure TestRecordsRsmOnly64;
    [Test]
    procedure TestHandlerVariables64;
    [Test]
    procedure TestDeepNesting64;
{$ENDIF}
  end;

implementation

const
  FixtureFile    = 'DebugTarget.InlineBlocks.pas';
  PauseTimeoutMs = 10000;
  // The argument DebugTarget.dpr passes to InlineBlocksProbe.
  Seed           = 170;
  // PE code section; a code address less this and the image base is the
  // offset the TD32 records count in.
  CodeSectionRVA = $1000;
  // The part beyond 32 bits of the Int64 variables of the fixture
  // (IbHigh there).
  High32 = Int64($100000000);
  // Blocks with a variable of their own in the routines of the fixture
  // unit: two in IbSiblings, three in IbNested, two in IbLoops, two in
  // IbRecords, seventy in IbMany.
  BlocksInFixtureUnit = 79;
  TwinName  = 'LIbTwin';
  InnerName = 'LIbInner';
  OuterName = 'LIbOuter';
  IndexName = 'LIbIndex';
  RecName   = 'LIbRec';
  // What evaluate says when it does not choose between locals of a name.
  NoBlockInfo  = 'does not say which block';
  NoBlockYet   = 'in front of all of those blocks';
  ScopeNames: array[TLocalBlockScope] of String = ('no block', 'before', 'inside', 'after');

{ TInlineBlockTests }

procedure TInlineBlockTests.Setup;
begin
  FMismatches := TStringList.Create;
end;

procedure TInlineBlockTests.TearDown;
begin
  FreeAndNil(FMismatches);
end;

function TInlineBlockTests.ResolveExePath: String;
var
  Dir: String;
begin
  if FUse64Bit then
    Dir := 'Win64\'
  else
    Dir := 'Win32\';
  Result := ExpandFileName('Projects\DPT\Test\' + Dir + 'DebugTarget.exe');
  if not FileExists(Result) then
    Result := ExpandFileName(Dir + 'DebugTarget.exe');
end;

/// <summary>
///   The line of the fixture that ends in the marker comment of AMarker.
/// </summary>
function TInlineBlockTests.MarkerLine(const AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// IB-BP: ' + AMarker;
  Source := ExpandFileName(ExtractFilePath(ResolveExePath) + '..\' + FixtureFile);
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
///   Starts the fixture under a fresh debugger with one breakpoint per
///   marker, in the order the program reaches them, and resumes it from
///   the entry point. The caller owns the debugger. AUseTd32 False makes
///   the session ignore the TD32 information of the fixture, as for an
///   executable built without it.
/// </summary>
function TInlineBlockTests.StartSession(AUseTd32: Boolean; const AMarkers: array of String): TDebugger;
var
  ExePath: String;
begin
  ExePath := ResolveExePath;
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(ExePath, '.map'));
    Result.LoadDebugInfoFromExe(ExePath);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    for var Marker: String in AMarkers do
      Assert.IsTrue(Result.SetBreakpoint(FixtureFile, MarkerLine(Marker)),
        'Could not set the breakpoint for marker ' + Marker);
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
procedure TInlineBlockTests.WaitForMarker(ADebugger: TDebugger; const AMarker: String);
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AMarker), Stack[0].LineNumber, 'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   The paused code address as the offset the TD32 records count in.
/// </summary>
function TInlineBlockTests.PausedSegmentOffset(ADebugger: TDebugger): UInt32;
begin
  Result := UInt32(ADebugger.GetRegisters(ADebugger.LastThreadHit).Eip - ADebugger.BaseAddress - CodeSectionRVA);
end;

/// <summary>
///   evaluate without a type argument; the value, or a text in angle
///   brackets when the call fails.
/// </summary>
function TInlineBlockTests.TryEvaluate(ADebugger: TDebugger; const AName: String): String;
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
procedure TInlineBlockTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
begin
  Actual := TryEvaluate(ADebugger, AName);
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
end;

/// <summary>
///   Notes a mismatch unless evaluate declines AName as the name of
///   several locals, with every text of AParts in the hint.
/// </summary>
procedure TInlineBlockTests.ExpectDeclined(ADebugger: TDebugger; const AName: String;
  const AParts: array of String);
var
  Actual : String;
  Leading: String;
  Ok     : Boolean;
begin
  Actual := TryEvaluate(ADebugger, AName);
  // Of a field chain it is the first name that the hint is about.
  Leading := AName;
  if Leading.IndexOf('.') > 0 then
    Leading := Leading.Substring(0, Leading.IndexOf('.'));
  Ok := Actual.StartsWith('<failed: "' + Leading + '" names 2 local variables');
  for var Part: String in AParts do
    Ok := Ok and Actual.Contains(Part);
  if not Ok then
    FMismatches.Add(Format('%s: expected to be declined as the name of two locals (%s), got "%s"',
      [AName, String.Join(' / ', AParts), Actual]));
end;

/// <summary>
///   Notes a mismatch unless the list of variables has exactly one local
///   AName of the type ATypeName, and with the block scope AScope.
/// </summary>
procedure TInlineBlockTests.ExpectListed(ADebugger: TDebugger; const AName, ATypeName: String;
  AScope: TLocalBlockScope);
var
  Hits: Integer;
begin
  Hits := 0;
  for var Entry: TLocalVar in ADebugger.GetLocalsAndCaptured(ADebugger.LastThreadHit) do
    if SameText(Entry.Name, AName) and (Entry.TypeName = ATypeName) then
    begin
      Inc(Hits);
      if Entry.BlockScope <> AScope then
        FMismatches.Add(Format('%s: %s is listed with the block scope "%s", expected "%s"',
          [AName, ATypeName, ScopeNames[Entry.BlockScope], ScopeNames[AScope]]));
    end;
  if Hits <> 1 then
    FMismatches.Add(Format('%s: %s is listed %d times, expected 1', [AName, ATypeName, Hits]));
end;

/// <summary>
///   Notes a mismatch unless the locals a name is resolved with
///   (GetLocals) have ACount of the name AName.
/// </summary>
procedure TInlineBlockTests.ExpectResolved(ADebugger: TDebugger; const AName: String; ACount: Integer);
var
  Hits: Integer;
begin
  Hits := 0;
  for var Entry: TLocalVar in ADebugger.GetLocals(ADebugger.LastThreadHit) do
    if SameText(Entry.Name, AName) then
      Inc(Hits);
  if Hits <> ACount then
    FMismatches.Add(Format('%s: %d locals of the name are left to resolve it with, expected %d',
      [AName, Hits, ACount]));
end;

/// <summary>
///   Notes a mismatch unless the TD32 routine the program is paused in has
///   an AOrdinal-th local AName (counted from 1) that stands in a block
///   record whose code range lies within the routine's, and the paused
///   address is in front of that range, in it or behind it (AExpected).
/// </summary>
procedure TInlineBlockTests.ExpectTd32Block(ADebugger: TDebugger; const AName: String;
  AOrdinal: Integer; AExpected: TLocalBlockScope);
var
  Actual : TLocalBlockScope;
  Local  : TTd32Local;
  Ordinal: Integer;
  Proc   : TTd32Proc;
  ProcIdx: Integer;
  SegOff : UInt32;
begin
  // A session that ignores the TD32 information has no reader for it.
  if not ADebugger.UseTd32 then Exit;
  SegOff := PausedSegmentOffset(ADebugger);
  ProcIdx := ADebugger.Td32Reader.FindProcContaining(SegOff);
  if ProcIdx < 0 then
  begin
    FMismatches.Add('No TD32 routine at the paused address');
    Exit;
  end;
  Proc := ADebugger.Td32Reader.Procs[ProcIdx];
  Ordinal := 0;
  for var I: Integer := 0 to Proc.Locals.Count - 1 do
  begin
    Local := Proc.Locals[I];
    if not SameText(Local.Name, AName) then Continue;
    Inc(Ordinal);
    if Ordinal <> AOrdinal then Continue;
    if Local.BlockSize = 0 then
      FMismatches.Add(Format('TD32 %s #%d: no block', [AName, AOrdinal]))
    else if (Local.BlockOffset < Proc.SegmentOffset) or
            (Local.BlockOffset + Local.BlockSize > Proc.SegmentOffset + Proc.Size) then
      FMismatches.Add(Format('TD32 %s #%d: the block lies outside the routine', [AName, AOrdinal]))
    else
    begin
      if SegOff < Local.BlockOffset then
        Actual := lbsBefore
      else if SegOff < Local.BlockOffset + Local.BlockSize then
        Actual := lbsInside
      else
        Actual := lbsAfter;
      if Actual <> AExpected then
        FMismatches.Add(Format('TD32 %s #%d: the paused address is %s the block, expected %s',
          [AName, AOrdinal, ScopeNames[Actual], ScopeNames[AExpected]]));
    end;
    Exit;
  end;
  FMismatches.Add(Format('TD32: the routine has %d locals %s, expected at least %d', [Ordinal, AName, AOrdinal]));
end;

/// <summary>
///   Fails with every mismatch noted since the last call.
/// </summary>
procedure TInlineBlockTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   What the .rsm says about two inline variables of one name: the
///   routine has a local record for each, in the order of the blocks,
///   with its own type and frame offset -- also where the types are the
///   same (the two loop variables). The bytes between the name and the
///   type are the same in both records: the form, a zero, and the two
///   bytes that mark an inline variable. Nothing there tells one block
///   from the other.
/// </summary>
procedure TInlineBlockTests.DoTestRecordsCarryNoBlock(AUse64Bit: Boolean);
var
  Reader: TRsmReader;

  procedure ExpectTwoLocals(const ARoutine, AName, AFirstType, ASecondType: String);
  const
    // Zero, then the count 1 and the byte $04 of an inline variable.
    InlineMark: array[0..2] of Byte = ($00, $01, $04);
  var
    Leads   : array[0..1] of String;
    Local   : TRsmLocal;
    Offsets : array[0..1] of Int32;
    Pos     : NativeUInt;
    Proc    : TRsmProc;
    ProcIdx : Integer;
    Seen    : Integer;
    TypeName: String;
    Types   : array[0..1] of String;
  begin
    ProcIdx := Reader.FindProcByName(ARoutine);
    if ProcIdx < 0 then
    begin
      FMismatches.Add(ARoutine + ': not in the reader');
      Exit;
    end;
    Proc := Reader.Procs[ProcIdx];
    Seen := 0;
    for var I: Integer := 0 to Proc.Locals.Count - 1 do
    begin
      Local := Proc.Locals[I];
      if not SameText(Local.Name, AName) then Continue;
      if Seen < 2 then
      begin
        Reader.ResolveProcTypeIndex(ProcIdx, Local.TypeIdx, TypeName);
        Types[Seen] := TypeName;
        Offsets[Seen] := Local.BpOffset;
        // Tag, length of the name, the name; then the form (one byte in
        // these records) and the three bytes in question.
        Pos := Local.StreamOffset + 2 + NativeUInt(Length(Local.Name));
        Leads[Seen] := '';
        for var B: Integer := 0 to 3 do
          Leads[Seen] := Leads[Seen] + IntToHex(Reader.Scanner.ByteAt(NativeInt(Pos) + B), 2);
        for var B: Integer := 0 to High(InlineMark) do
          if Reader.Scanner.ByteAt(NativeInt(Pos) + 1 + B) <> InlineMark[B] then
            FMismatches.Add(Format('%s.%s #%d: not marked as an inline variable (%s)',
              [ARoutine, AName, Seen + 1, Leads[Seen]]));
        if Local.Kind <> lkBpRel then
          FMismatches.Add(Format('%s.%s #%d: not a local in the frame', [ARoutine, AName, Seen + 1]));
        if not Local.BlockScoped then
          FMismatches.Add(Format('%s.%s #%d: the reader does not have it as a local of a block',
            [ARoutine, AName, Seen + 1]));
      end;
      Inc(Seen);
    end;
    if Seen <> 2 then
    begin
      FMismatches.Add(Format('%s: %d locals %s, expected 2', [ARoutine, Seen, AName]));
      Exit;
    end;
    if (Types[0] <> AFirstType) or (Types[1] <> ASecondType) then
      FMismatches.Add(Format('%s.%s: types "%s" and "%s", expected "%s" and "%s" in the order of the blocks',
        [ARoutine, AName, Types[0], Types[1], AFirstType, ASecondType]));
    if Offsets[0] = Offsets[1] then
      FMismatches.Add(Format('%s.%s: both locals have the frame offset %d', [ARoutine, AName, Offsets[0]]));
    if Leads[0] <> Leads[1] then
      FMismatches.Add(Format('%s.%s: the records differ in front of the type (%s / %s)',
        [ARoutine, AName, Leads[0], Leads[1]]));
  end;

begin
  FUse64Bit := AUse64Bit;
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath);
    ExpectTwoLocals('IbSiblings', TwinName, 'Integer', 'Int64');
    ExpectTwoLocals('IbNested', InnerName, 'Integer', 'Int64');
    ExpectTwoLocals('IbLoops', IndexName, 'Integer', 'Integer');
    ExpectTwoLocals('IbRecords', RecName, 'TIbFirst', 'TIbSecond');
    ExpectNoMismatch('the local records of the fixture routines');
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   The block records of the whole TD32 information of the fixture, the
///   run-time library's included: every local that stands in a block has
///   a block within its routine; and a block does not end its routine --
///   the locals behind the first block of the fixture routines are still
///   locals of those routines.
/// </summary>
procedure TInlineBlockTests.DoTestTd32BlocksOfTheFile(AUse64Bit: Boolean);
var
  Debugger: TDebugger;
  InBlocks: Integer;
  InUnit  : Integer;
  Local   : TTd32Local;
  Proc    : TTd32Proc;
  Td32    : TTd32Reader;

  function IsFixtureRoutine(const AName: String): Boolean;
  begin
    Result := AName.EndsWith('IbSiblings') or AName.EndsWith('IbNested') or AName.EndsWith('IbLoops') or
      AName.EndsWith('IbRecords') or AName.EndsWith('IbMany');
  end;

begin
  FUse64Bit := AUse64Bit;
  Debugger := TDebugger.Create;
  try
    Debugger.LoadDebugInfoFromExe(ResolveExePath);
    Td32 := Debugger.Td32Reader;
    Assert.IsNotNull(Td32, 'The fixture is expected to carry TD32 information');
    InBlocks := 0;
    InUnit := 0;
    for var P: Integer := 0 to Td32.Procs.Count - 1 do
    begin
      Proc := Td32.Procs[P];
      for var L: Integer := 0 to Proc.Locals.Count - 1 do
      begin
        Local := Proc.Locals[L];
        if Local.BlockSize = 0 then Continue;
        Inc(InBlocks);
        if IsFixtureRoutine(Proc.Name) then
          Inc(InUnit);
        if (Local.BlockOffset < Proc.SegmentOffset) or
           (Local.BlockOffset + Local.BlockSize > Proc.SegmentOffset + Proc.Size) then
          FMismatches.Add(Format('%s.%s: the block lies outside the routine', [Proc.Name, Local.Name]));
      end;
    end;
    ExpectNoMismatch('the blocks of the file');
    Assert.AreEqual(BlocksInFixtureUnit, InUnit, 'locals in a block in the routines of the fixture unit');
    Assert.IsTrue(InBlocks > InUnit, 'The run-time library has blocks with locals as well');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Two blocks side by side that each declare LIbTwin, in a paused
///   program. With TD32 the name is the variable whose block began last:
///   the Integer in the first block and on the line between the blocks
///   (its range is over there, but no other has begun), the Int64 in the
///   second; the other one is left out when the name is resolved. On the
///   line in front of both blocks neither is declared, and the name is
///   declined. Without TD32 the name is declined on every line. The list
///   of variables always has both, with the position of the paused line
///   relative to each block where TD32 gives it.
/// </summary>
procedure TInlineBlockTests.DoTestSiblings(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;

  procedure ExpectStop(const AMarker: String; AFirst, ASecond: TLocalBlockScope; const AValue: String);
  begin
    WaitForMarker(Debugger, AMarker);
    ExpectTd32Block(Debugger, TwinName, 1, AFirst);
    ExpectTd32Block(Debugger, TwinName, 2, ASecond);
    if AUseTd32 then
    begin
      ExpectListed(Debugger, TwinName, 'Integer', AFirst);
      ExpectListed(Debugger, TwinName, 'Int64', ASecond);
      if AValue <> '' then
      begin
        Expect(Debugger, TwinName, AValue);
        ExpectResolved(Debugger, TwinName, 1);
      end
      else
      begin
        ExpectDeclined(Debugger, TwinName, ['Integer', 'Int64', NoBlockYet]);
        ExpectResolved(Debugger, TwinName, 2);
      end;
    end
    else
    begin
      ExpectListed(Debugger, TwinName, 'Integer', lbsNoBlock);
      ExpectListed(Debugger, TwinName, 'Int64', lbsNoBlock);
      ExpectDeclined(Debugger, TwinName, ['Integer', 'Int64', NoBlockInfo]);
      ExpectResolved(Debugger, TwinName, 2);
    end;
    // A local of the routine's var section has no block, and is read as
    // ever.
    ExpectListed(Debugger, 'Result', 'Integer', lbsNoBlock);
    Expect(Debugger, 'ASeed', IntToStr(Seed));
    ExpectNoMismatch(AMarker);
    Debugger.ResumeExecution;
  end;

begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['sibling ahead', 'sibling first', 'sibling between', 'sibling second']);
  try
    ExpectStop('sibling ahead', lbsBefore, lbsBefore, '');
    ExpectStop('sibling first', lbsInside, lbsBefore, IntToStr(Seed + 11));
    ExpectStop('sibling between', lbsAfter, lbsBefore, IntToStr(Seed + 11));
    ExpectStop('sibling second', lbsAfter, lbsInside, IntToStr(Seed + 12 + High32));
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A block in a block: in the inner block the variable of the enclosing
///   block is in scope as well as the inner one, and the block of the
///   third variable -- of the inner one's name -- has not begun. Behind
///   the inner block the name of the inner variable is still that
///   variable, for want of a later one. In the third block it is the
///   Int64. A name that only one variable has is read wherever the line
///   is.
/// </summary>
procedure TInlineBlockTests.DoTestNested(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['nested inner', 'nested outer', 'nested sibling']);
  try
    WaitForMarker(Debugger, 'nested inner');
    ExpectTd32Block(Debugger, OuterName, 1, lbsInside);
    ExpectTd32Block(Debugger, InnerName, 1, lbsInside);
    ExpectTd32Block(Debugger, InnerName, 2, lbsBefore);
    Expect(Debugger, OuterName, IntToStr(Seed + 21));
    if AUseTd32 then
    begin
      Expect(Debugger, InnerName, IntToStr(Seed + 22));
      ExpectListed(Debugger, OuterName, 'Integer', lbsInside);
      ExpectListed(Debugger, InnerName, 'Integer', lbsInside);
      ExpectListed(Debugger, InnerName, 'Int64', lbsBefore);
    end
    else
    begin
      ExpectDeclined(Debugger, InnerName, ['Integer', 'Int64', NoBlockInfo]);
      ExpectListed(Debugger, OuterName, 'Integer', lbsNoBlock);
    end;
    ExpectNoMismatch('nested inner');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, 'nested outer');
    ExpectTd32Block(Debugger, OuterName, 1, lbsInside);
    ExpectTd32Block(Debugger, InnerName, 1, lbsAfter);
    ExpectTd32Block(Debugger, InnerName, 2, lbsBefore);
    Expect(Debugger, OuterName, IntToStr(Seed + 21));
    if AUseTd32 then
    begin
      Expect(Debugger, InnerName, IntToStr(Seed + 22));
      ExpectListed(Debugger, InnerName, 'Integer', lbsAfter);
    end
    else
      ExpectDeclined(Debugger, InnerName, ['Integer', 'Int64', NoBlockInfo]);
    ExpectNoMismatch('nested outer');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, 'nested sibling');
    ExpectTd32Block(Debugger, OuterName, 1, lbsAfter);
    ExpectTd32Block(Debugger, InnerName, 1, lbsAfter);
    ExpectTd32Block(Debugger, InnerName, 2, lbsInside);
    if AUseTd32 then
    begin
      Expect(Debugger, InnerName, IntToStr(Seed + 23 + High32));
      ExpectListed(Debugger, OuterName, 'Integer', lbsAfter);
    end
    else
      ExpectDeclined(Debugger, InnerName, ['Integer', 'Int64', NoBlockInfo]);
    Expect(Debugger, OuterName, IntToStr(Seed + 21));
    ExpectNoMismatch('nested sibling');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Two for loops with a loop variable of one name and one type: two
///   locals with a slot each. The range TD32 records for a loop variable
///   ends where the body begins, so a line of the body is behind the
///   range of its own loop's variable -- and still the name is that
///   variable, because its block is the one that began last.
/// </summary>
procedure TInlineBlockTests.DoTestLoops(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['loop first', 'loop second']);
  try
    WaitForMarker(Debugger, 'loop first');
    ExpectTd32Block(Debugger, IndexName, 1, lbsAfter);
    ExpectTd32Block(Debugger, IndexName, 2, lbsBefore);
    if AUseTd32 then
    begin
      Expect(Debugger, IndexName, IntToStr(Seed + 31));
      ExpectResolved(Debugger, IndexName, 1);
    end
    else
      ExpectDeclined(Debugger, IndexName, ['Integer', NoBlockInfo]);
    ExpectNoMismatch('loop first');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, 'loop second');
    ExpectTd32Block(Debugger, IndexName, 1, lbsAfter);
    ExpectTd32Block(Debugger, IndexName, 2, lbsAfter);
    if AUseTd32 then
    begin
      Expect(Debugger, IndexName, IntToStr(Seed + 32));
      ExpectResolved(Debugger, IndexName, 1);
    end
    else
      ExpectDeclined(Debugger, IndexName, ['Integer', NoBlockInfo]);
    ExpectNoMismatch('loop second');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A field chain that starts with a local of two blocks: the two
///   variables are records of two types that both have a field B, at
///   another offset and of another type. With TD32 the chain is read from
///   the slot and with the type of the variable whose block the program
///   is in; without, the first name is declined.
/// </summary>
procedure TInlineBlockTests.DoTestRecords(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  FUse64Bit := AUse64Bit;
  Debugger := StartSession(AUseTd32, ['record first', 'record second']);
  try
    WaitForMarker(Debugger, 'record first');
    ExpectTd32Block(Debugger, RecName, 1, lbsInside);
    ExpectTd32Block(Debugger, RecName, 2, lbsBefore);
    if AUseTd32 then
    begin
      Expect(Debugger, RecName + '.A', IntToStr(Seed + 41));
      Expect(Debugger, RecName + '.B', IntToStr(Seed + 42));
    end
    else
      ExpectDeclined(Debugger, RecName + '.B', ['TIbFirst', 'TIbSecond', NoBlockInfo]);
    ExpectNoMismatch('record first');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, 'record second');
    ExpectTd32Block(Debugger, RecName, 1, lbsAfter);
    ExpectTd32Block(Debugger, RecName, 2, lbsInside);
    if AUseTd32 then
    begin
      Expect(Debugger, RecName + '.B', IntToStr(Seed + 43 + High32));
      Expect(Debugger, RecName + '.C', IntToStr(Seed + 44));
    end
    else
      ExpectDeclined(Debugger, RecName + '.B', ['TIbFirst', 'TIbSecond', NoBlockInfo]);
    ExpectNoMismatch('record second');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Two exception handlers of one routine that each name their exception
///   variable E. The routine has two locals E as well, each with its own
///   slot -- but they are no inline variables: the .rsm does not mark them
///   as locals of a block, and the TD32 information has no block for
///   them. So neither file says which E a line belongs to; the name is
///   read as the first, which is right in the first handler. What it
///   yields in the second is not asserted: the slot of the first handler
///   holds there whatever it held last (DPT.Rsm.Format.md §6.86). The
///   list of variables has both.
/// </summary>
procedure TInlineBlockTests.DoTestHandlerVariables(AUse64Bit: Boolean);
const
  ExcName = 'E';
var
  Debugger: TDebugger;
  Proc    : TRsmProc;
  ProcIdx : Integer;
  Reader  : TRsmReader;
  Seen    : Integer;
  Td32Proc: TTd32Proc;
  TypeName: String;
begin
  FUse64Bit := AUse64Bit;
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath);
    ProcIdx := Reader.FindProcByName('IbHandlers');
    Assert.IsTrue(ProcIdx >= 0, 'IbHandlers is not in the reader');
    Proc := Reader.Procs[ProcIdx];
    Seen := 0;
    for var I: Integer := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[I].Name, ExcName) then
      begin
        Inc(Seen);
        Reader.ResolveProcTypeIndex(ProcIdx, Proc.Locals[I].TypeIdx, TypeName);
        if ((Seen = 1) and (TypeName <> 'EAbort')) or ((Seen = 2) and (TypeName <> 'Exception')) then
          FMismatches.Add(Format('E #%d has the type "%s"', [Seen, TypeName]));
        if Proc.Locals[I].BlockScoped then
          FMismatches.Add(Format('E #%d is marked as a local of a block', [Seen]));
        if Proc.Locals[I].Kind <> lkBpRel then
          FMismatches.Add(Format('E #%d is not a local in the frame', [Seen]));
      end;
    Assert.AreEqual(2, Seen, 'locals E of IbHandlers in the .rsm');
    ExpectNoMismatch('the records of the exception variables');
  finally
    Reader.Free;
  end;

  Debugger := StartSession(True, ['handler first', 'handler second']);
  try
    WaitForMarker(Debugger, 'handler first');
    Td32Proc := Debugger.Td32Reader.Procs[Debugger.Td32Reader.FindProcContaining(PausedSegmentOffset(Debugger))];
    Seen := 0;
    for var I: Integer := 0 to Td32Proc.Locals.Count - 1 do
      if SameText(Td32Proc.Locals[I].Name, ExcName) then
      begin
        Inc(Seen);
        if Td32Proc.Locals[I].BlockSize <> 0 then
          FMismatches.Add(Format('TD32 E #%d stands in a block', [Seen]));
      end;
    if Seen <> 2 then
      FMismatches.Add(Format('TD32: %d locals E, expected 2', [Seen]));
    ExpectListed(Debugger, ExcName, 'EAbort', lbsNoBlock);
    ExpectListed(Debugger, ExcName, 'Exception', lbsNoBlock);
    ExpectResolved(Debugger, ExcName, 2);
    // Not declined, although two locals have the name.
    if not TryEvaluate(Debugger, ExcName + '.Message').Contains(IntToStr(Seed + 61)) then
      FMismatches.Add('E.Message in the first handler: ' + TryEvaluate(Debugger, ExcName + '.Message'));
    ExpectNoMismatch('handler first');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, 'handler second');
    ExpectListed(Debugger, ExcName, 'EAbort', lbsNoBlock);
    ExpectListed(Debugger, ExcName, 'Exception', lbsNoBlock);
    ExpectNoMismatch('handler second');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   Inline variables declared one after the other in one statement list
///   are blocks one inside the other: each begins at its own declaration
///   and all end at one address. IbMany of the fixture has seventy of
///   them -- more levels than the TD32 reader once kept (64), which gave
///   the variables beyond that the block of another. A large routine
///   reaches such depths: 149 in TFW.
/// </summary>
procedure TInlineBlockTests.DoTestDeepNesting(AUse64Bit: Boolean);
const
  ManyCount = 70;
var
  Debugger : TDebugger;
  EndsAt   : UInt32;
  Local    : TTd32Local;
  PrevStart: UInt32;
  Proc     : TTd32Proc;
  ProcIdx  : Integer;
  Seen     : Integer;
  Td32     : TTd32Reader;
begin
  FUse64Bit := AUse64Bit;
  Debugger := TDebugger.Create;
  try
    Debugger.LoadDebugInfoFromExe(ResolveExePath);
    Td32 := Debugger.Td32Reader;
    Assert.IsNotNull(Td32, 'The fixture is expected to carry TD32 information');
    ProcIdx := Td32.FindProcByName('IbMany');
    Assert.IsTrue(ProcIdx >= 0, 'IbMany is not in the TD32 information');
    Proc := Td32.Procs[ProcIdx];
    Seen := 0;
    PrevStart := 0;
    EndsAt := 0;
    for var I: Integer := 0 to Proc.Locals.Count - 1 do
    begin
      Local := Proc.Locals[I];
      if not Local.Name.StartsWith('LIbM') then
      begin
        if Local.BlockSize <> 0 then
          FMismatches.Add(Local.Name + ' stands in a block');
        Continue;
      end;
      Inc(Seen);
      if Local.Name <> Format('LIbM%.2d', [Seen]) then
        FMismatches.Add(Format('local #%d of a block is %s', [Seen, Local.Name]));
      if Local.BlockSize = 0 then
        FMismatches.Add(Local.Name + ': no block')
      else
      begin
        if Local.BlockOffset <= PrevStart then
          FMismatches.Add(Format('%s: its block begins at %x, not behind that of the declaration before (%x)',
            [Local.Name, Local.BlockOffset, PrevStart]));
        if EndsAt = 0 then
          EndsAt := Local.BlockOffset + Local.BlockSize
        else if Local.BlockOffset + Local.BlockSize <> EndsAt then
          FMismatches.Add(Format('%s: its block ends at %x, the first at %x',
            [Local.Name, Local.BlockOffset + Local.BlockSize, EndsAt]));
        PrevStart := Local.BlockOffset;
      end;
    end;
    if Seen <> ManyCount then
      FMismatches.Add(Format('%d inline variables of IbMany, expected %d', [Seen, ManyCount]));
    ExpectNoMismatch('the blocks of IbMany');
  finally
    Debugger.Free;
  end;
end;

procedure TInlineBlockTests.TestRecordsCarryNoBlock32;
begin
  DoTestRecordsCarryNoBlock(False);
end;

procedure TInlineBlockTests.TestTd32BlocksOfTheFile32;
begin
  DoTestTd32BlocksOfTheFile(False);
end;

procedure TInlineBlockTests.TestSiblings32;
begin
  DoTestSiblings(False, True);
end;

procedure TInlineBlockTests.TestSiblingsRsmOnly32;
begin
  DoTestSiblings(False, False);
end;

procedure TInlineBlockTests.TestNested32;
begin
  DoTestNested(False, True);
end;

procedure TInlineBlockTests.TestNestedRsmOnly32;
begin
  DoTestNested(False, False);
end;

procedure TInlineBlockTests.TestLoops32;
begin
  DoTestLoops(False, True);
end;

procedure TInlineBlockTests.TestLoopsRsmOnly32;
begin
  DoTestLoops(False, False);
end;

procedure TInlineBlockTests.TestRecords32;
begin
  DoTestRecords(False, True);
end;

procedure TInlineBlockTests.TestRecordsRsmOnly32;
begin
  DoTestRecords(False, False);
end;

procedure TInlineBlockTests.TestHandlerVariables32;
begin
  DoTestHandlerVariables(False);
end;

procedure TInlineBlockTests.TestDeepNesting32;
begin
  DoTestDeepNesting(False);
end;

{$IFDEF CPUX64}
procedure TInlineBlockTests.TestRecordsCarryNoBlock64;
begin
  DoTestRecordsCarryNoBlock(True);
end;

procedure TInlineBlockTests.TestTd32BlocksOfTheFile64;
begin
  DoTestTd32BlocksOfTheFile(True);
end;

procedure TInlineBlockTests.TestSiblings64;
begin
  DoTestSiblings(True, True);
end;

procedure TInlineBlockTests.TestSiblingsRsmOnly64;
begin
  DoTestSiblings(True, False);
end;

procedure TInlineBlockTests.TestNested64;
begin
  DoTestNested(True, True);
end;

procedure TInlineBlockTests.TestNestedRsmOnly64;
begin
  DoTestNested(True, False);
end;

procedure TInlineBlockTests.TestLoops64;
begin
  DoTestLoops(True, True);
end;

procedure TInlineBlockTests.TestLoopsRsmOnly64;
begin
  DoTestLoops(True, False);
end;

procedure TInlineBlockTests.TestRecords64;
begin
  DoTestRecords(True, True);
end;

procedure TInlineBlockTests.TestRecordsRsmOnly64;
begin
  DoTestRecords(True, False);
end;

procedure TInlineBlockTests.TestHandlerVariables64;
begin
  DoTestHandlerVariables(True);
end;

procedure TInlineBlockTests.TestDeepNesting64;
begin
  DoTestDeepNesting(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TInlineBlockTests);

end.
