unit Test.DPT.MapFileParser;

interface

uses
  DUnitX.TestFramework,
  System.Classes,
  System.Generics.Collections,
  System.IOUtils,
  System.SysUtils,
  DPT.MapFileParser;

type
  [TestFixture]
  TTestMapFileParser = class
  private
    function MapPath32: string;
    function MapPath64: string;
    function WriteDottedUnitFixture(const ASourceMap: string): string;
  public
    // 32-bit map file tests
    [Test]
    procedure Parse32;
    [Test]
    procedure ProcNameFromAddr32;
    [Test]
    procedure ModuleNameFromAddr32;
    [Test]
    procedure LineNumberFromAddr32;
    [Test]
    procedure VAFromUnitAndProcName32;
    [Test]
    procedure LineNumberIteration32;

    // 64-bit map file tests
    [Test]
    procedure Parse64;
    [Test]
    procedure ProcNameFromAddr64;
    [Test]
    procedure ModuleNameFromAddr64;
    [Test]
    procedure LineNumberFromAddr64;
    [Test]
    procedure VAFromUnitAndProcName64;
    [Test]
    procedure LineNumberIteration64;

    // The line entry an address belongs to
    [Test]
    procedure LineIndexFromAddr32;
    [Test]
    procedure LineIndexFromAddr64;

    // The routines a line of a source file has code in
    [Test]
    procedure RoutinesOfSourceLine32;
    [Test]
    procedure RoutinesOfSourceLine64;

    // Edge cases
    [Test]
    procedure NonExistentFile;
    [Test]
    procedure AddressNotFound;

    // Regression: dotted unit names must survive the parser verbatim
    [Test]
    procedure LineNumberIterationDottedUnit32;
    [Test]
    procedure LineNumberIterationDottedUnit64;

    [Test]
    procedure VAFromSimpleNamePrefersDataOverCode;
    [Test]
    procedure NamesBeyondAsciiAreUtf8;
  end;

implementation

function TTestMapFileParser.MapPath32: string;
begin
  Result := ExpandFileName('Projects\DPT\Test\Win32\DebugTarget.map');
  if not FileExists(Result) then
    Result := ExpandFileName('Win32\DebugTarget.map');
end;

function TTestMapFileParser.MapPath64: string;
begin
  Result := ExpandFileName('Projects\DPT\Test\Win64\DebugTarget.map');
  if not FileExists(Result) then
    Result := ExpandFileName('Win64\DebugTarget.map');
end;

function TTestMapFileParser.WriteDottedUnitFixture(const ASourceMap: string): string;
const
  OldHeader = 'Line numbers for DebugTarget(';
  NewHeader = 'Line numbers for My.Dotted.DebugTarget(';
var
  Bytes: TBytes;
  Content: RawByteString;
  P: Integer;
begin
  Bytes := TFile.ReadAllBytes(ASourceMap);
  SetLength(Content, Length(Bytes));
  if Length(Bytes) > 0 then
    Move(Bytes[0], Content[1], Length(Bytes));

  P := Pos(RawByteString(OldHeader), Content);
  Assert.IsTrue(P > 0, 'Fixture must contain "' + OldHeader + '"');
  Delete(Content, P, Length(OldHeader));
  Insert(RawByteString(NewHeader), Content, P);

  Result := TPath.Combine(TPath.GetTempPath,
    Format('DPT.DottedUnit.%s.map', [GUIDToString(TGUID.NewGuid)]));
  SetLength(Bytes, Length(Content));
  if Length(Content) > 0 then
    Move(Content[1], Bytes[0], Length(Content));
  TFile.WriteAllBytes(Result, Bytes);
end;

// === 32-bit tests ===

procedure TTestMapFileParser.Parse32;
var
  Parser: TMapFileParser;
begin
  Parser := TMapFileParser.Create(MapPath32);
  try
    Assert.IsTrue(Parser.LineNumbersCnt > 0, 'Should parse line numbers');
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.ProcNameFromAddr32;
var
  Parser: TMapFileParser;
  VA: UInt64;
  Name: string;
  Offset: Integer;
begin
  Parser := TMapFileParser.Create(MapPath32);
  try
    VA := Parser.VAFromUnitAndProcName('DebugTarget', 'DeepProcedure');
    Assert.IsTrue(VA > 0, 'DeepProcedure VA should be > 0');
    // Also check module name works (verifies segments were parsed)
    Assert.AreNotEqual('', Parser.ModuleNameFromAddr(VA),
      Format('ModuleNameFromAddr($%x) should find module', [VA]));
    Name := Parser.ProcNameFromAddr(VA, Offset);
    Assert.AreEqual('DebugTarget.DeepProcedure', Name,
      Format('ProcNameFromAddr($%x) failed, offset=%d', [VA, Offset]));
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.ModuleNameFromAddr32;
var
  Parser: TMapFileParser;
  VA: UInt64;
begin
  Parser := TMapFileParser.Create(MapPath32);
  try
    VA := Parser.VAFromUnitAndProcName('DebugTarget', 'DeepProcedure');
    Assert.AreEqual('DebugTarget', Parser.ModuleNameFromAddr(VA));
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.LineNumberFromAddr32;
var
  Parser: TMapFileParser;
  Found: Boolean;
begin
  Parser := TMapFileParser.Create(MapPath32);
  try
    Found := False;
    for var I := 0 to Parser.LineNumbersCnt - 1 do
    begin
      var LI := Parser.LineNumberByIndex[I];
      if (LI.LineNumber = 13) and (LI.UnitName = 'DebugTarget') then
      begin
        Assert.AreEqual(13, Parser.LineNumberFromAddr(LI.VA));
        Found := True;
        Break;
      end;
    end;
    Assert.IsTrue(Found, 'Line 13 should exist in map');
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.VAFromUnitAndProcName32;
var
  Parser: TMapFileParser;
begin
  Parser := TMapFileParser.Create(MapPath32);
  try
    Assert.IsTrue(Parser.VAFromUnitAndProcName('DebugTarget', 'DeepProcedure') > 0,
      'DeepProcedure should be found');
    Assert.IsTrue(Parser.VAFromUnitAndProcName('DebugTarget', 'TargetProcedure') > 0,
      'TargetProcedure should be found');
    Assert.AreEqual(UInt64(0), Parser.VAFromUnitAndProcName('DebugTarget', 'NonExistent'),
      'NonExistent should not be found');
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.LineNumberIteration32;
var
  Parser: TMapFileParser;
  FoundDebugTarget: Boolean;
begin
  Parser := TMapFileParser.Create(MapPath32);
  try
    FoundDebugTarget := False;
    for var I := 0 to Parser.LineNumbersCnt - 1 do
    begin
      var LI := Parser.LineNumberByIndex[I];
      if LI.UnitName = 'DebugTarget' then
      begin
        FoundDebugTarget := True;
        Assert.IsTrue(LI.VA > 0, 'VA should be > 0');
        Assert.IsTrue(LI.LineNumber > 0, 'LineNumber should be > 0');
        Break;
      end;
    end;
    Assert.IsTrue(FoundDebugTarget, 'DebugTarget unit should be in line numbers');
  finally
    Parser.Free;
  end;
end;

// === 64-bit tests ===

procedure TTestMapFileParser.Parse64;
var
  Parser: TMapFileParser;
begin
  Parser := TMapFileParser.Create(MapPath64);
  try
    Assert.IsTrue(Parser.LineNumbersCnt > 0, 'Should parse line numbers from 64-bit map');
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.ProcNameFromAddr64;
var
  Parser: TMapFileParser;
  VA: UInt64;
  Name: string;
begin
  Parser := TMapFileParser.Create(MapPath64);
  try
    VA := Parser.VAFromUnitAndProcName('DebugTarget', 'DeepProcedure');
    Assert.IsTrue(VA > 0, 'DeepProcedure VA should be > 0 in 64-bit map');
    Name := Parser.ProcNameFromAddr(VA);
    Assert.AreEqual('DebugTarget.DeepProcedure', Name);
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.ModuleNameFromAddr64;
var
  Parser: TMapFileParser;
  VA: UInt64;
begin
  Parser := TMapFileParser.Create(MapPath64);
  try
    VA := Parser.VAFromUnitAndProcName('DebugTarget', 'DeepProcedure');
    Assert.AreEqual('DebugTarget', Parser.ModuleNameFromAddr(VA));
  finally
    Parser.Free;
  end;
end;

/// <summary>
///   LineIndexFromAddr gives the line entry whose code an address belongs
///   to: for the address of an entry an entry at that address, for an
///   address between two entries the one in front of it, and -1 in front
///   of the first entry.
/// </summary>
procedure CheckLineIndexFromAddr(const AMapPath: String);
var
  Checked: Integer;
  Next   : UInt64;
  Parser : TMapFileParser;
  VA     : UInt64;
begin
  Parser := TMapFileParser.Create(AMapPath);
  try
    Assert.IsTrue(Parser.LineNumbersCnt > 1, 'The map is expected to have line entries');
    VA := Parser.LineNumberByIndex[0].VA;
    Assert.IsTrue(VA > 0, 'The first line entry is expected behind address 0');
    Assert.AreEqual(-1, Parser.LineIndexFromAddr(VA - 1), 'in front of the first entry');
    Checked := 0;
    for var I: Integer := 0 to Parser.LineNumbersCnt - 2 do
    begin
      VA := Parser.LineNumberByIndex[I].VA;
      Next := Parser.LineNumberByIndex[I + 1].VA;
      Assert.IsTrue(Next >= VA, 'The line entries are in the order of their addresses');
      if Next = VA then Continue;
      Assert.AreEqual(I, Parser.LineIndexFromAddr(VA), Format('the entry at %x', [VA]));
      Assert.AreEqual(I, Parser.LineIndexFromAddr(Next - 1), Format('the last address in front of %x', [Next]));
      Inc(Checked);
    end;
    Assert.IsTrue(Checked > 1000, 'Line entries with code of their own');
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.LineIndexFromAddr32;
begin
  CheckLineIndexFromAddr(MapPath32);
end;

procedure TTestMapFileParser.LineIndexFromAddr64;
begin
  CheckLineIndexFromAddr(MapPath64);
end;

/// <summary>
///   RoutinesOfSourceLine gives for a line of a source file one entry per
///   routine the line has code in: the name of the routine and the lowest
///   address of the line in it, in the order of the addresses. Expected
///   values come from the text of the .map: the entries of the sections
///   whose source file in parentheses is the file, grouped by the routine
///   ProcNameFromAddr gives for them; every line of the file is checked, so
///   an entry of another file with the same line number is a mismatch. The
///   files hold a generic method, whose line has code once per instance,
///   one of them in a section of another unit, and loops, whose line has
///   code at two places of one routine; the test makes sure both occur. A
///   file named without extension or with a path is the same file.
/// </summary>
procedure CheckRoutinesOfSourceLine(const AMapPath: String);
const
  Files: array[0..2] of String = (
    'DebugTarget.GenericInstances.pas', 'DebugTarget.GenericInstances.Other.pas', 'DebugTarget.InlineBlocks.pas');
  HeaderPrefix = 'Line numbers for ';
var
  Actual       : TArray<TMapLineRoutine>;
  Entries      : TDictionary<String, Integer>;
  Expected     : TDictionary<String, UInt64>;
  Fields       : TArray<String>;
  Key          : String;
  Line         : Integer;
  MapLines     : TArray<String>;
  MaxLine      : Integer;
  MostRoutines : Integer;
  MostLine     : Integer;
  Offset       : Integer;
  Parser       : TMapFileParser;
  Routines     : Integer;
  Source       : String;
  TwiceInRoutine: Integer;
  VA           : UInt64;
  Idx          : Integer;
begin
  MapLines := TFile.ReadAllLines(AMapPath);
  Parser := TMapFileParser.Create(AMapPath);
  Entries := TDictionary<String, Integer>.Create;
  Expected := TDictionary<String, UInt64>.Create;
  try
    MostRoutines := 0;
    MostLine := 0;
    TwiceInRoutine := 0;
    for var FileName: String in Files do
    begin
      Expected.Clear;
      Entries.Clear;
      MaxLine := 0;
      var I: Integer := 0;
      while I < Length(MapLines) do
      begin
        var Header: String := MapLines[I];
        Inc(I);
        if not Header.StartsWith(HeaderPrefix) or not Header.EndsWith(') segment .text') then
          Continue;
        Source := Header.Substring(Header.IndexOf('(') + 1);
        Source := ExtractFileName(Source.Substring(0, Source.LastIndexOf(')')));
        if not SameText(Source, FileName) then
          Continue;
        while (I < Length(MapLines)) and (MapLines[I].Trim = '') do
          Inc(I);
        while (I < Length(MapLines)) and (MapLines[I].Trim <> '') do
        begin
          Fields := MapLines[I].Trim.Split([' '], TStringSplitOptions.ExcludeEmpty);
          for var F: Integer := 0 to Length(Fields) div 2 - 1 do
          begin
            Line := StrToInt(Fields[2 * F]);
            Assert.IsTrue(Fields[2 * F + 1].StartsWith('0001:'), 'An entry of the code segment: ' + Fields[2 * F + 1]);
            VA := StrToUInt64('$' + Fields[2 * F + 1].Substring(5));
            // The entries of the code segment are at the address the .map gives
            Idx := Parser.LineIndexFromAddr(VA);
            Assert.IsTrue((Idx >= 0) and (Parser.LineNumberByIndex[Idx].VA = VA), Format('An entry at %x', [VA]));
            Parser.ProcNameFromAddr(VA, Offset);
            Key := Format('%d|%x', [Line, VA - UInt64(Offset)]);
            if not Expected.ContainsKey(Key) or (Expected[Key] > VA) then
              Expected.AddOrSetValue(Key, VA);
            if Entries.ContainsKey(Key) then
              Entries[Key] := Entries[Key] + 1
            else
              Entries.Add(Key, 1);
            if Line > MaxLine then
              MaxLine := Line;
          end;
          Inc(I);
        end;
      end;
      Assert.IsTrue(MaxLine > 0, 'The .map is expected to have lines of ' + FileName);
      for var Count: Integer in Entries.Values do
        if Count > 1 then
          Inc(TwiceInRoutine);

      for Line := 1 to MaxLine + 5 do
      begin
        Actual := Parser.RoutinesOfSourceLine(FileName, Line);
        Routines := 0;
        for Key in Expected.Keys do
          if Key.StartsWith(IntToStr(Line) + '|') then
            Inc(Routines);
        Assert.AreEqual(Routines, Integer(Length(Actual)), Format('Routines of %s line %d', [FileName, Line]));
        for var R: Integer := 0 to High(Actual) do
        begin
          Assert.AreEqual(Parser.ProcNameFromAddr(Actual[R].VA, Offset), Actual[R].Name,
            Format('Name of routine %d of %s line %d', [R, FileName, Line]));
          Key := Format('%d|%x', [Line, Actual[R].VA - UInt64(Offset)]);
          Assert.IsTrue(Expected.ContainsKey(Key), Format('%s line %d has no code in %s', [FileName, Line, Actual[R].Name]));
          Assert.IsTrue(Expected[Key] = Actual[R].VA, Format('Lowest address of %s line %d in %s: %x expected, got %x',
            [FileName, Line, Actual[R].Name, Expected[Key], Actual[R].VA]));
          if R > 0 then
            Assert.IsTrue(Actual[R].VA > Actual[R - 1].VA, Format('Order of the routines of %s line %d', [FileName, Line]));
        end;
        if Length(Actual) > MostRoutines then
        begin
          MostRoutines := Length(Actual);
          MostLine := Line;
          Source := FileName;
        end;
      end;
    end;
    Assert.IsTrue(MostRoutines > 2, 'A line of the generic method has code in each instance');
    Assert.IsTrue(TwiceInRoutine > 0, 'A loop line has code at two places of its routine');

    // The file named without extension or with a path
    Actual := Parser.RoutinesOfSourceLine(Source, MostLine);
    var Bare: TArray<TMapLineRoutine> := Parser.RoutinesOfSourceLine(ChangeFileExt(Source, ''), MostLine);
    var WithPath: TArray<TMapLineRoutine> := Parser.RoutinesOfSourceLine('C:\Elsewhere\' + Source, MostLine);
    Assert.AreEqual(Integer(Length(Actual)), Integer(Length(Bare)), 'Without extension');
    Assert.AreEqual(Integer(Length(Actual)), Integer(Length(WithPath)), 'With a path');
    for var R: Integer := 0 to High(Actual) do
    begin
      Assert.IsTrue(Actual[R].VA = Bare[R].VA, 'Without extension');
      Assert.IsTrue(Actual[R].VA = WithPath[R].VA, 'With a path');
    end;
  finally
    Expected.Free;
    Entries.Free;
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.RoutinesOfSourceLine32;
begin
  CheckRoutinesOfSourceLine(MapPath32);
end;

procedure TTestMapFileParser.RoutinesOfSourceLine64;
begin
  CheckRoutinesOfSourceLine(MapPath64);
end;

procedure TTestMapFileParser.LineNumberFromAddr64;
var
  Parser: TMapFileParser;
  Found: Boolean;
begin
  Parser := TMapFileParser.Create(MapPath64);
  try
    Found := False;
    for var I := 0 to Parser.LineNumbersCnt - 1 do
    begin
      var LI := Parser.LineNumberByIndex[I];
      if (LI.LineNumber = 13) and (LI.UnitName = 'DebugTarget') then
      begin
        Assert.AreEqual(13, Parser.LineNumberFromAddr(LI.VA));
        Found := True;
        Break;
      end;
    end;
    Assert.IsTrue(Found, 'Line 13 should exist in 64-bit map');
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.VAFromUnitAndProcName64;
var
  Parser: TMapFileParser;
begin
  Parser := TMapFileParser.Create(MapPath64);
  try
    Assert.IsTrue(Parser.VAFromUnitAndProcName('DebugTarget', 'DeepProcedure') > 0,
      'DeepProcedure should be found in 64-bit map');
    Assert.IsTrue(Parser.VAFromUnitAndProcName('DebugTarget', 'TargetProcedure') > 0,
      'TargetProcedure should be found in 64-bit map');
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.LineNumberIteration64;
var
  Parser: TMapFileParser;
  FoundDebugTarget: Boolean;
begin
  Parser := TMapFileParser.Create(MapPath64);
  try
    FoundDebugTarget := False;
    for var I := 0 to Parser.LineNumbersCnt - 1 do
    begin
      var LI := Parser.LineNumberByIndex[I];
      if LI.UnitName = 'DebugTarget' then
      begin
        FoundDebugTarget := True;
        Assert.IsTrue(LI.VA > 0, 'VA should be > 0');
        Assert.IsTrue(LI.LineNumber > 0, 'LineNumber should be > 0');
        Break;
      end;
    end;
    Assert.IsTrue(FoundDebugTarget, 'DebugTarget unit should be in 64-bit line numbers');
  finally
    Parser.Free;
  end;
end;

// === Edge cases ===

procedure TTestMapFileParser.NonExistentFile;
var
  Parser: TMapFileParser;
begin
  Parser := TMapFileParser.Create('C:\NonExistent\File.map');
  try
    Assert.AreEqual(0, Parser.LineNumbersCnt, 'Should have no line numbers');
    Assert.AreEqual('', Parser.ProcNameFromAddr(0));
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.AddressNotFound;
var
  Parser: TMapFileParser;
begin
  Parser := TMapFileParser.Create(MapPath32);
  try
    Assert.AreEqual('', Parser.ProcNameFromAddr($FFFFFFFF));
    Assert.AreEqual('', Parser.ModuleNameFromAddr($FFFFFFFF));
    Assert.AreEqual(0, Parser.LineNumberFromAddr($FFFFFFFF));
  finally
    Parser.Free;
  end;
end;

procedure TTestMapFileParser.LineNumberIterationDottedUnit32;
var
  FixturePath: string;
  Parser: TMapFileParser;
  Found: Boolean;
begin
  FixturePath := WriteDottedUnitFixture(MapPath32);
  try
    Parser := TMapFileParser.Create(FixturePath);
    try
      Found := False;
      for var I := 0 to Parser.LineNumbersCnt - 1 do
      begin
        var LI := Parser.LineNumberByIndex[I];
        if LI.UnitName = 'My.Dotted.DebugTarget' then
        begin
          Found := True;
          Assert.IsTrue(LI.VA > 0, 'VA should be > 0');
          Break;
        end;
      end;
      Assert.IsTrue(Found,
        'Dotted unit name must be preserved verbatim (not trimmed at first dot)');
    finally
      Parser.Free;
    end;
  finally
    TFile.Delete(FixturePath);
  end;
end;

procedure TTestMapFileParser.LineNumberIterationDottedUnit64;
var
  FixturePath: string;
  Parser: TMapFileParser;
  Found: Boolean;
begin
  FixturePath := WriteDottedUnitFixture(MapPath64);
  try
    Parser := TMapFileParser.Create(FixturePath);
    try
      Found := False;
      for var I := 0 to Parser.LineNumbersCnt - 1 do
      begin
        var LI := Parser.LineNumberByIndex[I];
        if LI.UnitName = 'My.Dotted.DebugTarget' then
        begin
          Found := True;
          Assert.IsTrue(LI.VA > 0, 'VA should be > 0');
          Break;
        end;
      end;
      Assert.IsTrue(Found,
        'Dotted unit name must be preserved verbatim (not trimmed at first dot)');
    finally
      Parser.Free;
    end;
  finally
    TFile.Delete(FixturePath);
  end;
end;

/// <summary>
///   Regression: simple-name lookups must prefer DATA / BSS entries
///   over CODE / ICODE entries when the suffix collides.
/// </summary>
/// <remarks>
///   On TFW the global <c>Business.Root.AppCaps</c> (.bss) shares the
///   suffix <c>AppCaps</c> with the unit-init proc
///   <c>Base.AppCaps.Base.AppCaps</c> (.itext); the old "first wins"
///   rule returned the proc, so every
///   <c>evaluate AppCaps.&lt;field&gt;</c> read from .text and produced
///   x86 garbage. The fixture below reproduces the exact collision
///   pattern with a synthetic .map: two segment classes (one CODE,
///   one BSS) and two Publics-by-Value entries sharing the suffix
///   <c>AppCaps</c>. Order matters -- the CODE entry appears FIRST,
///   so a naive "first wins" resolver picks it; the assertion proves
///   that <c>VAFromSimpleName</c> returns the BSS entry anyway.
/// </remarks>
procedure TTestMapFileParser.VAFromSimpleNamePrefersDataOverCode;
const
  Fixture =
    ' Start         Length     Name                   Class' + sLineBreak +
    ' 0001:00401000 00001000H .text                   CODE' + sLineBreak +
    ' 0004:0050A000 00001000H .bss                    BSS' + sLineBreak +
    sLineBreak +
    'Detailed map of segments' + sLineBreak +
    sLineBreak +
    ' 0001:00000000 00001000 C=CODE     S=.text    G=(none)   M=DummyUnit ACBP=A9' + sLineBreak +
    ' 0004:00000000 00001000 C=BSS      S=.bss     G=DGROUP   M=DummyUnit ACBP=A9' + sLineBreak +
    sLineBreak +
    '  Address         Publics by Value' + sLineBreak +
    sLineBreak +
    ' 0001:00000100       Base.AppCaps.Base.AppCaps' + sLineBreak +
    ' 0004:00000200       Business.Root.AppCaps' + sLineBreak;
var
  FixturePath  : string;
  Parser       : TMapFileParser;
  CodeOnlyPath : string;
  ParserCode   : TMapFileParser;
begin
  FixturePath := TPath.Combine(TPath.GetTempPath,
    Format('DPT.SimpleNameCollision.%s.map',
      [GUIDToString(TGUID.NewGuid)]));
  TFile.WriteAllText(FixturePath, Fixture);
  try
    Parser := TMapFileParser.Create(FixturePath);
    try
      // BSS entry's VA = MAPAddrToVA(0x200 + 0x50A000) =
      // 0x50A200 - 0x401000 = 0x109200.
      // CODE entry's VA = MAPAddrToVA(0x100 + 0x401000) =
      // 0x401100 - 0x401000 = 0x100.
      // The collision-resolution must pick the BSS one.
      Assert.AreEqual(UInt64($109200),
        Parser.VAFromSimpleName('AppCaps'),
        'Simple-name lookup must prefer the .bss global over the ' +
        '.text unit-init proc when the suffix collides.');

      // Unrelated single-hit lookups must still resolve correctly --
      // the prefer-DATA tie-break must not break the common case
      // where only one entry exists.
      Assert.AreNotEqual(UInt64(0),
        Parser.VAFromSimpleName('AppCaps'),
        'AppCaps must resolve to a non-zero VA');
    finally
      Parser.Free;
    end;
  finally
    TFile.Delete(FixturePath);
  end;

  // Edge case: when ALL collisions are CODE, "first wins" still
  // applies. Mirrors the original semantics for callers that
  // depended on map ordering.
  CodeOnlyPath := TPath.Combine(TPath.GetTempPath,
    Format('DPT.SimpleNameCodeOnly.%s.map',
      [GUIDToString(TGUID.NewGuid)]));
  TFile.WriteAllText(CodeOnlyPath,
    ' Start         Length     Name                   Class' + sLineBreak +
    ' 0001:00401000 00001000H .text                   CODE' + sLineBreak +
    sLineBreak +
    'Detailed map of segments' + sLineBreak +
    sLineBreak +
    ' 0001:00000000 00001000 C=CODE     S=.text    G=(none)   M=DummyUnit ACBP=A9' + sLineBreak +
    sLineBreak +
    '  Address         Publics by Value' + sLineBreak +
    sLineBreak +
    ' 0001:00000100       UnitA.Helper' + sLineBreak +
    ' 0001:00000200       UnitB.Helper' + sLineBreak);
  try
    ParserCode := TMapFileParser.Create(CodeOnlyPath);
    try
      Assert.AreEqual(UInt64($100),
        ParserCode.VAFromSimpleName('Helper'),
        'When both candidates are CODE, the first encountered must ' +
        'still win (mirrors the prior first-match semantics).');
    finally
      ParserCode.Free;
    end;
  finally
    TFile.Delete(CodeOnlyPath);
  end;
end;

/// <summary>
///   The linker writes a name with a letter beyond ASCII as UTF-8
///   (DebugTarget.map: <c>DebugTarget.NonAscii.TNaBeleg.Pr C3 BC fe</c>):
///   the routine is found by its name and an address in it is named with
///   it. A name whose bytes are no UTF-8 is taken in the code page of the
///   system, as every name was before.
/// </summary>
procedure TTestMapFileParser.NamesBeyondAsciiAreUtf8;
const
  Head =
    ' Start         Length     Name                   Class' + sLineBreak +
    ' 0001:00401000 00001000H .text                   CODE' + sLineBreak +
    sLineBreak +
    'Detailed map of segments' + sLineBreak +
    sLineBreak +
    ' 0001:00000000 00001000 C=CODE     S=.text    G=(none)   M=Unit1 ACBP=A9' + sLineBreak +
    sLineBreak +
    '  Address         Publics by Value' + sLineBreak +
    sLineBreak;
  // U+00FC, the u with two dots.
  Utf8Name: String = 'TKlasse.Pr'#$00FC'fe';
var
  Content    : TBytes;
  FixturePath: String;
  OtherName  : String;
  Parser     : TMapFileParser;
begin
  Content := TEncoding.ASCII.GetBytes(Head +
    ' 0001:00000100       Unit1.TKlasse.Pr') + TBytes.Create($C3, $BC) + TEncoding.ASCII.GetBytes('fe' + sLineBreak +
    ' 0001:00000200       Unit1.Alt') + TBytes.Create($FC) + TEncoding.ASCII.GetBytes(sLineBreak);
  // $FC alone is no UTF-8.
  OtherName := TEncoding.ANSI.GetString(TBytes.Create(Ord('A'), Ord('l'), Ord('t'), $FC));
  FixturePath := TPath.Combine(TPath.GetTempPath, Format('DPT.NamesBeyondAscii.%s.map', [GUIDToString(TGUID.NewGuid)]));
  TFile.WriteAllBytes(FixturePath, Content);
  try
    Parser := TMapFileParser.Create(FixturePath);
    try
      Assert.AreEqual(UInt64($100), Parser.VAFromUnitAndProcName('Unit1', Utf8Name), 'Found by its name');
      Assert.AreEqual('Unit1.' + Utf8Name, Parser.ProcNameFromAddr($104), 'An address in it is named');
      Assert.AreEqual(UInt64($200), Parser.VAFromSimpleName(OtherName), 'Bytes that are no UTF-8, in the code page of the system');
    finally
      Parser.Free;
    end;
  finally
    TFile.Delete(FixturePath);
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestMapFileParser);

end.
