unit Test.DPT.MapFileParser;

interface

uses
  DUnitX.TestFramework,
  System.Classes,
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

initialization
  TDUnitX.RegisterTestFixture(TTestMapFileParser);

end.
