// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.DebugInfoCache;

// The cache of parsed debug information (DPT.Debugger.DebugInfoCache):
// what several debuggers share, what the cache keeps and for how long,
// and what must never be shared -- the reader that one debugger had
// completed from a .map file with a debugger that loaded none.
//
// Every test sets the capacity it is about and puts back the one the
// test program runs with.

interface

uses

  Winapi.Windows,

  System.Classes,
  System.IOUtils,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.DebugInfoCache,
  DPT.MapFileParser,
  DPT.Rsm.Model,
  DPT.Rsm.Reader;

type

  [TestFixture]
  TDebugInfoCacheTests = class
  private
    FCapacityBefore: Integer;
    FTempFiles     : TStringList;
    function  CopyOfMap(AUse64Bit: Boolean): String;
    function  CopyOfProgram: String;
    function  ExePath(AUse64Bit: Boolean): String;
    function  AcquiringThread(const AExePath: String; AReader: PPointer): TThread;
    function  LoadedDebugger(AUse64Bit, AWithMap: Boolean): TDebugger;
    procedure LoadWithAListener(APhases: PInteger; AReleased: PBoolean);
    function  ProcsWithoutAddress(AReader: TRsmReader; AMap: TMapFileParser): Integer;
    procedure DoTestMapCompletesACopyOfItsOwn(AUse64Bit: Boolean);
    procedure DoTestMapLoadedAfterwards(AUse64Bit: Boolean);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestWithoutCapacityEveryDebuggerParsesItsOwn;
    [Test]
    procedure TestTheSameFilesAreParsedOnce;
    [Test]
    procedure TestKeptBeyondTheDebugger;
    [Test]
    procedure TestMapCompletesACopyOfItsOwn32;
    [Test]
    procedure TestMapLoadedAfterwards32;
    [Test]
    procedure TestChangedFileIsParsedAgain;
    [Test]
    procedure TestEveryFileOfTheProgramCounts;
    [Test]
    procedure TestCapacityBoundsWhatIsKept;
    [Test]
    procedure TestMissingProgramLeavesNoDebugInfo;
    [Test]
    procedure TestForgottenProgramLetsGoOfItsFiles;
    [Test]
    procedure TestRequestsAtTheSameTimeParseOnce;
    [Test]
    procedure TestThePhaseListenerIsLetGoOf;
    {$IFDEF CPUX64}
    [Test]
    procedure TestMapCompletesACopyOfItsOwn64;
    [Test]
    procedure TestMapLoadedAfterwards64;
    {$ENDIF}
  end;

implementation

type

  /// <summary>
  ///   Tells through the flag it was given when nobody holds it any more.
  /// </summary>
  TReleaseWitness = class(TInterfacedObject)
  private
    FReleased: PBoolean;
  public
    constructor Create(AReleased: PBoolean);
    destructor  Destroy; override;
  end;

{ TReleaseWitness }

constructor TReleaseWitness.Create(AReleased: PBoolean);
begin
  inherited Create;
  FReleased := AReleased;
end;

destructor TReleaseWitness.Destroy;
begin
  FReleased^ := True;
  inherited Destroy;
end;

{ TDebugInfoCacheTests }

procedure TDebugInfoCacheTests.Setup;
begin
  FCapacityBefore := TDebugInfoCache.Capacity;
  FTempFiles := TStringList.Create;
  // Nothing of the tests before may be found.
  TDebugInfoCache.Capacity := 0;
end;

procedure TDebugInfoCacheTests.TearDown;
begin
  TDebugInfoCache.Capacity := 0;
  TDebugInfoCache.Capacity := FCapacityBefore;
  for var FileName: String in FTempFiles do
    if FileExists(FileName) then
      TFile.Delete(FileName);
  FTempFiles.Free;
end;

function TDebugInfoCacheTests.ExePath(AUse64Bit: Boolean): String;
const
  Platforms: array[Boolean] of String = ('Win32', 'Win64');
begin
  Result := ExpandFileName('Projects\DPT\Test\' + Platforms[AUse64Bit] + '\DebugTarget.exe');
  if not FileExists(Result) then
    Result := ExpandFileName(Platforms[AUse64Bit] + '\DebugTarget.exe');
  Assert.IsTrue(FileExists(Result), 'Fixture missing: ' + Result);
end;

/// <summary>
///   A copy of the .map file of the fixture under a name of its own, to
///   be removed when the test ends.
/// </summary>
function TDebugInfoCacheTests.CopyOfMap(AUse64Bit: Boolean): String;
begin
  Result := TPath.Combine(TPath.GetTempPath, Format('DPT.DebugInfoCache.%s.map', [GUIDToString(TGUID.NewGuid)]));
  TFile.Copy(ChangeFileExt(ExePath(AUse64Bit), '.map'), Result);
  FTempFiles.Add(Result);
end;

/// <summary>
///   A copy of the Win32 fixture under a name of its own -- the program,
///   its .rsm file and its .map file -- to be removed when the test ends,
///   together with a .tds file a test may put next to it. Returns the
///   name without an extension.
/// </summary>
function TDebugInfoCacheTests.CopyOfProgram: String;
begin
  Result := ChangeFileExt(CopyOfMap(False), '');
  TFile.Copy(ExePath(False), Result + '.exe');
  FTempFiles.Add(Result + '.exe');
  TFile.Copy(ChangeFileExt(ExePath(False), '.rsm'), Result + '.rsm');
  FTempFiles.Add(Result + '.rsm');
  FTempFiles.Add(Result + '.tds');
end;

/// <summary>
///   Gives the file AFileName another time of last change and leaves its
///   content alone. Works for a file that is mapped, which cannot be
///   written.
/// </summary>
procedure SetAnotherTimeOfLastChange(const AFileName: String);
var
  FileTime  : TFileTime;
  Handle    : THandle;
  SystemTime: TSystemTime;
begin
  Handle := CreateFile(PChar(AFileName), FILE_WRITE_ATTRIBUTES,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE, nil, OPEN_EXISTING, 0, 0);
  Win32Check(Handle <> INVALID_HANDLE_VALUE);
  try
    DateTimeToSystemTime(EncodeDate(2001, 2, 3), SystemTime);
    Win32Check(SystemTimeToFileTime(SystemTime, FileTime));
    Win32Check(SetFileTime(Handle, nil, nil, @FileTime));
  finally
    CloseHandle(Handle);
  end;
end;

/// <summary>
///   A debugger without a process that has loaded the debug information
///   of the fixture, after its .map file when AWithMap is set.
/// </summary>
function TDebugInfoCacheTests.LoadedDebugger(AUse64Bit, AWithMap: Boolean): TDebugger;
begin
  Result := TDebugger.Create;
  try
    if AWithMap then
      Result.LoadMapFile(ChangeFileExt(ExePath(AUse64Bit), '.map'));
    Result.LoadDebugInfoFromExe(ExePath(AUse64Bit));
    Assert.IsNotNull(Result.LocalsReader, 'The fixture is expected to carry debug information');
  except
    Result.Free;
    raise;
  end;
end;

/// <summary>
///   How many routines of AReader have no address although AMap lists
///   one for their name: the ones a .map file completes.
/// </summary>
function TDebugInfoCacheTests.ProcsWithoutAddress(AReader: TRsmReader; AMap: TMapFileParser): Integer;
var
  Proc: TRsmProc;
begin
  Result := 0;
  for var I: Integer := 0 to AReader.Procs.Count - 1 do
  begin
    Proc := AReader.Procs[I];
    if (Proc.SegmentOffset = 0) and (Proc.Name <> '') and (AReader.FindProcByName(Proc.Name) = I) and
       (AMap.VAFromSimpleName(Proc.Name) <> 0) then
      Inc(Result);
  end;
end;

/// <summary>
///   A cache without capacity keeps nothing: two debuggers that load the
///   same files each parse them and each hold readers of their own.
/// </summary>
procedure TDebugInfoCacheTests.TestWithoutCapacityEveryDebuggerParsesItsOwn;
var
  First    : TDebugger;
  Loads    : Integer;
  MapFile  : String;
  MapOnce  : IMapFileInfo;
  MapTwice : IMapFileInfo;
  Second   : TDebugger;
begin
  // The same file twice in a row, with nothing in between that could
  // have taken the place of a kept parse.
  MapFile := ChangeFileExt(ExePath(False), '.map');
  MapOnce := TDebugInfoCache.AcquireMap(MapFile);
  MapTwice := TDebugInfoCache.AcquireMap(MapFile);
  Assert.AreNotSame(MapOnce.Parser, MapTwice.Parser, 'Nothing is kept from one request to the next');

  Loads := TDebugInfoCache.Loads;
  First := LoadedDebugger(False, True);
  try
    Second := LoadedDebugger(False, True);
    try
      Assert.AreNotSame(First.LocalsReader, Second.LocalsReader, 'Each debugger has a reader of its own');
      Assert.AreNotSame(First.Td32Reader, Second.Td32Reader, 'Each debugger has TD32 information of its own');
      Assert.AreEqual(Loads + 4, TDebugInfoCache.Loads, 'A .map file and the debug information, for each of the two');
    finally
      Second.Free;
    end;
  finally
    First.Free;
  end;
end;

/// <summary>
///   With capacity, the debuggers that load the same files hold the same
///   readers, and the files were parsed once.
/// </summary>
procedure TDebugInfoCacheTests.TestTheSameFilesAreParsedOnce;
var
  First : TDebugger;
  Loads : Integer;
  Second: TDebugger;
begin
  TDebugInfoCache.Capacity := 4;
  Loads := TDebugInfoCache.Loads;
  First := LoadedDebugger(False, True);
  try
    Second := LoadedDebugger(False, True);
    try
      Assert.AreSame(First.LocalsReader, Second.LocalsReader, 'The reader is shared');
      Assert.IsNotNull(First.Td32Reader, 'The fixture is expected to carry TD32 information');
      Assert.AreSame(First.Td32Reader, Second.Td32Reader, 'The TD32 information is shared');
      Assert.AreEqual(Loads + 2, TDebugInfoCache.Loads, 'One .map file and one set of debug information');
    finally
      Second.Free;
    end;
  finally
    First.Free;
  end;
end;

/// <summary>
///   What the cache keeps outlives the debugger that asked for it: the
///   next one finds it without a parse.
/// </summary>
procedure TDebugInfoCacheTests.TestKeptBeyondTheDebugger;
var
  Loads: Integer;
begin
  TDebugInfoCache.Capacity := 4;
  LoadedDebugger(False, True).Free;
  Loads := TDebugInfoCache.Loads;
  LoadedDebugger(False, True).Free;
  Assert.AreEqual(Loads, TDebugInfoCache.Loads, 'The second debugger found everything kept');
end;

/// <summary>
///   The .map file gives the routines without an address one, which
///   changes the reader. A debugger that loaded no .map file must not get
///   the reader that another one had completed: it holds a copy of its
///   own, in which those routines are still without an address.
/// </summary>
procedure TDebugInfoCacheTests.DoTestMapCompletesACopyOfItsOwn(AUse64Bit: Boolean);
var
  Bare     : TDebugger;
  Completed: TDebugger;
  Map      : TMapFileParser;
  Open     : Integer;
begin
  TDebugInfoCache.Capacity := 4;
  Map := TMapFileParser.Create(ChangeFileExt(ExePath(AUse64Bit), '.map'));
  try
    Completed := LoadedDebugger(AUse64Bit, True);
    try
      Bare := LoadedDebugger(AUse64Bit, False);
      try
        Assert.AreNotSame(Completed.LocalsReader, Bare.LocalsReader, 'With and without a .map file are two readers');
        Open := ProcsWithoutAddress(Bare.LocalsReader, Map);
        Assert.IsTrue(Open > 0, 'The fixture is expected to have routines that only the .map file gives an address');
        Assert.AreEqual(0, ProcsWithoutAddress(Completed.LocalsReader, Map),
          'The reader loaded with the .map file has them completed');
        Writeln(Format('  %d routine(s) get their address from the .map file', [Open]));
      finally
        Bare.Free;
      end;
    finally
      Completed.Free;
    end;
  finally
    Map.Free;
  end;
end;

/// <summary>
///   A .map file that is loaded after the debug information completes it
///   as well: the debugger then holds the reader of a debugger that
///   loaded the two the other way round, and the reader it held before is
///   left as it was for whoever else holds it.
/// </summary>
procedure TDebugInfoCacheTests.DoTestMapLoadedAfterwards(AUse64Bit: Boolean);
var
  Bare    : TDebugger;
  Before  : TRsmReader;
  Late    : TDebugger;
  Map     : TMapFileParser;
  MapFirst: TDebugger;
  Open    : Integer;
begin
  TDebugInfoCache.Capacity := 4;
  Map := TMapFileParser.Create(ChangeFileExt(ExePath(AUse64Bit), '.map'));
  try
    Bare := LoadedDebugger(AUse64Bit, False);
    try
      Open := ProcsWithoutAddress(Bare.LocalsReader, Map);
      Late := LoadedDebugger(AUse64Bit, False);
      try
        Before := Late.LocalsReader;
        Assert.AreSame(Bare.LocalsReader, Before, 'Without a .map file the two share a reader');
        Late.LoadMapFile(ChangeFileExt(ExePath(AUse64Bit), '.map'));
        Assert.AreNotSame(Before, Late.LocalsReader, 'The .map file brings a reader of its own');
        Assert.AreEqual(0, ProcsWithoutAddress(Late.LocalsReader, Map), 'It is completed from the .map file');
        Assert.AreEqual(Open, ProcsWithoutAddress(Bare.LocalsReader, Map),
          'The reader of the debugger without a .map file is untouched');
        MapFirst := LoadedDebugger(AUse64Bit, True);
        try
          Assert.AreSame(MapFirst.LocalsReader, Late.LocalsReader, 'The order of loading makes no difference');
        finally
          MapFirst.Free;
        end;
      finally
        Late.Free;
      end;
    finally
      Bare.Free;
    end;
  finally
    Map.Free;
  end;
end;

/// <summary>
///   A file that changed on disk is another file: the kept parse of the
///   one before is not handed out for it. Here the time of last change is
///   the same before and after, as with a file that was put back from a
///   copy: the size alone tells the two apart. The time alone does in
///   TestEveryFileOfTheProgramCounts.
/// </summary>
procedure TDebugInfoCacheTests.TestChangedFileIsParsedAgain;
var
  Again  : IMapFileInfo;
  Changed: IMapFileInfo;
  First  : IMapFileInfo;
  MapFile: String;
begin
  TDebugInfoCache.Capacity := 4;
  MapFile := CopyOfMap(False);
  SetAnotherTimeOfLastChange(MapFile);
  First := TDebugInfoCache.AcquireMap(MapFile);
  Again := TDebugInfoCache.AcquireMap(MapFile);
  Assert.AreSame(First.Parser, Again.Parser, 'The unchanged file is found kept');

  TFile.AppendAllText(MapFile, sLineBreak);
  SetAnotherTimeOfLastChange(MapFile);
  Changed := TDebugInfoCache.AcquireMap(MapFile);
  Assert.AreNotSame(First.Parser, Changed.Parser, 'The changed file is parsed again');
  Assert.AreNotEqual(First.Identity, Changed.Identity);
end;

/// <summary>
///   The debug information of a program is read from its .rsm file, from
///   the program itself and from a .tds file next to it. A change to any
///   of the three makes it another program for the cache. A .tds file
///   that cannot be read leaves the program without TD32 information and
///   breaks nothing else.
/// </summary>
procedure TDebugInfoCacheTests.TestEveryFileOfTheProgramCounts;
var
  CopyBase : String;
  First    : IExeDebugInfo;
  LockedTds: TFileStream;
  NewExe   : IExeDebugInfo;
  NewRsm   : IExeDebugInfo;
  WithTds  : IExeDebugInfo;
begin
  TDebugInfoCache.Capacity := 8;
  CopyBase := CopyOfProgram;
  First := TDebugInfoCache.AcquireExe(CopyBase + '.exe', nil, nil);
  Assert.IsNotNull(First.Td32, 'The fixture is expected to carry TD32 information in the program itself');
  Assert.AreSame(First.Reader, TDebugInfoCache.AcquireExe(CopyBase + '.exe', nil, nil).Reader,
    'The unchanged files are found kept');

  SetAnotherTimeOfLastChange(CopyBase + '.rsm');
  NewRsm := TDebugInfoCache.AcquireExe(CopyBase + '.exe', nil, nil);
  Assert.AreNotSame(First.Reader, NewRsm.Reader, 'Another .rsm file is parsed again');

  TFile.AppendAllText(CopyBase + '.exe', ' ');
  NewExe := TDebugInfoCache.AcquireExe(CopyBase + '.exe', nil, nil);
  Assert.AreNotSame(NewRsm.Reader, NewExe.Reader, 'Another program is parsed again');

  TFile.WriteAllText(CopyBase + '.tds', 'Not TD32 information');
  LockedTds := TFileStream.Create(CopyBase + '.tds', fmOpenRead or fmShareExclusive);
  try
    WithTds := TDebugInfoCache.AcquireExe(CopyBase + '.exe', nil, nil);
  finally
    LockedTds.Free;
  end;
  Assert.AreNotSame(NewExe.Reader, WithTds.Reader, 'A .tds file that appeared makes it another program');
  Assert.IsNotNull(WithTds.Reader, 'The .rsm file is read all the same');
  Assert.IsNull(WithTds.Td32, 'No TD32 information from a .tds file that cannot be read');
end;

/// <summary>
///   The cache keeps as many parses as its capacity says and lets go of
///   the one that was used longest ago.
/// </summary>
procedure TDebugInfoCacheTests.TestCapacityBoundsWhatIsKept;
var
  Loads   : Integer;
  MapOne  : String;
  MapThree: String;
  MapTwo  : String;
begin
  TDebugInfoCache.Capacity := 1;
  MapOne := CopyOfMap(False);
  MapTwo := CopyOfMap(False);
  MapThree := CopyOfMap(False);
  Loads := TDebugInfoCache.Loads;
  TDebugInfoCache.AcquireMap(MapOne);
  TDebugInfoCache.AcquireMap(MapOne);
  Assert.AreEqual(Loads + 1, TDebugInfoCache.Loads, 'The one kept parse is found');
  TDebugInfoCache.AcquireMap(MapTwo);
  TDebugInfoCache.AcquireMap(MapOne);
  Assert.AreEqual(Loads + 3, TDebugInfoCache.Loads, 'The second file took the place of the first');

  TDebugInfoCache.Capacity := 2;
  TDebugInfoCache.AcquireMap(MapTwo);
  TDebugInfoCache.AcquireMap(MapOne);
  TDebugInfoCache.AcquireMap(MapTwo);
  Assert.AreEqual(Loads + 4, TDebugInfoCache.Loads, 'With room for two, both stay');

  // Two was loaded after One, but One is used after it: Two has to go.
  TDebugInfoCache.AcquireMap(MapOne);
  TDebugInfoCache.AcquireMap(MapThree);
  TDebugInfoCache.AcquireMap(MapOne);
  Assert.AreEqual(Loads + 5, TDebugInfoCache.Loads, 'The one used last stays when a third comes');
  TDebugInfoCache.AcquireMap(MapTwo);
  Assert.AreEqual(Loads + 6, TDebugInfoCache.Loads, 'The one used longest ago had to go');
end;

/// <summary>
///   A program that does not exist leaves the debugger without debug
///   information, also when it had some before.
/// </summary>
procedure TDebugInfoCacheTests.TestMissingProgramLeavesNoDebugInfo;
var
  Debugger: TDebugger;
begin
  Debugger := LoadedDebugger(False, True);
  try
    Debugger.LoadDebugInfoFromExe(ChangeFileExt(ExePath(False), '.NoSuchProgram.exe'));
    Assert.IsNull(Debugger.LocalsReader, 'No reader for a program that does not exist');
    Assert.IsNull(Debugger.Td32Reader, 'No TD32 information either');
    Assert.IsTrue(Length(Debugger.GetLocals(0)) = 0, 'And no locals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A kept .rsm file stays mapped and cannot be removed. Once the cache
///   was told to forget the program it can -- and a .map file of the same
///   program, which holds no file, stays kept.
/// </summary>
procedure TDebugInfoCacheTests.TestForgottenProgramLetsGoOfItsFiles;
var
  CopyBase: String;
  Loads   : Integer;
  Removed : Boolean;

  // In a routine of its own: what it is handed must not be held by this
  // test beyond the call.
  procedure LoadIntoTheCache;
  begin
    TDebugInfoCache.AcquireExe(CopyBase + '.exe', TDebugInfoCache.AcquireMap(CopyBase + '.map'), nil);
    TDebugInfoCache.AcquireExe(CopyBase + '.exe', nil, nil);
  end;

begin
  TDebugInfoCache.Capacity := 4;
  CopyBase := CopyOfProgram;

  LoadIntoTheCache;
  Loads := TDebugInfoCache.Loads;

  Removed := DeleteFile(CopyBase + '.rsm');
  Assert.IsFalse(Removed, 'The kept .rsm file is expected to be held');

  TDebugInfoCache.Forget(CopyBase + '.exe');
  Assert.IsTrue(DeleteFile(CopyBase + '.rsm'), 'The forgotten program must have let go of its .rsm file');
  TDebugInfoCache.AcquireMap(CopyBase + '.map');
  Assert.AreEqual(Loads, TDebugInfoCache.Loads, 'The .map file is still kept');
end;

/// <summary>
///   A thread, not yet started, that asks the cache for the debug
///   information of the program AExePath and leaves the reader it was
///   handed in AReader^.
/// </summary>
function TDebugInfoCacheTests.AcquiringThread(const AExePath: String; AReader: PPointer): TThread;
begin
  Result := TThread.CreateAnonymousThread(
    procedure
    begin
      AReader^ := TDebugInfoCache.AcquireExe(AExePath, nil, nil).Reader;
    end);
  Result.FreeOnTerminate := False;
end;

/// <summary>
///   Requests for the same program that arrive at the same time, as from
///   the sessions of several threads, are answered with one parse: the
///   later ones wait for the first and are handed its reader.
/// </summary>
procedure TDebugInfoCacheTests.TestRequestsAtTheSameTimeParseOnce;
var
  Loads  : Integer;
  Readers: array[0..3] of Pointer;
  Threads: array[0..3] of TThread;
begin
  TDebugInfoCache.Capacity := 4;
  Loads := TDebugInfoCache.Loads;
  for var I: Integer := Low(Threads) to High(Threads) do
  begin
    Readers[I] := nil;
    Threads[I] := AcquiringThread(ExePath(False), @Readers[I]);
  end;
  try
    for var I: Integer := Low(Threads) to High(Threads) do
      Threads[I].Start;
    for var I: Integer := Low(Threads) to High(Threads) do
      Threads[I].WaitFor;
  finally
    for var I: Integer := Low(Threads) to High(Threads) do
      Threads[I].Free;
  end;

  Assert.AreEqual(Loads + 1, TDebugInfoCache.Loads, 'One parse for all of them');
  Assert.IsNotNull(Readers[0], 'The fixture is expected to carry debug information');
  for var I: Integer := 1 to High(Readers) do
    Assert.IsTrue(Readers[0] = Readers[I], Format('Thread %d was handed the reader of the first', [I]));
end;

/// <summary>
///   Loads the debug information of the fixture into a debugger that is
///   freed again, with a listener that counts the steps it hears of in
///   APhases^ and holds a witness, which sets AReleased^ once the
///   listener is gone.
/// </summary>
procedure TDebugInfoCacheTests.LoadWithAListener(APhases: PInteger; AReleased: PBoolean);
var
  Debugger: TDebugger;
  Witness : IInterface;
begin
  Witness := TReleaseWitness.Create(AReleased);
  Debugger := TDebugger.Create;
  try
    Debugger.LoadDebugInfoFromExe(ExePath(False),
      procedure(APhase: String)
      begin
        if Assigned(Witness) then
          Inc(APhases^);
      end);
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The listener for the steps of a parse belongs to the debugger that
///   asked for it. The debug information that the cache keeps beyond that
///   debugger must not hold on to it.
/// </summary>
procedure TDebugInfoCacheTests.TestThePhaseListenerIsLetGoOf;
var
  Phases  : Integer;
  Released: Boolean;
begin
  TDebugInfoCache.Capacity := 4;
  Phases := 0;
  Released := False;
  LoadWithAListener(@Phases, @Released);
  Assert.IsTrue(Phases > 0, 'The listener is expected to hear of the steps of the parse');
  Assert.IsTrue(Released, 'The kept debug information still holds the listener of the debugger that is gone');
end;

procedure TDebugInfoCacheTests.TestMapCompletesACopyOfItsOwn32;
begin
  DoTestMapCompletesACopyOfItsOwn(False);
end;

procedure TDebugInfoCacheTests.TestMapLoadedAfterwards32;
begin
  DoTestMapLoadedAfterwards(False);
end;

{$IFDEF CPUX64}
procedure TDebugInfoCacheTests.TestMapCompletesACopyOfItsOwn64;
begin
  DoTestMapCompletesACopyOfItsOwn(True);
end;

procedure TDebugInfoCacheTests.TestMapLoadedAfterwards64;
begin
  DoTestMapLoadedAfterwards(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TDebugInfoCacheTests);

end.
