// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Debugger.DebugInfoCache;

// The parsed debug information of a program -- its .map file, its .rsm
// file and its TD32 information -- in a form that several debuggers can
// hold at the same time, and a cache that hands the same parse to every
// debugger that asks for the same files.
//
// The cache keeps nothing unless it is given a capacity; without one
// every request parses the files anew and the debugger that asked is the
// only holder. A kept .rsm stays mapped, which blocks the linker from
// writing the file again, so a program that builds what it debugs must
// not keep entries beyond the session, or must have the cache forget the
// program before it is built again. The unit tests set a capacity: they
// start hundreds of sessions on the same two fixture programs.
//
// Nothing here changes after it was loaded, with one exception that
// holders must know: the readers fill lookup tables of their own on
// first use. They are no more safe for use from several threads at once
// than a reader that one debugger owns.

interface

uses

  Winapi.Windows,

  System.SyncObjs,
  System.SysUtils,

  DPT.MapFileParser,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Td32.Reader;

type

  /// <summary>
  ///   One parse that the cache can keep. Identity names the files it was
  ///   read from together with their sizes and times of last change; a
  ///   file that changed has another identity.
  /// </summary>
  ICachedDebugInfo = interface
    ['{6E0C9B5F-0D0C-4C5B-9C55-0B2B6E0E7A51}']
    function Identity: String;
  end;

  /// <summary>
  ///   The parsed .map file of a program.
  /// </summary>
  IMapFileInfo = interface(ICachedDebugInfo)
    ['{B2A3E0A4-8F0D-4B8A-8B60-51C7D1F0C2E3}']
    function Parser: TMapFileParser;
  end;

  /// <summary>
  ///   The parsed debug information of a program: the reader of its .rsm
  ///   file, in which the routines without an address of their own have
  ///   the one from the .map file it was loaded with, and the reader of
  ///   its TD32 information, nil when the program carries none.
  /// </summary>
  IExeDebugInfo = interface(ICachedDebugInfo)
    ['{0F4D6C1B-5A0E-4E0F-9D53-7A8C4B1E2D64}']
    function ExePath: String;
    function Reader: TRsmReader;
    function Td32: TTd32Reader;
  end;

  TDebugInfoCache = class
  strict private
    class var
      FCapacity: Integer;
      FKept    : TArray<ICachedDebugInfo>;
      FLoads   : Integer;
      FLock    : TCriticalSection;
    class function  Acquire(const AIdentity: String; const ALoad: TFunc<ICachedDebugInfo>): ICachedDebugInfo;
    class function  Find(const AIdentity: String; out AInfo: ICachedDebugInfo): Boolean;
    class procedure SetCapacity(AValue: Integer); static;
    class procedure Shrink(AKeep: Integer);
  public
    class constructor Create;
    class destructor Destroy;
    class function  AcquireExe(const AExePath: String; const AMap: IMapFileInfo;
      const AOnPhase: TProc<String>): IExeDebugInfo;
    class function  AcquireMap(const AMapFileName: String): IMapFileInfo;
    class procedure Forget(const AExePath: String);
    /// <summary>
    ///   How many parses the cache keeps after their last holder let go
    ///   of them; 0, the default, keeps none.
    /// </summary>
    class property Capacity: Integer read FCapacity write SetCapacity;
    /// <summary>
    ///   How many times files were parsed since the program started.
    /// </summary>
    class property Loads: Integer read FLoads;
  end;

implementation

type

  TMapFileInfo = class(TInterfacedObject, ICachedDebugInfo, IMapFileInfo)
  private
    FIdentity: String;
    FParser  : TMapFileParser;
  public
    constructor Create(const AIdentity, AMapFileName: String);
    destructor Destroy; override;
    function Identity: String;
    function Parser: TMapFileParser;
  end;

  TExeDebugInfo = class(TInterfacedObject, ICachedDebugInfo, IExeDebugInfo)
  private
    FExePath : String;
    FIdentity: String;
    FReader  : TRsmReader;
    FTd32    : TTd32Reader;
    procedure CompleteProcAddresses(AMap: TMapFileParser);
    procedure LoadTd32(const AExePath: String; const AOnPhase: TProc<String>);
  public
    constructor Create(const AIdentity, AExePath: String; AMap: TMapFileParser;
      const AOnPhase: TProc<String>);
    destructor Destroy; override;
    function ExePath: String;
    function Identity: String;
    function Reader: TRsmReader;
    function Td32: TTd32Reader;
  end;

/// <summary>
///   The file AFileName with its size and its time of last change, as one
///   string: what tells a file from the file of the same name that
///   replaced it. A file that does not exist is named as missing.
/// </summary>
function FileStamp(const AFileName: String): String;
var
  Data: TWin32FileAttributeData;
begin
  Result := AnsiLowerCase(ExpandFileName(AFileName));
  if GetFileAttributesEx(PChar(AFileName), GetFileExInfoStandard, @Data) then
    Result := Format('%s*%x.%x*%x.%x', [Result, Data.nFileSizeHigh, Data.nFileSizeLow,
      Data.ftLastWriteTime.dwHighDateTime, Data.ftLastWriteTime.dwLowDateTime])
  else
    Result := Result + '*missing';
end;

{ TMapFileInfo }

constructor TMapFileInfo.Create(const AIdentity, AMapFileName: String);
begin
  inherited Create;
  FIdentity := AIdentity;
  FParser := TMapFileParser.Create(AMapFileName);
end;

destructor TMapFileInfo.Destroy;
begin
  FParser.Free;
  inherited Destroy;
end;

function TMapFileInfo.Identity: String;
begin
  Result := FIdentity;
end;

function TMapFileInfo.Parser: TMapFileParser;
begin
  Result := FParser;
end;

{ TExeDebugInfo }

/// <summary>
///   Loads the .rsm file of the program AExePath, gives the routines
///   without an address the one from AMap (nil for no .map file) and
///   loads the TD32 information. AOnPhase hears of the steps while they
///   run and is let go of afterwards. Raises what the .rsm reader raises.
/// </summary>
constructor TExeDebugInfo.Create(const AIdentity, AExePath: String; AMap: TMapFileParser;
  const AOnPhase: TProc<String>);
begin
  inherited Create;
  FIdentity := AIdentity;
  FExePath := ExpandFileName(AExePath);
  FReader := TRsmReader.Create;
  FReader.OnPhase := AOnPhase;
  try
    FReader.LoadFromFile(AExePath);
  finally
    FReader.OnPhase := nil;
  end;
  if Assigned(AMap) then
    CompleteProcAddresses(AMap);
  LoadTd32(AExePath, AOnPhase);
end;

destructor TExeDebugInfo.Destroy;
begin
  FTd32.Free;
  FReader.Free;
  inherited Destroy;
end;

/// <summary>
///   The scanner decodes the address slot of every proc record that has
///   one (Format.md §4.1), so a proc normally arrives with a non-zero
///   SegmentOffset. This is the backstop for the entries that do not:
///   records whose slot is empty (the Win64 forms of Format.md §6.51) and
///   names known only from reference records. Such a proc sits at
///   SegmentOffset = 0 and is invisible to FindProcContaining. The .map
///   file lists every proc by name in the same segment-relative
///   coordinates SegmentOffset uses, so each RSM proc with a missing
///   offset gets the value of AMap. After that the proc sizes are
///   recomputed by gap so that the ranges of FindProcContaining are
///   correct again.
/// </summary>
procedure TExeDebugInfo.CompleteProcAddresses(AMap: TMapFileParser);
var
  I      : Integer;
  P      : TRsmProc;
  Patched: Boolean;
  VA     : UInt64;
begin
  Patched := False;
  for I := 0 to FReader.Procs.Count - 1 do
  begin
    P := FReader.Procs[I];
    if P.SegmentOffset <> 0 then Continue;
    if P.Name = '' then Continue;
    // Only the name's index owner may borrow the .map address. An
    // address-less entry whose name now resolves to another routine (a
    // same-named twin that has code, Format.md §4.1) owns no code of its
    // own; giving it the twin's address would shadow the twin in
    // FindProcContaining and hand out the wrong locals.
    if FReader.FindProcByName(P.Name) <> I then Continue;
    VA := AMap.VAFromSimpleName(P.Name);
    if VA = 0 then Continue;
    P.SegmentOffset := NativeUInt(VA);
    FReader.Procs[I] := P;
    Patched := True;
  end;
  if Patched then
    FReader.RecomputeProcSizes;
end;

/// <summary>
///   Loads the TD32 information of the program AExePath from the sidecar
///   <c>&lt;exe&gt;.tds</c> (preferred) or from the program itself. It
///   is kept only when it carries the member->type graph; otherwise Td32
///   stays nil, which reads as "RSM only". Never raises: TD32 is an
///   accelerator, not a requirement.
/// </summary>
procedure TExeDebugInfo.LoadTd32(const AExePath: String; const AOnPhase: TProc<String>);
var
  Loaded : TTd32Reader;
  TdsPath: String;
begin
  Loaded := TTd32Reader.Create;
  try
    TdsPath := ChangeFileExt(AExePath, '.tds');
    if FileExists(TdsPath) then
      Loaded.LoadFromTdsFile(TdsPath)   // dcc32 -VT detached sidecar (preferred)
    else
      Loaded.LoadFromFile(AExePath);    // embedded TD32 (-V); empty if absent
  except
    // A parse/IO failure must never break the RSM-backed session.
    Loaded.Free;
    Exit;
  end;
  if Loaded.Classes.Count > 0 then
  begin
    FTd32 := Loaded;
    if Assigned(AOnPhase) then
      AOnPhase(Format('td32: loaded %d types (member->type authoritative)', [Loaded.Classes.Count]));
  end
  else
    Loaded.Free;
end;

function TExeDebugInfo.ExePath: String;
begin
  Result := FExePath;
end;

function TExeDebugInfo.Identity: String;
begin
  Result := FIdentity;
end;

function TExeDebugInfo.Reader: TRsmReader;
begin
  Result := FReader;
end;

function TExeDebugInfo.Td32: TTd32Reader;
begin
  Result := FTd32;
end;

{ TDebugInfoCache }

class constructor TDebugInfoCache.Create;
begin
  FLock := TCriticalSection.Create;
end;

class destructor TDebugInfoCache.Destroy;
begin
  FKept := nil;
  FLock.Free;
end;

/// <summary>
///   The kept parse with the identity AIdentity, moved to the front of
///   the kept ones as the one used last.
/// </summary>
class function TDebugInfoCache.Find(const AIdentity: String; out AInfo: ICachedDebugInfo): Boolean;
var
  I: Integer;
begin
  for I := 0 to High(FKept) do
    if FKept[I].Identity = AIdentity then
    begin
      AInfo := FKept[I];
      Delete(FKept, I, 1);
      Insert(AInfo, FKept, 0);
      Exit(True);
    end;
  AInfo := nil;
  Result := False;
end;

/// <summary>
///   Lets go of the kept parses that were used longest ago until at most
///   AKeep remain.
/// </summary>
class procedure TDebugInfoCache.Shrink(AKeep: Integer);
begin
  if AKeep < 0 then
    AKeep := 0;
  if Length(FKept) > AKeep then
    SetLength(FKept, AKeep);
end;

/// <summary>
///   The kept parse with the identity AIdentity, or the one that ALoad
///   makes, which is then kept as the one used last when the cache keeps
///   anything at all. Room for a new parse is made before it is loaded,
///   so that the cache never holds more than its capacity. Whoever asks
///   while a parse is being loaded waits for it; who asked for the same
///   files is then handed that parse.
/// </summary>
class function TDebugInfoCache.Acquire(const AIdentity: String;
  const ALoad: TFunc<ICachedDebugInfo>): ICachedDebugInfo;
begin
  FLock.Enter;
  try
    if Find(AIdentity, Result) then
      Exit;
    Shrink(FCapacity - 1);
    Result := ALoad();
    Inc(FLoads);
    if FCapacity > 0 then
      Insert(Result, FKept, 0);
  finally
    FLock.Leave;
  end;
end;

class procedure TDebugInfoCache.SetCapacity(AValue: Integer);
begin
  FLock.Enter;
  try
    FCapacity := AValue;
    Shrink(AValue);
  finally
    FLock.Leave;
  end;
end;

/// <summary>
///   Lets go of the kept debug information of the program AExePath, in
///   every form it is kept in. That unmaps its .rsm file, unless a
///   debugger still holds it: the file can then be written again or
///   removed.
/// </summary>
class procedure TDebugInfoCache.Forget(const AExePath: String);
var
  Exe : IExeDebugInfo;
  Path: String;
begin
  Path := ExpandFileName(AExePath);
  FLock.Enter;
  try
    for var I: Integer := High(FKept) downto 0 do
      if Supports(FKept[I], IExeDebugInfo, Exe) and SameFileName(Exe.ExePath, Path) then
        Delete(FKept, I, 1);
  finally
    FLock.Leave;
  end;
end;

/// <summary>
///   The parsed .map file AMapFileName: the kept parse of the file as it
///   is on disk now, or a new one.
/// </summary>
class function TDebugInfoCache.AcquireMap(const AMapFileName: String): IMapFileInfo;
var
  Identity: String;
begin
  Identity := 'map*' + FileStamp(AMapFileName);
  Result := Acquire(Identity,
    function: ICachedDebugInfo
    begin
      Result := TMapFileInfo.Create(Identity, AMapFileName);
    end) as IMapFileInfo;
end;

/// <summary>
///   The parsed debug information of the program AExePath, completed from
///   the .map file AMap (nil for none): the kept parse of the files as
///   they are on disk now, or a new one. The same program is kept once
///   for every .map file it was completed from, because the completion
///   changes the reader. AOnPhase hears of the steps of a new parse; a
///   kept one has none.
/// </summary>
class function TDebugInfoCache.AcquireExe(const AExePath: String; const AMap: IMapFileInfo;
  const AOnPhase: TProc<String>): IExeDebugInfo;
var
  Identity: String;
  Parser  : TMapFileParser;
begin
  Identity := 'exe*' + FileStamp(AExePath) + '*' + FileStamp(ChangeFileExt(AExePath, '.rsm')) + '*' +
    FileStamp(ChangeFileExt(AExePath, '.tds'));
  Parser := nil;
  if Assigned(AMap) then
  begin
    Identity := Identity + '*' + AMap.Identity;
    Parser := AMap.Parser;
  end;
  Result := Acquire(Identity,
    function: ICachedDebugInfo
    begin
      Result := TExeDebugInfo.Create(Identity, AExePath, Parser, AOnPhase);
    end) as IExeDebugInfo;
end;

end.
