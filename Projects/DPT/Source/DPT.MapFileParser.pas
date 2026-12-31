// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.MapFileParser;

interface

uses

  mormot.core.collections;

type

  TMapLineNumber = record
    LineNumber: Integer;
    Segment   : Word;
    /// The file the line is in, without path: the source file the section
    /// header names in parentheses. A unit that instantiates a generic type
    /// of another unit has sections with the source file of that type.
    SourceName: string;
    UnitName  : string;
    VA        : UInt64;
  end;

  /// <summary>
  ///   A routine a source line has code in: the routine's name as the .map
  ///   lists it and the lowest address of the line in the routine.
  /// </summary>
  TMapLineRoutine = record
    Name: String;
    VA  : UInt64;
  end;

  TMapProcName = record
    Name   : string;
    Segment: Word;
    VA     : UInt64;
    /// True when the symbol lives in a CODE / ICODE segment, false when
    /// it lives in DATA / BSS / TLS. Set at parse time from the segment
    /// class table. Lets simple-name lookups break suffix-match ties in
    /// favour of variables over methods -- if the user types
    /// "AppCaps", they almost always want the global variable, not a
    /// unit-init procedure that happens to share the suffix.
    IsCode : Boolean;
  end;

  TMapSegment = record
    EndVA   : UInt64;
    Segment : Word;
    StartVA : UInt64;
    UnitName: string;
  end;

  TMapSegmentClass = record
    IsTLS  : Boolean;
    /// True for CODE / ICODE class segments (the class column in the
    /// segment table). Used by BuildSimpleNameIndex so suffix-collision
    /// resolution prefers DATA / BSS variables over CODE methods.
    IsCode : Boolean;
    Len    : UInt64;
    Segment: Word;
    Start  : UInt64;
    VA     : UInt64;
  end;

  /// <summary>Parses Delphi MAP files to extract symbol information for debugging.
  /// All address lookups use Virtual Addresses (VA), which are relative offsets
  /// from the code segment start. The debugger converts absolute process addresses
  /// to VAs by subtracting the module base address and the section offset ($1000).
  /// Supports both 32-bit and 64-bit MAP files natively using UInt64 addresses.</summary>
  TMapFileParser = class
  private
    FLastSegmentIndex: Integer;
    FLineNumbers     : IList<TMapLineNumber>;
    FProcNames       : IList<TMapProcName>;
    /// Lazy O(1) lookup table for VAFromSimpleName, keyed by the
    /// lowercased portion of a qualified map name AFTER the last
    /// dot, mapping to the FProcNames index of the chosen entry.
    /// Storing the INDEX rather than just the VA lets the build
    /// pass break suffix-collision ties (CODE vs DATA) by consulting
    /// FProcNames[idx].IsCode, while VAFromSimpleName remains O(1).
    /// Nil until the first call asks for it. Populated by walking
    /// FProcNames once; subsequent lookups are pure hashtable hits.
    /// Without this, PatchRsmProcAddresses-from-Map turns into
    /// procs * map-entries linear scans, which on TFW (36k procs,
    /// 36k map entries) costs ~8 minutes.
    FSimpleNameIndex : IKeyValue<String, Integer>;
    /// Lower-case qualified name -> FProcNames index of its first entry
    /// in address order, and for every entry the index of the next one
    /// with the same name (-1: none). Built on first use.
    FQualifiedNameIndex: IKeyValue<String, Integer>;
    FQualifiedNameNext : TArray<Integer>;
    FSegmentClasses  : IList<TMapSegmentClass>;
    FSegments        : IList<TMapSegment>;
    procedure BuildQualifiedNameIndex;
    procedure BuildSimpleNameIndex;
    function GetLineNumberByIndex(Index: Integer): TMapLineNumber;
    function GetLineNumbersCnt: Integer;
    function GetSegmentByIndex(Index: Integer): TMapSegment;
    function GetSegmentsCnt: Integer;
    function IndexOfSegment(Addr: UInt64): Integer;
    function MAPAddrToVA(Addr: UInt64): UInt64;
    function ModuleStartFromAddr(Addr: UInt64): UInt64;
    procedure Parse(const AContent: RawByteString);
    procedure ParseClassTable(var P: PAnsiChar; EndP: PAnsiChar);
    procedure ParseDetailedSegments(var P: PAnsiChar; EndP: PAnsiChar);
    procedure ParseLineNumbers(var P: PAnsiChar; EndP: PAnsiChar);
    procedure ParsePublicsByValue(var P: PAnsiChar; EndP: PAnsiChar);
    procedure SortArrays;
  public
    constructor Create(const AMapFileName: string);
    function LineIndexFromAddr(Addr: UInt64): Integer;
    function LineNumberFromAddr(Addr: UInt64): Integer; overload;
    function LineNumberFromAddr(Addr: UInt64; out Offset: Integer): Integer; overload;
    function ModuleNameFromAddr(Addr: UInt64): string;
    function ProcNameFromAddr(Addr: UInt64): string; overload;
    function ProcNameFromAddr(Addr: UInt64; out Offset: Integer): string; overload;
    function RoutinesOfSourceLine(const ASourceFile: String; ALineNumber: Integer): TArray<TMapLineRoutine>;
    function VAFromUnitAndProcName(const AUnitName, AProcName: string): UInt64;
    function VAsFromUnitAndProcName(const AUnitName, AProcName: string): TArray<UInt64>;
    /// <summary>
    ///   Returns the VA of the first procedure/global whose qualified
    ///   map-file name ends in '.<AProcName>' (case-insensitive). Used
    ///   when callers have just the simple identifier and no unit
    ///   prefix; returns 0 when no such name is in the map.
    /// </summary>
    function VAFromSimpleName(const AProcName: string): UInt64;
    property LineNumberByIndex[Index: Integer]: TMapLineNumber read GetLineNumberByIndex;
    property LineNumbersCnt: Integer read GetLineNumbersCnt;
    property SegmentByIndex[Index: Integer]: TMapSegment read GetSegmentByIndex;
    property SegmentsCnt: Integer read GetSegmentsCnt;
  end;

implementation

uses

  System.Classes,
  System.SysUtils,

  DPT.Identifiers;

function IsHexChar(C: AnsiChar): Boolean; inline;
begin
  Result := (C >= '0') and (C <= '9') or
            (C >= 'A') and (C <= 'F') or
            (C >= 'a') and (C <= 'f');
end;

function ReadHexValue(var P: PAnsiChar; EndP: PAnsiChar): UInt64;
var
  C: AnsiChar;
begin
  Result := 0;
  while (P < EndP) do
  begin
    C := P^;
    case C of
      '0'..'9': Result := (Result shl 4) or UInt64(Ord(C) - Ord('0'));
      'A'..'F': Result := (Result shl 4) or UInt64(Ord(C) - Ord('A') + 10);
      'a'..'f': Result := (Result shl 4) or UInt64(Ord(C) - Ord('a') + 10);
    else
      Break;
    end;
    Inc(P);
  end;
  // Skip trailing 'H' suffix if present
  if (P < EndP) and (P^ = 'H') then
    Inc(P);
end;

procedure ReadAddress(var P: PAnsiChar; EndP: PAnsiChar; out Segment: Word; out Offset: UInt64);
begin
  Segment := Word(ReadHexValue(P, EndP));
  if (P < EndP) and (P^ = ':') then
    Inc(P);
  Offset := ReadHexValue(P, EndP);
end;

procedure SkipSpaces(var P: PAnsiChar; EndP: PAnsiChar); inline;
begin
  while (P < EndP) and (P^ = ' ') do
    Inc(P);
end;

procedure SkipToNextLine(var P: PAnsiChar; EndP: PAnsiChar); inline;
begin
  while (P < EndP) and (P^ <> #10) do
    Inc(P);
  if (P < EndP) then
    Inc(P);
end;

function ReadToken(var P: PAnsiChar; EndP: PAnsiChar): string;
var
  Start: PAnsiChar;
begin
  Start := P;
  while (P < EndP) and (P^ > ' ') do
    Inc(P);
  SetString(Result, Start, P - Start);
end;

// The rest of a line is the name of a public symbol. The linker writes
// one with a letter beyond ASCII as UTF-8, as the .rsm file has it.
function ReadRestOfLine(var P: PAnsiChar; EndP: PAnsiChar): string;
var
  BeyondAscii: Boolean;
  E          : PAnsiChar;
  Start      : PAnsiChar;
begin
  Start := P;
  BeyondAscii := False;
  while (P < EndP) and (P^ <> #13) and (P^ <> #10) do
  begin
    if Ord(P^) >= $80 then
      BeyondAscii := True;
    Inc(P);
  end;
  E := P;
  // Trim trailing spaces
  while (E > Start) and ((E - 1)^ = ' ') do
    Dec(E);
  Result := IdentifierFromBytes(Start, E - Start, BeyondAscii);
end;

function SyncToHeader(var P: PAnsiChar; EndP: PAnsiChar; const AHeader: RawByteString): Boolean;
var
  HeaderLen: Integer;
  LineEnd  : PAnsiChar;
  LineStart: PAnsiChar;
  SearchPos: PAnsiChar;
begin
  HeaderLen := Length(AHeader);
  while P + HeaderLen <= EndP do
  begin
    LineStart := P;
    LineEnd := P;
    while (LineEnd < EndP) and (LineEnd^ <> #10) do
      Inc(LineEnd);
    // Search for AHeader anywhere in the current line
    SearchPos := LineStart;
    while SearchPos + HeaderLen <= LineEnd do
    begin
      if CompareMem(SearchPos, Pointer(AHeader), HeaderLen) then
      begin
        P := LineEnd;
        if P < EndP then Inc(P); // skip #10
        Exit(True);
      end;
      Inc(SearchPos);
    end;
    P := LineEnd;
    if P < EndP then Inc(P);
  end;
  Result := False;
end;

function SyncToPrefix(var P: PAnsiChar; EndP: PAnsiChar; const APrefix: RawByteString): Boolean;
var
  PrefixLen: Integer;
begin
  PrefixLen := Length(APrefix);
  while P + PrefixLen <= EndP do
  begin
    SkipSpaces(P, EndP);
    if CompareMem(P, Pointer(APrefix), PrefixLen) then
      Exit(True);
    SkipToNextLine(P, EndP);
  end;
  Result := False;
end;

function ExtractModuleName(const AQualifiedName: string): string;
var
  DotPos: Integer;
begin
  DotPos := Pos('.', AQualifiedName);
  if DotPos > 0 then
    Result := Copy(AQualifiedName, 1, DotPos - 1)
  else
    Result := AQualifiedName;
end;

{ TMapFileParser }

constructor TMapFileParser.Create(const AMapFileName: string);
var
  Content: RawByteString;
  Stream : TFileStream;
begin
  inherited Create;
  FSegmentClasses := Collections.NewPlainList<TMapSegmentClass>;
  FSegments := Collections.NewPlainList<TMapSegment>;
  FProcNames := Collections.NewPlainList<TMapProcName>;
  FLineNumbers := Collections.NewPlainList<TMapLineNumber>;
  if not FileExists(AMapFileName) then
    Exit;
  Stream := TFileStream.Create(AMapFileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Content, Stream.Size);
    if Stream.Size > 0 then
      Stream.ReadBuffer(Content[1], Stream.Size);
  finally
    Stream.Free;
  end;
  Parse(Content);
end;

procedure TMapFileParser.Parse(const AContent: RawByteString);
var
  EndP : PAnsiChar;
  P    : PAnsiChar; 
  SaveP: PAnsiChar;
begin
  if Length(AContent) = 0 then
    Exit;

  P := PAnsiChar(AContent);
  EndP := P + Length(AContent);

  // 1. Class table (segment headers)
  SaveP := P;
  ParseClassTable(P, EndP);

  // 2. Detailed segments (module/unit mapping)
  P := SaveP;
  ParseDetailedSegments(P, EndP);

  // 3. Publics by Value (procedure names)
  P := SaveP;
  ParsePublicsByValue(P, EndP);

  // 4. Line numbers
  P := SaveP;
  ParseLineNumbers(P, EndP);

  SortArrays;
end;

procedure TMapFileParser.ParseClassTable(var P: PAnsiChar; EndP: PAnsiChar);
var
  ClassName  : string;
  Len        : UInt64;
  Offset     : UInt64;
  SectionName: string;
  Seg        : Word;
begin
  // Sync to "Start" header line
  if not SyncToHeader(P, EndP, ' Start') then
    Exit;

  // Skip empty lines
  while (P < EndP) and ((P^ = #13) or (P^ = #10) or (P^ = ' ')) do
  begin
    if (P^ = #10) then
    begin
      // Check if next line has content
      var NextP := P + 1;
      while (NextP < EndP) and (NextP^ = ' ') do Inc(NextP);
      if (NextP >= EndP) or (NextP^ = #13) or (NextP^ = #10) then
        Break;
    end;
    Inc(P);
  end;

  while (P < EndP) do
  begin
    SkipSpaces(P, EndP);
    if (P >= EndP) or not IsHexChar(P^) then
      Break;

    ReadAddress(P, EndP, Seg, Offset);
    SkipSpaces(P, EndP);
    Len := ReadHexValue(P, EndP);
    SkipSpaces(P, EndP);
    SectionName := ReadToken(P, EndP);
    SkipSpaces(P, EndP);
    ClassName := ReadToken(P, EndP);
    SkipToNextLine(P, EndP);

    var SC: TMapSegmentClass;
    SC.Segment := Seg;
    SC.Start := Offset;
    SC.Len := Len;
    SC.IsTLS := SameText(Copy(ClassName, 1, 3), 'TLS');
    SC.IsCode := SameText(ClassName, 'CODE') or SameText(ClassName, 'ICODE');
    if SC.IsTLS then
      SC.VA := Offset
    else
      SC.VA := MAPAddrToVA(Offset);
    FSegmentClasses.Add(SC);
  end;
end;

procedure TMapFileParser.ParseDetailedSegments(var P: PAnsiChar; EndP: PAnsiChar);
var
  Len       : UInt64;
  ModuleName: string;
  Offset    : UInt64;
  Seg       : Word;
  SegIndex  : Integer;
  VA        : UInt64;
begin
  if not SyncToHeader(P, EndP, 'Detailed map of segments') then
    Exit;

  while (P < EndP) do
  begin
    SkipSpaces(P, EndP);
    // Skip blank lines
    if (P < EndP) and ((P^ = #13) or (P^ = #10)) then
    begin
      SkipToNextLine(P, EndP);
      Continue;
    end;
    if (P >= EndP) or not IsHexChar(P^) then
      Break;

    ReadAddress(P, EndP, Seg, Offset);
    SkipSpaces(P, EndP);
    Len := ReadHexValue(P, EndP);

    // Read rest of line to find M= parameter
    ModuleName := '';
    while (P < EndP) and (P^ <> #13) and (P^ <> #10) do
    begin
      if (P^ = 'M') and ((P + 1) < EndP) and ((P + 1)^ = '=') then
      begin
        Inc(P, 2);
        ModuleName := ReadToken(P, EndP);
      end
      else
        Inc(P);
    end;
    SkipToNextLine(P, EndP);

    if ModuleName = '' then
      Continue;

    // Find matching segment class
    SegIndex := -1;
    for var I := 0 to FSegmentClasses.Count - 1 do
      if (FSegmentClasses[I].Segment = Seg) and (Offset < FSegmentClasses[I].Len) then
      begin
        SegIndex := I;
        Break;
      end;
    if SegIndex < 0 then
      Continue;

    if FSegmentClasses[SegIndex].IsTLS then
      VA := Offset
    else
      VA := MAPAddrToVA(Offset + FSegmentClasses[SegIndex].Start);

    var Segment: TMapSegment;
    Segment.Segment := Seg;
    Segment.StartVA := VA;
    Segment.EndVA := VA + Len;
    Segment.UnitName := ModuleName;
    FSegments.Add(Segment);
  end;
end;

procedure TMapFileParser.ParsePublicsByValue(var P: PAnsiChar; EndP: PAnsiChar);
const
  Header: RawByteString = 'Publics by Value';
var
  Name    : string;
  Offset  : UInt64;
  Seg     : Word;
  SegIndex: Integer;
  VA      : UInt64;
begin
  // Find a line containing "Publics by Value"
  if not SyncToHeader(P, EndP, Header) then
    Exit;

  // Skip empty lines after header
  while (P < EndP) and ((P^ = #13) or (P^ = #10)) do
    Inc(P);

  while (P < EndP) do
  begin
    SkipSpaces(P, EndP);
    if (P >= EndP) or not IsHexChar(P^) then
      Break;

    ReadAddress(P, EndP, Seg, Offset);
    SkipSpaces(P, EndP);
    Name := ReadRestOfLine(P, EndP);
    SkipToNextLine(P, EndP);

    if Name = '' then
      Continue;

    // Find matching segment class
    SegIndex := -1;
    for var I := 0 to FSegmentClasses.Count - 1 do
      if (FSegmentClasses[I].Segment = Seg) and (Offset < FSegmentClasses[I].Len) then
      begin
        SegIndex := I;
        Break;
      end;
    if SegIndex < 0 then
      Continue;

    if FSegmentClasses[SegIndex].IsTLS then
      VA := Offset
    else
      VA := MAPAddrToVA(Offset + FSegmentClasses[SegIndex].Start);

    var Proc: TMapProcName;
    Proc.Segment := Seg;
    Proc.VA := VA;
    Proc.Name := Name;
    Proc.IsCode := FSegmentClasses[SegIndex].IsCode;
    FProcNames.Add(Proc);
  end;
end;

procedure TMapFileParser.ParseLineNumbers(var P: PAnsiChar; EndP: PAnsiChar);
const
  LineNumberPrefix: RawByteString = 'Line numbers for ';
var
  LineNum   : Integer;
  Offset    : UInt64;
  Seg       : Word;
  SegIndex  : Integer;
  SourceName: string;
  UnitName  : string;
  VA        : UInt64;
begin
  while SyncToPrefix(P, EndP, LineNumberPrefix) do
  begin
    Inc(P, Length(LineNumberPrefix));
    // Read unit name until '('. Header format is "Line numbers for <UnitName>(<SourceFile>)"
    // where <UnitName> is the fully qualified Delphi module name (may contain dots,
    // e.g. "My.Dotted.Unit"). Do not trim at the first dot.
    var Start := P;
    while (P < EndP) and (P^ <> '(') and (P^ <> #13) and (P^ <> #10) do
      Inc(P);
    SetString(UnitName, Start, P - Start);
    // The source file in parentheses: the program has it with its path
    SourceName := UnitName;
    if (P < EndP) and (P^ = '(') then
    begin
      Inc(P);
      Start := P;
      while (P < EndP) and (P^ <> ')') and (P^ <> #13) and (P^ <> #10) do
        Inc(P);
      SetString(SourceName, Start, P - Start);
      SourceName := ExtractFileName(SourceName);
    end;
    SkipToNextLine(P, EndP);

    // Skip empty lines
    while (P < EndP) and ((P^ = #13) or (P^ = #10)) do
      Inc(P);

    // Read line number entries: "lineNum SSSS:OOOOOOOO" (multiple per line)
    while (P < EndP) do
    begin
      // Skip whitespace including newlines between line number rows
      while (P < EndP) and ((P^ = ' ') or (P^ = #13) or (P^ = #10) or (P^ = #9)) do
        Inc(P);
      if (P >= EndP) or ((P^ < '0') or (P^ > '9')) then
        Break;

      // Read line number (decimal)
      LineNum := 0;
      while (P < EndP) and (P^ >= '0') and (P^ <= '9') do
      begin
        LineNum := LineNum * 10 + Ord(P^) - Ord('0');
        Inc(P);
      end;

      SkipSpaces(P, EndP);
      if (P >= EndP) or not IsHexChar(P^) then
        Break;

      ReadAddress(P, EndP, Seg, Offset);

      // Find matching segment class
      SegIndex := -1;
      for var I := 0 to FSegmentClasses.Count - 1 do
        if (FSegmentClasses[I].Segment = Seg) and (Offset < FSegmentClasses[I].Len) then
        begin
          SegIndex := I;
          Break;
        end;
      if SegIndex < 0 then
        Continue;

      if FSegmentClasses[SegIndex].IsTLS then
        VA := Offset
      else
        VA := MAPAddrToVA(Offset + FSegmentClasses[SegIndex].Start);

      if VA = 0 then
        Continue;

      var LN: TMapLineNumber;
      LN.Segment := Seg;
      LN.VA := VA;
      LN.LineNumber := LineNum;
      LN.SourceName := SourceName;
      LN.UnitName := UnitName;
      FLineNumbers.Add(LN);
    end;
  end;
end;

function TMapFileParser.MAPAddrToVA(Addr: UInt64): UInt64;
begin
  if (FSegmentClasses.Count > 0) and (FSegmentClasses[0].Start > 0) and
     (Addr >= FSegmentClasses[0].Start) then
    Result := Addr - FSegmentClasses[0].Start
  else
    Result := Addr;
end;

function CompareLineNumbers(const A, B): Integer;
begin
  if TMapLineNumber(A).VA < TMapLineNumber(B).VA then Result := -1
  else if TMapLineNumber(A).VA > TMapLineNumber(B).VA then Result := 1
  else Result := 0;
end;

function CompareProcNames(const A, B): Integer;
begin
  if TMapProcName(A).VA < TMapProcName(B).VA then Result := -1
  else if TMapProcName(A).VA > TMapProcName(B).VA then Result := 1
  else Result := 0;
end;

function CompareSegments(const A, B): Integer;
begin
  if TMapSegment(A).EndVA < TMapSegment(B).EndVA then Result := -1
  else if TMapSegment(A).EndVA > TMapSegment(B).EndVA then Result := 1
  else Result := 0;
end;

procedure TMapFileParser.SortArrays;
begin
  FLineNumbers.Sort(CompareLineNumbers);
  FProcNames.Sort(CompareProcNames);
  FSegments.Sort(CompareSegments);
end;

function TMapFileParser.GetLineNumberByIndex(Index: Integer): TMapLineNumber;
begin
  Result := FLineNumbers[Index];
end;

function TMapFileParser.GetLineNumbersCnt: Integer;
begin
  Result := FLineNumbers.Count;
end;

function TMapFileParser.GetSegmentByIndex(Index: Integer): TMapSegment;
begin
  Result := FSegments[Index];
end;

function TMapFileParser.GetSegmentsCnt: Integer;
begin
  Result := FSegments.Count;
end;

function TMapFileParser.IndexOfSegment(Addr: UInt64): Integer;
var
  L: Integer; 
  R: Integer;
begin
  R := FSegments.Count - 1;
  Result := FLastSegmentIndex;
  if (Result >= 0) and (Result <= R) then
    if (FSegments[Result].StartVA <= Addr) and (Addr < FSegments[Result].EndVA) then
      Exit;

  L := 0;
  while L <= R do
  begin
    Result := L + (R - L) div 2;
    if Addr >= FSegments[Result].EndVA then
      L := Result + 1
    else
    begin
      R := Result - 1;
      if (FSegments[Result].StartVA <= Addr) and (Addr < FSegments[Result].EndVA) then
      begin
        FLastSegmentIndex := Result;
        Exit;
      end;
    end;
  end;
  Result := -1;
end;

function TMapFileParser.ModuleStartFromAddr(Addr: UInt64): UInt64;
var
  I: Integer;
begin
  I := IndexOfSegment(Addr);
  if I <> -1 then
    Result := FSegments[I].StartVA
  else
    Result := UInt64(-1);
end;

function TMapFileParser.ModuleNameFromAddr(Addr: UInt64): string;
var
  I: Integer;
begin
  I := IndexOfSegment(Addr);
  if I <> -1 then
    Result := FSegments[I].UnitName
  else
    Result := '';
end;

function TMapFileParser.ProcNameFromAddr(Addr: UInt64): string;
var
  Dummy: Integer;
begin
  Result := ProcNameFromAddr(Addr, Dummy);
end;

function TMapFileParser.ProcNameFromAddr(Addr: UInt64; out Offset: Integer): string;
var
  L       : Integer;
  M       : Integer;
  ModStart: UInt64;
  R       : Integer;
begin
  Result := '';
  Offset := 0;
  ModStart := ModuleStartFromAddr(Addr);

  // Binary search: find largest VA <= Addr
  L := 0;
  R := FProcNames.Count - 1;
  M := -1;
  while L <= R do
  begin
    var Mid := L + (R - L) div 2;
    if FProcNames[Mid].VA <= Addr then
    begin
      M := Mid;
      L := Mid + 1;
    end
    else
      R := Mid - 1;
  end;

  if (M >= 0) and (FProcNames[M].VA >= ModStart) then
  begin
    Result := FProcNames[M].Name;
    Offset := Integer(Addr - FProcNames[M].VA);
  end;
end;

/// <summary>
///   The index of the line entry whose code <paramref name="Addr"/>
///   belongs to -- the last one at or in front of the address, in the
///   order of the addresses (<c>LineNumberByIndex</c>); -1 when the
///   address is in front of the first entry. The code of an entry reaches
///   to the address of the next one.
/// </summary>
function TMapFileParser.LineIndexFromAddr(Addr: UInt64): Integer;
var
  L: Integer;
  R: Integer;
begin
  // Binary search: find largest VA <= Addr
  Result := -1;
  L := 0;
  R := FLineNumbers.Count - 1;
  while L <= R do
  begin
    var Mid := L + (R - L) div 2;
    if FLineNumbers[Mid].VA <= Addr then
    begin
      Result := Mid;
      L := Mid + 1;
    end
    else
      R := Mid - 1;
  end;
end;

function TMapFileParser.LineNumberFromAddr(Addr: UInt64): Integer;
var
  Dummy: Integer;
begin
  Result := LineNumberFromAddr(Addr, Dummy);
end;

function TMapFileParser.LineNumberFromAddr(Addr: UInt64; out Offset: Integer): Integer;
var
  M       : Integer;
  ModStart: UInt64;
begin
  Result := 0;
  Offset := 0;
  ModStart := ModuleStartFromAddr(Addr);
  M := LineIndexFromAddr(Addr);

  if (M >= 0) and (FLineNumbers[M].VA >= ModStart) then
  begin
    Result := FLineNumbers[M].LineNumber;
    Offset := Integer(Addr - FLineNumbers[M].VA);
  end;
end;

/// <summary>
///   Builds the index over the qualified names of the public symbols:
///   the first entry of each name and, entry by entry, the next one of the
///   same name. A .map lists a name more than once -- typed constants of
///   one name local to different routines, a routine and a constant of the
///   same name, the compiler's nameless symbols.
/// </summary>
procedure TMapFileParser.BuildQualifiedNameIndex;
var
  I   : Integer;
  Key : String;
  Last: IKeyValue<String, Integer>;
  Prev: Integer;
begin
  FQualifiedNameIndex := Collections.NewPlainKeyValue<String, Integer>;
  Last := Collections.NewPlainKeyValue<String, Integer>;
  SetLength(FQualifiedNameNext, FProcNames.Count);
  for I := 0 to FProcNames.Count - 1 do
  begin
    FQualifiedNameNext[I] := -1;
    Key := IdentifierKey(FProcNames[I].Name);
    if Last.TryGetValue(Key, Prev) then
      FQualifiedNameNext[Prev] := I
    else
      FQualifiedNameIndex.Add(Key, I);
    Last[Key] := I;
  end;
end;

/// <summary>
///   The address of the public symbol AUnitName.AProcName (compared
///   without case), 0 when the .map has none. Of several entries with the
///   same qualified name the first in address order answers; see
///   VAsFromUnitAndProcName for all of them.
/// </summary>
function TMapFileParser.VAFromUnitAndProcName(const AUnitName, AProcName: string): UInt64;
var
  Idx: Integer;
begin
  Result := 0;
  if FQualifiedNameIndex = nil then
    BuildQualifiedNameIndex;
  if FQualifiedNameIndex.TryGetValue(IdentifierKey(AUnitName + '.' + AProcName), Idx) then
    Result := FProcNames[Idx].VA;
end;

/// <summary>
///   The addresses of all public symbols named AUnitName.AProcName
///   (compared without case), in address order; empty when the .map has
///   none.
/// </summary>
function TMapFileParser.VAsFromUnitAndProcName(const AUnitName, AProcName: string): TArray<UInt64>;
var
  Idx: Integer;
begin
  Result := nil;
  if FQualifiedNameIndex = nil then
    BuildQualifiedNameIndex;
  if not FQualifiedNameIndex.TryGetValue(IdentifierKey(AUnitName + '.' + AProcName), Idx) then Exit;
  while Idx >= 0 do
  begin
    Result := Result + [FProcNames[Idx].VA];
    Idx := FQualifiedNameNext[Idx];
  end;
end;

procedure TMapFileParser.BuildSimpleNameIndex;
// Populates FSimpleNameIndex by walking FProcNames once. The key is
// the lowercased portion of a qualified name after its last dot; the
// value is the FProcNames index of the chosen entry.
//
// Tie-break order when several qualified names share the same suffix:
//
//   1. Prefer DATA over CODE. Delphi's .map emits both global vars and
//      unit-init procs whose qualified names can collide on their
//      trailing identifier -- e.g. on TFW the global "Business.Root.
//      AppCaps" (segment 4 = .bss) shares the suffix "AppCaps" with
//      the unit-init proc "Base.AppCaps.Base.AppCaps" (segment 2 =
//      .itext). A naive "first wins" picks the proc, so a downstream
//      evaluate("AppCaps") reads from the wrong section. When the
//      user types a simple name with no qualification, they almost
//      always mean the variable: an `evaluate Foo.Field` simply can't
//      mean a procedure. Preferring the DATA hit fixes both the bare
//      "Foo" lookup and any dotted walk that starts from "Foo".
//   2. Within the same kind (both DATA or both CODE), the first one
//      encountered wins. This mirrors the prior "first match wins"
//      semantics for callers that depended on map ordering.
var
  I        : Integer;
  Name     : String;
  DotPos   : Integer;
  Suffix   : String;
  ExistIdx : Integer;
begin
  FSimpleNameIndex := Collections.NewPlainKeyValue<String, Integer>;
  for I := 0 to FProcNames.Count - 1 do
  begin
    Name := FProcNames[I].Name;
    // Mirror the original loop's guard: Length(Name) > Length('.' + suffix),
    // i.e. the qualified name must contain a dot AND something after it.
    DotPos := Name.LastDelimiter('.');
    if DotPos < 0 then Continue;
    if DotPos = Length(Name) - 1 then Continue;  // dot is last char (Pascal: 0-based pos from LastDelimiter)
    Suffix := IdentifierKey(Copy(Name, DotPos + 2, MaxInt));
    if Suffix = '' then Continue;
    if not FSimpleNameIndex.TryGetValue(Suffix, ExistIdx) then
      FSimpleNameIndex.Add(Suffix, I)
    else if FProcNames[ExistIdx].IsCode and (not FProcNames[I].IsCode) then
      FSimpleNameIndex[Suffix] := I;
  end;
end;

/// The name of a source file without path and without the extension
/// .pas or .dpr; any other extension stays, and so do the dots of a dotted
/// unit name.
function SourceStem(const AFileName: String): String;
var
  Ext: String;
begin
  Result := ExtractFileName(AFileName);
  Ext := ExtractFileExt(Result);
  if SameText(Ext, '.pas') or SameText(Ext, '.dpr') then
    SetLength(Result, Length(Result) - Length(Ext));
end;

/// <summary>
///   The routines line <paramref name="ALineNumber"/> of source file
///   <paramref name="ASourceFile"/> has code in, in the order of their
///   addresses, each with the lowest address of the line in it. The file
///   is matched against the source file of the line entries, not their
///   unit: a method of a generic type has code in each unit that
///   instantiates the type, in a section with the source file of the type,
///   and a unit has sections with the source files of the generic types it
///   instantiates. The file may be given with a path and without its
///   extension. A line has code at several places of one routine when it
///   heads a loop; the first place is where it begins.
/// </summary>
function TMapFileParser.RoutinesOfSourceLine(const ASourceFile: String; ALineNumber: Integer): TArray<TMapLineRoutine>;
var
  Count    : Integer;
  LastStart: UInt64;
  LineInfo : TMapLineNumber;
  Offset   : Integer;
  Search   : String;
  Start    : UInt64;
begin
  Result := nil;
  Count := 0;
  LastStart := 0;
  Search := SourceStem(ASourceFile);
  // The entries are in the order of their addresses and a routine is one
  // range of them, so the entries of the line in one routine follow each
  // other, and the first of them is the lowest.
  for var I: Integer := 0 to FLineNumbers.Count - 1 do
  begin
    LineInfo := FLineNumbers[I];
    if (LineInfo.LineNumber <> ALineNumber) or not SameText(SourceStem(LineInfo.SourceName), Search) then
      Continue;
    var Name: String := ProcNameFromAddr(LineInfo.VA, Offset);
    Start := LineInfo.VA - UInt64(Offset);
    if (Count > 0) and (Start = LastStart) then
      Continue;
    LastStart := Start;
    if Count = Length(Result) then
      SetLength(Result, Count * 2 + 1);
    Result[Count].Name := Name;
    Result[Count].VA := LineInfo.VA;
    Inc(Count);
  end;
  SetLength(Result, Count);
end;

function TMapFileParser.VAFromSimpleName(const AProcName: string): UInt64;
var
  Idx: Integer;
begin
  Result := 0;
  if AProcName = '' then Exit;
  if FSimpleNameIndex = nil then
    BuildSimpleNameIndex;
  if FSimpleNameIndex.TryGetValue(IdentifierKey(AProcName), Idx) then
    Result := FProcNames[Idx].VA;
end;

end.
