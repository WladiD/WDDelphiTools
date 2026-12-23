// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.Fields;

// The fields of a class, a record or an old-style object
// (TRsmClassInfo.Members). They are read from the definition of the type
// (DPT.Rsm.Format.md, type definitions of a unit, "Members"): every
// field the type declares is a member of its definition, with its name,
// its offset and its type.
//
// What the fields must be is read from the source of the fixture units
// DebugTarget.Fields, DebugTarget.Fields.Other, DebugTarget.Fields.Next
// and DebugTarget.Fields.Last: every "Name: Type;" of a class or record
// there is compared with the symbol file. The live tests read the fields
// at the breakpoint lines of those units, which carry a
// "// FD-BP: <name>" marker comment; the values follow from the seeds
// DebugTarget.dpr passes to the probes.

interface

uses

  System.Classes,
  System.Generics.Collections,
  System.Generics.Defaults,
  System.RegularExpressions,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Debugger,
  DPT.Debugger.Types,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.TypeDefs,
  DPT.Rsm.UnitTypes;

type

  /// <summary>
  ///   A field as a fixture source declares it.
  /// </summary>
  TDeclaredField = record
    Name    : String;
    TypeName: String;
  end;

  /// <summary>
  ///   A class, record or object as a fixture source declares it. A type
  ///   declared inside a class has the name "Outer.Inner".
  /// </summary>
  TDeclaredStruct = class
  public
    Name     : String;
    UnitName : String;
    IsRecord : Boolean;
    IsGeneric: Boolean;
    Fields   : TList<TDeclaredField>;
    constructor Create;
    destructor Destroy; override;
  end;

  [TestFixture]
  TRsmFieldTests = class
  private
    FDeclared  : TObjectList<TDeclaredStruct>;
    FMismatches: TStringList;
    FReader32  : TRsmReader;
    FReader64  : TRsmReader;
    FUse64Bit  : Boolean;
    function  Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
    function  ExePath(AUse64Bit: Boolean): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectDeclined(ADebugger: TDebugger; const AName: String);
    procedure ExpectFields(AReader: TRsmReader; const AStruct, AUnitName: String; const ANames, ATypes: array of String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  MarkerLine(const AFile, AMarker: String): Integer;
    procedure ParseFixture(const AFile, AUnitName: String);
    function  Reader(AUse64Bit: Boolean): TRsmReader;
    function  SameTypeName(const ADeclared, AFound: String): Boolean;
    function  StartSession(AUse64Bit, AUseTd32: Boolean; const AFiles, AMarkers: array of String): TDebugger;
    procedure WaitForMarker(ADebugger: TDebugger; const AFile, AMarker: String);
    procedure DoTestFieldsMatchTheSource(AUse64Bit: Boolean);
    procedure DoTestFieldsMatchTheDefinitions(AUse64Bit: Boolean);
    procedure DoTestGenericInstances(AUse64Bit: Boolean);
    procedure DoTestClassesWithoutFields(AUse64Bit: Boolean);
    procedure DoTestFieldsOfSelfLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestFieldsOfLocalsLive(AUse64Bit, AUseTd32: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestFieldsMatchTheSource32;
    [Test]
    procedure TestFieldsMatchTheDefinitions32;
    [Test]
    procedure TestGenericInstances32;
    [Test]
    procedure TestClassesWithoutFields32;
    [Test]
    procedure TestFieldsOfSelfLive32;
    [Test]
    procedure TestFieldsOfSelfLiveRsmOnly32;
    [Test]
    procedure TestFieldsOfLocalsLive32;
    [Test]
    procedure TestFieldsOfLocalsLiveRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestFieldsMatchTheSource64;
    [Test]
    procedure TestFieldsMatchTheDefinitions64;
    [Test]
    procedure TestGenericInstances64;
    [Test]
    procedure TestClassesWithoutFields64;
    [Test]
    procedure TestFieldsOfSelfLive64;
    [Test]
    procedure TestFieldsOfSelfLiveRsmOnly64;
    [Test]
    procedure TestFieldsOfLocalsLive64;
    [Test]
    procedure TestFieldsOfLocalsLiveRsmOnly64;
{$ENDIF}
  end;

/// <summary>
///   Compares the members of every struct with the named fields of the
///   definition that leads to it: as many, and pair by pair -- both in
///   the order of offset and name -- the same name, offset and type.
///   An instance of a generic type has a definition in every unit that
///   uses it; the first one is taken. <paramref name="AMismatches"/> gets
///   at most <paramref name="AMaxMismatches"/> lines.
///   <paramref name="AStructs"/> and <paramref name="AFields"/> count
///   what was compared, <paramref name="AReached"/> says for every struct
///   whether a definition leads to it.
/// </summary>
procedure RsmCompareFieldsWithDefinitions(AReader: TRsmReader; AMismatches: TStrings; AMaxMismatches: Integer;
  out AStructs, AFields: Integer; out AReached: TArray<Boolean>);

/// <summary>
///   The type index of a type number as the records carry it: the bytes
///   of its varint, the first in the low byte.
/// </summary>
function RsmTypeIndexOfNumber(ANumber: UInt32): UInt32;


implementation

const
  FirstFile      = 'DebugTarget.Fields.pas';
  FirstUnit      = 'DebugTarget.Fields';
  OtherFile      = 'DebugTarget.Fields.Other.pas';
  OtherUnit      = 'DebugTarget.Fields.Other';
  NextFile       = 'DebugTarget.Fields.Next.pas';
  NextUnit       = 'DebugTarget.Fields.Next';
  LastFile       = 'DebugTarget.Fields.Last.pas';
  LastUnit       = 'DebugTarget.Fields.Last';
  // The arguments DebugTarget.dpr passes to FieldsProbe, FieldsNextProbe
  // and FieldsLastProbe.
  FirstSeed      = 450;
  NextSeed       = 700;
  LastSeed       = 730;
  PauseTimeoutMs = 10000;

function RsmTypeIndexOfNumber(ANumber: UInt32): UInt32;
begin
  if ANumber < $80 then
    Result := ANumber shl 1
  else if ANumber < $4000 then
    Result := (ANumber shl 2) or 1
  else if ANumber < $200000 then
    Result := (ANumber shl 3) or 3
  else
    Result := (ANumber shl 4) or 7;
end;

procedure RsmCompareFieldsWithDefinitions(AReader: TRsmReader; AMismatches: TStrings; AMaxMismatches: Integer;
  out AStructs, AFields: Integer; out AReached: TArray<Boolean>);
type
  TField = record
    Name   : String;
    Offset : UInt64;
    TypeIdx: UInt32;
    Unit_  : Integer;
  end;
var
  Actual   : TList<TField>;
  Def      : TRsmTypeDef;
  Expected : TList<TField>;
  Field    : TField;
  Info     : TRsmClassInfo;
  Members  : TArray<TRsmTypeDefMember>;
  Number   : UInt32;
  Order    : IComparer<TField>;
  StructIdx: Integer;
  Tag      : Byte;
  Where    : String;

  procedure Note(const AText: String);
  begin
    if AMismatches.Count < AMaxMismatches then
      AMismatches.Add(AText);
  end;

begin
  AStructs := 0;
  AFields := 0;
  Order := TComparer<TField>.Construct(
    function(const ALeft, ARight: TField): Integer
    begin
      if ALeft.Offset < ARight.Offset then
        Result := -1
      else if ALeft.Offset > ARight.Offset then
        Result := 1
      else
        Result := CompareStr(ALeft.Name, ARight.Name);
    end);
  Actual := TList<TField>.Create(Order);
  Expected := TList<TField>.Create(Order);
  AReached := nil;
  SetLength(AReached, AReader.Classes.Count);
  try
    for var U: Integer := 0 to AReader.Scanner.SourceFiles.Count - 1 do
      for var D: Integer := 0 to AReader.Scanner.UnitTypes.TypeDefCount(U) - 1 do
      begin
        Number := AReader.Scanner.UnitTypes.TypeDefFirstNumber(U) + UInt32(D);
        Tag := AReader.Scanner.TypeDefTagOf(U, Number);
        if (Tag <> TRsmTypeDefTag.CLASS_TYPE) and (Tag <> TRsmTypeDefTag.RECORD_TYPE) and
           (Tag <> TRsmTypeDefTag.OBJECT_TYPE) then Continue;
        StructIdx := AReader.DescribeUnitType(U, RsmTypeIndexOfNumber(Number)).StructIdx;
        if (StructIdx < 0) or AReached[StructIdx] then Continue;
        if not AReader.Scanner.ReadTypeDefMembers(U, Number, Def, Members) then Continue;
        AReached[StructIdx] := True;
        Inc(AStructs);
        Info := AReader.Classes[StructIdx];
        Where := Format('%s of "%s" (type %d of %s)', [Info.Name, Info.UnitName, Number,
          AReader.Scanner.SourceFiles[U].UnitName]);
        Expected.Clear;
        for var M: Integer := 0 to High(Members) do
        begin
          if (Members[M].Tag <> TRsmTypeDefMemberTag.FIELD) or (Members[M].NameLen = 0) then Continue;
          Field.Name := AReader.Scanner.TypeDefMemberName(Members[M]);
          Field.Offset := Members[M].Value;
          Field.TypeIdx := RsmTypeIndexOfNumber(Members[M].TypeNo);
          Field.Unit_ := U;
          Expected.Add(Field);
        end;
        Actual.Clear;
        if Info.Members <> nil then
          for var M: Integer := 0 to Info.Members.Count - 1 do
          begin
            Field.Name := Info.Members[M].Name;
            Field.Offset := Info.Members[M].Offset;
            Field.TypeIdx := Info.Members[M].UnitTypeIdx;
            Field.Unit_ := Info.Members[M].SourceFileIdx;
            Actual.Add(Field);
          end;
        Inc(AFields, Expected.Count);
        if Actual.Count <> Expected.Count then
        begin
          Note(Format('%s: %d members listed, the definition has %d fields', [Where, Actual.Count, Expected.Count]));
          Continue;
        end;
        Expected.Sort;
        Actual.Sort;
        for var M: Integer := 0 to Expected.Count - 1 do
          if (Actual[M].Name <> Expected[M].Name) or (Actual[M].Offset <> Expected[M].Offset) then
            Note(Format('%s: member %s at %d, the definition has %s at %d', [Where, Actual[M].Name, Actual[M].Offset,
              Expected[M].Name, Expected[M].Offset]))
          else if (Actual[M].TypeIdx <> Expected[M].TypeIdx) or (Actual[M].Unit_ <> Expected[M].Unit_) then
            Note(Format('%s.%s: type index $%x of unit %d, the definition has $%x of unit %d', [Where, Actual[M].Name,
              Actual[M].TypeIdx, Actual[M].Unit_, Expected[M].TypeIdx, Expected[M].Unit_]));
      end;
  finally
    Expected.Free;
    Actual.Free;
  end;
end;

{ TDeclaredStruct }

constructor TDeclaredStruct.Create;
begin
  inherited Create;
  Fields := TList<TDeclaredField>.Create;
end;

destructor TDeclaredStruct.Destroy;
begin
  Fields.Free;
  inherited Destroy;
end;

{ TRsmFieldTests }

procedure TRsmFieldTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
  FDeclared := TObjectList<TDeclaredStruct>.Create(True);
  ParseFixture(OtherFile, OtherUnit);
  ParseFixture(FirstFile, FirstUnit);
  ParseFixture(NextFile, NextUnit);
  ParseFixture(LastFile, LastUnit);
end;

procedure TRsmFieldTests.TearDownFixture;
begin
  FreeAndNil(FReader32);
  FreeAndNil(FReader64);
  FreeAndNil(FDeclared);
  FreeAndNil(FMismatches);
end;

function TRsmFieldTests.ExePath(AUse64Bit: Boolean): String;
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
///   The reader of the fixture program, loaded once per platform.
/// </summary>
function TRsmFieldTests.Reader(AUse64Bit: Boolean): TRsmReader;
begin
  if AUse64Bit then
  begin
    if FReader64 = nil then
    begin
      FReader64 := TRsmReader.Create;
      FReader64.LoadFromFile(ExePath(True));
    end;
    Result := FReader64;
  end
  else
  begin
    if FReader32 = nil then
    begin
      FReader32 := TRsmReader.Create;
      FReader32.LoadFromFile(ExePath(False));
    end;
    Result := FReader32;
  end;
  Assert.IsTrue(Result.Classes.Count > 0, 'no structs in ' + ExePath(AUse64Bit));
end;

/// <summary>
///   Reads the classes, records and objects the fixture unit
///   <paramref name="AFile"/> declares in its interface part, with their
///   fields. The units are written for this: a type starts with
///   "  Name = class(Parent)" or "  Name = record" and ends with
///   "  end;", a type declared inside a class does the same four columns
///   further in, and a field stands on a line of its own -- also in the
///   variant part of a record, as "N: (Name: Type);". A class variable
///   is no field of the object.
/// </summary>
procedure TRsmFieldTests.ParseFixture(const AFile, AUnitName: String);
var
  Cur   : TDeclaredStruct;
  Field : TDeclaredField;
  Inner : TDeclaredStruct;
  Line  : String;
  Lines : TStringList;
  M     : TMatch;
  Source: String;
  Target: TDeclaredStruct;
begin
  Source := ExpandFileName(ExtractFilePath(ExePath(False)) + '..\' + AFile);
  Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Source);
    Cur := nil;
    Inner := nil;
    for var I: Integer := 0 to Lines.Count - 1 do
    begin
      Line := Lines[I];
      if Line.Trim = 'implementation' then Break;
      if Cur = nil then
      begin
        M := TRegEx.Match(Line, '^  (\w+)(<[\w, ]+>)? = (class|record|object)(\([\w<>, .]+\))?\s*$');
        if not M.Success then Continue;
        Cur := TDeclaredStruct.Create;
        FDeclared.Add(Cur);
        Cur.Name := M.Groups[1].Value;
        Cur.UnitName := AUnitName;
        Cur.IsGeneric := M.Groups[2].Success and (M.Groups[2].Value <> '');
        // An old-style object is listed like a record, by its name.
        Cur.IsRecord := M.Groups[3].Value <> 'class';
        Continue;
      end;
      if Line = '  end;' then
      begin
        Cur := nil;
        Inner := nil;
        Continue;
      end;
      if Inner = nil then
      begin
        M := TRegEx.Match(Line, '^    (\w+) = (class|record)\s*$');
        if M.Success then
        begin
          Inner := TDeclaredStruct.Create;
          FDeclared.Add(Inner);
          Inner.Name := Cur.Name + '.' + M.Groups[1].Value;
          Inner.UnitName := AUnitName;
          Inner.IsRecord := M.Groups[2].Value <> 'class';
          Continue;
        end;
      end
      else if Line = '    end;' then
      begin
        Inner := nil;
        Continue;
      end;
      Target := Cur;
      if Inner <> nil then
        Target := Inner;
      if TRegEx.IsMatch(Line, '^\s+(class )?(function|procedure|constructor|destructor|property|var) ') then Continue;
      M := TRegEx.Match(Line, '^\s+\d+: \((\w+): (.+)\);\s*$');
      if not M.Success then
        M := TRegEx.Match(Line, '^\s+(\w+)\s*: (.+);\s*$');
      if M.Success then
      begin
        Field.Name := M.Groups[1].Value;
        Field.TypeName := M.Groups[2].Value;
        Target.Fields.Add(Field);
      end;
    end;
  finally
    Lines.Free;
  end;
end;

/// <summary>
///   A type name of the source against the name the reader gives for the
///   type: "string" is UnicodeString, and a type declared inside a class
///   is named with that class in front.
/// </summary>
function TRsmFieldTests.SameTypeName(const ADeclared, AFound: String): Boolean;

  function Normal(const AName: String): String;
  begin
    Result := LowerCase(AName);
    if Result = 'unicodestring' then
      Result := 'string';
  end;

begin
  Result := (Normal(ADeclared) = Normal(AFound)) or Normal(AFound).EndsWith('.' + Normal(ADeclared));
end;

/// <summary>
///   The line of the fixture unit AFile that ends in the marker comment of
///   AMarker.
/// </summary>
function TRsmFieldTests.MarkerLine(const AFile, AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// FD-BP: ' + AMarker;
  Source := ExpandFileName(ExtractFilePath(ExePath(FUse64Bit)) + '..\' + AFile);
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
///   line of each marker -- AMarkers[I] in the unit AFiles[I] -- and
///   resumes it from the entry point. The caller owns the debugger.
///   AUseTd32 False makes the session ignore the TD32 information of the
///   fixture, as for an executable built without it. A session takes at
///   most four markers: one debug register each.
/// </summary>
function TRsmFieldTests.StartSession(AUse64Bit, AUseTd32: Boolean;
  const AFiles, AMarkers: array of String): TDebugger;
var
  Path: String;
begin
  FUse64Bit := AUse64Bit;
  FMismatches.Clear;
  Path := ExePath(AUse64Bit);
  Result := TDebugger.Create;
  try
    Result.LoadMapFile(ChangeFileExt(Path, '.map'));
    Result.LoadDebugInfoFromExe(Path);
    Assert.IsNotNull(Result.Td32Reader, 'The fixture is expected to carry TD32 information');
    Result.UseTd32 := AUseTd32;
    for var I: Integer := 0 to High(AMarkers) do
      Assert.IsTrue(Result.SetBreakpoint(AFiles[I], MarkerLine(AFiles[I], AMarkers[I])),
        'Could not set the breakpoint for marker ' + AMarkers[I]);
    TDebuggerThread.Create(Result, Path);
    Result.WaitForReady(5000);
    Result.ResumeExecution;
  except
    Result.Free;
    raise;
  end;
end;

/// <summary>
///   Waits for the pause and checks that it is on the marker's line.
/// </summary>
procedure TRsmFieldTests.WaitForMarker(ADebugger: TDebugger; const AFile, AMarker: String);
var
  Stack: TArray<TStackFrame>;
begin
  Assert.IsNotNull(ADebugger.WaitForBreakpoint(PauseTimeoutMs), 'Target did not pause (' + AMarker + ')');
  Stack := ADebugger.GetStackTrace(ADebugger.LastThreadHit);
  Assert.IsTrue(Length(Stack) > 0, 'No stack trace at the pause (' + AMarker + ')');
  Assert.AreEqual(MarkerLine(AFile, AMarker), Stack[0].LineNumber, 'Paused on another line than marker ' + AMarker);
end;

/// <summary>
///   The value evaluate shows for <paramref name="AName"/>; an empty
///   <paramref name="AHint"/> says that it was read.
/// </summary>
function TRsmFieldTests.Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
var
  EvalType : String;
  EvalValue: String;
begin
  Result := '';
  AHint := '';
  EvalType := '';
  try
    if ADebugger.EvaluateVariable(AName, EvalType, EvalValue, AHint) then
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

procedure TRsmFieldTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint <> '' then
    Actual := '<failed: ' + Hint.Substring(0, 60) + '>';
  if (Actual <> AExpected) and not Actual.StartsWith(AExpected + ' ') then
    FMismatches.Add(Format('%s: expected "%s", got "%s"', [AName, AExpected, Actual]));
end;

procedure TRsmFieldTests.ExpectDeclined(ADebugger: TDebugger; const AName: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s: expected to be declined, got "%s"', [AName, Actual]));
end;

procedure TRsmFieldTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   The struct <paramref name="AStruct"/> lists exactly the fields
///   <paramref name="ANames"/>, at rising offsets in that order, each
///   with the type <paramref name="ATypes"/> names.
/// </summary>
procedure TRsmFieldTests.ExpectFields(AReader: TRsmReader; const AStruct, AUnitName: String;
  const ANames, ATypes: array of String);
var
  Cls    : Integer;
  Found  : String;
  Info   : TRsmClassInfo;
  LastOff: Int64;
  Listed : String;
  Member : TRsmClassMember;
begin
  Cls := AReader.FindClassByName(AStruct, AUnitName);
  if Cls < 0 then
  begin
    FMismatches.Add(Format('%s of "%s": no such struct', [AStruct, AUnitName]));
    Exit;
  end;
  Info := AReader.Classes[Cls];
  Listed := '';
  if Info.Members <> nil then
    for var M: Integer := 0 to Info.Members.Count - 1 do
      Listed := Listed + Info.Members[M].Name + ' ';
  if ((Info.Members = nil) and (Length(ANames) > 0)) or
     ((Info.Members <> nil) and (Info.Members.Count <> Length(ANames))) then
  begin
    FMismatches.Add(Format('%s: %d fields expected, listed: %s', [AStruct, Length(ANames), Listed.Trim]));
    Exit;
  end;
  LastOff := -1;
  for var M: Integer := 0 to High(ANames) do
  begin
    Member := Info.Members[M];
    if Member.Name <> ANames[M] then
    begin
      FMismatches.Add(Format('%s: field %d is %s, expected %s (listed: %s)', [AStruct, M, Member.Name, ANames[M],
        Listed.Trim]));
      Continue;
    end;
    if Int64(Member.Offset) <= LastOff then
      FMismatches.Add(Format('%s.%s: offset %d is not behind the field in front of it (%d)', [AStruct, Member.Name,
        Member.Offset, LastOff]));
    LastOff := Member.Offset;
    Found := '';
    if Member.UnitTypeIdx = 0 then
      FMismatches.Add(Format('%s.%s: no type', [AStruct, Member.Name]))
    else
    begin
      AReader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx, Found);
      if not SameTypeName(ATypes[M], Found) then
        FMismatches.Add(Format('%s.%s: type "%s", expected "%s"', [AStruct, Member.Name, Found, ATypes[M]]));
    end;
  end;
end;

/// <summary>
///   Every class, record and object of the four fixture units that is no
///   generic type lists the fields its source declares, no other and none
///   twice, each with a type; where the source names the type with one
///   word, the type has that name. The fields of a class stand at rising
///   offsets in the order of the source, those of the variant part of a
///   record share one. Among them: two fields behind an array of 70,000
///   bytes (TFdBig), the fields of a class without runtime type
///   information for them (TFdNoRtti), a class declared inside a class,
///   and no field at all for the classes that declare none -- EFdLast is
///   the first class of a unit that stands behind the type information of
///   an instance of a generic class.
/// </summary>
procedure TRsmFieldTests.DoTestFieldsMatchTheSource(AUse64Bit: Boolean);
var
  Checked: Integer;
  Cls    : Integer;
  Decl   : TDeclaredStruct;
  Found  : String;
  Info   : TRsmClassInfo;
  LastOff: Int64;
  Listed : TStringList;
  Member : TRsmClassMember;
  R      : TRsmReader;
begin
  R := Reader(AUse64Bit);
  FMismatches.Clear;
  Checked := 0;
  Listed := TStringList.Create;
  try
    for Decl in FDeclared do
    begin
      if Decl.IsGeneric then Continue;
      if Decl.IsRecord then
        Cls := R.FindClassByName(Decl.Name)
      else
        Cls := R.FindClassByName(Decl.Name, Decl.UnitName);
      if Cls < 0 then
      begin
        FMismatches.Add(Format('%s of %s: no struct', [Decl.Name, Decl.UnitName]));
        Continue;
      end;
      Inc(Checked);
      Info := R.Classes[Cls];
      Listed.Clear;
      if Info.Members <> nil then
        for var M: Integer := 0 to Info.Members.Count - 1 do
          Listed.Add(Info.Members[M].Name);
      if Listed.Count <> Decl.Fields.Count then
      begin
        FMismatches.Add(Format('%s: the source declares %d fields, listed are %d: %s', [Decl.Name, Decl.Fields.Count,
          Listed.Count, Listed.CommaText]));
        Continue;
      end;
      LastOff := -1;
      for var F: Integer := 0 to Decl.Fields.Count - 1 do
      begin
        if not R.FindClassMember(Cls, Decl.Fields[F].Name, Member) then
        begin
          FMismatches.Add(Format('%s.%s: not listed (%s)', [Decl.Name, Decl.Fields[F].Name, Listed.CommaText]));
          Continue;
        end;
        // The variant part of a record: its fields share an offset.
        if (Int64(Member.Offset) < LastOff) or ((Int64(Member.Offset) = LastOff) and not Decl.IsRecord) then
          FMismatches.Add(Format('%s.%s: offset %d is not behind the field in front of it (%d)', [Decl.Name,
            Member.Name, Member.Offset, LastOff]));
        LastOff := Member.Offset;
        if Member.UnitTypeIdx = 0 then
        begin
          FMismatches.Add(Format('%s.%s: no type', [Decl.Name, Member.Name]));
          Continue;
        end;
        if TRegEx.IsMatch(Decl.Fields[F].TypeName, '^\w+$') then
        begin
          Found := '';
          R.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx, Found);
          if not SameTypeName(Decl.Fields[F].TypeName, Found) then
            FMismatches.Add(Format('%s.%s: type "%s", the source says %s', [Decl.Name, Member.Name, Found,
              Decl.Fields[F].TypeName]));
        end;
      end;
    end;
  finally
    Listed.Free;
  end;
  Assert.IsTrue(Checked >= 17, Format('only %d types of the fixture sources were compared', [Checked]));
  ExpectNoMismatch('the fields of the fixture units');
end;

/// <summary>
///   For the whole fixture program: every struct a definition leads to
///   lists the named fields of that definition and nothing else, and no
///   struct has members without a definition leading to it.
/// </summary>
procedure TRsmFieldTests.DoTestFieldsMatchTheDefinitions(AUse64Bit: Boolean);
var
  Fields : Integer;
  R      : TRsmReader;
  Reached: TArray<Boolean>;
  Structs: Integer;
begin
  FMismatches.Clear;
  R := Reader(AUse64Bit);
  RsmCompareFieldsWithDefinitions(R, FMismatches, 20, Structs, Fields, Reached);
  Assert.IsTrue(Structs > 1500, Format('only %d structs compared', [Structs]));
  Assert.IsTrue(Fields > 5000, Format('only %d fields compared', [Fields]));
  for var I: Integer := 0 to R.Classes.Count - 1 do
    if not Reached[I] and (R.Classes[I].Members.Count > 0) then
      FMismatches.Add(Format('%s of "%s": %d members and no definition', [R.Classes[I].Name, R.Classes[I].UnitName,
        R.Classes[I].Members.Count]));
  ExpectNoMismatch('the definitions');
end;

/// <summary>
///   An instance of a generic class lists the fields of the generic class
///   once, with the types of that instance: TFdBox&lt;Integer&gt; of the
///   other unit, which three fixture units use, TFdBox&lt;string&gt; and
///   TFdPair&lt;Word, string&gt;, which only DebugTarget.Fields uses.
/// </summary>
procedure TRsmFieldTests.DoTestGenericInstances(AUse64Bit: Boolean);
var
  R: TRsmReader;
begin
  R := Reader(AUse64Bit);
  FMismatches.Clear;
  ExpectFields(R, 'TFdBox<System.Integer>', OtherUnit, ['FFdBoxPad', 'FFdValue', 'FFdBoxTail'],
    ['Integer', 'Integer', 'Integer']);
  ExpectFields(R, 'TFdBox<System.string>', OtherUnit, ['FFdBoxPad', 'FFdValue', 'FFdBoxTail'],
    ['Integer', 'string', 'Integer']);
  ExpectFields(R, 'TFdPair<System.Word,System.string>', FirstUnit, ['FFdKey', 'FFdVal', 'FFdCount'],
    ['Word', 'string', 'Integer']);
  ExpectNoMismatch('the instances of the generic classes');
end;

/// <summary>
///   A class that declares no field lists none, wherever it stands:
///   in front of and behind a class that uses an instance of a generic
///   class, and as the first class of a unit behind the type information
///   of such an instance (EFdLast). TFdNextFirst stands at such a place
///   too and has a field with the name of a field of the instance: it
///   lists its own three.
/// </summary>
procedure TRsmFieldTests.DoTestClassesWithoutFields(AUse64Bit: Boolean);
var
  R: TRsmReader;
begin
  R := Reader(AUse64Bit);
  FMismatches.Clear;
  ExpectFields(R, 'TFdEmptyFirst', FirstUnit, [], []);
  ExpectFields(R, 'EFdPlain', FirstUnit, [], []);
  ExpectFields(R, 'TFdEmptyAfter', FirstUnit, [], []);
  ExpectFields(R, 'EFdLast', LastUnit, [], []);
  ExpectFields(R, 'TFdNextFirst', NextUnit, ['FFdNextA', 'FFdNextB', 'FFdValue'], ['Integer', 'Integer', 'Integer']);
  ExpectNoMismatch('the classes without fields');
end;

/// <summary>
///   The fields of the object a method runs on, read at a breakpoint in
///   that method, with and without "Self." in front: a field whose name
///   another class in front has too, two fields at an offset above
///   65,535, fields of many kinds -- an enumeration, a record of another
///   unit and a field of it, a pointer whose type is not named after the
///   record it points to, a variant record, a string, an instance of a
///   generic class and its field, a field of the parent in another
///   unit -- and the fields of a class without runtime type information
///   for them.
/// </summary>
procedure TRsmFieldTests.DoTestFieldsOfSelfLive(AUse64Bit, AUseTd32: Boolean);
const
  AfterSeed  = FirstSeed + 120;
  BigSeed    = FirstSeed + 130;
  QuietSeed  = FirstSeed + 160;
  ShapesSeed = FirstSeed + 170;
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, [FirstFile, FirstFile, FirstFile, FirstFile],
    ['after', 'big', 'shapes', 'quiet']);
  try
    WaitForMarker(Debugger, FirstFile, 'after');
    Expect(Debugger, 'FFdPadA', IntToStr(AfterSeed + 1));
    Expect(Debugger, 'Self.FFdPadB', IntToStr(AfterSeed + 2));
    Expect(Debugger, 'FFdValue', IntToStr(AfterSeed + 3));
    Expect(Debugger, 'Self.FFdValue', IntToStr(AfterSeed + 3));
    ExpectDeclined(Debugger, 'Self.FFdBoxTail');
    ExpectNoMismatch('after');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'big');
    Expect(Debugger, 'FFdBigHead', IntToStr(BigSeed + 1));
    Expect(Debugger, 'FFdBigTail', IntToStr(BigSeed + 3));
    Expect(Debugger, 'Self.FFdBigTail', IntToStr(BigSeed + 3));
    Expect(Debugger, 'Self.FFdBigLast', IntToStr(BigSeed + 4));
    ExpectNoMismatch('big');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'shapes');
    Expect(Debugger, 'FFdInt', IntToStr(ShapesSeed + 1));
    Expect(Debugger, 'Self.FFdText', 'shapes' + IntToStr(ShapesSeed + 2));
    Expect(Debugger, 'FFdColor', 'fdBlue');
    Expect(Debugger, 'Self.FFdRec.FdOrA', IntToStr(ShapesSeed + 3));
    Expect(Debugger, 'FFdRec.FdOrB', IntToStr(ShapesSeed + 4));
    Expect(Debugger, 'FFdCell.FdCellA', IntToStr(ShapesSeed + 5));
    Expect(Debugger, 'Self.FFdRef.FdCellB', IntToStr(ShapesSeed + 6));
    Expect(Debugger, 'FFdVariant.FdVInt', IntToStr(ShapesSeed + 9));
    Expect(Debugger, 'FFdProt', IntToStr((ShapesSeed + 10) and $FF));
    Expect(Debugger, 'Self.FdPublic', IntToStr(ShapesSeed + 11));
    Expect(Debugger, 'FFdBox.FFdBoxTail', IntToStr(ShapesSeed + 20 + 3));
    Expect(Debugger, 'Self.FFdBox.FFdValue', 'box' + IntToStr(ShapesSeed + 22));
    Expect(Debugger, 'FFdBaseB', IntToStr(ShapesSeed + 50 + 2));
    Expect(Debugger, 'Self.FFdBaseA', IntToStr(ShapesSeed + 50 + 1));
    ExpectNoMismatch('shapes');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'quiet');
    Expect(Debugger, 'FFdQuietA', IntToStr(QuietSeed + 1));
    Expect(Debugger, 'Self.FFdQuietB', 'quiet' + IntToStr(QuietSeed + 2));
    ExpectNoMismatch('quiet');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The fields of local variables: a record with private fields, an
///   old-style object, a class declared inside a class, an instance of a
///   generic class of this unit, the two fields above 65,535. Then, in
///   the two units behind: the field of the first class of a unit that
///   has the name of a field of the instance in front of the unit, and
///   the exception class without fields of its own, which has the field
///   of its parent and none of that instance.
/// </summary>
procedure TRsmFieldTests.DoTestFieldsOfLocalsLive(AUse64Bit, AUseTd32: Boolean);
const
  GuardSeed = FirstSeed + 100;
  OldSeed   = FirstSeed + 110;
  AfterSeed = FirstSeed + 120;
  BigSeed   = FirstSeed + 130;
  OuterSeed = FirstSeed + 140;
  UserSeed  = FirstSeed + 200;
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, [FirstFile, NextFile, LastFile], ['locals', 'next', 'last']);
  try
    WaitForMarker(Debugger, FirstFile, 'locals');
    Expect(Debugger, 'LFdGuard.FFdGuardA', IntToStr(GuardSeed + 1));
    Expect(Debugger, 'LFdGuard.FFdGuardB', IntToStr(GuardSeed + 2));
    Expect(Debugger, 'LFdGuard.FdGuardOpen', IntToStr(GuardSeed + 3));
    Expect(Debugger, 'LFdOld.FdOldA', IntToStr(OldSeed + 1));
    Expect(Debugger, 'LFdOld.FdOldB', IntToStr((OldSeed + 2) and $FF));
    Expect(Debugger, 'LFdAfter.FFdValue', IntToStr(AfterSeed + 3));
    Expect(Debugger, 'LFdBig.FFdBigTail', IntToStr(BigSeed + 3));
    Expect(Debugger, 'LFdBig.FFdBigLast', IntToStr(BigSeed + 4));
    Expect(Debugger, 'LFdOuter.FFdOuterInt', IntToStr(OuterSeed + 3));
    Expect(Debugger, 'LFdOuter.FFdInner.FFdInnerInt', IntToStr(OuterSeed + 2));
    Expect(Debugger, 'LFdPair.FFdKey', IntToStr(FirstSeed + 150));
    Expect(Debugger, 'LFdPair.FFdVal', 'pair' + IntToStr(FirstSeed + 151));
    Expect(Debugger, 'LFdPair.FFdCount', IntToStr(FirstSeed + 152));
    Expect(Debugger, 'LFdUser.FFdUserInt', IntToStr(UserSeed + 1));
    Expect(Debugger, 'LFdUser.FFdUserBox.FFdValue', IntToStr(UserSeed + 12));
    Expect(Debugger, 'LFdUser.FFdUserBox.FFdBoxTail', IntToStr(UserSeed + 10 + 3));
    Expect(Debugger, 'LFdShapes.FFdColor', 'fdBlue');
    Expect(Debugger, 'LFdPlain.FMessage', 'plain');
    ExpectDeclined(Debugger, 'LFdEmpty.FFdValue');
    ExpectDeclined(Debugger, 'LFdPlain.FFdValue');
    ExpectNoMismatch('locals');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, NextFile, 'next');
    Expect(Debugger, 'FFdNextB', IntToStr(NextSeed + 2));
    Expect(Debugger, 'FFdValue', IntToStr(NextSeed + 3));
    Expect(Debugger, 'Self.FFdValue', IntToStr(NextSeed + 3));
    ExpectDeclined(Debugger, 'Self.FFdBoxPad');
    ExpectNoMismatch('next');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, LastFile, 'last');
    Expect(Debugger, 'LFdLast.FMessage', 'last' + IntToStr(LastSeed));
    ExpectDeclined(Debugger, 'LFdLast.FFdValue');
    ExpectDeclined(Debugger, 'LFdLast.FFdBoxPad');
    ExpectNoMismatch('last');
  finally
    Debugger.Free;
  end;
end;

procedure TRsmFieldTests.TestFieldsMatchTheSource32;
begin
  DoTestFieldsMatchTheSource(False);
end;

procedure TRsmFieldTests.TestFieldsMatchTheDefinitions32;
begin
  DoTestFieldsMatchTheDefinitions(False);
end;

procedure TRsmFieldTests.TestGenericInstances32;
begin
  DoTestGenericInstances(False);
end;

procedure TRsmFieldTests.TestClassesWithoutFields32;
begin
  DoTestClassesWithoutFields(False);
end;

procedure TRsmFieldTests.TestFieldsOfSelfLive32;
begin
  DoTestFieldsOfSelfLive(False, True);
end;

procedure TRsmFieldTests.TestFieldsOfSelfLiveRsmOnly32;
begin
  DoTestFieldsOfSelfLive(False, False);
end;

procedure TRsmFieldTests.TestFieldsOfLocalsLive32;
begin
  DoTestFieldsOfLocalsLive(False, True);
end;

procedure TRsmFieldTests.TestFieldsOfLocalsLiveRsmOnly32;
begin
  DoTestFieldsOfLocalsLive(False, False);
end;

{$IFDEF CPUX64}
procedure TRsmFieldTests.TestFieldsMatchTheSource64;
begin
  DoTestFieldsMatchTheSource(True);
end;

procedure TRsmFieldTests.TestFieldsMatchTheDefinitions64;
begin
  DoTestFieldsMatchTheDefinitions(True);
end;

procedure TRsmFieldTests.TestGenericInstances64;
begin
  DoTestGenericInstances(True);
end;

procedure TRsmFieldTests.TestClassesWithoutFields64;
begin
  DoTestClassesWithoutFields(True);
end;

procedure TRsmFieldTests.TestFieldsOfSelfLive64;
begin
  DoTestFieldsOfSelfLive(True, True);
end;

procedure TRsmFieldTests.TestFieldsOfSelfLiveRsmOnly64;
begin
  DoTestFieldsOfSelfLive(True, False);
end;

procedure TRsmFieldTests.TestFieldsOfLocalsLive64;
begin
  DoTestFieldsOfLocalsLive(True, True);
end;

procedure TRsmFieldTests.TestFieldsOfLocalsLiveRsmOnly64;
begin
  DoTestFieldsOfLocalsLive(True, False);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmFieldTests);

end.
