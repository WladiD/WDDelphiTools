// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.Properties;

// The properties of a class or record (TRsmClassInfo.Properties,
// TRsmReader.FindClassProperty). They are read from the definition of
// the type (DPT.Rsm.Format.md, type definitions of a unit, "Members"):
// every property the type declares is a member of its definition, with
// its type and with the number of what it reads -- a field, a method of
// the type, a method an ancestor in another unit declares.
//
// What the properties must be is read from the source of the fixture
// units DebugTarget.Properties and DebugTarget.Properties.Other: every
// "property Name: Type read Target" of a class or record there is
// compared with the symbol file, together with what the same source
// says about the target. The live tests read the properties at the
// breakpoint lines of those units, which carry a "// PR-BP: <name>"
// marker comment; the values follow from the seeds DebugTarget.dpr
// passes to the two probes.

interface

uses

  System.Classes,
  System.Generics.Collections,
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
  ///   A property as a fixture source declares it.
  /// </summary>
  TDeclaredProperty = record
    Name      : String;
    TypeName  : String;
    ReadTarget: String;
    HasIndex  : Boolean;
    Index     : Integer;
    IsArray   : Boolean;
    IsDefault : Boolean;
    IsClass   : Boolean;
    /// "property Name;" -- the property of an ancestor, declared again.
    Redeclared: Boolean;
  end;

  /// <summary>
  ///   A class or record as a fixture source declares it.
  /// </summary>
  TDeclaredType = class
  public
    Name      : String;
    UnitName  : String;
    /// The parent without its type arguments; ParentIsGeneric says
    /// that it had some ("TPrGenBase<Int64>").
    Parent    : String;
    ParentIsGeneric: Boolean;
    IsRecord  : Boolean;
    IsGeneric : Boolean;
    Fields    : TStringList;
    /// Those of Fields that are class variables.
    ClassVars : TStringList;
    /// Name of the method, and whether it is virtual.
    Methods   : TDictionary<String, Boolean>;
    Properties: TList<TDeclaredProperty>;
    constructor Create;
    destructor Destroy; override;
  end;

  [TestFixture]
  TRsmPropertyTests = class
  private
    FDeclared  : TObjectList<TDeclaredType>;
    FMismatches: TStringList;
    FReader32  : TRsmReader;
    FReader64  : TRsmReader;
    FUse64Bit  : Boolean;
    function  DeclaredType(const AName, AUnitName: String): TDeclaredType;
    function  Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
    function  ExePath(AUse64Bit: Boolean): String;
    procedure Expect(ADebugger: TDebugger; const AName, AExpected: String);
    procedure ExpectDeclined(ADebugger: TDebugger; const AName: String);
    procedure ExpectNoMismatch(const AWhere: String);
    function  FindDeclaredMember(AType: TDeclaredType; const AName: String; out AOwner: TDeclaredType;
      out AIsField, AIsVirtual: Boolean): Boolean;
    function  MarkerLine(const AFile, AMarker: String): Integer;
    function  OwnProperty(AReader: TRsmReader; AClassIdx: Integer; const AName: String;
      out AProperty: TRsmClassProperty): Integer;
    procedure ParseFixture(const AFile, AUnitName: String);
    function  PropertyCount(AReader: TRsmReader; AClassIdx: Integer): Integer;
    function  Reader(AUse64Bit: Boolean): TRsmReader;
    function  SameTypeName(const ADeclared, AFound: String): Boolean;
    function  TypeIsNamed(AReader: TRsmReader; ASourceFileIdx: Integer; AUnitTypeIdx: UInt32;
      const ADeclared: String; out AFound: String): Boolean;
    function  StartSession(AUse64Bit, AUseTd32: Boolean; const AFiles, AMarkers: array of String): TDebugger;
    function  StructOf(AReader: TRsmReader; AType: TDeclaredType): Integer;
    function  StructOfOwner(AReader: TRsmReader; AClassIdx: Integer; AOwner: TDeclaredType): Integer;
    procedure WaitForMarker(ADebugger: TDebugger; const AFile, AMarker: String);
    procedure DoTestPropertiesMatchTheSource(AUse64Bit: Boolean);
    procedure DoTestOffsetsOfAccessors(AUse64Bit: Boolean);
    procedure DoTestGenericInstances(AUse64Bit: Boolean);
    procedure DoTestThroughTheParents(AUse64Bit: Boolean);
    procedure DoTestEveryPropertyResolves(AUse64Bit: Boolean);
    procedure DoTestHostLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestTwinsLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestGenericLive(AUse64Bit, AUseTd32: Boolean);
    procedure DoTestGenericParentLive(AUse64Bit, AUseTd32: Boolean);
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestPropertiesMatchTheSource32;
    [Test]
    procedure TestOffsetsOfAccessors32;
    [Test]
    procedure TestGenericInstances32;
    [Test]
    procedure TestThroughTheParents32;
    [Test]
    procedure TestEveryPropertyResolves32;
    [Test]
    procedure TestHostLive32;
    [Test]
    procedure TestHostLiveRsmOnly32;
    [Test]
    procedure TestTwinsLive32;
    [Test]
    procedure TestTwinsLiveRsmOnly32;
    [Test]
    procedure TestGenericLive32;
    [Test]
    procedure TestGenericLiveRsmOnly32;
    [Test]
    procedure TestGenericParentLive32;
    [Test]
    procedure TestGenericParentLiveRsmOnly32;
{$IFDEF CPUX64}
    [Test]
    procedure TestPropertiesMatchTheSource64;
    [Test]
    procedure TestOffsetsOfAccessors64;
    [Test]
    procedure TestGenericInstances64;
    [Test]
    procedure TestThroughTheParents64;
    [Test]
    procedure TestEveryPropertyResolves64;
    [Test]
    procedure TestHostLive64;
    [Test]
    procedure TestHostLiveRsmOnly64;
    [Test]
    procedure TestTwinsLive64;
    [Test]
    procedure TestTwinsLiveRsmOnly64;
    [Test]
    procedure TestGenericLive64;
    [Test]
    procedure TestGenericLiveRsmOnly64;
    [Test]
    procedure TestGenericParentLive64;
    [Test]
    procedure TestGenericParentLiveRsmOnly64;
{$ENDIF}
  end;

implementation

const
  FirstFile      = 'DebugTarget.Properties.pas';
  OtherFile      = 'DebugTarget.Properties.Other.pas';
  FirstUnit      = 'DebugTarget.Properties';
  OtherUnit      = 'DebugTarget.Properties.Other';
  // The arguments DebugTarget.dpr passes to PropertiesProbe and
  // PropertiesOtherProbe, and what the probes add for the objects they
  // create.
  FirstSeed      = 360;
  OtherSeed      = 390;
  NextSeed       = FirstSeed + 100;
  ChildSeed      = FirstSeed + 200;
  TwinSeed       = FirstSeed + 300;
  QuietSeed      = FirstSeed + 500;
  OtherTwinSeed  = OtherSeed + 10;
  HostText       = 'host text';
  GenText        = 'gen text';
  // The properties of the fixture sources that can be compared: at least
  // this many, so that a parser that finds nothing does not pass.
  MinCompared    = 35;
  // The properties of the whole fixture program with the run-time
  // library: at least this many must be listed.
  MinListed      = 900;
  PauseTimeoutMs = 10000;

{ TDeclaredType }

constructor TDeclaredType.Create;
begin
  inherited Create;
  Fields := TStringList.Create;
  Fields.CaseSensitive := False;
  ClassVars := TStringList.Create;
  ClassVars.CaseSensitive := False;
  Methods := TDictionary<String, Boolean>.Create;
  Properties := TList<TDeclaredProperty>.Create;
end;

destructor TDeclaredType.Destroy;
begin
  Properties.Free;
  Methods.Free;
  ClassVars.Free;
  Fields.Free;
  inherited;
end;

{ TRsmPropertyTests }

procedure TRsmPropertyTests.SetupFixture;
begin
  FMismatches := TStringList.Create;
  FDeclared := TObjectList<TDeclaredType>.Create(True);
  FReader32 := nil;
  FReader64 := nil;
  FUse64Bit := False;
  ParseFixture(FirstFile, FirstUnit);
  ParseFixture(OtherFile, OtherUnit);
end;

procedure TRsmPropertyTests.TearDownFixture;
begin
  FreeAndNil(FReader32);
  FreeAndNil(FReader64);
  FreeAndNil(FDeclared);
  FreeAndNil(FMismatches);
end;

function TRsmPropertyTests.ExePath(AUse64Bit: Boolean): String;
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
function TRsmPropertyTests.Reader(AUse64Bit: Boolean): TRsmReader;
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
///   Reads the classes and records the fixture unit
///   <paramref name="AFile"/> declares in its interface part, with their
///   fields, methods and properties. The units are written for this: a
///   type starts with "  Name = class(Parent)" or "  Name = record" and
///   ends with "  end;", and a field, a method or a property stands on a
///   line of its own.
/// </summary>
procedure TRsmPropertyTests.ParseFixture(const AFile, AUnitName: String);
var
  Cur   : TDeclaredType;
  Line  : String;
  Lines : TStringList;
  M     : TMatch;
  Prop  : TDeclaredProperty;
  Source: String;

  // The text of a group, empty when it took no part in the match.
  function Group(const AMatch: TMatch; AIndex: Integer): String;
  begin
    Result := '';
    if (AIndex < AMatch.Groups.Count) and AMatch.Groups[AIndex].Success then
      Result := AMatch.Groups[AIndex].Value;
  end;

begin
  Source := ExpandFileName(ExtractFilePath(ExePath(False)) + '..\' + AFile);
  Assert.IsTrue(FileExists(Source), 'Fixture source not found: ' + Source);
  Lines := TStringList.Create;
  try
    Lines.LoadFromFile(Source);
    Cur := nil;
    for var I: Integer := 0 to Lines.Count - 1 do
    begin
      Line := Lines[I];
      if Line.Trim = 'implementation' then Break;
      if Cur = nil then
      begin
        M := TRegEx.Match(Line, '^  (\w+)(<\w+>)? = (class|record|object)(\((\w+)(<[\w, ]+>)?\))?\s*$');
        if not M.Success then Continue;
        Cur := TDeclaredType.Create;
        FDeclared.Add(Cur);
        Cur.Name := Group(M, 1);
        Cur.UnitName := AUnitName;
        Cur.IsGeneric := Group(M, 2) <> '';
        // An old-style object is listed like a record, by its name.
        Cur.IsRecord := Group(M, 3) <> 'class';
        Cur.Parent := Group(M, 5);
        Cur.ParentIsGeneric := Group(M, 6) <> '';
        Continue;
      end;
      if Line = '  end;' then
      begin
        Cur := nil;
        Continue;
      end;
      M := TRegEx.Match(Line, '^\s+(class )?property (\w+)(\[[^\]]*\])?(: ([\w<>]+))?( index (\d+))?( read ([\w.\[\]]+))?( write \w+)?;');
      if M.Success then
      begin
        Prop := Default(TDeclaredProperty);
        Prop.IsClass := Group(M, 1) <> '';
        Prop.Name := Group(M, 2);
        Prop.IsArray := Group(M, 3) <> '';
        Prop.IsDefault := Line.Contains(' default;');
        Prop.TypeName := Group(M, 5);
        Prop.HasIndex := Group(M, 7) <> '';
        if Prop.HasIndex then
          Prop.Index := StrToInt(Group(M, 7));
        Prop.ReadTarget := Group(M, 9);
        Prop.Redeclared := Prop.TypeName = '';
        Cur.Properties.Add(Prop);
        Continue;
      end;
      M := TRegEx.Match(Line, '^\s+(class )?(function|procedure|constructor|destructor) (\w+)');
      if M.Success then
      begin
        Cur.Methods.AddOrSetValue(LowerCase(Group(M, 3)),
          Line.Contains('virtual;') or Line.Contains('override;'));
        Continue;
      end;
      M := TRegEx.Match(Line, '^\s+(class var )?(\w+)\s*: .+;\s*$');
      if M.Success then
      begin
        Cur.Fields.Add(Group(M, 2));
        if Group(M, 1) <> '' then
          Cur.ClassVars.Add(Group(M, 2));
      end;
    end;
  finally
    Lines.Free;
  end;
end;

function TRsmPropertyTests.DeclaredType(const AName, AUnitName: String): TDeclaredType;
begin
  Result := nil;
  for var T: TDeclaredType in FDeclared do
    if SameText(T.Name, AName) and ((AUnitName = '') or SameText(T.UnitName, AUnitName)) then
      Exit(T);
end;

/// <summary>
///   The declared type that has the field or method
///   <paramref name="AName"/>: <paramref name="AType"/> or the nearest of
///   its declared ancestors. The parent of a class is looked for in the
///   unit of the class first, then in the other one.
/// </summary>
function TRsmPropertyTests.FindDeclaredMember(AType: TDeclaredType; const AName: String;
  out AOwner: TDeclaredType; out AIsField, AIsVirtual: Boolean): Boolean;
var
  Cur   : TDeclaredType;
  Parent: TDeclaredType;
begin
  Result := False;
  AOwner := nil;
  AIsField := False;
  AIsVirtual := False;
  Cur := AType;
  while Cur <> nil do
  begin
    if Cur.Fields.IndexOf(AName) >= 0 then
    begin
      AOwner := Cur;
      AIsField := True;
      Exit(True);
    end;
    if Cur.Methods.TryGetValue(LowerCase(AName), AIsVirtual) then
    begin
      AOwner := Cur;
      Exit(True);
    end;
    if Cur.Parent = '' then Break;
    Parent := DeclaredType(Cur.Parent, Cur.UnitName);
    if Parent = nil then
      Parent := DeclaredType(Cur.Parent, '');
    Cur := Parent;
  end;
  // Every class descends from TObject, which no fixture unit declares.
  if (not AType.IsRecord) and SameText(AName, 'ToString') then
  begin
    AIsVirtual := True;
    Result := True;
  end;
end;

/// <summary>
///   The struct of a declared type: a class by its name and its unit, a
///   record by its name.
/// </summary>
function TRsmPropertyTests.StructOf(AReader: TRsmReader; AType: TDeclaredType): Integer;
begin
  if AType.IsRecord then
    Result := AReader.FindClassByName(AType.Name)
  else
    Result := AReader.FindClassByName(AType.Name, AType.UnitName);
end;

/// <summary>
///   The struct of the declared type <paramref name="AOwner"/>, an
///   ancestor of the struct <paramref name="AClassIdx"/> or that type
///   itself. A generic class has a struct for each instance: the one
///   among the parents of the struct is taken.
/// </summary>
function TRsmPropertyTests.StructOfOwner(AReader: TRsmReader; AClassIdx: Integer; AOwner: TDeclaredType): Integer;
begin
  if not AOwner.IsGeneric then
    Exit(StructOf(AReader, AOwner));
  Result := AReader.ParentOf(AClassIdx);
  while Result >= 0 do
  begin
    if AReader.Classes[Result].Name.StartsWith(AOwner.Name + '<') and
       SameText(AReader.Classes[Result].UnitName, AOwner.UnitName) then Exit;
    Result := AReader.ParentOf(Result);
  end;
end;

/// <summary>
///   The property <paramref name="AName"/> the struct
///   <paramref name="AClassIdx"/> lists itself; the result is how often
///   it lists one of that name.
/// </summary>
function TRsmPropertyTests.OwnProperty(AReader: TRsmReader; AClassIdx: Integer; const AName: String;
  out AProperty: TRsmClassProperty): Integer;
var
  Info: TRsmClassInfo;
begin
  Result := 0;
  AProperty := Default(TRsmClassProperty);
  Info := AReader.Classes[AClassIdx];
  if Info.Properties = nil then Exit;
  for var I: Integer := 0 to Info.Properties.Count - 1 do
    if SameText(Info.Properties[I].Name, AName) then
    begin
      if Result = 0 then
        AProperty := Info.Properties[I];
      Inc(Result);
    end;
end;

function TRsmPropertyTests.PropertyCount(AReader: TRsmReader; AClassIdx: Integer): Integer;
begin
  Result := 0;
  if AReader.Classes[AClassIdx].Properties <> nil then
    Result := Integer(AReader.Classes[AClassIdx].Properties.Count);
end;

/// <summary>
///   A type name of the source against the name the reader gives for the
///   type: "string" is UnicodeString.
/// </summary>
function TRsmPropertyTests.SameTypeName(const ADeclared, AFound: String): Boolean;

  function Normal(const AName: String): String;
  begin
    Result := LowerCase(AName);
    if Result = 'unicodestring' then
      Result := 'string';
  end;

begin
  Result := Normal(ADeclared) = Normal(AFound);
end;

/// <summary>
///   Whether the type index <paramref name="AUnitTypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> stands for the type the source
///   calls <paramref name="ADeclared"/>. A type can have several names
///   (<c>TPrHostAlias = TPrHost</c>): they share one number, and the
///   unit's table has an entry for each. The reader names the first of
///   them (<paramref name="AFound"/>), here the alias, which is declared
///   in front of the class; every name of the number counts.
/// </summary>
function TRsmPropertyTests.TypeIsNamed(AReader: TRsmReader; ASourceFileIdx: Integer; AUnitTypeIdx: UInt32;
  const ADeclared: String; out AFound: String): Boolean;
var
  DefName  : String;
  DefNumber: UInt32;
  DefUnit  : Integer;
  EndIdx   : Integer;
  First    : Integer;
  Types    : TRsmUnitTypes;
begin
  AFound := '';
  AReader.ResolveUnitTypeIndex(ASourceFileIdx, AUnitTypeIdx, AFound);
  if SameTypeName(ADeclared, AFound) then Exit(True);
  Result := False;
  Types := AReader.Scanner.UnitTypes;
  if not AReader.ResolveTypeDefinition(ASourceFileIdx, AUnitTypeIdx, DefUnit, DefNumber, DefName) or
     not Types.FindTypeEntries(DefUnit, DefNumber, First, EndIdx) then Exit;
  for var I: Integer := First to EndIdx - 1 do
    if SameTypeName(ADeclared, Types.NameAt(Types.TypeAt(I).RecordPos)) then
      Exit(True);
end;

/// <summary>
///   The line of the fixture unit <paramref name="AFile"/> that ends with
///   the marker comment "// PR-BP: <paramref name="AMarker"/>".
/// </summary>
function TRsmPropertyTests.MarkerLine(const AFile, AMarker: String): Integer;
var
  Lines : TStringList;
  Source: String;
  Suffix: String;
begin
  Result := 0;
  Suffix := '// PR-BP: ' + AMarker;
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
///   fixture, as for an executable built without it.
/// </summary>
function TRsmPropertyTests.StartSession(AUse64Bit, AUseTd32: Boolean;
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
procedure TRsmPropertyTests.WaitForMarker(ADebugger: TDebugger; const AFile, AMarker: String);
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
function TRsmPropertyTests.Evaluated(ADebugger: TDebugger; const AName: String; out AHint: String): String;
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

procedure TRsmPropertyTests.Expect(ADebugger: TDebugger; const AName, AExpected: String);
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

procedure TRsmPropertyTests.ExpectDeclined(ADebugger: TDebugger; const AName: String);
var
  Actual: String;
  Hint  : String;
begin
  Actual := Evaluated(ADebugger, AName, Hint);
  if Hint = '' then
    FMismatches.Add(Format('%s: expected to be declined, got "%s"', [AName, Actual]));
end;

procedure TRsmPropertyTests.ExpectNoMismatch(const AWhere: String);
var
  Text: String;
begin
  Text := FMismatches.Text.Trim;
  FMismatches.Clear;
  Assert.AreEqual('', Text, 'at ' + AWhere);
end;

/// <summary>
///   Every property the two fixture units declare is listed for its
///   struct as the source declares it:
///   - a property that reads a field of its type names the field and has
///     the offset of that field;
///   - a property that reads through a field ("FPoint.Y", "FArr[2]") or
///     reads a field of an ancestor reads a field without naming one;
///   - a property that reads a method names the method, the type that
///     declares it and the unit of that type; a virtual method is told
///     from one that is called directly and has a slot;
///   - a property without a read part is listed as not readable;
///   - an index and the parameters of an array property are kept;
///   - the type of the property is the declared one;
///   - a property declared again without a type ("property Name;") is
///     not listed for the type that declares it again: the lookup through
///     the parents finds the one that has the type.
///   A struct lists no property the source does not declare for it. The
///   two classes of one name are told apart by their units. Generic
///   classes are left to TestGenericInstances.
/// </summary>
procedure TRsmPropertyTests.DoTestPropertiesMatchTheSource(AUse64Bit: Boolean);
var
  ClsIdx    : Integer;
  Compared  : Integer;
  Count     : Integer;
  Expected  : Integer;
  Field     : TRsmClassMember;
  FoundType : String;
  IsField   : Boolean;
  IsVirtual : Boolean;
  Owner     : TDeclaredType;
  OwnerIdx  : Integer;
  Prop      : TRsmClassProperty;
  R         : TRsmReader;
  Where     : String;
begin
  R := Reader(AUse64Bit);
  FMismatches.Clear;
  Compared := 0;
  for var T: TDeclaredType in FDeclared do
  begin
    if T.IsGeneric then Continue;
    ClsIdx := StructOf(R, T);
    if ClsIdx < 0 then
    begin
      if T.Properties.Count > 0 then
        FMismatches.Add(Format('%s of %s: no struct', [T.Name, T.UnitName]));
      Continue;
    end;
    Expected := 0;
    for var D: TDeclaredProperty in T.Properties do
    begin
      Where := Format('%s.%s of %s', [T.Name, D.Name, T.UnitName]);
      Count := OwnProperty(R, ClsIdx, D.Name, Prop);
      if D.Redeclared then
      begin
        if Count <> 0 then
          FMismatches.Add(Where + ': declared again without a type, must not be listed');
        if not R.FindClassProperty(ClsIdx, D.Name, Prop, OwnerIdx) then
          FMismatches.Add(Where + ': not found through the parents')
        else if OwnerIdx = ClsIdx then
          FMismatches.Add(Where + ': found on the class that only declares it again');
        Inc(Compared);
        Continue;
      end;
      Inc(Expected);
      Inc(Compared);
      if Count <> 1 then
      begin
        FMismatches.Add(Format('%s: listed %d times', [Where, Count]));
        Continue;
      end;
      if Prop.HasIndex <> D.HasIndex then
        FMismatches.Add(Format('%s: HasIndex %s', [Where, BoolToStr(Prop.HasIndex, True)]))
      else if D.HasIndex and (Prop.Index <> D.Index) then
        FMismatches.Add(Format('%s: index %d, declared %d', [Where, Prop.Index, D.Index]));
      if Prop.IsArray <> D.IsArray then
        FMismatches.Add(Format('%s: IsArray %s', [Where, BoolToStr(Prop.IsArray, True)]));
      if Prop.IsDefault <> D.IsDefault then
        FMismatches.Add(Format('%s: IsDefault %s', [Where, BoolToStr(Prop.IsDefault, True)]));
      if Prop.IsClassProperty <> D.IsClass then
        FMismatches.Add(Format('%s: IsClassProperty %s', [Where, BoolToStr(Prop.IsClassProperty, True)]));
      // An array property has the type of its elements.
      if not TypeIsNamed(R, Prop.SourceFileIdx, Prop.UnitTypeIdx, D.TypeName, FoundType) then
        FMismatches.Add(Format('%s: type "%s", declared %s', [Where, FoundType, D.TypeName]));
      if D.ReadTarget = '' then
      begin
        if Prop.Read <> prNone then
          FMismatches.Add(Where + ': has no read part, listed as readable');
        Continue;
      end;
      if (D.ReadTarget.IndexOf('.') >= 0) or (D.ReadTarget.IndexOf('[') >= 0) then
      begin
        // Its offset is checked by TestOffsetsOfAccessors.
        if (Prop.Read <> prField) or (Prop.UnderlyingField <> '') then
          FMismatches.Add(Format('%s: reads through a field, listed with Read %d and field "%s"',
            [Where, Ord(Prop.Read), Prop.UnderlyingField]));
        Continue;
      end;
      if not FindDeclaredMember(T, D.ReadTarget, Owner, IsField, IsVirtual) then
      begin
        FMismatches.Add(Where + ': the source declares no ' + D.ReadTarget);
        Continue;
      end;
      if IsField and (Owner.ClassVars.IndexOf(D.ReadTarget) >= 0) then
      begin
        if Prop.Read <> prClassVar then
          FMismatches.Add(Format('%s: reads a class variable, listed with Read %d', [Where, Ord(Prop.Read)]));
        Continue;
      end;
      if IsField then
      begin
        if Prop.Read <> prField then
        begin
          FMismatches.Add(Format('%s: reads the field %s, listed with Read %d', [Where, D.ReadTarget, Ord(Prop.Read)]));
          Continue;
        end;
        OwnerIdx := StructOfOwner(R, ClsIdx, Owner);
        if OwnerIdx < 0 then
          FMismatches.Add(Format('%s: no struct of %s among the parents', [Where, Owner.Name]))
        else if not R.FindClassMember(OwnerIdx, D.ReadTarget, Field) then
          FMismatches.Add(Format('%s: the struct of %s has no field %s', [Where, Owner.Name, D.ReadTarget]))
        else if Prop.FieldOffset <> Field.Offset then
          FMismatches.Add(Format('%s: offset %d, the field %s is at %d',
            [Where, Prop.FieldOffset, D.ReadTarget, Field.Offset]));
        if Owner = T then
        begin
          if Prop.UnderlyingField <> D.ReadTarget then
            FMismatches.Add(Format('%s: field "%s", declared %s', [Where, Prop.UnderlyingField, D.ReadTarget]));
        end
        else if Prop.UnderlyingField <> '' then
          FMismatches.Add(Format('%s: names the field "%s" that an ancestor declares', [Where, Prop.UnderlyingField]));
        if Prop.GetterName <> '' then
          FMismatches.Add(Format('%s: reads a field, names the getter "%s"', [Where, Prop.GetterName]));
        Continue;
      end;
      if Prop.UnderlyingField <> '' then
        FMismatches.Add(Format('%s: reads a method, names the field "%s"', [Where, Prop.UnderlyingField]));
      if Prop.GetterName <> D.ReadTarget then
        FMismatches.Add(Format('%s: getter "%s", declared %s', [Where, Prop.GetterName, D.ReadTarget]));
      if IsVirtual then
      begin
        if Prop.Read <> prVirtualMethod then
          FMismatches.Add(Format('%s: reads a virtual method, listed with Read %d', [Where, Ord(Prop.Read)]))
        // A method of TObject has a slot before the first one of the table.
        else if (Prop.GetterSlot < 0) <> (Owner = nil) then
          FMismatches.Add(Format('%s: slot %d', [Where, Prop.GetterSlot]));
      end
      else if Prop.Read <> prStaticMethod then
        FMismatches.Add(Format('%s: reads a method, listed with Read %d', [Where, Ord(Prop.Read)]))
      else
      begin
        // The method of a generic class belongs to the instance.
        OwnerIdx := StructOfOwner(R, ClsIdx, Owner);
        if OwnerIdx < 0 then
          FMismatches.Add(Format('%s: no struct of %s among the parents', [Where, Owner.Name]))
        else if (Prop.GetterClass <> R.Classes[OwnerIdx].Name) or not SameText(Prop.GetterUnit, Owner.UnitName) then
          FMismatches.Add(Format('%s: getter of "%s" in "%s", declared by %s in %s',
            [Where, Prop.GetterClass, Prop.GetterUnit, R.Classes[OwnerIdx].Name, Owner.UnitName]))
        else if R.FindMethodProc(Prop.GetterClass, Prop.GetterUnit, Prop.GetterName) < 0 then
          FMismatches.Add(Format('%s: no routine for the getter %s of "%s" in "%s"',
            [Where, Prop.GetterName, Prop.GetterClass, Prop.GetterUnit]));
      end;
    end;
    // No property of another type.
    Count := PropertyCount(R, ClsIdx);
    if Count <> Expected then
      FMismatches.Add(Format('%s of %s: lists %d properties, the source declares %d',
        [T.Name, T.UnitName, Count, Expected]));
  end;
  Assert.IsTrue(Compared >= MinCompared, Format('only %d properties compared', [Compared]));
  ExpectNoMismatch('the fixture sources');
end;

/// <summary>
///   A property that reads through a field has the offset the read ends
///   at: the offset of the record field plus that of the field inside
///   the record, the offset of the array field plus that of the element,
///   the offset an inherited field has in the ancestor. The two classes
///   of one name read a field of one name at two offsets.
/// </summary>
procedure TRsmPropertyTests.DoTestOffsetsOfAccessors(AUse64Bit: Boolean);
var
  Arr     : TRsmClassMember;
  BaseIdx : Integer;
  First   : Integer;
  HostIdx : Integer;
  Inner   : TRsmClassMember;
  Other   : Integer;
  OtherP  : TRsmClassProperty;
  Outer   : TRsmClassMember;
  PointIdx: Integer;
  Prop    : TRsmClassProperty;
  R       : TRsmReader;
  Shared  : TRsmClassMember;
begin
  R := Reader(AUse64Bit);
  HostIdx := R.FindClassByName('TPrHost', FirstUnit);
  BaseIdx := R.FindClassByName('TPrBase', OtherUnit);
  PointIdx := R.FindClassByName('TPrPoint');
  Assert.IsTrue((HostIdx >= 0) and (BaseIdx >= 0) and (PointIdx >= 0), 'structs of the fixture');

  Assert.AreEqual(1, OwnProperty(R, HostIdx, 'PrPathY', Prop), 'PrPathY');
  Assert.IsTrue(R.FindClassMember(HostIdx, 'FPrPoint', Outer) and R.FindClassMember(PointIdx, 'PrY', Inner),
    'FPrPoint and PrY');
  Assert.IsTrue(Inner.Offset > 0, 'PrY is the second field of the record');
  Assert.AreEqual(Integer(Outer.Offset + Inner.Offset), Integer(Prop.FieldOffset), 'PrPathY reads FPrPoint.PrY');
  // TPrHost has a second name that the unit's type table lists first
  // (TPrHostAlias). Its field records are those of the class all the
  // same: the field has its declared type, the record TPrPoint, and is
  // not taken for a pointer because a type PPrPoint exists.
  Assert.IsTrue(Outer.UnitTypeIdx <> 0, 'FPrPoint has the type of its field record');
  Assert.AreEqual(PointIdx, R.DescribeUnitType(Outer.SourceFileIdx, Outer.UnitTypeIdx).StructIdx,
    'FPrPoint is a TPrPoint');
  Assert.AreEqual(0, Integer(Outer.PointerTargetTypeIdx), 'FPrPoint is no pointer');

  Assert.AreEqual(1, OwnProperty(R, HostIdx, 'PrPathIdx', Prop), 'PrPathIdx');
  Assert.IsTrue(R.FindClassMember(HostIdx, 'FPrArr', Arr), 'FPrArr');
  Assert.AreEqual(Integer(Arr.Offset) + 2 * SizeOf(Integer), Integer(Prop.FieldOffset), 'PrPathIdx reads FPrArr[2]');

  Assert.AreEqual(1, OwnProperty(R, HostIdx, 'PrInherited', Prop), 'PrInherited');
  Assert.IsTrue(R.FindClassMember(BaseIdx, 'FPrShared', Shared), 'FPrShared of TPrBase');
  Assert.AreEqual(Integer(Shared.Offset), Integer(Prop.FieldOffset), 'PrInherited reads the FPrShared of the parent');

  First := R.FindClassByName('TPrTwin', FirstUnit);
  Other := R.FindClassByName('TPrTwin', OtherUnit);
  Assert.IsTrue((First >= 0) and (Other >= 0) and (First <> Other), 'two structs TPrTwin');
  Assert.AreEqual(1, OwnProperty(R, First, 'PrTwinValue', Prop), 'PrTwinValue of ' + FirstUnit);
  Assert.AreEqual(1, OwnProperty(R, Other, 'PrTwinValue', OtherP), 'PrTwinValue of ' + OtherUnit);
  Assert.AreEqual('FPrTwinValue', Prop.UnderlyingField, 'field of the first');
  Assert.AreEqual('FPrTwinValue', OtherP.UnderlyingField, 'field of the other');
  Assert.AreNotEqual(Integer(Prop.FieldOffset), Integer(OtherP.FieldOffset), 'the field stands at two offsets');
  Assert.AreEqual(1, OwnProperty(R, First, 'PrTwinSecret', Prop), 'PrTwinSecret of ' + FirstUnit);
  Assert.AreEqual(1, OwnProperty(R, Other, 'PrTwinSecret', OtherP), 'PrTwinSecret of ' + OtherUnit);
  Assert.AreEqual('FPrTwinFirst', Prop.UnderlyingField, 'secret of the first');
  Assert.AreEqual('FPrTwinSecond', OtherP.UnderlyingField, 'secret of the other');
end;

/// <summary>
///   An instance of a generic class has the property of the generic
///   class, with the type argument as its type. The instance of a generic
///   record of the other unit has its properties as well, and the getter
///   of one names the record and the unit that declares it.
/// </summary>
procedure TRsmPropertyTests.DoTestGenericInstances(AUse64Bit: Boolean);
const
  FarRecord = 'TPrGenRecFar<System.Integer>';
  Instances: array[0..1] of String = ('TPrGen<System.Integer>', 'TPrGen<System.string>');
  TypeNames: array[0..1] of String = ('Integer', 'string');
var
  ClsIdx  : Integer;
  Field   : TRsmClassMember;
  Prop    : TRsmClassProperty;
  R       : TRsmReader;
  TypeName: String;
begin
  R := Reader(AUse64Bit);
  for var I: Integer := 0 to High(Instances) do
  begin
    ClsIdx := R.FindClassByName(Instances[I], FirstUnit);
    Assert.IsTrue(ClsIdx >= 0, Instances[I] + ': no struct');
    Assert.AreEqual(1, OwnProperty(R, ClsIdx, 'PrGenValue', Prop), Instances[I] + '.PrGenValue');
    Assert.AreEqual(1, PropertyCount(R, ClsIdx), Instances[I] + ': properties');
    Assert.AreEqual(Ord(prField), Ord(Prop.Read), Instances[I] + ': Read');
    Assert.AreEqual('FPrGenValue', Prop.UnderlyingField, Instances[I] + ': field');
    Assert.IsTrue(R.FindClassMember(ClsIdx, 'FPrGenValue', Field), Instances[I] + ': FPrGenValue');
    Assert.AreEqual(Integer(Field.Offset), Integer(Prop.FieldOffset), Instances[I] + ': offset');
    TypeName := '';
    R.ResolveUnitTypeIndex(Prop.SourceFileIdx, Prop.UnitTypeIdx, TypeName);
    Assert.IsTrue(SameTypeName(TypeNames[I], TypeName), Instances[I] + ': type ' + TypeName);
  end;
  // The instance of a generic record of the other unit. Its definition
  // stands in this unit; the getter is a method of the record the other
  // unit declares, and its routine is found under that unit.
  ClsIdx := R.FindClassByName(FarRecord);
  Assert.IsTrue(ClsIdx >= 0, FarRecord + ': no struct');
  Assert.AreEqual(2, PropertyCount(R, ClsIdx), FarRecord + ': properties');
  Assert.AreEqual(1, OwnProperty(R, ClsIdx, 'PrGrValue', Prop), FarRecord + '.PrGrValue');
  Assert.AreEqual(Ord(prField), Ord(Prop.Read), FarRecord + '.PrGrValue: Read');
  Assert.IsTrue(R.FindClassMember(ClsIdx, 'FPrGrValue', Field), FarRecord + ': FPrGrValue');
  Assert.AreEqual(Integer(Field.Offset), Integer(Prop.FieldOffset), FarRecord + '.PrGrValue: offset');
  Assert.AreEqual(1, OwnProperty(R, ClsIdx, 'PrGrCalc', Prop), FarRecord + '.PrGrCalc');
  Assert.AreEqual(Ord(prStaticMethod), Ord(Prop.Read), FarRecord + '.PrGrCalc: Read');
  Assert.AreEqual('GetPrGrCalc', Prop.GetterName, FarRecord + '.PrGrCalc: getter');
  Assert.AreEqual(FarRecord, Prop.GetterClass, FarRecord + '.PrGrCalc: type of the getter');
  Assert.AreEqual(OtherUnit, Prop.GetterUnit, FarRecord + '.PrGrCalc: unit of the getter');
  Assert.IsTrue(R.FindMethodProc(Prop.GetterClass, Prop.GetterUnit, Prop.GetterName) >= 0,
    FarRecord + '.PrGrCalc: routine of the getter');
end;

/// <summary>
///   FindClassProperty asks the class and then its parents: a descendant
///   has the properties of its ancestors, a property it declares itself
///   under the name of one of the parent comes first, and each of the two
///   classes of one name has its own.
/// </summary>
procedure TRsmPropertyTests.DoTestThroughTheParents(AUse64Bit: Boolean);
var
  BaseIdx : Integer;
  ChildIdx: Integer;
  First   : Integer;
  HostIdx : Integer;
  Other   : Integer;
  OwnerIdx: Integer;
  Prop    : TRsmClassProperty;
  R       : TRsmReader;
begin
  R := Reader(AUse64Bit);
  HostIdx := R.FindClassByName('TPrHost', FirstUnit);
  ChildIdx := R.FindClassByName('TPrChild', FirstUnit);
  BaseIdx := R.FindClassByName('TPrBase', OtherUnit);
  First := R.FindClassByName('TPrTwin', FirstUnit);
  Other := R.FindClassByName('TPrTwin', OtherUnit);
  Assert.IsTrue((HostIdx >= 0) and (ChildIdx >= 0) and (BaseIdx >= 0) and (First >= 0) and (Other >= 0),
    'structs of the fixture');

  Assert.IsTrue(R.FindClassProperty(ChildIdx, 'PrPublic', Prop, OwnerIdx), 'TPrChild.PrPublic');
  Assert.AreEqual(HostIdx, OwnerIdx, 'PrPublic is declared by TPrHost');
  Assert.AreEqual('FPrInt', Prop.UnderlyingField, 'PrPublic reads FPrInt');

  Assert.IsTrue(R.FindClassProperty(ChildIdx, 'PrBaseVirt', Prop, OwnerIdx), 'TPrChild.PrBaseVirt');
  Assert.AreEqual(BaseIdx, OwnerIdx, 'PrBaseVirt is declared by TPrBase');
  Assert.AreEqual(Ord(prVirtualMethod), Ord(Prop.Read), 'PrBaseVirt reads a virtual method');

  Assert.IsTrue(R.FindClassProperty(ChildIdx, 'PrPrivateCalc', Prop, OwnerIdx), 'TPrChild.PrPrivateCalc');
  Assert.AreEqual(ChildIdx, OwnerIdx, 'TPrChild declares PrPrivateCalc itself');
  Assert.AreEqual('FPrChild', Prop.UnderlyingField, 'PrPrivateCalc of TPrChild reads FPrChild');
  Assert.IsTrue(R.FindClassProperty(HostIdx, 'PrPrivateCalc', Prop, OwnerIdx), 'TPrHost.PrPrivateCalc');
  Assert.AreEqual(HostIdx, OwnerIdx, 'TPrHost declares PrPrivateCalc');
  Assert.AreEqual('GetPrCalc', Prop.GetterName, 'PrPrivateCalc of TPrHost reads GetPrCalc');

  Assert.IsTrue(R.FindClassProperty(HostIdx, 'PrBaseHidden', Prop, OwnerIdx), 'TPrHost.PrBaseHidden');
  Assert.AreEqual(BaseIdx, OwnerIdx, 'PrBaseHidden has its type in TPrBase');
  Assert.AreEqual('FPrBaseInt', Prop.UnderlyingField, 'PrBaseHidden reads FPrBaseInt');

  Assert.IsTrue(R.FindClassProperty(First, 'PrTwinSecret', Prop, OwnerIdx), 'PrTwinSecret of ' + FirstUnit);
  Assert.AreEqual(First, OwnerIdx, 'owner of the first');
  Assert.IsTrue(R.FindClassProperty(Other, 'PrTwinSecret', Prop, OwnerIdx), 'PrTwinSecret of ' + OtherUnit);
  Assert.AreEqual(Other, OwnerIdx, 'owner of the other');

  // A descendant does not hand its properties to the parent, and a class
  // has none of an unrelated one.
  Assert.IsFalse(R.FindClassProperty(BaseIdx, 'PrPublic', Prop, OwnerIdx), 'TPrBase has no PrPublic');
  Assert.IsFalse(R.FindClassProperty(HostIdx, 'PrTwinValue', Prop, OwnerIdx), 'TPrHost has no PrTwinValue');
  Assert.IsFalse(R.FindClassProperty(First, 'PrQuietPlain', Prop, OwnerIdx), 'TPrTwin has no PrQuietPlain');
end;

/// <summary>
///   Over every struct of the fixture program, the run-time library
///   included: the number a property reads is always found. A property
///   that reads a field has an offset inside its struct, one that reads
///   a method names it and the type that declares it, and a property
///   listed twice for one struct does not occur.
///   None is lost: the definitions of the classes, records and objects
///   that lead to a struct declare as many properties as are listed.
///   (The definitions that lead to none are those of generic types whose
///   arguments are type parameters; they have no instances.)
/// </summary>
procedure TRsmPropertyTests.DoTestEveryPropertyResolves(AUse64Bit: Boolean);
var
  ByRead  : array[TRsmPropertyRead] of Integer;
  Declared: Integer;
  Def     : TRsmTypeDef;
  Info    : TRsmClassInfo;
  Listed  : Integer;
  Members : TArray<TRsmTypeDefMember>;
  Number  : UInt32;
  Prop    : TRsmClassProperty;
  R       : TRsmReader;
  Seen    : TDictionary<String, Boolean>;
  WithRoutine: Integer;
  Structs : TDictionary<Integer, Boolean>;
  Tag     : Byte;
  TypeIdx : UInt32;
  Where   : String;
begin
  R := Reader(AUse64Bit);
  FMismatches.Clear;
  // What the definitions declare, each struct counted once: an instance
  // of a generic type has a definition in every unit that uses it.
  Declared := 0;
  Structs := TDictionary<Integer, Boolean>.Create;
  try
    for var U: Integer := 0 to R.Scanner.SourceFiles.Count - 1 do
      for var D: Integer := 0 to R.Scanner.UnitTypes.TypeDefCount(U) - 1 do
      begin
        Number := R.Scanner.UnitTypes.TypeDefFirstNumber(U) + UInt32(D);
        Tag := R.Scanner.TypeDefTagOf(U, Number);
        if (Tag <> TRsmTypeDefTag.CLASS_TYPE) and (Tag <> TRsmTypeDefTag.RECORD_TYPE) and
           (Tag <> TRsmTypeDefTag.OBJECT_TYPE) then Continue;
        // The type index as a record carries it: the bytes of the varint.
        if Number < $80 then
          TypeIdx := Number shl 1
        else if Number < $4000 then
          TypeIdx := (Number shl 2) or 1
        else
          TypeIdx := (Number shl 3) or 3;
        var StructIdx: Integer := R.DescribeUnitType(U, TypeIdx).StructIdx;
        if (StructIdx < 0) or Structs.ContainsKey(StructIdx) then Continue;
        if not R.Scanner.ReadTypeDefMembers(U, Number, Def, Members) then Continue;
        Structs.Add(StructIdx, True);
        for var M: Integer := 0 to High(Members) do
          if (Members[M].Tag = TRsmTypeDefMemberTag.PROP) and (Members[M].TypeNo <> 0) then
            Inc(Declared);
      end;
  finally
    Structs.Free;
  end;
  Listed := 0;
  for var K: TRsmPropertyRead := Low(TRsmPropertyRead) to High(TRsmPropertyRead) do
    ByRead[K] := 0;
  WithRoutine := 0;
  Seen := TDictionary<String, Boolean>.Create;
  try
    for var I: Integer := 0 to R.Classes.Count - 1 do
    begin
      Info := R.Classes[I];
      if (Info.Properties = nil) or (Info.Properties.Count = 0) then Continue;
      Seen.Clear;
      for var P: Integer := 0 to Info.Properties.Count - 1 do
      begin
        Prop := Info.Properties[P];
        Where := Format('%s.%s of %s', [Info.Name, Prop.Name, Info.UnitName]);
        Inc(Listed);
        Inc(ByRead[Prop.Read]);
        if Seen.ContainsKey(LowerCase(Prop.Name)) then
          FMismatches.Add(Where + ': listed twice');
        Seen.AddOrSetValue(LowerCase(Prop.Name), True);
        case Prop.Read of
          prField:
            // Size is that of a record; a class has 0 there.
            if (Info.Size > 0) and (Prop.FieldOffset >= Info.Size) then
              FMismatches.Add(Format('%s: offset %d in a record of %d bytes', [Where, Prop.FieldOffset, Info.Size]));
          prStaticMethod:
            if (Prop.GetterName = '') or (Prop.GetterClass = '') then
              FMismatches.Add(Where + ': reads a method without a name')
            else if R.FindMethodProc(Prop.GetterClass, Prop.GetterUnit, Prop.GetterName) >= 0 then
              Inc(WithRoutine)
            else
              FMismatches.Add(Format('%s: no routine for the getter %s.%s of %s',
                [Where, Prop.GetterClass, Prop.GetterName, Prop.GetterUnit]));
          prVirtualMethod:
            if Prop.GetterName = '' then
              FMismatches.Add(Format('%s: virtual getter "%s" in slot %d', [Where, Prop.GetterName, Prop.GetterSlot]));
          prUnresolved:
            FMismatches.Add(Where + ': what it reads was not found');
        end;
        if FMismatches.Count > 40 then Break;
      end;
      if FMismatches.Count > 40 then Break;
    end;
  finally
    Seen.Free;
  end;
  Writeln(Format('  properties %d: no read part %d, field %d, method %d, virtual method %d, class variable %d, unresolved %d',
    [Listed, ByRead[prNone], ByRead[prField], ByRead[prStaticMethod], ByRead[prVirtualMethod],
     ByRead[prClassVar], ByRead[prUnresolved]]));
  ExpectNoMismatch('the properties of the program');
  Assert.IsTrue(Listed >= MinListed, Format('only %d properties listed', [Listed]));
  Assert.AreEqual(Declared, Listed, 'the properties the definitions declare are the properties listed');
  Assert.IsTrue((ByRead[prField] > 100) and (ByRead[prStaticMethod] > 100) and (ByRead[prVirtualMethod] > 20),
    'every way of reading occurs');
  Assert.AreEqual(ByRead[prStaticMethod], WithRoutine, 'every getter that is called directly has its routine');
end;

/// <summary>
///   The properties of TPrHost and its descendant, read in their methods
///   with and without Self, in a method of a record and through locals
///   of the probe. None of the private and protected ones is in the
///   runtime type information of the classes.
/// </summary>
procedure TRsmPropertyTests.DoTestHostLive(AUse64Bit, AUseTd32: Boolean);
const
  HostInt  = FirstSeed + 3;
  ChildInt = ChildSeed + 3;
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, [FirstFile, FirstFile, FirstFile, FirstFile],
    ['host', 'child', 'record', 'locals']);
  try
    WaitForMarker(Debugger, FirstFile, 'host');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 1));
    // A field of the class, private and protected
    Expect(Debugger, 'Self.PrPrivate', IntToStr(HostInt));
    Expect(Debugger, 'PrPrivate', IntToStr(HostInt));
    Expect(Debugger, 'PrByte', '200');
    Expect(Debugger, 'PrText', HostText);
    Expect(Debugger, 'Self.PrText', HostText);
    Expect(Debugger, 'PrColor', 'prBlue (2)');
    // A method called directly, and a virtual one
    Expect(Debugger, 'Self.PrPrivateCalc', IntToStr(HostInt + 500));
    Expect(Debugger, 'PrPrivateCalc', IntToStr(HostInt + 500));
    Expect(Debugger, 'PrGetText', HostText + '!');
    Expect(Debugger, 'PrGetColor', 'prGreen (1)');
    Expect(Debugger, 'PrVirt', IntToStr(HostInt + 600));
    Expect(Debugger, 'Self.PrVirt', IntToStr(HostInt + 600));
    // A property of a class or record type, read on
    Expect(Debugger, 'PrNext.PrPrivate', IntToStr(NextSeed + 3));
    Expect(Debugger, 'Self.PrNext.PrText', HostText);
    Expect(Debugger, 'PrGetNext.PrPrivate', IntToStr(NextSeed + 3));
    Expect(Debugger, 'PrPoint.PrX', IntToStr(FirstSeed + 4));
    Expect(Debugger, 'Self.PrPoint.PrY', IntToStr(FirstSeed + 5));
    Expect(Debugger, 'PrPtr.PrX', IntToStr(FirstSeed + 4));
    // A field of a field, an element of an array field
    Expect(Debugger, 'PrPathY', IntToStr(FirstSeed + 5));
    Expect(Debugger, 'Self.FPrPoint.PrY', IntToStr(FirstSeed + 5));
    Expect(Debugger, 'Self.PrPathIdx', IntToStr(FirstSeed + 12));
    // A field and a method of the parent, which another unit declares
    Expect(Debugger, 'PrInherited', IntToStr(FirstSeed + 2));
    Expect(Debugger, 'Self.PrInheritedCalc', IntToStr(FirstSeed + 2 + 1000));
    // A property of the parent: its virtual getter is the override
    Expect(Debugger, 'PrBaseVirt', IntToStr(HostInt + 3000));
    // A virtual getter of the parent that the class does not override.
    Expect(Debugger, 'PrInheritedVirt', IntToStr(FirstSeed + 1 + 4000));
    Expect(Debugger, 'PrBaseHidden', IntToStr(FirstSeed + 1));
    Expect(Debugger, 'Self.PrBaseHidden', IntToStr(FirstSeed + 1));
    Expect(Debugger, 'PrPublic', IntToStr(HostInt));
    // A getter with a 64-bit result: in a register of a 64-bit program
    // only.
    if AUse64Bit then
      Expect(Debugger, 'PrWide', IntToStr(Int64(HostInt) + 5000000000))
    else
      ExpectDeclined(Debugger, 'PrWide');
    // A getter that returns a record, class properties
    ExpectDeclined(Debugger, 'PrGetPoint');
    ExpectDeclined(Debugger, 'Self.PrGetPoint.PrX');
    ExpectDeclined(Debugger, 'PrClassPlain');
    ExpectDeclined(Debugger, 'PrClassCalc');
    // Not readable: the getter takes an argument, nothing is read
    ExpectDeclined(Debugger, 'PrSecond');
    ExpectDeclined(Debugger, 'Self.PrSecond');
    ExpectDeclined(Debugger, 'PrItems');
    ExpectDeclined(Debugger, 'PrNamed');
    ExpectDeclined(Debugger, 'PrWriteOnly');
    ExpectDeclined(Debugger, 'Self.PrWriteOnly');
    // No member of the class
    ExpectDeclined(Debugger, 'PrTwinValue');
    ExpectDeclined(Debugger, 'Self.PrTwinValue');
    ExpectDeclined(Debugger, 'PrQuietPlain');
    ExpectDeclined(Debugger, 'PrChildNone');
    ExpectNoMismatch('host');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'child');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 2));
    // The property of the descendant comes before that of the parent.
    Expect(Debugger, 'PrPrivateCalc', IntToStr(FirstSeed + 250));
    Expect(Debugger, 'Self.PrPrivateCalc', IntToStr(FirstSeed + 250));
    Expect(Debugger, 'PrPrivate', IntToStr(ChildInt));
    Expect(Debugger, 'PrVirt', IntToStr(ChildInt + 600));
    Expect(Debugger, 'PrInheritedCalc', IntToStr(ChildSeed + 2 + 1000));
    Expect(Debugger, 'PrBaseVirt', IntToStr(ChildInt + 3000));
    // The getters of the parent in the same unit, and the virtual getter
    // of TPrBase that only the descendant overrides: the property of
    // TPrHost calls the method of the object.
    // ToString of TObject, which the descendant overrides.
    Expect(Debugger, 'PrObjText', 'child text');
    Expect(Debugger, 'PrParentField', IntToStr(ChildInt));
    Expect(Debugger, 'PrParentCalc', IntToStr(ChildInt + 500));
    Expect(Debugger, 'Self.PrParentVirt', IntToStr(ChildInt + 600));
    Expect(Debugger, 'PrInheritedVirt', IntToStr(FirstSeed + 250 + 5000));
    Expect(Debugger, 'Self.PrBaseHidden', IntToStr(ChildSeed + 1));
    ExpectNoMismatch('child');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'record');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 6));
    Expect(Debugger, 'PrRecHidden', IntToStr(FirstSeed + 601));
    Expect(Debugger, 'Self.PrRecHidden', IntToStr(FirstSeed + 601));
    Expect(Debugger, 'PrRecPlain', IntToStr(FirstSeed + 600));
    Expect(Debugger, 'Self.PrRecCalc', IntToStr(FirstSeed + 601 + 700));
    ExpectDeclined(Debugger, 'PrPrivate');
    ExpectNoMismatch('record');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'locals');
    Expect(Debugger, 'LPrHost.PrPrivate', IntToStr(HostInt));
    Expect(Debugger, 'LPrHost.PrPublic', IntToStr(HostInt));
    Expect(Debugger, 'LPrHost.PrBaseHidden', IntToStr(FirstSeed + 1));
    Expect(Debugger, 'LPrHost.PrNext.PrInherited', IntToStr(NextSeed + 2));
    Expect(Debugger, 'LPrHost.PrGetNext.PrGetText', HostText + '!');
    // A variable declared with the second name of the class
    // (TPrHostAlias = TPrHost, in front of the class): the getter is a
    // method of TPrHost, whatever the unit's table calls the type.
    Expect(Debugger, 'LPrAlias.PrPrivate', IntToStr(HostInt));
    Expect(Debugger, 'LPrAlias.PrPrivateCalc', IntToStr(HostInt + 500));
    Expect(Debugger, 'LPrChild.PrPrivateCalc', IntToStr(FirstSeed + 250));
    Expect(Debugger, 'LPrChild.PrPublic', IntToStr(ChildInt));
    Expect(Debugger, 'LPrChild.PrInheritedVirt', IntToStr(FirstSeed + 250 + 5000));
    Expect(Debugger, 'LPrHost.PrInheritedVirt', IntToStr(FirstSeed + 1 + 4000));
    Expect(Debugger, 'LPrHost.PrObjText', 'TPrHost');
    Expect(Debugger, 'LPrChild.PrObjText', 'child text');
    // A class compiled without runtime type information for properties
    Expect(Debugger, 'LPrQuiet.PrQuietPlain', IntToStr(QuietSeed + 2));
    Expect(Debugger, 'LPrQuiet.PrQuietCalc', IntToStr(QuietSeed + 2 + 800));
    Expect(Debugger, 'LPrRec.PrRecHidden', IntToStr(FirstSeed + 601));
    Expect(Debugger, 'LPrRec.PrRecPlain', IntToStr(FirstSeed + 600));
    Expect(Debugger, 'LPrRec.PrRecCalc', IntToStr(FirstSeed + 601 + 700));
    Expect(Debugger, 'LPrOld.PrOldInt', IntToStr(FirstSeed + 901));
    Expect(Debugger, 'LPrGenInt.PrGenValue', IntToStr(FirstSeed + 401));
    Expect(Debugger, 'LPrGenStr.PrGenValue', GenText);
    ExpectDeclined(Debugger, 'LPrHost.PrSecond');
    ExpectDeclined(Debugger, 'LPrHost.PrTwinValue');
    ExpectDeclined(Debugger, 'LPrQuiet.PrPublic');
    ExpectNoMismatch('locals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The two classes named TPrTwin: each object has the properties of its
///   own class. PrTwinValue reads a field of one name at two offsets,
///   PrTwinSecret a field that only the one class has.
/// </summary>
procedure TRsmPropertyTests.DoTestTwinsLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, [FirstFile, OtherFile, OtherFile],
    ['twin', 'other twin', 'other locals']);
  try
    WaitForMarker(Debugger, FirstFile, 'twin');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 3));
    Expect(Debugger, 'PrTwinValue', IntToStr(TwinSeed + 1));
    Expect(Debugger, 'Self.PrTwinValue', IntToStr(TwinSeed + 1));
    Expect(Debugger, 'PrTwinSecret', IntToStr(TwinSeed + 2));
    Expect(Debugger, 'Self.PrTwinSecret', IntToStr(TwinSeed + 2));
    // A getter of one name in both classes: that of the unit of the class.
    Expect(Debugger, 'PrTwinCalc', IntToStr(TwinSeed + 1 + 10000));
    ExpectNoMismatch('twin');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, OtherFile, 'other twin');
    Expect(Debugger, 'AAdd', IntToStr(OtherSeed + 20));
    Expect(Debugger, 'PrTwinValue', IntToStr(OtherTwinSeed + 2));
    Expect(Debugger, 'Self.PrTwinValue', IntToStr(OtherTwinSeed + 2));
    Expect(Debugger, 'PrTwinSecret', IntToStr(OtherTwinSeed + 3));
    Expect(Debugger, 'Self.PrTwinSecret', IntToStr(OtherTwinSeed + 3));
    Expect(Debugger, 'Self.PrTwinCalc', IntToStr(OtherTwinSeed + 2 + 20000));
    ExpectNoMismatch('other twin');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, OtherFile, 'other locals');
    Expect(Debugger, 'LProTwin.PrTwinValue', IntToStr(OtherTwinSeed + 2));
    Expect(Debugger, 'LProTwin.PrTwinSecret', IntToStr(OtherTwinSeed + 3));
    Expect(Debugger, 'LProTwin.PrTwinCalc', IntToStr(OtherTwinSeed + 2 + 20000));
    Expect(Debugger, 'LProBase.PrBaseHidden', IntToStr(OtherSeed + 1));
    // The object is a TPrBase: the virtual getter is the one it declares.
    Expect(Debugger, 'LProBase.PrBaseVirt', IntToStr(OtherSeed + 1 + 2000));
    ExpectDeclined(Debugger, 'LProBase.PrPublic');
    ExpectNoMismatch('other locals');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   The protected property of a generic class in its method: the line
///   pauses once for each instance, with the value of that instance.
/// </summary>
procedure TRsmPropertyTests.DoTestGenericLive(AUse64Bit, AUseTd32: Boolean);
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, [FirstFile], ['generic']);
  try
    WaitForMarker(Debugger, FirstFile, 'generic');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 4));
    Expect(Debugger, 'PrGenValue', IntToStr(FirstSeed + 401));
    Expect(Debugger, 'Self.PrGenValue', IntToStr(FirstSeed + 401));
    ExpectNoMismatch('generic of Integer');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'generic');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 5));
    Expect(Debugger, 'PrGenValue', GenText);
    Expect(Debugger, 'Self.PrGenValue', GenText);
    ExpectNoMismatch('generic of string');
  finally
    Debugger.Free;
  end;
end;

/// <summary>
///   A class whose parent is an instance of a generic class reads the
///   members of that parent in its properties: a field behind the field
///   of the type argument, that field itself, a getter and a virtual
///   getter. TPrGenChild has the generic class in its own unit,
///   TPrFarChild in the other one.
/// </summary>
procedure TRsmPropertyTests.DoTestGenericParentLive(AUse64Bit, AUseTd32: Boolean);
const
  KidInt = FirstSeed + 700 + 3;
  KidValue = FirstSeed + 702;
  FarInt = FirstSeed + 800 + 3;
  FarValue = FirstSeed + 802;
var
  Debugger: TDebugger;
begin
  Debugger := StartSession(AUse64Bit, AUseTd32, [FirstFile, FirstFile, FirstFile],
    ['generic child', 'far child', 'locals']);
  try
    WaitForMarker(Debugger, FirstFile, 'generic child');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 7));
    Expect(Debugger, 'PrGcField', IntToStr(KidInt));
    Expect(Debugger, 'Self.PrGcField', IntToStr(KidInt));
    Expect(Debugger, 'PrGcValue', IntToStr(KidValue));
    Expect(Debugger, 'PrGcCalc', IntToStr(KidInt + 6000));
    Expect(Debugger, 'Self.PrGcVirt', IntToStr(KidInt + 7000));
    ExpectNoMismatch('generic child');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'far child');
    Expect(Debugger, 'AAdd', IntToStr(FirstSeed + 8));
    Expect(Debugger, 'PrFcField', IntToStr(FarInt));
    Expect(Debugger, 'Self.PrFcField', IntToStr(FarInt));
    Expect(Debugger, 'PrFcValue', IntToStr(FarValue));
    Expect(Debugger, 'PrFcCalc', IntToStr(FarInt + 8000));
    Expect(Debugger, 'Self.PrFcVirt', IntToStr(FarInt + 9000));
    ExpectNoMismatch('far child');
    Debugger.ResumeExecution;

    WaitForMarker(Debugger, FirstFile, 'locals');
    Expect(Debugger, 'LPrGenKid.PrGcField', IntToStr(KidInt));
    Expect(Debugger, 'LPrGenKid.PrGcValue', IntToStr(KidValue));
    Expect(Debugger, 'LPrGenKid.PrGcCalc', IntToStr(KidInt + 6000));
    Expect(Debugger, 'LPrGenKid.PrGcVirt', IntToStr(KidInt + 7000));
    Expect(Debugger, 'LPrFarKid.PrFcField', IntToStr(FarInt));
    Expect(Debugger, 'LPrFarKid.PrFcValue', IntToStr(FarValue));
    Expect(Debugger, 'LPrFarKid.PrFcCalc', IntToStr(FarInt + 8000));
    Expect(Debugger, 'LPrFarKid.PrFcVirt', IntToStr(FarInt + 9000));
    // The instance of a generic record of the other unit: a field and a
    // getter, which is called with the address of the record.
    Expect(Debugger, 'LPrGenRec.PrGrValue', IntToStr(FirstSeed + 1002));
    Expect(Debugger, 'LPrGenRec.PrGrCalc', IntToStr(FirstSeed + 1003 + 3000));
    // A property with parameters, the default one or not.
    ExpectDeclined(Debugger, 'LPrHost.PrItems');
    ExpectDeclined(Debugger, 'LPrHost.PrNamed');
    ExpectNoMismatch('locals');
  finally
    Debugger.Free;
  end;
end;

procedure TRsmPropertyTests.TestPropertiesMatchTheSource32;
begin
  DoTestPropertiesMatchTheSource(False);
end;

procedure TRsmPropertyTests.TestOffsetsOfAccessors32;
begin
  DoTestOffsetsOfAccessors(False);
end;

procedure TRsmPropertyTests.TestGenericInstances32;
begin
  DoTestGenericInstances(False);
end;

procedure TRsmPropertyTests.TestThroughTheParents32;
begin
  DoTestThroughTheParents(False);
end;

procedure TRsmPropertyTests.TestEveryPropertyResolves32;
begin
  DoTestEveryPropertyResolves(False);
end;

procedure TRsmPropertyTests.TestHostLive32;
begin
  DoTestHostLive(False, True);
end;

procedure TRsmPropertyTests.TestHostLiveRsmOnly32;
begin
  DoTestHostLive(False, False);
end;

procedure TRsmPropertyTests.TestTwinsLive32;
begin
  DoTestTwinsLive(False, True);
end;

procedure TRsmPropertyTests.TestTwinsLiveRsmOnly32;
begin
  DoTestTwinsLive(False, False);
end;

procedure TRsmPropertyTests.TestGenericLive32;
begin
  DoTestGenericLive(False, True);
end;

procedure TRsmPropertyTests.TestGenericLiveRsmOnly32;
begin
  DoTestGenericLive(False, False);
end;

procedure TRsmPropertyTests.TestGenericParentLive32;
begin
  DoTestGenericParentLive(False, True);
end;

procedure TRsmPropertyTests.TestGenericParentLiveRsmOnly32;
begin
  DoTestGenericParentLive(False, False);
end;

{$IFDEF CPUX64}
procedure TRsmPropertyTests.TestPropertiesMatchTheSource64;
begin
  DoTestPropertiesMatchTheSource(True);
end;

procedure TRsmPropertyTests.TestOffsetsOfAccessors64;
begin
  DoTestOffsetsOfAccessors(True);
end;

procedure TRsmPropertyTests.TestGenericInstances64;
begin
  DoTestGenericInstances(True);
end;

procedure TRsmPropertyTests.TestThroughTheParents64;
begin
  DoTestThroughTheParents(True);
end;

procedure TRsmPropertyTests.TestEveryPropertyResolves64;
begin
  DoTestEveryPropertyResolves(True);
end;

procedure TRsmPropertyTests.TestHostLive64;
begin
  DoTestHostLive(True, True);
end;

procedure TRsmPropertyTests.TestHostLiveRsmOnly64;
begin
  DoTestHostLive(True, False);
end;

procedure TRsmPropertyTests.TestTwinsLive64;
begin
  DoTestTwinsLive(True, True);
end;

procedure TRsmPropertyTests.TestTwinsLiveRsmOnly64;
begin
  DoTestTwinsLive(True, False);
end;

procedure TRsmPropertyTests.TestGenericLive64;
begin
  DoTestGenericLive(True, True);
end;

procedure TRsmPropertyTests.TestGenericLiveRsmOnly64;
begin
  DoTestGenericLive(True, False);
end;

procedure TRsmPropertyTests.TestGenericParentLive64;
begin
  DoTestGenericParentLive(True, True);
end;

procedure TRsmPropertyTests.TestGenericParentLiveRsmOnly64;
begin
  DoTestGenericParentLive(True, False);
end;
{$ENDIF}


initialization
  TDUnitX.RegisterTestFixture(TRsmPropertyTests);

end.
