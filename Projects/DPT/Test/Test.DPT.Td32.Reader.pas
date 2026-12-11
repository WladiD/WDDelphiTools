// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Td32.Reader;

// Head-to-head: the TD32 reader (TTd32Reader, parsing the embedded
// FB09/FB0A CodeView stream in DebugTarget.exe) and the RSM reader
// (TRsmReader, parsing the <exe>.rsm sidecar) both resolve the nested
// record-member -> sub-record-TYPE edge, also where the sub-record type
// is declared in another unit. The RSM reader was long held unable to do
// that; it follows the type number of the field's $2C record through the
// import list of the record's unit (DPT.Rsm.Format.md §4.9).
//
// The edge under test, for each parent.field:
//   FindClassMember(parent, field, M) -> M.TypeIdx
//   FindStructByTypeIdx(M.TypeIdx)    -> Idx
//   Classes[Idx].Name                 = expected sub-record name
//
// Cases:
//   * SAME-UNIT:   TWithHeader.WhdrHeader -> TWhdrHeader
//   * CROSS-UNIT:  TXAdresse.Anschrift    -> TXAnschrift
//                  TComplexRec.CxR1       -> TCxRec1

interface

uses

  System.IOUtils,
  System.SysUtils,

  DUnitX.TestFramework,

  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Td32.Reader;

type

  /// <summary>
  ///   Result of CompareFieldStructTypes. A field is compared when the TD32
  ///   reader types it with a class or record and the names of both structs
  ///   are unique in the TD32 information.
  /// </summary>
  TFieldTypeCensus = record
    /// Fields compared.
    Edges      : Integer;
    /// The .rsm reader names the same struct.
    Agree      : Integer;
    /// The .rsm reader names another struct.
    Wrong      : Integer;
    /// The .rsm reader lists the member without a struct type.
    Untyped    : Integer;
    /// The .rsm reader has the struct, but not the member.
    Absent     : Integer;
    /// The .rsm reader does not have the struct.
    ClassAbsent: Integer;
    /// Left out for a name that is not unique.
    Skipped    : Integer;
    /// The first fields counted under Wrong, Untyped and ClassAbsent.
    Examples       : String;
    UntypedExamples: String;
    AbsentExamples : String;
    function Summary: String;
  end;

  [TestFixture]
  TTd32VsRsmCrossUnitEdgeTests = class
  private
    function ResolveTargetPath(const AExeName: String; AUse64Bit: Boolean): String;
  public
    [Test]
    procedure Td32AndRsmResolveCrossUnitMemberTypeEdge;
    [Test]
    procedure Td32StandaloneTdsResolvesSameMemberTypeEdges;
    [Test]
    procedure RsmFieldStructTypesAgreeWithTd32OnTheFixture;
  end;

function CompareFieldStructTypes(ARsm: TRsmReader; ATd32: TTd32Reader;
  AMaxExamples: Integer = 8): TFieldTypeCensus;

implementation

uses

  mormot.core.collections;

const
  // Floor of RsmFieldStructTypesAgreeWithTd32OnTheFixture: the Win32
  // fixture has a little over 400 fields that TD32 types with a class or
  // record whose name is unique in the file.
  FixtureEdgesFloor = 350;

function TFieldTypeCensus.Summary: String;
begin
  Result := Format('fields with a struct type by TD32 (unique names): %d; the .rsm reader agrees on %d, ' +
    'names another struct for %d, leaves %d untyped, lacks the member for %d and the struct for %d ' +
    '(%d more skipped for a non-unique name)',
    [Edges, Agree, Wrong, Untyped, Absent, ClassAbsent, Skipped]);
end;

/// <summary>
///   Compares the two readers on every field the TD32 information types
///   with a class or record: does the .rsm reader name the same struct for
///   it?
///   <para>The structs are matched by name. TD32 names a nested type
///   <c>Outer@Inner</c> and a type of a precompiled unit by its mangled
///   name <c>@Unit@Type</c>; the .rsm reader has <c>Outer.Inner</c> and
///   <c>Type</c>. A TD32 name therefore matches the .rsm name that equals
///   its last components. Only structs whose last component occurs once
///   in the TD32 information are compared: the .rsm reader keeps one
///   struct per name, so it cannot be asked for one of several.</para>
/// </summary>
function CompareFieldStructTypes(ARsm: TRsmReader; ATd32: TTd32Reader;
  AMaxExamples: Integer): TFieldTypeCensus;
var
  Cls       : TTd32ClassInfo;
  I         : Integer;
  LeafCount : IKeyValue<String, Integer>;
  M         : Integer;
  Member    : TRsmClassMember;
  OwnerIdx  : Integer;
  RsmByType : IKeyValue<UInt32, Integer>;
  RsmIdx    : Integer;
  Seen      : Integer;
  TargetIdx : Integer;
  TargetName: String;
  TdsByType : IKeyValue<UInt32, Integer>;

  function Leaf(const ATd32Name: String): String;
  begin
    Result := LowerCase(ATd32Name.Substring(ATd32Name.LastIndexOf('@') + 1));
  end;

  // The .rsm struct a TD32 name stands for: the longest run of its last
  // components the reader knows.
  function FindRsmStruct(const ATd32Name: String): Integer;
  var
    K    : Integer;
    Parts: TArray<String>;
  begin
    Parts := ATd32Name.Split(['@'], TStringSplitOptions.ExcludeEmpty);
    for K := 0 to High(Parts) do
    begin
      Result := ARsm.FindClassByName(String.Join('.', Parts, K, Length(Parts) - K));
      if Result >= 0 then Exit;
    end;
    Result := -1;
  end;

  function SameStruct(const ARsmName, ATd32Name: String): Boolean;
  begin
    Result := ('@' + LowerCase(ATd32Name)).EndsWith('@' + LowerCase(ARsmName).Replace('.', '@'));
  end;

  procedure AddExample(var AList: String; ACount: Integer; const AText: String);
  begin
    if ACount <= AMaxExamples then
      AList := AList + ' ' + AText + ';';
  end;

begin
  Result := Default(TFieldTypeCensus);
  // Both readers find a struct by its TypeIdx with a linear search; asked
  // for every member of a large file that is quadratic. The first struct
  // with a TypeIdx wins, as in their FindStructByTypeIdx.
  TdsByType := Collections.NewPlainKeyValue<UInt32, Integer>;
  LeafCount := Collections.NewPlainKeyValue<String, Integer>;
  for I := 0 to ATd32.Classes.Count - 1 do
  begin
    if not TdsByType.ContainsKey(ATd32.Classes[I].TypeIdx) then
      TdsByType[ATd32.Classes[I].TypeIdx] := I;
    if not LeafCount.TryGetValue(Leaf(ATd32.Classes[I].Name), Seen) then
      Seen := 0;
    LeafCount[Leaf(ATd32.Classes[I].Name)] := Seen + 1;
  end;
  RsmByType := Collections.NewPlainKeyValue<UInt32, Integer>;
  for I := 0 to ARsm.Classes.Count - 1 do
    if not RsmByType.ContainsKey(ARsm.Classes[I].TypeIdx) then
      RsmByType[ARsm.Classes[I].TypeIdx] := I;

  for I := 0 to ATd32.Classes.Count - 1 do
  begin
    Cls := ATd32.Classes[I];
    if Cls.Members = nil then Continue;
    OwnerIdx := -2;
    for M := 0 to Cls.Members.Count - 1 do
    begin
      if not TdsByType.TryGetValue(Cls.Members[M].TypeIdx, TargetIdx) then Continue;
      TargetName := ATd32.Classes[TargetIdx].Name;
      if (LeafCount[Leaf(Cls.Name)] <> 1) or (LeafCount[Leaf(TargetName)] <> 1) then
      begin
        Inc(Result.Skipped);
        Continue;
      end;
      Inc(Result.Edges);
      if OwnerIdx = -2 then
        OwnerIdx := FindRsmStruct(Cls.Name);
      if OwnerIdx < 0 then
      begin
        Inc(Result.ClassAbsent);
        AddExample(Result.AbsentExamples, Result.ClassAbsent, Cls.Name);
      end
      else if not ARsm.FindClassMember(ARsm.Classes[OwnerIdx].Name, Cls.Members[M].Name, Member) then
        Inc(Result.Absent)
      else
      begin
        if (Member.TypeIdx = 0) or not RsmByType.TryGetValue(Member.TypeIdx, RsmIdx) then
          RsmIdx := -1;
        if RsmIdx < 0 then
        begin
          Inc(Result.Untyped);
          AddExample(Result.UntypedExamples, Result.Untyped,
            Format('%s.%s: %s', [Cls.Name, Cls.Members[M].Name, TargetName]));
        end
        else if SameStruct(ARsm.Classes[RsmIdx].Name, TargetName) then
          Inc(Result.Agree)
        else
        begin
          Inc(Result.Wrong);
          AddExample(Result.Examples, Result.Wrong, Format('%s.%s: %s, TD32 %s',
            [Cls.Name, Cls.Members[M].Name, ARsm.Classes[RsmIdx].Name, TargetName]));
        end;
      end;
    end;
  end;
end;

function TTd32VsRsmCrossUnitEdgeTests.ResolveTargetPath(const AExeName: String;
  AUse64Bit: Boolean): String;
// Mirrors the helper used by Test.DPT.Rsm.Reader / Test.DPT.Debugger:
// try the repo-root-relative path first, then the cwd-relative one.
var
  Sub: String;
begin
  if AUse64Bit then
    Sub := 'Win64'
  else
    Sub := 'Win32';
  Result := ExpandFileName('Projects\DPT\Test\' + Sub + '\' + AExeName);
  if not TFile.Exists(Result) then
    Result := ExpandFileName(Sub + '\' + AExeName);
end;

procedure TTd32VsRsmCrossUnitEdgeTests.Td32AndRsmResolveCrossUnitMemberTypeEdge;
var
  ExePath  : String;
  Td32     : TTd32Reader;
  Rsm      : TRsmReader;

  // Resolves parent.field -> sub-record name via the TD32 reader, logging
  // the raw TypeIdx and resolved name so a RED case is self-explanatory.
  function Td32Resolves(const AParent, AField, AExpected: String): Boolean;
  var
    M  : TTd32ClassMember;
    Idx: Integer;
    ResolvedName: String;
  begin
    Result := False;
    ResolvedName := '<unresolved>';
    if not Td32.FindClassMember(AParent, AField, M) then
    begin
      System.Writeln(Format(
        'TD32  %s.%s : FindClassMember FAILED (member not found)',
        [AParent, AField]));
      Exit;
    end;
    Idx := Td32.FindStructByTypeIdx(M.TypeIdx);
    if Idx >= 0 then
      ResolvedName := Td32.Classes[Idx].Name;
    Result := (Idx >= 0) and SameText(ResolvedName, AExpected);
    System.Writeln(Format(
      'TD32  %s.%s -> M.TypeIdx=$%x  FindStructByTypeIdx=%d  name="%s"  (expected "%s")  => %s',
      [AParent, AField, M.TypeIdx, Idx, ResolvedName, AExpected,
       BoolToStr(Result, True)]));
  end;

  // Same probe through the RSM reader. Returns whether RSM resolved the
  // edge; logs the raw M.TypeIdx / resolved name either way.
  function RsmResolves(const AParent, AField, AExpected: String): Boolean;
  var
    M  : TRsmClassMember;
    Idx: Integer;
    ResolvedName: String;
  begin
    Result := False;
    ResolvedName := '<unresolved>';
    if not Rsm.FindClassMember(AParent, AField, M) then
    begin
      System.Writeln(Format(
        'RSM   %s.%s : FindClassMember FAILED (member not found)',
        [AParent, AField]));
      Exit;
    end;
    Idx := Rsm.FindStructByTypeIdx(M.TypeIdx);
    if Idx >= 0 then
      ResolvedName := Rsm.Classes[Idx].Name;
    Result := (Idx >= 0) and SameText(ResolvedName, AExpected);
    System.Writeln(Format(
      'RSM   %s.%s -> M.TypeIdx=$%x  FindStructByTypeIdx=%d  name="%s"  (expected "%s")  => %s',
      [AParent, AField, M.TypeIdx, Idx, ResolvedName, AExpected,
       BoolToStr(Result, True)]));
  end;

begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  if not TFile.Exists(ExePath) then
  begin
    Assert.Pass('DebugTarget.exe fixture missing (' + ExePath +
      '); skipping TD32-vs-RSM cross-unit edge test.');
    Exit;
  end;

  Td32 := TTd32Reader.Create;
  Rsm  := TRsmReader.Create;
  try
    Td32.LoadFromFile(ExePath);
    Rsm.LoadFromFile(ExePath);

    Assert.IsTrue(Td32.Classes.Count > 0,
      'TD32 reader extracted no structured types from the embedded CodeView stream');

    // --- SAME-UNIT sanity: both readers should resolve this. ---
    Assert.IsTrue(Td32Resolves('TWithHeader', 'WhdrHeader', 'TWhdrHeader'),
      'TD32 must resolve same-unit TWithHeader.WhdrHeader -> TWhdrHeader');

    // --- CROSS-UNIT: the sub-record type is declared in another unit. ---
    Assert.IsTrue(Td32Resolves('TXAdresse', 'Anschrift', 'TXAnschrift'),
      'TD32 must resolve cross-unit TXAdresse.Anschrift -> TXAnschrift');
    Assert.IsTrue(Td32Resolves('TComplexRec', 'CxR1', 'TCxRec1'),
      'TD32 must resolve cross-unit TComplexRec.CxR1 -> TCxRec1');

    // --- Head-to-head: the RSM reader resolves the same edges. ---
    // The type number of a field's $2C record counts through the types
    // of the record's unit; followed through that unit's import list it
    // names the declaring unit of the sub-record type (Format.md §4.9).
    // These edges were long held to be absent from the .rsm.
    Assert.IsTrue(RsmResolves('TWithHeader', 'WhdrHeader', 'TWhdrHeader'),
      'RSM must resolve same-unit TWithHeader.WhdrHeader -> TWhdrHeader');
    Assert.IsTrue(RsmResolves('TXAdresse', 'Anschrift', 'TXAnschrift'),
      'RSM must resolve cross-unit TXAdresse.Anschrift -> TXAnschrift');
    Assert.IsTrue(RsmResolves('TComplexRec', 'CxR1', 'TCxRec1'),
      'RSM must resolve cross-unit TComplexRec.CxR1 -> TCxRec1');
  finally
    Rsm.Free;
    Td32.Free;
  end;
end;

procedure TTd32VsRsmCrossUnitEdgeTests.Td32StandaloneTdsResolvesSameMemberTypeEdges;
// Proves the DETACHABLE .tds path: dcc32's -VT detaches the TD32 CodeView
// stream into a standalone <project>.tds (FB09/FB0A at offset 0), leaving a
// lean EXE. The SAME member -> sub-record TYPE resolution must work when the
// reader loads that separate file via LoadFromTdsFile, not the embedded TD32.
var
  TdsPath: String;
  Td32   : TTd32Reader;

  // Resolves parent.field -> sub-record name via the TD32 reader loaded from
  // the standalone .tds; logs the raw TypeIdx + resolved name (raw evidence).
  function Td32Resolves(const AParent, AField, AExpected: String): Boolean;
  var
    M  : TTd32ClassMember;
    Idx: Integer;
    ResolvedName: String;
  begin
    Result := False;
    ResolvedName := '<unresolved>';
    if not Td32.FindClassMember(AParent, AField, M) then
    begin
      System.Writeln(Format(
        'TDS   %s.%s : FindClassMember FAILED (member not found)',
        [AParent, AField]));
      Exit;
    end;
    Idx := Td32.FindStructByTypeIdx(M.TypeIdx);
    if Idx >= 0 then
      ResolvedName := Td32.Classes[Idx].Name;
    Result := (Idx >= 0) and SameText(ResolvedName, AExpected);
    System.Writeln(Format(
      'TDS   %s.%s -> M.TypeIdx=$%x  FindStructByTypeIdx=%d  name="%s"  (expected "%s")  => %s',
      [AParent, AField, M.TypeIdx, Idx, ResolvedName, AExpected,
       BoolToStr(Result, True)]));
  end;

begin
  TdsPath := ChangeFileExt(ResolveTargetPath('DebugTarget.exe', False), '.tds');
  if not TFile.Exists(TdsPath) then
  begin
    Assert.Pass('DebugTarget.tds fixture missing (' + TdsPath +
      '); build DebugTarget with dcc32 -VT to emit it. Skipping standalone-TDS test.');
    Exit;
  end;

  Td32 := TTd32Reader.Create;
  try
    Td32.LoadFromTdsFile(TdsPath);

    Assert.IsTrue(Td32.Classes.Count > 0,
      'TD32 reader extracted no structured types from the standalone .tds');

    // SAME-UNIT control + the two CROSS-UNIT edges, exactly as the embedded
    // path proves them — but now sourced from the detached .tds file.
    Assert.IsTrue(Td32Resolves('TWithHeader', 'WhdrHeader', 'TWhdrHeader'),
      'TDS must resolve same-unit TWithHeader.WhdrHeader -> TWhdrHeader');
    Assert.IsTrue(Td32Resolves('TXAdresse', 'Anschrift', 'TXAnschrift'),
      'TDS must resolve cross-unit TXAdresse.Anschrift -> TXAnschrift');
    Assert.IsTrue(Td32Resolves('TComplexRec', 'CxR1', 'TCxRec1'),
      'TDS must resolve cross-unit TComplexRec.CxR1 -> TCxRec1');
  finally
    Td32.Free;
  end;
end;

/// <summary>
///   The whole fixture instead of three named edges: every field the TD32
///   information of DebugTarget.exe types with a class or record is asked
///   of the .rsm reader. Both files come from the same build, so the
///   reader must name the same struct for every one of them: none typed
///   with another struct, none left untyped.
/// </summary>
procedure TTd32VsRsmCrossUnitEdgeTests.RsmFieldStructTypesAgreeWithTd32OnTheFixture;
var
  Census : TFieldTypeCensus;
  ExePath: String;
  Rsm    : TRsmReader;
  Td32   : TTd32Reader;
begin
  ExePath := ResolveTargetPath('DebugTarget.exe', False);
  if not TFile.Exists(ExePath) then
  begin
    Assert.Pass('DebugTarget.exe fixture missing (' + ExePath + ')');
    Exit;
  end;
  Td32 := TTd32Reader.Create;
  Rsm := TRsmReader.Create;
  try
    Td32.LoadFromFile(ExePath);
    Rsm.LoadFromFile(ExePath);
    Assert.IsTrue(Td32.Classes.Count > 0, 'no structs in the TD32 information of ' + ExePath);
    Census := CompareFieldStructTypes(Rsm, Td32);
    System.Writeln('  ' + Census.Summary);
    if Census.Examples <> '' then
      System.Writeln('  other struct:' + Census.Examples);
    if Census.UntypedExamples <> '' then
      System.Writeln('  untyped:' + Census.UntypedExamples);
    if Census.AbsentExamples <> '' then
      System.Writeln('  struct not listed:' + Census.AbsentExamples);
    Assert.IsTrue(Census.Edges > FixtureEdgesFloor, Format('only %d fields to compare', [Census.Edges]));
    Assert.AreEqual(0, Census.Wrong, 'fields typed with another struct than TD32 names:' + Census.Examples);
    Assert.AreEqual(0, Census.Untyped, 'fields TD32 types with a struct and the reader leaves untyped:' +
      Census.UntypedExamples);
  finally
    Rsm.Free;
    Td32.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTd32VsRsmCrossUnitEdgeTests);

end.
