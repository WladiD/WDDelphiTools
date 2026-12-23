// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.LocalsReader;

// Tests for the RSM (CSH7) symbol container produced by the Delphi
// linker option -VR. The reader is the only debug-info parser the
// project ships -- TD32 has been removed -- so these tests carry the
// full coverage of procedures, locals, classes and records that the
// higher layers (debugger, evaluator) rely on.

interface

uses

  System.IOUtils,
  System.SysUtils,

  DUnitX.TestFramework,
  mormot.core.collections,

  DPT.Rsm.Model,
  DPT.Rsm.Reader;

type

  [TestFixture]
  TRsmReaderLegacyTests = class
  private
    function ResolveRsmPath(AUse64Bit: Boolean): String;
    function ResolveExePath(AUse64Bit: Boolean): String;
    procedure DoTestParsesProcedures(AUse64Bit: Boolean);
    procedure DoTestParsesLocalsForLocalsProcedure(AUse64Bit: Boolean);
    procedure DoTestParsesClassMembers(AUse64Bit: Boolean);
    procedure DoTestParsesRecordMembers(AUse64Bit: Boolean);
    procedure DoTestRecordTypeIdxRoundTrip(AUse64Bit: Boolean);
    procedure DoTestClassFieldTypeIdxLinking(AUse64Bit: Boolean);
    procedure DoTestLocalsHaveDistinctOffsets(AUse64Bit: Boolean);
    procedure DoTestFindProcByName(AUse64Bit: Boolean);
    procedure DoTestFindProcContaining(AUse64Bit: Boolean);
    procedure DoTestDiscoversDerivedClass(AUse64Bit: Boolean);
    procedure DoTestDerivedInheritsBaseFields(AUse64Bit: Boolean);
    procedure DoTestDeepDerivedInheritsAllAncestors(AUse64Bit: Boolean);
    procedure DoTestNonComponentRtlInheritance(AUse64Bit: Boolean);
    procedure DoTestEdgeCaseLocalsAllDecoded(AUse64Bit: Boolean);
    procedure DoTestOpenArrayParamRecognized(AUse64Bit: Boolean);
    procedure DoTestSelfTypeIdxResolvesInCleanRegime(AUse64Bit: Boolean);
    procedure DoTestInlineVarLocalsDecoded(AUse64Bit: Boolean);
    procedure DoTestInlineVarWideOffsetMonotonic(AUse64Bit: Boolean);
    procedure DoTestNonTPrefixClassDiscovered(AUse64Bit: Boolean);
    procedure DoTestGuidLocalNotEnum(AUse64Bit: Boolean);
  public
    [Test]
    procedure TestRsmFilePresent;
    [Test]
    procedure TestRsmStartsWithCsh7Magic;
    [Test]
    procedure TestLoadFromMissingFileLeavesEmpty;
    [Test]
    procedure TestLoadFromBytesWithoutSignatureLeavesEmpty;
    [Test]
    procedure TestParsesProcedures32;
    [Test]
    procedure TestParsesLocalsForLocalsProcedure32;
    [Test]
    procedure TestLocalsHaveDistinctOffsets32;
    [Test]
    procedure TestFindProcByName32;
    [Test]
    procedure TestFindProcContaining32;
    [Test]
    procedure TestParsesClassMembers32;
    [Test]
    procedure TestParsesRecordMembers32;
    [Test]
    procedure TestRecordTypeIdxRoundTrip32;
    [Test]
    procedure TestClassFieldTypeIdxLinking32;
    [Test]
    procedure TestDiscoversDerivedClass32;
    [Test]
    procedure TestDerivedInheritsBaseFields32;
    [Test]
    procedure TestDeepDerivedInheritsAllAncestors32;
    [Test]
    procedure TestNonComponentRtlInheritance32;
    [Test]
    procedure TestEdgeCaseLocalsAllDecoded32;
    [Test]
    procedure TestOpenArrayParamRecognized32;
    [Test]
    procedure TestFindGlobalTypeIdx32;
    /// §6.30 PIN. Delphi inline-declared vars ("var X := expr;" in a
    /// proc body) emit $20 LOCAL records with the $66 $00 $01 $04 body
    /// anchor (vs classic $66 $00 $00), shifting the BPRel offset byte
    /// right by one and using a 1- or 2-byte type ref. The pre-fix
    /// decoder mis-read every inline-var offset (~128x too large, or
    /// the synthesized fallback), which made "evaluate V.FExpectedTenantId"
    /// fail on Test.Lib.CTestJwksValidator.Validate_Success because V's
    /// own slot offset was garbage. These pin the decode against the
    /// InlineVarLocalsProcedure / InlineVarManyIntsProcedure fixtures and
    /// guard the classic form (LocalA/B/C) from regressing.
    [Test]
    procedure TestInlineVarLocalsDecoded32;
    [Test]
    procedure TestInlineVarWideOffsetMonotonic32;
    /// §6.31 PIN. StructDiscoverer's hot-loop name gate used to require a
    /// 'T' first character, so 'C'-prefixed classes (Test.Lib's
    /// CJwksValidator / CTestJwksValidator naming) were never discovered
    /// and every "evaluate Obj.FField" on them failed. Pins that the
    /// non-T fixture class CNonTPrefixHost is discovered with its fields.
    [Test]
    procedure TestNonTPrefixClassDiscovered32;
    /// The type number in the record of Self is the class's index among
    /// the types of its unit, and the class's `$2A` registry entry carries
    /// the same number (DPT.Rsm.Format.md §4.17 "Type index"). For a class
    /// the program declares itself the registry reader gets that number
    /// right, so:
    ///   * Self.TypeIdx EQUALS FindTypeIdByName(<class>);
    ///   * FindClassIdxByRsmTypeId(Self.TypeIdx) resolves to the CORRECT
    ///     class; and
    ///   * it is the same in every method (TPropHost.Create and
    ///     TPropHost.GetCalcInt share one Self id).
    /// The number is per unit, so the lookup by number is only safe
    /// inside one unit; and for a class a unit exports the registry reader
    /// takes four other bytes for the number (§6.63; the TFW counterpart
    /// is Test.DPT.Rsm.Taifun.TestTfwSelfTypeIdxIsUnitTypeIndexOfItsClass).
    /// The proc-name split (Self : <class-before-last-dot>) works without
    /// either and is asserted here too. (Was the "§6.27 clean regime" pin.)
    [Test]
    procedure TestSelfTypeIdxResolvesInCleanRegime32;
    {$IFDEF CPUX64}
    [Test]
    procedure TestSelfTypeIdxResolvesInCleanRegime64;
    {$ENDIF}
    /// §6.15 PIN, per unit. The field <c>TThPriHost.FThreadPriority</c>
    /// carries the type index of its field record in the numbering of the
    /// program; followed to the declaring RTL unit, that index is
    /// TThreadPriority and its ordinals resolve to the element names. The
    /// field's NAME plays no part (the former F-prefix bridge is gone).
    [Test]
    procedure TestThreadPriorityFieldResolvesByUnit32;
    /// The properties of the class TPropHost of the main program, as its
    /// type definition declares them (DPT.Rsm.Format.md §4.16):
    /// <list type="bullet">
    ///   <item><c>PlainProp</c> reads the field <c>FPlainInt</c> and
    ///     stands at its offset;</item>
    ///   <item><c>CalcProp</c> reads the method <c>GetCalcInt</c> and
    ///     names no field;</item>
    ///   <item><c>Greeting</c> reads the method <c>GetGreeting</c> and
    ///     has the type string.</item>
    /// </list>
    [Test]
    procedure TestClassPropertiesFieldAndGetterBacked32;
    /// A record declares properties like a class: <c>TPropRec</c> has
    /// <c>RecPlainProp</c>, read from the field <c>FRecPlain</c>,
    /// <c>RecCalcProp</c>, read from a method, and <c>RecLabel</c>, a
    /// string read from a method. The getters are found as routines of
    /// the record (FindMethodProc), which has no unit of its own.
    [Test]
    procedure TestRecordProperties32;
    /// A property that reads a method names the method and the type that
    /// declares it: <c>CalcProp</c> has <c>GetCalcInt</c> of
    /// <c>TPropHost</c>, <c>Greeting</c> has <c>GetGreeting</c>. A
    /// property that reads a field names no method.
    [Test]
    procedure TestPropertyGetterNameRecovered32;
    /// §6.47 PIN. A <c>TGUID</c> stack local (an RTL packed record) must
    /// NOT have its <c>$20</c>-encoded local TypeIdx classified as an enum
    /// (<see cref="TRsmReader.ClassifyEnumTypeIndex"/> in the numbering of
    /// the routine's unit). The live <c>evaluate G</c> once auto-typed the
    /// whole-name local as <c>enum: &lt;unknown&gt; (16)</c> because a
    /// file-wide id table answered "enum" for the local's index. Pins that
    /// <c>GuidLocal</c>'s TypeIdx is no enumeration.
    [Test]
    procedure TestGuidLocalNotEnum32;
    {$IFDEF CPUX64}
    [Test]
    procedure TestGuidLocalNotEnum64;
    [Test]
    procedure TestClassFieldTypeIdxLinking64;
    {$ENDIF}
    {$IFDEF CPUX64}
    [Test]
    procedure TestParsesProcedures64;
    [Test]
    procedure TestParsesLocalsForLocalsProcedure64;
    [Test]
    procedure TestLocalsHaveDistinctOffsets64;
    [Test]
    procedure TestFindProcByName64;
    [Test]
    procedure TestFindProcContaining64;
    [Test]
    procedure TestWin64ProcBoundaryNoOffByOne64;
    [Test]
    procedure TestParsesClassMembers64;
    [Test]
    procedure TestParsesRecordMembers64;
    [Test]
    procedure TestRecordTypeIdxRoundTrip64;
    [Test]
    procedure TestDiscoversDerivedClass64;
    [Test]
    procedure TestDerivedInheritsBaseFields64;
    [Test]
    procedure TestEdgeCaseLocalsAllDecoded64;
    [Test]
    procedure TestOpenArrayParamRecognized64;
    [Test]
    procedure TestInlineVarLocalsDecoded64;
    [Test]
    procedure TestInlineVarWideOffsetMonotonic64;
    [Test]
    procedure TestNonTPrefixClassDiscovered64;
    {$ENDIF}
  end;

implementation

uses
  System.Classes;

function TRsmReaderLegacyTests.ResolveExePath(AUse64Bit: Boolean): String;
var
  Sub: String;
begin
  if AUse64Bit then
    Sub := 'Win64'
  else
    Sub := 'Win32';
  Result := ExpandFileName('Projects\DPT\Test\' + Sub + '\DebugTarget.exe');
  if not TFile.Exists(Result) then
    Result := ExpandFileName(Sub + '\DebugTarget.exe');
end;

function TRsmReaderLegacyTests.ResolveRsmPath(AUse64Bit: Boolean): String;
begin
  Result := ChangeFileExt(ResolveExePath(AUse64Bit), '.rsm');
end;

procedure TRsmReaderLegacyTests.TestRsmFilePresent;
var
  Path: String;
begin
  // The .rsm sidecar is produced when DebugTarget is built with -VR.
  // If this assertion fails, the build configuration has lost the -VR
  // flag (Test.DptDebugger.dproj prebuild event) and every other RSM
  // test will fail in obscure ways.
  Path := ResolveRsmPath(False);
  Assert.IsTrue(TFile.Exists(Path),
    'Win32 RSM fixture missing (build with -V -VR?): ' + Path);
  {$IFDEF CPUX64}
  Path := ResolveRsmPath(True);
  Assert.IsTrue(TFile.Exists(Path),
    'Win64 RSM fixture missing (build with -V -VR?): ' + Path);
  {$ENDIF}
end;

procedure TRsmReaderLegacyTests.TestRsmStartsWithCsh7Magic;
var
  FS  : TFileStream;
  Buf : array[0..3] of Byte;
  Path: String;
begin
  Path := ResolveRsmPath(False);
  FS := TFileStream.Create(Path, fmOpenRead or fmShareDenyWrite);
  try
    Assert.IsTrue(FS.Size >= 4, 'RSM smaller than 4 bytes: ' + Path);
    FS.ReadBuffer(Buf, 4);
  finally
    FS.Free;
  end;
  Assert.AreEqual(Integer($43), Integer(Buf[0]), 'RSM byte 0 must be ''C''');
  Assert.AreEqual(Integer($53), Integer(Buf[1]), 'RSM byte 1 must be ''S''');
  Assert.AreEqual(Integer($48), Integer(Buf[2]), 'RSM byte 2 must be ''H''');
  Assert.AreEqual(Integer($37), Integer(Buf[3]), 'RSM byte 3 must be ''7''');
end;

procedure TRsmReaderLegacyTests.TestLoadFromMissingFileLeavesEmpty;
var
  Reader: TRsmReader;
begin
  // Loading a non-existent EXE path must succeed silently (no .rsm
  // sidecar -> empty reader). The TD32 reader raises on a missing
  // file because it reads the EXE itself; the RSM reader skips
  // gracefully when the sidecar is absent.
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile('Z:\does-not-exist\nope.exe');
    Assert.IsTrue(Reader.Procs.Count = 0);
    Assert.IsTrue(Reader.Classes.Count = 0);
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestLoadFromBytesWithoutSignatureLeavesEmpty;
var
  Buf   : TBytes;
  Reader: TRsmReader;
begin
  SetLength(Buf, 1024);
  FillChar(Buf[0], Length(Buf), 0);
  Buf[0] := Ord('M');
  Buf[1] := Ord('Z');
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromBytes(Buf);
    Assert.IsTrue(Reader.Procs.Count = 0);
    Assert.IsTrue(Reader.Classes.Count = 0);
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestParsesProcedures(AUse64Bit: Boolean);
var
  Reader: TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Assert.IsTrue(Reader.Procs.Count > 0,
      'Reader must extract at least one procedure from the RSM');
    Assert.IsTrue(Reader.FindProcByName('LocalsProcedure') >= 0,
      'LocalsProcedure must be present in the parsed procs');
    Assert.IsTrue(Reader.FindProcByName('DeepProcedure') >= 0,
      'DeepProcedure must be present in the parsed procs');
    Assert.IsTrue(Reader.FindProcByName('TargetProcedure') >= 0,
      'TargetProcedure must be present in the parsed procs');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestParsesLocalsForLocalsProcedure(AUse64Bit: Boolean);
var
  Reader   : TRsmReader;
  ProcIdx  : Integer;
  Proc     : TRsmProc;
  HasA     : Boolean;
  HasB     : Boolean;
  HasC     : Boolean;
  I        : Integer;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('LocalsProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'LocalsProcedure not found');

    Proc := Reader.Procs[ProcIdx];
    Assert.IsTrue(Proc.Locals.Count >= 3,
      Format('Expected at least 3 locals in LocalsProcedure, got %d', [Proc.Locals.Count]));

    HasA := False; HasB := False; HasC := False;
    for I := 0 to Proc.Locals.Count - 1 do
    begin
      if SameText(Proc.Locals[I].Name, 'LocalA') then HasA := True;
      if SameText(Proc.Locals[I].Name, 'LocalB') then HasB := True;
      if SameText(Proc.Locals[I].Name, 'LocalC') then HasC := True;
    end;
    Assert.IsTrue(HasA, 'LocalA missing from LocalsProcedure locals');
    Assert.IsTrue(HasB, 'LocalB missing from LocalsProcedure locals');
    Assert.IsTrue(HasC, 'LocalC missing from LocalsProcedure locals');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestLocalsHaveDistinctOffsets(AUse64Bit: Boolean);
var
  Reader : TRsmReader;
  ProcIdx: Integer;
  Proc   : TRsmProc;
  Seen   : TArray<Int32>;
  I, J   : Integer;
  RealOffsets, SynthOffsets: Integer;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('LocalsProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'LocalsProcedure not found');
    Proc := Reader.Procs[ProcIdx];

    SetLength(Seen, 0);
    RealOffsets := 0;
    SynthOffsets := 0;
    for I := 0 to Proc.Locals.Count - 1 do
      if Pos('Local', Proc.Locals[I].Name) = 1 then
      begin
        for J := 0 to High(Seen) do
          Assert.AreNotEqual(Seen[J], Proc.Locals[I].BpOffset,
            Format('Two locals share BP offset %d', [Proc.Locals[I].BpOffset]));
        SetLength(Seen, Length(Seen) + 1);
        Seen[High(Seen)] := Proc.Locals[I].BpOffset;
        // Synthesized fallback values sit at -10000 and below; real
        // BPRel offsets fit in a few-hundred-bytes window around 0.
        if Proc.Locals[I].BpOffset <= -5000 then
          Inc(SynthOffsets)
        else
          Inc(RealOffsets);
      end;
    Assert.IsTrue(Length(Seen) >= 3,
      Format('Expected at least 3 LocalA/B/C entries, got %d', [Length(Seen)]));
    Assert.AreEqual(0, SynthOffsets,
      Format('LocalsProcedure has %d locals that fell back to a ' +
             'synthesized BpOffset; the decoder did not recognize ' +
             'their encoding (real=%d)',
        [SynthOffsets, RealOffsets]));
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestFindProcByName(AUse64Bit: Boolean);
var
  Reader: TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    Assert.IsTrue(Reader.FindProcByName('localsprocedure') >= 0,
      'FindProcByName must be case-insensitive');
    Assert.AreEqual(-1, Reader.FindProcByName('ThisProcedureDoesNotExist__xyz'),
      'Unknown name must return -1');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestParsesClassMembers(AUse64Bit: Boolean);
var
  Reader     : TRsmReader;
  Member     : TRsmClassMember;
  ExpectedPtr: UInt32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    Assert.IsTrue(Reader.FindClassByName('TInner') >= 0,
      'TInner class must be parsed from the RSM type stream');
    Assert.IsTrue(Reader.FindClassByName('TOuter') >= 0,
      'TOuter class must be parsed from the RSM type stream');

    if AUse64Bit then ExpectedPtr := 8 else ExpectedPtr := 4;

    Assert.IsTrue(Reader.FindClassMember('TInner', 'FInnerInt', Member),
      'TInner.FInnerInt must be parsed');
    Assert.AreEqual(ExpectedPtr, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TInner', 'FInnerStr', Member),
      'TInner.FInnerStr must be parsed');
    Assert.AreEqual(ExpectedPtr * 2, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TOuter', 'FOuterInt', Member));
    Assert.AreEqual(ExpectedPtr, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TOuter', 'FOuterInner', Member));
    Assert.AreEqual(ExpectedPtr * 2, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TOuter', 'FOuterStr', Member));
    Assert.AreEqual(ExpectedPtr * 3, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('touter', 'fouterint', Member),
      'FindClassMember must be case-insensitive');
    Assert.IsFalse(Reader.FindClassMember('TNoSuchClass', 'X', Member));
    Assert.IsFalse(Reader.FindClassMember('TInner', 'NoSuchField', Member));
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestParsesRecordMembers(AUse64Bit: Boolean);
var
  Reader  : TRsmReader;
  Member  : TRsmClassMember;
  PointIdx: Integer;
  RectIdx : Integer;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    PointIdx := Reader.FindClassByName('TPoint2D');
    RectIdx  := Reader.FindClassByName('TRect2D');
    Assert.IsTrue(PointIdx >= 0, 'TPoint2D record must be parsed');
    Assert.IsTrue(RectIdx  >= 0, 'TRect2D record must be parsed');

    Assert.IsTrue(Reader.Classes[PointIdx].Kind = skRecord,
      'TPoint2D must have Kind = skRecord');
    Assert.IsTrue(Reader.Classes[RectIdx].Kind = skRecord,
      'TRect2D must have Kind = skRecord');

    Assert.IsTrue(Reader.FindClassMember('TPoint2D', 'FX', Member));
    Assert.AreEqual(UInt32(0), Member.Offset);
    Assert.IsTrue(Reader.FindClassMember('TPoint2D', 'FY', Member));
    Assert.AreEqual(UInt32(4), Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TRect2D', 'FTopLeft', Member));
    Assert.AreEqual(UInt32(0), Member.Offset);
    Assert.IsTrue(Reader.FindClassMember('TRect2D', 'FBottomRight', Member));
    Assert.AreEqual(UInt32(8), Member.Offset);

    // TMixedRec stresses the offset decoder by mixing field widths in
    // a single record: Int (4) + Int64 (8) + string (pointer-sized).
    // Offsets must come from the byte stream, NOT from "total size /
    // field count" which would only happen to fit homogeneous records.
    Assert.IsTrue(Reader.FindClassByName('TMixedRec') >= 0,
      'TMixedRec record must be parsed');
    Assert.IsTrue(Reader.Classes[Reader.FindClassByName('TMixedRec')].Kind = skRecord,
      'TMixedRec must have Kind = skRecord');
    Assert.IsTrue(Reader.FindClassMember('TMixedRec', 'FMixedInt', Member),
      'TMixedRec.FMixedInt must be parsed');
    Assert.AreEqual(UInt32(0), Member.Offset, 'FMixedInt at offset 0');
    Assert.IsTrue(Reader.FindClassMember('TMixedRec', 'FMixedInt64', Member),
      'TMixedRec.FMixedInt64 must be parsed');
    // Empirically Delphi aligns Int64 to 8 bytes regardless of platform
    // when it follows a smaller field, so the offset is 8 on both archs.
    Assert.AreEqual(UInt32(8), Member.Offset,
      'FMixedInt64 must be 8-byte-aligned after the leading Integer');
    Assert.IsTrue(Reader.FindClassMember('TMixedRec', 'FMixedStr', Member),
      'TMixedRec.FMixedStr must be parsed');
    Assert.AreEqual(UInt32(16), Member.Offset,
      'FMixedStr lands at 16 (after Int + 4 padding + Int64)');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestRecordTypeIdxRoundTrip(AUse64Bit: Boolean);
var
  Reader  : TRsmReader;
  PointIdx: Integer;
  TypeIdx : UInt32;
  Member  : TRsmClassMember;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    PointIdx := Reader.FindClassByName('TPoint2D');
    Assert.IsTrue(PointIdx >= 0);
    TypeIdx := Reader.Classes[PointIdx].TypeIdx;
    Assert.IsTrue(TypeIdx <> 0,
      'TPoint2D must carry a non-zero RSM type-id for cross-reference');

    Assert.AreEqual(PointIdx, Reader.FindStructByTypeIdx(TypeIdx));

    Assert.IsTrue(Reader.FindStructMemberByTypeIdx(TypeIdx, 'FX', Member));
    Assert.AreEqual(UInt32(0), Member.Offset);
    Assert.IsTrue(Reader.FindStructMemberByTypeIdx(TypeIdx, 'FY', Member));
    Assert.AreEqual(UInt32(4), Member.Offset);

    Assert.IsFalse(Reader.FindStructMemberByTypeIdx($DEADBEEF, 'FX', Member));
    Assert.IsFalse(Reader.FindStructMemberByTypeIdx(TypeIdx, 'FNoSuchField', Member));
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestClassFieldTypeIdxLinking(AUse64Bit: Boolean);
var
  Reader        : TRsmReader;
  WithRecIdx    : Integer;
  Members       : IList<TRsmClassMember>;
  I             : Integer;
  FOriginTypeIdx: UInt32;
  FBoundsTypeIdx: UInt32;
  FPairTypeIdx  : UInt32;
  FNestedTypeIdx: UInt32;
  PointIdx      : Integer;
  RectIdx       : Integer;
  PairIdx       : Integer;
  InnerIdx      : Integer;
begin
  // After LinkMemberTypeIdsFromFormatA, every class field whose type
  // is itself a known class or record must have Member.TypeIdx set
  // to that type's surrogate. This is what removes the
  // size+name-heuristic dependency in EvaluateVariable's dotted walk.
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    WithRecIdx := Reader.FindClassByName('TWithRec');
    PointIdx   := Reader.FindClassByName('TPoint2D');
    RectIdx    := Reader.FindClassByName('TRect2D');
    PairIdx    := Reader.FindClassByName('TPair');
    InnerIdx   := Reader.FindClassByName('TInner');
    Assert.IsTrue(WithRecIdx >= 0);
    Assert.IsTrue(PointIdx   >= 0);
    Assert.IsTrue(RectIdx    >= 0);
    Assert.IsTrue(PairIdx    >= 0);
    Assert.IsTrue(InnerIdx   >= 0);

    FOriginTypeIdx := 0;
    FBoundsTypeIdx := 0;
    FPairTypeIdx   := 0;
    FNestedTypeIdx := 0;
    Members := Reader.Classes[WithRecIdx].Members;
    for I := 0 to Members.Count - 1 do
    begin
      if SameText(Members[I].Name, 'FOrigin')    then FOriginTypeIdx := Members[I].TypeIdx;
      if SameText(Members[I].Name, 'FBounds')    then FBoundsTypeIdx := Members[I].TypeIdx;
      if SameText(Members[I].Name, 'FPair')      then FPairTypeIdx   := Members[I].TypeIdx;
      if SameText(Members[I].Name, 'FNestedObj') then FNestedTypeIdx := Members[I].TypeIdx;
    end;

    // Each record-/class-typed field must now resolve back to the
    // declaring type via FindStructByTypeIdx.
    Assert.AreEqual(PointIdx, Reader.FindStructByTypeIdx(FOriginTypeIdx),
      'TWithRec.FOrigin must link to TPoint2D');
    Assert.AreEqual(RectIdx, Reader.FindStructByTypeIdx(FBoundsTypeIdx),
      'TWithRec.FBounds must link to TRect2D');
    Assert.AreEqual(PairIdx, Reader.FindStructByTypeIdx(FPairTypeIdx),
      'TWithRec.FPair must link to TPair');
    Assert.AreEqual(InnerIdx, Reader.FindStructByTypeIdx(FNestedTypeIdx),
      'TWithRec.FNestedObj must link to TInner');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestClassFieldTypeIdxLinking32;          begin DoTestClassFieldTypeIdxLinking(False);         end;
{$IFDEF CPUX64}
procedure TRsmReaderLegacyTests.TestClassFieldTypeIdxLinking64;          begin DoTestClassFieldTypeIdxLinking(True);          end;
{$ENDIF}

procedure TRsmReaderLegacyTests.TestParsesProcedures32;                 begin DoTestParsesProcedures(False);                 end;
procedure TRsmReaderLegacyTests.TestParsesLocalsForLocalsProcedure32;   begin DoTestParsesLocalsForLocalsProcedure(False);   end;
procedure TRsmReaderLegacyTests.TestLocalsHaveDistinctOffsets32;        begin DoTestLocalsHaveDistinctOffsets(False);        end;
procedure TRsmReaderLegacyTests.TestFindProcByName32;                   begin DoTestFindProcByName(False);                   end;
procedure TRsmReaderLegacyTests.TestParsesClassMembers32;               begin DoTestParsesClassMembers(False);               end;
procedure TRsmReaderLegacyTests.TestParsesRecordMembers32;              begin DoTestParsesRecordMembers(False);              end;
procedure TRsmReaderLegacyTests.TestRecordTypeIdxRoundTrip32;           begin DoTestRecordTypeIdxRoundTrip(False);           end;

procedure TRsmReaderLegacyTests.DoTestFindProcContaining(AUse64Bit: Boolean);
var
  Reader : TRsmReader;
  ProcIdx: Integer;
  Proc   : TRsmProc;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('LocalsProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'LocalsProcedure not found');
    Proc := Reader.Procs[ProcIdx];

    Assert.IsTrue(Proc.SegmentOffset > 0,
      'LocalsProcedure must have a decoded SegmentOffset (RSM-only, no map patch)');

    Assert.AreEqual(ProcIdx,
      Reader.FindProcContaining(Proc.SegmentOffset + Proc.Size div 2));
    Assert.AreEqual(ProcIdx,
      Reader.FindProcContaining(Proc.SegmentOffset));
    Assert.AreNotEqual(ProcIdx,
      Reader.FindProcContaining(Proc.SegmentOffset + Proc.Size));
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestFindProcContaining32;                begin DoTestFindProcContaining(False);               end;

procedure TRsmReaderLegacyTests.DoTestDiscoversDerivedClass(AUse64Bit: Boolean);
var
  Reader     : TRsmReader;
  Member     : TRsmClassMember;
  ExpectedPtr: UInt32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    Assert.IsTrue(Reader.FindClassByName('TDerived') >= 0,
      'TDerived must be discovered as a class');

    // Pointer width determines the slot the first own field sits in:
    // class instance layout is <VMT-ptr> followed by parent fields,
    // then own fields. TDerived inherits FInnerInt (offset Ptr) and
    // FInnerStr (offset Ptr*2), so its own fields start at Ptr*3.
    if AUse64Bit then ExpectedPtr := 8 else ExpectedPtr := 4;

    Assert.IsTrue(Reader.FindClassMember('TDerived', 'FDerivedExtra', Member),
      'TDerived.FDerivedExtra (own field) must be parsed');
    Assert.AreEqual(ExpectedPtr * 3, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TDerived', 'FDerivedLabel', Member),
      'TDerived.FDerivedLabel (own field) must be parsed');
    Assert.AreEqual(ExpectedPtr * 4, Member.Offset);
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestDerivedInheritsBaseFields(AUse64Bit: Boolean);
var
  Reader     : TRsmReader;
  Member     : TRsmClassMember;
  ExpectedPtr: UInt32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    if AUse64Bit then ExpectedPtr := 8 else ExpectedPtr := 4;

    // The inherited TInner fields must be reachable through the
    // derived class -- otherwise expressions like
    // GGlobalDerived.FInnerInt can't be evaluated.
    Assert.IsTrue(Reader.FindClassMember('TDerived', 'FInnerInt', Member),
      'TDerived must inherit FInnerInt from TInner');
    Assert.AreEqual(ExpectedPtr, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TDerived', 'FInnerStr', Member),
      'TDerived must inherit FInnerStr from TInner');
    Assert.AreEqual(ExpectedPtr * 2, Member.Offset);
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Multi-level inheritance walk. <c>TDeepDerived</c> -&gt;
///   <c>TDerived</c> -&gt; <c>TInner</c> means that
///   <c>FindClassMember('TDeepDerived', 'FInnerInt')</c> must traverse
///   two ancestor links. A single broken link in the middle of the
///   chain is enough to make resolution fail silently with the
///   offset-collision heuristic; testing each level pinpoints which
///   hop drops.
/// </summary>
procedure TRsmReaderLegacyTests.DoTestDeepDerivedInheritsAllAncestors(
  AUse64Bit: Boolean);
var
  Reader     : TRsmReader;
  Member     : TRsmClassMember;
  ExpectedPtr: UInt32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    if AUse64Bit then ExpectedPtr := 8 else ExpectedPtr := 4;

    // Own field of TDeepDerived: no walk required.
    Assert.IsTrue(Reader.FindClassMember('TDeepDerived', 'FDeepFlag', Member),
      'TDeepDerived.FDeepFlag (own field) must be parsed');
    Assert.AreEqual(ExpectedPtr * 5, Member.Offset);

    // One hop up to TDerived.
    Assert.IsTrue(Reader.FindClassMember('TDeepDerived', 'FDerivedExtra', Member),
      'TDeepDerived must inherit FDerivedExtra from TDerived (one hop up)');
    Assert.AreEqual(ExpectedPtr * 3, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TDeepDerived', 'FDerivedLabel', Member),
      'TDeepDerived must inherit FDerivedLabel from TDerived (one hop up)');
    Assert.AreEqual(ExpectedPtr * 4, Member.Offset);

    // Two hops up to TInner.
    Assert.IsTrue(Reader.FindClassMember('TDeepDerived', 'FInnerInt', Member),
      'TDeepDerived must inherit FInnerInt from TInner (two hops up)');
    Assert.AreEqual(ExpectedPtr, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('TDeepDerived', 'FInnerStr', Member),
      'TDeepDerived must inherit FInnerStr from TInner (two hops up)');
    Assert.AreEqual(ExpectedPtr * 2, Member.Offset);
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Verification probe for a non-TComponent RTL hierarchy:
///   <c>TStringList -> TStrings -> TPersistent -> TObject</c>.
///   Establishes how much of the fix is structurally general vs
///   how much is bounded by Delphi's RSM emission shape for a
///   specific hierarchy. Asserts what currently holds:
///   <list type="bullet">
///     <item><c>TStrings</c> is discovered as a class (proves the
///       8 KB forward-scan window in the discovery is general --
///       <c>TStrings</c> sits ~5.6 KB between its first name and
///       its trailer in this binary, and the previous 2 KB window
///       missed it entirely).</item>
///     <item><c>TStringList.FCount</c> (an own field) resolves --
///       the leaf class's field-scan window is wide enough.</item>
///   </list>
///   Does NOT assert
///   <c>TStringList.FUpdateCount via TStrings</c>: the RSM emits
///   <c>TStrings</c>'s field records in a region the per-class
///   backward scan cannot currently reach (the records sit BEFORE
///   the previous discovered class's anchor, which the
///   AMinStartOff cap excludes to prevent cross-class leakage).
///   Closed as a documented design limitation in
///   <c>DPT.Rsm.Format.md</c> §4.14 -- the cap is load-bearing
///   against cross-class leakage on tightly-packed sibling pairs,
///   and every investigated relaxation either over-collects on
///   DebugTarget fixtures or requires an offset source the $2C
///   body shape does not carry.
/// </summary>
procedure TRsmReaderLegacyTests.DoTestNonComponentRtlInheritance(
  AUse64Bit: Boolean);
var
  Reader   : TRsmReader;
  Member   : TRsmClassMember;
  StrIdx   : Integer;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    Assert.IsTrue(Reader.FindClassByName('TStringList') >= 0,
      'TStringList must be discovered as a class');
    StrIdx := Reader.FindClassByName('TStrings');
    Assert.IsTrue(StrIdx >= 0,
      'TStrings must be discovered as a class (general discovery, ' +
      'not TComponent-specific)');

    // TStringList's OWN fields (the ones whose records sit close
    // enough behind the class anchor) are reachable via the chain
    // walker. This validates that the same FindClassMember walker
    // works regardless of which RTL family the hierarchy comes
    // from.
    Assert.IsTrue(
      Reader.FindClassMember('TStringList', 'FCount', Member),
      'TStringList.FCount (own field) must resolve');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestEdgeCaseLocalsAllDecoded(AUse64Bit: Boolean);
// Exercises BPRel decoding against a deliberately diverse set of
// local types (Variant, IInterface, dynamic array, record, Double,
// Boolean, Char, set, pointer, class). Every such local must
// produce a decoded BpOffset within the plausible BP-relative
// window for that proc; if the decoder doesn't recognize an
// encoding form it falls back to a synthesized far-below-zero
// value, which this test fails on so the gap surfaces.
var
  Reader : TRsmReader;
  ProcIdx: Integer;
  Proc   : TRsmProc;
  I      : Integer;
  Synth  : Integer;
  Names  : String;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('EdgeCaseLocalsProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'EdgeCaseLocalsProcedure not found');
    Proc := Reader.Procs[ProcIdx];

    Assert.IsTrue(Proc.Locals.Count >= 5,
      Format('EdgeCaseLocalsProcedure should expose multiple locals; got %d',
        [Proc.Locals.Count]));

    Synth := 0;
    Names := '';
    for I := 0 to Proc.Locals.Count - 1 do
      if Pos('Local', Proc.Locals[I].Name) = 1 then
      begin
        if Proc.Locals[I].BpOffset <= -5000 then
        begin
          Inc(Synth);
          if Names <> '' then Names := Names + ', ';
          Names := Names + Proc.Locals[I].Name;
        end;
      end;
    Assert.AreEqual(0, Synth,
      Format('%d edge-case locals fell back to a synthesized BpOffset ' +
             '(unrecognized encoding): %s',
        [Synth, Names]));
  finally
    Reader.Free;
  end;
end;

/// <summary>
///   Asserts that an open-array parameter (declared in source as
///   <c>const AItems: array of string</c>) shows up in the proc's
///   Locals list as a register-passed entry rather than a missing
///   BP-relative slot.
/// </summary>
/// <remarks>
///   Open-array parameters live in CPU registers under Delphi's
///   default calling convention, not in the BP-relative stack
///   frame. The reader must therefore surface them via the
///   PARAM_TAG ($22) path and tag them as <c>lkRegister</c> with
///   the right <c>RegParamIdx</c>; otherwise the debugger silently
///   fails on a missing BpOffset when the agent asks for the
///   parameter value.
/// </remarks>
procedure TRsmReaderLegacyTests.DoTestOpenArrayParamRecognized(AUse64Bit: Boolean);
var
  Reader     : TRsmReader;
  ProcIdx, I : Integer;
  Proc       : TRsmProc;
  Found      : Boolean;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('OpenArrayStringProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'OpenArrayStringProcedure not found');
    Proc := Reader.Procs[ProcIdx];

    Found := False;
    for I := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[I].Name, 'AItems') then
      begin
        Found := True;
        Assert.IsTrue(Proc.Locals[I].Kind = lkRegister,
          'AItems must be flagged as a register parameter');
        Assert.AreEqual(Byte(0), Proc.Locals[I].RegParamIdx,
          'AItems is the first declared param, so RegParamIdx = 0');
      end;
    Assert.IsTrue(Found, 'AItems parameter missing from OpenArrayStringProcedure');
  finally
    Reader.Free;
  end;
end;

// §6.30 helper: find a named local's BPRel offset within a proc.
// Returns True + the offset, or False if the local is absent.
function TryGetLocalOffset(const AProc: TRsmProc; const AName: String;
  out AOffset: Int32): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to AProc.Locals.Count - 1 do
    if SameText(AProc.Locals[I].Name, AName) then
    begin
      AOffset := AProc.Locals[I].BpOffset;
      Exit(True);
    end;
end;

procedure TRsmReaderLegacyTests.DoTestInlineVarLocalsDecoded(AUse64Bit: Boolean);
// §6.30 PIN. InlineVarLocalsProcedure declares six inline vars covering
// every (type-width x offset-width) combo of the $66 $00 $01 $04 form:
//   LocalIVStr/IVInt/IVTail - 1-byte type, single-byte offset (near EBP)
//   LocalIVObj/IVRec        - 2-byte type, single-byte offset (near EBP)
//   LocalIVBig (512-byte arr)- 2-byte type, WIDE offset (far from EBP)
// Pre-fix, the decoder misfired these into the classic Shape-B wide
// path (~128x too large) or the synthesized fallback. We assert sane
// frame offsets; LocalIVBig must land well below the scalars (wide
// form), and the classic LocalsProcedure (LocalA/B/C) must still decode
// (leakage guard - the $66 $00 $00 path is untouched).
const
  IV: array[0..5] of String =
    ('LocalIVStr', 'LocalIVObj', 'LocalIVRec', 'LocalIVInt',
     'LocalIVTail', 'LocalIVBig');
var
  Reader  : TRsmReader;
  ProcIdx : Integer;
  Proc    : TRsmProc;
  I, J    : Integer;
  Ofs     : Int32;
  BigOfs  : Int32;
  Offsets : array[0..5] of Int32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('InlineVarLocalsProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'InlineVarLocalsProcedure not found');
    Proc := Reader.Procs[ProcIdx];

    for I := 0 to High(IV) do
    begin
      Assert.IsTrue(TryGetLocalOffset(Proc, IV[I], Ofs),
        Format('inline var %s missing from InlineVarLocalsProcedure', [IV[I]]));
      Offsets[I] := Ofs;
      // Sane BP-relative window: below EBP, not a ~128x misfire, not the
      // -10000-based synthesized fallback.
      Assert.IsTrue((Ofs < 0) and (Ofs > -4096),
        Format('inline var %s decoded to implausible BpOffset %d ' +
               '(pre-fix misfire or fallback)', [IV[I], Ofs]));
    end;
    // Distinct slots.
    for I := 0 to High(IV) do
      for J := I + 1 to High(IV) do
        Assert.AreNotEqual(Offsets[I], Offsets[J],
          Format('inline vars %s and %s share BpOffset %d',
            [IV[I], IV[J], Offsets[I]]));

    // LocalIVBig is the 512-byte array -> WIDE offset form, far below the
    // scalars (all of which sit within EBP-64). This specifically pins
    // the (2-byte type, wide offset) decode.
    Assert.IsTrue(TryGetLocalOffset(Proc, 'LocalIVBig', BigOfs), 'LocalIVBig missing');
    Assert.IsTrue(BigOfs < -100,
      Format('LocalIVBig (512-byte array) should use the wide offset form ' +
             'well below EBP; got %d', [BigOfs]));
    for I := 0 to High(IV) do
      if not SameText(IV[I], 'LocalIVBig') then
        Assert.IsTrue(Offsets[I] > BigOfs,
          Format('scalar inline var %s (%d) should sit above the array ' +
                 'LocalIVBig (%d)', [IV[I], Offsets[I], BigOfs]));

    // Leakage guard: the classic $66 $00 $00 form is untouched.
    ProcIdx := Reader.FindProcByName('LocalsProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'LocalsProcedure not found');
    Proc := Reader.Procs[ProcIdx];
    Assert.IsTrue(TryGetLocalOffset(Proc, 'LocalA', Ofs) and (Ofs < 0) and (Ofs > -4096),
      Format('classic LocalA regressed: %d', [Ofs]));
    Assert.IsTrue(TryGetLocalOffset(Proc, 'LocalB', Ofs) and (Ofs < 0) and (Ofs > -4096),
      Format('classic LocalB regressed: %d', [Ofs]));
    Assert.IsTrue(TryGetLocalOffset(Proc, 'LocalC', Ofs) and (Ofs < 0) and (Ofs > -4096),
      Format('classic LocalC regressed: %d', [Ofs]));
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestInlineVarWideOffsetMonotonic(AUse64Bit: Boolean);
// §6.30 PIN (wide 1-byte-type form). InlineVarManyIntsProcedure declares
// 24 inline Integer vars in order; the compiler tiles them by -4 bytes.
// The trailing ones (IV17+) cross EBP-64, where a 1-byte primitive type
// pairs with the WIDE (LSB-continuation) offset form. A correct decode
// yields a strictly monotonic run with a CONSTANT step across the
// single->wide boundary; a broken wide decode breaks the step at IV17.
var
  Reader  : TRsmReader;
  ProcIdx : Integer;
  Proc    : TRsmProc;
  I       : Integer;
  Ofs     : Int32;
  Vals    : array[1..24] of Int32;
  Step    : Int32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('InlineVarManyIntsProcedure');
    Assert.IsTrue(ProcIdx >= 0, 'InlineVarManyIntsProcedure not found');
    Proc := Reader.Procs[ProcIdx];

    for I := 1 to 24 do
    begin
      Assert.IsTrue(TryGetLocalOffset(Proc, Format('IV%.2d', [I]), Ofs),
        Format('inline int IV%.2d missing', [I]));
      Vals[I] := Ofs;
      Assert.IsTrue((Ofs < 0) and (Ofs > -4096),
        Format('IV%.2d decoded to implausible BpOffset %d', [I, Ofs]));
    end;

    Step := Vals[2] - Vals[1];
    Assert.IsTrue((Step < 0) and (Step >= -16),
      Format('inline int slot step %d is not a sane scalar stride', [Step]));
    for I := 2 to 24 do
      Assert.AreEqual(Step, Vals[I] - Vals[I - 1],
        Format('IV%.2d breaks the constant -%d stride (got %d -> %d): the ' +
               'wide 1-byte-type offset form mis-decoded',
          [I, -Step, Vals[I - 1], Vals[I]]));
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestNonTPrefixClassDiscovered(AUse64Bit: Boolean);
// §6.31 PIN. CNonTPrefixHost is a 'C'-prefixed class (FNonTInt: Integer;
// FNonTStr: string; FNonTObj: TInner). Before the naming-convention
// crutch was removed, StructDiscoverer's hot-loop gate required the name
// to start with 'T', so this class was never discovered and field
// navigation failed. We assert the class is found and its fields resolve
// at the expected instance offsets (<VMT-ptr> then own fields). Leakage
// guard: a neighbouring 'T'-class (TInner) still resolves, i.e. the
// widened gate did not break the common path.
var
  Reader     : TRsmReader;
  Member     : TRsmClassMember;
  ExpectedPtr: UInt32;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    if AUse64Bit then ExpectedPtr := 8 else ExpectedPtr := 4;

    Assert.IsTrue(Reader.FindClassByName('CNonTPrefixHost') >= 0,
      'CNonTPrefixHost (C-prefixed) must be discovered now the T-only ' +
      'name gate is gone');

    Assert.IsTrue(Reader.FindClassMember('CNonTPrefixHost', 'FNonTInt', Member),
      'CNonTPrefixHost.FNonTInt must be parsed');
    Assert.AreEqual<UInt32>(ExpectedPtr * 1, Member.Offset,
      'FNonTInt is the first own field, right after the VMT pointer');

    Assert.IsTrue(Reader.FindClassMember('CNonTPrefixHost', 'FNonTStr', Member),
      'CNonTPrefixHost.FNonTStr must be parsed');
    Assert.AreEqual<UInt32>(ExpectedPtr * 2, Member.Offset);

    Assert.IsTrue(Reader.FindClassMember('CNonTPrefixHost', 'FNonTObj', Member),
      'CNonTPrefixHost.FNonTObj must be parsed');
    Assert.AreEqual<UInt32>(ExpectedPtr * 3, Member.Offset);

    // Leakage guard: the common 'T'-prefixed path is unaffected.
    Assert.IsTrue(Reader.FindClassByName('TInner') >= 0,
      'TInner (T-prefixed) must still be discovered after the gate widened');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.DoTestGuidLocalNotEnum(AUse64Bit: Boolean);
var
  Reader     : TRsmReader;
  ProcIdx, I : Integer;
  Proc       : TRsmProc;
  GuidTypeIdx: UInt32;
  Found      : Boolean;
  Diag       : String;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));
    ProcIdx := Reader.FindProcByName('GuidLocalProbe');
    Assert.IsTrue(ProcIdx >= 0, 'GuidLocalProbe not found in parsed procs');
    Proc := Reader.Procs[ProcIdx];

    GuidTypeIdx := 0;
    Found       := False;
    Diag        := '';
    for I := 0 to Proc.Locals.Count - 1 do
    begin
      // Diagnostic context surfaced in the failure message: each local's
      // decoded TypeIdx and whether it is classified as an enum.
      Diag := Diag + Format('[%s typeIdx=$%x isEnum=%s] ',
        [Proc.Locals[I].Name, Proc.Locals[I].TypeIdx,
         BoolToStr(Reader.ClassifyEnumTypeIndex(Proc.SourceFileIdx,
           Proc.Locals[I].TypeIdx) = eaEnum, True)]);
      if SameText(Proc.Locals[I].Name, 'GuidLocal') then
      begin
        GuidTypeIdx := Proc.Locals[I].TypeIdx;
        Found       := True;
      end;
    end;

    Assert.IsTrue(Found, 'GuidLocal local missing from GuidLocalProbe. ' +
      'Locals: ' + Diag);
    // The defect: the TGUID local's type index is classified as an enum,
    // so AutoDetectFormatterName Path-3 picks the 'enum' formatter.
    Assert.IsFalse(Reader.ClassifyEnumTypeIndex(Proc.SourceFileIdx, GuidTypeIdx) = eaEnum,
      Format('TGUID local TypeIdx $%x must NOT be an enum. Locals: %s',
        [GuidTypeIdx, Diag]));
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestGuidLocalNotEnum32;                  begin DoTestGuidLocalNotEnum(False);                 end;
{$IFDEF CPUX64}
procedure TRsmReaderLegacyTests.TestGuidLocalNotEnum64;                  begin DoTestGuidLocalNotEnum(True);                  end;
{$ENDIF}

procedure TRsmReaderLegacyTests.TestInlineVarLocalsDecoded32;            begin DoTestInlineVarLocalsDecoded(False);           end;
procedure TRsmReaderLegacyTests.TestInlineVarWideOffsetMonotonic32;      begin DoTestInlineVarWideOffsetMonotonic(False);     end;
procedure TRsmReaderLegacyTests.TestNonTPrefixClassDiscovered32;         begin DoTestNonTPrefixClassDiscovered(False);        end;
procedure TRsmReaderLegacyTests.TestDiscoversDerivedClass32;             begin DoTestDiscoversDerivedClass(False);            end;
procedure TRsmReaderLegacyTests.TestDerivedInheritsBaseFields32;         begin DoTestDerivedInheritsBaseFields(False);        end;
procedure TRsmReaderLegacyTests.TestDeepDerivedInheritsAllAncestors32;   begin DoTestDeepDerivedInheritsAllAncestors(False);  end;
procedure TRsmReaderLegacyTests.TestNonComponentRtlInheritance32;        begin DoTestNonComponentRtlInheritance(False);       end;
procedure TRsmReaderLegacyTests.TestEdgeCaseLocalsAllDecoded32;          begin DoTestEdgeCaseLocalsAllDecoded(False);         end;
procedure TRsmReaderLegacyTests.TestOpenArrayParamRecognized32;          begin DoTestOpenArrayParamRecognized(False);         end;

/// <summary>
///   Reader-level pinpoint for the global-record dotted-walk path.
///   The higher-level evaluate test
///   (<c>TestMcpEvaluateGlobalRecordFieldNavigation</c>) exercises
///   end-to-end behaviour; this one isolates the three steps it
///   relies on so a regression makes the failure mode obvious:
///   <list type="number">
///     <item>The reader scanned the global-variable record at all.</item>
///     <item>The type id stored on that global resolves to a struct
///       entry.</item>
///     <item>That entry is the expected RECORD type for the global.</item>
///   </list>
/// </summary>
/// <remarks>
///   <c>FindStructByTypeIdx</c> is NOT the right call here: it
///   compares against <c>Classes[i].TypeIdx</c>, which holds the
///   internal file-offset token, not the RSM 2-byte type id we
///   store in <c>FGlobalByName</c>. <c>FindClassIdxByRsmTypeId</c>
///   is the registry-backed lookup that matches what the dotted-
///   walk in <c>TDebugger.EvaluateVariable</c> uses.
/// </remarks>
procedure TRsmReaderLegacyTests.TestFindGlobalTypeIdx32;
  procedure CheckGlobalResolvesTo(Reader: TRsmReader;
    const AGlobalName, AExpectedRecord: String);
  var
    TypeIdx : UInt32;
    StructIdx: Integer;
  begin
    TypeIdx := Reader.FindGlobalTypeIdx(AGlobalName);
    Assert.IsTrue(TypeIdx <> 0,
      Format('FindGlobalTypeIdx must surface %s -- the reader did not ' +
             'pick up the global''s $20-prefixed type-info record.',
        [AGlobalName]));

    StructIdx := Reader.FindClassIdxByRsmTypeId(TypeIdx);
    Assert.IsTrue(StructIdx >= 0,
      Format('Global RSM type id 0x%x for %s did not resolve to a ' +
             'struct via FindClassIdxByRsmTypeId -- the registry built ' +
             'in LinkMemberTypeIdsFromFormatA is missing that id.',
        [TypeIdx, AGlobalName]));

    Assert.IsTrue(Reader.Classes[StructIdx].Kind = skRecord,
      Format('%s must point at a RECORD entry, got kind=%d ' +
             '(class=0, record=1).',
        [AGlobalName, Ord(Reader.Classes[StructIdx].Kind)]));
    Assert.AreEqual(AExpectedRecord, Reader.Classes[StructIdx].Name,
      Format('%s resolves to the wrong record name (RSM id 0x%x).',
        [AGlobalName, TypeIdx]));
  end;
var
  Reader: TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(False));
    CheckGlobalResolvesTo(Reader, 'GGlobalMixed', 'TMixedRec');
    CheckGlobalResolvesTo(Reader, 'GGlobalP3D',   'TPoint3D');
  finally
    Reader.Free;
  end;
end;

{$IFDEF CPUX64}
procedure TRsmReaderLegacyTests.TestParsesProcedures64;                 begin DoTestParsesProcedures(True);                  end;
procedure TRsmReaderLegacyTests.TestParsesLocalsForLocalsProcedure64;   begin DoTestParsesLocalsForLocalsProcedure(True);    end;
procedure TRsmReaderLegacyTests.TestLocalsHaveDistinctOffsets64;        begin DoTestLocalsHaveDistinctOffsets(True);         end;
procedure TRsmReaderLegacyTests.TestFindProcByName64;                   begin DoTestFindProcByName(True);                    end;
procedure TRsmReaderLegacyTests.TestFindProcContaining64;               begin DoTestFindProcContaining(True);                end;

/// <summary>
///   §6.17 isolation pin: on Win64, `FindProcContaining` maps the
///   PC of specific procs to the **preceding** procedure rather
///   than the owning one. Verified live on `Win64/DebugTarget.exe`
///   for `TDerived.TouchSelf` (PC mapped to `TouchRegClassParam`)
///   and `TStaleSelfHost.Probe` (PC mapped to `RecordPropertyProbe`).
///   `LocalsProcedure` and many other procs resolve correctly --
///   the defect is per-proc, not universal -- so the cause is a
///   Win64 proc-address sub-form the decoder doesn't recognise:
///   victim procs land with `SegmentOffset = 0`, get `Size = 0` in
///   `RecomputeProcSizes`, become unfindable, and the preceding
///   real proc's `Size` (capped at `MaxProcSize = $4000`) extends
///   far enough to swallow the PC.
///
///   This pin reproduces the failure at the reader level so we can
///   close it without depending on a live MCP session. It asserts
///   for each victim proc:
///     1. `FindProcByName` returns a non-zero index (the proc IS
///        in the table by name).
///     2. `Procs[idx].SegmentOffset > 0` (its address decoded).
///     3. `FindProcContaining(SegmentOffset)` returns the same
///        index (linear-scan locates it).
///   Currently (1) passes but (2) and/or (3) fail. The fix lands
///   when all three pass on every victim probe.
/// </summary>
procedure TRsmReaderLegacyTests.TestWin64ProcBoundaryNoOffByOne64;
const
  // The live-verified victim procs from §6.17 plus a control that
  // is known to resolve correctly (LocalsProcedure -- exercises the
  // already-passing path so a regression here means we broke
  // something working, not just the gap).
  Victims: array[0..1] of String = (
    'TStaleSelfHost.Probe',
    'TDerived.TouchSelf');
  Control: String = 'LocalsProcedure';
var
  Reader : TRsmReader;
  I      : Integer;

  procedure AssertResolves(const AName: String; AIsControl: Boolean);
  var
    ProcIdx, FoundIdx: Integer;
    Proc             : TRsmProc;
  begin
    ProcIdx := Reader.FindProcByName(AName);
    Assert.IsTrue(ProcIdx >= 0,
      Format('%s not in proc table by name -- discovery missed it',
        [AName]));
    Proc := Reader.Procs[ProcIdx];
    Assert.IsTrue(Proc.SegmentOffset > 0,
      Format('%s.SegmentOffset = 0 -- the proc-address decoder did ' +
             'not recognise this Win64 sub-form, so Size becomes 0 ' +
             'in RecomputeProcSizes and the proc is invisible to ' +
             'FindProcContaining. This is the §6.17 root cause.',
        [AName]));
    FoundIdx := Reader.FindProcContaining(Proc.SegmentOffset);
    var FoundName: String;
    if (FoundIdx >= 0) and (FoundIdx < Reader.Procs.Count) then
      FoundName := Reader.Procs[FoundIdx].Name
    else
      FoundName := '<out-of-range>';
    if AIsControl then
      Assert.AreEqual(ProcIdx, FoundIdx,
        Format('Control proc %s must resolve to itself (regression check); ' +
               'got proc index %d ("%s") instead of %d.',
          [AName, FoundIdx, FoundName, ProcIdx]))
    else
      Assert.AreEqual(ProcIdx, FoundIdx,
        Format('§6.17 victim %s must resolve via FindProcContaining; ' +
               'got proc index %d ("%s") instead of the expected %d.',
          [AName, FoundIdx, FoundName, ProcIdx]));
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(True));
    AssertResolves(Control, True);
    for I := Low(Victims) to High(Victims) do
      AssertResolves(Victims[I], False);
  finally
    Reader.Free;
  end;
end;
procedure TRsmReaderLegacyTests.TestParsesClassMembers64;               begin DoTestParsesClassMembers(True);                end;
procedure TRsmReaderLegacyTests.TestParsesRecordMembers64;              begin DoTestParsesRecordMembers(True);               end;
procedure TRsmReaderLegacyTests.TestRecordTypeIdxRoundTrip64;           begin DoTestRecordTypeIdxRoundTrip(True);            end;
procedure TRsmReaderLegacyTests.TestDiscoversDerivedClass64;            begin DoTestDiscoversDerivedClass(True);             end;
procedure TRsmReaderLegacyTests.TestDerivedInheritsBaseFields64;        begin DoTestDerivedInheritsBaseFields(True);         end;
procedure TRsmReaderLegacyTests.TestEdgeCaseLocalsAllDecoded64;         begin DoTestEdgeCaseLocalsAllDecoded(True);          end;
procedure TRsmReaderLegacyTests.TestOpenArrayParamRecognized64;         begin DoTestOpenArrayParamRecognized(True);          end;
procedure TRsmReaderLegacyTests.TestInlineVarLocalsDecoded64;           begin DoTestInlineVarLocalsDecoded(True);            end;
procedure TRsmReaderLegacyTests.TestInlineVarWideOffsetMonotonic64;     begin DoTestInlineVarWideOffsetMonotonic(True);      end;
procedure TRsmReaderLegacyTests.TestNonTPrefixClassDiscovered64;        begin DoTestNonTPrefixClassDiscovered(True);         end;
{$ENDIF}

procedure TRsmReaderLegacyTests.TestThreadPriorityFieldResolvesByUnit32;
const
  Expected: array [0..2] of record Ordinal: Integer; Name: String; end = (
    (Ordinal: 0; Name: 'tpIdle'),
    (Ordinal: 4; Name: 'tpHigher'),
    (Ordinal: 6; Name: 'tpTimeCritical'));
var
  I       : Integer;
  Member  : TRsmClassMember;
  Name    : String;
  Reader  : TRsmReader;
  TypeName: String;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(Reader.FindClassMember('TThPriHost', 'FThreadPriority', Member),
      'TThPriHost.FThreadPriority must be discovered');
    Assert.IsTrue(Member.UnitTypeIdx <> 0,
      'the field must carry the type index of its $2C record');
    Assert.IsTrue(Reader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx,
      TypeName) = tioImported, 'TThreadPriority is imported by the program');
    Assert.AreEqual('TThreadPriority', TypeName);
    Assert.IsTrue(Reader.ClassifyEnumTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx) = eaEnum,
      'the field''s type must be an enumeration by the tables of its declaring unit');
    for I := Low(Expected) to High(Expected) do
    begin
      Assert.IsTrue(Reader.TryGetEnumElementName(Member.SourceFileIdx, Member.UnitTypeIdx,
        Expected[I].Ordinal, Name),
        Format('ordinal %d of TThreadPriority must have a name', [Expected[I].Ordinal]));
      Assert.AreEqual(Expected[I].Name, Name);
    end;
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestClassPropertiesFieldAndGetterBacked32;
var
  ClsIdx  : Integer;
  Field   : TRsmClassMember;
  Prop    : TRsmClassProperty;
  Reader  : TRsmReader;
  TypeName: String;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(False));
    ClsIdx := Reader.FindClassByName('TPropHost');
    Assert.IsTrue(ClsIdx >= 0, 'TPropHost is a listed class');
    Assert.IsTrue((Reader.Classes[ClsIdx].Properties <> nil) and
      (Reader.Classes[ClsIdx].Properties.Count >= 3), 'TPropHost has at least three properties');

    Assert.IsTrue(Reader.FindClassProperty('TPropHost', 'PlainProp', Prop), 'PlainProp');
    Assert.AreEqual('PlainProp', Prop.Name);
    Assert.AreEqual(Ord(prField), Ord(Prop.Read), 'PlainProp reads a field');
    Assert.AreEqual('FPlainInt', Prop.UnderlyingField, 'PlainProp reads FPlainInt');
    Assert.IsTrue(Reader.FindClassMember('TPropHost', 'FPlainInt', Field), 'FPlainInt');
    Assert.AreEqual(Integer(Field.Offset), Integer(Prop.FieldOffset), 'PlainProp stands where FPlainInt stands');
    Reader.ResolveUnitTypeIndex(Prop.SourceFileIdx, Prop.UnitTypeIdx, TypeName);
    Assert.AreEqual('Integer', TypeName, 'type of PlainProp');

    Assert.IsTrue(Reader.FindClassProperty('TPropHost', 'CalcProp', Prop), 'CalcProp');
    Assert.AreEqual(Ord(prStaticMethod), Ord(Prop.Read), 'CalcProp reads a method');
    Assert.AreEqual('', Prop.UnderlyingField, 'CalcProp names no field');
    Reader.ResolveUnitTypeIndex(Prop.SourceFileIdx, Prop.UnitTypeIdx, TypeName);
    Assert.AreEqual('Integer', TypeName, 'type of CalcProp');

    Assert.IsTrue(Reader.FindClassProperty('TPropHost', 'Greeting', Prop), 'Greeting');
    Assert.AreEqual(Ord(prStaticMethod), Ord(Prop.Read), 'Greeting reads a method');
    Assert.AreEqual('', Prop.UnderlyingField, 'Greeting names no field');
    Reader.ResolveUnitTypeIndex(Prop.SourceFileIdx, Prop.UnitTypeIdx, TypeName);
    Assert.AreEqual('UnicodeString', TypeName, 'type of Greeting');

    Assert.IsFalse(Reader.FindClassProperty('TPropHost', 'NoSuchProp', Prop), 'no property of that name');
    Assert.IsFalse(Reader.FindClassProperty('TNoSuchClass', 'PlainProp', Prop), 'no class of that name');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestRecordProperties32;
var
  Field   : TRsmClassMember;
  Prop    : TRsmClassProperty;
  Reader  : TRsmReader;
  RecIdx  : Integer;
  TypeName: String;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(False));
    RecIdx := Reader.FindClassByName('TPropRec');
    Assert.IsTrue(RecIdx >= 0, 'TPropRec is a listed record');
    Assert.AreEqual(Ord(skRecord), Ord(Reader.Classes[RecIdx].Kind), 'TPropRec is a record');

    Assert.IsTrue(Reader.FindClassProperty('TPropRec', 'RecPlainProp', Prop), 'RecPlainProp');
    Assert.AreEqual(Ord(prField), Ord(Prop.Read), 'RecPlainProp reads a field');
    Assert.AreEqual('FRecPlain', Prop.UnderlyingField, 'RecPlainProp reads FRecPlain');
    Assert.IsTrue(Reader.FindClassMember('TPropRec', 'FRecPlain', Field), 'FRecPlain');
    Assert.AreEqual(Integer(Field.Offset), Integer(Prop.FieldOffset), 'RecPlainProp stands where FRecPlain stands');
    Reader.ResolveUnitTypeIndex(Prop.SourceFileIdx, Prop.UnitTypeIdx, TypeName);
    Assert.AreEqual('Integer', TypeName, 'type of RecPlainProp');

    Assert.IsTrue(Reader.FindClassProperty('TPropRec', 'RecCalcProp', Prop), 'RecCalcProp');
    Assert.AreEqual(Ord(prStaticMethod), Ord(Prop.Read), 'RecCalcProp reads a method');
    Assert.AreEqual('GetRecCalc', Prop.GetterName, 'getter of RecCalcProp');
    Assert.AreEqual('TPropRec', Prop.GetterClass, 'the record declares the getter');
    Assert.AreEqual('', Prop.UnderlyingField, 'RecCalcProp names no field');
    Assert.IsTrue(Reader.FindMethodProc(Prop.GetterClass, Prop.GetterUnit, Prop.GetterName) >= 0,
      'the routine of the getter of RecCalcProp');

    Assert.IsTrue(Reader.FindClassProperty('TPropRec', 'RecLabel', Prop), 'RecLabel');
    Assert.AreEqual(Ord(prStaticMethod), Ord(Prop.Read), 'RecLabel reads a method');
    Assert.AreEqual('', Prop.UnderlyingField, 'RecLabel names no field');
    Reader.ResolveUnitTypeIndex(Prop.SourceFileIdx, Prop.UnitTypeIdx, TypeName);
    Assert.AreEqual('UnicodeString', TypeName, 'type of RecLabel');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestPropertyGetterNameRecovered32;
var
  Prop   : TRsmClassProperty;
  ProcIdx: Integer;
  Reader : TRsmReader;
begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(False));

    Assert.IsTrue(Reader.FindClassProperty('TPropHost', 'CalcProp', Prop), 'CalcProp');
    Assert.AreEqual('GetCalcInt', Prop.GetterName, 'getter of CalcProp');
    Assert.AreEqual('TPropHost', Prop.GetterClass, 'the class that declares the getter');
    Assert.AreEqual('', Prop.UnderlyingField, 'CalcProp names no field');
    ProcIdx := Reader.FindMethodProc(Prop.GetterClass, Prop.GetterUnit, Prop.GetterName);
    Assert.IsTrue(ProcIdx >= 0, 'the routine of the getter of CalcProp');
    Assert.AreEqual('TPropHost.GetCalcInt', Reader.Procs[ProcIdx].Name);

    Assert.IsTrue(Reader.FindClassProperty('TPropHost', 'Greeting', Prop), 'Greeting');
    Assert.AreEqual('GetGreeting', Prop.GetterName, 'getter of Greeting');

    // A property that reads a field names no method.
    Assert.IsTrue(Reader.FindClassProperty('TPropHost', 'PlainProp', Prop), 'PlainProp');
    Assert.AreEqual('FPlainInt', Prop.UnderlyingField, 'PlainProp reads FPlainInt');
    Assert.AreEqual('', Prop.GetterName, 'PlainProp names no getter');
  finally
    Reader.Free;
  end;
end;

function TRsmReaderLegacyTests_FindSelfTypeIdx(const AProc: TRsmProc;
  out ATypeIdx: UInt32): Boolean;
var
  I: Integer;
begin
  ATypeIdx := 0;
  for I := 0 to AProc.Locals.Count - 1 do
    if (AProc.Locals[I].Kind = lkRegister) and
       SameText(AProc.Locals[I].Name, 'Self') then
    begin
      ATypeIdx := AProc.Locals[I].TypeIdx;
      Exit(True);
    end;
  Result := False;
end;

procedure TRsmReaderLegacyTests.DoTestSelfTypeIdxResolvesInCleanRegime(
  AUse64Bit: Boolean);
var
  Reader   : TRsmReader;
  ProcIdx  : Integer;
  SelfIdx  : UInt32;
  CreateId : UInt32;
  GetterId : UInt32;
  ClsIdx   : Integer;

  function SelfIdxOf(const AProcName: String): UInt32;
  var
    PIdx: Integer;
  begin
    PIdx := Reader.FindProcByName(AProcName);
    Assert.IsTrue(PIdx >= 0, AProcName + ' not found in procs');
    Assert.IsTrue(TRsmReaderLegacyTests_FindSelfTypeIdx(Reader.Procs[PIdx], Result),
      AProcName + ' has no Self register-param ($21 REGVAR)');
  end;

begin
  Reader := TRsmReader.Create;
  try
    Reader.LoadFromFile(ResolveExePath(AUse64Bit));

    // Clean regime: Self's $21 TypeIdx slot carries TDerived's real
    // $2A registry primary, so it both EQUALS FindTypeIdByName AND
    // round-trips through FindClassIdxByRsmTypeId to the right class.
    ProcIdx := Reader.FindProcByName('TDerived.TouchSelf');
    Assert.IsTrue(ProcIdx >= 0, 'TDerived.TouchSelf not found');
    Assert.IsTrue(TRsmReaderLegacyTests_FindSelfTypeIdx(Reader.Procs[ProcIdx], SelfIdx),
      'TDerived.TouchSelf has no Self register-param');

    Assert.AreEqual<UInt32>(Reader.FindTypeIdByName('TDerived'), SelfIdx,
      'Clean regime: Self.TypeIdx must EQUAL TDerived''s $2A registry ' +
      'primary on the small DebugTarget binary (both are the class''s ' +
      'type number in the program unit).');

    ClsIdx := Reader.FindClassIdxByRsmTypeId(SelfIdx);
    Assert.AreEqual(Reader.FindClassByName('TDerived'), ClsIdx,
      'Clean regime: FindClassIdxByRsmTypeId(Self.TypeIdx) must resolve ' +
      'to the TDerived class index here (unlike the TFW large-binary ' +
      'regime, where the same call mis-resolves to an unrelated class).');

    // Reliable path (works on BOTH regimes): proc-name split for Self.
    Assert.IsTrue(Reader.FindClassByName('TDerived') >= 0,
      'Proc-name-split target class TDerived must be present');

    // Type-stable within a class: both TPropHost methods share one Self id.
    CreateId := SelfIdxOf('TPropHost.Create');
    GetterId := SelfIdxOf('TPropHost.GetCalcInt');
    Assert.AreEqual<UInt32>(CreateId, GetterId,
      'Self.TypeIdx must be identical across two methods of the same ' +
      'class (TPropHost.Create vs TPropHost.GetCalcInt) in the clean regime.');
    Assert.AreEqual<UInt32>(Reader.FindTypeIdByName('TPropHost'), CreateId,
      'TPropHost methods'' Self id must equal TPropHost''s registry primary.');
  finally
    Reader.Free;
  end;
end;

procedure TRsmReaderLegacyTests.TestSelfTypeIdxResolvesInCleanRegime32;
begin
  DoTestSelfTypeIdxResolvesInCleanRegime(False);
end;

{$IFDEF CPUX64}
procedure TRsmReaderLegacyTests.TestSelfTypeIdxResolvesInCleanRegime64;
begin
  DoTestSelfTypeIdxResolvesInCleanRegime(True);
end;
{$ENDIF}

initialization
  TDUnitX.RegisterTestFixture(TRsmReaderLegacyTests);

end.
