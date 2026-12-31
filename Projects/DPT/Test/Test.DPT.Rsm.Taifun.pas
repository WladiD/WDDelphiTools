// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.Taifun;

// Tests that run against the developer-machine-only large binaries of
// the Taifun ecosystem: C:\MSE\TFW\TFW.exe and C:\MSE\TEST\Test.Lib.exe,
// each with its .rsm sidecar (+ .map). These .rsm files are huge
// (TFW ~800 MB, Test.Lib ~240 MB) and take many seconds to load, so the
// load happens ONCE per fixture in a shared `[SetupFixture]` and every
// test in that fixture reads back the one loaded reader / map / phase
// timings.
//
// Resource handling is unified in the base class TRsmHeavyFixtureTests:
// it owns the primary reader, the .map, the OnPhase timing capture and
// the skip machinery, and exposes `LoadPrimaryFixture(exe, label)` for
// each concrete fixture to call from its own `[SetupFixture]`. The
// concrete fixtures are:
//   * TRsmTfwTests     — TFW.exe (plus a Win64 variant for §6.2 RE)
//   * TRsmTestLibTests — Test.Lib.exe (the §6.31 C-prefix-class corpus)
//
// All tests skip silently (Assert.Pass + a WARNING line to stdout)
// when their fixture is missing, so the suite stays green on clean
// machines.

interface

uses
  System.Classes,
  System.Diagnostics,
  System.Generics.Collections,
  System.IOUtils,
  System.SysUtils,

  DUnitX.TestFramework,
  mormot.core.collections,

  DPT.MapFileParser,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.Scanner,
  DPT.Rsm.TypeDefs,
  DPT.Rsm.UnitTypes,
  DPT.Td32.Reader,

  Test.DPT.Rsm.Fields,
  Test.DPT.Rsm.FieldTypes,
  Test.DPT.Rsm.GenericInstances,
  Test.DPT.Rsm.Scanner,
  Test.DPT.NonAsciiNames,
  Test.DPT.Rsm.SubRecords,
  Test.DPT.Rsm.TypeDefs,
  Test.DPT.Rsm.TypeIndex,
  Test.DPT.Rsm.UnitEnums,
  Test.DPT.Td32.Reader;

type

  /// Base for the heavy-fixture test classes. Owns the resources whose
  /// initialisation is expensive and so are loaded once per fixture and
  /// shared by every test in it: the primary RSM reader, the sibling
  /// .map, the OnPhase per-phase timing capture, and the skip state.
  /// Concrete fixtures call `LoadPrimaryFixture` from their own
  /// [SetupFixture] and `FreePrimaryFixture` from [TearDownFixture].
  /// NOT a [TestFixture] itself — it carries no [Test] methods.
  TRsmHeavyFixtureTests = class
  strict protected
    FReader      : TRsmReader;
    FMap         : TMapFileParser;
    FPhaseTable  : TStringList;
    FPhaseTimings: IKeyValue<String, Int64>;
    FTotalLoadMs : Int64;
    FFixtureRsm  : String;
    FFixtureMB   : Double;
    FFixtureLine : String;
    FSkipReason  : String;
    /// Loads `AExePath`'s .rsm into FReader once, capturing per-phase
    /// timings into FPhaseTimings/FPhaseTable and the total into
    /// FTotalLoadMs, then loads the sibling .map into FMap when present.
    /// Mirrors a one-line identity + per-phase summary to dpt.log and
    /// stdout. On a missing fixture it sets FSkipReason (tagged with
    /// `ALabel`), prints a WARNING, and returns False. Returns True when
    /// the reader loaded — the caller then runs any fixture-specific
    /// extras (TFW's spot-procs / Win64 reader, etc.).
    function LoadPrimaryFixture(const AExePath, ALabel: String): Boolean;
    /// Frees the primary reader / map / phase table (FreeAndNil-safe).
    procedure FreePrimaryFixture;
    /// Returns True (and `Assert.Pass(FSkipReason)`) when the fixture was
    /// missing, so a [Test] can bail before touching FReader / FMap.
    function ShouldSkip: Boolean;
    /// Compares the fields of every struct of `AReader` with the type
    /// definitions (RsmCompareFieldsWithDefinitions) and looks at the
    /// structs no class, record or object definition leads to: an
    /// interface is passed over; a class must be a helper without
    /// members; a record must be a second listing, its name leading to
    /// another struct in the unit it stands in. Fails on any mismatch
    /// and when fewer than `AMinStructs` structs or `AMinFields` fields
    /// were compared.
    procedure CheckFieldsAgainstDefinitions(AReader: TRsmReader; const ATag: String;
      AMinStructs, AMinFields: Integer);
    /// Compares the size of every field of `AReader` with the definition
    /// of its type (RsmCompareFieldSizesWithDefinitions), reads every
    /// definition for a size its tag does not allow
    /// (RsmListUnfitDefinitions) and checks the base of every ordinal
    /// type (RsmListOrdinalBaseMismatches). Fails on a field without the
    /// size of its type, on a field that reaches into the next one or
    /// beyond its record, on a definition of an unfit size, on an ordinal
    /// type whose base is none or narrower, and when fewer than
    /// `AMinFields` fields were compared.
    procedure CheckFieldSizes(AReader: TRsmReader; const ATag: String; AMinFields: Integer);
  end;

  [TestFixture]
  TRsmTfwTests = class(TRsmHeavyFixtureTests)
  // Fixture location: the TFW corpus lives in the in-repo, project-
  // relative RsmTaifunData folder (resolved CWD-relative at runtime by
  // the unit-level TfwExePath / TfwMapPath / TfwWin64ExePath /
  // TfwWin64MapPath functions below, mirroring ResolveExePath's two-form
  // fallback). The .rsm sidecar + .map are derived from the exe path.
  strict private
    {$IFDEF CPUX64}
    /// Win64 reader / map. The reader exposes Procs[].SegmentOffset
    /// (decoded address) and its internal Scanner (Is64Bit + ByteAt
    /// for raw-byte diagnostics). The map provides ground-truth
    /// RVAs for the §6.2 pin and future Win64 sub-form investigations.
    FReaderWin64    : TRsmReader;
    FMapWin64       : TMapFileParser;
    FWin64SkipReason: String;
    /// Same shape as ShouldSkip but for the Win64 fixture.
    function ShouldSkipWin64: Boolean;
    {$ENDIF}
  public
    /// One-time fixture setup: loads TFW.rsm once with OnPhase timings
    /// captured into FPhaseTimings, then loads TFW.map. Subsequent
    /// [Test] methods read the shared state.
    [SetupFixture]
    procedure SetupFixture;
    /// Frees the shared reader / map / phase table.
    [TearDownFixture]
    procedure TearDownFixture;

    /// <summary>
    ///   Developer-machine-only perf-regression test for the RSM
    ///   load path against a real, multi-hundred-MB binary
    ///   (currently <c>TFW.exe</c> ~117 MB / <c>TFW.rsm</c> ~800 MB).
    ///   Reads the per-phase timings captured during [SetupFixture]
    ///   and asserts a total wall-time budget plus a per-phase
    ///   ceiling so that any return of the O(N^2) loops we removed
    ///   trips here with a specific message.
    /// </summary>
    /// <remarks>
    ///   When the fixture is absent, the test prints a visible
    ///   <c>WARNING</c> line to stdout and calls <c>Assert.Pass</c>
    ///   so the build stays green but the missing perf-net is
    ///   impossible to miss in the runner output. When a fixture
    ///   IS present but is much smaller than the calibrated TFW
    ///   baseline, the identity sanity-block (<c>.rsm</c> size,
    ///   proc count, class count) trips first instead of silently
    ///   passing every budget on a too-easy fixture.
    /// </remarks>
    [Test]
    procedure TestTfwLoadDiagnostic;

    /// <summary>
    ///   The type number in the record of <c>Self</c> is the class's index
    ///   among the types of its unit (DPT.Rsm.Format.md §4.17 "Type
    ///   index"), and the class's <c>$2A</c> type-registry entry carries
    ///   the same number. Replaces the earlier pin of a "per-proc
    ///   reference that no table explains" (§6.27, closed as a design
    ///   limit at the time): that reading came from two misreads -- the
    ///   parameter's type number was cut to one byte by the width
    ///   guessing, and the registry entry of an exported class has four
    ///   more bytes in front of its number, which the registry reader
    ///   takes for the number (§6.63). Skips when TFW is absent.
    /// </summary>
    [Test]
    procedure TestTfwSelfTypeIdxIsUnitTypeIndexOfItsClass;

    /// <summary>
    ///   Developer-machine-only counterpart to TestFindGlobalTypeIdx32:
    ///   covers globals declared in the interface section of a real
    ///   large binary (TFW.exe), where the RSM encoder uses different
    ///   $20-record payload flags than the impl-scope globals our
    ///   DebugTarget fixture exercises.
    /// </summary>
    /// <remarks>
    ///   The agent's TFW repro showed <c>evaluate AppCaps.DbKindName</c>
    ///   failing with "Failed to evaluate variable" even though
    ///   <c>evaluate AppCaps</c> (bare global) returns sensible bytes.
    ///   We verify the two structural facts the dotted-walk relies on:
    ///   <list type="number">
    ///     <item>The interface-scope record types (TAppCaps, TKonsApl,
    ///       TMdt) actually land in FClasses (which is gated on the
    ///       record-field scanner accepting field names that don't
    ///       follow Delphi's 'F'-prefix convention).</item>
    ///     <item><c>FindRecordsByMemberName(field)</c> resolves a
    ///       field name back to the right record uniquely -- the
    ///       name-based fallback the evaluator falls back to when
    ///       a global's encoded type id doesn't match the registry
    ///       (still an open encoding question on TFW's interface-
    ///       scope globals).</item>
    ///   </list>
    /// </remarks>
    [Test]
    procedure TestTfwGlobalRecordResolves;

    /// <summary>
    ///   §6.16 CHARACTERIZATION: dotted field navigation on a large VCL
    ///   *class* instance (not a record global). Live-debugging TFW had
    ///   evaluate("Self.FAd") / "Self.FUDFProcess" fail for TFormAd. The
    ///   root cause is RSM-side: TFormAd is absent from FClasses because
    ///   TRsmStructDiscoverer.Run's class-trailer anchor
    ///   (<c>&lt;name&gt; 04 00 00 00 07 &lt;NL&gt; &lt;name&gt; 58 00 00 00</c>)
    ///   never matches its encoding -- the linker emits the trailer TAIL
    ///   (07 TFormAd 58 00 00 00) but not the adjacent HEAD. A control
    ///   record (TAppCaps) IS discovered. This test pins the current
    ///   broken state; flip the assertions to close the gap.
    /// </summary>
    [Test]
    procedure TestTfwClassInstanceFieldResolves;

    /// <summary>
    ///   §6.19 closure pin: TFormAd.FAd's
    ///   <c>Member.PointerTargetTypeIdx</c> must resolve to the
    ///   <c>TAd</c> record. The field has a <c>$2C</c> record like every
    ///   declared field; its type number, read in the numbering of the
    ///   declaring unit, is the pointer alias <c>PAd</c>, which the
    ///   registry binds to <c>TAd</c>. The field's NAME plays no part.
    ///   Without the binding, <c>evaluate Self.FAd.Land</c> falls into
    ///   the §6.18 name-based record fallback and bails on the
    ///   <c>Land</c>-on-TAd-and-Anschrift-siblings ambiguity.
    /// </summary>
    [Test]
    procedure TestTfwPointerAliasFAdBindsToTAd;

    /// <summary>
    ///   §6.24 pin, per unit. <c>TAd.Land: TLandTyp</c> has a
    ///   <c>$2C</c> field record like every declared field; its type
    ///   number, read in the numbering of the unit that declares
    ///   <c>TAd</c>, is <c>TLandTyp</c>, an enumeration whose ordinals
    ///   0 / 1 are <c>ltInland</c> / <c>ltAusland</c>. No name
    ///   convention is involved (the former <c>Land -> TLandTyp</c>
    ///   late-binding pass is gone).
    ///
    ///   <para>Leakage guard: <c>Land</c>'s neighbour <c>Waehrung</c>
    ///   must be "no enumeration" by the same tables, and the field
    ///   <c>TFormAd.FAd</c> keeps its pointer-target binding.</para>
    /// </summary>
    [Test]
    procedure TestTfwRecordFieldLandResolvesByUnit;

    /// <summary>
    ///   Pin test for §6.4 (originally "elaborate record header,
    ///   TAppCaps-style nested sub-record shape" -- refuted). The
    ///   simple-shape record header documented in §4.13 covers every
    ///   TFW.exe record probed here, including the canonical "elaborate"
    ///   suspect TAppCaps. For each probe the gap between
    ///   <c>PStart = nameOff + 1 + NL + 4</c> and the first valid
    ///   <c>$02</c>-prefixed field record must equal the simple-shape
    ///   prediction <c>17 + managed * 8</c> (Win32).
    /// </summary>
    /// <remarks>
    ///   A regression that re-introduces an elaborate header (or
    ///   breaks the simple-shape decoder) trips here as a non-matching
    ///   gap. The probe list spans the records that the §6.3 work
    ///   already exercised, so the pin doubles as a structural
    ///   integrity check for TFW's interface-scope record layout.
    /// </remarks>
    [Test]
    procedure TestTfwSimpleRecordHeaderCoversTfwRecords;

    /// <summary>
    ///   §6.9 PIN, per unit. The enum-typed fields of
    ///   <c>TUserKonsOutlook</c> resolve through the type number of
    ///   their <c>$2C</c> record in the numbering of the declaring
    ///   unit: <c>SyncDirection</c> is a
    ///   <c>TUserKonsOutlookDirection</c> whose ordinal 0 is
    ///   <c>ukodBidirektional</c>, <c>SyncStatus</c> is an enumeration
    ///   of another type.
    /// </summary>
    /// <remarks>
    ///   The earlier rounds of §6.9 guessed the enum from a low byte
    ///   of the record and the nearest <c>$2A</c> entry by file offset.
    ///   That bridge is gone; the record's type number answers the
    ///   question directly.
    /// </remarks>
    [Test]
    procedure TestTfwEnumTypedFieldResolvesByUnit;

    {$IFDEF CPUX64}
    /// <summary>
    ///   Pin test for §6.7 (Win64 $A0 byte-7 = $03 sub-form).
    ///   Procs with a single $28 record whose $A0 form has byte 7
    ///   low-nibble = $03 (TStringList.Add, TObject.Create,
    ///   System.SysUtils.IntToStr) historically decoded to
    ///   SegmentOffset = 0 -- the only $A0 path was the
    ///   high-RVA (V shl 4)|$07 variant that rejects $03. The
    ///   address slot is a prefix varint (Format.md §4.1); for an
    ///   RVA below 2 MB it is three bytes long, and the same procs
    ///   decode byte-exact against the .map. This pin asserts the
    ///   decoded SegmentOffset matches the map for three low-RVA
    ///   Win64 probes.
    /// </summary>
    [Test]
    procedure TestTfwWin64ProcAddressDecodesViaA0Narrow;
    /// <summary>
    ///   Pin test for §6.2 (Win64 proc-address VAs above 2 MB).
    ///   Verifies that TFW.Win64 procs with .map-reported RVAs well
    ///   beyond the historical 21-bit / 2 MB cap decode to exactly
    ///   the right <c>SegmentOffset</c>: on Win64 the 4-byte address
    ///   slot of the $A0 form is an RVA (minus $1000), not a Win32
    ///   VA (minus $401000) -- <c>DecodeProcAddrPayload</c>,
    ///   Format.md §4.1. Asserts are byte-exact against
    ///   the .map ground truth for four named procs spanning the
    ///   [~94 MB, ~129 MB] RVA window.
    /// </summary>
    /// <remarks>
    ///   Probes deliberately stay above 2 MB: that's the window the
    ///   old decoder mishandled, so a regression that subtracts the
    ///   Win32 base again (or drops the arch-detection step in
    ///   TRsmScanner.LoadFromFile) trips here immediately. Procs
    ///   with the $A0 byte-7 low nibble != $07 (TStringList.Add,
    ///   TObject.Create, IntToStr) are a SEPARATE Win64 sub-form
    ///   tracked under §6.7 and intentionally not asserted here.
    /// </remarks>
    [Test]
    procedure TestTfwWin64ProcAddressDecodesAboveCap;
    {$ENDIF}

    /// <summary>
    ///   §4.17 / §6.21 closure pin against TFW.rsm. The cross-unit
    ///   symbol-import table must decode at least one segment whose
    ///   <c>$66</c> entries include <c>TLandTyp</c> with the canonical
    ///   little-endian RVA <c>$7DA69008</c> (the bytes
    ///   <c>08 90 A6 7D</c> the linker emitted at body+3..+6 of the
    ///   canonical <c>$2A 'TLandTyp'</c> registry entry at file offset
    ///   54816881). The Round-3 PowerShell scan counted 68 <c>$66
    ///   'TLandTyp'</c> occurrences across TFW; we pin a lower bound
    ///   of 60 to allow the linker some slack without losing the
    ///   structural finding.
    /// </summary>
    [Test]
    procedure TestTfwUnitUseTableContainsTLandTyp;

    /// <summary>
    ///   §4.17 / §6.21 cross-validation pin against TFW.rsm. Asserts
    ///   that at least one <c>$67 'ltInland'</c> symbol-reference
    ///   entry carries the payload <c>$10A43981</c> (the bytes
    ///   <c>81 39 A4 10</c> §6.20 Round-3 observed) AND that those
    ///   same 4 bytes appear at file offset
    ///   <c>54816777 (= 54816766 + 11)</c> -- the
    ///   canonical <c>$25 'ltInland'</c> block's body. The match
    ///   anchors the §6.21 finding that the <c>$67</c> payload is
    ///   the symbol's canonical declaration RVA (or its in-stream
    ///   equivalent) for the enum-element family, and pins the
    ///   structural relationship between the <c>$67</c> use-site
    ///   table and the <c>$25</c> canonical block.
    /// </summary>
    [Test]
    procedure TestTfwUnitUseTableLtInlandTokenMatchesCanonicalBlock;

    /// <summary>
    ///   The type number of a parameter is the 1-based position of its
    ///   type among the type imports of the routine's unit. Replaces the
    ///   pin that had this as "Hypothesis D, refuted" (§6.27): its three
    ///   facts were measured on type numbers cut to one byte and against
    ///   an index that left out part of the import list. Stated the right
    ///   way round, from the loaded reader:
    ///   <list type="number">
    ///     <item>AOwner is TComponent in TFormMain.Create and in
    ///       TFormVBh.Create under two different numbers, and each number
    ///       names TComponent in its own unit's import list.</item>
    ///     <item>TFormMain is not an import of its own unit, and the
    ///       number of Self lies behind the last import.</item>
    ///   </list>
    /// </summary>
    [Test]
    procedure TestTfwParamTypeNumberIsUnitImportIndex;

    [Test]
    procedure TestTfwEnumVariablesResolveByUnit;

    /// <summary>
    ///   What the consumers of the type index and of the variables with
    ///   static storage can rely on, on the large corpus
    ///   (Test.DPT.Rsm.TypeIndex.AuditTypeIndexConsumers): how many names
    ///   more than one unit declares, that a variable's own address is the
    ///   one the .map lists, that every typed constant local to a routine
    ///   finds its routine, and what the type indices of variables and
    ///   locals resolve to. The two locals of the old first-hop recoveries
    ///   (KonsMis, Computer) are pointers whose declared type names their
    ///   record.
    /// </summary>
    [Test]
    procedure TestTfwTypeIndexConsumers;

    [Test]
    procedure TestTfwTypeDefinitions;

    [Test]
    procedure TestTfwUnitBoundaries;
    [Test]
    procedure TestTfwLocalsOfOneName;

    [Test]
    procedure TestTfwRoutineNamesMatchMap;

    [Test]
    procedure TestTfwRoutinesOfSourceLines;

    /// <summary>
    ///   §4.9 pin on the large corpus: the type of a field comes from the
    ///   type number of its <c>$2C</c> record, followed from the unit of
    ///   the record to the declaring unit of the type. Checked against
    ///   the TD32 information of the same program (<c>TFW.tds</c>, read
    ///   by <c>TTd32Reader</c>): for every field whose TD32 type is a
    ///   record or class of a name that is unique in the TD32 data, the
    ///   <c>.rsm</c> reader must not name another struct, and it must
    ///   name the same one for nearly all fields it lists.
    ///   <para>Named probes are the edges the <c>.rsm</c> was long held
    ///   not to carry: <c>TComputer.OS</c> is a <c>TComputerOS</c>,
    ///   <c>TUser.RecHeader</c> a <c>TRecHeader</c>, both declared in
    ///   another unit than the record that holds them.</para>
    ///   <para>The <c>.tds</c> has to come from the same build as the
    ///   <c>.rsm</c>: a field whose type was changed between two builds
    ///   reads as a field typed with another struct.</para>
    /// </summary>
    [Test]
    procedure TestTfwFieldTypesAgreeWithTd32;

    [Test]
    procedure TestTfwMemberTypingCoverage;
    [Test]
    procedure TestTfwClosureClasses;

    /// <summary>
    ///   §6.25 CLOSURE PIN (naming-convention phantom drop). The
    ///   synthesised-EnumDef phantom residual on TFW was LARGE (114
    ///   survivors), not the "handful of irreducible const-borrows" the
    ///   older write-up implied. The phantoms cluster by
    ///   definitively-non-enum naming convention; FilterPhantomEnumDefs
    ///   condition (c) now drops the high-confidence ones (interface
    ///   I&lt;Upper&gt;, pointer P&lt;Upper&gt;, leading-underscore,
    ///   tag&lt;Upper&gt;, ALL_CAPS Windows/API typedefs). This pin verifies:
    ///   <list type="bullet">
    ///     <item>DROPPED: QOS_OBJECT_HDR, tagXFORM, IRichChunk,
    ///       NET_STRING, DXGI_COLOR_SPACE_TYPE no longer surface as
    ///       EnumDefs.</item>
    ///     <item>NO surviving synthesised EnumDef matches the dropped
    ///       conventions (the pass left none behind).</item>
    ///     <item>LEAKAGE GUARDS: genuine enums survive — TPictureFormat
    ///       (T sparse), TZO (all-caps T-prefixed — the scariest case,
    ///       protected by the T&lt;Upper&gt; guard), and
    ///       TZUGFeRDXMLObjectTyp (a genuine enum that is no struct; the
    ///       removed property pass listed it as an empty record, which
    ///       was the reason given for filter (a) being skClass-only).</item>
    ///   </list>
    /// </summary>
    [Test]
    procedure TestTfwSynthEnumPhantomResidual;

    /// §6.25 TTokenKind-doubling closure pin. FilterPhantomEnumDefs
    /// condition (d) drops a SYNTHESISED EnumDef that shares its
    /// (TypeName, UnitName) with a $03-sourced def -- the same Delphi type,
    /// for which the $03 is authoritative. Asserts the invariant (NO synth
    /// survivor shares (name,unit) with a $03 def -- 24 such same-unit
    /// duplicates existed before the fix on TFW) AND the unit-scoping
    /// leakage guard (a synth whose same-name $03 sibling lives in ANOTHER
    /// unit -- a genuine cross-unit homonym, e.g. TDataType in
    /// VCLTee.TeeSpline vs bmpfilt -- still survives).
    [Test]
    procedure TestTfwEnumDefNoSameUnitSynthDuplicate;

    /// <summary>
    ///   §6.41 CLOSURE PRECONDITIONS (large binary). §6.41 was closed by a
    ///   consumer-side T&lt;localName&gt; record bridge in the dotted walk
    ///   (DPT.Debugger.EvaluateVariable). Since the walk asks the declared
    ///   type of the local first (TRsmReader.DescribeUnitType: PKonsMis,
    ///   a pointer to TKonsMis -- pinned by TestTfwTypeIndexConsumers), the
    ///   bridge is only reached for a local whose type declaration cannot
    ///   be located. This pins the reader-side
    ///   facts the bridge relies on, via relationships (not raw offsets/ids,
    ///   which drift per build): TKonsMis is a UNIQUE discovered record
    ///   carrying Name + Typ (the bridge's target); the KonsMis local has a
    ///   real in-frame offset (§6.40 holds, not the fallback); the local's
    ///   type number, taken as a file-wide id, does NOT resolve to TKonsMis
    ///   (it counts within its unit -- which is why the raw-number routes
    ///   are no longer tried once the declaration is located); and Name is
    ///   ambiguous across
    ///   many records (so the §6.36 field-name fallback alone can't bind).
    ///   The end-to-end dotted walk (KonsMis.Name -&gt; 'Volltextsuche')
    ///   is verified live, not here -- DebugTarget's field names are
    ///   unambiguous so its §6.36 fallback binds without reaching the bridge.
    /// </summary>
    [Test]
    procedure TestKonsMisLocalRecordBridgePreconditions;
    /// <summary>
    ///   §6.42 + §6.43 pin. (The first hop no longer depends on §6.42:
    ///   the walk asks the declared type of the local first -- PComputer,
    ///   a pointer to TComputer, pinned by TestTfwTypeIndexConsumers --
    ///   and tries the by-name map of §6.42 only for a local whose type
    ///   declaration cannot be located.) The live realtest hit evaluate
    ///   Computer.OS.Name
    ///   -> "Could not navigate" on CComputerDict.DataLoad. Two stacked
    ///   defects: (§6.42) the $20 stack-local Computer is republished into
    ///   the global map (§4.4) with a per-proc id that COLLIDES with an
    ///   unrelated record (TKlkKons), and the evaluator resolved that global
    ///   id WITHOUT re-applying the §6.41 "declares the field?" discard, so
    ///   the colliding record pre-empted the first-hop recovery; and (§6.43)
    ///   the nested .OS member carries TypeIdx=0 with an unresolvable type
    ///   id, so the §6.36 size+next-field re-prime is ambiguous for the
    ///   common leaf "Name" (unique for the rare "MajorVersion"), fixed by
    ///   the T&lt;outerStem&gt;&lt;member&gt; convention. Pins the
    ///   reader-level preconditions both consumer guards rely on; the
    ///   end-to-end walk is verified live.
    /// </summary>
    [Test]
    procedure TestComputerLocalRecordBridgePreconditions;
    [Test]
    procedure TestTfwLocalTypeIndexResolvesViaUnitImports;
    [Test]
    procedure TestTfwEveryLocalMatchesItsRecord;
    [Test]
    procedure TestTfwNamesBeyondAscii;
    [Test]
    procedure TestTfwDeclaredClassChainOfSelf;
    [Test]
    procedure TestTfwParentsOfClasses;
    [Test]
    procedure TestTfwPropertiesFromDefinitions;
    [Test]
    procedure TestTfwFieldsFromDefinitions;
    /// <summary>
    ///   The size of every field is the size of its type, no field of a
    ///   class reaches into the next one and none of a record beyond the
    ///   record; every definition has a size of its tag and every ordinal
    ///   type a base that is at least as wide.
    ///   <para>Fields whose type is the first definition of its unit,
    ///   where bytes in front of the definition follow the grammar as well
    ///   (TRsmTypeDefWalker.SettleStart): CMigrationBase.FTasks is a
    ///   dynamic array and TTextEditor.FIMELayout an object, each as wide
    ///   as a pointer -- read from the false start they were a WideString
    ///   of 404,224 bytes and a class of 391. In the Win64 file the field
    ///   pivot of TArray.TQuickSortPartitionHelper&lt;TDictFieldInfo&gt;
    ///   is a record of 9 bytes, the distance to the end of its record; it
    ///   was one of 1152, read from the last byte of the type number in
    ///   front of the definition.</para>
    ///   <para>Units of constants of the Win64 file: the first definition
    ///   of Tfw.Ah.Typ is a subrange of one byte whose base is the
    ///   definition behind it. The end of the record of the unit's unwind
    ///   data, read as a pointer of 20 bytes, was counted as the first one
    ///   in 39 units and moved their type numbers by one.</para>
    /// </summary>
    [Test]
    procedure TestTfwFieldSizes;
    [Test]
    procedure TestTfwClassesByNameAndUnit;
  end;

  /// Tests against the Taifun Test.Lib DUnitX runner (`Test.Lib.exe`,
  /// ~172 MB exe / ~240 MB .rsm). Shares the base's one-time reader /
  /// map / phase-timing machinery — additional Test.Lib tests added here
  /// reuse the single `FReader` loaded in [SetupFixture] rather than each
  /// re-loading the multi-second fixture.
  [TestFixture]
  TRsmTestLibTests = class(TRsmHeavyFixtureTests)
  // The §6.31 corpus: a real binary whose classes follow the codebase's
  // 'C'-prefix convention (CJwksValidator et al.) — TFW is all
  // 'T'-prefixed and so cannot exercise the convention-free
  // class-discovery gate. Lives in the in-repo, project-relative
  // RsmTaifunData folder, resolved at runtime by the unit-level
  // TestLibExePath function below.
  public
    /// One-time setup: loads Test.Lib.rsm (+ .map) once via the base.
    [SetupFixture]
    procedure SetupFixture;
    /// Frees the shared reader / map / phase table.
    [TearDownFixture]
    procedure TearDownFixture;

    /// <summary>
    ///   §6.31 PIN (large binary). The convention-free class-discovery
    ///   gate finds the 'C'-prefixed CJwksValidator in Test.Lib.rsm with
    ///   its fields at the right instance offsets (FCache @4,
    ///   FExpectedTenantId @16 — matching the live VMT layout that
    ///   "evaluate V.FExpectedTenantId" reads). Confirms the retired
    ///   'T'-prefix crutch fix holds at large-binary scale, not just on
    ///   the small DebugTarget fixture.
    /// </summary>
    [Test]
    procedure TestLargeBinaryNonTClassDiscovered;

    /// <summary>
    ///   §6.33 SHAPE PIN (large binary). Pins the decoded body=9
    ///   managed-reference $2C field-record layout for
    ///   CJwksValidator.FExpectedTenantId in Test.Lib.rsm: After+3 is
    ///   the single-byte UnicodeString id ($04) and After+4 is 2x the
    ///   field's instance offset (positional, not a type-id byte). The
    ///   typing of the fields is pinned separately by
    ///   TestCJwksValidatorFieldsAreTyped; this pins the byte shape only.
    /// </summary>
    [Test]
    procedure TestExpectedTenantIdFieldRecordShapePinned;

    /// <summary>
    ///   The three string fields of CJwksValidator are typed by their
    ///   type number: it resolves to UnicodeString in the unit of the
    ///   class, which is what the evaluator formats a field by
    ///   (AutoDetectFormatterName), so a bare
    ///   `evaluate ...FExpectedTenantId` shows a string. FCache, a
    ///   field of a class type, is typed with that class.
    ///   <para>This test was TestWideBlockNameSetBindsCJwksValidatorStrings
    ///   and asserted the primitive type id $04 for the three fields,
    ///   which a pass gave them that matched a block of field records to
    ///   a class by the set of its member names (Format.md §4.9
    ///   "Removed"). Since the owner number of a field record is read,
    ///   the block has an owner and that pass no longer touched the
    ///   class: the assertion was red at the commit before the pass was
    ///   removed, unnoticed where Test.Lib.exe is missing and the
    ///   fixture is skipped.</para>
    /// </summary>
    [Test]
    procedure TestCJwksValidatorFieldsAreTyped;

    /// <summary>
    ///   The type definitions of the second large corpus: every unit
    ///   that registers a type has its run of definitions, each run
    ///   confirmed by a member that names its own type. Nine units of
    ///   this program had none: their test methods carry up to 155
    ///   [TestCase] attributes, and the walk took a count above sixteen
    ///   for a chance hit (Format.md §4.21). Named: Test.Base.Utils with
    ///   its 2,072 definitions, and the definition of TestLicense in
    ///   Test.Base.License, whose members name their own type.
    /// </summary>
    [Test]
    procedure TestTypeDefinitions;
    [Test]
    procedure TestNamesBeyondAscii;

    /// <summary>
    ///   The fields of the second large corpus, from the type
    ///   definitions: every struct a definition leads to lists the named
    ///   fields of that definition and nothing else, and what no
    ///   definition leads to is a helper or the second listing of a
    ///   record (CheckFieldsAgainstDefinitions). The classes of this
    ///   corpus begin with a C; CJwksValidator lists exactly its five
    ///   fields.
    ///   <para>Leakage guard: TComparer&lt;System.AnsiChar&gt; declares
    ///   no field and lists none -- the scan in front of the class name
    ///   gave it seven of its neighbours --, and
    ///   TEnumerableBase&lt;System.Boolean&gt; lists its one.</para>
    /// </summary>
    [Test]
    procedure TestFieldsFromDefinitions;
    /// The size of every field is the size of its type (CheckFieldSizes).
    [Test]
    procedure TestFieldSizes;
  end;

implementation

const
  // Floors of TestTfwClosureClasses. Measured: 3,049 classes of captured
  // variables with 4,213 fields on both platforms, 2,302 (Win32 file) and
  // 2,301 (Win64 file) of the fields typed with a class or record; the
  // __frame of 2,756 of 2,757 routines and the Self of 3,644 of 3,645
  // bodies lead to such a class in the Win32 file, all 2,765 and 3,649 in
  // the Win64 file.
  TfwClosureClassFloor        = 2900;
  TfwClosureFieldFloor        = 4000;
  TfwClosureStructTypedFloor  = 2200;
  TfwClosureFrameFloorPercent = 99;
  // Floors of TestTfwMemberTypingCoverage. Measured with generic-instance
  // $2A entries (third head byte $08) and FindInstanceStruct: 214,188 of
  // 224,094 members (Win32 file, 95.6 %) and 214,102 of 223,549 (Win64
  // file, 95.8 %) carry a type index; 69,395 / 70,082 are typed with a
  // class or record.
  TfwMemberIndexFloorPercent = 92;
  TfwMemberStructTypedFloor  = 65000;

// Heavy-fixture corpus location. The TFW / Test.Lib binaries (+ their
// .map / .rsm sidecars) live in-repo under Projects\DPT\Test\RsmTaifunData
// (current builds, committed alongside the tests) rather than at a
// machine-specific absolute path. Resolved CWD-relative with the same
// two-form fallback ResolveExePath uses: the build host runs with the
// repo root as CWD, a direct run from the Test dir does not.
function RsmTaifunDataPath(const AFile: String): String;
begin
  Result := ExpandFileName('Projects\DPT\Test\RsmTaifunData\' + AFile);
  if not TFile.Exists(Result) then
    Result := ExpandFileName('RsmTaifunData\' + AFile);
end;

function TfwExePath: String;      
begin 
  Result := RsmTaifunDataPath('TFW.exe'); 
end;

function TfwMapPath: String;      
begin 
  Result := RsmTaifunDataPath('TFW.map'); 
end;

function TfwWin64ExePath: String; 
begin 
  Result := RsmTaifunDataPath('TFW.Win64.Debug.exe'); 
end;

function TfwWin64MapPath: String; 
begin 
  Result := RsmTaifunDataPath('TFW.Win64.Debug.map'); 
end;

function TestLibExePath: String;  
begin 
  Result := RsmTaifunDataPath('Test.Lib.exe'); 
end;

{ TRsmHeavyFixtureTests }

function TRsmHeavyFixtureTests.ShouldSkip: Boolean;
begin
  Result := FSkipReason <> '';
  if Result then
    Assert.Pass(FSkipReason);
end;

function TRsmHeavyFixtureTests.LoadPrimaryFixture(
  const AExePath, ALabel: String): Boolean;
var
  TotalSW: TStopwatch;
  PhaseSW: TStopwatch;
  LogPath: String;
  W      : TStreamWriter;
  I      : Integer;
  MapPath: String;
begin
  FSkipReason := '';
  if not TFile.Exists(AExePath) then
  begin
    FSkipReason := Format(
      'WARNING: %s tests SKIPPED -- fixture not found at "%s". The ' +
      'large-binary pins / perf-regression budgets cannot be exercised ' +
      'without it.', [ALabel, AExePath]);
    Writeln(FSkipReason);
    Exit(False);
  end;

  // Announce the fixture identity before the multi-second load starts.
  // The same line goes into dpt.log so a post-mortem comparison across
  // runs can match different .rsm sizes to different timings.
  FFixtureRsm := ChangeFileExt(AExePath, '.rsm');
  FFixtureMB := 0;
  if TFile.Exists(FFixtureRsm) then
    FFixtureMB := TFile.GetSize(FFixtureRsm) / (1024 * 1024);
  FFixtureLine := Format('  fixture: exe=%s  rsm=%s (%.1f MB)',
    [AExePath, FFixtureRsm, FFixtureMB]);
  Writeln(FFixtureLine);

  FPhaseTable   := TStringList.Create;
  FPhaseTimings := Collections.NewPlainKeyValue<String, Int64>;
  FReader       := TRsmReader.Create;

  PhaseSW := TStopwatch.StartNew;
  FReader.OnPhase :=
    procedure(APhase: String)
    begin
      PhaseSW.Stop;
      FPhaseTable.Add(Format('  %-32s %d ms',
        [APhase, PhaseSW.ElapsedMilliseconds]));
      FPhaseTimings[APhase] := PhaseSW.ElapsedMilliseconds;
      PhaseSW := TStopwatch.StartNew;
    end;
  TotalSW := TStopwatch.StartNew;
  FReader.LoadFromFile(AExePath);
  TotalSW.Stop;
  FTotalLoadMs := TotalSW.ElapsedMilliseconds;

  // Mirror the timings into dpt.log (the file the user already tails for
  // live progress) and echo to stdout so the DUnitX runner captures them.
  var Summary: String := Format('%s [%s-diag] total=%d ms  procs=%d  classes=%d',
    [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz', Now), ALabel,
     Integer(FTotalLoadMs), FReader.Procs.Count, FReader.Classes.Count]);
  LogPath := ChangeFileExt(ParamStr(0), '') + '.log';
  try
    W := TStreamWriter.Create(LogPath, True, TEncoding.UTF8);
    try
      W.WriteLine(Summary);
      W.WriteLine(FFixtureLine);
      for I := 0 to FPhaseTable.Count - 1 do
        W.WriteLine(FPhaseTable[I]);
    finally
      W.Free;
    end;
  except
    // diagnostics must never throw
  end;
  Writeln(Summary);
  for I := 0 to FPhaseTable.Count - 1 do
    Writeln(FPhaseTable[I]);

  // The sibling .map is shared by tests that tie a decoded value back to
  // ground-truth RVAs; load it once here when present.
  MapPath := ChangeFileExt(AExePath, '.map');
  if TFile.Exists(MapPath) then
    FMap := TMapFileParser.Create(MapPath);

  Result := True;
end;

procedure TRsmHeavyFixtureTests.CheckFieldSizes(AReader: TRsmReader; const ATag: String; AMinFields: Integer);
var
  BehindFirst: Integer;
  Definitions: Integer;
  Empty      : Integer;
  Fields     : Integer;
  LastOfClass: Integer;
  Mismatches : TStringList;
  Ordinals   : Integer;
  Padded     : Integer;
  Unfit      : Integer;
  UnfitList  : TStringList;
begin
  Mismatches := TStringList.Create;
  UnfitList := TStringList.Create;
  try
    RsmCompareFieldSizesWithDefinitions(AReader, Mismatches, 20, Fields, Empty, Padded, LastOfClass);
    Writeln(Format('  [%s] %d fields have the size of their type; %d of a type without bytes, %d in front of padding, ' +
      '%d last of a class', [ATag, Fields, Empty, Padded, LastOfClass]));
    RsmListUnfitDefinitions(AReader, UnfitList, 60, Definitions, Unfit, BehindFirst);
    Writeln(Format('  [%s] %d definitions; %d with a size their tag does not allow, %d of them behind the first of a unit',
      [ATag, Definitions, Unfit, BehindFirst]));
    Writeln(Format('  [%s] the first definition starts at another byte than it was read from in %d units; in %d units a ' +
      'reading in front of the run was not taken for it', [ATag, AReader.Scanner.TypeDefScanner.StartsMoved,
      AReader.Scanner.TypeDefScanner.StartsRefused]));
    for var I: Integer := 0 to UnfitList.Count - 1 do
      Writeln('    ' + UnfitList[I]);
    Assert.AreEqual('', Mismatches.Text.Trim, ATag);
    Assert.IsTrue(Fields >= AMinFields, Format('%s: only %d fields compared', [ATag, Fields]));
    Assert.AreEqual(0, Unfit, ATag + ': definitions of a size their tag does not allow');
    Mismatches.Clear;
    RsmListOrdinalBaseMismatches(AReader, Mismatches, 20, Ordinals);
    Writeln(Format('  [%s] %d ordinal types name another definition of their unit as their base', [ATag, Ordinals]));
    Assert.AreEqual('', Mismatches.Text.Trim, ATag + ': bases of the ordinal types');
  finally
    UnfitList.Free;
    Mismatches.Free;
  end;
end;

procedure TRsmHeavyFixtureTests.CheckFieldsAgainstDefinitions(AReader: TRsmReader; const ATag: String;
  AMinStructs, AMinFields: Integer);
var
  Copies    : Integer;
  Entry     : TRsmUnitTypeEntry;
  Fields    : Integer;
  HasEntry  : Boolean;
  Helpers   : Integer;
  Info      : TRsmClassInfo;
  Mismatches: TStringList;
  Other     : Integer;
  Reached   : TArray<Boolean>;
  State     : String;
  Structs   : Integer;
  U         : Integer;
begin
  Mismatches := TStringList.Create;
  try
    RsmCompareFieldsWithDefinitions(AReader, Mismatches, 20, Structs, Fields, Reached);
    Helpers := 0;
    Copies := 0;
    for var I: Integer := 0 to AReader.Classes.Count - 1 do
    begin
      if Reached[I] then Continue;
      Info := AReader.Classes[I];
      if Info.Kind = skInterface then Continue;
      U := AReader.Scanner.FindSourceFileAt(Info.TypeIdx);
      HasEntry := (U >= 0) and AReader.Scanner.UnitTypes.FindTypeByName(U, Info.Name, Entry);
      if Info.Kind = skClass then
      begin
        if HasEntry and (AReader.Scanner.TypeDefTagOf(U, Entry.Number) = TRsmTypeDefTag.HELPER) and
           (Info.Members.Count = 0) then
          Inc(Helpers)
        else if Mismatches.Count < 20 then
        begin
          if not HasEntry then
            State := 'no type entry of that name in its unit'
          else
            State := Format('type %d of its unit, definition tag $%.2x', [Entry.Number,
              AReader.Scanner.TypeDefTagOf(U, Entry.Number)]);
          Mismatches.Add(Format('%s of "%s": a class with %d members that no definition leads to (%s)',
            [Info.Name, Info.UnitName, Info.Members.Count, State]));
        end;
      end
      else
      begin
        Other := -1;
        if HasEntry then
          Other := AReader.DescribeUnitType(U, RsmTypeIndexOfNumber(Entry.Number)).StructIdx;
        if (Other >= 0) and (Other <> I) then
          Inc(Copies)
        else if Mismatches.Count < 20 then
          Mismatches.Add(Format('%s: a record with %d members that no definition leads to', [Info.Name,
            Info.Members.Count]));
      end;
    end;
    Writeln(Format('  [%s] %d fields of %d structs agree with the definitions; without one: %d helpers, ' +
      '%d second listings of a record', [ATag, Fields, Structs, Helpers, Copies]));
    Assert.IsTrue(Structs >= AMinStructs, Format('%s: only %d structs compared', [ATag, Structs]));
    Assert.IsTrue(Fields >= AMinFields, Format('%s: only %d fields compared', [ATag, Fields]));
    Assert.AreEqual('', Mismatches.Text.Trim, ATag);
  finally
    Mismatches.Free;
  end;
end;

procedure TRsmHeavyFixtureTests.FreePrimaryFixture;
begin
  FreeAndNil(FMap);
  FreeAndNil(FReader);
  FreeAndNil(FPhaseTable);
  FPhaseTimings := nil;
end;

{ TRsmTfwTests }

{$IFDEF CPUX64}
function TRsmTfwTests.ShouldSkipWin64: Boolean;
begin
  // Cascade: if the Win32 fixture is missing the setup bailed early
  // and FScannerWin64 / FReaderWin64 are nil too. Treat both
  // skip-paths uniformly so the test never dereferences a nil reader.
  if (FWin64SkipReason = '') and (FReaderWin64 = nil) then
    FWin64SkipReason := FSkipReason;
  Result := FWin64SkipReason <> '';
  if Result then
    Assert.Pass(FWin64SkipReason);
end;
{$ENDIF}

procedure TRsmTfwTests.SetupFixture;
const
  // Spot-check procs: a handful of named TFW procs whose presence
  // proves the proc decoder didn't silently drop them. The
  // diagnostic output of this list is what we used historically to
  // narrow down which encoding bucket a missing proc fell into.
  SpotProcs: array[0..3] of String = (
    'TFormMain.Create', 'TFormVBh.Create',
    'TFormVBh.CreateGsVBhBridge', 'TFormMain.AfterMenuRebuild');
var
  LogPath: String;
  W      : TStreamWriter;
begin
  // Shared resource load (reader + .map + phase timings + skip state).
  if not LoadPrimaryFixture(TfwExePath, 'TFW') then Exit;
  LogPath := ChangeFileExt(ParamStr(0), '') + '.log';

  // Spot-check the decoder on a handful of named procs from TFW.
  // The MCP-session diagnostic showed FindProcContaining missing
  // for the user's breakpoint, so we cross-reference what the
  // reader actually stored against the addresses the .map gives
  // for the same procs. Mismatch or SegmentOffset = 0 here proves
  // the decoder still drops them; a correct value indicates a
  // downstream issue (size table, lookup, sort).
  var SpotLine: String;
  for var Sp in SpotProcs do
  begin
    var Pi := FReader.FindProcByName(Sp);
    if Pi >= 0 then
    begin
      var SpProc := FReader.Procs[Pi];
      SpotLine := Format('  spot: %-36s idx=%d  seg=0x%x  size=%d  locals=%d',
        [Sp, Pi, SpProc.SegmentOffset, SpProc.Size, SpProc.Locals.Count]);
      Writeln(SpotLine);
      try
        W := TStreamWriter.Create(LogPath, True, TEncoding.UTF8);
        try W.WriteLine(SpotLine); finally W.Free; end;
      except end;
      for var Li := 0 to SpProc.Locals.Count - 1 do
      begin
        var L := SpProc.Locals[Li];
        var KindStr: String;
        case L.Kind of
          lkBpRel:    KindStr := 'bp';
          lkRegister: KindStr := 'reg';
        else
          KindStr := '?';
        end;
        SpotLine := Format('    local[%d] %-12s kind=%s  bp=%d  reg=%d  typeIdx=0x%x',
          [Li, L.Name, KindStr, L.BpOffset, L.RegParamIdx, L.TypeIdx]);
        Writeln(SpotLine);
        try
          W := TStreamWriter.Create(LogPath, True, TEncoding.UTF8);
          try W.WriteLine(SpotLine); finally W.Free; end;
        except end;
      end;
    end
    else
    begin
      SpotLine := Format('  spot: %-36s <not in reader>', [Sp]);
      Writeln(SpotLine);
      try
        W := TStreamWriter.Create(LogPath, True, TEncoding.UTF8);
        try W.WriteLine(SpotLine); finally W.Free; end;
      except end;
    end;
  end;

  {$IFDEF CPUX64}
  // Win64 fixture for §6.2 (proc-address VAs > 2 MB) RE. Loaded only
  // when the test exe is itself 64-bit -- the .rsm is ~1.17 GB and
  // the Win32 process already has the Win32 TFW .rsm mapped, so
  // mapping the Win64 .rsm on top would overrun a 32-bit address
  // space.
  if TFile.Exists(TfwWin64ExePath) then
  begin
    Writeln(Format('  win64-fixture: exe=%s', [TfwWin64ExePath]));
    FReaderWin64 := TRsmReader.Create;
    FReaderWin64.LoadFromFile(TfwWin64ExePath);
    if TFile.Exists(TfwWin64MapPath) then
      FMapWin64 := TMapFileParser.Create(TfwWin64MapPath);
    Writeln(Format('  win64-fixture: procs=%d  classes=%d  is64=%s',
      [FReaderWin64.Procs.Count, FReaderWin64.Classes.Count,
       BoolToStr(FReaderWin64.Scanner.Is64Bit, True)]));
  end
  else
  begin
    FWin64SkipReason := Format(
      'WARNING: §6.2 Win64 tests SKIPPED -- Win64 fixture not found ' +
      'at "%s". Without the > 2 MB-RVA corpus the proc-address ' +
      'decoder cannot be exercised.', [TfwWin64ExePath]);
    Writeln(FWin64SkipReason);
  end;
  {$ENDIF}
end;

procedure TRsmTfwTests.TearDownFixture;
begin
  {$IFDEF CPUX64}
  FreeAndNil(FMapWin64);
  FreeAndNil(FReaderWin64);
  {$ENDIF}
  FreePrimaryFixture;  // base: frees FMap / FReader / FPhaseTable
end;

procedure TRsmTfwTests.TestTfwLoadDiagnostic;
const
  // Total budget: the post-fix load was ~24 s on the developer
  // machine at the time of the original calibration. Allow 3x for
  // CI / cold-cache / slower disks but trip well below the 425 s
  // pre-fix value. A regression past this will get caught at the
  // next test run instead of surfacing as a frozen MCP session
  // minutes after deploy. Raised 90 -> 150 s post-§6.16 (cap raise
  // 128 -> 2048 in the field-discovery walk) + §6.21 (cross-unit
  // symbol-import table decoding adds modest per-byte cost in
  // ScanSymbolStream and per-segment alloc afterwards).
  HardLimit  = 150 * 1000;
  // Per-phase budgets, picked so each O(N^2) regression we just
  // killed (insertion-sort on 200k procs, per-byte String alloc
  // in the struct scan) trips its own assertion with a clear
  // message. Each is roughly 5-10x the observed post-fix value.
  // Names must match the strings emitted by OnPhase in
  // TRsmReader (ScanSymbolStream / ScanTypeDefinitions / RecomputeProcSizes /
  // DiscoverAndParseAllStructs / ScanTypeRegistry /
  // DeriveClassParents / ResolveDeclaredMembers); a typo here silently
  // passes.
  // Raised 45 -> 90 s post-§6.16 (field-discovery cap 128 -> 2048
  // lifts the trailer-scan cost into the 50-65 s band on cold-
  // cache Win32/Win64 runs against TFW.rsm) + §6.21 (the new
  // $64-anchored byte walk allocates segment lists this phase
  // then walks past). The 90 s budget still catches an O(N^2)
  // regression (the pre-fix value was ~200 s) while accepting
  // the cumulative feature cost.
  PhaseBudget_DiscoverAndParseAllStructs   = 90 * 1000;
  PhaseBudget_RecomputeProcSizes           = 20 * 1000;
  // What is left of the phase that linked the fields from their records
  // (LinkMemberTypeIdsFromFormatA, 25 s): one search for the tag of the
  // type registry through the file, 0.13 to 0.17 s on TFW.
  PhaseBudget_ScanTypeRegistry             = 3 * 1000;
  PhaseBudget_DeriveClassParents           = 30 * 1000;
  // ScanSymbolStream now also processes $25 enum-constant records
  // (both program-local $0A and cross-unit $8A forms) and $2A
  // type-registry entries inline for the cross-unit enum alias
  // linking. Each adds modest per-byte work that on TFW-class
  // binaries (800MB+ RSM) lifts the phase from ~7s baseline to
  // ~13s; raise the budget to 20s so the test still catches a
  // genuine O(N^2) regression while accepting the new feature
  // cost.
  PhaseBudget_ScanSymbolStream             = 20 * 1000;
  // A phase of its own, added with the type definitions: it finds each
  // unit's run of definitions and reads every definition once (TFW:
  // 2.6 million on Win32, 5 million on Win64) -- about 2 s. The work is
  // linear in the definitions and cannot be had from an earlier phase, so
  // it is new cost, not a regression of an old one; no other budget and
  // not the hard limit were touched for it. The budget is what catches
  // the quadratic form this phase had while it was written: copying the
  // joined walk for every candidate start took 24.6 s here.
  PhaseBudget_ScanTypeDefinitions          = 10 * 1000;
  // A phase of its own, added with the properties from the type
  // definitions: it reads the members of every definition of a class or
  // record once and looks up what each property reads (TFW: 71 thousand
  // properties of 15.6 thousand structs) -- about 0.4 s. It took the place
  // of the pass that searched the bytes around each struct for property
  // records, which had no budget; no other budget and not the hard limit
  // were touched for it. The budget catches a lookup that goes through
  // all definitions of a unit for each property instead of once.
  PhaseBudget_ResolveDeclaredMembers       = 5 * 1000;
var
  PhaseMs: Int64;
begin
  if ShouldSkip then Exit;

  // Sanity-check the fixture identity before we trust the perf
  // budgets below. A "TFW.exe" pointing at a hello-world build
  // would silently pass every budget because its sub-MB .rsm
  // takes ~0 ms in every phase -- a useless green light. Require
  // a large sidecar AND a six-figure proc count so a wrong
  // fixture trips here with a clear message instead.
  Assert.IsTrue(FFixtureMB > 50,
    Format('Fixture .rsm is suspiciously small (%.1f MB). The ' +
           'perf-regression test needs a multi-hundred-MB sidecar ' +
           'to exercise the bulk-scan hot paths; the budgets below ' +
           'are meaningless on a tiny fixture.', [FFixtureMB]));

  Assert.IsTrue(FTotalLoadMs < HardLimit,
    Format('RSM load on TFW exceeded %d ms (took %d ms) -- ' +
           'check phase timings in dpt.log for the stalled section.',
      [HardLimit, FTotalLoadMs]));

  // Identity sanity-check (continued from the .rsm-size guard at
  // the top): a TFW-class fixture must surface six-figure proc
  // and four-figure class counts. The previous "> 1000" gate
  // would have happily accepted a much smaller binary as the
  // fixture, masking the fact that the perf budgets are no
  // longer exercising the bulk-scan paths they were tuned for.
  Assert.IsTrue(FReader.Procs.Count > 100000,
    Format('Fixture produced only %d procs; expected >100k. ' +
           'Likely pointing at a much smaller binary than the ' +
           'TFW-class fixture this test is calibrated for.',
      [FReader.Procs.Count]));
  Assert.IsTrue(FReader.Classes.Count > 1000,
    Format('Fixture produced only %d classes; expected >1000.',
      [FReader.Classes.Count]));

  // Per-phase regression guards. Each budget is well above the
  // post-fix value (~0.5-12 s) but far below the broken-state
  // value (~180-200 s) so a future O(N^2) creeping back into
  // any one phase trips here with a specific failure message
  // rather than a generic "load too slow". Parallel arrays
  // pair name and budget by index -- a small struct would be
  // tidier, but Delphi forbids declaring local record types
  // inline inside a procedure body.
  var BudgetNames: TArray<String> := [
    'ScanSymbolStream',
    'ScanTypeDefinitions',
    'RecomputeProcSizes',
    'DiscoverAndParseAllStructs',
    'ScanTypeRegistry',
    'DeriveClassParents',
    'ResolveDeclaredMembers'
  ];
  var BudgetMs: TArray<Int64> := [
    PhaseBudget_ScanSymbolStream,
    PhaseBudget_ScanTypeDefinitions,
    PhaseBudget_RecomputeProcSizes,
    PhaseBudget_DiscoverAndParseAllStructs,
    PhaseBudget_ScanTypeRegistry,
    PhaseBudget_DeriveClassParents,
    PhaseBudget_ResolveDeclaredMembers
  ];
  for var Bi := 0 to High(BudgetNames) do
  begin
    Assert.IsTrue(FPhaseTimings.TryGetValue(BudgetNames[Bi], PhaseMs),
      Format('Phase "%s" not reported by the reader -- the OnPhase ' +
             'name may have been renamed; update this test to match.',
        [BudgetNames[Bi]]));
    Assert.IsTrue(PhaseMs < BudgetMs[Bi],
      Format('Phase "%s" exceeded budget: took %d ms (budget %d ms). ' +
             'A perf regression likely reintroduced an O(N^2) loop -- ' +
             'inspect the phase against its post-fix baseline.',
        [BudgetNames[Bi], PhaseMs, BudgetMs[Bi]]));
  end;
end;

procedure TRsmTfwTests.TestKonsMisLocalRecordBridgePreconditions;
var
  KmCls, Pi, KmLocalIdx, AliasIdx: Integer;
  KmTypeIdx                      : UInt32;
  HasName, HasTyp                : Boolean;
begin
  if ShouldSkip then Exit;

  // 1. TKonsMis is discovered as a UNIQUE record carrying Name + Typ.
  //    (Members asserted by NAME, not offset, to stay build-stable.)
  KmCls := FReader.FindClassByName('TKonsMis');
  Assert.IsTrue(KmCls >= 0, 'TKonsMis must be discovered as a struct');
  Assert.AreEqual(Ord(skRecord), Ord(FReader.Classes[KmCls].Kind),
    'TKonsMis must be a record');
  HasName := False;
  HasTyp  := False;
  for var M := 0 to FReader.Classes[KmCls].Members.Count - 1 do
  begin
    if SameText(FReader.Classes[KmCls].Members[M].Name, 'Name') then HasName := True;
    if SameText(FReader.Classes[KmCls].Members[M].Name, 'Typ')  then HasTyp  := True;
  end;
  Assert.IsTrue(HasName and HasTyp,
    'TKonsMis must carry the Name and Typ members the dotted walk targets');
  var KmCount: Integer := 0;
  for var Q := 0 to FReader.Classes.Count - 1 do
    if SameText(FReader.Classes[Q].Name, 'TKonsMis') then Inc(KmCount);
  Assert.AreEqual(Integer(1), KmCount,
    'TKonsMis must be uniquely discovered (so a name-based bind, if ever ' +
    'added, would be unambiguous)');

  // 2. The KonsMis local exists with a real in-frame offset -- §6.40 holds
  //    (a small negative slot, NOT the -10000 synthesized fallback nor the
  //    pre-fix out-of-frame -1535).
  Pi := FReader.FindProcByName('CKonsMisDict.DataLoad');
  Assert.IsTrue(Pi >= 0, 'CKonsMisDict.DataLoad must be in the reader');
  KmTypeIdx  := 0;
  KmLocalIdx := -1;
  for var Li := 0 to FReader.Procs[Pi].Locals.Count - 1 do
    if SameText(FReader.Procs[Pi].Locals[Li].Name, 'KonsMis') then
    begin
      KmLocalIdx := Li;
      KmTypeIdx  := FReader.Procs[Pi].Locals[Li].TypeIdx;
    end;
  Assert.IsTrue(KmLocalIdx >= 0, 'KonsMis local must be present');
  Assert.IsTrue(FReader.Procs[Pi].Locals[KmLocalIdx].BpOffset > -1000,
    '§6.40: KonsMis must decode to a real in-frame slot, not the fallback');

  // 3. WHY THE RAW NUMBER MUST NOT BE USED: the local''s type number
  //    counts within its unit; taken as a file-wide registry id it
  //    resolves to an unrelated struct or nowhere. The dotted walk asks
  //    the declared type first (PKonsMis -> TKonsMis, pinned by
  //    TestTfwTypeIndexConsumers); the T<localName> bridge of §6.41 is
  //    what remains for a local whose declaration cannot be located.
  AliasIdx := FReader.FindClassIdxByRsmTypeId(KmTypeIdx);
  Assert.AreNotEqual(KmCls, AliasIdx,
    '§6.41: the type number of KonsMis, taken as a file-wide id, must not ' +
    'resolve to TKonsMis (it is an index of its unit)');

  // 4. The §6.36 field-name fallback cannot disambiguate: Name is shared
  //    by many records, so its unique-match guard can never fire.
  Assert.IsTrue(Length(FReader.FindRecordsByMemberName('Name')) > 1,
    'Name must be ambiguous across records (defeats the §6.36 fallback)');
end;

procedure TRsmTfwTests.TestComputerLocalRecordBridgePreconditions;
var
  TCompIdx, TCompOSIdx, GCls: Integer;
  GId                       : UInt32;
  M                         : TRsmClassMember;
begin
  if ShouldSkip then Exit;

  // 1. The records the Computer.OS.Name dotted walk must reach are all
  //    discovered (asserted by NAME, not offset, to stay build-stable).
  TCompIdx := FReader.FindClassByName('TComputer');
  Assert.IsTrue(TCompIdx >= 0, 'TComputer must be discovered as a struct');
  Assert.AreEqual(Ord(skRecord), Ord(FReader.Classes[TCompIdx].Kind),
    'TComputer must be a record');
  Assert.IsTrue(FReader.FindClassMember('TComputer', 'OS', M),
    'TComputer must declare OS (the first record hop)');
  Assert.IsTrue(FReader.FindClassMember('TComputer', 'Name', M),
    'TComputer must declare Name (single-hop Computer.Name probe)');

  TCompOSIdx := FReader.FindClassByName('TComputerOS');
  Assert.IsTrue(TCompOSIdx >= 0, 'TComputerOS (the .OS sub-record) must be discovered');
  Assert.IsTrue(FReader.FindClassMember('TComputerOS', 'Name', M),
    'TComputerOS must declare Name (the leaf: Computer.OS.Name -> "Windows 11")');

  // 2. The correct recovery resolves TComputer: the proximity/T<global>
  //    helper that the §6.42 guard must reach returns exactly TComputer.
  Assert.AreEqual(TCompIdx,
    FReader.FindBestRecordForGlobalAndField('Computer', 'OS'),
    'FindBestRecordForGlobalAndField(Computer,OS) must resolve TComputer -- ' +
    'the recovery the §6.42 guard unblocks');

  // 3. WHY THE §6.42 GUARD IS LOAD-BEARING: the Computer stack-local is
  //    also republished into the global map (§4.4), and that per-proc id
  //    COLLIDES with an unrelated registry record (TKlkKons on this
  //    corpus) that declares neither OS nor Name. Before §6.42 the
  //    evaluator resolved this global id via FindClassIdxByRsmTypeId
  //    WITHOUT re-applying the §6.41 "declares the field?" discard, so the
  //    colliding record (>=0) pre-empted the recovery in (2) and the
  //    T<localName> bridge -> "Could not navigate". Pin the collision so a
  //    future build that changes it flags that this precondition shifted.
  GId  := FReader.FindGlobalTypeIdx('Computer');
  Assert.AreNotEqual<UInt32>(0, GId,
    'Computer must be republished into the global map (§4.4) -- the source ' +
    'of the colliding id the §6.42 guard discards');
  GCls := FReader.FindClassIdxByRsmTypeId(GId);
  Assert.IsTrue(GCls >= 0,
    '§6.42: the global-republished id must resolve to a (wrong) record on ' +
    'this corpus -- the collision that necessitates the guard');
  Assert.AreNotEqual(TCompIdx, GCls,
    '§6.42: the global-republished id must NOT resolve to TComputer (it is a ' +
    'per-proc ref, not the registry primary -- §4.2 limit)');
  Assert.IsFalse(FReader.FindClassMember(FReader.Classes[GCls].Name, 'OS', M),
    '§6.42: the colliding record must NOT declare OS, so the guard''s ' +
    '"declares the field?" test drops it and lets the recovery in (2) run');

  // 4. §6.43 (the nested-record re-prime). The .OS member is typed by
  //    the type number of its $2C field record, resolved in the unit
  //    that declares TComputer: it names TComputerOS, so the walk
  //    re-primes by struct and Computer.OS.Name no longer depends on a
  //    bridge. The size+next-field bridge stays pinned as what it is: a
  //    fallback that is AMBIGUOUS for the common leaf "Name" and UNIQUE
  //    for the rare "MajorVersion" -- which is why Computer.OS.Name
  //    failed while Computer.OS.MajorVersion worked before the member
  //    had a type.
  Assert.IsTrue(FReader.FindClassMember('TComputer', 'OS', M),
    'TComputer.OS member must resolve');
  Assert.AreEqual(TCompOSIdx, FReader.FindStructByTypeIdx(M.TypeIdx),
    '§6.43: the nested-record member must be typed TComputerOS by its field record');
  Assert.AreEqual(-1, FReader.FindRecordBySizeAndMemberName(M.Size, 'Name'),
    '§6.43: the size+next-field bridge is AMBIGUOUS for "Name" (multiple ' +
    'same-size records declare it)');
  Assert.IsTrue(FReader.FindRecordBySizeAndMemberName(M.Size, 'MajorVersion') >= 0,
    '§6.43 control: the same bridge is UNIQUE for the rare leaf "MajorVersion"');
  // The §6.43 convention target resolves TComputerOS deterministically,
  // independent of the leaf name.
  Assert.AreEqual(FReader.FindClassByName('TComputerOS'),
    FReader.FindClassByName('T' + 'Computer' + 'OS'),
    'sanity: the T<outerStem><member> convention name IS TComputerOS');
  Assert.IsTrue(FReader.FindClassMember('TComputerOS', 'Name', M),
    '§6.43: the convention-resolved sub-record declares the leaf "Name" -- ' +
    'the deterministic signal the size+name bridge lacked');
end;

/// <summary>
///   §4.17 "Type index" pin on the large corpus. The type number in a
///   <c>$20</c> .. <c>$23</c> sub-record counts the type-import entries
///   of the routine's unit; this checks that the import walk reaches the
///   end of every unit's block in TFW and that parameters and locals of
///   known routines come back with their declared type names. The same
///   type has a different number in another unit (<c>TComponent</c> in
///   <c>Tfw.Ad.Form</c> and in <c>Tfw.Main.Form</c>), and one unit's
///   number read in the other unit names a different type, which is the
///   guard against treating the number as file-wide. Names and
///   relationships only, no offsets or fixed numbers.
/// </summary>
procedure TRsmTfwTests.TestTfwLocalTypeIndexResolvesViaUnitImports;

  function FindLocal(AReader: TRsmReader; AProcIdx: Integer; const AName: String;
    out ALocal: TRsmLocal): Boolean;
  var
    Locals: IList<TRsmLocal>;
  begin
    Result := False;
    Locals := AReader.Procs[AProcIdx].Locals;
    if Locals = nil then Exit;
    for var L := 0 to Locals.Count - 1 do
      if SameText(Locals[L].Name, AName) then
      begin
        ALocal := Locals[L];
        Exit(True);
      end;
  end;

  function ProbeTypeIdx(AReader: TRsmReader; const ATag, AProc, ALocal,
    AExpectedType: String; out AProcIdx: Integer): UInt32;
  var
    Loc     : TRsmLocal;
    TypeName: String;
  begin
    AProcIdx := AReader.FindProcByName(AProc);
    Assert.IsTrue(AProcIdx >= 0, Format('%s: routine %s not found', [ATag, AProc]));
    Assert.IsTrue(FindLocal(AReader, AProcIdx, ALocal, Loc),
      Format('%s: %s has no parameter or local %s', [ATag, AProc, ALocal]));
    Assert.AreEqual(Ord(tioImported),
      Ord(AReader.ResolveProcTypeIndex(AProcIdx, Loc.TypeIdx, TypeName)),
      Format('%s: type of %s.%s is not an imported type', [ATag, AProc, ALocal]));
    Assert.AreEqual(AExpectedType, TypeName,
      Format('%s: type name of %s.%s', [ATag, AProc, ALocal]));
    Result := Loc.TypeIdx;
  end;

  procedure Check(AReader: TRsmReader; const ATag: String; AMinResolvedPercent: Integer);
  var
    AdIdx, AdProc, MainIdx, MainProc, OtherProc: Integer;
    Complete, Resolved, WithIndex            : Integer;
    Loc                                      : TRsmLocal;
    SrcFiles                                 : IList<TRsmSourceFile>;
    TypeName                                 : String;
  begin
    // 1. The walk reads every unit's import block to its end.
    SrcFiles := AReader.SourceFiles;
    Assert.IsTrue(SrcFiles.Count > 4000,
      Format('%s: only %d source files', [ATag, SrcFiles.Count]));
    Complete := 0;
    for var I := 0 to SrcFiles.Count - 1 do
      if SrcFiles[I].TypeImportsComplete then
        Inc(Complete)
      else
        Writeln(Format('  %s: type-import walk stopped early in %s after %d entries',
          [ATag, SrcFiles[I].UnitName, Length(SrcFiles[I].TypeImportOffsets)]));
    Assert.AreEqual(Integer(SrcFiles.Count), Complete,
      Format('%s: the type-import walk did not reach the end of every ' +
             'unit''s import block (units listed above)', [ATag]));

    // 2. Known routines: declared type names of parameters and locals.
    AdIdx := Integer(ProbeTypeIdx(AReader, ATag, 'TFormAd.Create', 'AOwner', 'TComponent', AdProc));
    ProbeTypeIdx(AReader, ATag, 'TFormAd.Create', 'Access', 'TDataAccess', OtherProc);
    ProbeTypeIdx(AReader, ATag, 'TFormAd.Create', 'Idx', 'Integer', OtherProc);
    ProbeTypeIdx(AReader, ATag, 'CKonsMisDict.DataLoad', 'Table', 'ITableAccess', OtherProc);
    ProbeTypeIdx(AReader, ATag, 'CKonsMisDict.DataLoad', 'KonsMis', 'PKonsMis', OtherProc);
    ProbeTypeIdx(AReader, ATag, 'CKonsMisDict.DataLoad', 'UserGroup', 'TUserGroup', OtherProc);
    ProbeTypeIdx(AReader, ATag, 'CComputerDict.DataLoad', 'Computer', 'PComputer', OtherProc);
    MainIdx := Integer(ProbeTypeIdx(AReader, ATag, 'TFormMain.Create', 'AOwner', 'TComponent', MainProc));

    // 3. The number is per unit: the same type under two numbers, and a
    //    number carried into the other unit names something else.
    Assert.AreNotEqual(AdIdx, MainIdx,
      Format('%s: TComponent has the same type number in Tfw.Ad.Form and ' +
             'Tfw.Main.Form; the per-unit pin needs two different numbers', [ATag]));
    AReader.ResolveProcTypeIndex(MainProc, UInt32(AdIdx), TypeName);
    Assert.AreNotEqual('TComponent', TypeName,
      Format('%s: the Tfw.Ad.Form number of TComponent also names ' +
             'TComponent in Tfw.Main.Form', [ATag]));
    AReader.ResolveProcTypeIndex(AdProc, UInt32(MainIdx), TypeName);
    Assert.AreNotEqual('TComponent', TypeName,
      Format('%s: the Tfw.Main.Form number of TComponent also names ' +
             'TComponent in Tfw.Ad.Form', [ATag]));

    // 4. A type the unit declares itself lies behind the imports; its name
    //    is the one of the unit's own type-registry entry.
    Assert.IsTrue(FindLocal(AReader, MainProc, 'Self', Loc),
      Format('%s: TFormMain.Create has no Self', [ATag]));
    Assert.AreEqual(Ord(tioUnitOwn),
      Ord(AReader.ResolveProcTypeIndex(MainProc, Loc.TypeIdx, TypeName)),
      Format('%s: Self of TFormMain.Create is not a type of its own unit', [ATag]));
    Assert.AreEqual('TFormMain', TypeName,
      Format('%s: name of the unit-own type of Self in TFormMain.Create', [ATag]));

    // 4b. A class whose number needs two bytes outside the $2E / $2F
    //     marker range: Self of TFormAd.Create. The Win64 file stored only
    //     the first of the two bytes as long as the width was guessed.
    Assert.IsTrue(FindLocal(AReader, AdProc, 'Self', Loc),
      Format('%s: TFormAd.Create has no Self', [ATag]));
    Assert.AreEqual(Ord(tioUnitOwn),
      Ord(AReader.ResolveProcTypeIndex(AdProc, Loc.TypeIdx, TypeName)),
      Format('%s: Self of TFormAd.Create (type number $%x) is not a type of its own unit',
        [ATag, Loc.TypeIdx]));

    // 5. Corpus share. Counted over the parameters and locals that belong
    //    to a unit and whose record carries a type number. Every record is
    //    read by the grammar, so what does not resolve is a record of a
    //    form outside it.
    WithIndex := 0;
    Resolved := 0;
    for var P := 0 to AReader.Procs.Count - 1 do
    begin
      var Proc := AReader.Procs[P];
      if (Proc.Locals = nil) or (Proc.SourceFileIdx < 0) then Continue;
      for var L := 0 to Proc.Locals.Count - 1 do
      begin
        Inc(WithIndex);
        if AReader.ResolveProcTypeIndex(P, Proc.Locals[L].TypeIdx, TypeName) <> tioUnknown then
          Inc(Resolved);
      end;
    end;
    Writeln(Format('  %s: %d of %d type numbers resolve (%d%%)',
      [ATag, Resolved, WithIndex, Int64(Resolved) * 100 div WithIndex]));
    Assert.IsTrue(Int64(Resolved) * 100 >= Int64(WithIndex) * AMinResolvedPercent,
      Format('%s: only %d of %d type numbers resolve, expected at least %d%%',
        [ATag, Resolved, WithIndex, AMinResolvedPercent]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32', 99);
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64', 99);
  {$ENDIF}
end;

/// <summary>
///   §4.2 "Sub-record grammar" on the large corpus: what the scanner stored
///   for every parameter and local of TFW is what its record says when it
///   is read as "form 00 n [04] type location" with two prefix varints
///   (Test.DPT.Rsm.SubRecords.AuditSubRecords, a reader of its own). About
///   a million records per file. And which of them hold a reference: the
///   ones with the tag $22, which the Self of a method has when its type
///   is no class, metaclass, interface or pointer.
/// </summary>
/// <summary>
///   Names with a letter outside ASCII, which the compiler writes as
///   UTF-8 (DPT.Rsm.Format.md §4.2 "Names"): TFW has them for parameters,
///   locals, classes and their methods. They are read, and the wider
///   alphabet let nothing in that is no name: in every one of them the
///   characters beyond ASCII are letters, which TFW's own names are and
///   bytes that only pass for a name are not.
/// </summary>
procedure TRsmTfwTests.TestTfwNamesBeyondAscii;

  procedure ExpectLocal(AReader: TRsmReader; const ATag, AProc, ALocal: String);
  var
    Found: Boolean;
  begin
    Found := False;
    for var I: Integer := 0 to AReader.Procs.Count - 1 do
      if (AReader.Procs[I].Name = AProc) and Assigned(AReader.Procs[I].Locals) then
        for var Local: TRsmLocal in AReader.Procs[I].Locals do
          if Local.Name = ALocal then
            Found := True;
    Assert.IsTrue(Found, Format('%s: %s has no %s', [ATag, AProc, ALocal]));
  end;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Names: TNamesBeyondAscii;
  begin
    Names := NamesBeyondAscii(AReader);
    Writeln(Format('  %s: %s%s', [ATag, Names.Summary, Names.Examples]));
    Assert.AreEqual(0, Names.Odd,
      Format('%s: %d names with a character beyond ASCII that is no letter, e.g.%s',
        [ATag, Names.Odd, Names.OddExamples]));
    // This unit has no byte order mark, so a letter beyond ASCII in a
    // string is written as its number.
    ExpectLocal(AReader, ATag, 'CVBhAmUtl.SynchronizePositions', 'AAufma'#$00DF'beleg');
    ExpectLocal(AReader, ATag, 'TVBhAmRaBuRmSelectForm.Create', 'ARaumb'#$00FC'cher');
    Assert.IsTrue(AReader.FindClassByName('COENORMFORMELDeckfl'#$00E4'che') >= 0, ATag + ': the class COENORMFORMELDeckflaeche');
    Assert.IsTrue(AReader.FindProcByName('COENORMFORMELFormel127.GetGrundfl'#$00E4'che') >= 0,
      ATag + ': the method COENORMFORMELFormel127.GetGrundflaeche');
    Assert.AreEqual(AReader.FindProcByName('COENORMFORMELFormel127.GetGrundfl'#$00E4'che'),
      AReader.FindProcByName('coenormformelformel127.getGRUNDFL'#$00C4'CHE'), ATag + ': in another case of the letters');
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwEveryLocalMatchesItsRecord;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Audit: TSubRecordAudit;
  begin
    Audit := AuditSubRecords(AReader);
    Writeln(Format('  %s: %d records audited, %d not readable by the grammar, %d mismatches',
      [ATag, Audit.Checked, Audit.Unreadable, Audit.Mismatches]));
    Writeln(Format('  %s: %s', [ATag, Audit.ReferenceSummary]));
    // Bytes that are no record of a variable and follow the grammar all
    // the same (DPT.Rsm.Format.md §6.103): printed, not asserted.
    if Audit.OutNotByReference > 0 then
      Writeln(Format('  %s: %d out bits without a tag of a reference, e.g.%s',
        [ATag, Audit.OutNotByReference, Audit.OutExamples]));
    if Audit.ResultsNamedOtherwise > 0 then
      Writeln(Format('  %s: %d result records with another name, e.g.%s',
        [ATag, Audit.ResultsNamedOtherwise, Audit.ResultNameExamples]));
    if Audit.TrailersUnread > 0 then
      Writeln(Format('  %s: %d attribute records behind a record that the grammar does not read, e.g.%s',
        [ATag, Audit.TrailersUnread, Audit.TrailerExamples]));
    Assert.IsTrue(Audit.Checked > 500000,
      Format('%s: only %d records audited', [ATag, Audit.Checked]));
    Assert.AreEqual(0, Audit.Unreadable,
      Format('%s: %d of %d parameters and locals do not go back to a record of the grammar, e.g.%s',
        [ATag, Audit.Unreadable, Audit.Checked, Audit.UnreadableExamples]));
    Assert.AreEqual(0, Audit.Mismatches,
      Format('%s: %d of %d parameters and locals differ from their record, e.g.%s',
        [ATag, Audit.Mismatches, Audit.Checked, Audit.Examples]));
    // The Self of a method is a reference by what its type is: never for
    // a class, always for a record.
    Assert.IsTrue(Audit.SelfByDef[TRsmTypeDefTag.CLASS_TYPE] > 100000,
      Format('%s: only %d Self parameters of a class', [ATag, Audit.SelfByDef[TRsmTypeDefTag.CLASS_TYPE]]));
    Assert.IsTrue(Audit.SelfByDef[TRsmTypeDefTag.RECORD_TYPE] > 10000,
      Format('%s: only %d Self parameters of a record', [ATag, Audit.SelfByDef[TRsmTypeDefTag.RECORD_TYPE]]));
    Assert.AreEqual(0, Audit.SelfAgainstRule,
      Format('%s: %d Self parameters are passed against the rule, e.g.%s',
        [ATag, Audit.SelfAgainstRule, Audit.SelfExamples]));
    // The hidden parameter a function returns through.
    Assert.IsTrue(Audit.ResultRecords > 50000,
      Format('%s: only %d result records', [ATag, Audit.ResultRecords]));
    Assert.AreEqual(0, Audit.ParamsLeftOut,
      Format('%s: %d parameter records behind a record of a routine are not among its locals, e.g.%s',
        [ATag, Audit.ParamsLeftOut, Audit.LeftOutExamples]));
    Assert.AreEqual(0, Audit.LocalsLeftOut,
      Format('%s: %d local records behind a record of a routine are not among its locals, e.g.%s',
        [ATag, Audit.LocalsLeftOut, Audit.LeftOutExamples]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwGlobalRecordResolves;

  procedure CheckFieldUniquelyOwnedBy(const AFieldName, AExpectedRecord: String);
  var
    Hits: TArray<Integer>;
  begin
    Hits := FReader.FindRecordsByMemberName(AFieldName);
    Assert.AreEqual(Integer(1), Integer(Length(Hits)),
      Format('FindRecordsByMemberName(%s) must return exactly one ' +
             'record, got %d. Ambiguity here would force the dotted-' +
             'walk to give up on the name-based fallback.',
        [AFieldName, Length(Hits)]));
    Assert.AreEqual(AExpectedRecord, FReader.Classes[Hits[0]].Name,
      Format('Field %s is owned by the wrong record -- expected %s.',
        [AFieldName, AExpectedRecord]));
  end;

var
  Idx: Integer;
begin
  if ShouldSkip then Exit;

  // Pinpoint diagnostic: surface each upstream layer's state
  // before the assertions, so a regression points at the broken
  // layer instead of just "lookup failed".
  var DumpCls: Integer;
  DumpCls := FReader.FindClassByName('TAppCaps');
  Writeln(Format('  tfw-global: TAppCaps    in FClasses idx=%d members=%d',
    [DumpCls, FReader.Classes[DumpCls].Members.Count]));
  Writeln(Format('  tfw-global: TAppCaps    TypeIdx=0x%x (record-name file offset)',
    [FReader.Classes[DumpCls].TypeIdx]));
  // Count how many TAppCaps occurrences are in FClasses -- if more
  // than one, the scanner may have picked the wrong layout.
  var TAppCapsCount: Integer := 0;
  for var Q: Integer := 0 to FReader.Classes.Count - 1 do
    if SameText(FReader.Classes[Q].Name, 'TAppCaps') then
      Inc(TAppCapsCount);
  Writeln(Format('  tfw-global: TAppCaps    occurrences in FClasses=%d',
    [TAppCapsCount]));
  for var M: Integer := 0 to FReader.Classes[DumpCls].Members.Count - 1 do
    Writeln(Format('    [%d] off=%d (0x%x) name=%s',
      [M, FReader.Classes[DumpCls].Members[M].Offset,
       FReader.Classes[DumpCls].Members[M].Offset,
       FReader.Classes[DumpCls].Members[M].Name]));
  Writeln(Format('  tfw-global: TKonsApl    in FClasses idx=%d',
    [FReader.FindClassByName('TKonsApl')]));
  Writeln(Format('  tfw-global: TMdt        in FClasses idx=%d',
    [FReader.FindClassByName('TMdt')]));
  Writeln(Format('  tfw-global: AppCaps             FindGlobalTypeIdx=0x%x',
    [FReader.FindGlobalTypeIdx('AppCaps')]));
  Writeln(Format('  tfw-global: GlobalKonsAplPortal FindGlobalTypeIdx=0x%x',
    [FReader.FindGlobalTypeIdx('GlobalKonsAplPortal')]));
  Writeln(Format('  tfw-global: MdtGlobal           FindGlobalTypeIdx=0x%x',
    [FReader.FindGlobalTypeIdx('MdtGlobal')]));

  // The interface-scope record types must land in FClasses,
  // which is gated on the structural-anchor field scanner
  // accepting non-F-prefixed field names like DbKindName.
  Assert.IsTrue(FReader.FindClassByName('TAppCaps') >= 0,
    'TAppCaps must be discovered as a record');
  Assert.IsTrue(FReader.FindClassByName('TKonsApl') >= 0,
    'TKonsApl must be discovered as a record');
  Assert.IsTrue(FReader.FindClassByName('TMdt') >= 0,
    'TMdt must be discovered as a record');

  // The dotted-walk's name-based fallback resolves
  // GlobalName.FieldName by searching every record for the
  // field name. The agent's repro used AppCaps.DbKindName --
  // that's the structural anchor we verify here.
  CheckFieldUniquelyOwnedBy('DbKindName', 'TAppCaps');

  // FindBestRecordForGlobalAndField is the actual resolver the
  // dotted-walk calls when the encoded-type-id path misses (which
  // is the entire TFW case). Each line below matches a row of the
  // agent's repro recipe: "evaluate <GlobalName>.<FieldName>"
  // must succeed, and "succeed" starts with picking the correct
  // record type here. AplMsgTable (Boolean inside TAppCaps), Id
  // (Word inside TMdt, also lives on many other records), and
  // Match (ShortString on TMdt) are the three shapes that have
  // to all hit the right record despite Id/Match being common
  // field names across the codebase.
  Idx := FReader.FindBestRecordForGlobalAndField('AppCaps', 'DbKindName');
  Assert.IsTrue(Idx >= 0,
    'AppCaps.DbKindName must resolve via FindBestRecordForGlobalAndField');
  Assert.AreEqual('TAppCaps', FReader.Classes[Idx].Name,
    'AppCaps.DbKindName resolved to wrong record');

  Idx := FReader.FindBestRecordForGlobalAndField('AppCaps', 'AplMsgTable');
  Assert.IsTrue(Idx >= 0,
    'AppCaps.AplMsgTable must resolve');
  Assert.AreEqual('TAppCaps', FReader.Classes[Idx].Name,
    'AppCaps.AplMsgTable resolved to wrong record');

  Idx := FReader.FindBestRecordForGlobalAndField('MdtGlobal', 'Id');
  Assert.IsTrue(Idx >= 0,
    'MdtGlobal.Id must resolve -- proximity fallback should pick TMdt');
  Assert.AreEqual('TMdt', FReader.Classes[Idx].Name,
    'MdtGlobal.Id resolved to wrong record (Id is shared across many ' +
    'records, so this is the proximity disambiguator at work)');

  Idx := FReader.FindBestRecordForGlobalAndField('MdtGlobal', 'Match');
  Assert.IsTrue(Idx >= 0,
    'MdtGlobal.Match must resolve');
  Assert.AreEqual('TMdt', FReader.Classes[Idx].Name,
    'MdtGlobal.Match resolved to wrong record');

  Idx := FReader.FindBestRecordForGlobalAndField('GlobalKonsAplPortal', 'Name');
  Assert.IsTrue(Idx >= 0,
    'GlobalKonsAplPortal.Name must resolve via proximity (the T-prefix ' +
    'hint does not apply -- the type is TKonsApl, not ' +
    'TGlobalKonsAplPortal)');
  Assert.AreEqual('TKonsApl', FReader.Classes[Idx].Name,
    'GlobalKonsAplPortal.Name resolved to wrong record');

  // End-to-end address-resolution check: the actual user-facing bug
  // was that GetAddressFromSymbol('AppCaps') returned the .itext VA
  // of the unit-init proc "Base.AppCaps.Base.AppCaps" instead of
  // the .bss VA of "Business.Root.AppCaps", because both share the
  // suffix "AppCaps" and the simple-name index used to pick the
  // first encountered. So `evaluate AppCaps.AnyField` read from
  // .text and returned x86 garbage. The TMapFileParser fix
  // (prefer DATA over CODE on suffix collisions) makes the
  // simple-name lookup return the .bss VA. Verify by checking
  // the resolved VA matches Business.Root.AppCaps's qualified
  // VA, not Base.AppCaps.Base.AppCaps's.
  Assert.IsNotNull(FMap,
    Format('Map fixture missing at "%s" -- the VA tie-break ' +
           'check needs it. Either restore the .map file or skip ' +
           'this test by removing TfwMapPath.', [TfwMapPath]));
  var Bss: UInt64 :=
    FMap.VAFromUnitAndProcName('Business.Root', 'AppCaps');
  var Itext: UInt64 :=
    FMap.VAFromUnitAndProcName('Base.AppCaps', 'Base.AppCaps');
  var Simple: UInt64 := FMap.VAFromSimpleName('AppCaps');
  Writeln(Format('  tfw-global: VA(Business.Root.AppCaps)=0x%x',  [Bss]));
  Writeln(Format('  tfw-global: VA(Base.AppCaps.Base.AppCaps)=0x%x', [Itext]));
  Writeln(Format('  tfw-global: VA(simple AppCaps)=0x%x',         [Simple]));
  Assert.AreEqual(Bss, Simple,
    'After the prefer-DATA tie-break, VAFromSimpleName(''AppCaps'') ' +
    'must return the Business.Root.AppCaps .bss VA, not the ' +
    'Base.AppCaps.Base.AppCaps .itext VA');
  Assert.AreNotEqual(Itext, Simple,
    'Simple-name lookup must NOT return the .itext unit-init ' +
    'proc VA -- that was the user-facing bug.');
end;

procedure TRsmTfwTests.TestTfwClassInstanceFieldResolves;
var
  M: TRsmClassMember;
begin
  if ShouldSkip then Exit;

  // --- Control: a RECORD type IS fully discovered (record-sentinel
  //     path), proving the fixture and member machinery work. TAppCaps
  //     is the same record the §6.3/§6.4 pins exercise.
  Assert.IsTrue(FReader.FindClassByName('TAppCaps') >= 0,
    'TAppCaps (record) must be discovered -- control for the gap below');

  // --- §6.16 CLOSURE PIN. TFormAd is a large VCL form class whose
  //     ~12.6 KB method/property block pushed its class trailer past the
  //     old 8 KB FindClassTrailerWithin window, so it was absent from
  //     FClasses and the dotted field walk (evaluate "Self.FAd") failed.
  //     Fixed by widening the window to 16 KB AND making the trailer scan
  //     defer to a closer same-name class-def (so a far/spurious
  //     occurrence can't steal the trailer -- that mis-anchor previously
  //     regressed TestMcpEvaluateInheritedFieldViaVmtWalk). TFormAd is now
  //     discovered with its published component fields.
  Assert.IsTrue(FReader.FindClassByName('TFormAd') >= 0,
    'TFormAd must be discovered (§6.16 fix). A -1 means the class-trailer ' +
    'window/discriminator regressed.');
  Assert.IsTrue(FReader.FindClassMember('TFormAd', 'BrwAdAp', M),
    'FindClassMember(TFormAd, BrwAdAp) must resolve -- a published component ' +
    'field, exactly what the evaluator dotted-walk needs');
  Assert.IsTrue(M.Offset > 0,
    Format('TFormAd.BrwAdAp must have a real (non-zero) offset, got %d', [M.Offset]));

  // §6.16 CLOSURE: strict-private "F"-prefixed instance fields ARE now
  // captured. TFormAd has ~496 fields; the old MaxFields=128 cap filled
  // its slots with the early published-control run and dropped every
  // later field, including FAd (the field the live evaluate("Self.FAd")
  // repro needs). Raising the cap to 2048 lets the backward scan reach
  // FAd. Pinned to the exact instance offset 0x0C5C recovered live via
  // read_memory at Tfw.Ad.Form:2274.
  Assert.IsTrue(FReader.FindClassMember('TFormAd', 'FAd', M),
    '§6.16: strict-private FAd must now be captured by the backward ' +
    'member scan (MaxFields raised from 128 to 2048).');
  Assert.AreEqual(UInt32($0C5C), M.Offset,
    Format('TFormAd.FAd must sit at instance offset 0x0C5C (recovered ' +
    'live via Self+0xC5C); got 0x%x.', [M.Offset]));

  // Leakage guard: raising the cap must NOT pull a neighbouring class's
  // fields into TFormAd. The TAdPriorityInfo helper (FPriorityInfoGUID /
  // FPriorityInfoTyp at offsets 0x4 / 0x14) sits within the 64 KB
  // backward window; AMinStartOff (previous class's TypeIdx) is what
  // keeps it out, not the field cap. If this fires, the cap raise
  // exposed a cross-class-leakage bug that AMinStartOff failed to bound.
  Assert.IsFalse(FReader.FindClassMember('TFormAd', 'FPriorityInfoGUID', M),
    '§6.16 leakage guard: FPriorityInfoGUID belongs to the TAdPriorityInfo ' +
    'helper, not TFormAd -- it must not leak in after the cap raise.');
end;

procedure TRsmTfwTests.TestTfwPointerAliasFAdBindsToTAd;
// §6.19 closure pin against TFW.rsm: the pointer field TFormAd.FAd
// leads to the record TAd.
//   1. ScanTypeRegistry captures the $2A entry of PAd.
//   2. The field is a member of the definition of TFormAd; its type
//      number, in the numbering of the declaring unit, is PAd.
//   3. The definition of PAd names the type it points to, and
//      Member.PointerTargetTypeIdx is the record that leads to. (The
//      name rule P<X> = ^T<X> and its alias map, which did this first,
//      are removed.)
//
// If this pin fails, the message names which piece broke. The
// DebugTarget sibling
// Test.DPT.MCP.Server.TestMcpEvaluateAmbiguousMemberNameDisambiguation
// covers the same path with a poison-sentinel leakage guard.
var
  AliasName: String;
  M        : TRsmClassMember;
  StructIx : Integer;
  TAdIdx   : Integer;
begin
  if ShouldSkip then Exit;

  TAdIdx := FReader.FindClassByName('TAd');
  Assert.IsTrue(TAdIdx >= 0,
    'TAd must be discovered as a record/class for the §6.19 binding ' +
    'to work. -1 means StructDiscoverer regressed on TFW.');

  Assert.IsTrue(FReader.FindTypeIdByName('PAd') <> 0,
    'ScanTypeRegistry must capture the PAd $2A entry (relaxed ' +
    'first-byte filter). 0 means the P-prefix gate regressed.');

  Assert.IsTrue(FReader.FindClassMember('TFormAd', 'FAd', M),
    'TFormAd.FAd must be captured (closed by §6.16). Without it ' +
    'the §6.19 bridge has nothing to bind.');
  Assert.AreNotEqual<UInt32>(0, M.PointerTargetTypeIdx,
    'TFormAd.FAd.PointerTargetTypeIdx must be populated from the ' +
    'type number of the field: a pointer type whose definition ' +
    'names TAd.');
  Assert.IsTrue(FReader.ResolveUnitTypeIndex(M.SourceFileIdx, M.UnitTypeIdx,
    AliasName) <> tioUnknown, 'the type number of TFormAd.FAd must resolve in its unit');
  Assert.AreEqual('PAd', AliasName,
    'TFormAd.FAd is declared with the pointer alias PAd');
  StructIx := FReader.FindStructByTypeIdx(M.PointerTargetTypeIdx);
  Assert.AreEqual(TAdIdx, StructIx,
    'TFormAd.FAd.PointerTargetTypeIdx must resolve back to the ' +
    'same TAd index FindClassByName returns. A mismatch means the ' +
    'definition of PAd led to a different record than the FClasses ' +
    'lookup.');
  Assert.AreEqual(skRecord, FReader.Classes[StructIx].Kind,
    'TFormAd.FAd''s target type must be a record (skRecord). ' +
    'Anything else means the pointer target was bound to the ' +
    'wrong shape.');
end;

procedure TRsmTfwTests.TestTfwRecordFieldLandResolvesByUnit;
var
  EName   : String;
  FAd     : TRsmClassMember;
  Land    : TRsmClassMember;
  TypeName: String;
  Waehrung: TRsmClassMember;
begin
  if ShouldSkip then Exit;

  // Positive: TAd.Land is a TLandTyp by the type number of its field
  // record, read in the numbering of the unit that declares TAd.
  Assert.IsTrue(FReader.FindClassMember('TAd', 'Land', Land),
    'TAd.Land must be discovered as a member.');
  Assert.IsTrue(Land.UnitTypeIdx <> 0,
    'TAd.Land must carry the type number of its $2C field record.');
  Assert.IsTrue(FReader.ResolveUnitTypeIndex(Land.SourceFileIdx, Land.UnitTypeIdx,
    TypeName) <> tioUnknown, 'the type number of TAd.Land must resolve in its unit');
  Assert.AreEqual('TLandTyp', TypeName);
  Assert.IsTrue(FReader.ClassifyEnumTypeIndex(Land.SourceFileIdx, Land.UnitTypeIdx) = eaEnum,
    'TLandTyp must be an enumeration by the tables of its declaring unit.');
  Assert.IsTrue(FReader.TryGetEnumElementName(Land.SourceFileIdx, Land.UnitTypeIdx, 0, EName)
    and (EName = 'ltInland'),
    'Land ordinal 0 must resolve to ltInland (got "' + EName + '").');
  Assert.IsTrue(FReader.TryGetEnumElementName(Land.SourceFileIdx, Land.UnitTypeIdx, 1, EName)
    and (EName = 'ltAusland'),
    'Land ordinal 1 must resolve to ltAusland (got "' + EName + '").');

  // Leakage guard 1: Land's neighbour Waehrung is no enumeration.
  Assert.IsTrue(FReader.FindClassMember('TAd', 'Waehrung', Waehrung),
    'TAd.Waehrung must be discovered as a member.');
  Assert.IsTrue(Waehrung.UnitTypeIdx <> 0,
    'TAd.Waehrung must carry the type number of its $2C field record.');
  Assert.IsTrue(FReader.ClassifyEnumTypeIndex(Waehrung.SourceFileIdx,
    Waehrung.UnitTypeIdx) = eaNotEnum, 'TAd.Waehrung must not be enum-typed.');

  // Leakage guard 2: the pointer field FAd keeps its pointer-target
  // binding and is no enumeration.
  Assert.IsTrue(FReader.FindClassMember('TFormAd', 'FAd', FAd),
    'TFormAd.FAd must be discovered (§6.16).');
  Assert.AreNotEqual<UInt32>(0, FAd.PointerTargetTypeIdx,
    'TFormAd.FAd must keep its PointerTargetTypeIdx.');
  Assert.IsTrue(FReader.ClassifyEnumTypeIndex(FAd.SourceFileIdx, FAd.UnitTypeIdx) <> eaEnum,
    'TFormAd.FAd must not be enum-typed.');
end;

procedure TRsmTfwTests.TestTfwSimpleRecordHeaderCoversTfwRecords;
// §6.4 PIN: the simple-shape record header (§4.13) covers every TFW
// record probed here. For each probe, the gap between PStart and the
// first valid $02-prefixed field record must equal the simple-shape
// prediction `17 + managed * 8` (Win32). The probe list spans the
// interface-scope records the §6.3 work exercised plus TAppCaps,
// which the StructDiscoverer comment historically singled out as
// "puts its first $02-field record ~500 bytes past the name". The
// diagnostic that led to this pin showed the gap is 33 bytes
// (= 17 + 2*8 for managed=2), refuting the elaborate-shape
// hypothesis.
const
  Probes: array[0..4] of String = (
    'TAppCaps',          // the alleged "elaborate-header" case
    'TKonsApl',
    'TMdt',
    'TUserKonsOutlook',
    'TKonsAplPortal');
var
  I        : Integer;
  ClassIdx : Integer;
  NameOff  : NativeInt;
  NameLen  : Byte;
  PStart   : NativeInt;
  PScan    : NativeInt;
  Found    : NativeInt;
  K        : NativeInt;
  Sc       : TRsmScanner;
  FoundFieldName : String;
  FieldNameLen   : Byte;
  ManagedB : Byte;
  SimpleHdrLen : Integer;
begin
  if ShouldSkip then Exit;
  Sc := FReader.Scanner;

  for I := Low(Probes) to High(Probes) do
  begin
    ClassIdx := FReader.FindClassByName(Probes[I]);
    Assert.IsTrue(ClassIdx >= 0,
      Format('Probe %s not discovered -- §6.3 / structural-anchor ' +
             'change regressed?', [Probes[I]]));

    NameOff := NativeInt(FReader.Classes[ClassIdx].TypeIdx);
    Assert.IsTrue((NameOff > 0) and (NameOff + Length(Probes[I]) + 8 < Sc.Sz),
      Format('Probe %s TypeIdx=0x%x out of range', [Probes[I], NameOff]));

    NameLen := Sc.ByteAt(NameOff);
    Assert.AreEqual(Byte(Length(Probes[I])), NameLen,
      Format('Probe %s NameLen byte mismatch -- TypeIdx must point at ' +
             'the length-prefixed name', [Probes[I]]));

    PStart := NameOff + 1 + NameLen + 4;
    ManagedB := Sc.ByteAt(PStart);
    SimpleHdrLen := 17 + Integer(ManagedB) * 8;

    // Locate the first $02-prefixed field record with a valid
    // typeinfo anchor, using the same walker contract as
    // ScanFieldsForwardFromRecordName.
    PScan := PStart + 4096;
    if PScan > Sc.Sz - 16 then PScan := Sc.Sz - 16;
    Found := -1;
    K := PStart;
    while K < PScan do
    begin
      if Sc.ByteAt(K) = $02 then
      begin
        FieldNameLen := Sc.ByteAt(K + 1);
        if (FieldNameLen >= 1) and (FieldNameLen <= 40) and
           Sc.ReadIdentifier(K + 1, FoundFieldName) and
           Sc.IsValidFieldTypeinfoPrefix(K + 2 + Length(FoundFieldName)) then
        begin
          Found := K;
          Break;
        end;
      end;
      Inc(K);
    end;
    Assert.IsTrue(Found >= 0,
      Format('Probe %s -- no $02 field record found within 4 KB of ' +
             'PStart=0x%x', [Probes[I], PStart]));

    Assert.AreEqual(Int64(SimpleHdrLen), Int64(Found - PStart),
      Format('Probe %s simple-shape header-length mismatch: ' +
             'expected %d (= 17 + %d * 8), actual gap %d. ' +
             'A non-matching gap means the elaborate-header ' +
             'hypothesis is back on the table -- re-open §6.4.',
        [Probes[I], SimpleHdrLen, ManagedB, Found - PStart]));

    // Cross-check: the field name the walker would discover at the
    // simple-shape offset must match what StructDiscoverer recorded
    // as Members[0]. A mismatch means our gap calculation found a
    // phantom $02 somewhere inside the header.
    Assert.IsTrue(FReader.Classes[ClassIdx].Members.Count >= 1,
      Format('Probe %s has no members -- discovery regressed?', [Probes[I]]));
    Assert.AreEqual(FReader.Classes[ClassIdx].Members[0].Name, FoundFieldName,
      Format('Probe %s -- scan-found first field "%s" does not match ' +
             'discovered Members[0]="%s"; the scan probably landed on a ' +
             'phantom $02 inside the header.',
        [Probes[I], FoundFieldName,
         FReader.Classes[ClassIdx].Members[0].Name]));
  end;
end;

procedure TRsmTfwTests.TestTfwEnumTypedFieldResolvesByUnit;
// §6.9 PIN. See the declaration's docstring.
var
  DirName : String;
  EName   : String;
  Member  : TRsmClassMember;
  StatName: String;
  SyncStat: TRsmClassMember;
begin
  if ShouldSkip then Exit;

  Assert.IsTrue(FReader.FindClassByName('TUserKonsOutlook') >= 0,
    'TUserKonsOutlook must be discovered as a struct');
  Assert.IsTrue(FReader.FindClassMember('TUserKonsOutlook', 'SyncDirection', Member),
    'TUserKonsOutlook.SyncDirection must be present in Members');
  Assert.IsTrue(FReader.FindClassMember('TUserKonsOutlook', 'SyncStatus', SyncStat),
    'TUserKonsOutlook.SyncStatus must be present in Members');

  // Core pin: the type number of the field record names the enum type
  // in the declaring unit, and that unit's tables name its elements.
  Assert.IsTrue(Member.UnitTypeIdx <> 0,
    'SyncDirection must carry the type number of its $2C field record');
  Assert.IsTrue(FReader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx,
    DirName) <> tioUnknown, 'the type number of SyncDirection must resolve in its unit');
  Assert.AreEqual('TUserKonsOutlookDirection', DirName);
  Assert.IsTrue(FReader.ClassifyEnumTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx) = eaEnum,
    'TUserKonsOutlookDirection must be an enumeration');
  Assert.IsTrue(FReader.TryGetEnumElementName(Member.SourceFileIdx, Member.UnitTypeIdx, 0, EName),
    'ordinal 0 of TUserKonsOutlookDirection must have a name');
  Assert.AreEqual('ukodBidirektional', EName);

  // Parallel probe: the second enum-typed field has another type.
  Assert.IsTrue(SyncStat.UnitTypeIdx <> 0,
    'SyncStatus must carry the type number of its $2C field record');
  Assert.IsTrue(FReader.ResolveUnitTypeIndex(SyncStat.SourceFileIdx, SyncStat.UnitTypeIdx,
    StatName) <> tioUnknown, 'the type number of SyncStatus must resolve in its unit');
  Assert.AreNotEqual(DirName, StatName, 'SyncStatus has its own enum type');
  Assert.IsTrue(FReader.ClassifyEnumTypeIndex(SyncStat.SourceFileIdx,
    SyncStat.UnitTypeIdx) = eaEnum, StatName + ' must be an enumeration');
  Assert.IsTrue(FReader.TryGetEnumElementName(SyncStat.SourceFileIdx, SyncStat.UnitTypeIdx,
    0, EName) and (EName <> 'ukodBidirektional'),
    'ordinal 0 of ' + StatName + ' must have its own element name');
  Writeln(Format('  §6.9: SyncDirection: %s, SyncStatus: %s (ordinal 0 = %s)',
    [DirName, StatName, EName]));
end;

{$IFDEF CPUX64}
procedure TRsmTfwTests.TestTfwWin64ProcAddressDecodesViaA0Narrow;
// §6.7 PIN: probes whose $28 record uses the $A0 byte-7=$03
// (narrow / 21-bit) sub-form -- a 3-byte prefix varint, Format.md
// §4.1 -- must decode to the right SegmentOffset. The three probes
// here all have .map RVA < 2 MB and previously decoded to 0.
const
  Probes: array[0..2] of String = (
    'TStringList.Add',
    'TObject.Create',
    'IntToStr');
  ProbeUnits: array[0..2] of String = (
    'System.Classes',
    'System',
    'System.SysUtils');
var
  I        : Integer;
  ProcIdx  : Integer;
  DecodedSO: NativeUInt;
  MapSegOff: UInt64;
begin
  if ShouldSkipWin64 then Exit;
  Assert.IsNotNull(FMapWin64,
    Format('Win64 .map missing at "%s" -- the §6.7 pin needs ' +
           'ground-truth RVAs to compare against.', [TfwWin64MapPath]));

  for I := Low(Probes) to High(Probes) do
  begin
    MapSegOff := FMapWin64.VAFromUnitAndProcName(ProbeUnits[I], Probes[I]);
    Assert.IsTrue(MapSegOff > 0,
      Format('Probe %s.%s missing from Win64 .map -- pick another ' +
             'probe with the $A0 byte-7=$03 form.',
        [ProbeUnits[I], Probes[I]]));
    Assert.IsTrue(MapSegOff < $200000,
      Format('Probe %s map-RVA $%x is above the 2 MB cap; the §6.7 ' +
             'narrow form decodes only the low 21 bits, so probes ' +
             'must stay below 2 MB.', [Probes[I], MapSegOff]));

    ProcIdx := FReaderWin64.FindProcByName(Probes[I]);
    Assert.IsTrue(ProcIdx >= 0,
      Format('FindProcByName(%s) returned -1 on the Win64 reader.',
        [Probes[I]]));
    DecodedSO := FReaderWin64.Procs[ProcIdx].SegmentOffset;
    Assert.AreEqual(MapSegOff, UInt64(DecodedSO),
      Format('Proc %s SegmentOffset mismatch: decoded=$%x, .map=$%x. ' +
             'A zero decoded means the 3-byte address slot is no longer ' +
             'read; a non-matching non-zero means its packing changed.',
        [Probes[I], Integer(DecodedSO), MapSegOff]));
  end;
end;

procedure TRsmTfwTests.TestTfwWin64ProcAddressDecodesAboveCap;
// §6.2 PIN: probes with .map RVA well above 2 MB must decode to
// exactly the right SegmentOffset: the Win64 address slot is an RVA,
// not a Win32 VA (DecodeProcAddrPayload, Format.md §4.1).
const
  Probes: array[0..3] of String = (
    'TFormMain.Create',
    'TFormMain.AfterMenuRebuild',
    'TFormVBh.Create',
    'TFormVBh.CreateGsVBhBridge');
  ProbeUnits: array[0..3] of String = (
    'Tfw.Main.Form',
    'Tfw.Main.Form',
    'Tfw.Vbh.Form',
    'Tfw.Vbh.Form');
var
  I        : Integer;
  ProcIdx  : Integer;
  DecodedSO: NativeUInt;
  MapSegOff: UInt64;
begin
  if ShouldSkipWin64 then Exit;

  // Sanity: the arch flag must be set or the decoder subtracts the
  // Win32 code base and every probe below will be off by exactly
  // $400000.
  Assert.IsTrue(FReaderWin64.Scanner.Is64Bit,
    'FReaderWin64.Scanner.Is64Bit must be True after loading a Win64 ' +
    '.exe; arch detection failed (PE-header read in ' +
    'TRsmScanner.LoadFromFile / DetectIs64BitExe regressed?).');

  Assert.IsNotNull(FMapWin64,
    Format('Win64 .map missing at "%s" -- the §6.2 pin needs ' +
           'ground-truth RVAs to compare against.', [TfwWin64MapPath]));

  for I := Low(Probes) to High(Probes) do
  begin
    MapSegOff := FMapWin64.VAFromUnitAndProcName(ProbeUnits[I], Probes[I]);
    Assert.IsTrue(MapSegOff > $200000,
      Format('Probe %s.%s map-reported RVA $%x is at or below 2 MB; ' +
             'the §6.2 pin needs probes ABOVE the historical cap to ' +
             'be meaningful -- pick a higher-RVA proc.',
        [ProbeUnits[I], Probes[I], MapSegOff]));

    ProcIdx := FReaderWin64.FindProcByName(Probes[I]);
    Assert.IsTrue(ProcIdx >= 0,
      Format('FindProcByName(%s) returned -1; the proc is not in ' +
             'FReaderWin64.Procs.', [Probes[I]]));
    DecodedSO := FReaderWin64.Procs[ProcIdx].SegmentOffset;
    Assert.AreEqual(MapSegOff, UInt64(DecodedSO),
      Format('Proc %s SegmentOffset mismatch: decoded=$%x, .map=$%x, ' +
             'delta=$%x. A non-zero delta of exactly $400000 means the ' +
             'decoder subtracted the Win32 code base -- check ' +
             'TRsmScanner.FIs64Bit propagation.',
        [Probes[I], Integer(DecodedSO), MapSegOff,
         Int64(MapSegOff) - Int64(DecodedSO)]));
  end;
end;
{$ENDIF}

procedure TRsmTfwTests.TestTfwUnitUseTableContainsTLandTyp;
// §4.17 / §6.21 closure pin against TFW.rsm. The new $64-anchored
// decoder must surface at least one $66 'TLandTyp' reference with
// the canonical little-endian LinkToken $7DA69008 (bytes 08 90 A6 7D,
// the canonical $2A 'TLandTyp' registry entry body at +3..+6 per
// §6.20-Round-3). This payload is an OPAQUE LINKER TOKEN, not an RVA
// (§6.29 side-item): $7DA69008 ≈ 2.1 GB far exceeds the TFW image, so
// it cannot be an offset into it. The Round-3 PS scan counted 68
// occurrences across TFW; a regression past ~60 means the decoder
// either bailed out of the segment walk too early or the structural
// anchor stopped matching for entire ranges of the corpus.
const
  ExpectedToken: UInt32 = $7DA69008;
  MinCount     : Integer = 60;
var
  Segments: IList<TRsmUnitUseSegment>;
  I, J    : Integer;
  Seg     : TRsmUnitUseSegment;
  Ref     : TRsmUnitUseRef;
  Hits    : Integer;
  SawCorrectToken: Boolean;
  AnyTLandTypToken: UInt32;
begin
  if ShouldSkip then Exit;
  Segments := FReader.UnitUseSegments;
  Assert.IsTrue(Segments.Count > 0,
    'UnitUseSegments empty on TFW.rsm -- the decoder never opened ' +
    'a single segment.');
  Hits := 0;
  SawCorrectToken := False;
  AnyTLandTypToken := 0;
  for I := 0 to Segments.Count - 1 do
  begin
    Seg := Segments[I];
    if Seg.Refs = nil then Continue;
    for J := 0 to Seg.Refs.Count - 1 do
    begin
      Ref := Seg.Refs[J];
      if (Ref.Kind = uukType) and (Ref.Name = 'TLandTyp') then
      begin
        Inc(Hits);
        AnyTLandTypToken := Ref.LinkToken;
        if Ref.LinkToken = ExpectedToken then
          SawCorrectToken := True;
      end;
    end;
  end;
  Assert.IsTrue(Hits >= MinCount,
    Format('Expected at least %d $66 ''TLandTyp'' references in TFW; ' +
           'got %d. Either the segment walk stops too early, or the ' +
           'TFW build dropped its TLandTyp imports.',
           [MinCount, Hits]));
  Assert.IsTrue(SawCorrectToken,
    Format('No $66 ''TLandTyp'' reference carries the canonical LinkToken ' +
           '$%x. A sample TLandTyp token I did see was $%x. Either the ' +
           '4-byte payload is being read at the wrong offset, or the ' +
           'canonical $2A ''TLandTyp'' moved on this TFW build (in ' +
           'which case the §6.21 spec needs updating).',
           [ExpectedToken, AnyTLandTypToken]));
  Assert.IsTrue(AnyTLandTypToken > UInt32($10000000),
    Format('The $66 ''TLandTyp'' payload ($%x) must exceed any in-image ' +
           'RVA ceiling -- it is an opaque linker token, NOT an RVA ' +
           '(§6.29 side-item closure).', [AnyTLandTypToken]));
end;

procedure TRsmTfwTests.TestTfwUnitUseTableLtInlandTokenMatchesCanonicalBlock;
// §4.17 / §6.21 cross-validation pin + §6.29-side-item not-RVA proof.
// Three assertions, layered so the pin survives offset drift between
// TFW rebuilds while still guarding the structural finding:
//   (1) At least one decoded $67 'ltInland' entry carries the
//       canonical-shape payload bytes "?? 39 A4 10" -- the
//       conserved tail §6.20-Round-3 observed across the +3 LSB
//       stride family.
//   (2) The canonical $25 'ltInland' record is locatable in the
//       byte stream and ITS body carries those same 4 bytes.
//   (3) The $67 payload and the $25 body payload agree
//       byte-for-byte. This is the decisive proof that the payload
//       is the §4.6.2 opaque $25 LINKER TOKEN, NOT an image RVA: the
//       $67 use-site reproduces the canonical $25 declaration's token
//       verbatim, and an address could not be shared like that across
//       every use-site of the symbol.
// The conserved tail "39 A4 10" plus the dynamic discovery of the
// canonical $25 block makes the pin survive linker rebuild drift
// (offsets shift; the structural relationship is what we want to
// pin, not the absolute file offset).
const
  // Bytes for the canonical $25 'ltInland' record header on the wire:
  // $25 $08 'l' 't' 'I' 'n' 'l' 'a' 'n' 'd'
  NEEDLE: array[0..9] of Byte = ($25, $08, $6C, $74, $49, $6E, $6C,
                                 $61, $6E, $64);
var
  Segments  : IList<TRsmUnitUseSegment>;
  Sc        : TRsmScanner;
  I, J      : Integer;
  Seg       : TRsmUnitUseSegment;
  Ref         : TRsmUnitUseRef;
  DecodedToken: UInt32;
  CanonToken  : UInt32;
  DecodedHit  : Boolean;
  CanonOff  : NativeInt;
  Found25Off: NativeInt;
  Cursor    : NativeInt;
begin
  if ShouldSkip then Exit;
  Sc := FReader.Scanner;
  Segments := FReader.UnitUseSegments;
  Assert.IsTrue(Segments.Count > 0,
    'UnitUseSegments empty on TFW.rsm -- the decoder never opened ' +
    'a single segment.');

  // (1) Find any decoded $67 'ltInland' entry and capture its payload.
  // §6.20-Round-3 documents the canonical bytes "81 39 A4 10" =
  // $10A43981; the conserved tail "39 A4 10" is the structural part.
  DecodedHit := False;
  DecodedToken := 0;
  for I := 0 to Segments.Count - 1 do
  begin
    Seg := Segments[I];
    if Seg.Refs = nil then Continue;
    for J := 0 to Seg.Refs.Count - 1 do
    begin
      Ref := Seg.Refs[J];
      if (Ref.Kind = uukSymbol) and (Ref.Name = 'ltInland') then
      begin
        DecodedToken := Ref.LinkToken;
        DecodedHit := True;
        Break;
      end;
    end;
    if DecodedHit then Break;
  end;
  Assert.IsTrue(DecodedHit,
    '$67 ''ltInland'' was never decoded -- the §6.20-Round-3 35 ' +
    'use-sites should each surface here.');
  // Assert the conserved tail "39 A4 10" sits in the top 24 bits of
  // the little-endian token. The LSB byte is per-ordinal (81 / 84 / 87
  // / 8A / 8D for ltInland / ltAusland / ... in §6.20-Round-3's
  // recorded snapshot); we don't pin that here because the absolute
  // token can drift with the build.
  Assert.AreEqual<UInt32>(UInt32($10A43900), DecodedToken and UInt32($FFFFFF00),
    Format('Decoded $67 ltInland token $%x lacks the conserved tail ' +
           '"39 A4 10" (high 24 bits). Either the structural finding ' +
           'is broken on this TFW build or the 4-byte payload read ' +
           'mis-aligned.', [DecodedToken]));

  // (2) Locate the canonical $25 'ltInland' record by scanning for
  // its on-wire 10-byte header. We only need the FIRST occurrence
  // (§6.20-Round-3 observed all 36 ltInland strings; only the FIRST
  // is the canonical $25 block, the rest are $67 use-sites).
  Found25Off := -1;
  Cursor := 0;
  while Cursor < Sc.Sz - SizeOf(NEEDLE) do
  begin
    if (Sc.ByteAt(Cursor) = NEEDLE[0]) and
       (Sc.ByteAt(Cursor + 1) = NEEDLE[1]) and
       (Sc.ByteAt(Cursor + 2) = NEEDLE[2]) then
    begin
      var MatchK: Integer := 3;
      var Ok: Boolean := True;
      while (MatchK < Length(NEEDLE)) and Ok do
      begin
        if Sc.ByteAt(Cursor + MatchK) <> NEEDLE[MatchK] then
          Ok := False
        else
          Inc(MatchK);
      end;
      if Ok then
      begin
        Found25Off := Cursor;
        Break;
      end;
    end;
    Inc(Cursor);
  end;
  Assert.IsTrue(Found25Off >= 0,
    'Canonical $25 ''ltInland'' block not found via byte-needle ' +
    'scan -- if this regresses, TFW no longer carries the enum.');

  // The canonical block's token payload sits at the first non-zero
  // little-endian DWORD starting at +10 (the byte after the name).
  // §6.20-Round-3 captured shape:
  //   $25 $08 'ltInland' <8A 00 00> <81 39 A4 10> ...
  // Modern TFW (this build) carries:
  //   $25 $08 'ltInland' <8A 00 00> <81 39 A4 10> ...
  // -- the body's first 3 bytes are an enum-private flag/size triple
  // and the payload starts at +13. We don't hard-code +13 because
  // that's the slot the brief's offsets diverged on; instead we
  // search for the "39 A4 10" tail within a 24-byte window past the
  // name and pin the discovered DWORD.
  CanonOff := -1;
  for var Probe := Found25Off + 10 to Found25Off + 10 + 16 do
  begin
    if Probe + 4 > Sc.Sz then Break;
    if (Sc.ByteAt(Probe + 1) = $39) and
       (Sc.ByteAt(Probe + 2) = $A4) and
       (Sc.ByteAt(Probe + 3) = $10) then
    begin
      CanonOff := Probe;
      Break;
    end;
  end;
  Assert.IsTrue(CanonOff >= 0,
    Format('Canonical $25 ''ltInland'' block at offset %d does not ' +
           'carry a 4-byte payload ending in "39 A4 10" within +10..+26 ' +
           'of the block start. The $67-to-$25 structural relationship ' +
           '§6.21 documents is broken or the linker reshaped the ' +
           'canonical body.', [Found25Off]));
  CanonToken := UInt32(Sc.ByteAt(CanonOff))            or
              (UInt32(Sc.ByteAt(CanonOff + 1)) shl 8)  or
              (UInt32(Sc.ByteAt(CanonOff + 2)) shl 16) or
              (UInt32(Sc.ByteAt(CanonOff + 3)) shl 24);

  // (3) Decoded $67 payload must EQUAL the canonical $25 body's
  // payload byte-for-byte. This is what proves the $67 entry carries
  // the canonical declaration's §4.6.2 linker TOKEN (not an RVA, and
  // not some other slot).
  Assert.AreEqual<UInt32>(CanonToken, DecodedToken,
    Format('Decoded $67 ltInland token $%x does not match the canonical ' +
           '$25 ltInland body token $%x at file offset %d. The §6.21 ' +
           'spec''s structural mapping between $67 use-sites and the ' +
           '$25 canonical block requires byte-identity here.',
           [DecodedToken, CanonToken, CanonOff]));
end;

/// <summary>
///   The classes a method's Self is declared from on the large corpus
///   (TRsmReader.DeclaredClassChain): the class the method belongs to,
///   then the ancestors the definitions of the classes name. The evaluator
///   decides with them whether a name written without Self is a member of
///   the object. For the methods of a class or record the chain must be
///   there in at least MinChainPercent of the cases, and its first struct
///   must be the one the routine's name is qualified with in at least
///   MinNamedPercent of those. The rest begins with an ancestor, because
///   the class itself is no discovered struct, or belongs to a helper,
///   whose Self is declared with the type it helps.
///   The Self of a helper for an ordinal type is declared with no class
///   or record, and so it has no chain -- also where a struct of the name
///   of the type was discovered (INT16 for SmallInt in the unit System).
///   ParentName is taken from the same definitions: for a class with a
///   chain it is the struct the chain has behind the class, never another
///   one and never empty: a class of each unit has its own struct, so no
///   struct is led to by definitions with different parents.
/// </summary>
procedure TRsmTfwTests.TestTfwDeclaredClassChainOfSelf;
const
  MinChainPercent = 90;
  MinNamedPercent = 95;
  MaxSamples      = 6;

  function OwnerOf(const AProcName: String): String;
  // The part of a routine's name in front of its last dot outside of
  // angle brackets.
  var
    Depth: Integer;
  begin
    Result := '';
    Depth := 0;
    for var I: Integer := Length(AProcName) downto 1 do
      case AProcName[I] of
        '>': Inc(Depth);
        '<': Dec(Depth);
        '.': if Depth = 0 then Exit(AProcName.Substring(0, I - 1));
      end;
  end;

  function Bare(const AName: String): String;
  // A name without the unit in braces and the @ in front of it.
  begin
    Result := AName;
    if Result.StartsWith('@') then
      Result := Result.Substring(1);
    if Result.StartsWith('{') and (Result.IndexOf('}') > 0) then
      Result := Result.Substring(Result.IndexOf('}') + 1);
    if Result.StartsWith('@') then
      Result := Result.Substring(1);
  end;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Chain      : TArray<Integer>;
    ClsName    : String;
    Empty      : Integer;
    Layout     : String;
    LayoutNone : Integer;
    LayoutOther: Integer;
    LayoutSame : Integer;
    Methods    : Integer;
    Named      : Integer;
    Other      : Integer;
    Owner      : String;
    Proc       : TRsmProc;
    Rootless   : Integer;
    Samples    : TStringList;
    Seen       : TDictionary<Integer, Boolean>;
    SelfIdx    : Integer;
    Structs    : Integer;
  begin
    Seen := TDictionary<Integer, Boolean>.Create;
    Samples := TStringList.Create;
    try
      Methods := 0; Empty := 0; Named := 0; Other := 0; Structs := 0; Rootless := 0;
      LayoutNone := 0; LayoutSame := 0; LayoutOther := 0;
      for var P: Integer := 0 to AReader.Procs.Count - 1 do
      begin
        Proc := AReader.Procs[P];
        if (Proc.Locals = nil) or (Proc.SourceFileIdx < 0) then Continue;
        Owner := OwnerOf(Proc.Name);
        if Owner = '' then Continue;
        SelfIdx := -1;
        for var L: Integer := 0 to Proc.Locals.Count - 1 do
          if (Proc.Locals[L].Kind = lkRegister) and SameText(Proc.Locals[L].Name, 'Self') then
          begin
            SelfIdx := L;
            Break;
          end;
        if SelfIdx < 0 then Continue;
        Inc(Methods);
        Chain := AReader.DeclaredClassChain(Proc.SourceFileIdx, Proc.Locals[SelfIdx].TypeIdx);
        if Length(Chain) = 0 then
        begin
          Inc(Empty);
          if Samples.Count < MaxSamples then
            Samples.Add('no chain: ' + Proc.Name);
          Continue;
        end;
        ClsName := Bare(AReader.Classes[Chain[0]].Name);
        Owner := Bare(Owner);
        if SameText(ClsName, Owner) or Owner.EndsWith('.' + ClsName, True) or ClsName.EndsWith('.' + Owner, True) then
          Inc(Named)
        else
        begin
          Inc(Other);
          if (Samples.Count < 5 * MaxSamples) and (Other mod 997 = 1) then
            Samples.Add('other struct: ' + Proc.Name + ' -> ' + AReader.Classes[Chain[0]].Name);
        end;
        if Seen.ContainsKey(Chain[0]) then Continue;
        Seen.Add(Chain[0], True);
        if AReader.Classes[Chain[0]].Kind <> skClass then Continue;
        Inc(Structs);
        if Length(Chain) < 2 then
        begin
          Inc(Rootless);
          Continue;
        end;
        Layout := AReader.Classes[Chain[0]].ParentName;
        if Layout = '' then
          Inc(LayoutNone)
        else if SameText(Layout, AReader.Classes[Chain[1]].Name) then
          Inc(LayoutSame)
        else
        begin
          Inc(LayoutOther);
          if Samples.Count < 4 * MaxSamples then
            Samples.Add(Format('parent: %s has %s, its definition leads to %s',
              [ClsName, Layout, AReader.Classes[Chain[1]].Name]));
        end;
      end;
      Writeln(Format('  [%s] %d methods with Self; no chain for %d; first struct is the owner for %d, ' +
        'another for %d', [ATag, Methods, Empty, Named, Other]));
      Writeln(Format('  [%s] %d classes: chain of the class alone %d; ParentName is the next struct ' +
        'of the chain %d, another %d, empty %d', [ATag, Structs, Rootless, LayoutSame, LayoutOther, LayoutNone]));
      for var S: String in Samples do
        Writeln('    ' + S);
      Assert.IsTrue(Methods > 0, ATag + ': no methods with Self');
      var HelperIdx: Integer := AReader.FindProcByName('TSmallIntHelper.ToBoolean');
      Assert.IsTrue(HelperIdx >= 0, ATag + ': TSmallIntHelper.ToBoolean not found');
      Proc := AReader.Procs[HelperIdx];
      Assert.IsTrue((Proc.Locals <> nil) and (Proc.Locals.Count > 0) and SameText(Proc.Locals[0].Name, 'Self'),
        ATag + ': TSmallIntHelper.ToBoolean has no Self in front');
      Chain := AReader.DeclaredClassChain(Proc.SourceFileIdx, Proc.Locals[0].TypeIdx);
      if Length(Chain) > 0 then
        Assert.Fail(Format('%s: the Self of TSmallIntHelper.ToBoolean has the chain %s...',
          [ATag, AReader.Classes[Chain[0]].Name]));
      Assert.IsTrue(Int64(Methods - Empty) * 100 >= Int64(Methods) * MinChainPercent,
        Format('%s: a chain for only %d of %d methods', [ATag, Methods - Empty, Methods]));
      Assert.IsTrue(Int64(Named) * 100 >= Int64(Methods - Empty) * MinNamedPercent,
        Format('%s: the owner is the first struct for only %d of %d chains', [ATag, Named, Methods - Empty]));
      Assert.AreEqual(0, LayoutOther,
        Format('%s: ParentName is not the struct the chain has behind the class for %d of %d classes',
          [ATag, LayoutOther, Structs]));
      Assert.AreEqual(0, LayoutNone,
        Format('%s: ParentName is empty for %d of %d classes whose chain has a parent', [ATag, LayoutNone, Structs]));
    finally
      Samples.Free;
      Seen.Free;
    end;
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   The parents of the classes of the large corpus
///   (TRsmClassInfo.ParentName, TRsmReader.ParentOf), which come from the
///   definitions of the classes. For every struct: the parent is a struct
///   of the same kind and no class of captured variables, ParentOf and
///   ParentName say the same, and following the parents ends. At least
///   MinPercentParents of the declared classes have a parent, and at
///   least as many of the classes of captured variables have
///   TInterfacedObject. Classes of the run-time library and the VCL are
///   pinned by name and unit.
/// </summary>
procedure TRsmTfwTests.TestTfwParentsOfClasses;
const
  MaxDepth          = 64;
  MinPercentParents = 95;
  Expected: array[0..11, 0..2] of String = (
    ('TPersistent', 'System.Classes', 'TObject'),
    ('TComponent', 'System.Classes', 'TPersistent'),
    ('TStringList', 'System.Classes', 'TStrings'),
    ('TWinControl', 'Vcl.Controls', 'TControl'),
    ('TCustomForm', 'Vcl.Forms', 'TScrollingWinControl'),
    ('TForm', 'Vcl.Forms', 'TCustomForm'),
    ('Exception', 'System.SysUtils', 'TObject'),
    ('EInOutArgumentException', 'System.SysUtils', 'EArgumentException'),
    ('TEncoding', 'System.SysUtils', 'TObject'),
    ('TMBCSEncoding', 'System.SysUtils', 'TEncoding'),
    ('TRttiField', 'System.Rtti', 'TRttiDataMember'),
    ('TRttiMethod', 'System.Rtti', 'TRttiMember'));

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Closures  : Integer;
    ClosuresOk: Integer;
    Cur       : Integer;
    Declared  : Integer;
    Depth     : Integer;
    Mismatches: TStringList;
    ParentIdx : Integer;
    WithParent: Integer;
  begin
    Mismatches := TStringList.Create;
    try
      Declared := 0; WithParent := 0; Closures := 0; ClosuresOk := 0;
      for var I: Integer := 0 to AReader.Classes.Count - 1 do
      begin
        ParentIdx := AReader.ParentOf(I);
        if AReader.Classes[I].Kind = skClass then
        begin
          if RsmIsClosureClassName(AReader.Classes[I].Name) then
          begin
            Inc(Closures);
            if SameText(AReader.Classes[I].ParentName, 'TInterfacedObject') then
              Inc(ClosuresOk);
          end
          else
          begin
            Inc(Declared);
            if ParentIdx >= 0 then
              Inc(WithParent);
          end;
        end;
        if ParentIdx < 0 then
        begin
          if (AReader.Classes[I].ParentName <> '') and (Mismatches.Count < 20) then
            Mismatches.Add(Format('%s: ParentName "%s" without a parent struct',
              [AReader.Classes[I].Name, AReader.Classes[I].ParentName]));
          Continue;
        end;
        if Mismatches.Count >= 20 then Continue;
        if AReader.Classes[ParentIdx].Name <> AReader.Classes[I].ParentName then
          Mismatches.Add(Format('%s: ParentName "%s", parent struct "%s"',
            [AReader.Classes[I].Name, AReader.Classes[I].ParentName, AReader.Classes[ParentIdx].Name]));
        if AReader.Classes[ParentIdx].Kind <> AReader.Classes[I].Kind then
          Mismatches.Add(Format('%s: the parent %s is of another kind',
            [AReader.Classes[I].Name, AReader.Classes[ParentIdx].Name]));
        if RsmIsClosureClassName(AReader.Classes[ParentIdx].Name) then
          Mismatches.Add(Format('%s: the parent %s is a class of captured variables',
            [AReader.Classes[I].Name, AReader.Classes[ParentIdx].Name]));
        Cur := I;
        Depth := 0;
        while (Cur >= 0) and (Depth <= MaxDepth) do
        begin
          Cur := AReader.ParentOf(Cur);
          Inc(Depth);
        end;
        if Cur >= 0 then
          Mismatches.Add(AReader.Classes[I].Name + ': the parents do not end');
      end;
      for var E: Integer := Low(Expected) to High(Expected) do
      begin
        Cur := AReader.FindClassByName(Expected[E, 0], Expected[E, 1]);
        if Cur < 0 then
          Mismatches.Add(Format('%s of %s: no struct', [Expected[E, 0], Expected[E, 1]]))
        else if not SameText(AReader.Classes[Cur].ParentName, Expected[E, 2]) then
          Mismatches.Add(Format('%s: expected "%s", got "%s"',
            [Expected[E, 0], Expected[E, 2], AReader.Classes[Cur].ParentName]));
      end;
      Writeln(Format('  [%s] %d declared classes, %d with a parent; %d classes of captured variables, ' +
        '%d with TInterfacedObject',
        [ATag, Declared, WithParent, Closures, ClosuresOk]));
      Assert.AreEqual(0, Mismatches.Count, ATag + ': ' + Mismatches.CommaText);
      Assert.IsTrue(Int64(WithParent) * 100 >= Int64(Declared) * MinPercentParents,
        Format('%s: only %d of %d declared classes have a parent', [ATag, WithParent, Declared]));
      Assert.IsTrue(Int64(ClosuresOk) * 100 >= Int64(Closures) * MinPercentParents,
        Format('%s: only %d of %d classes of captured variables have TInterfacedObject', [ATag, ClosuresOk, Closures]));
    finally
      Mismatches.Free;
    end;
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   The fields of the large corpus, from the type definitions
///   (TRsmReader.ResolveDeclaredMembers, ListDeclaredFields; Format.md
///   §4.14). Every struct a definition leads to lists the named fields
///   of that definition, at their offsets and with their types, and
///   nothing else.
///   What no class, record or object definition leads to: an interface;
///   a helper, which has a definition of its own kind and no fields; and
///   a record whose field table stands in the file a second time, under
///   a name the unit it stands in knows as another struct
///   (<c>TValueHack = type TValue</c> of Spring; <c>TOFNotifyEx</c>
///   listed again in Vcl.Dialogs). Every class has a definition.
///   Pinned by name, each a case the search for field entries in front
///   of the class name got wrong:
///   ERegistryException declares no field and lists none -- it was
///   listed with FEquals and FGetHashCode of a comparer instance that
///   stands in front of it -- and has FMessage from Exception;
///   CMemoryPool.FMaxBlockCount stands above 65,535 and was not listed;
///   TStringList has FUpdateCount from TStrings, whose own fields were
///   out of the search's reach; CExtAccessRightDefinitionIterationVisitor
///   has its field, and with it a type entry (Win32: the byte in front
///   of the entry made it read as a routine, see
///   TestRoutineNameParenthesesComeInPairs).
///   The time of the pass is checked with the other phases
///   (TestTfwLoadDiagnostic).
/// </summary>
procedure TRsmTfwTests.TestTfwFieldsFromDefinitions;
const
  MinStructs = 55000;
  MinFields  = 200000;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Cls   : Integer;
    Member: TRsmClassMember;
  begin
    CheckFieldsAgainstDefinitions(AReader, ATag, MinStructs, MinFields);

    Cls := AReader.FindClassByName('ERegistryException', 'System.Win.Registry');
    Assert.IsTrue(Cls >= 0, ATag + ': ERegistryException');
    Assert.AreEqual(0, Integer(AReader.Classes[Cls].Members.Count), ATag + ': fields of ERegistryException');
    Assert.IsTrue(AReader.FindClassMember(Cls, 'FMessage', Member), ATag + ': ERegistryException.FMessage');
    Assert.IsFalse(AReader.FindClassMember(Cls, 'FEquals', Member), ATag + ': ERegistryException.FEquals');

    Cls := AReader.FindClassByName('CMemoryPool', 'Base.Classes');
    Assert.IsTrue(Cls >= 0, ATag + ': CMemoryPool');
    Assert.IsTrue(AReader.FindClassMember(Cls, 'FMaxBlockCount', Member), ATag + ': CMemoryPool.FMaxBlockCount');
    Assert.IsTrue(Member.Offset > $FFFF, Format('%s: CMemoryPool.FMaxBlockCount at %d', [ATag, Member.Offset]));

    Cls := AReader.FindClassByName('TStrings', 'System.Classes');
    Assert.IsTrue(Cls >= 0, ATag + ': TStrings');
    Assert.IsTrue(AReader.Classes[Cls].Members.Count > 0, ATag + ': TStrings lists no field');
    Cls := AReader.FindClassByName('TStringList', 'System.Classes');
    Assert.IsTrue(AReader.FindClassMember(Cls, 'FUpdateCount', Member), ATag + ': TStringList.FUpdateCount');
    Assert.IsTrue(AReader.FindClassMember(Cls, 'FCount', Member), ATag + ': TStringList.FCount');

    Cls := AReader.FindClassByName('CExtAccessRightDefinitionIterationVisitor',
      'Business.AuthScheme.AccessRights.Configuration');
    Assert.IsTrue(Cls >= 0, ATag + ': CExtAccessRightDefinitionIterationVisitor');
    Assert.IsTrue(AReader.FindClassMember(Cls, 'FResultDict', Member) and (Member.UnitTypeIdx <> 0),
      ATag + ': CExtAccessRightDefinitionIterationVisitor.FResultDict');
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   The properties of the large corpus, from the type definitions
///   (TRsmReader.ResolveDeclaredMembers; Format.md §4.16). For every
///   listed property what it reads is found: a field stands inside its
///   record, a method has a name. No struct lists a property twice,
///   except for the array properties a class overloads.
///   A getter that is called directly has its routine
///   (TRsmReader.FindMethodProc), but for under one in a hundred (93 of
///   33381 on Win32). Those looked at are getters of classes such as
///   TInternetExplorer and TGestureManager.
///   A virtual getter can be a method of TObject (<c>property AsString:
///   string read ToString</c>), whose slot is before the first one of the
///   table.
///   Pinned by name and unit, each for one way of reading:
///   TList.Count reads the field FCount, TStrings.Count the virtual
///   method GetCount, TControl.Caption the method GetText, whose routine
///   is found; TComponent.Components has parameters; TStringList has its
///   Count from TStrings.
///   The time of the pass is checked with the other phases
///   (TestTfwLoadDiagnostic).
/// </summary>
procedure TRsmTfwTests.TestTfwPropertiesFromDefinitions;
const
  MinProperties = 50000;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    ByRead    : array[TRsmPropertyRead] of Integer;
    Cls       : Integer;
    Field     : TRsmClassMember;
    Info      : TRsmClassInfo;
    Listed    : Integer;
    Mismatches: TStringList;
    OwnerIdx  : Integer;
    WithoutRoutine: Integer;
    WithRoutine: Integer;
    Prop      : TRsmClassProperty;
    Seen      : TDictionary<String, Boolean>;
    Structs   : Integer;
    Twice     : Integer;
    Where     : String;
  begin
    Listed := 0; Structs := 0; Twice := 0; WithRoutine := 0; WithoutRoutine := 0;
    for var K: TRsmPropertyRead := Low(TRsmPropertyRead) to High(TRsmPropertyRead) do
      ByRead[K] := 0;
    Mismatches := TStringList.Create;
    Seen := TDictionary<String, Boolean>.Create;
    try
      for var I: Integer := 0 to AReader.Classes.Count - 1 do
      begin
        Info := AReader.Classes[I];
        if (Info.Properties = nil) or (Info.Properties.Count = 0) then Continue;
        Inc(Structs);
        Seen.Clear;
        for var P: Integer := 0 to Info.Properties.Count - 1 do
        begin
          Prop := Info.Properties[P];
          Where := Format('%s.%s of %s', [Info.Name, Prop.Name, Info.UnitName]);
          Inc(Listed);
          Inc(ByRead[Prop.Read]);
          if Seen.ContainsKey(LowerCase(Prop.Name)) then
          begin
            Inc(Twice);
            if (not Prop.IsArray) and (Mismatches.Count < 20) then
              Mismatches.Add(Where + ': listed twice');
          end;
          Seen.AddOrSetValue(LowerCase(Prop.Name), True);
          if Mismatches.Count >= 20 then Continue;
          case Prop.Read of
            prField:
              if (Info.Kind = skRecord) and (Info.Size > 0) and (Prop.FieldOffset >= Info.Size) then
                Mismatches.Add(Format('%s: offset %d in a record of %d bytes', [Where, Prop.FieldOffset, Info.Size]));
            prStaticMethod:
              if (Prop.GetterName = '') or (Prop.GetterClass = '') then
                Mismatches.Add(Where + ': reads a method without a name')
              else if AReader.FindMethodProc(Prop.GetterClass, Prop.GetterUnit, Prop.GetterName) >= 0 then
                Inc(WithRoutine)
              else
                Inc(WithoutRoutine);
            prVirtualMethod:
              if Prop.GetterName = '' then
                Mismatches.Add(Format('%s: virtual getter without a name in slot %d', [Where, Prop.GetterSlot]));
            prUnresolved:
              Mismatches.Add(Where + ': what it reads was not found');
          end;
        end;
      end;

      Cls := AReader.FindClassByName('TList', 'System.Classes');
      if not AReader.FindOwnProperty(Cls, 'Count', Prop) then
        Mismatches.Add('TList.Count of System.Classes: not listed')
      else if (Prop.Read <> prField) or (Prop.UnderlyingField <> 'FCount') or
              not AReader.FindClassMember(Cls, 'FCount', Field) or (Field.Offset <> Prop.FieldOffset) then
        Mismatches.Add(Format('TList.Count: Read %d, field "%s" at %d',
          [Ord(Prop.Read), Prop.UnderlyingField, Prop.FieldOffset]));

      Cls := AReader.FindClassByName('TStrings', 'System.Classes');
      if not AReader.FindOwnProperty(Cls, 'Count', Prop) then
        Mismatches.Add('TStrings.Count of System.Classes: not listed')
      else if (Prop.Read <> prVirtualMethod) or (Prop.GetterName <> 'GetCount') or (Prop.GetterSlot < 0) then
        Mismatches.Add(Format('TStrings.Count: Read %d, getter "%s" in slot %d',
          [Ord(Prop.Read), Prop.GetterName, Prop.GetterSlot]));

      Cls := AReader.FindClassByName('TStringList', 'System.Classes');
      if AReader.FindOwnProperty(Cls, 'Count', Prop) then
        Mismatches.Add('TStringList of System.Classes declares no Count of its own')
      else if not AReader.FindClassProperty(Cls, 'Count', Prop, OwnerIdx) or
              (AReader.Classes[OwnerIdx].Name <> 'TStrings') then
        Mismatches.Add('TStringList.Count: not found through the parents on TStrings');

      Cls := AReader.FindClassByName('TControl', 'Vcl.Controls');
      if not AReader.FindOwnProperty(Cls, 'Caption', Prop) then
        Mismatches.Add('TControl.Caption of Vcl.Controls: not listed')
      else if (Prop.Read <> prStaticMethod) or (Prop.GetterName <> 'GetText') or
              (Prop.GetterClass <> 'TControl') or not SameText(Prop.GetterUnit, 'Vcl.Controls') or
              (AReader.FindMethodProc(Prop.GetterClass, Prop.GetterUnit, Prop.GetterName) < 0) then
        Mismatches.Add(Format('TControl.Caption: Read %d, getter "%s" of "%s" in "%s"',
          [Ord(Prop.Read), Prop.GetterName, Prop.GetterClass, Prop.GetterUnit]));

      Cls := AReader.FindClassByName('TComponent', 'System.Classes');
      if not AReader.FindOwnProperty(Cls, 'Components', Prop) then
        Mismatches.Add('TComponent.Components of System.Classes: not listed')
      else if not Prop.IsArray then
        Mismatches.Add('TComponent.Components: not listed as a property with parameters');

      Writeln(Format('  [%s] %d properties of %d structs: field %d, method %d, virtual method %d, ' +
        'class variable %d, no read part %d, unresolved %d; %d names listed more than once',
        [ATag, Listed, Structs, ByRead[prField], ByRead[prStaticMethod], ByRead[prVirtualMethod],
         ByRead[prClassVar], ByRead[prNone], ByRead[prUnresolved], Twice]));
      Writeln(Format('  [%s] getters called directly: %d with a routine, %d without', [ATag, WithRoutine, WithoutRoutine]));
      Assert.AreEqual(0, Mismatches.Count, ATag + ': ' + Mismatches.Text);
      Assert.IsTrue(Listed >= MinProperties, Format('%s: only %d properties listed', [ATag, Listed]));
      Assert.IsTrue(WithoutRoutine * 100 < WithRoutine,
        Format('%s: %d of %d getters that are called directly have no routine', [ATag, WithoutRoutine,
          WithRoutine + WithoutRoutine]));
    finally
      Seen.Free;
      Mismatches.Free;
    end;
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   A class of the large corpus is one type by its name and the unit
///   that declares it (TRsmClassInfo.UnitName; Format.md, class trailer).
///   For every class: it has a unit, the unit is one of the file, name
///   and unit make one struct -- the classes of captured variables of
///   overloads are the exception -- and FindClassByName with the unit
///   finds it. A record and an interface have no unit.
///   At least MinSeveralUnits names belong to classes of several units:
///   helper classes that many units declare for themselves, classes that
///   replace a class of the same name, and the instances of two generic
///   classes of one name. Pinned: System.Generics.Collections and
///   Spring.Collections.Lists each declare a TList&lt;T&gt;; the two
///   TList&lt;System.Integer&gt; are two structs with different parents.
/// </summary>
procedure TRsmTfwTests.TestTfwClassesByNameAndUnit;
const
  MinSeveralUnits = 300;
  MaxSamples      = 8;
  IntList         = 'TList<System.Integer>';

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Classes     : Integer;
    Cls         : TRsmClassInfo;
    Key         : String;
    Mismatches  : TStringList;
    NoUnit      : Integer;
    PerName     : TDictionary<String, Integer>;
    Rtl         : Integer;
    Samples     : TStringList;
    Seen        : TDictionary<String, Boolean>;
    SeveralUnits: Integer;
    Spring      : Integer;
    Units       : TDictionary<String, Boolean>;
    Units2      : Integer;
  begin
    Classes := 0; NoUnit := 0; SeveralUnits := 0;
    Mismatches := TStringList.Create;
    Samples := TStringList.Create;
    PerName := TDictionary<String, Integer>.Create;
    Seen := TDictionary<String, Boolean>.Create;
    Units := TDictionary<String, Boolean>.Create;
    try
      for var U: Integer := 0 to AReader.SourceFiles.Count - 1 do
        Units.AddOrSetValue(LowerCase(AReader.SourceFiles[U].UnitName), True);
      for var I: Integer := 0 to AReader.Classes.Count - 1 do
      begin
        Cls := AReader.Classes[I];
        if Cls.Kind <> skClass then
        begin
          if (Cls.UnitName <> '') and (Mismatches.Count < 20) then
            Mismatches.Add(Format('%s: no class, unit "%s"', [Cls.Name, Cls.UnitName]));
          Continue;
        end;
        Inc(Classes);
        if Cls.UnitName = '' then
        begin
          Inc(NoUnit);
          if Samples.Count < MaxSamples then
            Samples.Add(Cls.Name);
          Continue;
        end;
        if Mismatches.Count >= 20 then Continue;
        if not Units.ContainsKey(LowerCase(Cls.UnitName)) then
          Mismatches.Add(Format('%s: "%s" is no unit of the file', [Cls.Name, Cls.UnitName]));
        Key := LowerCase(Cls.Name + '|' + Cls.UnitName);
        if Seen.ContainsKey(Key) then
        begin
          if not (RsmIsClosureClassName(Cls.Name) and not Cls.Name.Contains('<')) then
            Mismatches.Add(Format('%s of %s: listed twice', [Cls.Name, Cls.UnitName]));
          Continue;
        end;
        Seen.Add(Key, True);
        if AReader.FindClassByName(Cls.Name, Cls.UnitName) <> I then
          Mismatches.Add(Format('%s of %s: struct %d, found %d',
            [Cls.Name, Cls.UnitName, I, AReader.FindClassByName(Cls.Name, Cls.UnitName)]));
        if PerName.TryGetValue(LowerCase(Cls.Name), Units2) then
        begin
          PerName[LowerCase(Cls.Name)] := Units2 + 1;
          if Units2 = 1 then
            Inc(SeveralUnits);
        end
        else
          PerName.Add(LowerCase(Cls.Name), 1);
      end;
      Writeln(Format('  [%s] %d classes, %d without a unit (%s); %d names with classes of several units',
        [ATag, Classes, NoUnit, Samples.CommaText, SeveralUnits]));
      Assert.AreEqual(0, Mismatches.Count, ATag + ': ' + Mismatches.CommaText);
      Assert.AreEqual(0, NoUnit, Format('%s: classes without a unit: %s', [ATag, Samples.CommaText]));
      Assert.IsTrue(SeveralUnits >= MinSeveralUnits,
        Format('%s: only %d names with classes of several units', [ATag, SeveralUnits]));
      Rtl := AReader.FindClassByName(IntList, 'System.Generics.Collections');
      Spring := AReader.FindClassByName(IntList, 'Spring.Collections.Lists');
      Assert.IsTrue((Rtl >= 0) and (Spring >= 0) and (Rtl <> Spring),
        Format('%s: %s of the run-time library is struct %d, of Spring %d', [ATag, IntList, Rtl, Spring]));
      Writeln(Format('  [%s] %s: parent "%s" in System.Generics.Collections, "%s" in Spring.Collections.Lists',
        [ATag, IntList, AReader.Classes[Rtl].ParentName, AReader.Classes[Spring].ParentName]));
      Assert.AreEqual('TEnumerable<System.Integer>', AReader.Classes[Rtl].ParentName,
        ATag + ': parent of ' + IntList + ' of the run-time library');
      Assert.AreNotEqual(AReader.Classes[Rtl].ParentName, AReader.Classes[Spring].ParentName,
        ATag + ': the two ' + IntList + ' have one parent');
      Assert.AreNotEqual('', AReader.Classes[Spring].ParentName, ATag + ': parent of ' + IntList + ' of Spring');
    finally
      Units.Free;
      Seen.Free;
      PerName.Free;
      Samples.Free;
      Mismatches.Free;
    end;
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwSelfTypeIdxIsUnitTypeIndexOfItsClass;

  function SelfIdxOf(AReader: TRsmReader; const AProcName: String; out AProcIdx: Integer): UInt32;
  var
    Proc: TRsmProc;
  begin
    Result := 0;
    AProcIdx := AReader.FindProcByName(AProcName);
    Assert.IsTrue(AProcIdx >= 0, AProcName + ' not found in the procs');
    Proc := AReader.Procs[AProcIdx];
    for var I := 0 to Proc.Locals.Count - 1 do
      if (Proc.Locals[I].Kind = lkRegister) and SameText(Proc.Locals[I].Name, 'Self') then
        Exit(Proc.Locals[I].TypeIdx);
    Assert.Fail(AProcName + ' has no Self parameter');
  end;

  /// True when a $2A entry named AClassName carries the bytes of ATypeIdx
  /// as its type number: "2A NL Name form 00 00 [4 bytes when the form
  /// has $80] number".
  function RegistryEntryCarries(AReader: TRsmReader; const AClassName: String; ATypeIdx: UInt32): Boolean;
  const
    REGISTRY_TAG   = $2A;
    FORM_HAS_LINK_TOKEN = $80;
  var
    Body   : NativeInt;
    Form   : Byte;
    Matches: Boolean;
    NameLen: Integer;
    Needle : UInt32;
    P      : NativeInt;
    Rest   : UInt32;
    Sc     : TRsmScanner;
  begin
    Result := False;
    Sc := AReader.Scanner;
    NameLen := Length(AClassName);
    // Tag, name length and the first two characters as one DWORD.
    Needle := REGISTRY_TAG or (UInt32(NameLen) shl 8) or
              (UInt32(Ord(AClassName[1])) shl 16) or (UInt32(Ord(AClassName[2])) shl 24);
    P := 0;
    while P + NameLen + 16 < Sc.Sz do
    begin
      if Sc.DwordAt(P) = Needle then
      begin
        Matches := True;
        for var K := 3 to NameLen do
          if Sc.ByteAt(P + 1 + K) <> Ord(AClassName[K]) then
          begin
            Matches := False;
            Break;
          end;
        Body := P + 2 + NameLen;
        Form := Sc.ByteAt(Body);
        if Matches and ((Form and 1) = 0) and (Sc.ByteAt(Body + 1) = 0) and (Sc.ByteAt(Body + 2) = 0) then
        begin
          Inc(Body, 3);
          if (Form and FORM_HAS_LINK_TOKEN) <> 0 then
            Inc(Body, 4);
          Rest := ATypeIdx;
          repeat
            Matches := Sc.ByteAt(Body) = Byte(Rest);
            Rest := Rest shr 8;
            Inc(Body);
          until (Rest = 0) or not Matches;
          if Matches then
            Exit(True);
        end;
      end;
      Inc(P);
    end;
  end;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    AdProc  : Integer;
    AdSelf  : UInt32;
    MainProc: Integer;
    MainSelf: UInt32;
    Other   : Integer;
    TypeName: String;
  begin
    MainSelf := SelfIdxOf(AReader, 'TFormMain.Create', MainProc);
    AdSelf := SelfIdxOf(AReader, 'TFormAd.Create', AdProc);

    // A type the unit declares itself: behind the imports, no import name.
    Assert.AreEqual(Ord(tioUnitOwn), Ord(AReader.ResolveProcTypeIndex(MainProc, MainSelf, TypeName)),
      Format('%s: Self of TFormMain.Create (type number $%x) is not a type of its own unit',
        [ATag, MainSelf]));
    Assert.AreEqual(Ord(tioUnitOwn), Ord(AReader.ResolveProcTypeIndex(AdProc, AdSelf, TypeName)),
      Format('%s: Self of TFormAd.Create (type number $%x) is not a type of its own unit',
        [ATag, AdSelf]));

    // One number per class, whatever the method.
    Assert.AreEqual<UInt32>(MainSelf, SelfIdxOf(AReader, 'TFormMain.AfterMenuRebuild', Other),
      ATag + ': Self has different type numbers in two methods of TFormMain');

    // The class's registry entry carries that number.
    Assert.IsTrue(RegistryEntryCarries(AReader, 'TFormMain', MainSelf),
      Format('%s: no $2A entry of TFormMain carries the type number of Self ($%x)', [ATag, MainSelf]));
    Assert.IsTrue(RegistryEntryCarries(AReader, 'TFormAd', AdSelf),
      Format('%s: no $2A entry of TFormAd carries the type number of Self ($%x)', [ATag, AdSelf]));
    // Leakage guard: the entry is not matched by just any number.
    Assert.AreNotEqual<UInt32>(MainSelf, AdSelf,
      ATag + ': fixture -- TFormMain and TFormAd have the same type number, the guard below needs two');
    Assert.IsFalse(RegistryEntryCarries(AReader, 'TFormMain', AdSelf),
      Format('%s: a $2A entry of TFormMain carries the type number of TFormAd ($%x)', [ATag, AdSelf]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwParamTypeNumberIsUnitImportIndex;

  function FindParam(AReader: TRsmReader; const AProc, AParam: String; out AProcIdx: Integer): TRsmLocal;
  var
    Proc: TRsmProc;
  begin
    Result := Default(TRsmLocal);
    AProcIdx := AReader.FindProcByName(AProc);
    Assert.IsTrue(AProcIdx >= 0, AProc + ' not found in the procs');
    Proc := AReader.Procs[AProcIdx];
    for var I := 0 to Proc.Locals.Count - 1 do
      if SameText(Proc.Locals[I].Name, AParam) then
        Exit(Proc.Locals[I]);
    Assert.Fail(Format('%s has no parameter or local named %s', [AProc, AParam]));
  end;

  /// The number a type index of one or two bytes stands for (prefix
  /// varint, DPT.Rsm.Format.md §2), decoded here on its own.
  function TypeNumber(ATypeIdx: UInt32): Integer;
  begin
    if (ATypeIdx and 1) = 0 then
    begin
      Assert.IsTrue(ATypeIdx <= $FF, Format('type index $%x is not a 1-byte varint', [ATypeIdx]));
      Result := Integer(ATypeIdx shr 1);
    end
    else
    begin
      Assert.IsTrue(((ATypeIdx and 3) = 1) and (ATypeIdx <= $FFFF),
        Format('type index $%x is not a 2-byte varint', [ATypeIdx]));
      Result := Integer(ATypeIdx shr 2);
    end;
  end;

  /// Name of the ANumber-th (1-based) type import of the routine's unit.
  function ImportName(AReader: TRsmReader; AProcIdx, ANumber: Integer; out AImportCount: Integer): String;
  var
    SrcFile: TRsmSourceFile;
    SrcIdx : Integer;
  begin
    Result := '';
    SrcIdx := AReader.Procs[AProcIdx].SourceFileIdx;
    Assert.IsTrue((SrcIdx >= 0) and (SrcIdx < AReader.SourceFiles.Count),
      AReader.Procs[AProcIdx].Name + ' is not attributed to a unit');
    SrcFile := AReader.SourceFiles[SrcIdx];
    Assert.IsTrue(SrcFile.TypeImportsComplete,
      'the import list of ' + SrcFile.UnitName + ' was not read to its end');
    AImportCount := Length(SrcFile.TypeImportOffsets);
    if (ANumber >= 1) and (ANumber <= AImportCount) then
      Result := AReader.Scanner.TypeImportName(SrcFile.TypeImportOffsets[ANumber - 1]);
  end;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    ImportCount: Integer;
    MainOwner  : TRsmLocal;
    MainProc   : Integer;
    MainSelf   : TRsmLocal;
    SrcFile    : TRsmSourceFile;
    VBhOwner   : TRsmLocal;
    VBhProc    : Integer;
  begin
    MainOwner := FindParam(AReader, 'TFormMain.Create', 'AOwner', MainProc);
    VBhOwner  := FindParam(AReader, 'TFormVBh.Create', 'AOwner', VBhProc);
    MainSelf  := FindParam(AReader, 'TFormMain.Create', 'Self', MainProc);

    // (1) Two numbers for one type, each the position of TComponent in
    //     its own unit's import list.
    Assert.AreNotEqual<UInt32>(MainOwner.TypeIdx, VBhOwner.TypeIdx,
      ATag + ': fixture -- TComponent has the same number in Tfw.Main.Form and in ' +
      'the unit of TFormVBh; the pin needs two units that number it differently');
    Assert.AreEqual('TComponent',
      ImportName(AReader, MainProc, TypeNumber(MainOwner.TypeIdx), ImportCount),
      Format('%s: import number %d of the unit of TFormMain.Create',
        [ATag, TypeNumber(MainOwner.TypeIdx)]));
    Assert.AreEqual('TComponent',
      ImportName(AReader, VBhProc, TypeNumber(VBhOwner.TypeIdx), ImportCount),
      Format('%s: import number %d of the unit of TFormVBh.Create',
        [ATag, TypeNumber(VBhOwner.TypeIdx)]));
    // Leakage guard: the other unit's number names another type here.
    Assert.AreNotEqual('TComponent',
      ImportName(AReader, MainProc, TypeNumber(VBhOwner.TypeIdx), ImportCount),
      ATag + ': the number TComponent has in the unit of TFormVBh also names it in Tfw.Main.Form');

    // (2) TFormMain is a type of the unit itself: not among the imports,
    //     numbered behind them.
    ImportName(AReader, MainProc, 1, ImportCount);
    SrcFile := AReader.SourceFiles[AReader.Procs[MainProc].SourceFileIdx];
    for var I := 0 to ImportCount - 1 do
      Assert.AreNotEqual('TFormMain', AReader.Scanner.TypeImportName(SrcFile.TypeImportOffsets[I]),
        Format('%s: TFormMain is import number %d of its own unit', [ATag, I + 1]));
    Assert.IsTrue(TypeNumber(MainSelf.TypeIdx) > ImportCount,
      Format('%s: Self of TFormMain.Create has type number %d, not behind the %d imports of its unit',
        [ATag, TypeNumber(MainSelf.TypeIdx), ImportCount]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   Enumerated types by unit on TFW: every parameter and local whose type
///   name has one enum definition record ($03) resolves each ordinal of
///   that record to its element name, through the type index of the
///   variable and the unit of its routine
///   (Test.DPT.Rsm.UnitEnums.AuditEnumVariables). TFW has some 4,800 units
///   that each number their types on their own; a lookup that takes the
///   number as an id for the whole file answers for most of them with
///   nothing or with the element of another unit's enum.
/// </summary>
procedure TRsmTfwTests.TestTfwEnumVariablesResolveByUnit;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Audit: TEnumVariableAudit;
  begin
    Audit := AuditEnumVariables(AReader);
    Writeln(Format('  [%s] enum variables: %d parameters and locals of %d (unit, type index) pairs; ' +
      '%d resolve, %d with another name, %d without a name; %d definition records without a unit, ' +
      '%d types declared in another unit than the record of their name, %d without an enumeration ' +
      'definition (other than Boolean types: %s)',
      [ATag, Audit.Variables, Audit.Types, Audit.Resolved, Audit.Wrong, Audit.Missing, Audit.DefsWithoutUnit,
       Audit.Elsewhere, Audit.NoDefinition, Audit.NoDefinitionOther]));
    Assert.IsTrue(Audit.Types > 5000,
      Format('%s: only %d enum types met in parameters and locals', [ATag, Audit.Types]));
    Assert.AreEqual(0, Audit.Wrong + Audit.Missing,
      Format('%s: %d of %d enum types (%d variables) do not resolve to the elements of their definition ' +
        'record: %d with another name, %d without one; e.g.%s',
        [ATag, Audit.Wrong + Audit.Missing, Audit.Types, Audit.Variables, Audit.Wrong, Audit.Missing,
         Audit.Examples]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwTypeIndexConsumers;

  procedure ExpectPointerLocal(AReader: TRsmReader; const ATag, AProc, ALocal, APointerType,
    ARecord: String);
  var
    Desc   : TRsmTypeDescription;
    Locals : IList<TRsmLocal>;
    ProcIdx: Integer;
    RecIdx : Integer;
  begin
    ProcIdx := AReader.FindProcByName(AProc);
    Assert.IsTrue(ProcIdx >= 0, Format('%s: routine %s not found', [ATag, AProc]));
    RecIdx := AReader.FindClassByName(ARecord);
    Assert.IsTrue(RecIdx >= 0, Format('%s: record %s not found', [ATag, ARecord]));
    Locals := AReader.Procs[ProcIdx].Locals;
    for var L := 0 to Locals.Count - 1 do
      if SameText(Locals[L].Name, ALocal) then
      begin
        Desc := AReader.DescribeUnitType(AReader.Procs[ProcIdx].SourceFileIdx, Locals[L].TypeIdx);
        Assert.AreEqual(APointerType, Desc.TypeName, Format('%s: declared type of %s.%s', [ATag, AProc, ALocal]));
        Assert.IsTrue(Desc.Located, Format('%s: declaration of %s not located', [ATag, APointerType]));
        Assert.AreEqual(-1, Desc.StructIdx, Format('%s: %s is a pointer type, no struct', [ATag, APointerType]));
        Assert.AreEqual(RecIdx, Desc.PointerTargetIdx,
          Format('%s: the record %s.%s (%s) points to', [ATag, AProc, ALocal, APointerType]));
        Exit;
      end;
    Assert.Fail(Format('%s: %s has no local %s', [ATag, AProc, ALocal]));
  end;

  procedure Check(AReader: TRsmReader; AMap: TMapFileParser; const ATag: String);
  var
    Audit: TTypeIndexAudit;
  begin
    Audit := AuditTypeIndexConsumers(AReader, AMap);
    Writeln(Format('  [%s] %s', [ATag, Audit.Summary]));
    if Audit.FirstDisagreement <> '' then
      Writeln(Format('  [%s] not at the .map address: %s', [ATag, Audit.FirstDisagreement]));
    if Audit.FirstUnclaimed <> '' then
      Writeln(Format('  [%s] local constants without a routine: %s', [ATag, Audit.FirstUnclaimed]));
    Assert.IsTrue(Audit.UnitVars > 10000, Format('%s: only %d variables with static storage', [ATag, Audit.UnitVars]));
    Assert.IsTrue(Audit.NamesInSeveralUnits > 100,
      Format('%s: only %d names declared by several units', [ATag, Audit.NamesInSeveralUnits]));
    Assert.IsTrue(Audit.RoutineConsts > 100,
      Format('%s: only %d typed constants local to a routine', [ATag, Audit.RoutineConsts]));
    // Not all of them: a constant of a routine the linker removed stays
    // without an addressed proc record (Format.md §6.73). Operator
    // routines (&op_...) are read now (RsmReadRoutineName), leaving 1 of
    // 824 (Win32) and 1 of 874 (Win64) unclaimed.
    Assert.IsTrue(Audit.RoutineConsts - Audit.RoutineKnown <= 2,
      Format('%s: the routine of %d of %d local constants was not identified',
        [ATag, Audit.RoutineConsts - Audit.RoutineKnown, Audit.RoutineConsts]));
    Assert.IsTrue(AReader.FindProcByName('TTextFormatFlags.&op_Implicit') >= 0,
      ATag + ': operator routine TTextFormatFlags.&op_Implicit not registered');
    if AMap <> nil then
    begin
      Assert.IsTrue(Audit.MapKnown > 10000,
        Format('%s: only %d unit-level variables found in the .map', [ATag, Audit.MapKnown]));
      Assert.AreEqual(Audit.MapKnown, Audit.MapAgree,
        ATag + ': a unit-level variable''s own address differs from the .map: ' + Audit.FirstDisagreement);
      Assert.AreEqual(Audit.ConstMapKnown, Audit.ConstMapAgree,
        ATag + ': a routine constant sits at none of the addresses the .map lists for its name');
    end;
    // The type index of every unit-level variable leads to its type's
    // declaration; of the parameters and locals a handful do not.
    Assert.AreEqual(0, Audit.UnitVarTypes.Unresolved + Audit.UnitVarTypes.NotLocated,
      Format('%s: unit-level variables whose type is not resolved (%d) or not located (%d)',
        [ATag, Audit.UnitVarTypes.Unresolved, Audit.UnitVarTypes.NotLocated]));
    Assert.AreEqual(0, Audit.LocalTypes.Unresolved,
      Format('%s: %d parameters and locals whose type index is not resolved', [ATag, Audit.LocalTypes.Unresolved]));
    Assert.IsTrue(Int64(Audit.LocalTypes.NotLocated) * 10000 <= Audit.LocalTypes.Total,
      Format('%s: the type declaration of %d of %d parameters and locals is not located',
        [ATag, Audit.LocalTypes.NotLocated, Audit.LocalTypes.Total]));
    // Every resolved type index leads to the definition of its type, the
    // one thing the evaluator reads a value by. The handful that do not
    // are no variables of their routine (DPT.Rsm.Format.md §6.100) and
    // have no type name either: there is no variable a list of built-in
    // type names could decide.
    Assert.AreEqual(0, Audit.UnitVarTypes.NoDefinition,
      Format('%s: %d unit-level variables whose type index leads to no type definition:%s',
        [ATag, Audit.UnitVarTypes.NoDefinition, Audit.UnitVarTypes.NoDefinitionExamples]));
    Assert.IsTrue(Int64(Audit.LocalTypes.NoDefinition) * 100000 <= Audit.LocalTypes.Total,
      Format('%s: %d of %d parameters and locals whose type index leads to no type definition:%s',
        [ATag, Audit.LocalTypes.NoDefinition, Audit.LocalTypes.Total, Audit.LocalTypes.NoDefinitionExamples]));
    Assert.AreEqual(0, Audit.LocalTypes.NoDefinitionNamed,
      ATag + ': a local whose type has a name and no definition:' + Audit.LocalTypes.NoDefinitionExamples);
    ExpectPointerLocal(AReader, ATag, 'CKonsMisDict.DataLoad', 'KonsMis', 'PKonsMis', 'TKonsMis');
    ExpectPointerLocal(AReader, ATag, 'CComputerDict.DataLoad', 'Computer', 'PComputer', 'TComputer');
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, FMap, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, FMapWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   The unit boundaries on the large corpus
///   (Test.DPT.Rsm.Scanner.AuditModuleChain): walking the 32-bit sizes
///   from the first boundary takes one step per unit behind the first and
///   ends on the last byte of the file, and every span between two
///   boundaries holds exactly one source-file record. The numbers are
///   printed, with the header byte +$17 the boundaries repeat (the
///   version of the compiler that built the file).
/// </summary>
/// <summary>
///   Guard on the large corpus for the routines that have several locals
///   of one name. The debugger does not read such a name as the first of
///   them when they are inline variables of different blocks, and it
///   knows them by the mark of the local record (TRsmLocal.BlockScoped):
///   so the locals of one name must agree in that mark. The ones without
///   it are the exception variables of several handlers of a routine
///   (DPT.Rsm.Format.md §6.86). The temporaries of the compiler, all
///   called ".", are counted apart: nobody asks for them by name, and
///   they do not agree in the mark.
///   Two inline variables of one name never share a frame slot, although
///   their blocks do not overlap. The debugger finds the TD32 record of a
///   local by its name and frame offset (TDebugger.Td32LocalOf), which
///   rests on that. The numbers are printed.
/// </summary>
procedure TRsmTfwTests.TestTfwLocalsOfOneName;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Count      : Integer;
    Earlier    : Boolean;
    FirstMixed : String;
    InlineVars : Integer;
    Mixed      : Integer;
    Plain      : Integer;
    Proc       : TRsmProc;
    Scoped     : Integer;
    SharedSlots: Integer;
    FirstShared: String;
    Temporaries: Integer;
  begin
    SharedSlots := 0;
    FirstShared := '';
    InlineVars := 0;
    Plain := 0;
    Mixed := 0;
    Temporaries := 0;
    FirstMixed := '';
    for var P: Integer := 0 to AReader.Procs.Count - 1 do
    begin
      Proc := AReader.Procs[P];
      for var I: Integer := 0 to Proc.Locals.Count - 2 do
      begin
        Earlier := False;
        for var J: Integer := 0 to I - 1 do
          if SameText(Proc.Locals[J].Name, Proc.Locals[I].Name) then
          begin
            Earlier := True;
            Break;
          end;
        if Earlier then Continue;
        Count := 0;
        Scoped := 0;
        for var J: Integer := I to Proc.Locals.Count - 1 do
          if SameText(Proc.Locals[J].Name, Proc.Locals[I].Name) then
          begin
            Inc(Count);
            if Proc.Locals[J].BlockScoped then
              Inc(Scoped);
          end;
        if Count < 2 then Continue;
        if Proc.Locals[I].Name = '.' then
          Inc(Temporaries)
        else if (Scoped <> 0) and (Scoped <> Count) then
        begin
          Inc(Mixed);
          if FirstMixed = '' then
            FirstMixed := Proc.Name + ': ' + Proc.Locals[I].Name;
        end
        else if Scoped = Count then
        begin
          Inc(InlineVars);
          for var J: Integer := I to Proc.Locals.Count - 1 do
            for var K: Integer := J + 1 to Proc.Locals.Count - 1 do
              if (Proc.Locals[J].Kind = lkBpRel) and (Proc.Locals[K].Kind = lkBpRel) and
                 (Proc.Locals[J].BpOffset = Proc.Locals[K].BpOffset) and
                 SameText(Proc.Locals[J].Name, Proc.Locals[I].Name) and
                 SameText(Proc.Locals[K].Name, Proc.Locals[I].Name) then
              begin
                Inc(SharedSlots);
                if FirstShared = '' then
                  FirstShared := Proc.Name + ': ' + Proc.Locals[I].Name;
              end;
        end
        else
          Inc(Plain);
      end;
    end;
    Writeln(Format('  [%s] names of several locals of a routine: %d of inline variables, %d of locals ' +
      'without the mark of a block, %d of temporaries', [ATag, InlineVars, Plain, Temporaries]));
    Assert.AreEqual(0, Mixed, ATag + ': locals of one name that differ in the mark of a block, first: ' + FirstMixed);
    Assert.AreEqual(0, SharedSlots, ATag + ': inline variables of one name in one frame slot, first: ' + FirstShared);
    Assert.IsTrue(InlineVars >= 100, Format('%s: only %d names of several inline variables', [ATag, InlineVars]));
    Assert.IsTrue(Plain >= 50, Format('%s: only %d names of several locals without the mark', [ATag, Plain]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   The lines of generic types on the large corpus. A breakpoint holds
///   one routine per routine its line has code in
///   (TMapFileParser.RoutinesOfSourceLine); a line of a generic collection
///   has code in tens of thousands of them. The line with the most
///   routines must come back with all of them, counted here from the line
///   entries, and within RoutinesBudgetMs: the routines are told apart
///   while the entries are walked once. The numbers of lines with code in
///   several routines and in more than the four debug registers hold
///   (DPT.Rsm.Format.md §6.81) are printed.
/// </summary>
procedure TRsmTfwTests.TestTfwRoutinesOfSourceLines;
const
  RoutinesBudgetMs = 1000;

  procedure Check(AMap: TMapFileParser; const ATag: String);
  var
    BestCount: Integer;
    BestKey  : String;
    Counts   : TDictionary<String, Integer>;
    Key      : String;
    LastStart: TDictionary<String, UInt64>;
    LineInfo : TMapLineNumber;
    Offset   : Integer;
    Routines : TArray<TMapLineRoutine>;
    Several  : Integer;
    Beyond   : Integer;
    Start    : UInt64;
    SW       : TStopwatch;
  begin
    Counts := TDictionary<String, Integer>.Create;
    LastStart := TDictionary<String, UInt64>.Create;
    try
      // The entries are in the order of their addresses, so the entries of
      // one line in one routine follow each other among those of the line.
      for var I: Integer := 0 to AMap.LineNumbersCnt - 1 do
      begin
        LineInfo := AMap.LineNumberByIndex[I];
        Key := LowerCase(LineInfo.SourceName) + '|' + IntToStr(LineInfo.LineNumber);
        AMap.ProcNameFromAddr(LineInfo.VA, Offset);
        Start := LineInfo.VA - UInt64(Offset);
        var Last: UInt64;
        if LastStart.TryGetValue(Key, Last) and (Last = Start) then
          Continue;
        LastStart.AddOrSetValue(Key, Start);
        if Counts.ContainsKey(Key) then
          Counts[Key] := Counts[Key] + 1
        else
          Counts.Add(Key, 1);
      end;
      BestCount := 0;
      Several := 0;
      Beyond := 0;
      for var Pair: System.Generics.Collections.TPair<String, Integer> in Counts do
      begin
        if Pair.Value > 1 then
          Inc(Several);
        if Pair.Value > 4 then
          Inc(Beyond);
        if Pair.Value > BestCount then
        begin
          BestCount := Pair.Value;
          BestKey := Pair.Key;
        end;
      end;

      SW := TStopwatch.StartNew;
      Routines := AMap.RoutinesOfSourceLine(BestKey.Substring(0, BestKey.IndexOf('|')),
        StrToInt(BestKey.Substring(BestKey.IndexOf('|') + 1)));
      SW.Stop;
      Writeln(Format('  [%s] %d source lines with code, %d in several routines, %d in more than four; ' +
        'most: %s in %d routines, found in %d ms', [ATag, Counts.Count, Several, Beyond, BestKey, BestCount,
        SW.ElapsedMilliseconds]));
      Assert.IsTrue(BestCount >= 1000, Format('%s: the line with the most routines has only %d', [ATag, BestCount]));
      Assert.AreEqual(BestCount, Integer(Length(Routines)), ATag + ': routines of ' + BestKey);
      Assert.IsTrue(SW.ElapsedMilliseconds < RoutinesBudgetMs,
        Format('%s: the routines of %s took %d ms', [ATag, BestKey, SW.ElapsedMilliseconds]));
    finally
      LastStart.Free;
      Counts.Free;
    end;
  end;

begin
  if ShouldSkip then Exit;
  Assert.IsNotNull(FMap, 'TFW.map is expected next to TFW.exe');
  Check(FMap, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 and Assigned(FMapWin64) then
    Check(FMapWin64, 'TFW Win64');
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwUnitBoundaries;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Audit: TModuleChainAudit;
  begin
    Audit := AuditModuleChain(AReader.Scanner);
    Writeln(Format('  [%s] %s; header +$17 = $%.2x', [ATag, Audit.Summary, AReader.Scanner.ByteAt($17)]));
    if Audit.FirstOddSpan <> '' then
      Writeln(Format('  [%s] %s', [ATag, Audit.FirstOddSpan]));
    Assert.AreEqual('', Audit.Broken, ATag + ': the walk over the unit boundaries');
    Assert.AreEqual<UInt32>(UInt32(AReader.SourceFiles.Count), Audit.HeaderCount, ATag + ': units in the header');
    Assert.AreEqual<Integer>(Integer(Audit.HeaderCount) - 1, Audit.Steps, ATag + ': one boundary per unit behind the first');
    Assert.AreEqual<NativeInt>(AReader.Scanner.Sz - 1, Audit.EndPos, ATag + ': the walk ends on the last byte of the file');
    Assert.IsTrue(Audit.Over64K > 1000, Format('%s: only %d units over 64 KB', [ATag, Audit.Over64K]));
    Assert.AreEqual<Integer>(0, Audit.OddSpans, ATag + ': spans without exactly one source file');
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   Guard on the large corpus for the characters a routine name may hold
///   besides those of an identifier
///   (Test.DPT.Rsm.GenericInstances.AuditRoutineNames): a routine of the
///   reader with such a name and an address is a routine the .map lists
///   at this address under this name. The numbers are printed.
/// </summary>
procedure TRsmTfwTests.TestTfwRoutineNamesMatchMap;

  procedure Check(AReader: TRsmReader; AMap: TMapFileParser; const ATag: String);
  var
    Audit: TRoutineNameAudit;
  begin
    Assert.IsNotNull(AMap, ATag + ': no .map');
    Audit := AuditRoutineNames(AReader, AMap);
    Writeln(Format('  [%s] %s', [ATag, Audit.Summary]));
    if Audit.Wrong > 0 then
      Writeln(Format('  [%s] not in the .map under their name:%s', [ATag, Audit.FirstWrong]));
    Assert.IsTrue(Audit.Checked > 10000, Format('%s: only %d routines checked', [ATag, Audit.Checked]));
    Assert.AreEqual<Integer>(0, Audit.Wrong, ATag + ': routines the .map does not list under their name');
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, FMap, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, FMapWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   The type definitions on the large corpus
///   (Test.DPT.Rsm.TypeDefs.AuditTypeDefinitions): for how many units the
///   run of definitions is found, how many definitions that are, and what
///   the pointer types say. The numbers are printed. Asserted: every unit
///   that registers a type has its run, each run is confirmed by a member
///   that names its own type (none merely fits the registered names), and
///   next to no registered type lies behind the run of its unit.
///   <para>Named probes: PKonsMis and PComputer lead to their records
///   through their definitions -- the two locals of the old first-hop
///   recoveries -- and PAd, the type of TFormAd.FAd, to TAd.</para>
///   <para>Named units, each the sample of a way to lose a run:
///   Spring.Collections holds typed constants of generic types, whose
///   values the file keeps as templates; in Base.Tel.Preferences a name
///   string in front of the run reads as a run of one definition followed
///   by a code block; the source file of
///   Tfw.Dashboard.Analysis.PassiveRechnungsabgrenzung.DataCollector has a
///   name of 67 characters, and the unit in front of it took its types
///   while the reader capped that name.</para>
/// </summary>
procedure TRsmTfwTests.TestTfwFieldSizes;
const
  MinFields = 200000;

  procedure ExpectFieldType(AReader: TRsmReader; const ATag, AClass, AField: String; ADefTag: Byte);
  var
    Cls    : Integer;
    Def    : TRsmTypeDef;
    DefUnit: Integer;
    Member : TRsmClassMember;
  begin
    Cls := AReader.FindClassByName(AClass);
    Assert.IsTrue(Cls >= 0, Format('%s: %s', [ATag, AClass]));
    Assert.IsTrue(AReader.FindClassMember(Cls, AField, Member), Format('%s: %s.%s', [ATag, AClass, AField]));
    Assert.IsTrue(AReader.TryGetTypeDef(Member.SourceFileIdx, Member.UnitTypeIdx, DefUnit, Def),
      Format('%s: definition of the type of %s.%s', [ATag, AClass, AField]));
    Assert.AreEqual<Byte>(ADefTag, Def.Tag, Format('%s: tag of the type of %s.%s', [ATag, AClass, AField]));
    Assert.IsTrue(Def.HasSizeOfItsTag, Format('%s: the type of %s.%s is %d bytes wide', [ATag, AClass, AField, Def.Size]));
    Assert.AreEqual<UInt32>(UInt32(Def.Size), Member.Size, Format('%s: size of %s.%s', [ATag, AClass, AField]));
  end;

  procedure ExpectUnitOfConstants(AReader: TRsmReader; const ATag, AUnit: String);
  var
    Base : TRsmTypeDef;
    Def  : TRsmTypeDef;
    First: UInt32;
    U    : Integer;
  begin
    U := AReader.Scanner.FindSourceFileByUnitName(AUnit);
    Assert.IsTrue(U >= 0, Format('%s: unit %s', [ATag, AUnit]));
    First := AReader.Scanner.UnitTypes.TypeDefFirstNumber(U);
    Assert.IsTrue(AReader.Scanner.ReadTypeDef(U, First, Def), Format('%s: first definition of %s', [ATag, AUnit]));
    Assert.AreEqual<Byte>(TRsmTypeDefTag.INTEGER_RANGE, Def.Tag, Format('%s: tag of the first definition of %s',
      [ATag, AUnit]));
    Assert.AreEqual<UInt64>(1, Def.Size, Format('%s: size of the first definition of %s', [ATag, AUnit]));
    Assert.AreEqual<UInt32>(First + 1, Def.RefNumber, Format('%s: base of the first definition of %s', [ATag, AUnit]));
    Assert.IsTrue(AReader.Scanner.ReadTypeDef(U, Def.RefNumber, Base), Format('%s: second definition of %s',
      [ATag, AUnit]));
    Assert.AreEqual<UInt64>(4, Base.Size, Format('%s: size of the base in %s', [ATag, AUnit]));
    Assert.AreEqual<UInt32>(First + 1, Base.RefNumber, Format('%s: the base in %s is its own base', [ATag, AUnit]));
  end;

const
  Helper = 'TArray.TQuickSortPartitionHelper<Base.Db.Dict.FieldCheck.TDictFieldInfo>';
var
  Cls   : Integer;
  Member: TRsmClassMember;
begin
  if ShouldSkip then Exit;
  CheckFieldSizes(FReader, 'TFW Win32', MinFields);
  ExpectFieldType(FReader, 'TFW Win32', 'CMigrationBase', 'FTasks', TRsmTypeDefTag.DYNAMIC_ARRAY);
  ExpectFieldType(FReader, 'TFW Win32', 'TTextEditor', 'FIMELayout', TRsmTypeDefTag.CLASS_TYPE);
  ExpectUnitOfConstants(FReader, 'TFW Win32', 'Tfw.Ah.Typ');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
  begin
    CheckFieldSizes(FReaderWin64, 'TFW Win64', MinFields);
    ExpectFieldType(FReaderWin64, 'TFW Win64', 'CMigrationBase', 'FTasks', TRsmTypeDefTag.DYNAMIC_ARRAY);
    ExpectFieldType(FReaderWin64, 'TFW Win64', Helper, 'pivot', TRsmTypeDefTag.RECORD_TYPE);
    Cls := FReaderWin64.FindClassByName(Helper);
    Assert.IsTrue(FReaderWin64.FindClassMember(Cls, 'pivot', Member), 'TFW Win64: pivot of ' + Helper);
    Assert.AreEqual<UInt32>(9, Member.Size, 'TFW Win64: size of pivot of ' + Helper);
    Assert.AreEqual<UInt32>(FReaderWin64.Classes[Cls].Size, Member.Offset + Member.Size,
      'TFW Win64: pivot is the last field of ' + Helper);
    ExpectUnitOfConstants(FReaderWin64, 'TFW Win64', 'Tfw.Ah.Typ');
    ExpectUnitOfConstants(FReaderWin64, 'TFW Win64', 'Base.Db.Field.Constants');
  end;
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwTypeDefinitions;

  procedure ExpectPointerType(AReader: TRsmReader; const ATag, AProc, ALocal, ARecord: String);
  var
    Def    : TRsmTypeDef;
    DefUnit: Integer;
    Locals : IList<TRsmLocal>;
    ProcIdx: Integer;
  begin
    ProcIdx := AReader.FindProcByName(AProc);
    Assert.IsTrue(ProcIdx >= 0, Format('%s: routine %s not found', [ATag, AProc]));
    Locals := AReader.Procs[ProcIdx].Locals;
    for var L := 0 to Locals.Count - 1 do
      if SameText(Locals[L].Name, ALocal) then
      begin
        Assert.IsTrue(AReader.TryGetTypeDef(AReader.Procs[ProcIdx].SourceFileIdx, Locals[L].TypeIdx, DefUnit, Def),
          Format('%s: no definition for the type of %s.%s', [ATag, AProc, ALocal]));
        Assert.AreEqual(Integer(TRsmTypeDefTag.POINTER), Integer(Def.Tag),
          Format('%s: definition tag of the type of %s.%s', [ATag, AProc, ALocal]));
        Assert.AreEqual(AReader.FindClassByName(ARecord),
          AReader.DescribeUnitType(AReader.Procs[ProcIdx].SourceFileIdx, Locals[L].TypeIdx).PointerTargetIdx,
          Format('%s: the record the type of %s.%s points to', [ATag, AProc, ALocal]));
        Exit;
      end;
    Assert.Fail(Format('%s: %s has no local %s', [ATag, AProc, ALocal]));
  end;

  procedure ExpectRun(AReader: TRsmReader; const ATag, AUnit: String; AMinDefinitions: Integer);
  var
    U: Integer;
  begin
    U := AReader.Scanner.FindSourceFileByUnitName(AUnit);
    Assert.IsTrue(U >= 0, Format('%s: unit %s is not in the reader', [ATag, AUnit]));
    Assert.IsTrue(AReader.Scanner.UnitTypes.TypeDefCount(U) >= AMinDefinitions,
      Format('%s: %s has %d definitions, expected at least %d',
        [ATag, AUnit, AReader.Scanner.UnitTypes.TypeDefCount(U), AMinDefinitions]));
  end;

  procedure ExpectOwnMembers(AReader: TRsmReader; const ATag, AUnit, AType: String);
  var
    Def  : TRsmTypeDef;
    Entry: TRsmUnitTypeEntry;
    U    : Integer;
  begin
    U := AReader.Scanner.FindSourceFileByUnitName(AUnit);
    Assert.IsTrue(U >= 0, Format('%s: unit %s is not in the reader', [ATag, AUnit]));
    Assert.IsTrue(AReader.Scanner.UnitTypes.FindTypeByName(U, AType, Entry),
      Format('%s: %s declares no type %s', [ATag, AUnit, AType]));
    Assert.IsTrue(AReader.Scanner.ReadTypeDef(U, Entry.Number, Def),
      Format('%s: no definition for %s.%s', [ATag, AUnit, AType]));
    Assert.AreEqual(Integer(TRsmTypeDefTag.CLASS_TYPE), Integer(Def.Tag),
      Format('%s: definition tag of %s.%s', [ATag, AUnit, AType]));
    Assert.AreEqual(Entry.Number, Def.MemberOwner,
      Format('%s: the type the members of %s.%s name', [ATag, AUnit, AType]));
  end;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Audit : TTypeDefAudit;
    Member: TRsmClassMember;
  begin
    Audit := AuditTypeDefinitions(AReader);
    Writeln(Format('  [%s] %s', [ATag, Audit.Summary]));
    Writeln(Format('  [%s] runs found from the record of the last routine: %d of %d; runs that only fit the names: %d',
      [ATag, AReader.Scanner.TypeDefScanner.UnitsByHint, AReader.Scanner.TypeDefScanner.UnitsFound,
       AReader.Scanner.TypeDefScanner.UnitsByNames]));
    if Audit.MissingUnits <> '' then
      Writeln(Format('  [%s] units without a run of definitions:%s', [ATag, Audit.MissingUnits]));
    if Audit.FirstBehindRun <> '' then
      Writeln(Format('  [%s] named types behind their run:%s', [ATag, Audit.FirstBehindRun]));
    if Audit.FirstRuleDiffers <> '' then
      Writeln(Format('  [%s] the name suggests another record: %s', [ATag, Audit.FirstRuleDiffers]));
    if Audit.FirstOverreach <> '' then
      Writeln(Format('  [%s] named after a record it does not point to: %s', [ATag, Audit.FirstOverreach]));
    if Audit.FirstSetOffRule <> '' then
      Writeln(Format('  [%s] sets off the rule:%s', [ATag, Audit.FirstSetOffRule]));
    // A set declared under a name has the bytes from that of the lowest
    // to that of the highest value of its element type, filled up to four
    // or eight; no set has a byte outside those that filling up does not
    // explain; and the definition says which byte the first one is --
    // of the type of a set constant, which has only the bytes its
    // elements need, nothing else says it.
    Assert.AreEqual(Audit.Sets, Audit.SetsFollowed + Audit.SetsNoElement,
      ATag + ': every set that names an element type is followed to the definition of an ordinal type');
    Assert.AreEqual(0, Audit.SetsNoElementOdd,
      ATag + ': a set without an element type has 32 bytes from the first one on and no symbol');
    Assert.IsTrue(Audit.SetsNamed > 500, Format('%s: only %d sets with a symbol whose element type was followed',
      [ATag, Audit.SetsNamed]));
    Assert.IsTrue(Audit.SetsShort > 300, Format('%s: only %d sets with fewer bytes than their element type spans',
      [ATag, Audit.SetsShort]));
    Assert.AreEqual(0, Audit.SetsNamedOffRule + Audit.SetsOutside, Format('%s: sets with a symbol that do not ' +
      'have the bytes from their lowest to their highest element (%d), sets with a byte outside (%d):%s',
      [ATag, Audit.SetsNamedOffRule, Audit.SetsOutside, Audit.FirstSetOffRule]));
    Assert.IsTrue(Audit.UnitsComplete > 3000, Format('%s: only %d units with complete imports', [ATag, Audit.UnitsComplete]));
    Assert.AreEqual(Int64(0), Audit.Unreadable, ATag + ': definitions that cannot be read again');
    // A unit without a run is one that declares no type -- the program
    // file is the only one.
    Assert.AreEqual(0, Audit.MissingWithTypes,
      Format('%s: units that register types and have no run of definitions:%s', [ATag, Audit.MissingUnits]));
    Assert.IsTrue(Audit.UnitsComplete - Audit.UnitsWithRun <= 1,
      Format('%s: %d units without a run of definitions:%s',
        [ATag, Audit.UnitsComplete - Audit.UnitsWithRun, Audit.MissingUnits]));
    Assert.IsTrue(Audit.Definitions > 2000000, Format('%s: only %d definitions', [ATag, Audit.Definitions]));
    Assert.AreEqual(0, AReader.Scanner.TypeDefScanner.UnitsByNames,
      ATag + ': runs no member confirms -- they only fit the names the unit registers');
    Assert.IsTrue(Audit.NamedBehindRun <= 5,
      Format('%s: %d registered types lie behind the run of their unit:%s',
        [ATag, Audit.NamedBehindRun, Audit.FirstBehindRun]));
    ExpectRun(AReader, ATag, 'Spring.Collections', 50000);
    ExpectRun(AReader, ATag, 'Base.Tel.Preferences', 1000);
    ExpectOwnMembers(AReader, ATag, 'Base.Tel.Preferences', 'CTphPreferencesBase');
    ExpectRun(AReader, ATag, 'Tfw.Dashboard.Analysis.PassiveRechnungsabgrenzung.DataCollector', 1);
    ExpectRun(AReader, ATag, 'Tfw.Dashboard.Analysis.EinkaufRechnungen.Frame', 1);
    ExpectPointerType(AReader, ATag, 'CKonsMisDict.DataLoad', 'KonsMis', 'TKonsMis');
    ExpectPointerType(AReader, ATag, 'CComputerDict.DataLoad', 'Computer', 'TComputer');
    Assert.IsTrue(AReader.FindClassMember('TFormAd', 'FAd', Member), ATag + ': TFormAd.FAd not found');
    Assert.AreEqual(AReader.FindClassByName('TAd'), AReader.FindStructByTypeIdx(Member.PointerTargetTypeIdx),
      ATag + ': the record TFormAd.FAd points to');
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   How far the members of TFW's classes and records are typed
///   (Test.DPT.Rsm.UnitEnums.AuditMemberTyping): by the type index of
///   their field record ($2C), by a type name, by a class or record. The
///   numbers are printed; the floors are a tripwire against losing the
///   field records of a whole kind of struct, as happened when the reader
///   demanded the closing byte directly behind the owner number.
///   <para>Two kinds of record the field table decides (Format.md §4.12,
///   §4.13): a record with the operators Initialize / Finalize is listed
///   with its fields (TLightweightMREW, TTblQueryEnumerator), and a record
///   without fields has none -- _TP_WAIT and _TP_POOL used to be listed
///   with the fields of the record that follows them.</para>
/// </summary>
procedure TRsmTfwTests.TestTfwMemberTypingCoverage;

  procedure ExpectRecord(AReader: TRsmReader; const ATag, AName: String; AWithMembers: Boolean);
  var
    Idx: Integer;
  begin
    Idx := AReader.FindClassByName(AName);
    Assert.IsTrue(Idx >= 0, Format('%s: %s must be listed', [ATag, AName]));
    Assert.IsTrue(AReader.Classes[Idx].Kind = skRecord, Format('%s: %s must be a record', [ATag, AName]));
    Assert.AreEqual(AWithMembers, AReader.Classes[Idx].Members.Count > 0,
      Format('%s: %s has %d members', [ATag, AName, AReader.Classes[Idx].Members.Count]));
  end;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Audit: TMemberTypingAudit;
  begin
    ExpectRecord(AReader, ATag, 'TLightweightMREW', True);
    ExpectRecord(AReader, ATag, 'TTblQueryEnumerator', True);
    ExpectRecord(AReader, ATag, '_TP_WAIT', False);
    ExpectRecord(AReader, ATag, '_TP_POOL', False);
    Audit := AuditMemberTyping(AReader);
    Writeln(Format('  [%s] %s', [ATag, Audit.Summary]));
    Assert.IsTrue(Audit.Members > 100000, Format('%s: only %d members', [ATag, Audit.Members]));
    Assert.IsTrue(Audit.WithUnitIndex * 100 >= Audit.Members * TfwMemberIndexFloorPercent,
      Format('%s: %d of %d members carry the type index of a field record, expected at least %d %%',
        [ATag, Audit.WithUnitIndex, Audit.Members, TfwMemberIndexFloorPercent]));
    Assert.IsTrue(Audit.StructTyped >= TfwMemberStructTypedFloor,
      Format('%s: %d members typed with a class or record, expected at least %d',
        [ATag, Audit.StructTyped, TfwMemberStructTypedFloor]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

/// <summary>
///   The classes of captured variables of TFW (Format.md §4.22), on both
///   platforms. The routine that creates an anonymous method has the
///   local __frame, and the body of the anonymous method the instance as
///   Self: the type index of both leads to such a class. Its fields come
///   from its field records alone, so each has a type index, none is
///   listed twice, and none is a field of the class that stands next to
///   it in the file. Its parent is TInterfacedObject, from its definition,
///   or none where it has no definition (TestTfwParentsOfClasses counts
///   them), and none is the parent of a declared class: while the parents
///   were derived from the layout, 1,044 Win32 classes
///   (TRttiInstMethParameter, TOpenPictureDialog ...) were descendants of
///   one, and four more on Win64 through the type ids of the whole file
///   (TLabeledEdit ...). The numbers are printed; the floors are a
///   tripwire.
/// </summary>
procedure TRsmTfwTests.TestTfwClosureClasses;

  procedure Check(AReader: TRsmReader; const ATag: String);
  var
    Bodies        : Integer;
    BodiesResolved: Integer;
    Cls           : TRsmClassInfo;
    Closures      : Integer;
    Desc          : TRsmTypeDescription;
    Examples      : String;
    Fields        : Integer;
    Frames        : Integer;
    FramesResolved: Integer;
    Local         : TRsmLocal;
    Missed        : String;
    Problems      : Integer;
    Proc          : TRsmProc;
    SameName      : Integer;
    StructTyped   : Integer;
    WithFields    : Integer;

    procedure Problem(const AText: String);
    begin
      Inc(Problems);
      if Problems <= 8 then
        Examples := Examples + sLineBreak + '    ' + AText;
    end;

  begin
    Closures := 0;
    Fields := 0;
    Problems := 0;
    SameName := 0;
    StructTyped := 0;
    WithFields := 0;
    Examples := '';
    for var I: Integer := 0 to AReader.Classes.Count - 1 do
    begin
      Cls := AReader.Classes[I];
      if not RsmIsClosureClassName(Cls.Name) then
      begin
        if RsmIsClosureClassName(Cls.ParentName) then
          Problem(Format('%s: parent %s', [Cls.Name, Cls.ParentName]));
        Continue;
      end;
      Inc(Closures);
      if (Cls.ParentName <> '') and (Cls.ParentName <> 'TInterfacedObject') then
        Problem(Format('%s: parent %s', [Cls.Name, Cls.ParentName]));
      if Cls.Members.Count > 0 then
        Inc(WithFields);
      for var M: Integer := 0 to Cls.Members.Count - 1 do
      begin
        Inc(Fields);
        if Cls.Members[M].UnitTypeIdx = 0 then
          Problem(Format('%s.%s: no type index', [Cls.Name, Cls.Members[M].Name]))
        else if AReader.DescribeUnitType(Cls.Members[M].SourceFileIdx, Cls.Members[M].UnitTypeIdx).StructIdx >= 0 then
          Inc(StructTyped);
        for var N: Integer := 0 to M - 1 do
          if SameText(Cls.Members[N].Name, Cls.Members[M].Name) then
            if Cls.Members[N].Offset = Cls.Members[M].Offset then
              Problem(Format('%s.%s: listed twice at offset %d', [Cls.Name, Cls.Members[M].Name,
                Cls.Members[M].Offset]))
            else
              Inc(SameName);
      end;
    end;

    Bodies := 0;
    BodiesResolved := 0;
    Frames := 0;
    FramesResolved := 0;
    Missed := '';
    for var I: Integer := 0 to AReader.Procs.Count - 1 do
    begin
      Proc := AReader.Procs[I];
      if Proc.ReferenceOnly or (Proc.Locals = nil) then Continue;
      for var L: Integer := 0 to Proc.Locals.Count - 1 do
      begin
        Local := Proc.Locals[L];
        if SameText(Local.Name, '__frame') then
        begin
          Inc(Frames);
          Desc := AReader.DescribeUnitType(Proc.SourceFileIdx, Local.TypeIdx);
          if (Desc.StructIdx >= 0) and RsmIsClosureClassName(AReader.Classes[Desc.StructIdx].Name) then
            Inc(FramesResolved)
          else if Missed.Length < 400 then
            Missed := Missed + Format(' %s.__frame ("%s")', [Proc.Name, Desc.TypeName]);
        end
        else if SameText(Local.Name, 'Self') and RsmIsClosureClassName(Proc.Name) and
                Proc.Name.EndsWith('$Body') then
        begin
          Inc(Bodies);
          Desc := AReader.DescribeUnitType(Proc.SourceFileIdx, Local.TypeIdx);
          if (Desc.StructIdx >= 0) and RsmIsClosureClassName(AReader.Classes[Desc.StructIdx].Name) then
            Inc(BodiesResolved)
          else if Missed.Length < 400 then
            Missed := Missed + Format(' %s.Self ("%s")', [Proc.Name, Desc.TypeName]);
        end;
      end;
    end;

    Writeln(Format('  [%s] %d classes of captured variables, %d of them with fields; %d fields, %d typed with a ' +
      'class or record, %d of a name the class has twice; __frame of %d routines, %d lead to such a class; ' +
      'Self of %d bodies, %d lead to such a class', [ATag, Closures, WithFields, Fields, StructTyped, SameName, Frames,
      FramesResolved, Bodies, BodiesResolved]));
    if Missed <> '' then
      Writeln(Format('  [%s] not led to a class of captured variables:%s', [ATag, Missed]));
    Assert.AreEqual(0, Problems, ATag + ':' + Examples);
    Assert.IsTrue(Closures >= TfwClosureClassFloor, Format('%s: only %d classes of captured variables', [ATag, Closures]));
    Assert.IsTrue(Fields >= TfwClosureFieldFloor, Format('%s: only %d fields', [ATag, Fields]));
    Assert.IsTrue(StructTyped >= TfwClosureStructTypedFloor, Format('%s: only %d fields typed with a class or record',
      [ATag, StructTyped]));
    Assert.IsTrue(FramesResolved * 100 >= Frames * TfwClosureFrameFloorPercent,
      Format('%s: __frame of %d of %d routines leads to a class of captured variables', [ATag, FramesResolved, Frames]));
    Assert.IsTrue(BodiesResolved * 100 >= Bodies * TfwClosureFrameFloorPercent,
      Format('%s: Self of %d of %d bodies leads to a class of captured variables', [ATag, BodiesResolved, Bodies]));
  end;

begin
  if ShouldSkip then Exit;
  Check(FReader, 'TFW Win32');
  {$IFDEF CPUX64}
  if not ShouldSkipWin64 then
    Check(FReaderWin64, 'TFW Win64');
  {$ENDIF}
end;

procedure TRsmTfwTests.TestTfwFieldTypesAgreeWithTd32;
var
  Census : TFieldTypeCensus;
  Td32   : TTd32Reader;
  TdsPath: String;

  procedure ExpectEdge(const AStruct, AField, AType: String);
  var
    Idx   : Integer;
    Probe : TRsmClassMember;
  begin
    Assert.IsTrue(FReader.FindClassMember(AStruct, AField, Probe),
      Format('%s.%s must be a member', [AStruct, AField]));
    Idx := FReader.FindStructByTypeIdx(Probe.TypeIdx);
    Assert.IsTrue(Idx >= 0, Format('%s.%s must be typed with a struct', [AStruct, AField]));
    Assert.AreEqual(AType, FReader.Classes[Idx].Name, Format('type of %s.%s', [AStruct, AField]));
  end;

begin
  if ShouldSkip then Exit;

  ExpectEdge('TComputer', 'OS', 'TComputerOS');
  ExpectEdge('TUser', 'RecHeader', 'TRecHeader');

  TdsPath := ChangeFileExt(TfwExePath, '.tds');
  if not TFile.Exists(TdsPath) then
  begin
    Writeln('  WARNING: ' + TdsPath + ' missing; the comparison with TD32 is skipped');
    Exit;
  end;
  Td32 := TTd32Reader.Create;
  try
    Td32.LoadFromTdsFile(TdsPath);
    Assert.IsTrue(Td32.Classes.Count > 0, 'no structs in ' + TdsPath);
    Census := CompareFieldStructTypes(FReader, Td32);
    Writeln('  ' + Census.Summary);
    Writeln('  ' + Census.LayoutSummary);
    if Census.LayoutExamples <> '' then
      Writeln('  layout:' + Census.LayoutExamples);
    if Census.Examples <> '' then
      Writeln('  other struct:' + Census.Examples);
    if Census.UntypedExamples <> '' then
      Writeln('  untyped:' + Census.UntypedExamples);
    if Census.AbsentExamples <> '' then
      Writeln('  struct not listed:' + Census.AbsentExamples);
    Assert.IsTrue(Census.Edges > 1000, Format('only %d fields to compare', [Census.Edges]));
    Assert.AreEqual(0, Census.Wrong, 'fields typed with another struct than TD32 names:' + Census.Examples);
  finally
    Td32.Free;
  end;
end;

procedure TRsmTfwTests.TestTfwSynthEnumPhantomResidual;
const
  Dropped: array[0..4] of String = (
    'QOS_OBJECT_HDR', 'tagXFORM', 'IRichChunk', 'NET_STRING',
    'DXGI_COLOR_SPACE_TYPE');

  function EnumDefIndex(const AName: String): Integer;
  var
    Defs: IList<TRsmEnumDef>;
    I   : Integer;
  begin
    Result := -1;
    Defs := FReader.EnumDefs;
    for I := 0 to Defs.Count - 1 do
      if SameText(Defs[I].TypeName, AName) then Exit(I);
  end;

  function ClassKind(const AName: String; out AFound: Boolean): TRsmStructKind;
  var
    Cx: Integer;
  begin
    Result := skClass;
    Cx := FReader.FindClassByName(AName);
    AFound := Cx >= 0;
    if AFound then Result := FReader.Classes[Cx].Kind;
  end;

  // Mirror of Reader.pas IsNonEnumTypeName -- the conventions condition
  // (c) drops. Used both to assert the dropped names are gone AND that
  // NO survivor still matches (the pass left none behind).
  function MatchesDroppedConvention(const AName: String): Boolean;
  var
    K        : Integer;
    AllCaps  : Boolean;
    HasLetter: Boolean;
  begin
    Result := False;
    if Length(AName) < 2 then Exit;
    if (AName[1] = 'T') and CharInSet(AName[2], ['A'..'Z']) then Exit;
    if (AName[1] = 'I') and CharInSet(AName[2], ['A'..'Z']) then Exit(True);
    if (AName[1] = 'P') and CharInSet(AName[2], ['A'..'Z']) then Exit(True);
    if AName[1] = '_' then Exit(True);
    if (Length(AName) >= 4) and (AName[1] = 't') and (AName[2] = 'a') and
       (AName[3] = 'g') and CharInSet(AName[4], ['A'..'Z']) then Exit(True);
    if Length(AName) >= 4 then
    begin
      AllCaps := True;
      HasLetter := False;
      for K := 1 to Length(AName) do
        if CharInSet(AName[K], ['A'..'Z']) then HasLetter := True
        else if not CharInSet(AName[K], ['0'..'9', '_']) then
        begin AllCaps := False; Break; end;
      if AllCaps and HasLetter then Exit(True);
    end;
  end;

var
  Defs   : IList<TRsmEnumDef>;
  I      : Integer;
  Zug    : Integer;
  Found  : Boolean;
  Kind   : TRsmStructKind;
  Leaked : String;
begin
  if ShouldSkip then Exit;
  Defs := FReader.EnumDefs;

  // (1) The representative phantoms are DROPPED -- no longer EnumDefs.
  for I := Low(Dropped) to High(Dropped) do
    Assert.AreEqual<Integer>(-1, EnumDefIndex(Dropped[I]),
      Format('§6.25 closure: phantom EnumDef "%s" must be dropped by the ' +
             'naming-convention pass (condition (c)). Still present => the ' +
             'drop regressed or the convention no longer matches it.',
             [Dropped[I]]));

  // (2) No SURVIVING synthesised EnumDef still matches a dropped
  // convention -- the pass left none behind. (Real $03 enums are never
  // synthesised, and T<Upper> names are protected, so any match here is
  // a phantom the pass should have removed.)
  Leaked := '';
  for I := 0 to Defs.Count - 1 do
    if Defs[I].Synthesized and MatchesDroppedConvention(Defs[I].TypeName) then
    begin
      Leaked := Defs[I].TypeName;
      Break;
    end;
  Assert.AreEqual('', Leaked,
    Format('§6.25 closure: a synthesised EnumDef ("%s") still matches a ' +
           'dropped naming convention -- the (c) pass missed it.', [Leaked]));

  // (3) LEAKAGE GUARDS -- genuine enums must survive.
  // TPictureFormat: a plain T-prefixed sparse enum.
  Assert.IsTrue(EnumDefIndex('TPictureFormat') >= 0,
    'Leakage guard: genuine sparse enum TPictureFormat (pfBMP/pfGIF/...) ' +
    'must survive -- the T<Upper> protection failed if it is gone.');
  // TZO: all-caps T-prefixed real enum (zoNone/zoBilanz/zoGuV) -- the
  // scariest case, caught by the ALL-CAPS rule WITHOUT the T<Upper>
  // guard. Its survival proves the guard order is correct.
  Assert.IsTrue(EnumDefIndex('TZO') >= 0,
    'Leakage guard: all-caps T-prefixed enum TZO must survive -- if it is ' +
    'gone, the ALL-CAPS rule fired before the T<Upper> protection.');

  // (4) TZUGFeRDXMLObjectTyp is a genuine large enum. It survives
  // because (c) protects T<Upper>. It used to be listed as an empty
  // record as well -- by the property pass that is gone (Format.md
  // §4.16), not by the record discovery -- and that was the reason given
  // for filter (a) being skClass-only; no struct has its name now.
  Zug := EnumDefIndex('TZUGFeRDXMLObjectTyp');
  Assert.IsTrue(Zug >= 0,
    'Leakage guard: genuine enum TZUGFeRDXMLObjectTyp must survive ' +
    '(T<Upper>-protected).');
  Assert.IsTrue((Defs[Zug].Elements <> nil) and (Defs[Zug].Elements.Count >= 50),
    'TZUGFeRDXMLObjectTyp must carry its large enum element set (was 131).');
  ClassKind('TZUGFeRDXMLObjectTyp', Found);
  Assert.IsFalse(Found,
    'TZUGFeRDXMLObjectTyp is an enum and must not be listed as a struct.');
  Kind := ClassKind('TThreadPriority', Found);
  Assert.IsFalse(Found and (Kind = skRecord),
    'TThreadPriority must NOT be skRecord on current TFW (the old ' +
    'FilterPhantomEnumDefs comment example is stale).');

  // (5) §6.25 R2 / §4.18 closure: a synthesised EnumDef's UnitName now
  // comes from the `$70` source-file introducer (FCurrentSourceFileIdx),
  // never the retired 1 MB name-search that could grab a class method.
  // INVARIANT: no surviving synth EnumDef has a "TClass.Method" unit
  // (first dotted segment a T/E/I+Upper type ident). Under the old
  // name-search this FAILED on ≥2 TFW enums (TNumColorsRange ->
  // "TPlannerColorArrayList.Add", TIdOnTLSNegotiationFailure ->
  // "TIdExplicitTLSServer.InitComponent"); the `$70` anchor gives their
  // real units (observed PlanObj / IdExplicitTLSClientServerBase) and the
  // C-prefix method overshoots the old T/E/I filter couldn't catch
  // (TZUGFeRDXMLObjectTyp -> "CZUGFeRD….GetSequence" -> Base.Xsd.ZUGFeRD.Types).
  Leaked := '';
  for I := 0 to Defs.Count - 1 do
    if Defs[I].Synthesized then
    begin
      var U: String := Defs[I].UnitName;
      var D: Integer := Pos('.', U);
      if D > 1 then
      begin
        var Seg: String := Copy(U, 1, D - 1);
        if (Length(Seg) >= 2) and CharInSet(Seg[1], ['T', 'E', 'I']) and
           CharInSet(Seg[2], ['A'..'Z']) then
        begin Leaked := Defs[I].TypeName + ' -> ' + U; Break; end;
      end;
    end;
  Assert.AreEqual('', Leaked,
    Format('§6.25 R2: synthesised EnumDef has a TClass.Method UnitName ' +
           '("%s") -- the $70 introducer source regressed to the old ' +
           'name-search heuristic.', [Leaked]));
end;

procedure TRsmTfwTests.TestTfwEnumDefNoSameUnitSynthDuplicate;
// §6.25 closure (d). A synthesised EnumDef that shares its (TypeName,
// UnitName) with a $03-sourced def is the SAME Delphi type and must be
// dropped (the $03 is authoritative). The diagnostic this replaced found
// 24 such same-unit synth duplicates on TFW (TLngTyp, TPictureFormat, ...,
// incl. zero-element-overlap pollution like TCalFirstWeekMode) plus ONE
// cross-unit homonym (TDataType: synth in VCLTee.TeeSpline, $03 in bmpfilt)
// that must SURVIVE.
var
  Defs       : IList<TRsmEnumDef>;
  Names03    : IKeyValue<String, Boolean>;  // lc name           -> $03 exists
  Names03Unit: IKeyValue<String, Boolean>;  // "lc name|lc unit"  -> $03 exists
  I          : Integer;
  Violation  : String;
  CrossUnitKept: Integer;
begin
  if ShouldSkip then Exit;
  Defs := FReader.EnumDefs;
  Names03     := Collections.NewPlainKeyValue<String, Boolean>;
  Names03Unit := Collections.NewPlainKeyValue<String, Boolean>;
  for I := 0 to Defs.Count - 1 do
    if not Defs[I].Synthesized then
    begin
      Names03[LowerCase(Defs[I].TypeName)] := True;
      Names03Unit[LowerCase(Defs[I].TypeName) + '|' +
                  LowerCase(Defs[I].UnitName)] := True;
    end;

  // (1) Invariant: no surviving SYNTHESISED def shares (name, unit) with a
  // $03-sourced def. (Before condition (d): 24 violations on TFW.)
  Violation := '';
  CrossUnitKept := 0;
  for I := 0 to Defs.Count - 1 do
    if Defs[I].Synthesized then
    begin
      if Names03Unit.ContainsKey(LowerCase(Defs[I].TypeName) + '|' +
                                 LowerCase(Defs[I].UnitName)) then
      begin
        if Violation = '' then
          Violation := Defs[I].TypeName + ' (' + Defs[I].UnitName + ')';
      end
      // (2) leakage / non-vacuity: a synth whose same-name $03 sibling(s)
      // live in OTHER units is a genuine cross-unit homonym -- it must NOT
      // be dropped (the drop is unit-scoped). Counting these also proves
      // the test isn't vacuously green from all doublings vanishing.
      else if Names03.ContainsKey(LowerCase(Defs[I].TypeName)) then
        Inc(CrossUnitKept);
    end;

  Assert.AreEqual('', Violation,
    Format('§6.25 (d): synthesised EnumDef "%s" still shares its unit with a ' +
           '$03-sourced def of the same name -- the same-type duplicate drop ' +
           'regressed.', [Violation]));
  Assert.IsTrue(CrossUnitKept > 0,
    'Leakage/non-vacuity: expected at least one synthesised EnumDef whose ' +
    'same-name $03 sibling lives in a DIFFERENT unit to survive (a genuine ' +
    'cross-unit homonym, e.g. TDataType). Zero means either over-drop or no ' +
    'doublings present at all.');
end;

{ TRsmTestLibTests }

procedure TRsmTestLibTests.SetupFixture;
begin
  LoadPrimaryFixture(TestLibExePath, 'Test.Lib');
end;

procedure TRsmTestLibTests.TearDownFixture;
begin
  FreePrimaryFixture;
end;

procedure TRsmTestLibTests.TestLargeBinaryNonTClassDiscovered;
var
  Member : TRsmClassMember;
begin
  if ShouldSkip then Exit;
  // Uses the shared FReader loaded once in SetupFixture.
  // The C-prefixed class is discovered at large-binary scale.
  Assert.IsTrue(FReader.FindClassByName('CJwksValidator') >= 0,
    'CJwksValidator (C-prefixed) must be discovered in the ~172 MB Test.Lib.rsm');
  // ...with its own fields at the live instance offsets (Win32 4-byte
  // slots: VMT@0, FCache@4, FExpectedAudience@8, FExpectedIssuer@12,
  // FExpectedTenantId@16, FExpectedProductId@20).
  Assert.IsTrue(FReader.FindClassMember('CJwksValidator', 'FCache', Member),
    'CJwksValidator.FCache must resolve');
  Assert.AreEqual<UInt32>(4, Member.Offset, 'FCache @4 (right after VMT)');
  Assert.IsTrue(FReader.FindClassMember('CJwksValidator', 'FExpectedTenantId', Member),
    'CJwksValidator.FExpectedTenantId must resolve');
  Assert.AreEqual<UInt32>(16, Member.Offset, 'FExpectedTenantId @16');
  // Leakage guard: a neighbouring T-class is still discovered too.
  Assert.IsTrue(FReader.FindClassByName('TJwtValidationResult') >= 0,
    'TJwtValidationResult (T-prefixed) must still be discovered');
end;

procedure TRsmTestLibTests.TestExpectedTenantIdFieldRecordShapePinned;
const
  // FExpectedTenantId @ instance offset 16 on CTestJwksValidator's
  // class CJwksValidator.
  CFieldName = 'FExpectedTenantId';
  CFieldOff  = 16;
var
  Sz, P    : NativeInt;
  NL       : Integer;
  Name     : String;
  After    : NativeInt;
  EndOff   : NativeInt;
  I        : NativeInt;
  Found    : Boolean;
begin
  if ShouldSkip then Exit;
  // §6.33 SHAPE PIN (large binary). Decodes the managed-reference $2C
  // field record for CJwksValidator.FExpectedTenantId in the current
  // Test.Lib.rsm (RsmTaifunData corpus) and pins the byte layout:
  //   $2C <NL> 'FExpectedTenantId' 00 <scope> 00 <typeLo> <2*off>
  //       9C 09 <6 secondary bytes> 07 00 00 08 <parentLo> <parentHi>
  //   * After+3 = $04 = the single-byte UnicodeString id (the WHOLE
  //     type id; NOT a 2-byte value) -- position unchanged
  //   * After+4 = $20 = 2 x the field's instance offset (16) -- a
  //     positional byte, NOT a type-id high byte. This is why folding
  //     it in produced the unmapped $2004 the old linker emitted.
  //   * BodyLen = 13, "$9C $09" marker at After+5..+6
  // The current corpus emits the longer body=13 / "$9C $09" managed-
  // reference form (a newer Delphi managed-field encoding -- the
  // secondary-id section grew from 2 to 6 bytes); the older builds
  // emitted body=9 / "$9C $01". The UnicodeString id stays at After+3
  // either way. The number behind the secondary bytes ($0391 here) is
  // the type number of the owning class in its unit (Format.md §4.9
  // "Whose field: the owner"). How the field is typed is pinned
  // separately by TestCJwksValidatorFieldsAreTyped. This test pins the
  // byte shape only.
  Sz    := FReader.Scanner.Sz;
  P     := 0;
  Found := False;
  while (P + 64 < Sz) and (not Found) do
  begin
    // Locate the $2C field record by name (offset-free: robust to
    // fixture rebuilds). The name length byte sits at TagOff+1.
    if FReader.Scanner.ByteAt(P) <> $2C then begin Inc(P); Continue; end;
    NL := FReader.Scanner.ByteAt(P + 1);
    if (NL <> Length(CFieldName)) or (P + 2 + NL + 12 >= Sz) then
    begin Inc(P); Continue; end;
    After := P + 2 + NL;
    if (FReader.Scanner.ByteAt(After) <> $00) or
       (FReader.Scanner.ByteAt(After + 2) <> $00) then
    begin Inc(P); Continue; end;
    if not FReader.Scanner.ReadIdentifier(P + 1, Name) then
    begin Inc(P); Continue; end;
    if not SameText(Name, CFieldName) then begin Inc(P); Continue; end;
    // Locate the "07 00 00 08" terminator to confirm body length.
    EndOff := -1;
    for I := After + 5 to After + 30 do
    begin
      if I + 5 > Sz then Break;
      if (FReader.Scanner.ByteAt(I) = $07) and
         (FReader.Scanner.ByteAt(I + 1) = $00) and
         (FReader.Scanner.ByteAt(I + 2) = $00) and
         (FReader.Scanner.ByteAt(I + 3) = $08) then
      begin EndOff := I; Break; end;
    end;
    if EndOff < 0 then begin Inc(P); Continue; end;
    // Pin the decoded shape.
    Assert.AreEqual<Integer>(13, EndOff - After,
      'FExpectedTenantId field record must be body=13 (managed reference, ' +
      'current $9C $09 form)');
    Assert.AreEqual<Byte>($9C, FReader.Scanner.ByteAt(After + 5),
      'managed-ref marker byte 1 at After+5');
    Assert.AreEqual<Byte>($09, FReader.Scanner.ByteAt(After + 6),
      'managed-ref marker byte 2 at After+6 (current $09 form)');
    Assert.AreEqual<Byte>($04, FReader.Scanner.ByteAt(After + 3),
      'After+3 is the single-byte UnicodeString id $04');
    Assert.AreEqual<Byte>(Byte(2 * CFieldOff), FReader.Scanner.ByteAt(After + 4),
      'After+4 is 2 x the field instance offset (positional, not a type byte)');
    Found := True;
  end;
  Assert.IsTrue(Found,
    'CJwksValidator.FExpectedTenantId $2C field record not found in Test.Lib.rsm');
end;

procedure TRsmTestLibTests.TestCJwksValidatorFieldsAreTyped;
const
  StringFields: array[0..2] of String = ('FExpectedTenantId', 'FExpectedAudience', 'FExpectedProductId');
var
  Cls     : Integer;
  Member  : TRsmClassMember;
  TypeName: String;
begin
  if ShouldSkip then Exit;
  Cls := FReader.FindClassByName('CJwksValidator');
  Assert.IsTrue(Cls >= 0, 'CJwksValidator');
  for var I: Integer := Low(StringFields) to High(StringFields) do
  begin
    Assert.IsTrue(FReader.FindClassMember(Cls, StringFields[I], Member), StringFields[I] + ' resolves');
    Assert.IsTrue(Member.UnitTypeIdx <> 0, StringFields[I] + ' has a type number');
    Assert.IsTrue(FReader.ResolveUnitTypeIndex(Member.SourceFileIdx, Member.UnitTypeIdx, TypeName) <> tioUnknown,
      StringFields[I] + ': the type number resolves');
    Assert.AreEqual('UnicodeString', TypeName, StringFields[I] + ': the type the number resolves to');
    Assert.AreEqual<UInt32>(0, Member.TypeIdx, StringFields[I] + ' is no struct');
  end;
  Assert.IsTrue(FReader.FindClassMember(Cls, 'FCache', Member), 'FCache resolves');
  Assert.IsTrue(Member.TypeIdx <> 0, 'FCache is typed with its class');
  Assert.AreEqual<UInt16>(0, Member.PrimitiveTypeId, 'FCache carries no primitive type id');
end;

/// <summary>
///   The names with a letter outside ASCII of the second corpus: in every
///   one of them the characters beyond ASCII are letters, so the wider
///   alphabet let nothing in that is no name.
/// </summary>
procedure TRsmTestLibTests.TestNamesBeyondAscii;
var
  Names: TNamesBeyondAscii;
begin
  if ShouldSkip then Exit;
  Names := NamesBeyondAscii(FReader);
  Writeln(Format('  Test.Lib: %s%s', [Names.Summary, Names.Examples]));
  Assert.AreEqual(0, Names.Odd,
    Format('%d names with a character beyond ASCII that is no letter, e.g.%s', [Names.Odd, Names.OddExamples]));
end;

procedure TRsmTestLibTests.TestTypeDefinitions;
var
  Audit: TTypeDefAudit;
  Def  : TRsmTypeDef;
  Entry: TRsmUnitTypeEntry;
  U    : Integer;
begin
  if ShouldSkip then Exit;
  Audit := AuditTypeDefinitions(FReader);
  Writeln('  [Test.Lib] ' + Audit.Summary);
  Writeln(Format('  [Test.Lib] runs found from the record of the last routine: %d of %d; runs that only fit the names: %d',
    [FReader.Scanner.TypeDefScanner.UnitsByHint, FReader.Scanner.TypeDefScanner.UnitsFound,
     FReader.Scanner.TypeDefScanner.UnitsByNames]));
  if Audit.MissingUnits <> '' then
    Writeln('  [Test.Lib] units without a run of definitions:' + Audit.MissingUnits);
  Assert.IsTrue(Audit.UnitsComplete > 1500, Format('only %d units with complete imports', [Audit.UnitsComplete]));
  Assert.AreEqual(Int64(0), Audit.Unreadable, 'definitions that cannot be read again');
  // A unit without a run is one that declares no type -- the program
  // file is the only one.
  Assert.AreEqual(0, Audit.MissingWithTypes,
    'units that register types and have no run of definitions:' + Audit.MissingUnits);
  Assert.IsTrue(Audit.UnitsComplete - Audit.UnitsWithRun <= 1,
    Format('%d units without a run of definitions:%s', [Audit.UnitsComplete - Audit.UnitsWithRun, Audit.MissingUnits]));
  Assert.AreEqual(0, FReader.Scanner.TypeDefScanner.UnitsByNames,
    'runs no member confirms -- they only fit the names the unit registers');
  // The bytes of the sets, as in TestTfwTypeDefinitions.
  Assert.AreEqual(Audit.Sets, Audit.SetsFollowed + Audit.SetsNoElement,
    'every set that names an element type is followed to the definition of an ordinal type');
  Assert.AreEqual(0, Audit.SetsNoElementOdd,
    'a set without an element type has 32 bytes from the first one on and no symbol');
  Assert.IsTrue(Audit.SetsNamed > 500, Format('only %d sets with a symbol whose element type was followed',
    [Audit.SetsNamed]));
  Assert.AreEqual(0, Audit.SetsNamedOffRule + Audit.SetsOutside, Format('sets with a symbol that do not have ' +
    'the bytes from their lowest to their highest element (%d), sets with a byte outside (%d):%s',
    [Audit.SetsNamedOffRule, Audit.SetsOutside, Audit.FirstSetOffRule]));

  U := FReader.Scanner.FindSourceFileByUnitName('Test.Base.Utils');
  Assert.IsTrue(U >= 0, 'unit Test.Base.Utils');
  Assert.IsTrue(FReader.Scanner.UnitTypes.TypeDefCount(U) >= 2000,
    Format('Test.Base.Utils has %d definitions', [FReader.Scanner.UnitTypes.TypeDefCount(U)]));

  U := FReader.Scanner.FindSourceFileByUnitName('Test.Base.License');
  Assert.IsTrue(U >= 0, 'unit Test.Base.License');
  Assert.IsTrue(FReader.Scanner.UnitTypes.FindTypeByName(U, 'TestLicense', Entry), 'Test.Base.License declares TestLicense');
  Assert.IsTrue(FReader.Scanner.ReadTypeDef(U, Entry.Number, Def), 'the definition of TestLicense');
  Assert.AreEqual(Integer(TRsmTypeDefTag.CLASS_TYPE), Integer(Def.Tag), 'definition tag of TestLicense');
  Assert.AreEqual(Entry.Number, Def.MemberOwner, 'the type the members of TestLicense name');
end;

procedure TRsmTestLibTests.TestFieldSizes;
begin
  if ShouldSkip then Exit;
  CheckFieldSizes(FReader, 'Test.Lib', 75000);
end;

procedure TRsmTestLibTests.TestFieldsFromDefinitions;
const
  MinStructs = 22000;
  MinFields  = 75000;
var
  Cls: Integer;
begin
  if ShouldSkip then Exit;
  CheckFieldsAgainstDefinitions(FReader, 'Test.Lib', MinStructs, MinFields);
  Cls := FReader.FindClassByName('CJwksValidator');
  Assert.IsTrue(Cls >= 0, 'CJwksValidator');
  Assert.AreEqual(5, Integer(FReader.Classes[Cls].Members.Count), 'fields of CJwksValidator');

  Cls := FReader.FindClassByName('TComparer<System.AnsiChar>', 'System.Generics.Defaults');
  Assert.IsTrue(Cls >= 0, 'TComparer<System.AnsiChar>');
  Assert.AreEqual(0, Integer(FReader.Classes[Cls].Members.Count), 'fields of TComparer<System.AnsiChar>');
  Cls := FReader.FindClassByName('TEnumerableBase<System.Boolean>', 'Spring.Collections.Base');
  Assert.IsTrue(Cls >= 0, 'TEnumerableBase<System.Boolean>');
  Assert.AreEqual(1, Integer(FReader.Classes[Cls].Members.Count), 'fields of TEnumerableBase<System.Boolean>');
  Assert.AreEqual('fComparer', FReader.Classes[Cls].Members[0].Name, 'the field of TEnumerableBase<System.Boolean>');
end;

initialization
  TDUnitX.RegisterTestFixture(TRsmTfwTests);
  TDUnitX.RegisterTestFixture(TRsmTestLibTests);

end.
