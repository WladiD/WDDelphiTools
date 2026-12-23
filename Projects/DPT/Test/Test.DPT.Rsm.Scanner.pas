// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit Test.DPT.Rsm.Scanner;

// Direct tests for TRsmScanner: loads the DebugTarget .rsm fixture
// and asserts the raw scan output (procs, classes, globals, enum
// constants, type aliases). These tests bypass the
// TRsmReader facade so a regression in the byte-stream walk
// can be pinned to the scanner and not the post-process passes
// that sit on top.

interface

uses
  DUnitX.TestFramework,

  DPT.Rsm.Scanner;

type

  /// What a walk over the unit boundaries of a symbol file found
  /// (AuditModuleChain): the count of units the header gives, the
  /// boundaries in file order, the steps taken, how many of them were
  /// longer than 64 KB, where the walk ended and why it ended early
  /// (empty when it did not), and how many of the spans between two
  /// boundaries do not hold exactly one source-file record.
  TModuleChainAudit = record
    Boundaries     : TArray<NativeInt>;
    Broken         : String;
    EndPos         : NativeInt;
    FirstOddSpan   : String;
    HeaderCount    : UInt32;
    OddSpans       : Integer;
    Over64K        : Integer;
    Steps          : Integer;
    function Summary: String;
  end;

  [TestFixture]
  TRsmScannerTests = class
  private
    function ResolveExePath(AUse64Bit: Boolean): String;
    procedure DoTestGlobalVADecodedFromGlobalRecord(AUse64Bit: Boolean);
    procedure DoTestNonFPrefixClassFieldsDiscovered(AUse64Bit: Boolean);
    procedure DoTestSimpleRecordHeaderFieldCount(AUse64Bit: Boolean);
    procedure DoTest25NoConstVsEnumElementDiscriminator(AUse64Bit: Boolean);
    procedure DoTestProcDeclaringUnitResolves(AUse64Bit: Boolean);
    procedure DoTestContainerHeaderLayout(AUse64Bit: Boolean);
    procedure DoTestModuleRecordChain(AUse64Bit: Boolean);
    /// Win32 .text offsets of TargetProcedure, read from DebugTarget.map so
    /// they track fixture drift without hardcoded addresses: AEntryOffset is
    /// the proc entry; the result is its in-proc per-statement line offsets
    /// (line-table entries strictly between the entry and the next proc).
    /// TMapLineNumber.VA is already the .text segment offset (MAPAddrToVA
    /// strips the .text base), matching what the $27/$28 wire forms encode.
    function TargetProcLineOffsets(out AEntryOffset: UInt32): TArray<UInt32>;
    function ProgramTypeEntry(AScanner: TRsmScanner; const AName: String; out ABody: NativeInt;
      out ANumberLen: Integer): Boolean;
    procedure DoTestProcMarkerOwnerRefDecodes(AUse64Bit: Boolean);
  public
    /// Loading a non-existent EXE path leaves the scanner empty and
    /// does not raise. Mirrors the reader's behaviour.
    [Test]
    procedure TestLoadFromMissingFileLeavesEmpty;
    /// LoadFromBuffer on a buffer that does NOT start with the
    /// CSH7 magic returns without populating anything.
    [Test]
    procedure TestLoadFromGarbageBufferLeavesEmpty;

    /// Procs collected from a real Win32 RSM. Sanity checks the
    /// known top-level fixture procedures.
    [Test]
    procedure TestProcsCollected32;
    /// §6.35 register-resident-local discriminator. A LOCAL_TAG ($20)
    /// record's payload begins with a FORM byte: $66 for a frame-relative
    /// (stack) local -- `66 00 00 <type> <2*offset>` -- and $16 for a
    /// register-resident local the optimiser kept wholly in a CPU register
    /// (no stack home). The form is independent of the type byte that
    /// follows it: TFramelessHost.Probe's `LExtra: Integer` (in EDI under
    /// {$O+}) uses $16 while TByteParamHost.Probe's stack `LScratch:
    /// Integer` uses $66 -- same type ($02), different form. The scanner's
    /// HandleLocalRecord only decodes the $66 forms, so an $16 record falls
    /// through and its byte+4 (here $0A) is misread as 2*offset, yielding
    /// the bogus BpOffset=5. Pins the discriminator; the register-number
    /// decode within the $16 payload is the open part of §6.35.
    [Test]
    procedure TestRegisterResidentLocalUsesDistinctForm32;
    /// §6.40 closure: a cross-unit pointer-to-record stack local whose
    /// 2-byte type alias has a Hi byte OUTSIDE the {$2E,$2F,$1E} marker
    /// set must decode its BPRel offset from the single byte at +5, not
    /// mistake the even alias-Hi byte at +4 for a wide-offset low byte.
    /// Ground truth: TFW's CKonsMisDict.DataLoad has `KonsMis: PKonsMis`
    /// with the wire bytes `66 00 00 E5 02 E8 <20=next-local>` -- alias
    /// $02E5 at +3..+4, single-byte offset $E8 at +5 => -12 (= [ebp-0x0C],
    /// verified live against the running TFW under the MCP debugger).
    /// Before the fix Shape B read the EVEN low byte $02 as the low byte
    /// of a wide offset (`$E802` -> (W-1) div 4 = -1535), an out-of-frame
    /// slot, which made `evaluate KonsMis.Name` dereference a nil pointer.
    /// The odd-LSB wide gate now rejects the even low byte so the §6.36
    /// Shape-C 2-byte-alias fallback reads the offset at +5. Synthetic
    /// CSH7 buffer; leakage guards: a genuine wide local (odd low byte)
    /// still decodes to its large offset, and a plain single-byte-offset
    /// local is unaffected.
    [Test]
    procedure TestCrossUnitPtrLocalNonMarkerHiByteOffset;
    /// §4.14 class field-block own-field COUNT. A class's backward
    /// Format-B field block is introduced by `<count:u16> 02 00 00 00 00`
    /// immediately before the first (offset-4) field record; the u16 is
    /// the number of the class's OWN fields (verified across classes with
    /// distinct counts: TInner=2, TClassFieldHost=3, TWithRec=5). This is
    /// the "length" the 64 KB backward `ScanWindow` heuristic stands in
    /// for. NOTE it does NOT close that window: the intro's
    /// `02 00 00 00 00` is byte-identical to the inter-field separator
    /// (a non-terminal field's `02 00 <flag> 00` anchor + `00 00 00` pad
    /// reads, 7 bytes before the next field's DWORD, as
    /// `02 00 02 00 00 00 00`), so the count is only meaningful at field1
    /// and field1 cannot be located by pattern alone. The count can
    /// validate an already-bounded run, not bound the scan. Pins the
    /// decode so it is recorded knowledge.
    [Test]
    procedure TestClassFieldBlockOwnFieldCount32;
    /// Classes / records collected from Win32 RSM. The DebugTarget
    /// fixture defines TBase, TDerived, TLightStatus host record and
    /// several other shapes; we assert the byte-level scan caught
    /// at least one of each kind.
    [Test]
    procedure TestStructsCollected32;
    /// Module-level global registered. GGlobalLight (typed
    /// TLightStatus) must appear in GlobalByName so the dotted-walk
    /// can route through it.
    [Test]
    procedure TestGlobalsRegistered32;
    /// Enum constants registered. The $25 constants of the program
    /// put lsGreen / lsYellow / lsRed under TLightStatus's type id
    /// (published after the scan, PublishProgramEnums).
    [Test]
    procedure TestProgramLocalEnumConstantsRegistered32;
    /// Cross-unit enum aliasing. tpHigher (TThreadPriority,
    /// System.Classes) is emitted with the $25 $8A-prefix form;
    /// the scanner must capture it as a cross-unit enum id and
    /// the $2A registry entry must link the primary alias to it.
    [Test]
    procedure TestCrossUnitEnumIdRegistered32;

    /// Closure pin for the $2A-flush EnumDef over-collection (the
    /// RsmDesk "TColorRef (TAlphaColorRec.Create) = 285 elements"
    /// report; §6.25). Core invariant: a TRsmEnumDef's ordinals are
    /// UNIQUE -- a real Delphi enum cannot have two elements sharing an
    /// ordinal, so the over-collected pending buffer (ord 0 = crDefault
    /// AND mrNone AND sgiNoGesture, ...) is suppressed by the
    /// duplicate-ordinal synthesis guard. Concrete: cr* and vk* const
    /// families never co-occur in one def. Leakage guards: the legit
    /// $03 / same-comp enums survive (TTypeKind keeps 23 elements;
    /// TLightStatus + a same-comp TStatus remain) AND the total count
    /// does not collapse -- the latter guards the OPPOSITE failure of an
    /// earlier over-aggressive attempt that rejected class-method unit
    /// names and nuked legit enums (DPT.rsm 95 -> 22). NB: DebugTarget is
    /// too clean to exhibit that over-removal (it stayed ~127 either
    /// way); the real-binary collapse was caught manually against
    /// DPT.rsm, see §6.25.
    [Test]
    procedure TestEnumDefsNotOverCollected32;

    /// §6.25 pin: $03 ENUM_DEF records carry a VARIABLE-length zero
    /// padding between the `$01 00 00 00 00 <MaxOrd>` prefix and the
    /// element list. DebugTarget's toolchain emits 7 pad bytes (elements
    /// at +13), DPT.exe's emits 11 (elements at +17). HandleEnumDefRecord
    /// must skip the zero run, not assume a fixed +13 -- otherwise
    /// DPT.rsm's $03 records (and the ~730 enums they declare) silently
    /// fail to parse and every enum falls through to the lossy $25/$2A
    /// synthesis. Synthetic CSH7 buffer pins BOTH pad widths.
    [Test]
    procedure TestEnumDefParsesWithVariableHeaderPadding;

    /// Pins the finding for the $2A "KindFlag" byte at body offset +0
    /// (RSM format reference, gap 6.6). It is NOT a type-kind
    /// discriminator: classes, records and enums each appear with
    /// MULTIPLE flag values across the file. What it does carry is a
    /// body-shape selector -- Flag=$00 marks a "narrow" entry whose
    /// payload after the primary id is a single $00 pad byte;
    /// Flag=$20 marks a "wide" entry whose payload at +5..+8 is a
    /// non-zero 4-byte block (the secondary candidate the existing
    /// scanner already reads at +7,+8 for enum-bridging). This test
    /// captures both shapes against the DebugTarget fixture.
    [Test]
    procedure Test2ATypeRegistryFlagIsBodyShapeNotKind32;

    /// Pins the $27 / $20 module-global VA decoding (RSM format
    /// gap §6.8 closed). The 4-byte slot after the type id encodes
    /// (Value shl 4) | $07, same scheme as $28 PROC_TAG. On Win32
    /// the decoded Value is the absolute VA (image base already
    /// included); on Win64 it is the RVA relative to image base
    /// $140000000. Compares against ground truth from the .map
    /// file for both $27 (primitive: GGlobalInt) and $20
    /// (structured: GFieldHost) forms.
    [Test]
    procedure TestGlobalVADecodedFromGlobalRecord32;
    [Test]
    procedure TestGlobalVADecodedFromGlobalRecord64;

    /// The fields of a class are listed whatever they are called (RSM
    /// format §6.3 closed): DebugTarget's TNoFPrefixHost declares
    /// PlainInt + PlainLabel without an F in front, and both must be in
    /// Classes[TNoFPrefixHost].Members of a loaded reader. The fields
    /// come from the type definition of the class (§4.14); the scan
    /// over the class's field table, which first went by the F and then
    /// by the four bytes behind a name, is gone. No class lists a
    /// "Self", and the last field of a class with methods is there.
    [Test]
    procedure TestNonFPrefixClassFieldsDiscovered32;
    [Test]
    procedure TestNonFPrefixClassFieldsDiscovered64;

    /// Pins the simple-shape record header (RSM format §4.13 / §6.4
    /// closure). The bytes between a record-name's size DWORD and the
    /// first $02 field tag follow:
    ///   byte 0       : managed-field count (N)
    ///   ...padding   : platform-specific
    ///   byte 5+N*K   : declared field count
    /// with K=8 on Win32 and K=16 on Win64. For each DebugTarget
    /// simple record (no nested sub-record headers), both quantities
    /// must match expectations. The elaborate TAppCaps-style shape is
    /// out of scope (see §6.4).
    [Test]
    procedure TestSimpleRecordHeaderFieldCount32;
    [Test]
    procedure TestSimpleRecordHeaderFieldCount64;

    /// <summary>
    ///   Pin test for §6.14 closure -- the visibility bytes of the
    ///   entries of a class's field table. Verifies that all seven
    ///   TNoFPrefixHost fields (one per visibility section: private,
    ///   strict private, protected×2, strict protected, public,
    ///   published) are listed by a loaded reader, and pins the
    ///   visibility byte of each entry against the byte stream.
    /// </summary>
    [Test]
    procedure TestVisibilityMarkerTaxonomy32;

    /// <summary>
    ///   Pin test for §6.6.2 closure -- the $2A body-flag
    ///   discriminator for records: a record gets `$20` iff it
    ///   has at least one RTTI-managed field OR it is referenced
    ///   as a non-variant field type of another record/class.
    ///   Variant-case references do NOT promote the flag (the
    ///   canonical case: TEnumHostRec is referenced only via
    ///   TEnumVariantHost.FInner inside a variant case branch,
    ///   and stays `$00`). Pins all 14 DebugTarget records'
    ///   flags against the rule.
    /// </summary>
    [Test]
    procedure TestRecordRttiFlagDiscriminator32;

    /// <summary>
    ///   Pin test for §6.13 closure -- the terminal field of a
    ///   record now reports a non-zero Size, derived from the
    ///   record's total byte size (4-byte DWORD between the
    ///   record name and the field-record stream).
    /// </summary>
    [Test]
    procedure TestTerminalRecordFieldSizeRecovered32;

    /// <summary>
    ///   Pin test for §6.6.1 closure -- the $2A wide-body ($20 flag)
    ///   slot at body+5..+8 is a Win32-style (VA shl 4) | $07
    ///   pointer into the type's RTTI structure. For each
    ///   $20-flagged class probe, decodes the DWORD, applies the
    ///   `(DW >> 4)` formula, and asserts the recovered VA sits in
    ///   the .text section's plausible window (image base + .text
    ///   RVA &lt;= VA &lt; image base + 256 MB) AND that consecutive
    ///   probes are monotonically increasing (the linker emits RTTI
    ///   in declaration order). This catches a regression that
    ///   re-interprets the slot as the old 2-byte SecCandidate at
    ///   +7/+8.
    /// </summary>
    [Test]
    procedure TestTypeRegistryWideBodyHoldsRttiVA32;

    /// <summary>
    ///   Pin test for §6.5 closure -- the 4-byte slot at body+3..+6
    ///   of the $25 cross-unit RTL form is NOT an RVA into the loaded
    ///   binary. The DebugTarget Win32 and Win64 .rsm files contain
    ///   byte-identical token values for the same source-level enum
    ///   constants (verified by dumping all 7 TThreadPriority
    ///   elements on both platforms), and the values follow the
    ///   linear pattern `base + ord * 3` across an enum's elements.
    ///   The slot is an opaque linker / DCU-internal token; the
    ///   decoder correctly skips it. This test pins the linear-
    ///   stride invariant so a future encoder change that breaks it
    ///   surfaces as a regression rather than silently shifting an
    ///   undocumented field.
    /// </summary>
    [Test]
    procedure TestCrossUnitRtlLinkerTokenIsLinearStride32;

    /// Pins the actual sparse-ordinal enum encoding (RSM format §6.1).
    /// The original "different $03 emission shape" hypothesis is
    /// REFUTED: the linker emits NO $03 ENUM_DEF record at all for
    /// sparse enums. The per-element ordinals come through the
    /// existing $25 program-local channel and decode correctly today
    /// (seAlpha=1, seBeta=5, seGamma=11 for TSparseEnum). The
    /// consequence is that <c>EnumDefs</c> does not list TSparseEnum;
    /// callers must use <c>TRsmReader.TryGetEnumElementName</c>, which
    /// reads the elements from the unit's own constants, not from the
    /// EnumDef list.
    [Test]
    procedure TestSparseEnumResolvesViaEnumConstNames32;

    /// <summary>
    ///   §6.26 closure pin (REFUTED premise). The $25 enum-constant
    ///   record carries NO per-record byte distinguishing a genuine
    ///   enum element from a named ordinal const. A same-comp $8A-form
    ///   enum element (saReady, TStatus) and same-comp $8A-form consts
    ///   (mrOk/TModalResult, crDefault/TCursor, vkReturn) have
    ///   byte-identical body STRUCTURE -- $8A $00 $00 &lt;token&gt;
    ///   &lt;secId&gt; $00 $00 &lt;2*ord&gt;, with HiByte(+8)=$00 for the
    ///   element AND the consts alike (all decode through the same
    ///   same-comp path). The only varying slots are the opaque token
    ///   (+3..+6) and the 2-byte secId(+7); the secId is a TYPE identity,
    ///   not a kind flag -- it differs between two const families
    ///   (mrOk $20 vs crDefault $7A) AND collides across distinct types
    ///   (vkReturn shares mrOk's $20). The sole discriminator is
    ///   TYPE-LEVEL: a real enum's type has a $03 ENUM_DEF (TStatus does)
    ///   while a const's subrange type does not (TModalResult / TCursor
    ///   do not) -- exactly the signal FilterPhantomEnumDefs (§6.25 / §7)
    ///   exploits downstream. Platform-independent (Win32 + Win64 bodies
    ///   are byte-identical for these probes).
    /// </summary>
    [Test]
    procedure Test25NoConstVsEnumElementDiscriminator32;
    {$IFDEF CPUX64}
    [Test]
    procedure Test25NoConstVsEnumElementDiscriminator64;
    {$ENDIF}

    /// §6.15 PIN. Register-passed parameters carry their typeId in a
    /// $21 REGVAR record whose payload is `$66 $00 $00 <typeIdLo>
    /// <typeIdHi> <pad> <next-record-tag>` for the 2-byte form, or
    /// `$66 $00 $00 <typeId> <pad> <next-record-tag>` for the 1-byte
    /// primitive form. The pre-§6.15 scanner gated the 2-byte read on
    /// `Hi in {$2E, $2F}` — true for program-local types but missed
    /// cross-unit RTL types whose per-binary alias id has a varying
    /// Hi byte (observed: $06 for TThreadPriority in DebugTarget).
    /// Without the fix the alias was truncated to its low byte ($71),
    /// colliding with whatever foreign type happened to be registered
    /// at id $71 in the target's class table.
    ///
    /// This test pins the structural-lookahead disambiguator against
    /// `TouchRegEnumParam(AStatusLight: TLightStatus; AStatusPriority:
    /// TThreadPriority)` (see DebugTarget.dpr line 516):
    ///   - AStatusLight (prog-local TLightStatus) keeps decoding to
    ///     TLightStatus's primary $2E81 — the $2E/$2F fast path stays
    ///     intact.
    ///   - AStatusPriority (cross-unit RTL TThreadPriority) now
    ///     decodes to the per-binary alias $0671 (full 2-byte read)
    ///     instead of the truncated $71. The alias→primary bridge
    ///     is the residual §6.15 follow-up — pinning the correct
    ///     2-byte read here closes the truncation collision, which
    ///     was the user-visible symptom (live evaluate returning
    ///     "record TSatz33" in TFW).
    [Test]
    procedure TestRegisterParamEnumTypeIdNotTruncated32;

    /// <summary>
    ///   §6.21 pin: the cross-unit symbol-import segment introducer
    ///   <c>$64 NL 'System' $00 $00 $00</c> opens a unit-use block
    ///   whose <c>$66</c> type-references include common
    ///   <c>System</c>-unit primitives that the Delphi linker
    ///   unconditionally imports. We assert that the FIRST <c>System</c>
    ///   segment in DebugTarget.rsm carries a <c>$66 'Boolean'</c>
    ///   reference (one of the first entries in the segment) with the
    ///   pinned canonical RVA <c>$62BC8138</c> -- the exact 4 bytes
    ///   the linker emitted at offset +11 of the <c>$64 'System'</c>
    ///   anchor (file offset 388467).
    /// </summary>
    [Test]
    procedure TestUnitUseSegmentSystemIsDecoded;
    /// <summary>
    ///   §6.21 pin: <c>$67</c> symbol-reference payloads follow the
    ///   +3 stride pattern across siblings of a single enum. We pin
    ///   the <c>System.UITypes</c> <c>vk*</c> sequence: <c>vkLButton
    ///   = $31E77DAF</c>, <c>vkRButton = $31E77DB2</c>, <c>vkCancel
    ///   = $31E77DB5</c>. The conserved high bytes plus the +3 LSB
    ///   stride are the structural finding from §6.20-Round-3.
    /// </summary>
    [Test]
    procedure TestUnitUseSymbolReferencePayloadHasPlusThreeStride;
    /// <summary>
    ///   §6.21 leakage guard: a long byte run of <c>$64</c> bytes
    ///   inside another record's payload must NOT spuriously open
    ///   a segment. We pass a synthetic buffer whose <c>$64</c>
    ///   byte is followed by a plausible name length but the three
    ///   trailing zero anchor bytes are absent; the scanner must
    ///   reject the shape and leave <c>UnitUseSegments</c> empty.
    /// </summary>
    [Test]
    procedure TestUnitUseFalsePositiveRejection;

    /// <summary>
    ///   §6.22 closure pin (Win32). The signature block of a <c>$28</c>
    ///   PROC definition (Format.md §4.1 "Code size and tail") ends with
    ///   the owner class: 0 for a plain routine, the type number of the
    ///   class for a method. Asserts: <c>TargetProcedure</c> has 0;
    ///   <c>TDerived.TouchSelf</c> has the number of <c>TDerived</c>;
    ///   <c>TPropHost.Create</c> and <c>TPropHost.GetCalcInt</c> (a
    ///   constructor and a function, whose blocks differ in length) both
    ///   have the number of <c>TPropHost</c>; another class has another
    ///   number.
    /// </summary>
    [Test]
    procedure TestProcMarkerOwnerRefDecodes32;

    {$IFDEF CPUX64}
    /// <summary>
    ///   §6.22 closure pin (Win64). The same assertions on the Win64
    ///   fixture, where the block's lead byte is <c>$04</c> instead of
    ///   <c>$02</c> and the address slot in front of it is shorter.
    /// </summary>
    [Test]
    procedure TestProcMarkerOwnerRefDecodes64;
    {$ENDIF}

    {$IFDEF CPUX64}
    /// Win64 sanity. Same as TestProcsCollected32 but on the Win64
    /// fixture; structures are encoded differently (Win64 trailer
    /// pattern with 8-byte zero pad) so the scanner must handle
    /// both inside the same code path.
    [Test]
    procedure TestProcsCollected64;
    [Test]
    procedure TestStructsCollected64;
    [Test]
    procedure TestGlobalsRegistered64;
    {$ENDIF}

    /// §4.18 POSITIVE pin (SUPERSEDES the former §6.28 negative result).
    /// The `.rsm` DOES carry a proc -> declaring-unit anchor: the
    /// per-unit `$70` source-file introducer that immediately precedes
    /// each unit's proc block. The prior round wrongly concluded "no
    /// anchor" because HandleSourceFileIntroRecord REJECTED the program's
    /// own source-file record -- the program/package main file is emitted
    /// as a FULL-path `.dpr` record followed by `$00 $65` (used-unit
    /// list) rather than the `.pas`/`$64` shape an imported unit uses --
    /// so the cursor froze on the last imported `.pas`
    /// (DebugTarget.EnumGamma) and mis-attributed every program proc.
    /// Once the `.dpr`/`$65` introducer is accepted the cursor advances
    /// onto DebugTarget and TargetProcedure resolves CORRECTLY to
    /// `DebugTarget` (NOT the confident-wrong `DebugTarget.EnumGamma`).
    /// Asserts both the positive resolution and the negative guard.
    [Test]
    procedure TestProcDeclaringUnitResolves32;
    /// Win64 sibling of TestProcDeclaringUnitResolves32: same $70
    /// `.dpr`/`$65` introducer shape, same TargetProcedure ->
    /// DebugTarget resolution, against the Win64 fixture.
    [Test]
    procedure TestProcDeclaringUnitResolves64;
    /// Per-statement line RVAs are NOT stored in the proc-entry address
    /// wire form. Ground truth from DebugTarget.map: TargetProcedure
    /// (declaring unit DebugTarget) has .text line entries 18 @ $DA004
    /// (proc entry), 19 @ $DA00A, 20 @ $DA032. Encoding each as the
    /// Win32 proc-addr wire form (VA shl 4) or $07 (VA = offset +
    /// $401000) and scanning the whole .rsm buffer: ONLY the proc-entry
    /// RVA $DA004 is present (it is the `$28` record's own address
    /// payload); the per-statement RVAs are absent IN THAT ENCODING.
    /// This pins a NARROW fact -- the line table, if present, is NOT a
    /// run of proc-entry address tokens (it would be delta/RLE-encoded
    /// in a dedicated section) -- and is the §6.29 open item. It does
    /// NOT prove "no source navigation in the .rsm": the proc ->
    /// declaring-unit edge IS recovered (see the sibling positive pin
    /// and §4.18), and per-Embarcadero docs the address->line table is
    /// present in some encoding still to be decoded.
    [Test]
    procedure TestRsmProcEntryRvaNotInLineTableWireForm32;
    /// §6.29 round-2 pin -- BROADENS the sibling above from the single
    /// proc-entry-token encoding to FOUR integer encodings, across SIX
    /// `.dpr` line offsets. Ground truth (DebugTarget.map, segment
    /// .text): line 18 @ $DA004 (TargetProcedure ENTRY), 19 @ $DA00A,
    /// 20 @ $DA032, 21 @ $DA040, 25 @ $DA059, 26 @ $DA067. For each
    /// offset O we form: (a) the proc-addr TOKEN (O+$401000) shl 4 or 7;
    /// (b) the plain absolute VA O+$401000; (c) the raw u32 segment
    /// offset O; (d) the raw 3-byte offset O. Then scan the whole .rsm:
    ///   * the ENTRY ($DA004) appears ONLY in the token form (its `$28`
    ///     record address slot) and NOT in (b);
    ///   * EVERY mid-statement line address is absent in forms (a)-(b);
    ///   * forms (c) and (d) are checked PAIRWISE: no two neighbouring
    ///     line offsets occur as raw values within 64 bytes of each
    ///     other. A single 3-byte needle hits a multi-megabyte file by
    ///     chance (about 37 % at 7.7 MB), and so does a 4-byte one whose
    ///     offset has a zero byte (00 CD 0D 00 for $DCD00), so mere
    ///     presence says nothing; a table of such offsets would put
    ///     neighbours side by side.
    /// This pins the integer-form negative: the per-statement
    /// address->line table is NOT stored in any integer-address form
    /// anywhere in this Studio-37 `-VR` .rsm (only proc-entry addresses
    /// + the §4.18 declaring-unit edge are). This is CONSISTENT with a
    /// delta/opcode bytecode (which stores no absolute addresses) -- it
    /// does NOT prove absence. Round 3 found a name-free opcode-bytecode
    /// blob in the TAIL ($75ED06, in the .dpr region) that is the prime
    /// line-table-vs-RTTI suspect; see §6.29. Fixture-build offsets
    /// (stable with the rebuilt fixture, same class as the §6.6.1 VA
    /// pins); Win32-only like the sibling.
    [Test]
    procedure TestLineStatementAddrAbsentInAllIntegerForms32;
    /// <summary>
    ///   The name of a routine record can contain parentheses: a type
    ///   argument that is local to a routine is named with the routine's
    ///   parameter list. They come in pairs. A name with a closing
    ///   parenthesis that opens nothing is no routine name: the byte
    ///   <c>$28</c> in front of a type-registry entry (<c>$2A</c>) whose
    ///   name is 41 characters long reads as a routine record with the
    ///   name length <c>$2A</c> and the name ")" + the type name -- the
    ///   length byte <c>$29</c> of the entry is the character ")". Read
    ///   as a routine it took the entry with it; in TFW Win32 the class
    ///   CExtAccessRightDefinitionIterationVisitor had no type entry
    ///   for that reason.
    /// </summary>
    [Test]
    procedure TestRoutineNameParenthesesComeInPairs;
    /// §6.29 reconnaissance pin -- the CSH7 container header layout.
    /// The first 32 bytes are a
    /// fixed-field header preceding the directory / path table at the
    /// recorded directory offset ($420). Byte-exact, both platforms:
    ///   +0  (4) magic 'CSH7'
    ///   +4  (4) directory offset = $420 (the typed source-search-path
    ///           table at +6 within it; see §4.18 / §6.29)
    ///   +8  (4) unit count       = number of $70 source-file
    ///           introducers, System included (was read as "header size
    ///           $20" while the fixture had 32 units)
    ///   +C  (4) version          = 1
    ///   +10 (4) link timestamp   = $5CC3424A (source-build stamp, same
    ///           on both platforms because the fixture sources match)
    ///   +14 (4) machine / flags  -- byte +15 is the only field that
    ///           differs by platform ($03 Win32 vs $23 Win64); meaning
    ///           UNCERTAIN, pinned as observed so a build change surfaces
    ///   +18 (8) image base       = $00400000 (Win32) / $140000000
    ///           (Win64) -- an 8-byte LE field, matching the base the
    ///           scanner already trusts for VA recovery (§4.5).
    /// This decodes the container framing §6.29's line-table hunt builds
    /// on; it does NOT decode the line table itself (still open).
    [Test]
    procedure TestContainerHeaderLayout32;
    /// Win64 sibling of TestContainerHeaderLayout32.
    [Test]
    procedure TestContainerHeaderLayout64;
    [Test]
    procedure TestModuleRecordChain32;
    [Test]
    procedure TestModuleRecordChain64;
  end;

function AuditModuleChain(AScanner: TRsmScanner): TModuleChainAudit;

implementation

uses
  System.Classes,
  System.IOUtils,
  System.StrUtils,
  System.SysUtils,

  mormot.core.collections,

  DPT.MapFileParser,
  DPT.Rsm.BufferIO,
  DPT.Rsm.Model,
  DPT.Rsm.Reader,
  DPT.Rsm.UnitTypes;

function TRsmScannerTests.ResolveExePath(AUse64Bit: Boolean): String;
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

procedure TRsmScannerTests.TestEnumDefParsesWithVariableHeaderPadding;
var
  S   : TRsmScanner;
  Buf : TBytes;
  Len : Integer;

  procedure AddByte(B: Byte);
  begin
    if Len >= Length(Buf) then SetLength(Buf, (Len + 16) * 2);
    Buf[Len] := B;
    Inc(Len);
  end;

  procedure AddStr(const AStr: String);  // length-prefixed identifier
  var
    K: Integer;
  begin
    AddByte(Length(AStr));
    for K := 1 to Length(AStr) do AddByte(Byte(Ord(AStr[K])));
  end;

  // $03 NL Name $01 00 00 00 00 <MaxOrd> (APad zeros) (elem)* <unit>
  procedure AddEnum(const ATypeName: String; AMaxOrd: Byte;
    const AElems: array of String; APad: Integer; const AUnit: String);
  var
    K: Integer;
  begin
    AddByte($03);
    AddStr(ATypeName);
    AddByte($01); AddByte($00); AddByte($00); AddByte($00); AddByte($00);
    AddByte(AMaxOrd);
    for K := 1 to APad do AddByte($00);
    for K := 0 to High(AElems) do AddStr(AElems[K]);
    AddStr(AUnit);
  end;

  function FindEnum(const AName: String; out ADef: TRsmEnumDef): Boolean;
  var
    K: Integer;
  begin
    Result := False;
    for K := 0 to S.EnumDefs.Count - 1 do
      if SameText(S.EnumDefs[K].TypeName, AName) then
      begin
        ADef := S.EnumDefs[K];
        Exit(True);
      end;
  end;

var
  Def: TRsmEnumDef;
begin
  Len := 0;
  SetLength(Buf, 64);
  AddByte($43); AddByte($53); AddByte($48); AddByte($37);  // CSH7 magic
  // 7-pad (DebugTarget-style header: elements at +13).
  AddEnum('TBarSeven', 1, ['barX', 'barY'], 7, 'UnitSeven');
  AddByte($00); AddByte($00);
  // 11-pad (DPT.exe-style header: elements at +17) -- the case that
  // regressed before the fix.
  AddEnum('TFooEleven', 2, ['fooA', 'fooB', 'fooC'], 11, 'UnitEleven');
  AddByte($00); AddByte($00);
  SetLength(Buf, Len);

  S := TRsmScanner.Create;
  try
    S.LoadFromBytes(Buf);

    Assert.IsTrue(FindEnum('TBarSeven', Def), 'TBarSeven ($03 7-pad) not parsed');
    Assert.AreEqual<Integer>(2, Def.Elements.Count, 'TBarSeven element count');
    Assert.AreEqual('barX', Def.Elements[0].Name);
    Assert.AreEqual('barY', Def.Elements[1].Name);
    Assert.AreEqual('UnitSeven', Def.UnitName, 'TBarSeven unit');
    Assert.IsFalse(Def.Synthesized, 'TBarSeven must be $03-sourced, not synthesised');

    Assert.IsTrue(FindEnum('TFooEleven', Def), 'TFooEleven ($03 11-pad) not parsed -- ' +
      'HandleEnumDefRecord did not skip the extra header padding');
    Assert.AreEqual<Integer>(3, Def.Elements.Count, 'TFooEleven element count');
    Assert.AreEqual('fooA', Def.Elements[0].Name);
    Assert.AreEqual('fooC', Def.Elements[2].Name);
    Assert.AreEqual('UnitEleven', Def.UnitName, 'TFooEleven unit');
    Assert.IsFalse(Def.Synthesized, 'TFooEleven must be $03-sourced, not synthesised');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestCrossUnitPtrLocalNonMarkerHiByteOffset;
// §6.40: see the interface docstring. Builds a minimal CSH7 stream with
// one proc ($28, opens proc scope) carrying three stack locals, then
// asserts the decoded BPRel offsets. Each local's body opens with the
// classic stack-local anchor $66 $00 $00 and is terminated by the NEXT
// record's tag (the following local's $20, or the closing $63).
var
  S   : TRsmScanner;
  Buf : TBytes;
  Len : Integer;

  procedure AddByte(B: Byte);
  begin
    if Len >= Length(Buf) then SetLength(Buf, (Len + 16) * 2);
    Buf[Len] := B;
    Inc(Len);
  end;

  procedure AddBytes(const ABytes: array of Byte);
  var
    K: Integer;
  begin
    for K := 0 to High(ABytes) do AddByte(ABytes[K]);
  end;

  procedure AddName(const AStr: String);  // raw chars, no length prefix
  var
    K: Integer;
  begin
    for K := 1 to Length(AStr) do AddByte(Byte(Ord(AStr[K])));
  end;

  // $20 NL Name <body>. NL is the name length; body holds the
  // typeinfo + BPRel-offset payload.
  procedure AddLocal(const AName: String; const ABody: array of Byte);
  begin
    AddByte($20);
    AddByte(Length(AName));
    AddName(AName);
    AddBytes(ABody);
  end;

  function FindLocal(const AProc: TRsmProc; const AName: String;
    out ALoc: TRsmLocal): Boolean;
  var
    K: Integer;
  begin
    Result := False;
    for K := 0 to AProc.Locals.Count - 1 do
      if SameText(AProc.Locals[K].Name, AName) then
      begin
        ALoc := AProc.Locals[K];
        Exit(True);
      end;
  end;

var
  Proc  : TRsmProc;
  Loc   : TRsmLocal;
  PIdx  : Integer;
  K     : Integer;
begin
  Len := 0;
  SetLength(Buf, 64);
  AddBytes([$43, $53, $48, $37]);                 // CSH7 magic
  // $28 proc record -> opens proc scope (FScanInProc := True). The
  // dispatcher re-walks each local's body bytes as filler after the
  // name advance; none of $66/$00/$E5/$02/$E8/$A1/$F7/$F8 is a tag.
  AddByte($28); AddByte(8); AddName('DataLoad');
  // A real proc record continues with its payload; the scanner validates
  // the payload header before it accepts a "$28 <len> <name>" run as a
  // proc (Format.md §4.1). Definition header $20 $00 $00, address slot
  // 07 10 40 04 (Win32 VA $404100), code size $40, tail 02 10 04 00.
  AddBytes([$20, $00, $00, $07, $10, $40, $04, $40, $02, $10, $04, $00]);
  // KonsMis: PKonsMis -- the §6.40 shape. 2-byte alias $02E5 at +3..+4
  // (Hi byte $02 is NOT a $2E/$2F/$1E marker), single-byte offset $E8 at
  // +5 => ShortInt(-24) div 2 = -12. Terminator is WideLoc's $20 tag.
  AddLocal('KonsMis',   [$66, $00, $00, $E5, $02, $E8]);
  // Leakage guard 1: a genuine 1-byte-type WIDE offset (ODD low byte
  // $A1) must still decode via Shape B's wide path: $F7A1 -> (W-1) div 4
  // = -536. Terminator is UserGroup's $20 tag.
  AddLocal('WideLoc',   [$66, $00, $00, $02, $A1, $F7]);
  // Leakage guard 2: a plain single-byte-offset local ($F8 ->
  // ShortInt(-8) div 2 = -4); the SCOPE_END that follows is its
  // terminator at +5 (Shape B single-byte path).
  AddLocal('UserGroup', [$66, $00, $00, $02, $F8]);
  AddByte($63);                                   // SCOPE_END closes proc
  AddBytes([$00, $00, $00, $00, $00, $00, $00, $00]); // tail headroom
  SetLength(Buf, Len);

  S := TRsmScanner.Create;
  try
    S.LoadFromBytes(Buf);

    PIdx := -1;
    for K := 0 to S.Procs.Count - 1 do
      if SameText(S.Procs[K].Name, 'DataLoad') then
      begin
        PIdx := K;
        Break;
      end;
    Assert.IsTrue(PIdx >= 0, 'DataLoad proc not scanned');
    Proc := S.Procs[PIdx];

    Assert.IsTrue(FindLocal(Proc, 'KonsMis', Loc), 'KonsMis local not scanned');
    Assert.AreEqual<Int32>(-12, Loc.BpOffset,
      'KonsMis BPRel offset: alias $02E5 (hi-byte $02) + single offset $E8 at ' +
      '+5 => -12; pre-fix the even low byte $02 was misread as a wide offset = -1535');
    Assert.AreEqual<UInt32>($02E5, Loc.TypeIdx,
      'KonsMis 2-byte cross-unit alias id (lo $E5 | hi $02 shl 8)');

    Assert.IsTrue(FindLocal(Proc, 'WideLoc', Loc), 'WideLoc local not scanned');
    Assert.AreEqual<Int32>(-536, Loc.BpOffset,
      'genuine wide offset (odd low byte $A1) must still decode -- leakage guard');

    Assert.IsTrue(FindLocal(Proc, 'UserGroup', Loc), 'UserGroup local not scanned');
    Assert.AreEqual<Int32>(-4, Loc.BpOffset,
      'plain single-byte offset ($F8) unaffected -- leakage guard');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.DoTest25NoConstVsEnumElementDiscriminator(
  AUse64Bit: Boolean);
// §6.26: the $25 record carries no const-vs-enum-element kind byte.
// The discriminator is purely type-level ($03 ENUM_DEF presence).
type
  TBody = array[0..11] of Byte;
var
  S   : TRsmScanner;
  Plat: String;

  // Locate the canonical $25 record for AName whose body opens with the
  // same-comp cross-unit $8A anchor, and capture its 12 body bytes.
  function FindBody25(const AName: String; out AB: TBody): Boolean;
  var
    P, EndP: NativeInt;
    K      : Integer;
    Nm     : String;
  begin
    Result := False;
    EndP := S.Sz - 14;
    P := 4;
    while P < EndP do
    begin
      if (S.ByteAt(P) = TRsmTag.ENUM_CONST_TAG) and
         (S.ByteAt(P + 1) = Length(AName)) and
         (S.ByteAt(P + 2 + Length(AName)) = $8A) and
         S.ReadIdentifier(P + 1, Nm) and SameText(Nm, AName) then
      begin
        for K := 0 to 11 do AB[K] := S.ByteAt(P + 2 + Length(AName) + K);
        Exit(True);
      end;
      Inc(P);
    end;
  end;

  // True iff a $03 ENUM_DEF record for the named type exists in the
  // stream (anchor: $01 $00 after the name -- see §4.7).
  function HasEnumDef03(const AName: String): Boolean;
  var
    P, EndP: NativeInt;
    Nm     : String;
  begin
    Result := False;
    EndP := S.Sz - 14;
    P := 4;
    while P < EndP do
    begin
      if (S.ByteAt(P) = TRsmTag.ENUM_DEF_TAG) and
         (S.ByteAt(P + 1) = Length(AName)) and
         (S.ByteAt(P + 2 + Length(AName))     = $01) and
         (S.ByteAt(P + 2 + Length(AName) + 1) = $00) and
         S.ReadIdentifier(P + 1, Nm) and SameText(Nm, AName) then
        Exit(True);
      Inc(P);
    end;
  end;

  procedure AssertSameCompForm(const AB: TBody; const ATag: String);
  begin
    Assert.AreEqual<Byte>($8A, AB[0], ATag + ' body+0 anchor (' + Plat + ')');
    Assert.AreEqual<Byte>($00, AB[1], ATag + ' body+1 (' + Plat + ')');
    Assert.AreEqual<Byte>($00, AB[2], ATag + ' body+2 (' + Plat + ')');
    Assert.AreEqual<Byte>($00, AB[8], ATag + ' body+8 HiByte=same-comp (' + Plat + ')');
    Assert.AreEqual<Byte>($00, AB[9], ATag + ' body+9 pad (' + Plat + ')');
  end;

var
  Elem, ConstMr, ConstCr, ConstVk: TBody;
begin
  if AUse64Bit then Plat := 'Win64' else Plat := 'Win32';
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(AUse64Bit));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty -- need DebugTarget.rsm (' + Plat + ')');

    // One genuine enum element + three named consts from used RTL/VCL
    // units, all in the same-comp $8A $25 form.
    Assert.IsTrue(FindBody25('saReady',   Elem),    'saReady $25 ($8A form) not found (' + Plat + ')');
    Assert.IsTrue(FindBody25('mrOk',      ConstMr), 'mrOk $25 ($8A form) not found (' + Plat + ')');
    Assert.IsTrue(FindBody25('crDefault', ConstCr), 'crDefault $25 ($8A form) not found (' + Plat + ')');
    Assert.IsTrue(FindBody25('vkReturn',  ConstVk), 'vkReturn $25 ($8A form) not found (' + Plat + ')');

    // (1) The element AND the consts all decode through the SAME
    //     same-comp body path: same anchor, HiByte(+8)=$00, pad(+9)=$00.
    //     No fixed structural offset carries a const-vs-element value.
    AssertSameCompForm(Elem,    'saReady(elem)');
    AssertSameCompForm(ConstMr, 'mrOk(const)');
    AssertSameCompForm(ConstCr, 'crDefault(const)');
    AssertSameCompForm(ConstVk, 'vkReturn(const)');

    // (2) The enum element and a const are byte-identical at every fixed
    //     structural offset (+0,+1,+2,+8,+9). Only the opaque token
    //     (+3..+6) and the secId (+7) vary.
    Assert.AreEqual<Byte>(Elem[0], ConstMr[0], 'elem vs const +0');
    Assert.AreEqual<Byte>(Elem[8], ConstMr[8], 'elem vs const +8');
    Assert.AreEqual<Byte>(Elem[9], ConstMr[9], 'elem vs const +9');

    // (3) The secId (+7) is a TYPE identity, not a kind flag:
    //     - differs between the enum element and a const,
    //     - differs between TWO const families (mrOk vs crDefault) -> no
    //       single value marks "const",
    //     - COLLIDES across distinct types (vkReturn shares mrOk's secId)
    //       -> no single value marks a type either.
    Assert.AreNotEqual<Byte>(Elem[7], ConstMr[7],
      'secId: enum element vs const must differ (' + Plat + ')');
    Assert.AreNotEqual<Byte>(ConstMr[7], ConstCr[7],
      'secId: mrOk vs crDefault (both consts) must differ -- not a const flag (' + Plat + ')');
    Assert.AreEqual<Byte>(ConstMr[7], ConstVk[7],
      'secId: mrOk == vkReturn (cross-type collision -- not a type kind) (' + Plat + ')');

    // (4) The ACTUAL discriminator is type-level: the enum element's type
    //     has a $03 ENUM_DEF; the consts' subrange types do not. This is
    //     the signal FilterPhantomEnumDefs (§6.25) exploits downstream.
    Assert.IsTrue(HasEnumDef03('TStatus'),
      'TStatus (saReady''s enum) must have a $03 ENUM_DEF (' + Plat + ')');
    Assert.IsFalse(HasEnumDef03('TModalResult'),
      'TModalResult (mr* consts) must have NO $03 ENUM_DEF (' + Plat + ')');
    Assert.IsFalse(HasEnumDef03('TCursor'),
      'TCursor (cr* consts) must have NO $03 ENUM_DEF (' + Plat + ')');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.Test25NoConstVsEnumElementDiscriminator32;
begin
  DoTest25NoConstVsEnumElementDiscriminator(False);
end;

{$IFDEF CPUX64}
procedure TRsmScannerTests.Test25NoConstVsEnumElementDiscriminator64;
begin
  DoTest25NoConstVsEnumElementDiscriminator(True);
end;
{$ENDIF}

procedure TRsmScannerTests.TestEnumDefsNotOverCollected32;

  // True when AName is a Delphi type identifier: T (class) / E (exception)
  // / I (interface) immediately followed by an uppercase letter. A
  // synthesised EnumDef's UnitName must be a unit, never such a type
  // ident (which would mean the forward-scan grabbed a "TClass.Method").
  function FirstSegLooksLikeType(const AUnit: String): Boolean;
  var
    Seg: String;
    D  : Integer;
  begin
    Seg := AUnit;
    D := Pos('.', Seg);
    if D > 0 then Seg := Copy(Seg, 1, D - 1);
    Result := (Length(Seg) >= 2) and CharInSet(Seg[1], ['T', 'E', 'I']) and
              CharInSet(Seg[2], ['A'..'Z']);
  end;

var
  S          : TRsmScanner;
  I, J, K    : Integer;
  Def        : TRsmEnumDef;
  HasTTypeKind, HasLight, HasStatus: Boolean;
  StatusUnit : String;
  HasCr, HasVk: Boolean;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.EnumDefs.Count > 0, 'no EnumDefs from DebugTarget');

    HasTTypeKind := False; HasLight := False; HasStatus := False;
    StatusUnit := '';
    for I := 0 to S.EnumDefs.Count - 1 do
    begin
      Def := S.EnumDefs[I];
      if Def.Elements = nil then Continue;

      // Unit-name invariant (§6.25): a synthesised EnumDef's UnitName is
      // a UNIT, never a "TClass.Method". Since the §6.25 R2 closure the
      // unit comes from the §4.18 `$70` source-file introducer the scan is
      // inside (FCurrentSourceFileIdx) -- a real unit name, never a method
      // -- replacing the former 1 MB forward name-search that could grab a
      // class method ("TDcuDiff.ListEntries") and leaned on a T/E/I naming
      // convention to reject them.
      Assert.IsFalse(FirstSegLooksLikeType(Def.UnitName),
        Format('EnumDef "%s" UnitName "%s" is a TClass.Method, not a unit',
          [Def.TypeName, Def.UnitName]));

      // Core invariant: ordinals must be UNIQUE within a single enum.
      // A real Delphi enum cannot have two elements sharing an ordinal;
      // the over-collected pending buffer did (ord 0 = crDefault AND
      // mrNone AND sgiNoGesture). The duplicate-ordinal synthesis guard
      // suppresses those bogus defs.
      for J := 0 to Def.Elements.Count - 1 do
        for K := J + 1 to Def.Elements.Count - 1 do
          Assert.AreNotEqual<Integer>(Def.Elements[J].Ordinal,
            Def.Elements[K].Ordinal,
            Format('EnumDef "%s" (%s) has duplicate ordinal %d ' +
              '(elements "%s" and "%s") -- over-collected pending buffer',
              [Def.TypeName, Def.UnitName, Def.Elements[J].Ordinal,
               Def.Elements[J].Name, Def.Elements[K].Name]));

      // Concrete signature of the TColorRef over-collection: cr* and vk*
      // const families merged into one def.
      HasCr := False; HasVk := False;
      for J := 0 to Def.Elements.Count - 1 do
      begin
        if SameText(Def.Elements[J].Name, 'crDefault') then HasCr := True;
        if SameText(Def.Elements[J].Name, 'vkLButton') then HasVk := True;
      end;
      Assert.IsFalse(HasCr and HasVk,
        Format('EnumDef "%s" merges cr* and vk* const families', [Def.TypeName]));

      // Leakage guard: the legit $03-sourced / same-comp enums survive.
      if SameText(Def.TypeName, 'TTypeKind') and (Def.Elements.Count = 23) then
        HasTTypeKind := True;
      if SameText(Def.TypeName, 'TLightStatus') then HasLight := True;
      if SameText(Def.TypeName, 'TStatus') then
      begin
        HasStatus := True;
        StatusUnit := Def.UnitName;
      end;
    end;

    Assert.IsTrue(HasTTypeKind, 'legit TTypeKind (23 elements) lost');
    Assert.IsTrue(HasLight, 'legit TLightStatus lost');
    Assert.IsTrue(HasStatus, 'legit same-comp TStatus lost');
    // Concrete unit-name resolution on a controlled same-comp enum:
    // DebugTarget's sibling-unit TStatus must resolve to its DebugTarget
    // unit, not a method of some class.
    Assert.IsTrue(StatusUnit.StartsWith('DebugTarget'),
      Format('TStatus UnitName "%s" did not resolve to a DebugTarget unit',
        [StatusUnit]));
    // Over-removal regression guard. The fix must drop only the handful
    // of duplicate-ordinal over-collections, NOT a large slice of the
    // EnumDef list. (The first fix attempt also rejected any synthesised
    // def whose forward-scanned unit name looked like a TClass.Method --
    // which on a real binary nukes legit same-comp enums whose unit-init
    // proc the forward-scan missed; DebugTarget alone didn't reveal it,
    // DPT.rsm collapsed 95 -> 22. Guard against that direction here.)
    Assert.IsTrue(S.EnumDefs.Count >= 120,
      Format('EnumDef count %d too low -- the over-collection fix is ' +
        'removing legit enums, not just duplicate-ordinal garbage',
        [S.EnumDefs.Count]));
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestLoadFromMissingFileLeavesEmpty;
var
  S: TRsmScanner;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile('Z:\definitely-does-not-exist\nope.exe');
    Assert.AreEqual<Integer>(0, S.Procs.Count, 'Procs empty');
    Assert.AreEqual<Integer>(0, S.Classes.Count, 'Classes empty');
    Assert.IsNull(S.Buf, 'Buf nil after failed map');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestLoadFromGarbageBufferLeavesEmpty;
var
  S    : TRsmScanner;
  Junk : array[0..15] of Byte;
begin
  // Non-CSH7 header: scanner returns without populating.
  FillChar(Junk, SizeOf(Junk), $FF);
  S := TRsmScanner.Create;
  try
    S.LoadFromBuffer(@Junk[0], SizeOf(Junk));
    Assert.AreEqual<Integer>(0, S.Procs.Count);
    Assert.AreEqual<Integer>(0, S.Classes.Count);
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestProcsCollected32;
var
  S: TRsmScanner;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.Procs.Count > 0, 'expected procs from DebugTarget');
    Assert.IsTrue(S.ProcByName.ContainsKey('locallaprocedure') or
                  S.ProcByName.ContainsKey('localsprocedure'),
      'expected a known fixture proc in ProcByName index');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestRegisterResidentLocalUsesDistinctForm32;
var
  S: TRsmScanner;

  // Find the LOCAL_TAG ($20) record for AName and return its payload FORM
  // byte (the first byte after the length-prefixed name). Name-anchored,
  // so it survives fixture rebuilds (no hard-coded file offset).
  function LocalFormByte(const AName: String; out AForm: Byte): Boolean;
  var
    P, EndP: NativeInt;
    Nm     : String;
  begin
    Result := False;
    EndP := S.Sz - (2 + Length(AName) + 1);
    P := 4;
    while P < EndP do
    begin
      if (S.ByteAt(P) = TRsmTag.LOCAL_TAG) and
         (S.ByteAt(P + 1) = Length(AName)) and
         S.ReadIdentifier(P + 1, Nm) and SameText(Nm, AName) then
      begin
        AForm := S.ByteAt(P + 2 + Length(AName));
        Exit(True);
      end;
      Inc(P);
    end;
  end;

var
  FormReg, FormStackInt, FormStackI64: Byte;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(LocalFormByte('LExtra', FormReg),
      'LExtra LOCAL_TAG record not found');
    Assert.IsTrue(LocalFormByte('LScratch', FormStackInt),
      'LScratch LOCAL_TAG record not found');
    Assert.IsTrue(LocalFormByte('LB6', FormStackI64),
      'LB6 LOCAL_TAG record not found');

    // Register-resident local (LExtra, Integer in EDI under {$O+}) uses the
    // $16 form; the stack Integer LScratch and stack Int64 LB6 use $66. So
    // the form marks frame-vs-register residency, NOT the type (LExtra and
    // LScratch share type $02). This is the §6.35 discriminator.
    Assert.AreEqual($16, Integer(FormReg),
      'register-resident LExtra must use the $16 LOCAL form');
    Assert.AreEqual($66, Integer(FormStackInt),
      'stack-resident Integer LScratch must use the $66 LOCAL form');
    Assert.AreEqual($66, Integer(FormStackI64),
      'stack-resident Int64 LB6 must use the $66 LOCAL form');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestClassFieldBlockOwnFieldCount32;
var
  S: TRsmScanner;

  // Locate a class's FIRST own-field record (offset-4 field named AName,
  // followed by the `02 00` field anchor and preceded by the
  // `<count:u16> 02 00 00 00 00` block intro) and return the decoded u16
  // own-field count. Name- + shape-anchored, so it survives rebuilds and
  // ignores the same field name's other (record-field-form) occurrences.
  function FirstFieldOwnCount(const AName: String; out ACount: Integer): Boolean;
  var
    P, EndP: NativeInt;
    Nm     : String;
  begin
    Result := False;
    EndP := S.Sz - (5 + Length(AName) + 2);
    P := 8;
    while P < EndP do
    begin
      // <DWORD off = 4> <namelen> <AName> $02 $00 ...
      if (S.ByteAt(P) = $04) and (S.ByteAt(P + 1) = $00) and
         (S.ByteAt(P + 2) = $00) and (S.ByteAt(P + 3) = $00) and
         (S.ByteAt(P + 4) = Length(AName)) and
         S.ReadIdentifier(P + 4, Nm) and SameText(Nm, AName) and
         (S.ByteAt(P + 5 + Length(AName)) = $02) and
         (S.ByteAt(P + 5 + Length(AName) + 1) = $00) and
         // block intro `02 00 00 00 00` in the 5 bytes before the DWORD
         (S.ByteAt(P - 5) = $02) and (S.ByteAt(P - 4) = $00) and
         (S.ByteAt(P - 3) = $00) and (S.ByteAt(P - 2) = $00) and
         (S.ByteAt(P - 1) = $00) then
      begin
        // own-field count: the u16 immediately before the block intro.
        ACount := Integer(S.ByteAt(P - 7)) or (Integer(S.ByteAt(P - 6)) shl 8);
        Exit(True);
      end;
      Inc(P);
    end;
  end;

var
  CntInner, CntHost, CntWithRec: Integer;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    // §4.14: a class's backward field block is introduced by a u16 count of
    // the class's OWN fields. Verified against distinct counts so the value
    // can't be a coincidence: TInner has 2 own fields (FInnerInt @ offset 4,
    // FInnerStr), TClassFieldHost 3 (FHostNested/FHostInt/FHostRtlList),
    // TWithRec 5 (FOrigin/FBounds/FPair/FNestedObj/FName).
    Assert.IsTrue(FirstFieldOwnCount('FInnerInt', CntInner),
      'TInner first-field block intro not found');
    Assert.IsTrue(FirstFieldOwnCount('FHostNested', CntHost),
      'TClassFieldHost first-field block intro not found');
    Assert.IsTrue(FirstFieldOwnCount('FOrigin', CntWithRec),
      'TWithRec first-field block intro not found');

    Assert.AreEqual(2, CntInner,  'TInner own-field count header must be 2');
    Assert.AreEqual(3, CntHost,   'TClassFieldHost own-field count header must be 3');
    Assert.AreEqual(5, CntWithRec, 'TWithRec own-field count header must be 5');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestStructsCollected32;
var
  S   : TRsmScanner;
  HasClass, HasRecord: Boolean;
  I   : Integer;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    HasClass  := False;
    HasRecord := False;
    for I := 0 to S.Classes.Count - 1 do
    begin
      if S.Classes[I].Kind = skClass  then HasClass  := True;
      if S.Classes[I].Kind = skRecord then HasRecord := True;
      if HasClass and HasRecord then Break;
    end;
    Assert.IsTrue(HasClass, 'expected at least one class in DebugTarget');
    Assert.IsTrue(HasRecord, 'expected at least one record in DebugTarget');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestGlobalsRegistered32;
var
  S      : TRsmScanner;
  TypeId : UInt32;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    // GGlobalLight: TLightStatus -- typed enum global emitted via
    // the $20 form. Must appear in GlobalByName with a non-zero
    // type id.
    Assert.IsTrue(S.GlobalByName.TryGetValue('ggloballight', TypeId),
      'GGlobalLight missing from GlobalByName');
    Assert.IsTrue(TypeId <> 0, 'GGlobalLight type id is zero');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestProgramLocalEnumConstantsRegistered32;
var
  S         : TRsmScanner;
  Pair      : TPair<String, String>;
  FoundGreen: Boolean;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    // We don't know TLightStatus's secondary id up front; iterate
    // and confirm at least one $25-registered constant decoded as
    // "lsGreen" (TLightStatus's element-0 element).
    FoundGreen := False;
    for Pair in S.EnumConstNames do
      if SameText(Pair.Value, 'lsGreen') then
      begin
        FoundGreen := True;
        Break;
      end;
    Assert.IsTrue(FoundGreen, 'lsGreen not registered as an enum constant');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestCrossUnitEnumIdRegistered32;
var
  S         : TRsmScanner;
  Pair      : TPair<String, String>;
  FoundCross: Boolean;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    // tpHigher (TThreadPriority, System.Classes) is emitted via
    // the $25 $8A-prefix form; the scanner must capture it and
    // record the cross-unit secondary id.
    FoundCross := False;
    for Pair in S.EnumConstNames do
      if SameText(Pair.Value, 'tpHigher') then
      begin
        FoundCross := True;
        Break;
      end;
    Assert.IsTrue(FoundCross, 'tpHigher not registered as an enum constant');
    Assert.IsTrue(S.CrossUnitEnumIds.Count > 0,
      'CrossUnitEnumIds empty -- $25 $8A-prefix form not detected');
  finally
    S.Free;
  end;
end;

/// <summary>
///   The type-registry entry ($2A) the program file has for the type
///   <paramref name="AName"/>, taken from the scanner's per-unit type
///   table. <paramref name="ABody"/> is the offset of the entry's form
///   byte, <paramref name="ANumberLen"/> the length of the type number
///   behind the two zero bytes that follow it. The pins that call this
///   used to walk the file for a $2A record of that name whose "primary
///   id" had the second byte $2E -- which holds for the types of a program
///   that imports about 2,950 types, and went red when the fixture's
///   import count moved.
/// </summary>
function TRsmScannerTests.ProgramTypeEntry(AScanner: TRsmScanner; const AName: String; out ABody: NativeInt;
  out ANumberLen: Integer): Boolean;
var
  Entry : TRsmUnitTypeEntry;
  Number: UInt64;
begin
  ABody := 0;
  ANumberLen := 0;
  Result := AScanner.UnitTypes.FindTypeByName(AScanner.FindSourceFileByUnitName('DebugTarget'), AName, Entry);
  if not Result then Exit;
  ABody := NativeInt(Entry.RecordPos) + 2 + AScanner.ByteAt(NativeInt(Entry.RecordPos) + 1);
  // A type of the program has no link token: the number follows directly.
  Result := not Entry.HasToken and RsmReadVarUInt(AScanner.Buf, AScanner.Sz, ABody + 3, Number, ANumberLen);
end;

procedure TRsmScannerTests.Test2ATypeRegistryFlagIsBodyShapeNotKind32;
// Pins the body-shape vs. kind finding for the $2A entry byte at +0.
// We locate the registry entries of three types DebugTarget.dpr
// declares:
//
//   TInner        - class  - expected Flag=$20 (wide body)
//   TLightStatus  - enum   - expected Flag=$00 (narrow body)
//   TEnumHostRec  - record - expected Flag=$00 (narrow body)
//
// The (class -> $20) and (enum -> $00) pair alone refutes any kind
// hypothesis: an enum and a record share the same Flag, and a class
// uses a different Flag than the same-kind-as-record TEnumHostRec.
// We also assert the shape correlate: behind the type number a Flag=$00
// entry has $00 (a single pad byte before the next record), a Flag=$20
// entry a non-zero byte (the typeinfo-ref slot starts there). With the
// 2-byte type number of a program type that is body[5].
type
  TFound = record
    Flag : Byte;
    B5   : Byte;
  end;
var
  S       : TRsmScanner;
  Hits    : IKeyValue<String, TFound>;

  function TryFindRegistryEntry(const AName: String;
    out AFound: TFound): Boolean;
  var
    Body  : NativeInt;
    NumLen: Integer;
  begin
    Result := ProgramTypeEntry(S, AName, Body, NumLen);
    if not Result then Exit;
    AFound.Flag := S.ByteAt(Body);
    AFound.B5   := S.ByteAt(Body + 3 + NumLen);
  end;

  procedure Expect(const AName: String);
  var
    F: TFound;
  begin
    Assert.IsTrue(TryFindRegistryEntry(AName, F),
      AName + ' has no $2A registry entry in the program');
    Hits[AName] := F;
  end;

var
  ClassEntry, EnumEntry, RecordEntry: TFound;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty -- need DebugTarget.rsm');

    Hits := Collections.NewPlainKeyValue<String, TFound>;
    Expect('TInner');
    Expect('TLightStatus');
    Expect('TEnumHostRec');

    ClassEntry  := Hits['TInner'];
    EnumEntry   := Hits['TLightStatus'];
    RecordEntry := Hits['TEnumHostRec'];

    // The decoded finding: enum and class disagree on Flag, but
    // enum and record AGREE. So Flag does NOT mark the type kind.
    Assert.AreNotEqual<Byte>(ClassEntry.Flag, EnumEntry.Flag,
      'class TInner and enum TLightStatus share the same Flag -- ' +
      'no longer disprovable as a kind discriminator');
    Assert.AreEqual<Byte>(EnumEntry.Flag, RecordEntry.Flag,
      'enum TLightStatus and record TEnumHostRec disagree on Flag -- ' +
      'kind-hypothesis would have required them to agree (both not ' +
      'class) -- need to revisit finding');

    // Pinned values for DebugTarget (program-local cluster). If the
    // linker changes its emission shape these will trip and the
    // doc/§4.8 needs revisiting.
    Assert.AreEqual<Byte>($20, ClassEntry.Flag,
      'TInner Flag drifted from $20');
    Assert.AreEqual<Byte>($00, EnumEntry.Flag,
      'TLightStatus Flag drifted from $00');
    Assert.AreEqual<Byte>($00, RecordEntry.Flag,
      'TEnumHostRec Flag drifted from $00');

    // Body-shape correlate: Flag=$00 entries have a single $00 pad
    // byte at body[5]; Flag=$20 entries open the wide payload at
    // body[5] with a non-zero byte (a secondary candidate the
    // existing scanner already reads at +7,+8).
    Assert.AreNotEqual<Byte>($00, ClassEntry.B5,
      'TInner is a wide-body entry but body[5] is $00');
    Assert.AreEqual<Byte>($00, EnumEntry.B5,
      'TLightStatus is a narrow-body entry but body[5] is non-zero');
    Assert.AreEqual<Byte>($00, RecordEntry.B5,
      'TEnumHostRec is a narrow-body entry but body[5] is non-zero');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.DoTestGlobalVADecodedFromGlobalRecord(
  AUse64Bit: Boolean);
// Pins the $27 / $20 module-global VA decoding for both forms, RELATIVE to
// the .map (the ground truth) rather than to hardcoded absolute VAs. The old
// pin re-broke on every DebugTarget growth: segment-base VAs drift by $1000
// each time .data / .bss cross a page, so the constants needed a manual
// cross-check after any fixture addition. Instead, derive each symbol's VA
// from the .map at runtime and assert the scanner's decoded value differs
// from it by ONE shared constant across all three globals (which span .data
// AND .bss). That constant is the image-base/first-segment offset the .rsm
// keeps but MAPAddrToVA strips (Win32: absolute vs RVA; Win64: image-base RVA
// vs first-segment RVA) -- a per-build value we read, never hardcode. A
// uniform delta across two segments proves the $27/$20 decode is correct and
// segment-agnostic; nothing here drifts with code size.
var
  S    : TRsmScanner;
  Map  : TMapFileParser;
  Delta: Int64;

  // VA the scanner decoded for AName (fails the test if absent).
  function RsmVa(const AName: String): UInt32;
  begin
    Assert.IsTrue(S.GlobalVa.TryGetValue(AName, Result),
      AName + ' VA not decoded by the scanner ($27/$20 module-global form)');
  end;

  // VA the .map records for ASimpleName (fails the test if absent).
  function MapVa(const ASimpleName: String): UInt32;
  var
    V: UInt64;
  begin
    V := Map.VAFromSimpleName(ASimpleName);
    Assert.IsTrue(V <> 0, ASimpleName + ' not found in the .map publics');
    Result := UInt32(V);
  end;

  // Assert the scanner-vs-.map delta for AName equals the shared Delta. The
  // delta is captured from the first symbol and must hold for every other,
  // across different segments -- that uniformity is the real invariant.
  procedure AssertSameDelta(const ARsmName, AMapName: String);
  var
    D: Int64;
  begin
    D := Int64(RsmVa(ARsmName)) - Int64(MapVa(AMapName));
    Assert.AreEqual<Int64>(Delta, D,
      Format('%s: scanner-vs-.map VA delta ($%x) differs from the shared ' +
        'delta ($%x) -- the $27/$20 VA decode is not consistent with the .map',
        [ARsmName, D, Delta]));
  end;

begin
  S := TRsmScanner.Create;
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(AUse64Bit), '.map'));
  try
    S.LoadFromFile(ResolveExePath(AUse64Bit));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty');

    // GGlobalInt ($27 Integer primitive): the anchor that fixes the shared
    // scanner-vs-.map delta. (A missing sibling .map leaves Map empty, so
    // MapVa would fail clearly.)
    Delta := Int64(RsmVa('gglobalint')) - Int64(MapVa('GGlobalInt'));

    // GGlobalLight ($27, TLightStatus enum, 2-byte id) -- same .data segment.
    AssertSameDelta('ggloballight', 'GGlobalLight');

    // GFieldHost ($20 module-global record form) -- a DIFFERENT segment
    // (.bss). Same delta here proves the decode is segment-agnostic AND that
    // the $20 handler ran (it would otherwise be absent / fail RsmVa).
    Assert.IsTrue(S.GlobalByName.ContainsKey('gfieldhost'),
      'GFieldHost not even registered by name -- $20 module-global ' +
      'handler did not run, likely due to FScanInProc still being True');
    AssertSameDelta('gfieldhost', 'GFieldHost');
  finally
    Map.Free;
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestGlobalVADecodedFromGlobalRecord32;
begin
  DoTestGlobalVADecodedFromGlobalRecord(False);
end;

procedure TRsmScannerTests.TestGlobalVADecodedFromGlobalRecord64;
begin
  DoTestGlobalVADecodedFromGlobalRecord(True);
end;

procedure TRsmScannerTests.TestNonFPrefixClassFieldsDiscovered32;
begin
  DoTestNonFPrefixClassFieldsDiscovered(False);
end;

procedure TRsmScannerTests.TestNonFPrefixClassFieldsDiscovered64;
begin
  DoTestNonFPrefixClassFieldsDiscovered(True);
end;

procedure TRsmScannerTests.DoTestNonFPrefixClassFieldsDiscovered(
  AUse64Bit: Boolean);
// The fields of a class are listed whatever they are called, on both
// platforms: DebugTarget's TNoFPrefixHost must list its two fields
// without an F in front. The fields come from the type definition of
// the class, so a loaded reader is asked, not the scanner alone. The
// guards of the scan this replaced stay as they were: no class lists
// a "Self" (the scan could take the implicit Self of a method for an
// entry of the field table), and TDerived / TClassFieldHost list
// their last field (FDerivedLabel, FHostRtlList), behind which other
// bytes follow than behind the fields before.
var
  R      : TRsmReader;
  S      : TRsmScanner;
  HostIdx: Integer;
  DerIdx : Integer;
  CFHIdx : Integer;

  function HasMember(AInfoIdx: Integer; const AName: String): Boolean;
  var
    I: Integer;
  begin
    Result := False;
    if AInfoIdx < 0 then Exit;
    for I := 0 to S.Classes[AInfoIdx].Members.Count - 1 do
      if SameText(S.Classes[AInfoIdx].Members[I].Name, AName) then
        Exit(True);
  end;

begin
  R := TRsmReader.Create;
  try
    R.LoadFromFile(ResolveExePath(AUse64Bit));
    S := R.Scanner;
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty');

    if not S.ClassByName.TryGetValue('tnofprefixhost', HostIdx) then
      HostIdx := -1;
    if not S.ClassByName.TryGetValue('tderived', DerIdx) then
      DerIdx := -1;
    if not S.ClassByName.TryGetValue('tclassfieldhost', CFHIdx) then
      CFHIdx := -1;

    Assert.IsTrue(HostIdx >= 0,
      'TNoFPrefixHost not discovered -- StructDiscoverer.Run missed ' +
      'the class anchor entirely');

    Assert.IsTrue(HasMember(HostIdx, 'PlainInt'),
      'TNoFPrefixHost.PlainInt is not listed -- a field without an F in front');
    Assert.IsTrue(HasMember(HostIdx, 'PlainLabel'),
      'TNoFPrefixHost.PlainLabel is not listed -- the last field without an F in front');

    // "Self" is no field: the implicit Self of every method stands
    // near the class and was once taken for an entry of the field table.
    Assert.IsFalse(HasMember(HostIdx, 'Self'), 'TNoFPrefixHost lists a "Self"');
    Assert.IsTrue(DerIdx >= 0, 'TDerived is listed');
    Assert.IsTrue(CFHIdx >= 0, 'TClassFieldHost is listed');
    Assert.IsFalse(HasMember(DerIdx, 'Self'), 'TDerived lists a "Self"');

    // The last field of a class that declares methods.
    Assert.IsTrue(HasMember(DerIdx, 'FDerivedLabel'),
      'TDerived.FDerivedLabel is not listed -- the last field of a class with methods');
    Assert.IsTrue(HasMember(CFHIdx, 'FHostRtlList'),
      'TClassFieldHost.FHostRtlList is not listed -- the last field of a class with methods');
  finally
    R.Free;
  end;
end;


procedure TRsmScannerTests.TestSimpleRecordHeaderFieldCount32;
begin
  DoTestSimpleRecordHeaderFieldCount(False);
end;

procedure TRsmScannerTests.TestSimpleRecordHeaderFieldCount64;
begin
  DoTestSimpleRecordHeaderFieldCount(True);
end;

procedure TRsmScannerTests.DoTestSimpleRecordHeaderFieldCount(
  AUse64Bit: Boolean);
// Locks in the simple-shape record header decoding: byte 0 = managed
// count (N), byte (5 + N * K) = declared field count (K=8/16 per
// platform). For each fixture record we know N and FC from the source
// declaration; the test reads the bytes directly from the .rsm and
// asserts both quantities. This is a doc-only closure -- the walker
// keeps its 4 KB scan as a safety net for the elaborate TAppCaps-style
// shape (§6.4) -- so the test reaches into S.ByteAt to verify the
// header bytes without depending on any walker behaviour.
type
  TExpectation = record
    Name        : String;
    ManagedCount: Byte;
    FieldCount  : Byte;
  end;
const
  Expectations: array[0..13] of TExpectation = (
    (Name: 'TPoint2D';         ManagedCount: 0; FieldCount: 2),
    (Name: 'TRect2D';          ManagedCount: 0; FieldCount: 2),
    (Name: 'TPoint3D';         ManagedCount: 0; FieldCount: 3),
    (Name: 'TWhdrHeader';      ManagedCount: 0; FieldCount: 2),
    (Name: 'TNarrowInts';      ManagedCount: 0; FieldCount: 5),
    (Name: 'TFloats';          ManagedCount: 0; FieldCount: 3),
    (Name: 'TEnumHostRec';     ManagedCount: 0; FieldCount: 2),
    (Name: 'TVariantSlot';     ManagedCount: 0; FieldCount: 6),
    (Name: 'TFieldStatusHost'; ManagedCount: 0; FieldCount: 8),
    (Name: 'TEnumVariantHost'; ManagedCount: 0; FieldCount: 3),
    (Name: 'TPair';            ManagedCount: 1; FieldCount: 2),
    (Name: 'TMixedRec';        ManagedCount: 1; FieldCount: 3),
    (Name: 'TWithHeader';      ManagedCount: 1; FieldCount: 4),
    (Name: 'TPrimitives';      ManagedCount: 2; FieldCount: 5)
  );
var
  S          : TRsmScanner;
  K          : Integer;
  I, J, P    : NativeInt;
  NL         : Byte;
  Name       : String;
  PStart     : NativeInt;
  ManagedByte: Byte;
  FCByte     : Byte;
  Exp        : TExpectation;
  Found      : Boolean;
begin
  if AUse64Bit then
    K := 16
  else
    K := 8;
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(AUse64Bit));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty -- need DebugTarget.rsm');

    for I := 0 to High(Expectations) do
    begin
      Exp := Expectations[I];
      Found := False;
      // Walk the byte stream for the $0E record sentinel followed by
      // a length-prefixed name that matches Exp.Name. Take the first
      // hit -- the linker emits the canonical record-name record only
      // once.
      P := 1;
      while P < S.Sz - 8 do
      begin
        if (S.ByteAt(P - 1) = $0E) then
        begin
          NL := S.ByteAt(P);
          if (NL = Length(Exp.Name)) and
             (P + 1 + NL + 4 < S.Sz) and
             S.ReadIdentifier(P, Name) and
             SameText(Name, Exp.Name) then
          begin
            PStart := P + 1 + NL + 4;
            ManagedByte := S.ByteAt(PStart);
            J := PStart + 5 + NativeInt(ManagedByte) * K;
            if J >= S.Sz then Break;
            FCByte := S.ByteAt(J);
            Assert.AreEqual<Byte>(Exp.ManagedCount, ManagedByte,
              Exp.Name + ': header byte 0 (managed count) mismatch');
            Assert.AreEqual<Byte>(Exp.FieldCount, FCByte,
              Exp.Name + ': header byte (5 + N*K) (field count) mismatch');
            Found := True;
            Break;
          end;
        end;
        Inc(P);
      end;
      Assert.IsTrue(Found,
        Exp.Name + ': no $0E-anchored record-name record found in RSM');
    end;
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestVisibilityMarkerTaxonomy32;
// §6.14 PIN. TNoFPrefixHost in DebugTarget declares one field per
// visibility section (private, strict private, protected×2, strict
// protected, public, published). All seven fields must be listed for
// the class by a loaded reader, which takes them from the type
// definition of the class.
//
// The entries read here are those of the class's extended field table
// (run-time type information), which the reader does not use:
//   <visibility: u8> <type ref: ptr> <offset: u32> <NL> <name> <attribute data>
// The byte in FRONT of an entry is the field's own visibility: 0 private
// (strict or not), 1 protected (strict or not), 2 public, 3 published.
// The "marker" two bytes behind a name is the visibility byte of the
// NEXT entry (behind the attribute data `02 00` of a field without
// attributes); behind the last field it is what follows the table. Both
// are pinned, so a linker change that re-numbers visibilities surfaces
// here.
type
  TProbe = record
    Name           : String;
    OwnVisibility  : Byte;  // the byte in front of the entry
    ExpectedMarker : Byte;  // anchor byte +2 = visibility of the next entry
    SectionKind    : String; // documentation only
  end;
const
  // Win32 file: a type reference is 4 bytes.
  PtrSize = 4;
  Probes: array[0..6] of TProbe = (
    (Name: 'PrivateInt';         OwnVisibility: 0; ExpectedMarker: $00; SectionKind: 'private'),
    (Name: 'StrictPrivateInt';   OwnVisibility: 0; ExpectedMarker: $01; SectionKind: 'strict private'),
    (Name: 'PlainInt';           OwnVisibility: 1; ExpectedMarker: $01; SectionKind: 'protected'),
    (Name: 'PlainLabel';         OwnVisibility: 1; ExpectedMarker: $01; SectionKind: 'protected (last in section)'),
    (Name: 'StrictProtectedInt'; OwnVisibility: 1; ExpectedMarker: $02; SectionKind: 'strict protected'),
    (Name: 'PublicInt';          OwnVisibility: 2; ExpectedMarker: $03; SectionKind: 'public'),
    (Name: 'PublishedObj';       OwnVisibility: 3; ExpectedMarker: $00; SectionKind: 'published (last field)'));
var
  R       : TRsmReader;
  S       : TRsmScanner;
  ClassIdx: Integer;
  Members : IList<TRsmClassMember>;
  I, M    : Integer;
  Has     : Boolean;

  function ProbeMarkerInByteStream(const AName: String;
    var AMarker, AOwnVisibility: Byte): Boolean;
  // Walk the byte stream for the structural pattern
  //   <visibility> <type ref> <DWORD-off> <NL> <name> $02 $00 <marker> $00
  // and return the marker byte and the entry's own visibility byte.
  var
    P, EndP, NL: NativeInt;
    FoundName  : String;
    Off        : UInt32;
  begin
    Result := False;
    NL := Length(AName);
    EndP := S.Sz - NL - 8;
    P := 5;
    while P < EndP do
    begin
      if (S.ByteAt(P) = NL) and
         (P + 1 + NL + 3 < S.Sz) and
         (S.ByteAt(P + 1 + NL)     = $02) and
         (S.ByteAt(P + 1 + NL + 1) = $00) and
         (S.ByteAt(P + 1 + NL + 3) = $00) then
      begin
        Off := UInt32(S.ByteAt(P - 4)) or
               (UInt32(S.ByteAt(P - 3)) shl 8) or
               (UInt32(S.ByteAt(P - 2)) shl 16) or
               (UInt32(S.ByteAt(P - 1)) shl 24);
        if (Off > 0) and (Off <= $FFFF) and
           S.ReadIdentifier(P, FoundName) and
           SameText(FoundName, AName) then
        begin
          AMarker := S.ByteAt(P + 1 + NL + 2);
          AOwnVisibility := S.ByteAt(P - 4 - PtrSize - 1);
          Exit(True);
        end;
      end;
      Inc(P);
    end;
  end;

var
  ActualMarker: Byte;
  ActualOwn   : Byte;
begin
  R := TRsmReader.Create;
  try
    R.LoadFromFile(ResolveExePath(False));
    S := R.Scanner;
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty');

    Assert.IsTrue(S.ClassByName.TryGetValue('tnofprefixhost', ClassIdx),
      'TNoFPrefixHost not discovered -- general structural-anchor ' +
      'discovery regressed');
    Members := S.Classes[ClassIdx].Members;

    for I := Low(Probes) to High(Probes) do
    begin
      Has := False;
      for M := 0 to Members.Count - 1 do
        if SameText(Members[M].Name, Probes[I].Name) then
        begin
          Has := True;
          Break;
        end;
      Assert.IsTrue(Has,
        Format('Probe %s (%s) not in TNoFPrefixHost.Members',
          [Probes[I].Name, Probes[I].SectionKind]));

      Assert.IsTrue(ProbeMarkerInByteStream(Probes[I].Name, ActualMarker, ActualOwn),
        Format('Probe %s field-record not found in byte stream',
          [Probes[I].Name]));
      Assert.AreEqual<Byte>(Probes[I].OwnVisibility, ActualOwn,
        Format('Probe %s (%s): visibility byte in front of the entry',
          [Probes[I].Name, Probes[I].SectionKind]));
      Assert.AreEqual<Byte>(Probes[I].ExpectedMarker, ActualMarker,
        Format('Probe %s (%s) marker mismatch: expected $%.2X, got $%.2X. ' +
               'A change here means the Delphi linker re-numbered ' +
               'visibility encodings; update the §6.14 taxonomy.',
          [Probes[I].Name, Probes[I].SectionKind,
           Probes[I].ExpectedMarker, ActualMarker]));
    end;
  finally
    R.Free;
  end;
end;

procedure TRsmScannerTests.TestRecordRttiFlagDiscriminator32;
// §6.6.2 PIN. The $2A body-flag for RECORDS in DebugTarget follows
// the rule:
//   $20  iff  (managed-field count > 0) OR (record appears as a
//             non-variant field type of another record/class)
//   $00  otherwise
// Variant-case references do NOT promote the flag (TEnumHostRec is
// the canonical witness: referenced only via TEnumVariantHost's
// `5: (FInner: TEnumHostRec)` branch, and stays $00).
type
  TProbe = record
    Name        : String;
    ExpectedFlag: Byte;
    Why         : String;
  end;
const
  Probes: array[0..13] of TProbe = (
    (Name: 'TPoint2D';         ExpectedFlag: $20; Why: 'referenced as field in TRect2D, TWithRec'),
    (Name: 'TRect2D';          ExpectedFlag: $20; Why: 'referenced as field in TWithRec'),
    (Name: 'TPair';            ExpectedFlag: $20; Why: 'managed FLabel:string'),
    (Name: 'TMixedRec';        ExpectedFlag: $20; Why: 'managed FMixedStr:string'),
    (Name: 'TPoint3D';         ExpectedFlag: $00; Why: 'no managed, no non-variant field-ref'),
    (Name: 'TWhdrHeader';      ExpectedFlag: $20; Why: 'referenced as field in TWithHeader'),
    (Name: 'TWithHeader';      ExpectedFlag: $20; Why: 'managed WhdrLongStr:string'),
    (Name: 'TVariantSlot';     ExpectedFlag: $00; Why: 'no managed, no non-variant field-ref'),
    (Name: 'TNarrowInts';      ExpectedFlag: $00; Why: 'packed, no managed, no non-variant field-ref'),
    (Name: 'TFloats';          ExpectedFlag: $00; Why: 'no managed, no non-variant field-ref'),
    (Name: 'TPrimitives';      ExpectedFlag: $20; Why: 'managed FAnsi:AnsiString, FWide:WideString'),
    (Name: 'TEnumHostRec';     ExpectedFlag: $00; Why: 'variant-case-only reference (TEnumVariantHost.FInner) -- does NOT promote'),
    (Name: 'TFieldStatusHost'; ExpectedFlag: $00; Why: 'packed, no managed, no non-variant field-ref'),
    (Name: 'TEnumVariantHost'; ExpectedFlag: $00; Why: 'packed variant, no managed, no non-variant field-ref'));
var
  S        : TRsmScanner;
  I        : Integer;
  Body     : NativeInt;
  NumLen   : Integer;
  Flag     : Byte;
  Found    : Boolean;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty');

    for I := Low(Probes) to High(Probes) do
    begin
      Flag := 0;
      Found := ProgramTypeEntry(S, Probes[I].Name, Body, NumLen);
      if Found then
        Flag := S.ByteAt(Body);
      Assert.IsTrue(Found,
        Format('Probe %s: no program-local $2A registry entry found',
          [Probes[I].Name]));
      Assert.AreEqual<Byte>(Probes[I].ExpectedFlag, Flag,
        Format('Probe %s: $2A body flag mismatch (%s). Expected $%.2X, ' +
               'got $%.2X. A change here means either the source ' +
               'fixture introduced a new field-reference / managed ' +
               'field, OR the Delphi compiler changed its record-' +
               'RTTI-emission rule -- re-derive the §6.6.2 ' +
               'discriminator from the new fixture and update §4.8.',
          [Probes[I].Name, Probes[I].Why,
           Probes[I].ExpectedFlag, Flag]));
    end;
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestTerminalRecordFieldSizeRecovered32;
// §6.13 PIN: terminal field of a record now reports the correct
// byte width. For each probe record we know the source-declared
// field set; assert the LAST member's Size matches the type's
// declared width.
type
  TProbe = record
    Recname     : String;
    LastName    : String;
    LastSize    : UInt32;
  end;
const
  // Probe set: simple integer records whose terminal field is
  // unambiguous on Win32. TPoint2D/TPoint3D Integer = 4 bytes,
  // TPair.FLabel = string pointer = 4 bytes on Win32.
  Probes: array[0..3] of TProbe = (
    (Recname: 'TPoint2D';    LastName: 'FY';      LastSize: 4),
    (Recname: 'TPoint3D';    LastName: 'FZ';      LastSize: 4),
    (Recname: 'TPair';       LastName: 'FLabel';  LastSize: 4),
    (Recname: 'TWhdrHeader'; LastName: 'WhdrVer'; LastSize: 4));
var
  S       : TRsmScanner;
  I       : Integer;
  ClassIdx: Integer;
  Members : IList<TRsmClassMember>;
  Last    : TRsmClassMember;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty');

    for I := Low(Probes) to High(Probes) do
    begin
      Assert.IsTrue(S.ClassByName.TryGetValue(
        LowerCase(Probes[I].Recname), ClassIdx),
        Format('Probe %s not discovered', [Probes[I].Recname]));
      Members := S.Classes[ClassIdx].Members;
      Assert.IsTrue(Members.Count >= 1,
        Format('Probe %s has no members', [Probes[I].Recname]));
      Last := Members[Members.Count - 1];
      Assert.AreEqual(Probes[I].LastName, Last.Name,
        Format('Probe %s last-member name mismatch', [Probes[I].Recname]));
      Assert.AreEqual<UInt32>(Probes[I].LastSize, UInt32(Last.Size),
        Format('Probe %s last-member %s Size: expected %d, got %d. ' +
               'A regression to Size=0 means the §6.13 terminal-' +
               'field recovery via record-size DWORD broke.',
          [Probes[I].Recname, Probes[I].LastName, Probes[I].LastSize, Last.Size]));
    end;
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestTypeRegistryWideBodyHoldsRttiVA32;
// §6.6.1 PIN. For each $20-flagged $2A entry (program-local class /
// record with RTTI emitted), decodes the four bytes behind the type
// number (body +5..+8 for a 2-byte number) as Win32
// (VA shl 4) | $07 and asserts the recovered VA is in the .text
// window. Then asserts the VAs are monotonically increasing across
// the probe list (the linker emits RTTI in declaration order, so
// later-declared types land at higher VAs).
const
  // Probes ordered by declaration site in DebugTarget.dpr so we can
  // assert monotonic VA increase (the linker emits per-type RTTI in
  // declaration order). TPair / TWithRec / TMixedRec specifically:
  // lines 88 / 89 / 96 in DebugTarget.dpr -- TWithRec sits BETWEEN
  // TPair and TMixedRec, which the order below preserves.
  Probes: array[0..6] of String = (
    'TInner', 'TDerived', 'TPoint2D', 'TRect2D', 'TPair', 'TWithRec',
    'TMixedRec');
var
  S       : TRsmScanner;
  I, J    : Integer;
  Body    : NativeInt;
  NumLen  : Integer;
  Slot    : NativeInt;
  DW      : UInt32;
  VA      : UInt32;
  Found   : array of Boolean;
  VAs     : array of UInt32;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty');

    SetLength(Found, Length(Probes));
    SetLength(VAs,   Length(Probes));

    for J := Low(Probes) to High(Probes) do
    begin
      if not ProgramTypeEntry(S, Probes[J], Body, NumLen) or (S.ByteAt(Body) <> $20) then
        Continue;
      Slot := Body + 3 + NumLen;
      DW := UInt32(S.ByteAt(Slot)) or
            (UInt32(S.ByteAt(Slot + 1)) shl 8) or
            (UInt32(S.ByteAt(Slot + 2)) shl 16) or
            (UInt32(S.ByteAt(Slot + 3)) shl 24);
      // Win32 wire format: low nibble must be $07.
      Assert.AreEqual<UInt32>(UInt32($07), DW and UInt32($0F),
        Format('Probe %s: the slot behind the type number of a $20 entry ' +
               'must have the low nibble $07 (Win32 (VA shl 4) | $07 ' +
               'format); got DW=$%x', [Probes[J], DW]));
      VA := DW shr 4;
      Assert.IsTrue((VA >= $401000) and (VA < $00800000),
        Format('Probe %s: decoded RTTI-VA $%x is outside the ' +
               'plausible DebugTarget .text window ' +
               '[$401000, $800000)', [Probes[J], VA]));
      Found[J] := True;
      VAs[J]   := VA;
    end;

    for I := Low(Probes) to High(Probes) do
      Assert.IsTrue(Found[I],
        Format('Probe %s: no $20-flagged $2A entry in the program',
          [Probes[I]]));

    // Monotonic RTTI-VA increase across declaration-ordered probes.
    for I := Low(Probes) + 1 to High(Probes) do
      Assert.IsTrue(VAs[I] > VAs[I - 1],
        Format('Probe %s: RTTI-VA $%x is not greater than predecessor ' +
               '%s VA $%x. The linker emits per-type RTTI in declaration ' +
               'order, so a regression here means the slot is no longer ' +
               'the RTTI-pointer documented in §4.8 / §6.6.1.',
          [Probes[I], VAs[I], Probes[I - 1], VAs[I - 1]]));
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestCrossUnitRtlLinkerTokenIsLinearStride32;
// §6.5 PIN. For each TThreadPriority element (System.Classes
// cross-unit enum), finds the $25 cross-unit RTL record in the .rsm
// byte stream and reads the 4-byte LE DWORD at body offset +3..+6.
// Asserts the recovered values follow `base + ord * 3`: a linear
// stride that proves the slot is NOT a Win32/Win64 VA/RVA (those
// would diverge across platforms; the linker token does not) and
// matches no plausible in-image offset.
type
  TProbe = record
    Name   : String;
    Ordinal: Integer;
  end;
const
  // tpIdle=0, tpLowest=1, tpLower=2, tpNormal=3, tpHigher=4,
  // tpHighest=5, tpTimeCritical=6 (System.Classes.TThreadPriority).
  Probes: array[0..6] of TProbe = (
    (Name: 'tpIdle';         Ordinal: 0),
    (Name: 'tpLowest';       Ordinal: 1),
    (Name: 'tpLower';        Ordinal: 2),
    (Name: 'tpNormal';       Ordinal: 3),
    (Name: 'tpHigher';       Ordinal: 4),
    (Name: 'tpHighest';      Ordinal: 5),
    (Name: 'tpTimeCritical'; Ordinal: 6));
var
  S        : TRsmScanner;
  Probe    : TProbe;
  I        : Integer;
  P        : NativeInt;
  NL       : Byte;
  Name     : String;
  Body     : NativeInt;
  Token    : UInt32;
  Base     : UInt32;
  ProbeIdx : Integer;
  Found    : array of Boolean;
  Tokens   : array of UInt32;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty');

    SetLength(Found,  Length(Probes));
    SetLength(Tokens, Length(Probes));

    // Walk the byte stream for $25 records with the cross-unit RTL
    // anchor `$8A $00 $00` after the name.
    P := 4;
    while P < S.Sz - 16 do
    begin
      if (S.ByteAt(P) = $25) then
      begin
        NL := S.ByteAt(P + 1);
        if (NL >= 1) and (NL <= 64) and
           (P + 2 + NL + 11 < S.Sz) and
           (S.ByteAt(P + 2 + NL)     = $8A) and
           (S.ByteAt(P + 2 + NL + 1) = $00) and
           (S.ByteAt(P + 2 + NL + 2) = $00) and
           S.ReadIdentifier(P + 1, Name) then
        begin
          ProbeIdx := -1;
          for I := Low(Probes) to High(Probes) do
            if SameText(Probes[I].Name, Name) then
            begin
              ProbeIdx := I;
              Break;
            end;
          if ProbeIdx >= 0 then
          begin
            Body := P + 2 + NL;
            Token := UInt32(S.ByteAt(Body + 3)) or
                     (UInt32(S.ByteAt(Body + 4)) shl 8) or
                     (UInt32(S.ByteAt(Body + 5)) shl 16) or
                     (UInt32(S.ByteAt(Body + 6)) shl 24);
            Found[ProbeIdx]  := True;
            Tokens[ProbeIdx] := Token;
          end;
        end;
      end;
      Inc(P);
    end;

    // Require every probe to have appeared.
    for I := Low(Probes) to High(Probes) do
      Assert.IsTrue(Found[I],
        Format('Probe %s not found in .rsm; the test fixture must keep ' +
               'a reference to System.Classes.TThreadPriority alive ' +
               '(see DebugTarget.dpr GGlobalThPriHost).', [Probes[I].Name]));

    // Linear-stride invariant: Tokens[I] - Base == Ordinal * 3 for
    // some constant Base (the enum's first-element token). Anchor
    // Base = Tokens[0] (= tpIdle = ord 0).
    Base := Tokens[0];
    for I := Low(Probes) to High(Probes) do
    begin
      Probe := Probes[I];
      var Expected: UInt32 := Base + UInt32(Probe.Ordinal) * 3;
      Assert.AreEqual<UInt32>(Expected, Tokens[I],
        Format('Probe %s (ord=%d): linker-token $%x does not match the ' +
               'predicted linear-stride value $%x (= base $%x + ord * 3). ' +
               'A change in stride means the slot is no longer the opaque ' +
               '`base + ord * 3` token §6.5 documented -- re-investigate.',
          [Probe.Name, Probe.Ordinal, Tokens[I], Expected, Base]));
    end;
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestSparseEnumResolvesViaEnumConstNames32;
// Pins the sparse-ordinal enum decoding. DebugTarget declares
// TSparseEnum = (seAlpha = 1, seBeta = 5, seGamma = 11). The linker
// does NOT emit a $03 ENUM_DEF record for this enum (verified by
// walking the byte stream below). The $25 program-local channel
// however emits each constant with its explicit ordinal, so
// EnumConstNames carries seAlpha=1, seBeta=5, seGamma=11 -- the
// resolver layer that consumes typeId:ord lookups already works.
var
  S       : TRsmScanner;
  HasDef  : Boolean;
  HitVals : array[1..11] of String;

  function FindEnumDefByName(const AName: String): Boolean;
  var
    P, EndPos: NativeInt;
    NL       : Byte;
    Name     : String;
  begin
    Result := False;
    EndPos := S.Sz - 16;
    P := 4;
    while P < EndPos do
    begin
      if (S.ByteAt(P) = TRsmTag.ENUM_DEF_TAG) and
         (S.ByteAt(P + 1) = Length(AName)) then
      begin
        NL := S.ByteAt(P + 1);
        if (NL >= 2) and (NL <= 40) and (P + 2 + NL < S.Sz) and
           S.ReadIdentifier(P + 1, Name) and
           SameText(Name, AName) then
          Exit(True);
      end;
      Inc(P);
    end;
  end;

begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.Sz > 8, 'RSM buffer empty -- need DebugTarget.rsm');

    // (a) Sparse enums get NO $03 ENUM_DEF record.
    HasDef := FindEnumDefByName('TSparseEnum');
    Assert.IsFalse(HasDef,
      'Linker emitted a $03 ENUM_DEF for TSparseEnum -- §6.1 ' +
      'finding needs revisiting; sparse enums were previously ' +
      'observed to be absent from the $03 channel');

    // (b) But the $25 channel DID emit one constant per element
    // with the explicit ordinal as the value. We can't predict
    // TSparseEnum's typeId statically (linker-assigned), so iterate
    // EnumConstNames and pick out the ordinals by the constant name.
    for var I := 1 to 11 do HitVals[I] := '';
    for var Pair in S.EnumConstNames do
    begin
      var ColonPos := Pos(':', Pair.Key);
      if ColonPos = 0 then Continue;
      var OrdinalStr := Copy(Pair.Key, ColonPos + 1, MaxInt);
      var Ord: Integer;
      if not TryStrToInt(OrdinalStr, Ord) then Continue;
      if (Ord < 1) or (Ord > 11) then Continue;
      if SameText(Pair.Value, 'seAlpha') or
         SameText(Pair.Value, 'seBeta')  or
         SameText(Pair.Value, 'seGamma') then
        HitVals[Ord] := Pair.Value;
    end;

    Assert.AreEqual('seAlpha', HitVals[1],
      'seAlpha did not surface at ordinal 1');
    Assert.AreEqual('seBeta', HitVals[5],
      'seBeta did not surface at ordinal 5');
    Assert.AreEqual('seGamma', HitVals[11],
      'seGamma did not surface at ordinal 11');
  finally
    S.Free;
  end;
end;

{$IFDEF CPUX64}
procedure TRsmScannerTests.TestProcsCollected64;
var
  S: TRsmScanner;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(True));
    Assert.IsTrue(S.Procs.Count > 0, 'expected procs from Win64 DebugTarget');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestStructsCollected64;
var
  S: TRsmScanner;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(True));
    Assert.IsTrue(S.Classes.Count > 0, 'expected classes from Win64');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestGlobalsRegistered64;
var
  S     : TRsmScanner;
  TypeId: UInt32;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(True));
    Assert.IsTrue(S.GlobalByName.TryGetValue('ggloballight', TypeId),
      'GGlobalLight missing in Win64 fixture');
  finally
    S.Free;
  end;
end;
{$ENDIF}

procedure TRsmScannerTests.TestRegisterParamEnumTypeIdNotTruncated32;
const
  // Per-binary alias the linker mints for the cross-unit RTL enum
  // TThreadPriority's $21 REGVAR record. NOT the $2A registry primary
  // ($3370) — the alias→primary bridge is the residual §6.15 work. This
  // alias lives in a separate id space from the program-local $2Exx ids
  // and has held stable across fixture growth, so it stays a literal
  // (it IS the subject under test and cannot be self-derived from the
  // registry, which would return the unrelated primary $3370).
  TThreadPriorityAlias: UInt32 = $0671;
var
  R          : TRsmReader;
  ProcIdx    : Integer;
  I          : Integer;
  Proc       : TRsmProc;
  LightFound : Boolean;
  PriFound   : Boolean;
  LightId    : UInt32;
  PriId      : UInt32;
  LightExpect: UInt32;
begin
  R := TRsmReader.Create;
  try
    R.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(R.Scanner.ProcByName.TryGetValue('touchregenumparam', ProcIdx),
      'TouchRegEnumParam must be in ProcByName -- DebugTarget.dpr ' +
      '§6.15 fixture missing? Rebuild DebugTarget.exe.');
    Proc := R.Procs[ProcIdx];
    LightFound := False; PriFound := False;
    LightId := 0; PriId := 0;
    for I := 0 to Proc.Locals.Count - 1 do
    begin
      if SameText(Proc.Locals[I].Name, 'AStatusLight') then
      begin
        LightFound := True;
        LightId := Proc.Locals[I].TypeIdx;
      end
      else if SameText(Proc.Locals[I].Name, 'AStatusPriority') then
      begin
        PriFound := True;
        PriId := Proc.Locals[I].TypeIdx;
      end;
    end;
    Assert.IsTrue(LightFound,
      'AStatusLight must be present as a Local on TouchRegEnumParam');
    Assert.IsTrue(PriFound,
      'AStatusPriority must be present as a Local on TouchRegEnumParam');
    // Fast path ($2E/$2F gate): the program-local enum keeps its real
    // type id. SELF-DERIVING -- the local's TypeIdx must equal
    // TLightStatus's own $2A registry id (both the enum primary), looked
    // up from the same binary rather than pinned as a drift-prone literal.
    LightExpect := R.FindTypeIdByName('TLightStatus');
    Assert.AreNotEqual<UInt32>(UInt32(0), LightExpect,
      'TLightStatus must have a $2A registry id (FindTypeIdByName); got 0.');
    Assert.AreEqual<UInt32>(LightExpect, LightId,
      Format('AStatusLight (TLightStatus) TypeIdx must equal TLightStatus''s ' +
             '$2A registry id $%x. Got $%x -- did the $2E/$2F fast path ' +
             'regress, or do the REGVAR local and the registry disagree?',
             [LightExpect, LightId]));
    // The bug fix: cross-unit RTL alias now reads as a full 2-byte
    // value instead of the 1-byte truncation $71 that previously
    // collided with random foreign types.
    Assert.AreNotEqual<UInt32>(UInt32($71), PriId,
      'AStatusPriority TypeIdx must NOT equal $71 (the pre-§6.15 ' +
      '1-byte truncation of the cross-unit RTL alias). Hitting $71 ' +
      'means the structural-lookahead disambiguator regressed.');
    Assert.AreEqual<UInt32>(TThreadPriorityAlias, PriId,
      Format('AStatusPriority (TThreadPriority) TypeIdx must be ' +
             'the per-binary alias $%x (2-byte structural read). Got ' +
             '$%x -- either the disambiguator missed the +6=$63 ' +
             '(SCOPE_END) continuation tag, or the linker shifted the ' +
             'alias and the fixture needs re-pinning.',
             [TThreadPriorityAlias, PriId]));
  finally
    R.Free;
  end;
end;

procedure TRsmScannerTests.TestUnitUseSegmentSystemIsDecoded;
// §6.21 closure pin + §6.29-side-item not-RVA proof. Asserts the FIRST
// $64 'System' segment in DebugTarget.rsm decodes with the expected
// unit name and that one of its $66 type-references is 'Boolean' with
// the canonical 4-byte LinkToken the linker emitted (file offset 388467
// in the current fixture).
//
// The payload was historically mislabelled "RVA" (a §6.29 side-item).
// It is an OPAQUE LINKER TOKEN, not an image RVA: $62BC8138 ≈ 1.66 GB
// is far larger than the whole DebugTarget image (~1.3 MB), so it
// cannot be an offset into it. The magnitude assertion below pins that
// disproof so the relabel can never silently regress to an RVA reading.
const
  ExpectedToken: UInt32 = $62BC8138;
  // No plausible in-image RVA for a multi-MB fixture exceeds 256 MB.
  ImageRvaCeiling: UInt32 = $10000000;
var
  S       : TRsmScanner;
  I, J    : Integer;
  Seg     : TRsmUnitUseSegment;
  Ref     : TRsmUnitUseRef;
  Found   : Boolean;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    Assert.IsTrue(S.UnitUseSegments.Count > 0,
      'UnitUseSegments empty -- $64 introducer never decoded');
    Found := False;
    for I := 0 to S.UnitUseSegments.Count - 1 do
    begin
      Seg := S.UnitUseSegments[I];
      if not SameText(Seg.UnitName, 'System') then Continue;
      if Seg.Refs = nil then Continue;
      for J := 0 to Seg.Refs.Count - 1 do
      begin
        Ref := Seg.Refs[J];
        if (Ref.Kind = uukType) and SameText(Ref.Name, 'Boolean') then
        begin
          Assert.AreEqual<UInt32>(ExpectedToken, Ref.LinkToken,
            Format('System.Boolean $66 payload must be the canonical ' +
                   'LinkToken $%x; got $%x. A drift here means either the ' +
                   'linker re-shuffled the imported RTL slot, or the ' +
                   'scanner mis-aligned the 4-byte payload read.',
                   [ExpectedToken, Ref.LinkToken]));
          Assert.IsTrue(Ref.LinkToken > ImageRvaCeiling,
            Format('The $66 payload ($%x) must exceed any in-image RVA ' +
                   'ceiling -- it is an opaque linker token, NOT an RVA ' +
                   '(§6.29 side-item closure). A value below $%x would ' +
                   'mean the relabel regressed to an address reading.',
                   [Ref.LinkToken, ImageRvaCeiling]));
          Found := True;
          Break;
        end;
      end;
      if Found then Break;
    end;
    Assert.IsTrue(Found,
      'No $64 ''System'' segment with a $66 ''Boolean'' reference -- ' +
      'either the segment anchor failed, or the entry walk bailed early.');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestUnitUseSymbolReferencePayloadHasPlusThreeStride;
// §6.21 closure pin. The $67 symbol-reference payload bytes follow
// the +3 LSB stride across siblings of a single enum -- the
// signature §6.20-Round-3 used to identify the tag family, and the
// reason the payload is an opaque linker token (the §4.6.2 $25 token
// family), NOT an image RVA: an address would not step by a uniform
// +3 across an enum's ordinals. Pin the System.UITypes vk* run:
// vkLButton, vkRButton, vkCancel are consecutive elements of
// TVirtualKeyCode with explicit VK_LBUTTON / VK_RBUTTON / VK_CANCEL
// ordinals.
const
  ExpectedVkLButton: UInt32 = $31E77DAF;
  ExpectedVkRButton: UInt32 = $31E77DB2;
  ExpectedVkCancel : UInt32 = $31E77DB5;
var
  S       : TRsmScanner;
  I, J    : Integer;
  Seg     : TRsmUnitUseSegment;
  Ref     : TRsmUnitUseRef;
  GotLButton, GotRButton, GotCancel: Boolean;
  TokL, TokR, TokC: UInt32;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    GotLButton := False; GotRButton := False; GotCancel := False;
    TokL := 0; TokR := 0; TokC := 0;
    for I := 0 to S.UnitUseSegments.Count - 1 do
    begin
      Seg := S.UnitUseSegments[I];
      if Seg.Refs = nil then Continue;
      for J := 0 to Seg.Refs.Count - 1 do
      begin
        Ref := Seg.Refs[J];
        if Ref.Kind <> uukSymbol then Continue;
        if SameText(Ref.Name, 'vkLButton') then begin GotLButton := True; TokL := Ref.LinkToken; end
        else if SameText(Ref.Name, 'vkRButton') then begin GotRButton := True; TokR := Ref.LinkToken; end
        else if SameText(Ref.Name, 'vkCancel')  then begin GotCancel  := True; TokC := Ref.LinkToken; end;
      end;
    end;
    Assert.IsTrue(GotLButton and GotRButton and GotCancel,
      Format('Missing $67 entries: vkLButton=%s vkRButton=%s vkCancel=%s',
        [BoolToStr(GotLButton, True), BoolToStr(GotRButton, True),
         BoolToStr(GotCancel, True)]));
    Assert.AreEqual<UInt32>(ExpectedVkLButton, TokL,
      Format('vkLButton LinkToken mismatch: expected $%x, got $%x',
        [ExpectedVkLButton, TokL]));
    Assert.AreEqual<UInt32>(ExpectedVkRButton, TokR,
      Format('vkRButton LinkToken mismatch: expected $%x, got $%x',
        [ExpectedVkRButton, TokR]));
    Assert.AreEqual<UInt32>(ExpectedVkCancel, TokC,
      Format('vkCancel LinkToken mismatch: expected $%x, got $%x',
        [ExpectedVkCancel, TokC]));
    // The +3 stride is the structural finding the decoder is built
    // on; pin it. (It also proves the payload is a token, not an RVA.)
    Assert.AreEqual<UInt32>(UInt32(3), TokR - TokL,
      'vkRButton - vkLButton must be +3 (enum-element LSB stride)');
    Assert.AreEqual<UInt32>(UInt32(3), TokC - TokR,
      'vkCancel - vkRButton must be +3 (enum-element LSB stride)');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestUnitUseFalsePositiveRejection;
// §6.21 leakage guard. A $64 byte that ISN'T followed by the
// `NL UnitName $00 $00 $00` anchor must NOT open a segment.
// We synthesise a CSH7-magic buffer whose entire post-header
// content is a $64 byte followed by content that violates the
// anchor (no trailing zero triple). The scanner must leave
// UnitUseSegments empty -- otherwise an incidental $64 byte in a
// proc-address payload (the scenario the §6.20 Round-3 entry
// describes) would spuriously open garbage segments.
var
  S     : TRsmScanner;
  Buf   : TBytes;
begin
  SetLength(Buf, 64);
  // CSH7 magic
  Buf[0] := $43; Buf[1] := $53; Buf[2] := $48; Buf[3] := $37;
  // Pretend $64 with name length 4 -- but the bytes AFTER the
  // (would-be) name are NOT three zeros; they are random data.
  Buf[4]  := $64;
  Buf[5]  := $04;
  Buf[6]  := Ord('F'); Buf[7] := Ord('o'); Buf[8] := Ord('o'); Buf[9] := Ord('!');
  // The trailing three bytes after the name MUST be zero to anchor;
  // we make them nonzero to test rejection.
  Buf[10] := $AB; Buf[11] := $CD; Buf[12] := $EF;
  // Fill rest with arbitrary bytes that are NOT in the ref-tag set
  // so the dispatcher just walks them away.
  for var I := 13 to High(Buf) do
    Buf[I] := Byte(I);

  S := TRsmScanner.Create;
  try
    S.LoadFromBytes(Buf);
    Assert.AreEqual<Integer>(0, S.UnitUseSegments.Count,
      'Synthetic $64 without the $00 $00 $00 anchor opened a segment ' +
      '-- the structural anchor rejection regressed.');
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.DoTestProcMarkerOwnerRefDecodes(AUse64Bit: Boolean);
// §6.22 closure pin, in the terms of Format.md §4.1 "Code size and tail".
// Behind the address slot and the code size of a proc definition stands
// the signature block
//
//   <lead: $02 Win32 | $04 Win64> <attributes: varint> <result type: varint> <owner class: varint>
//
// owner class is 0 for a plain routine and, for a method, the number its
// class has in the unit -- the number of the class's $2A entry.
//
// The block is read by its grammar, and the expected number comes from
// the per-unit type table of the same file. The pin used to take "the
// first byte $2E behind the name" for a marker: that is the second byte
// of the 2-byte result-type number of a procedure in a program with about
// 2,950 type imports. It found nothing when the fixture's import count
// moved, and it could not read a function, whose result type has another
// number.
const
  NoDefinition = High(UInt32);
var
  R         : TRsmReader;
  ProgramIdx: Integer;

  // The owner field of the first record `$28 <NL> AName` that has an
  // address slot. A forward or external reference to the same routine has
  // none (flag bits $40 / $20 clear, §4.1) and is passed over.
  function OwnerNumberByName(const AName: String): UInt32;
  var
    Flags: Byte;
    Len  : Integer;
    Match: Boolean;
    NL   : Integer;
    P, Q : NativeInt;
    S    : TRsmScanner;
    Value: UInt64;
  begin
    Result := NoDefinition;
    S := R.Scanner;
    NL := Length(AName);
    P := 0;
    while P + 2 + NL + 32 < S.Sz do
    begin
      Match := (S.ByteAt(P) = TRsmTag.PROC_TAG) and (S.ByteAt(P + 1) = NL);
      if Match then
        for var K: Integer := 1 to NL do
          if S.ByteAt(P + 1 + K) <> Byte(AName[K]) then
          begin
            Match := False;
            Break;
          end;
      Q := P + 2 + NL;
      if Match then
        Flags := S.ByteAt(Q)
      else
        Flags := 0;
      if (Flags and $60) <> 0 then
      begin
        // Payload header: 3 bytes, 4 for a nested routine, and a 4-byte
        // token when bit $80 is set.
        if (Flags and $01) <> 0 then Inc(Q, 4) else Inc(Q, 3);
        if (Flags and $80) <> 0 then Inc(Q, 4);
        // Address slot, code size.
        for var Field: Integer := 1 to 2 do
        begin
          Assert.IsTrue(RsmReadVarUInt(S.Buf, S.Sz, Q, Value, Len), AName + ': address slot / code size');
          Inc(Q, Len);
        end;
        if AUse64Bit then
          Assert.AreEqual<Byte>($04, S.ByteAt(Q), AName + ': lead byte of the signature block (Win64)')
        else
          Assert.AreEqual<Byte>($02, S.ByteAt(Q), AName + ': lead byte of the signature block (Win32)');
        Inc(Q);
        // Attributes, result type.
        for var Field: Integer := 1 to 2 do
        begin
          Assert.IsTrue(RsmReadVarUInt(S.Buf, S.Sz, Q, Value, Len), AName + ': attributes / result type');
          Inc(Q, Len);
        end;
        Assert.IsTrue(RsmReadVarUInt(S.Buf, S.Sz, Q, Value, Len), AName + ': owner class');
        Exit(UInt32(Value));
      end;
      Inc(P);
    end;
  end;

  // The number the program gives the class: the one of its $2A entry.
  function ClassNumber(const AClassName: String): UInt32;
  var
    Entry: TRsmUnitTypeEntry;
  begin
    Assert.IsTrue(R.Scanner.UnitTypes.FindTypeByName(ProgramIdx, AClassName, Entry),
      AClassName + ' has no type-registry entry in the program -- fixture missing or the per-unit type ' +
      'table regressed.');
    Result := Entry.Number;
  end;

begin
  R := TRsmReader.Create;
  try
    R.LoadFromFile(ResolveExePath(AUse64Bit));
    ProgramIdx := R.Scanner.FindSourceFileByUnitName('DebugTarget');
    Assert.IsTrue(ProgramIdx >= 0, 'the program file has no source-file record');

    // 1. Plain proc: no owner.
    Assert.AreEqual<UInt32>(0, OwnerNumberByName('TargetProcedure'),
      Format('TargetProcedure (plain proc) must have the owner 0. $%x means no record of that name ' +
             'has an address slot.', [NoDefinition]));

    // 2. Instance method on TDerived: the owner is TDerived's number (the
    // $28 PROC record and the $2A entry agree).
    Assert.AreEqual<UInt32>(ClassNumber('TDerived'), OwnerNumberByName('TDerived.TouchSelf'),
      'TDerived.TouchSelf: the owner must be the type number of TDerived.');

    // 3. A constructor (attributes of two bytes) and a function (result
    // type Integer instead of the procedure's) of one class: the blocks
    // differ in length, the owner is the same.
    Assert.AreEqual<UInt32>(ClassNumber('TPropHost'), OwnerNumberByName('TPropHost.Create'),
      'TPropHost.Create: the owner must be the type number of TPropHost.');
    Assert.AreEqual<UInt32>(ClassNumber('TPropHost'), OwnerNumberByName('TPropHost.GetCalcInt'),
      'TPropHost.GetCalcInt: the owner must be the type number of TPropHost.');

    // 4. Another class has its own number, and NOT TDerived's (leakage
    // guard -- distinct classes must not share an owner).
    Assert.AreEqual<UInt32>(ClassNumber('TStaleSelfHost'), OwnerNumberByName('TStaleSelfHost.Probe'),
      'TStaleSelfHost.Probe: the owner must be the type number of TStaleSelfHost.');
    Assert.AreNotEqual<UInt32>(OwnerNumberByName('TDerived.TouchSelf'), OwnerNumberByName('TStaleSelfHost.Probe'),
      'TStaleSelfHost.Probe and TDerived.TouchSelf must NOT have the same owner (different classes).');
  finally
    R.Free;
  end;
end;

procedure TRsmScannerTests.TestProcMarkerOwnerRefDecodes32;
begin
  DoTestProcMarkerOwnerRefDecodes(False);
end;

{$IFDEF CPUX64}
procedure TRsmScannerTests.TestProcMarkerOwnerRefDecodes64;
begin
  DoTestProcMarkerOwnerRefDecodes(True);
end;
{$ENDIF}

procedure TRsmScannerTests.DoTestProcDeclaringUnitResolves(AUse64Bit: Boolean);
// §4.18 positive pin -- see the [Test] docstring. Loads the fixture
// through the reader facade and asserts DeclaringUnitOfProcNamed
// resolves the program proc TargetProcedure to its real declaring unit
// `DebugTarget` (the program / .dpr main file), NOT the confident-wrong
// `DebugTarget.EnumGamma` the former §6.28 cursor froze on. Also guards
// that an import thunk (no Delphi declaring unit) yields the empty
// string, so the widening can't silently attribute thunks to the
// trailing program unit.
var
  R       : TRsmReader;
  Unit_   : String;
  Procs   : IList<TRsmProc>;
  I       : Integer;
  Probe   : String;
begin
  R := TRsmReader.Create;
  try
    R.LoadFromFile(ResolveExePath(AUse64Bit));
    if R.Scanner.Sz = 0 then
      Assert.Pass('RSM fixture missing -- skipped.');

    Probe := 'TargetProcedure';      // declared in DebugTarget.dpr
    Unit_ := R.DeclaringUnitOfProcNamed(Probe);

    Assert.AreEqual('DebugTarget', Unit_,
      Probe + ' must resolve to its real declaring unit DebugTarget ' +
      '(the .dpr program main file), via the $70/$65 full-path ' +
      'introducer §4.18 now accepts.');
    Assert.AreNotEqual('DebugTarget.EnumGamma', Unit_,
      'Must NOT be the trailing uses-introducer DebugTarget.EnumGamma -- ' +
      'that was the confident-wrong former §6.28 result.');

    // Leakage guard: ANY proc with SourceFileIdx < 0 (e.g. an import
    // thunk that precedes the first $70 introducer) must resolve to ''
    // -- the widening must never attribute such a proc to a unit. We
    // do not require one to exist (DebugTarget may have none); we
    // require that wherever one exists it resolves empty.
    Procs := R.Procs;
    for I := 0 to Procs.Count - 1 do
      if Procs[I].SourceFileIdx < 0 then
        Assert.AreEqual('', R.DeclaringUnitOfProc(I),
          'A proc with SourceFileIdx < 0 must resolve to the empty ' +
          'string, not be attributed to a unit.');
    // Out-of-range index must also be empty (API robustness).
    Assert.AreEqual('', R.DeclaringUnitOfProc(-1),
      'DeclaringUnitOfProc(-1) must be empty.');
    Assert.AreEqual('', R.DeclaringUnitOfProc(Procs.Count + 1000),
      'DeclaringUnitOfProc(out-of-range) must be empty.');
  finally
    R.Free;
  end;
end;

procedure TRsmScannerTests.TestProcDeclaringUnitResolves32;
begin
  DoTestProcDeclaringUnitResolves(False);
end;

procedure TRsmScannerTests.TestProcDeclaringUnitResolves64;
begin
  DoTestProcDeclaringUnitResolves(True);
end;

function TRsmScannerTests.TargetProcLineOffsets(
  out AEntryOffset: UInt32): TArray<UInt32>;
var
  Map : TMapFileParser;
  Hi  : UInt32;
  I   : Integer;
  V   : UInt32;
begin
  Result := nil;
  Map := TMapFileParser.Create(ChangeFileExt(ResolveExePath(False), '.map'));
  try
    AEntryOffset := UInt32(Map.VAFromSimpleName('TargetProcedure'));
    Assert.IsTrue(AEntryOffset <> 0,
      'TargetProcedure not found in DebugTarget.map publics');
    // The proc declared right after TargetProcedure bounds its address range
    // (source order: DeepProcedure, TargetProcedure, LocalsProcedure).
    Hi := UInt32(Map.VAFromSimpleName('LocalsProcedure'));
    Assert.IsTrue(Hi > AEntryOffset,
      'LocalsProcedure must follow TargetProcedure in .text -- bound lookup failed');
    for I := 0 to Map.LineNumbersCnt - 1 do
    begin
      V := UInt32(Map.LineNumberByIndex[I].VA);
      if (V > AEntryOffset) and (V < Hi) then
      begin
        SetLength(Result, Length(Result) + 1);
        Result[High(Result)] := V;
      end;
    end;
    Assert.IsTrue(Length(Result) >= 2,
      'expected >= 2 per-statement line offsets within TargetProcedure ' +
      '(from the .map line table)');
  finally
    Map.Free;
  end;
end;

procedure TRsmScannerTests.TestRsmProcEntryRvaNotInLineTableWireForm32;
// §6.29 narrow pin -- see the [Test] docstring in the interface. Pins
// that per-statement line RVAs are NOT stored as proc-entry address
// tokens (the line table, if present, is delta/RLE-encoded in a
// dedicated section, not a token run). Ground truth from
// DebugTarget.map (segment .text), block
// "Line numbers for DebugTarget(...DebugTarget.dpr)":
//     18 0001:000DA014   (= TargetProcedure entry)
//     19 0001:000DA01A
//     20 0001:000DA042
// These are .text segment offsets. The Win32 proc-address wire form is
// (VA shl 4) or $07 with VA = offset + $401000 (image base + .text
// RVA). We search the whole .rsm byte buffer for each encoded DWORD.
// The proc-ENTRY RVA is present (it is the $28 record's own address
// payload, $DB0147 LE = 47 01 DB 04); the two per-statement RVAs are
// absent. NOTE: these are fixture-build offsets, not .rsm file offsets;
// they are as stable as the rebuilt fixture (same class as the §6.6.1
// decoded-VA pins) and are paired with the source line numbers, which
// is the relationship being pinned. (Drifted +$10 with the §6.37
// TRttiPropHost fixture; re-pinned from DebugTarget.map line table.)
const
  TextBase = UInt32($401000);  // Win32 image base + .text RVA
var
  S          : TRsmScanner;
  EntryOffset: UInt32;
  Stmts      : TArray<UInt32>;
  SOff       : UInt32;

  function EncodedFound(AOffset: UInt32): Boolean;
  var
    DW : UInt32;
    B0, B1, B2, B3: Byte;
    P  : NativeInt;
  begin
    DW := (UInt32(AOffset + TextBase) shl 4) or $07;
    B0 := DW and $FF;
    B1 := (DW shr 8) and $FF;
    B2 := (DW shr 16) and $FF;
    B3 := (DW shr 24) and $FF;
    Result := False;
    P := 0;
    while P + 3 < S.Sz do
    begin
      if (S.ByteAt(P) = B0) and (S.ByteAt(P + 1) = B1) and
         (S.ByteAt(P + 2) = B2) and (S.ByteAt(P + 3) = B3) then
        Exit(True);
      Inc(P);
    end;
  end;

begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    if S.Sz = 0 then
      Assert.Pass('RSM fixture missing -- skipped.');

    // Entry offset + per-statement line offsets derived from the .map
    // (no hardcoded addresses -- they track fixture drift).
    Stmts := TargetProcLineOffsets(EntryOffset);

    // The proc-ENTRY RVA IS in the .rsm (the $28 record's address slot).
    Assert.IsTrue(EncodedFound(EntryOffset),
      Format('TargetProcedure entry RVA $%x must be present in the .rsm ' +
        '(it is the $28 proc record address payload).', [EntryOffset]));

    // The per-statement line RVAs are NOT stored in the proc-entry address
    // wire form. This pins a NARROW fact (§6.29): the line table, if present,
    // is NOT a run of (VA shl 4) or $07 proc-entry tokens -- it would be
    // delta/RLE-encoded in a dedicated section. Absence in THIS encoding is
    // not absence in the file. (The proc -> declaring-unit edge IS recovered;
    // see §4.18 and the sibling positive pin.)
    for SOff in Stmts do
      Assert.IsFalse(EncodedFound(SOff),
        Format('per-statement line RVA $%x must NOT appear in the proc-entry ' +
          'address wire form -- a line table is delta-encoded, not a token ' +
          'run. See §6.29.', [SOff]));
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestRoutineNameParenthesesComeInPairs;

  function Reads(const AName: AnsiString): Boolean;
  var
    Buf : TBytes;
    Name: String;
  begin
    SetLength(Buf, Length(AName) + 1);
    Buf[0] := Length(AName);
    Move(AName[1], Buf[1], Length(AName));
    Result := RsmReadRoutineName(@Buf[0], Length(Buf), 0, Name);
    if Result then
      Assert.AreEqual(String(AName), Name);
  end;

begin
  Assert.IsTrue(Reads('TPropSet<System.TypInfo.GetDynArrayProp(System.TObject,System.TypInfo.PPropInfo).TDynamicArray>.GetProc'),
    'a type argument local to a routine');
  Assert.IsTrue(Reads('TCollections.CreateList<U.CImpl.ToStr(System.string,System.string).TInfo>'), 'two parameters');
  Assert.IsTrue(Reads('TOuter<U.A(System.Integer).TX>.TInner<U.B().TY>.Run'), 'two pairs');
  Assert.IsFalse(Reads(')CExtAccessRightDefinitionIterationVisitor'), 'the length byte of a type-registry entry');
  Assert.IsFalse(Reads(')'), 'a closing parenthesis alone');
  Assert.IsFalse(Reads('('), 'an opening parenthesis alone');
  Assert.IsFalse(Reads('(nTIterator<U.T>.Clone'), 'an opening parenthesis that is not closed');
  Assert.IsFalse(Reads('TFoo.Bar)('), 'closed before it is opened');
end;

procedure TRsmScannerTests.TestLineStatementAddrAbsentInAllIntegerForms32;
// §6.29 round-2 pin -- see the [Test] docstring. Asserts no .dpr
// per-statement line address is stored in any integer-address form.
const
  TextBase = UInt32($401000);  // Win32 image base + .text RVA
var
  S          : TRsmScanner;
  EntryOffset: UInt32;
  I          : Integer;
  Stmts      : TArray<UInt32>;
  SOff       : UInt32;

  function ScanBytes(const AB: array of Byte): Boolean;
  var
    P, K  : NativeInt;
    Match : Boolean;
  begin
    Result := False;
    P := 0;
    while P + Length(AB) <= S.Sz do
    begin
      Match := True;
      for K := 0 to High(AB) do
        if S.ByteAt(P + K) <> AB[K] then
        begin
          Match := False;
          Break;
        end;
      if Match then Exit(True);
      Inc(P);
    end;
  end;

  function TokenForm(AOffset: UInt32): Boolean;
  var DW: UInt32;
  begin
    DW := (UInt32(AOffset + TextBase) shl 4) or $07;
    Result := ScanBytes([DW and $FF, (DW shr 8) and $FF,
                         (DW shr 16) and $FF, (DW shr 24) and $FF]);
  end;

  // Raw offset forms, 3 or 4 bytes wide. A single needle proves nothing in
  // a file of this size. A 3-byte one turns up by chance with
  // p = 1 - exp(-Sz / 2^24), about 37 % at 7.7 MB -- the bare "must not
  // appear" check went red when a fixture rebuild moved TargetProcedure to
  // $DB420 and the bytes 20 B4 0D happened to occur inside an unrelated
  // proc record. The 4-byte one is no better once the offset has a zero
  // byte: for the statement at $DCD00 the needle is 00 CD 0D 00, two bytes
  // between zeros, and it went red the same way. A TABLE of raw offsets,
  // however, would hold the offsets of two neighbouring source lines close
  // together and in ascending order, and that does not happen by chance:
  // require the second needle within a small window BEHIND the first.
  // (Without the order the 3-byte check went red once more: $DCD00 and
  // $DCD05 share their upper two bytes with the varint CD 0D of a symbol
  // number, and a symbol list held "05 CD 0D 0E 00 CD 0D 0C" -- two entries
  // for that symbol with their flag bytes, the larger value first.)
  function RawPairNearby(AFirst, ASecond: UInt32; AWidth: Integer): Boolean;
  const
    Window = 64;
  var
    P, Q, QEnd: NativeInt;

    function IsAt(APos: NativeInt; AValue: UInt32): Boolean;
    begin
      Result := True;
      for var K: Integer := 0 to AWidth - 1 do
        if S.ByteAt(APos + K) <> ((AValue shr (8 * K)) and $FF) then
          Exit(False);
    end;

  begin
    Result := False;
    P := 0;
    while P + AWidth <= S.Sz do
    begin
      if IsAt(P, AFirst) then
      begin
        Q := P + AWidth;
        QEnd := P + Window;
        if QEnd + AWidth > S.Sz then QEnd := S.Sz - AWidth;
        while Q <= QEnd do
        begin
          if IsAt(Q, ASecond) then
            Exit(True);
          Inc(Q);
        end;
      end;
      Inc(P);
    end;
  end;

begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(False));
    if S.Sz = 0 then
      Assert.Pass('RSM fixture missing -- skipped.');

    // Entry offset + per-statement line offsets derived from the .map line
    // table (no hardcoded addresses -- they track fixture drift).
    Stmts := TargetProcLineOffsets(EntryOffset);

    // CONTROL: the proc ENTRY appears in the `$28` record's token form.
    Assert.IsTrue(TokenForm(EntryOffset),
      Format('TargetProcedure entry $%x token must be present (its $28 ' +
        'address slot) -- finder sanity / control', [EntryOffset]));

    // Mid-statement line addresses: absent in the token form.
    for SOff in Stmts do
      Assert.IsFalse(TokenForm(SOff), Format('line offset $%x: token form present (§6.29)', [SOff]));

    // The abs-VA form is a 4-byte needle like the raw offsets below, and
    // with the same weakness: the address of the statement at $F1100 is
    // $004F2100, two bytes between zeros, and it went red by chance after
    // a fixture rebuild. A table of addresses would hold those of two
    // neighbouring lines close together and in ascending order.
    Assert.IsFalse(RawPairNearby(EntryOffset + TextBase, Stmts[0] + TextBase, 4),
      'entry and first statement address both present as abs-VA values within one window (§6.29)');
    for I := 0 to High(Stmts) - 1 do
      Assert.IsFalse(RawPairNearby(Stmts[I] + TextBase, Stmts[I + 1] + TextBase, 4),
        Format('line offsets $%x and $%x both present as abs-VA values within one window -- an address table? ' +
          '(§6.29)', [Stmts[I], Stmts[I + 1]]));

    // Raw offset forms: no two neighbouring line offsets sit close together.
    for var Width: Integer := 3 to 4 do
    begin
      Assert.IsFalse(RawPairNearby(EntryOffset, Stmts[0], Width),
        Format('entry and first statement offset both present as raw %d-byte values ' +
          'within one window -- a raw line table? (§6.29)', [Width]));
      for I := 0 to High(Stmts) - 1 do
        Assert.IsFalse(RawPairNearby(Stmts[I], Stmts[I + 1], Width),
          Format('line offsets $%x and $%x both present as raw %d-byte values ' +
            'within one window -- a raw line table? (§6.29)',
            [Stmts[I], Stmts[I + 1], Width]));
    end;
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.DoTestContainerHeaderLayout(AUse64Bit: Boolean);
// §6.29 reconnaissance pin -- see the [Test] docstring for the full
// field map. Asserts the 32-byte CSH7 header byte-exactly on both
// platforms. These are FORMAT CONSTANTS (dir offset, version) plus the
// image base the scanner already relies on, and the unit count, which is
// compared with the scanner's own source-file list; none drift on a
// fixture rebuild, so no $IFDEF gating is needed.
var
  S: TRsmScanner;

  function U32At(AOff: NativeInt): UInt32;
  begin
    Result := UInt32(S.ByteAt(AOff))             or
             (UInt32(S.ByteAt(AOff + 1)) shl 8)  or
             (UInt32(S.ByteAt(AOff + 2)) shl 16) or
             (UInt32(S.ByteAt(AOff + 3)) shl 24);
  end;

var
  ExpectedBaseLo, ExpectedBaseHi, ExpectedMachineByte: UInt32;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(AUse64Bit));
    if S.Sz = 0 then
      Assert.Pass('RSM fixture missing -- skipped.');
    Assert.IsTrue(S.Sz >= $20, 'RSM smaller than the 32-byte header');

    // +0 magic 'CSH7'
    Assert.AreEqual<Byte>(Ord('C'), S.ByteAt(0), 'magic[0]');
    Assert.AreEqual<Byte>(Ord('S'), S.ByteAt(1), 'magic[1]');
    Assert.AreEqual<Byte>(Ord('H'), S.ByteAt(2), 'magic[2]');
    Assert.AreEqual<Byte>(Ord('7'), S.ByteAt(3), 'magic[3]');

    // +4 directory offset, +8 unit count, +C version
    Assert.AreEqual<UInt32>($420, U32At($4),
      'directory offset (+4) must be $420');
    // +8 is a count, not a header size: it tracks the
    // module/unit population and increments as DebugTarget gains units
    // (observed $20 -> $21 for the §6.37 TRttiPropHost unit, $21 -> $22
    // for the §6.36 DebugTarget.IfaceProbe unit). Instead of re-pinning a
    // literal on every fixture change, assert it RELATIVELY against the
    // scanner's own discovery: +8 is the count of MODULE records, which is
    // the number of distinct source-file ($70) records -- System included
    // (while its introducer was not recorded, the count was one ahead and
    // the difference was taken for a "root module"). Both move together on
    // a unit addition, so this invariant survives fixture growth.
    Assert.AreEqual<UInt32>(UInt32(S.SourceFiles.Count), U32At($8),
      Format('header module-count (+8) = $%x must equal the scanner''s ' +
        'discovered source-file population (%d)',
        [U32At($8), S.SourceFiles.Count]));
    Assert.AreEqual<UInt32>($1, U32At($C),
      'version (+C) must be 1');

    // +10 link timestamp -- a Unix-epoch link stamp that CHANGES on
    // every fixture rebuild (the prebuild re-links DebugTarget), so we
    // assert only that the field is present and non-zero, never a
    // literal value. (Was observed as $5CC3424A on one build, $5CC372B0
    // on the next -- proof it drifts; do not pin it.)
    Assert.AreNotEqual<UInt32>(0, U32At($10),
      'link timestamp (+10) must be present (non-zero)');

    // +14 machine / flags: byte +15 is the platform-distinguishing
    // marker ($03 Win32 / $23 Win64); meaning UNCERTAIN, pinned as
    // observed so a future linker/build change surfaces here.
    if AUse64Bit then ExpectedMachineByte := $23 else ExpectedMachineByte := $03;
    Assert.AreEqual<Byte>(Byte(ExpectedMachineByte), S.ByteAt($15),
      'machine/flags marker (+15) mismatch (UNCERTAIN field)');

    // +18 image base, 8-byte LE: $00400000 Win32 / $140000000 Win64.
    if AUse64Bit then
    begin
      ExpectedBaseLo := $40000000; ExpectedBaseHi := $1;     // $140000000
    end
    else
    begin
      ExpectedBaseLo := $00400000; ExpectedBaseHi := $0;     // $00400000
    end;
    Assert.AreEqual<UInt32>(ExpectedBaseLo, U32At($18),
      'image base low DWORD (+18) mismatch vs .map base');
    Assert.AreEqual<UInt32>(ExpectedBaseHi, U32At($1C),
      'image base high DWORD (+1C) mismatch vs .map base');
  finally
    S.Free;
  end;
end;

function TModuleChainAudit.Summary: String;
begin
  Result := Format('%d units in the header, %d boundaries walked, %d of them over 64 KB, ' +
    'spans without exactly one source file: %d', [HeaderCount, Steps, Over64K, OddSpans]);
  if Broken <> '' then
    Result := Result + '; ' + Broken;
end;

/// <summary>
///   Walks the unit boundaries of a symbol file. The four bytes at +$14 of
///   the file header stand again in front of every unit but the first,
///   behind the byte $61 that closes the unit before it, and are followed
///   by a 32-bit size: the distance to the next boundary, or for the last
///   unit to the last byte of the file. The walk starts at the first such
///   boundary behind the header and follows the sizes. It also counts the
///   source-file records of the scanner per span, the span in front of
///   the first boundary included.
/// </summary>
function AuditModuleChain(AScanner: TRsmScanner): TModuleChainAudit;
var
  Counts: TArray<Integer>;
  L, M  : Integer;
  Lead  : UInt32;
  Off   : NativeInt;
  P     : NativeInt;
  R     : Integer;
  Size  : UInt32;

  function IsBoundary(AOff: NativeInt): Boolean;
  begin
    Result := (AOff + 9 < AScanner.Sz) and (AScanner.ByteAt(AOff) = $61) and (AScanner.DwordAt(AOff + 1) = Lead);
  end;

begin
  Result := Default(TModuleChainAudit);
  Result.EndPos := -1;
  if AScanner.Sz < $30 then
  begin
    Result.Broken := 'the file is shorter than its header';
    Exit;
  end;
  Result.HeaderCount := AScanner.DwordAt($8);
  Lead := AScanner.DwordAt($14);
  P := $20;
  while (P + 9 < AScanner.Sz) and not IsBoundary(P) do
    Inc(P);
  if not IsBoundary(P) then
  begin
    Result.Broken := 'no unit boundary behind the header';
    Exit;
  end;
  while P < AScanner.Sz - 1 do
  begin
    if not IsBoundary(P) then
    begin
      Result.Broken := Format('no boundary at $%x after %d steps', [P, Result.Steps]);
      Break;
    end;
    Size := AScanner.DwordAt(P + 5);
    if (Size <= 9) or (NativeInt(Size) > AScanner.Sz - 1 - P) then
    begin
      Result.Broken := Format('the size %u at $%x leads out of the file', [Size, P]);
      Break;
    end;
    if Result.Steps = Length(Result.Boundaries) then
      SetLength(Result.Boundaries, Result.Steps * 2 + 64);
    Result.Boundaries[Result.Steps] := P;
    Inc(Result.Steps);
    if Size >= $10000 then
      Inc(Result.Over64K);
    Inc(P, Size);
  end;
  SetLength(Result.Boundaries, Result.Steps);
  Result.EndPos := P;

  SetLength(Counts, Result.Steps + 1);
  for var I: Integer := 0 to AScanner.SourceFiles.Count - 1 do
  begin
    Off := NativeInt(AScanner.SourceFiles[I].StartOffset);
    L := 0;
    R := Result.Steps;
    while L < R do
    begin
      M := (L + R) shr 1;
      if Result.Boundaries[M] <= Off then
        L := M + 1
      else
        R := M;
    end;
    Inc(Counts[L]);
  end;
  for var I: Integer := 0 to High(Counts) do
    if Counts[I] <> 1 then
    begin
      Inc(Result.OddSpans);
      if Result.FirstOddSpan = '' then
        Result.FirstOddSpan := Format('span %d holds %d source-file records', [I, Counts[I]]);
    end;
end;

/// <summary>
///   The unit boundaries of the fixture (DPT.Rsm.Format.md, per-unit
///   module record). The header bytes +$14..+$17 are $4D, the platform
///   byte ($03 Win32, $23 Win64), $00 and the version of the compiler
///   that built the file (37 = $25 for Delphi 13; the files of the large
///   corpus, built with Delphi 12, have $24). Walking the sizes from the
///   first boundary takes one step per unit behind the first and ends on
///   the last byte of the file, a $61. The size is one 32-bit number:
///   the fixture has units over 64 KB, whose upper half an earlier
///   reading took for a separate field and whose chain it therefore saw
///   break. Every span holds exactly one source-file record, and the
///   program's own units lie in the spans of the boundaries behind which
///   their file names stand.
/// </summary>
procedure TRsmScannerTests.DoTestModuleRecordChain(AUse64Bit: Boolean);
const
  Names: array[0..4] of String = (
    'DebugTarget.EnumAlpha.pas', 'DebugTarget.EnumBeta.pas',
    'DebugTarget.EnumGamma.pas', 'DebugTarget.GenericInstances.pas',
    'DebugTarget.dpr');
var
  Audit   : TModuleChainAudit;
  Found   : Boolean;
  PlatByte: Byte;
  S       : TRsmScanner;
  Span    : Integer;
begin
  S := TRsmScanner.Create;
  try
    S.LoadFromFile(ResolveExePath(AUse64Bit));
    if S.Sz = 0 then
      Assert.Pass('RSM fixture missing -- skipped.');

    if AUse64Bit then PlatByte := $23 else PlatByte := $03;
    Assert.AreEqual<Byte>($4D, S.ByteAt($14), 'header +$14');
    Assert.AreEqual<Byte>(PlatByte, S.ByteAt($15), 'header +$15, the platform byte');
    Assert.AreEqual<Byte>($00, S.ByteAt($16), 'header +$16');
    Assert.AreEqual<Byte>(Byte(Trunc(CompilerVersion)), S.ByteAt($17),
      'header +$17, the version of the compiler that built the fixture');

    Audit := AuditModuleChain(S);
    Writeln(Format('  [%s] %s', [IfThen(AUse64Bit, 'Win64', 'Win32'), Audit.Summary]));
    Assert.AreEqual('', Audit.Broken, 'the walk over the unit boundaries');
    Assert.AreEqual<UInt32>(UInt32(S.SourceFiles.Count), Audit.HeaderCount, 'units in the header');
    Assert.AreEqual<Integer>(Integer(Audit.HeaderCount) - 1, Audit.Steps,
      'one boundary per unit behind the first');
    Assert.AreEqual<NativeInt>(S.Sz - 1, Audit.EndPos, 'the walk ends on the last byte of the file');
    Assert.AreEqual<Byte>($61, S.ByteAt(S.Sz - 1), 'the last byte of the file closes the last unit');
    Assert.IsTrue(Audit.Over64K > 0, 'the fixture has no unit over 64 KB');
    Assert.AreEqual<Integer>(0, Audit.OddSpans, 'spans without exactly one source file: ' + Audit.FirstOddSpan);

    // Every source file of the program lies in the span whose boundary
    // has the file name right behind it.
    for var Name: String in Names do
    begin
      Found := False;
      for var I: Integer := 0 to S.SourceFiles.Count - 1 do
      begin
        if not SameText(ExtractFileName(S.SourceFiles[I].SourceFile), Name) then Continue;
        Found := True;
        Span := -1;
        for var B: Integer := 0 to Audit.Steps - 1 do
          if Audit.Boundaries[B] <= NativeInt(S.SourceFiles[I].StartOffset) then
            Span := B;
        Assert.IsTrue(Span >= 0, Name + ' lies in front of the first boundary');
        Assert.IsTrue(NativeInt(S.SourceFiles[I].StartOffset) - Audit.Boundaries[Span] < $100,
          Format('%s starts %d bytes behind its boundary',
            [Name, NativeInt(S.SourceFiles[I].StartOffset) - Audit.Boundaries[Span]]));
      end;
      Assert.IsTrue(Found, 'no source file ' + Name);
    end;
  finally
    S.Free;
  end;
end;

procedure TRsmScannerTests.TestModuleRecordChain32;
begin
  DoTestModuleRecordChain(False);
end;

procedure TRsmScannerTests.TestModuleRecordChain64;
begin
  DoTestModuleRecordChain(True);
end;

procedure TRsmScannerTests.TestContainerHeaderLayout32;
begin
  DoTestContainerHeaderLayout(False);
end;

procedure TRsmScannerTests.TestContainerHeaderLayout64;
begin
  DoTestContainerHeaderLayout(True);
end;

initialization
  TDUnitX.RegisterTestFixture(TRsmScannerTests);

end.
