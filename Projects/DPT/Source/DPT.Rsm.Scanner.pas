// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.Scanner;

// Byte-stream scanner for the RSM (CSH7) symbol container. This unit
// owns:
//   * The TMemoryMap lifecycle (so the buffer remains live as long
//     as the scanner exists -- post-process in DPT.Rsm.Reader walks
//     the same bytes after the scan loop returns).
//   * The byte-stream helpers (ByteAt, DwordAt, ReadIdentifier,
//     IsPrintableAscii, IsValidFieldTypeinfoPrefix). These are
//     exposed publicly so the reader's post-process passes can
//     reuse them without copy-pasting.
//   * The four scan-phase methods that walk the buffer top-to-bottom:
//       1. ScanSymbolStream      -- procs, locals, params, globals,
//                                   enum-constant records, type-
//                                   registry entries.
//       2. RecomputeProcSizes    -- derive each proc's Size from the
//                                   gap to the next proc.
//       3. DiscoverAndParseAllStructs -- class + record definitions
//                                   with their member fields.
// The scanner populates a collection of mORMot IList<T> /
// IKeyValue<K,V> containers, exposed as read-write properties so the
// reader can hand them through to lookup callers and run further
// post-process that may set additional fields (e.g. ParentName).

interface

uses

  System.SysUtils,

  mormot.core.collections,
  mormot.core.os,

  DPT.Rsm.Model,
  DPT.Rsm.BufferIO,
  DPT.Rsm.EnumDecoder,
  DPT.Rsm.StructDiscoverer,
  DPT.Rsm.TypeDefs,
  DPT.Rsm.UnitTypes;

type

  /// <summary>
  ///   The body of a parameter / local / unit-level variable record
  ///   (<c>$20</c> .. <c>$23</c>, <c>$27</c>) behind its name, as
  ///   <c>TRsmScanner.ReadSubRecord</c> reads it. See DPT.Rsm.Format.md
  ///   §4.2 "Sub-record grammar".
  /// </summary>
  TRsmSubRecord = record
    /// The form field, see <c>TRsmLocalForm</c>.
    Form         : Word;
    /// Declared in a nested block (an inline variable) or a temporary of
    /// the compiler: the record has <c>n = 1</c>.
    IsBlockScoped: Boolean;
    /// The raw little-endian bytes of the type-index varint.
    TypeIdx      : UInt32;
    /// A frame offset, a register number or a static address, depending
    /// on the form.
    Location     : Int64;
    /// Byte length of the location varint.
    LocationLen  : Integer;
    /// First byte behind the record.
    EndPos       : NativeInt;
    /// True when the location is in memory.
    function InMemory: Boolean; inline;
    /// True when the location is a register number.
    function InRegister: Boolean; inline;
    /// True when the location is the address of a unit-level variable
    /// and not a frame offset: a memory form whose location needs four
    /// bytes or more. A frame offset that long would be a megabyte away.
    function HasStaticAddress: Boolean; inline;
  end;

  /// <summary>
  ///   Owns the raw RSM byte buffer and the collections that the
  ///   scan phases populate. After <see cref="LoadFromFile"/> or
  ///   <see cref="LoadFromBuffer"/> returns, the buffer is still
  ///   alive (the memory map is held by the scanner) and the
  ///   collections are filled with the per-tag scan output; the
  ///   reader runs its own post-process on this data.
  /// </summary>
  TRsmScanner = class
  private
    FBuf         : PByte;
    FSz          : NativeInt;
    FMapping     : TMemoryMap;
    FOwnsMapping : Boolean;
    FProcs       : IList<TRsmProc>;
    FClasses     : IList<TRsmClassInfo>;
    /// Case-insensitive name -> FProcs/FClasses index. Built during
    /// the scan so the inner loops collapse from O(N) per lookup to
    /// O(1) (and the outer scan from O(N^2) to O(N)).
    FProcByName  : IKeyValue<String, Integer>;
    FClassByName : IKeyValue<String, Integer>;
    /// Module-level variables: name -> RSM 2-byte type id.
    FGlobalByName: IKeyValue<String, UInt32>;
    /// Module-level variables: name -> file offset of the $20/$27
    /// record. The reader's proximity-based record-type resolver
    /// joins records against this to find the right type when the
    /// encoded type id is unreliable.
    FGlobalFileOffset: IKeyValue<String, NativeInt>;
    /// Module-level variables: name -> 32-bit decoded VA recovered
    /// from the 4-byte slot that follows the type id in $27 and $20
    /// (module-global form) records. The slot's wire encoding is
    /// (Value shl 4) or $07 -- same scheme as the $28 PROC Win32
    /// address. The Value's platform-specific meaning:
    /// * **Win32**: absolute VA (image base $00400000 already
    ///   included; RVA-from-image-base = Value - $00400000).
    /// * **Win64**: RVA relative to the image base ($140000000 by
    ///   convention); absolute VA = $140000000 + Value.
    /// Only populated when the slot's low nibble is the expected
    /// $07 tag; absent for records where the VA cannot be
    /// recovered.
    FGlobalVa        : IKeyValue<String, UInt32>;
    /// Case-insensitive variable name -> FSourceFiles index of the unit
    /// whose numbering the variable's type index uses (the unit the
    /// record stands in), or -1. See <c>TRsmReader.ResolveGlobalTypeIndex</c>.
    FGlobalSourceFileIdx: IKeyValue<String, Integer>;
    /// The variables declared at unit level, in stream order, and for each
    /// lower-case name the index of the last one of that name (the earlier
    /// ones follow through <c>TRsmUnitVariable.PrevSameName</c>). Unlike
    /// the by-name maps above, no local of a routine is in here and no
    /// declaration replaces another.
    FUnitVariables     : IList<TRsmUnitVariable>;
    FUnitVariableByName: IKeyValue<String, Integer>;
    /// The typed constants local to a routine whose proc record has not
    /// been read yet (the constants stand in front of it): the number
    /// their trailer gives for the routine -> index into FUnitVariables of
    /// the first constant that names it. The numbers count within a unit,
    /// so the map is emptied at every unit.
    FPendingRoutineConsts: IKeyValue<UInt32, Integer>;
    /// §6.21 cross-unit symbol-import segments, in scan order.
    /// Populated by HandleUnitUseIntroRecord on each $64-prefixed
    /// segment that matches the structural anchor (`$64 NL UnitName
    /// $00 $00 $00`). Each segment's Refs are the consecutive
    /// $66/$67/$70 entries that follow up to the next $63 SCOPE_END
    /// (or the first byte that's not in {$66,$67,$70,$63}).
    FUnitUseSegments : IList<TRsmUnitUseSegment>;
    /// §4.17 source-file records (`$70 <SourceFile>` introducers), one
    /// per distinct importing unit. Each `$64` segment's
    /// `SourceFileIdx` indexes into this list, so the importing unit's
    /// name is stored ONCE here rather than copied per segment.
    /// Populated by `HandleSourceFileIntroRecord`.
    FSourceFiles     : IList<TRsmSourceFile>;
    /// The types, ordinal constants and enumeration definitions of each
    /// unit under the unit's own type numbers; see DPT.Rsm.UnitTypes.
    FUnitTypes       : TRsmUnitTypes;
    /// Reads the attribute record behind the record of a parameter or
    /// local (SkipAttributeRecord).
    FTrailerWalker   : TRsmTypeDefWalker;
    /// Number of type imports of the unit the scan is in, and whether its
    /// import block was read to the end -- a type number above the count
    /// is then one of the unit's own types. Follows FCurrentSourceFileIdx.
    FCurImportCount    : UInt32;
    FCurImportsComplete: Boolean;
    /// The source file of the program or package itself (the .dpr / .dpk
    /// introducer), -1 when the stream has none.
    FProgramSourceFileIdx: Integer;
    /// Dedup index (lower(UnitName) -> FSourceFiles index) so a `$70`
    /// introducer that recurs for the same unit reuses its entry
    /// instead of appending a duplicate.
    FSourceFileByName: IKeyValue<String, Integer>;
    /// Scan-loop state: the FSourceFiles index of the most recent
    /// `$70` introducer, stamped onto the `$64` segments that follow.
    /// Reset to -1 at the start of each scan.
    FCurrentSourceFileIdx: Integer;
    /// True when the loaded fixture targets x64 (PE Machine field
    /// `$8664`). Detected in `LoadFromFile` by reading the .exe's PE
    /// header; defaults to False (Win32) when only `LoadFromBytes`
    /// or `LoadFromBuffer` is used and no .exe is available to
    /// inspect. Consumed by `DecodeProcAddrPayload` to choose the
    /// correct subtraction constant for the `$A0` sub-form (Win32
    /// subtracts `$401000` = image base + .text RVA; Win64
    /// subtracts only `$1000` = .text RVA, since the Win64 image
    /// base `$140000000` sits in VA bits 32-39 which the 4-byte
    /// encoded slot doesn't carry). See §6.2 in DPT.Rsm.Format.md.
    FIs64Bit         : Boolean;
    /// Owns the enum-related lookup tables and the cross-unit
    /// pending-buffer state machine. Pulled out of TRsmScanner so
    /// the $25/$03/$2A handling lives in one place; the scanner
    /// still does the byte-level format parsing and forwards
    /// parsed data via FEnumDecoder.Record* method calls.
    FEnumDecoder     : TRsmEnumDecoder;
    /// Owns the class / record discovery pass (Win32 / Win64
    /// trailer detection, $0E record sentinel, backward / forward
    /// field walkers). The scanner constructs it with the shared
    /// FClasses / FClassByName containers and runs it from
    /// LoadFromBuffer after ScanSymbolStream + RecomputeProcSizes.
    FStructDiscoverer: TRsmStructDiscoverer;
    /// Finds the type definitions of each unit and reads one on demand
    /// (ScanTypeDefinitions, ReadTypeDef).
    FTypeDefScanner  : TRsmTypeDefScanner;
    FOnPhase     : TProc<String>;
    /// Scan-loop state, valid only for the duration of
    /// <see cref="ScanSymbolStream"/>. Held as fields so the per-tag
    /// handler methods below can share them without bloated var-
    /// parameter lists.
    FScanInProc            : Boolean;
    FScanSeenLocalSinceProc: Boolean;
    FScanRegParam          : Integer;
    /// Win64: the position of the first parameter record of the open
    /// proc: 1 in a nested routine, whose caller passes the frame of the
    /// routine around it first, else 0. See HandleParamRecord.
    FScanFirstParam        : Integer;
    /// FProcs index the open proc scope collects its `$20` / `$21` /
    /// `$22` records into, or -1 for a parse-and-discard scope (a
    /// repeated reference record whose re-emitted parameters belong to
    /// no new proc). NOT simply "the last proc added": a definition
    /// record that promotes an earlier reference entry re-opens the
    /// scope on that older index. See §4.1 "Duplicate-name handling".
    FScanProcIdx           : Integer;
    /// Index of the additional same-named procs ("twins": overloads,
    /// same-named nested routines, same-named routines of different
    /// units), keyed by <c>lower(name) + '#' + hex(SegmentOffset)</c>.
    /// FProcByName keeps pointing at the first routine of a name; this
    /// map only stops a repeated definition record from adding the
    /// same twin twice.
    FProcTwinByKey         : IKeyValue<String, Integer>;
    function  GetEnumConstNames: IKeyValue<String, String>;
    function  GetEnumTypeIds: IKeyValue<UInt32, Boolean>;
    function  GetCrossUnitEnumIds: IKeyValue<UInt32, Boolean>;
    function  GetEnumAliasesByPrimary: IKeyValue<UInt32, IList<UInt32>>;
    function  GetEnumDefs: IList<TRsmEnumDef>;
    procedure ReportPhase(const APhase: String); inline;
    function  DecodeProcAddrPayload(AStartOff: NativeInt): NativeUInt;
    procedure DecodeProcSignature(AStartOff: NativeInt; var AProc: TRsmProc);
    function  ProcAddrSlotOffset(AStartOff: NativeInt): NativeInt;
    function  IsProcPayloadHeaderAt(AOffset: NativeInt): Boolean;
    function  AddProc(const AName: String; ARecordPos: NativeInt;
      ASegmentOffset: NativeUInt; AReferenceOnly: Boolean): Integer;
    procedure BeginProcScope(AProcIdx: Integer);
    procedure AddLocalToScope(const ALocal: TRsmLocal);
    function  HandleProcRecord(var P: NativeInt): Boolean;
    function  ReadSubRecord(ABodyPos: NativeInt; out ARecord: TRsmSubRecord): Boolean;
    function  ReadNamedSubRecord(P: NativeInt; out AName: String;
      out ARecord: TRsmSubRecord): Boolean;
    function  IsStackPassedParam(const ARecord: TRsmSubRecord): Boolean;
    procedure PlaceWin64ResultPointer;
    procedure PublishUnitVariable(const AName: String; ARecordPos: NativeInt;
      const ARecord: TRsmSubRecord; AOwnerNumber: UInt32 = 0);
    function  ReadDeclaredInsideTrailer(APos: NativeInt; out AOwnerNumber: UInt32): Boolean;
    procedure ClaimRoutineConstants(AProcRecordPos: NativeInt; AProcIdx: Integer);
    function  HandleParamRecord(var P: NativeInt): Boolean;
    function  HandleLocalRecord(var P: NativeInt): Boolean;
    function  HandleModuleGlobalLocalTagRecord(var P: NativeInt): Boolean;
    function  HandleGlobalPrimRecord(var P: NativeInt): Boolean;
    function  HandleEnumConstantRecord(var P: NativeInt): Boolean;
    procedure HandleEnumDefRecord(P: NativeInt);
    procedure HandleEnumTypeDefRecord(P: NativeInt);
    procedure PublishProgramEnums;
    procedure HandleTypeRegistryRecord(P: NativeInt);
    procedure HandleUnitTypeEntry(P: NativeInt);
    function  HandleUnitUseIntroRecord(var P: NativeInt): Boolean;
    function  HandleSourceFileIntroRecord(var P: NativeInt): Boolean;
    procedure CollectTypeImports(ABlockPos: NativeInt;
      out AOffsets, ASegments: TArray<NativeUInt>; out AComplete: Boolean);
    function  WalkImportBlock(ABlockPos: NativeInt; const AFindSymbol: RawByteString;
      out AOffsets, ASegments: TArray<NativeUInt>; out AComplete: Boolean;
      AFindNumber: UInt32; out AFoundPos: NativeInt): NativeInt;
    function  SkipAttributeRecord(APos: NativeInt): NativeInt;
    function  SkipMemberTrailer(APos: NativeInt): NativeInt;
    procedure ScanSymbolStream;
    procedure ScanTypeDefinitions;
  public
    constructor Create;
    destructor Destroy; override;

    /// <summary>
    ///   Optional progress callback fired by LoadFromBuffer at each
    ///   major parsing phase. Lets callers surface what the parser
    ///   is doing on very large RSM files, where a single phase can
    ///   run for many seconds and otherwise looks indistinguishable
    ///   from a hang.
    /// </summary>
    property OnPhase: TProc<String> read FOnPhase write FOnPhase;

    procedure LoadFromFile(const AExePath: String);
    procedure LoadFromBytes(const ABytes: TBytes);
    procedure LoadFromBuffer(ABuf: PByte; ASize: NativeInt);

    function Win64HomeSlotPosition(const ALocal: TRsmLocal): Integer;
    function ReadTypeDef(ASourceFileIdx: Integer; ANumber: UInt32; out ADef: TRsmTypeDef): Boolean;
    function ReadTypeDefMembers(ASourceFileIdx: Integer; ANumber: UInt32; out ADef: TRsmTypeDef;
      out AMembers: TArray<TRsmTypeDefMember>): Boolean;
    function TypeDefMemberName(const AMember: TRsmTypeDefMember): String;
    function TypeDefSizeOf(ASourceFileIdx: Integer; ANumber: UInt32; out ASize: UInt64): Boolean;
    function TypeDefTagOf(ASourceFileIdx: Integer; ANumber: UInt32): Byte;
    /// Units whose type definitions were looked for, and found.
    property TypeDefScanner: TRsmTypeDefScanner read FTypeDefScanner;

    /// <summary>
    ///   Recompute the Size field of every proc as the gap to the
    ///   next proc by SegmentOffset. Run automatically from
    ///   LoadFromBuffer; also exposed publicly because callers may
    ///   patch each proc's SegmentOffset from a side channel
    ///   (e.g. the .map file) and then invoke this method to
    ///   refresh sizes.
    /// </summary>
    procedure RecomputeProcSizes;

    /// <summary>
    ///   Length-prefixed identifier reader. Returns False when the
    ///   length is implausible for a Delphi identifier or any byte
    ///   in the run is not an identifier character.
    /// </summary>
    function ReadIdentifier(AOffset: NativeInt; out AName: String): Boolean;
    /// <summary>
    ///   Single byte at the given offset within the loaded buffer.
    ///   No bounds check (callers verify offset).
    /// </summary>
    function ByteAt(AOffset: NativeInt): Byte; inline;
    /// <summary>
    ///   Little-endian DWORD at the given offset within the loaded
    ///   buffer. No bounds check.
    /// </summary>
    function DwordAt(AOffset: NativeInt): UInt32; inline;
    /// <summary>
    ///   True when the 4 bytes at <c>AOffset</c> equal <c>AB0..AB3</c> in
    ///   stream order — one 32-bit load, but the call spells out the
    ///   expected anchor bytes (self-documenting). See RsmDwordAtEquals.
    /// </summary>
    function DwordAtEquals(AOffset: NativeInt;
      AB0, AB1, AB2, AB3: Byte): Boolean; inline;
    /// <summary>
    ///   True for bytes that may appear in an RSM identifier (digits,
    ///   ASCII letters, plus the qualified-name / generic / linker-
    ///   alias punctuation: '.', '_', '$', '@', '&lt;', '&gt;', ',').
    /// </summary>
    function IsPrintableAscii(AB: Byte): Boolean; inline;
    /// <summary>
    ///   Validates the 6 bytes that follow a record-field's name.
    ///   Anchors the field-walker on structural shape rather than the
    ///   field name's first character, so records whose fields don't
    ///   use the F-prefix convention parse correctly.
    /// </summary>
    function IsValidFieldTypeinfoPrefix(AOffset: NativeInt): Boolean;

    /// Loaded buffer base pointer. Lives until the next LoadFrom*
    /// call or the scanner's destruction.
    property Buf: PByte read FBuf;
    /// Loaded buffer size in bytes.
    property Sz : NativeInt read FSz;
    /// Architecture flag (see <see cref="FIs64Bit"/>). Public so the
    /// reader and tests can confirm the right decoder path was
    /// selected, and writable for a stream that comes without an
    /// executable to take it from (LoadFromBytes, LoadFromBuffer): set
    /// it before loading.
    property Is64Bit: Boolean read FIs64Bit write FIs64Bit;

    property Procs              : IList<TRsmProc> read FProcs;
    property Classes            : IList<TRsmClassInfo> read FClasses;
    property ProcByName         : IKeyValue<String, Integer> read FProcByName;
    /// <summary>
    ///   Index of the proc named <c>AName</c> whose code starts at
    ///   <c>ASegmentOffset</c> -- the name's index owner or one of its
    ///   same-named twins (overloads, same-named nested routines,
    ///   same-named routines of other units). -1 when no proc of that
    ///   name starts there.
    /// </summary>
    function FindProcByNameAt(const AName: String;
      ASegmentOffset: NativeUInt): Integer;
    property ClassByName        : IKeyValue<String, Integer> read FClassByName;
    property GlobalByName       : IKeyValue<String, UInt32> read FGlobalByName;
    property GlobalFileOffset   : IKeyValue<String, NativeInt> read FGlobalFileOffset;
    property GlobalVa           : IKeyValue<String, UInt32> read FGlobalVa;
    property GlobalSourceFileIdx: IKeyValue<String, Integer> read FGlobalSourceFileIdx;
    /// The variables declared at unit level, in stream order.
    property UnitVariables      : IList<TRsmUnitVariable> read FUnitVariables;
    function LastUnitVariableNamed(const AName: String): Integer;
    function SymbolImportUnit(ASourceFileIdx: Integer; const ASymbolName: String): String;
    function ImportedDeclaration(ASourceFileIdx: Integer; ANumber: UInt32; out ATag: Byte;
      out AName, AUnitName: String): Boolean;
    /// §6.21 cross-unit symbol-import segments. See
    /// <c>FUnitUseSegments</c> for the per-segment shape.
    property UnitUseSegments    : IList<TRsmUnitUseSegment> read FUnitUseSegments;
    /// §4.17 source-file (`$70`) records, one per distinct importing
    /// unit. A `$64` segment's `SourceFileIdx` indexes into this list.
    property SourceFiles        : IList<TRsmSourceFile> read FSourceFiles;
    /// <summary>
    ///   Name carried by the type-import entry (<c>$66</c> / <c>$6E</c>)
    ///   at the given stream offset, as listed in
    ///   <c>TRsmSourceFile.TypeImportOffsets</c>. Empty when the offset
    ///   does not hold a readable name.
    /// </summary>
    function TypeImportName(AEntryPos: NativeUInt): String;
    function TypeImportToken(AEntryPos: NativeUInt; out AToken: UInt32): Boolean;
    function FindSourceFileByUnitName(const AUnitName: String): Integer;
    function FindSourceFileAt(AOffset: NativeUInt): Integer;
    property UnitTypes          : TRsmUnitTypes read FUnitTypes;
    property EnumConstNames     : IKeyValue<String, String> read GetEnumConstNames;
    property EnumTypeIds        : IKeyValue<UInt32, Boolean> read GetEnumTypeIds;
    property CrossUnitEnumIds   : IKeyValue<UInt32, Boolean> read GetCrossUnitEnumIds;
    property EnumAliasesByPrimary: IKeyValue<UInt32, IList<UInt32>> read GetEnumAliasesByPrimary;
    property EnumDefs            : IList<TRsmEnumDef> read GetEnumDefs;
  end;

implementation

uses

  System.Classes,

  mormot.core.base,

  DPT.Identifiers;

function CompareProcBySegmentOffset(const A, B): Integer;
var
  Sa, Sb: NativeUInt;
begin
  Sa := TRsmProc(A).SegmentOffset;
  Sb := TRsmProc(B).SegmentOffset;
  Result := Ord(Sa > Sb) - Ord(Sa < Sb);
end;

{ TRsmScanner }

constructor TRsmScanner.Create;
begin
  inherited Create;
  FProcs            := Collections.NewPlainList<TRsmProc>;
  FClasses          := Collections.NewPlainList<TRsmClassInfo>;
  FProcByName       := Collections.NewPlainKeyValue<String, Integer>;
  FProcTwinByKey    := Collections.NewPlainKeyValue<String, Integer>;
  FClassByName      := Collections.NewPlainKeyValue<String, Integer>;
  FGlobalByName     := Collections.NewPlainKeyValue<String, UInt32>;
  FGlobalFileOffset := Collections.NewPlainKeyValue<String, NativeInt>;
  FGlobalVa         := Collections.NewPlainKeyValue<String, UInt32>;
  FGlobalSourceFileIdx := Collections.NewPlainKeyValue<String, Integer>;
  FUnitVariables    := Collections.NewPlainList<TRsmUnitVariable>;
  FUnitVariableByName := Collections.NewPlainKeyValue<String, Integer>;
  FPendingRoutineConsts := Collections.NewPlainKeyValue<UInt32, Integer>;
  FUnitUseSegments  := Collections.NewPlainList<TRsmUnitUseSegment>;
  FSourceFiles      := Collections.NewPlainList<TRsmSourceFile>;
  FSourceFileByName := Collections.NewPlainKeyValue<String, Integer>;
  FEnumDecoder      := TRsmEnumDecoder.Create;
  FUnitTypes        := TRsmUnitTypes.Create;
  FTypeDefScanner   := TRsmTypeDefScanner.Create(FUnitTypes);
  FTrailerWalker    := TRsmTypeDefWalker.Create;
  FStructDiscoverer := TRsmStructDiscoverer.Create(FClasses, FClassByName);
end;

destructor TRsmScanner.Destroy;
begin
  if FOwnsMapping then
    FMapping.UnMap;
  FStructDiscoverer.Free;
  FTrailerWalker.Free;
  FTypeDefScanner.Free;
  FUnitTypes.Free;
  FEnumDecoder.Free;
  inherited;
end;

function TRsmScanner.GetEnumConstNames: IKeyValue<String, String>;
begin
  Result := FEnumDecoder.EnumConstNames;
end;

function TRsmScanner.GetEnumTypeIds: IKeyValue<UInt32, Boolean>;
begin
  Result := FEnumDecoder.EnumTypeIds;
end;

function TRsmScanner.GetCrossUnitEnumIds: IKeyValue<UInt32, Boolean>;
begin
  Result := FEnumDecoder.CrossUnitEnumIds;
end;

function TRsmScanner.GetEnumAliasesByPrimary: IKeyValue<UInt32, IList<UInt32>>;
begin
  Result := FEnumDecoder.EnumAliasesByPrimary;
end;

function TRsmScanner.GetEnumDefs: IList<TRsmEnumDef>;
begin
  Result := FEnumDecoder.EnumDefs;
end;

procedure TRsmScanner.ReportPhase(const APhase: String);
begin
  if Assigned(FOnPhase) then
    FOnPhase(APhase);
end;

function TRsmScanner.ByteAt(AOffset: NativeInt): Byte;
begin
  Result := RsmByteAt(FBuf, AOffset);
end;

function TRsmScanner.DwordAt(AOffset: NativeInt): UInt32;
begin
  Result := RsmDwordAt(FBuf, AOffset);
end;

function TRsmScanner.DwordAtEquals(AOffset: NativeInt;
  AB0, AB1, AB2, AB3: Byte): Boolean;
begin
  Result := RsmDwordAtEquals(FBuf, AOffset, AB0, AB1, AB2, AB3);
end;

function TRsmScanner.IsPrintableAscii(AB: Byte): Boolean;
begin
  Result := RsmIsPrintableAscii(AB);
end;

function TRsmScanner.ReadIdentifier(AOffset: NativeInt; out AName: String): Boolean;
begin
  Result := RsmReadIdentifier(FBuf, FSz, AOffset, AName);
end;

function TRsmScanner.FindProcByNameAt(const AName: String;
  ASegmentOffset: NativeUInt): Integer;
var
  Key: String;
begin
  Key := IdentifierKey(AName);
  if FProcByName.TryGetValue(Key, Result) and
     (FProcs[Result].SegmentOffset = ASegmentOffset) then
    Exit;
  if (ASegmentOffset <> 0) and
     FProcTwinByKey.TryGetValue(Key + '#' + IntToHex(UInt64(ASegmentOffset), 1), Result) and
     (FProcs[Result].SegmentOffset = ASegmentOffset) then
    Exit;
  Result := -1;
end;

function TRsmScanner.IsValidFieldTypeinfoPrefix(AOffset: NativeInt): Boolean;
begin
  Result := RsmIsValidFieldTypeinfoPrefix(FBuf, FSz, AOffset);
end;

/// <summary>
///   Reads the PE header's COFF Machine field to distinguish Win32
///   ($014C = IMAGE_FILE_MACHINE_I386) from Win64 ($8664 =
///   IMAGE_FILE_MACHINE_AMD64). Returns False on any IO error or when
///   the file isn't a recognisable PE -- callers treat that as "assume
///   Win32", which matches the historical decoder behaviour.
/// </summary>
function DetectIs64BitExe(const AExePath: String): Boolean;
var
  Stream  : TFileStream;
  PEOffset: UInt32;
  Machine : UInt16;
begin
  Result := False;
  if not FileExists(AExePath) then Exit;
  try
    Stream := TFileStream.Create(AExePath,
      fmOpenRead or fmShareDenyNone);
    try
      if Stream.Size < $40 then Exit;
      Stream.Position := $3C;
      if Stream.Read(PEOffset, 4) <> 4 then Exit;
      if Int64(PEOffset) + 6 >= Stream.Size then Exit;
      // PE signature is 4 bytes "PE\0\0", Machine sits at PE+4.
      Stream.Position := PEOffset + 4;
      if Stream.Read(Machine, 2) <> 2 then Exit;
      Result := Machine = $8664;
    finally
      Stream.Free;
    end;
  except
    // IO failures fall through to Result := False -- the historical
    // decoder treats every unknown binary as Win32.
  end;
end;

procedure TRsmScanner.LoadFromFile(const AExePath: String);
var
  RsmPath: String;
begin
  if FOwnsMapping then
  begin
    FMapping.UnMap;
    FOwnsMapping := False;
  end;
  // Detect arch from the .exe BEFORE the .rsm load so the proc-
  // address decoder picks the right $A0-form subtraction constant
  // (Win32: $401000, Win64: $1000 -- the difference is the Win32
  // image base $400000 that the Win64 encoding pushes into VA bits
  // 32-39 which the 4-byte slot doesn't carry).
  FIs64Bit := DetectIs64BitExe(AExePath);
  RsmPath := ChangeFileExt(AExePath, '.rsm');
  if not FileExists(RsmPath) then
    Exit;
  // Map(filename, aForceMap=true) keeps the mapping alive for the
  // entire scanner lifetime. The post-process pass in the reader
  // walks the same bytes after this method returns, so the mapping
  // MUST outlive LoadFromBuffer. aForceMap forces mmap even for
  // small files (the heuristic in mORMot would otherwise prefer a
  // heap copy for ones < some threshold, but we don't care --
  // even a small RSM benefits from skipping the copy).
  if not FMapping.Map(RsmPath, {aForceMap=}True) then
    Exit;
  FOwnsMapping := True;
  ReportPhase('read file');
  LoadFromBuffer(PByte(FMapping.Buffer), FMapping.Size);
end;

procedure TRsmScanner.LoadFromBytes(const ABytes: TBytes);
begin
  if Length(ABytes) = 0 then
    LoadFromBuffer(nil, 0)
  else
    LoadFromBuffer(PByte(@ABytes[0]), Length(ABytes));
end;

procedure TRsmScanner.LoadFromBuffer(ABuf: PByte; ASize: NativeInt);
begin
  FProcs.Clear;
  FClasses.Clear;
  FProcByName.Clear;
  FProcTwinByKey.Clear;
  FClassByName.Clear;
  FGlobalByName.Clear;
  FGlobalFileOffset.Clear;
  FGlobalVa.Clear;
  FGlobalSourceFileIdx.Clear;
  FUnitVariables.Clear;
  FUnitVariableByName.Clear;
  FPendingRoutineConsts.Clear;
  FUnitUseSegments.Clear;
  FSourceFiles.Clear;
  FSourceFileByName.Clear;
  FEnumDecoder.Reset;
  FUnitTypes.Clear;
  FTypeDefScanner.Init(nil, 0);
  FBuf := ABuf;
  FSz  := ASize;
  // FIs64Bit is set by LoadFromFile from the .exe's PE header. The
  // LoadFromBytes / LoadFromBuffer entry points have no .exe to
  // inspect, so we don't reset it here; callers that need a clean
  // arch slate must call LoadFromFile or set the flag explicitly
  // (Is64Bit).
  if (ABuf = nil) or (ASize < 8) then
    Exit;
  if PUInt32(ABuf)^ <> TRsmTag.SigCSH7 then
    Exit;

  // Each ReportPhase reports the wall-clock time elapsed since the
  // PREVIOUS ReportPhase call -- so the label must name the phase
  // that JUST finished, not the next one.
  ScanSymbolStream;
  ReportPhase('ScanSymbolStream');
  ScanTypeDefinitions;
  ReportPhase('ScanTypeDefinitions');
  RecomputeProcSizes;
  ReportPhase('RecomputeProcSizes');
  FStructDiscoverer.Run(FBuf, FSz);
  ReportPhase('DiscoverAndParseAllStructs');
end;

/// <summary>
///   Where the address slot of the proc payload at AStartOff begins: behind
///   the header of 3 bytes, of 4 for a nested routine (bit 0 of the flags
///   byte), and behind the four more bytes bit 7 announces. -1 for a
///   payload without a slot (neither bit $40 nor $20; Format.md §4.1).
/// </summary>
function TRsmScanner.ProcAddrSlotOffset(AStartOff: NativeInt): NativeInt;
var
  Flags: Byte;
begin
  Result := -1;
  if AStartOff + 3 >= FSz then Exit;
  Flags := ByteAt(AStartOff);
  if (Flags and $60) = 0 then Exit;
  if (Flags and $01) <> 0 then
    Result := AStartOff + 4
  else
    Result := AStartOff + 3;
  if (Flags and $80) <> 0 then
    Inc(Result, 4);
end;

/// <summary>
///   Reads the result type and the calling convention the proc payload
///   at AStartOff names into AProc (Format.md §4.1 "Code size and
///   tail"). Behind the address slot and the code size, the record has
///   one byte for the alignment of the code -- its exponent: $02 for
///   the 4 bytes of Win32, $04 for the 16 of Win64, and what
///   {$CODEALIGN} sets --, three varints (attributes, result type,
///   owner class) and then, for another convention than register, one
///   byte: $81 cdecl, $82 pascal, $83 stdcall, $84 safecall. A payload
///   without an address slot says nothing that is read here: no result
///   type, ccRegister.
/// </summary>
procedure TRsmScanner.DecodeProcSignature(AStartOff: NativeInt; var AProc: TRsmProc);
const
  NamedBase    = $80;
  FirstNamed   = NamedBase + Ord(ccCdecl);
  LastNamed    = NamedBase + Ord(High(TRsmCallingConvention));
  // Address slot and code size; attributes, result type and owner.
  FieldsBefore = 2;
  FieldsBehind = 3;
  AttrField    = 1;
  ResultField  = 2;
  // The exponent of the code alignment, between the two.
  AlignmentSize = 1;
var
  Len  : Integer;
  Q    : NativeInt;
  Value: UInt64;
begin
  AProc.CallingConvention := ccRegister;
  AProc.ResultTypeIdx := 0;
  AProc.Attributes := 0;
  Q := ProcAddrSlotOffset(AStartOff);
  if Q < 0 then Exit;
  for var Field: Integer := 1 to FieldsBefore do
  begin
    if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) then Exit;
    Inc(Q, Len);
  end;
  Inc(Q, AlignmentSize);
  for var Field: Integer := 1 to FieldsBehind do
  begin
    if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) then Exit;
    if Field = AttrField then
      AProc.Attributes := UInt32(Value);
    if Field = ResultField then
      for var I: Integer := 0 to Len - 1 do
        AProc.ResultTypeIdx := AProc.ResultTypeIdx or (UInt32(ByteAt(Q + I)) shl (8 * I));
    Inc(Q, Len);
  end;
  if (Q < FSz) and (ByteAt(Q) >= FirstNamed) and (ByteAt(Q) <= LastNamed) then
    AProc.CallingConvention := TRsmCallingConvention(ByteAt(Q) - NamedBase);
end;

/// <summary>
///   Decodes the code address of a $28 PROC record's payload (Format.md
///   §4.1). Returns the offset within the .text section, or 0 when the
///   record carries no usable address.
///
///   The payload opens with a flags byte (see IsProcPayloadHeaderAt). Bits
///   $40 / $20 announce an address slot; without them the record is an
///   external / cross reference ($80, $00) or an address-less nested form
///   ($01). The slot sits behind the header --
///   <code>
///       &lt;flags&gt; &lt;b1&gt; &lt;b2&gt;              3 bytes,  bit 0 clear
///       &lt;flags&gt; $02 $10 $00            4 bytes,  bit 0 set (nested routine)
///   </code>
///   plus four more bytes (an opaque per-routine value) when bit 7 is set
///   ($A0 / $E0 forms) -- and is ONE unsigned prefix varint (Format.md §2
///   "Prefix varint", RsmReadVarUInt):
///   <code>
///       Win32   the routine's virtual address, image base included; always
///               the 4-byte form   07 D5 DB 04  -&gt;  $4DBD50
///               (older notes describe it as the DWORD "(VA shl 4) or $07")
///       Win64   the routine's RVA; 3 bytes below 2 MB, 4 bytes above
///               83 B8 A5  -&gt;  $14B710
///               (older notes: "21-bit packed form" / "$A0 variant A / B")
///   </code>
///   A slot value of 0 (seen with the Win64 $40 / $C0 forms; what sets
///   them apart is not decoded, Format.md §6.51) yields no address.
///
///   The varint replaces three hand-written decoders. The one for the Win64
///   $20 form additionally required a "04 ?? ?? 2E" byte run behind the
///   slot, which only some records carry, so most Win64 routines used to
///   come out address-less and depended on the .map name patch -- which
///   cannot tell same-named routines apart. Measured on DebugTarget (Win32
///   and Win64) and Test.Lib: every record with an address slot decodes to
///   the .map address of the routine it names.
/// </summary>
function TRsmScanner.DecodeProcAddrPayload(AStartOff: NativeInt): NativeUInt;
const
  Win32CodeBase    = $401000;     // image base $400000 + .text RVA $1000
  Win64CodeBase    = $1000;       // .text RVA; the slot holds an RVA
  MaxSegmentOffset = $10000000;   // integrity bound (256 MB of code)
var
  Dec    : Int64;
  Len    : Integer;
  SlotOff: NativeInt;
  Value  : UInt64;
begin
  Result := 0;
  SlotOff := ProcAddrSlotOffset(AStartOff);
  if SlotOff < 0 then Exit;
  if not RsmReadVarUInt(FBuf, FSz, SlotOff, Value, Len) then Exit;
  // A Win32 virtual address ($401000 and up) never fits the shorter
  // forms, so a short slot is an RVA even when the bitness is unknown
  // (LoadFromBytes / LoadFromBuffer have no .exe to inspect).
  if FIs64Bit or (Len < 4) then
    Dec := Int64(Value) - Win64CodeBase
  else
    Dec := Int64(Value) - Win32CodeBase;
  if (Dec > 0) and (Dec < MaxSegmentOffset) then
    Result := NativeUInt(Dec);
end;

/// <summary>
///   Structural anchor of the $28 payload (Format.md §4.1). Every real proc
///   record opens its payload with a flags byte whose bits 1..4 are clear
///   ($80 = external reference, $40 / $20 = carries an address slot,
///   $01 = nested routine), followed by
///   <code>
///     &lt;$00 | $10 | $80&gt; ...      when bit 0 is clear, or
///     $02 $10 ...                when bit 0 is set (nested routine).
///   </code>
///   Measured on DebugTarget (Win32 + Win64), Test.Lib and TFW: all records
///   with a map-confirmed address pass, and everything the check rejects is
///   an incidental "$28 &lt;len&gt; &lt;printable run&gt;" inside another record -- text,
///   the value / trailer byte $28 of the PRECEDING record followed by a real
///   record's own tag + length + name, parameter-name tables, x64 code bytes.
///   Without the anchor such a hit registered a phantom proc, re-pointed the
///   open scope at it and advanced P past the name, swallowing the real
///   record that started inside the phantom name (issue #21: a method whose
///   record followed a $28 byte lost its registration, so a PC inside it
///   resolved to the preceding nested routine).
/// </summary>
function TRsmScanner.IsProcPayloadHeaderAt(AOffset: NativeInt): Boolean;
var
  B0, B1: Byte;
begin
  Result := False;
  if (AOffset < 0) or (AOffset + 2 >= FSz) then Exit;
  B0 := ByteAt(AOffset);
  if (B0 and $1E) <> 0 then Exit;
  B1 := ByteAt(AOffset + 1);
  if (B0 and $01) <> 0 then
    Result := (B1 = $02) and (ByteAt(AOffset + 2) = $10)
  else
    Result := (B1 = $00) or (B1 = $10) or (B1 = $80);
end;

/// <summary>
///   Appends a proc entry and returns its FProcs index. Does NOT touch
///   FProcByName -- the caller decides whether the name index should point
///   at this entry (first routine of a name) or keep its current owner
///   (same-named twin).
/// </summary>
function TRsmScanner.AddProc(const AName: String; ARecordPos: NativeInt;
  ASegmentOffset: NativeUInt; AReferenceOnly: Boolean): Integer;
var
  Proc: TRsmProc;
begin
  Proc := Default(TRsmProc);
  Proc.Name := AName;
  Proc.SegmentOffset := ASegmentOffset;
  if ASegmentOffset > 0 then
    Proc.Size := $1000
  else
    Proc.Size := 0;
  Proc.ReferenceOnly := AReferenceOnly;
  // §4.18: bind the proc to its declaring source file via the live
  // $70 source-file introducer cursor. Each unit's proc block is
  // immediately preceded by exactly one $70 record naming the unit's
  // own source file; the cursor freezes on it until the next unit's
  // introducer. -1 here means the proc precedes any $70 (the early-
  // stream import thunks).
  Proc.StreamOffset := NativeUInt(ARecordPos);
  Proc.SourceFileIdx := FCurrentSourceFileIdx;
  // The payload begins behind the name.
  DecodeProcSignature(ARecordPos + 2 + ByteAt(ARecordPos + 1), Proc);
  Proc.Locals := Collections.NewPlainList<TRsmLocal>;
  Result := FProcs.Count;
  FProcs.Add(Proc);
end;

/// <summary>
///   Opens the proc scope the following $20 / $21 / $22 records are
///   collected into. AProcIdx = -1 opens a parse-and-discard scope: the
///   records are still consumed (and module-global bookkeeping still runs),
///   but they are attached to no proc.
/// </summary>
procedure TRsmScanner.BeginProcScope(AProcIdx: Integer);
const
  // Bit of the payload header's first byte (Format.md §4.1).
  NestedRoutine = $01;
var
  Header: NativeInt;
begin
  FScanProcIdx := AProcIdx;
  FScanInProc := True;
  FScanSeenLocalSinceProc := False;
  FScanFirstParam := 0;
  if FIs64Bit and (AProcIdx >= 0) then
  begin
    // The payload header stands behind the name.
    Header := NativeInt(FProcs[AProcIdx].StreamOffset);
    Header := Header + 2 + ByteAt(Header + 1);
    if (ByteAt(Header) and NestedRoutine) <> 0 then
      FScanFirstParam := 1;
  end;
  FScanRegParam := FScanFirstParam;
end;

procedure TRsmScanner.AddLocalToScope(const ALocal: TRsmLocal);
begin
  if (FScanProcIdx >= 0) and (FScanProcIdx < FProcs.Count) then
    FProcs[FScanProcIdx].Locals.Add(ALocal);
end;

/// <summary>
///   Proc record: $28 NameLen Name &lt;variable-length payload&gt;.
///   Returns True after consuming the record (P advanced past the
///   name); False on rejection so the outer dispatcher single-byte-
///   advances.
///
///   Duplicate names (Format.md §4.1 "Duplicate-name handling"). The name
///   alone does not identify a routine: overloads, same-named nested
///   routines of different methods and same-named routines of different
///   units all share one $28 name. A record therefore
///   <list type="bullet">
///     <item>creates the entry when the name is new;</item>
///     <item>PROMOTES an entry that so far only came from address-less
///     reference records ($80 / $00 forms) when it is the definition;</item>
///     <item>registers a separate "twin" entry when the name already belongs
///     to a routine at a different code address (or to an address-less
///     definition form, which is a different, code-less routine);</item>
///     <item>and never lets its sub-records fall into whatever proc happened
///     to be registered last -- the scope follows the record's own entry
///     (or is a discard scope for a repeated reference).</item>
///   </list>
///
///   The name is more than an identifier (RsmReadRoutineName): the routine
///   of a generic instance is named "{Unit}Type&lt;Arguments&gt;.Routine", an
///   operator "Type.&amp;op_Addition". Such a routine is found under its whole
///   name and, for an instance, under the name without the braces as well.
/// </summary>
function TRsmScanner.HandleProcRecord(var P: NativeInt): Boolean;
var
  BraceEnd   : Integer;
  NameLen    : Integer;
  Name       : String;
  Key        : String;
  TwinKey    : String;
  Proc       : TRsmProc;
  Decoded    : NativeUInt;
  ExistingIdx: Integer;
  NewIdx     : Integer;
  PayloadOff : NativeInt;
  IsReference: Boolean;
begin
  Result := False;
  NameLen := ByteAt(P + 1);
  if NameLen < 1 then Exit;
  PayloadOff := P + 2 + NameLen;
  // Cheap structural gate first: it rejects the vast majority of the
  // incidental $28 bytes before the per-byte identifier validation.
  if not IsProcPayloadHeaderAt(PayloadOff) then Exit;
  if not RsmReadRoutineName(FBuf, FSz, P + 1, Name) then Exit;
  // The address slot sits at a sub-form specific offset behind the
  // header; large binaries emit a richer prefix (timestamp / type-ref)
  // between name and address, see DecodeProcAddrPayload.
  Decoded := 0;
  if PayloadOff + 4 < FSz then
    Decoded := DecodeProcAddrPayload(PayloadOff);
  // $00 / $80 header: external / cross reference, carries no address.
  IsReference := (ByteAt(PayloadOff) and $7F) = 0;
  Key := IdentifierKey(Name);
  if not FProcByName.TryGetValue(Key, ExistingIdx) then
    ExistingIdx := -1;
  if ExistingIdx < 0 then
  begin
    NewIdx := AddProc(Name, P, Decoded, IsReference);
    FProcByName[Key] := NewIdx;
    // Linker-emitted "@Name" aliases should be findable by
    // both the prefixed and the bare form, so register the
    // alias too when the stored name starts with "@".
    if (Length(Name) > 0) and (Name[1] = '@') then
      FProcByName[IdentifierKey(Copy(Name, 2, MaxInt))] := NewIdx;
    // The routine of a generic instance: the name without the unit of
    // the generic type, unless another routine has it already.
    if Name[1] = '{' then
    begin
      BraceEnd := Pos('}', Name);
      if (BraceEnd > 1) and (BraceEnd < Length(Name)) then
      begin
        Key := IdentifierKey(Copy(Name, BraceEnd + 1, MaxInt));
        if not FProcByName.TryGetValue(Key, ExistingIdx) then
          FProcByName[Key] := NewIdx;
      end;
    end;
    BeginProcScope(NewIdx);
  end
  else if IsReference or (Decoded = 0) then
    // A further reference to a known routine (or an address-less
    // definition form of a name that is already taken): its re-emitted
    // parameter records describe no new proc. Parse and discard them
    // rather than appending them to an unrelated open scope.
    BeginProcScope(-1)
  else if FProcs[ExistingIdx].ReferenceOnly then
  begin
    // Definition of a routine known only from references so far. The
    // definition re-emits the parameters and adds the body locals, so
    // it replaces what the reference record contributed.
    Proc := FProcs[ExistingIdx];
    Proc.SegmentOffset := Decoded;
    Proc.Size := $1000;
    Proc.ReferenceOnly := False;
    Proc.Locals := Collections.NewPlainList<TRsmLocal>;
    // The definition record carries the authoritative declaring-unit
    // cursor; prefer it over a reference's (which may have preceded
    // the unit's $70 introducer and so be -1).
    Proc.StreamOffset := NativeUInt(P);
    if FCurrentSourceFileIdx >= 0 then
      Proc.SourceFileIdx := FCurrentSourceFileIdx;
    DecodeProcSignature(PayloadOff, Proc);
    FProcs[ExistingIdx] := Proc;
    BeginProcScope(ExistingIdx);
  end
  else if FProcs[ExistingIdx].SegmentOffset = Decoded then
    // The same definition seen again (not observed in any corpus).
    BeginProcScope(-1)
  else
  begin
    // Same name, different routine.
    TwinKey := Key + '#' + IntToHex(UInt64(Decoded), 1);
    if FProcTwinByKey.TryGetValue(TwinKey, NewIdx) then
      BeginProcScope(-1)
    else
    begin
      NewIdx := AddProc(Name, P, Decoded, False);
      FProcTwinByKey[TwinKey] := NewIdx;
      // An address-less definition form owns no code (e.g. a nested
      // routine the linker dropped); let the name resolve to the
      // routine that actually has an address.
      if FProcs[ExistingIdx].SegmentOffset = 0 then
        FProcByName[Key] := NewIdx;
      BeginProcScope(NewIdx);
    end;
  end;
  ClaimRoutineConstants(P, FScanProcIdx);
  P := PayloadOff;
  Result := True;
end;

function TRsmSubRecord.InMemory: Boolean;
begin
  Result := (Form and TRsmLocalForm.IN_MEMORY) <> 0;
end;

function TRsmSubRecord.InRegister: Boolean;
begin
  Result := (Form and TRsmLocalForm.IN_REGISTER) <> 0;
end;

function TRsmSubRecord.HasStaticAddress: Boolean;
begin
  Result := InMemory and (LocationLen >= 4);
end;

/// <summary>
///   Reads the body every parameter / local / unit-level variable record
///   has behind its name (DPT.Rsm.Format.md §4.2 "Sub-record grammar"):
///
///     form: varint  $00  n  [$04 when n = 1]  [4 bytes when the form has
///     HAS_LINK_TOKEN]  type: varint  location: varint
///
///   ABodyPos is the first byte behind the name. Every width follows from
///   the bytes themselves, so nothing depends on what comes behind the
///   record. False when the bytes are not such a body; besides the fixed
///   bytes that takes a type index written in the shortest form (as the
///   emitter always does) and, in a register form, a register number.
///   Those two checks are what keeps byte runs that merely look like a
///   record out: there is no length field to tell them apart by.
/// </summary>
function TRsmScanner.ReadSubRecord(ABodyPos: NativeInt; out ARecord: TRsmSubRecord): Boolean;
const
  // Smallest value that needs a type varint of 2, 3 and 4 bytes (7, 14
  // and 21 value bits fit the shorter forms).
  MinValueOfLen: array[1..4] of UInt64 = (0, 1 shl 7, 1 shl 14, 1 shl 21);
  // Register numbers go up to the XMM registers (16 + 15 on Win64).
  MaxRegisterNumber = 63;
var
  First  : Byte;
  I      : Integer;
  N      : Byte;
  Pos    : NativeInt;
  TypeLen: Integer;
  TypeVal: UInt64;
begin
  Result := False;
  ARecord := Default(TRsmSubRecord);
  // The longest header: two form bytes, $00, n, $04 and four extra bytes.
  if (ABodyPos < 0) or (ABodyPos + 9 >= FSz) then Exit;
  First := ByteAt(ABodyPos);
  if (First and 1) = 0 then
  begin
    ARecord.Form := First;
    Pos := ABodyPos + 1;
  end
  else if (First and 3) = 1 then
  begin
    // A two-byte varint: the value stands above the two marker bits. It
    // is kept doubled, so that a one-byte field reads as its raw byte
    // (see TRsmLocalForm).
    ARecord.Form := (Word(First) or (Word(ByteAt(ABodyPos + 1)) shl 8)) shr 1;
    // A value that fits one byte is not written in two.
    if ARecord.Form < $100 then Exit;
    Pos := ABodyPos + 2;
  end
  else
    Exit;
  if ByteAt(Pos) <> $00 then Exit;
  N := ByteAt(Pos + 1);
  if N > 1 then Exit;
  Inc(Pos, 2);
  if N = 1 then
  begin
    if ByteAt(Pos) <> $04 then Exit;
    ARecord.IsBlockScoped := True;
    Inc(Pos);
  end;
  if (ARecord.Form and TRsmLocalForm.HAS_LINK_TOKEN) <> 0 then
    Inc(Pos, 4);
  if not RsmReadVarUInt(FBuf, FSz, Pos, TypeVal, TypeLen) then Exit;
  // The 5-byte form ($0F + four raw bytes) is not a type index.
  if TypeLen > 4 then Exit;
  if TypeVal < MinValueOfLen[TypeLen] then Exit;
  // The index is kept as its raw bytes -- the representation every
  // TypeIdx consumer works with.
  for I := 0 to TypeLen - 1 do
    ARecord.TypeIdx := ARecord.TypeIdx or (UInt32(ByteAt(Pos + I)) shl (8 * I));
  if not RsmReadVarInt(FBuf, FSz, Pos + TypeLen, ARecord.Location, ARecord.LocationLen) then Exit;
  if ARecord.InRegister and
     ((ARecord.Location < 0) or (ARecord.Location > MaxRegisterNumber)) then Exit;
  ARecord.EndPos := Pos + TypeLen + ARecord.LocationLen;
  Result := True;
end;

/// <summary>
///   Reads the record whose tag byte is at P: the length-prefixed name and
///   the body behind it. False when the name is not an identifier of 1 to
///   64 characters or the body does not follow the grammar.
/// </summary>
function TRsmScanner.ReadNamedSubRecord(P: NativeInt; out AName: String;
  out ARecord: TRsmSubRecord): Boolean;
var
  NameLen: Byte;
begin
  Result := False;
  AName := '';
  ARecord := Default(TRsmSubRecord);
  if P + 2 >= FSz then Exit;
  NameLen := ByteAt(P + 1);
  if (NameLen < 1) or (NameLen > 64) then Exit;
  if not ReadIdentifier(P + 1, AName) then Exit;
  Result := ReadSubRecord(P + 2 + NameLen, ARecord);
end;

/// <summary>
///   True when a parameter record describes a parameter the CALLER put on
///   the stack (see lkStackParam). Win32 writes such a parameter as a
///   memory form without bit $40 and with a positive offset, where a
///   register parameter the prologue spilled has $66 / $62 and a negative
///   one. Win64 has no form of its own for it: the four register
///   parameters own the home slots at +16..+40, so every memory form at
///   +48 or above is a stack parameter. See DPT.Rsm.Format.md §4.2
///   "Stack-passed parameters".
/// </summary>
function TRsmScanner.IsStackPassedParam(const ARecord: TRsmSubRecord): Boolean;
const
  // Bit $40 of the form (not decoded, §6.60): set on the spilled
  // register parameters and the locals of a routine.
  FormBit40 = $040;
  // Return address and saved RBP (2 * 8) plus the four home slots.
  Win64FirstStackParamOffset = 16 + 4 * 8;
begin
  Result := False;
  if not ARecord.InMemory then Exit;
  if (ARecord.Location < Low(Int32)) or (ARecord.Location > High(Int32)) then Exit;
  if FIs64Bit then
    Result := ARecord.Location >= Win64FirstStackParamOffset
  else
    Result := ((ARecord.Form and FormBit40) = 0) and (ARecord.Location > 0);
end;

/// <summary>
///   Win64, at the record of the pointer a function returns its result
///   through, which stands behind the records of the declared
///   parameters: gives the parameters of the open proc their positions
///   again, now that the pointer is known. It is the first argument --
///   behind Self, and behind the frame of the routine around a nested
///   one --, and the declared parameters follow it. Under safecall it is
///   the last argument, where it was counted. A record that names a home
///   slot says the position here as in HandleParamRecord. (Only
///   parameters are among the locals of the proc at that point.)
/// </summary>
procedure TRsmScanner.PlaceWin64ResultPointer;
const
  // No parameter can be declared with this name.
  SelfName = 'Self';
var
  First : Integer;
  Last  : Integer;
  Locals: IList<TRsmLocal>;
  Next  : Integer;

  procedure Place(AIndex: Integer);
  var
    HomePos: Integer;
    L      : TRsmLocal;
  begin
    L := Locals[AIndex];
    HomePos := Win64HomeSlotPosition(L);
    if HomePos >= 0 then
      Next := HomePos;
    L.RegParamIdx := Byte(Next);
    Locals[AIndex] := L;
    Inc(Next);
  end;

begin
  if FScanProcIdx < 0 then Exit;
  if FProcs[FScanProcIdx].CallingConvention = ccSafeCall then Exit;
  Locals := FProcs[FScanProcIdx].Locals;
  Last := Locals.Count - 1;
  Next := FScanFirstParam;
  First := 0;
  if Locals[0].Name = SelfName then
  begin
    Place(0);
    First := 1;
  end;
  Place(Last);
  for var I: Integer := First to Last - 1 do
    Place(I);
end;

/// <summary>
///   Position (0-based) in the argument list the caller built that the
///   place of a Win64 parameter says, or -1 when it says none. Win64
///   gives every argument one slot: position N arrives in the N-th
///   parameter register (RCX, RDX, R8, R9 or XMM0..XMM3) and owns the
///   home slot at +16 + 8 * N; from position 4 on that slot is where the
///   caller put the argument. So a parameter record with such an offset
///   names the position (only a memory form has an offset). A register
///   form names none: an optimised routine keeps a parameter in a
///   register of its choice, which may be the parameter register of
///   another position (Self in R8).
/// </summary>
function TRsmScanner.Win64HomeSlotPosition(const ALocal: TRsmLocal): Integer;
const
  FirstHomeSlotOffset = 16;
  SlotSize            = 8;
begin
  Result := -1;
  if ALocal.BpOffset >= FirstHomeSlotOffset then
    Result := (ALocal.BpOffset - FirstHomeSlotOffset) div SlotSize;
end;

/// <summary>
///   Enters a variable record into the by-name maps: its type index, the
///   record's position, the unit the record stands in (whose numbering the
///   type index uses) and, when the record carries a static address, that
///   address. Those maps hold one entry per name; the latest record of a
///   name replaces the earlier one, and the locals of routines are entered
///   as well (HandleLocalRecord).
///
///   A record with a static address is a variable declared at unit level
///   and is in addition appended to the list of unit variables, where
///   every declaration keeps its own entry. A record without one is the
///   local of a routine -- also outside a proc scope, where the locals of
///   routines the linker removed stand -- or a variable that was removed.
/// </summary>
procedure TRsmScanner.PublishUnitVariable(const AName: String; ARecordPos: NativeInt;
  const ARecord: TRsmSubRecord; AOwnerNumber: UInt32);
var
  Key : String;
  Prev: Integer;
  Uv  : TRsmUnitVariable;
begin
  Key := IdentifierKey(AName);
  FGlobalByName[Key] := ARecord.TypeIdx;
  FGlobalFileOffset[Key] := ARecordPos;
  FGlobalSourceFileIdx[Key] := FCurrentSourceFileIdx;
  if ARecord.HasStaticAddress then
    FGlobalVa[Key] := UInt32(ARecord.Location and $FFFFFFFF);
  if not ARecord.HasStaticAddress then Exit;

  Uv.Name          := AName;
  Uv.SourceFileIdx := FCurrentSourceFileIdx;
  Uv.TypeIdx       := ARecord.TypeIdx;
  Uv.RecordPos     := NativeUInt(ARecordPos);
  Uv.Address       := UInt32(ARecord.Location and $FFFFFFFF);
  if not FUnitVariableByName.TryGetValue(Key, Prev) then
    Prev := -1;
  Uv.PrevSameName := Prev;
  Uv.OwnerNumber := AOwnerNumber;
  Uv.ScopeProcOffset := 0;
  FUnitVariables.Add(Uv);
  FUnitVariableByName[Key] := FUnitVariables.Count - 1;
  if (AOwnerNumber <> 0) and (not FPendingRoutineConsts.ContainsKey(AOwnerNumber)) then
    FPendingRoutineConsts.Add(AOwnerNumber, FUnitVariables.Count - 1);
end;

/// <summary>
///   The trailer that follows the record of a declaration made inside
///   another one -- a typed constant (or a type) local to a routine. It is
///   an attribute record: $9C, items, $FF. The item that says where the
///   declaration belongs is
///
///     $11 <number of the declaration> <number of the enclosing one>
///
///   both numbers being unsigned prefix varints. It is the only item, or
///   it follows one item of kind $01 for the same declaration:
///
///     $01 <number of the declaration> <varint> [<varint>]
///
///   whose meaning is not decoded (DPT.Rsm.Format.md §6.73); that the $11
///   item repeats the declaration's number is what places it. A
///   unit-level variable has no such trailer; its record is followed by
///   the next record. Returns the enclosing declaration's number. See
///   DPT.Rsm.Format.md §4.4.
/// </summary>
function TRsmScanner.ReadDeclaredInsideTrailer(APos: NativeInt; out AOwnerNumber: UInt32): Boolean;
const
  TrailerTag     = $9C;
  ItemOther      = $01;
  ItemDeclaredIn = $11;
  TrailerEnd     = $FF;

  // The $11 item at APos, closing the record. ANumber <> 0: the
  // declaration's number the item has to repeat.
  function ReadDeclaredIn(APos: NativeInt; ANumber: UInt64): Boolean;
  var
    Len   : Integer;
    Number: UInt64;
    Owner : UInt64;
  begin
    Result := False;
    if (APos + 3 >= FSz) or (ByteAt(APos) <> ItemDeclaredIn) then Exit;
    Inc(APos);
    if not RsmReadVarUInt(FBuf, FSz, APos, Number, Len) then Exit;
    if (ANumber <> 0) and (Number <> ANumber) then Exit;
    Inc(APos, Len);
    if not RsmReadVarUInt(FBuf, FSz, APos, Owner, Len) then Exit;
    Inc(APos, Len);
    if (APos >= FSz) or (ByteAt(APos) <> TrailerEnd) then Exit;
    if (Owner = 0) or (Owner > High(UInt32)) then Exit;
    AOwnerNumber := UInt32(Owner);
    Result := True;
  end;

var
  Len   : Integer;
  Number: UInt64;
  P     : NativeInt;
  Skip  : UInt64;
begin
  Result := False;
  AOwnerNumber := 0;
  if (APos < 0) or (APos + 4 >= FSz) or (ByteAt(APos) <> TrailerTag) then Exit;
  P := APos + 1;
  if ByteAt(P) = ItemDeclaredIn then
    Exit(ReadDeclaredIn(P, 0));
  if ByteAt(P) <> ItemOther then Exit;
  Inc(P);
  if (not RsmReadVarUInt(FBuf, FSz, P, Number, Len)) or (Number = 0) then Exit;
  Inc(P, Len);
  if not RsmReadVarUInt(FBuf, FSz, P, Skip, Len) then Exit;
  Inc(P, Len);
  if ReadDeclaredIn(P, Number) then Exit(True);
  if not RsmReadVarUInt(FBuf, FSz, P, Skip, Len) then Exit;
  Inc(P, Len);
  Result := ReadDeclaredIn(P, Number);
end;

/// <summary>
///   Gives the typed constants that are waiting for the routine whose proc
///   record starts at AProcRecordPos to that routine. The declarations
///   made inside a routine stand in front of its proc record, each
///   followed by a trailer that names the routine by its number in the
///   unit (ReadDeclaredInsideTrailer), and the proc record is announced
///   with that number:
///
///     $6A { $27 <constant> <trailer> | <nested routine> <trailer> | .. } $6B
///     $9E <number of the routine>  $28 <routine>
///
///   The $9E record's operand is a signed prefix varint. Nested routines
///   stand between the constants and the routine, so the next proc record
///   behind a constant is not the constant's routine; only the number
///   says which one is. A proc record without a $9E record in front of
///   it, and one that opens no routine (AProcIdx = -1), claims nothing.
///   See DPT.Rsm.Format.md §4.4.
/// </summary>
procedure TRsmScanner.ClaimRoutineConstants(AProcRecordPos: NativeInt; AProcIdx: Integer);
const
  NumberTag       = $9E;
  MaxVarIntLength = 4;
var
  Announced: Int64;
  First    : Integer;
  HasNumber: Boolean;
  I        : Integer;
  L        : Integer;
  Len      : Integer;
  Uv       : TRsmUnitVariable;
begin
  if (FPendingRoutineConsts.Count = 0) or (AProcIdx < 0) or (AProcIdx >= FProcs.Count) then Exit;
  HasNumber := False;
  Announced := 0;
  for L := 1 to MaxVarIntLength do
    if (AProcRecordPos - L - 1 >= 0) and (ByteAt(AProcRecordPos - L - 1) = NumberTag) and
       RsmReadVarInt(FBuf, FSz, AProcRecordPos - L, Announced, Len) and (Len = L) then
    begin
      HasNumber := True;
      Break;
    end;
  if (not HasNumber) or (Announced <= 0) or (Announced > High(UInt32)) then Exit;
  if not FPendingRoutineConsts.TryGetValue(UInt32(Announced), First) then Exit;
  FPendingRoutineConsts.Remove(UInt32(Announced));
  for I := First to FUnitVariables.Count - 1 do
  begin
    Uv := FUnitVariables[I];
    if Int64(Uv.OwnerNumber) <> Announced then Continue;
    Uv.ScopeProcOffset := FProcs[AProcIdx].StreamOffset;
    FUnitVariables[I] := Uv;
  end;
end;

/// <summary>
///   Index into UnitVariables of the last variable named AName (compared
///   without case), -1 when no unit declares one. The earlier ones of the
///   name follow through TRsmUnitVariable.PrevSameName.
/// </summary>
function TRsmScanner.LastUnitVariableNamed(const AName: String): Integer;
begin
  if not FUnitVariableByName.TryGetValue(IdentifierKey(AName), Result) then
    Result := -1;
end;

/// <summary>
///   Parameter record: $21 (value parameter), $22 (by-reference
///   parameter) or $23 (the hidden parameter a function returns through
///   when its result does not fit a register, named Result) with the
///   common body. With the tags $22 and $23 the place the record names
///   holds the address of the value (ByReference). The record says where
///   the parameter is once the prologue has run:
///
///     * register form -- in the register named by the location
///       (CpuRegIndex);
///     * memory form -- in a frame slot: the home the prologue spills a
///       register parameter to or, on Win64 with a negative offset, a
///       slot of the routine's own (both kept in BpOffset), or the slot
///       the caller pushed it to (lkStackParam);
///     * neither -- declarations of imported and assembler routines.
///
///   A parameter that is not stack-passed is numbered by position
///   (RegParamIdx); the consumer maps the number to the register of the
///   calling convention. The hidden high index of an open array is a
///   parameter record of its own (named "."), so it takes its position
///   without further ado. The record of the result pointer stands behind
///   the declared parameters, and that is its position on Win32; the
///   parent frame of a nested routine has no record.
///
///   On Win64 both take a slot in front of the declared parameters, and
///   the list is laid out from what the proc record says: the frame of
///   the routine around a nested one first (FScanFirstParam), then the
///   parameters in the order of their records, with the pointer for a
///   result put in front of them -- behind Self -- once its record has
///   been read (PlaceWin64ResultPointer). A record that names a home slot
///   says the position by itself (Win64HomeSlotPosition), and the count
///   goes on from there. See DPT.Rsm.Format.md §4.2.
/// </summary>
function TRsmScanner.HandleParamRecord(var P: NativeInt): Boolean;
var
  HomePos: Integer;
  Loc    : TRsmLocal;
  Name   : String;
  Rec    : TRsmSubRecord;
begin
  Result := False;
  if not ReadNamedSubRecord(P, Name, Rec) then Exit;
  Loc := Default(TRsmLocal);
  Loc.StreamOffset := NativeUInt(P);
  Loc.Name         := Name;
  Loc.Form         := Rec.Form;
  Loc.TypeIdx      := Rec.TypeIdx;
  Loc.CpuRegIndex  := $FF;
  Loc.ByReference  := ByteAt(P) in [TRsmTag.PARAM_TAG, TRsmTag.RESULT_TAG];
  if IsStackPassedParam(Rec) then
  begin
    Loc.Kind     := lkStackParam;
    Loc.BpOffset := Int32(Rec.Location);
  end
  else
  begin
    Loc.Kind := lkRegister;
    if Rec.InRegister then
    begin
      if (Rec.Location >= 0) and (Rec.Location < $FF) then
        Loc.CpuRegIndex := Byte(Rec.Location);
    end
    else if Rec.InMemory and (Rec.Location >= Low(Int32)) and (Rec.Location <= High(Int32)) then
      Loc.BpOffset := Int32(Rec.Location);
  end;
  if FIs64Bit then
  begin
    HomePos := Win64HomeSlotPosition(Loc);
    if HomePos >= 0 then
      FScanRegParam := HomePos;
  end;
  Loc.RegParamIdx := Byte(FScanRegParam);
  // A pushed parameter takes no register on Win32; Win64 assigns
  // registers by position, so the position still counts there.
  if (Loc.Kind = lkRegister) or FIs64Bit then
    Inc(FScanRegParam);
  AddLocalToScope(Loc);
  if FIs64Bit and (ByteAt(P) = TRsmTag.RESULT_TAG) then
    PlaceWin64ResultPointer;
  FScanSeenLocalSinceProc := True;
  P := SkipAttributeRecord(Rec.EndPos);
  Result := True;
end;

/// <summary>
///   Local record ($20) inside a proc scope, with the common body. A
///   register form is a local the optimiser keeps in a register
///   (lkRegisterResident), a memory form a frame slot (lkBpRel; the offset
///   is not negative in a routine that addresses its frame off the stack
///   pointer), and a record without a location a local that was never
///   materialised (lkNoLocation).
///
///   A memory form with a static address is not a local at all but a
///   unit-level variable: the scope of a routine without locals is not
///   closed by its $63 (FScanSeenLocalSinceProc), so the variables behind
///   it arrive here. They are published like the ones
///   HandleModuleGlobalLocalTagRecord sees and attached to no routine.
///   See DPT.Rsm.Format.md §4.4.
/// </summary>
function TRsmScanner.HandleLocalRecord(var P: NativeInt): Boolean;
var
  Loc      : TRsmLocal;
  Name     : String;
  Rec      : TRsmSubRecord;
  RecordPos: NativeInt;
begin
  Result := False;
  if not ReadNamedSubRecord(P, Name, Rec) then Exit;
  RecordPos := P;
  // The by-name maps take every $20 record of a proc scope, frame locals
  // included: the evaluator's recoveries for record-typed locals read
  // them from there (§6.41 / §6.42).
  PublishUnitVariable(Name, P, Rec);
  FScanSeenLocalSinceProc := True;
  P := SkipAttributeRecord(Rec.EndPos);
  Result := True;
  if Rec.HasStaticAddress then Exit;

  Loc := Default(TRsmLocal);
  Loc.StreamOffset := NativeUInt(RecordPos);
  Loc.Name         := Name;
  Loc.Form         := Rec.Form;
  Loc.TypeIdx      := Rec.TypeIdx;
  Loc.BlockScoped  := Rec.IsBlockScoped;
  Loc.CpuRegIndex  := $FF;
  if Rec.InRegister then
  begin
    Loc.Kind := lkRegisterResident;
    if (Rec.Location >= 0) and (Rec.Location < $FF) then
      Loc.CpuRegIndex := Byte(Rec.Location);
  end
  else if Rec.InMemory then
  begin
    Loc.Kind     := lkBpRel;
    Loc.BpOffset := Int32(Rec.Location);
  end
  else
    Loc.Kind := lkNoLocation;
  AddLocalToScope(Loc);
end;

/// <summary>
///   Unit-level variable written with the local tag ($20) outside any
///   proc scope: the same body, its location being the variable's static
///   address (or nothing, for a variable the linker removed).
/// </summary>
function TRsmScanner.HandleModuleGlobalLocalTagRecord(var P: NativeInt): Boolean;
var
  Name: String;
  Rec : TRsmSubRecord;
begin
  Result := False;
  if not ReadNamedSubRecord(P, Name, Rec) then Exit;
  PublishUnitVariable(Name, P, Rec);
  P := Rec.EndPos;
  Result := True;
end;

/// <summary>
///   Initialised unit-level variable or typed constant ($27), the same
///   body again. A typed constant declared inside a routine is written
///   with this tag too, in front of its routine's proc record and
///   followed by a "declared inside" trailer (ReadDeclaredInsideTrailer);
///   the routine claims it when its proc record is read
///   (ClaimRoutineConstants).
///
///   Not gated on "outside a proc scope": the tag never stands for a
///   frame local, and an earlier routine without locals leaves its scope
///   open (its $63 cannot close it, see FScanSeenLocalSinceProc), so
///   every $27 record behind it would be skipped.
/// </summary>
function TRsmScanner.HandleGlobalPrimRecord(var P: NativeInt): Boolean;
var
  Name : String;
  Owner: UInt32;
  Rec  : TRsmSubRecord;
begin
  Result := False;
  if not ReadNamedSubRecord(P, Name, Rec) then Exit;
  if not (Rec.HasStaticAddress and ReadDeclaredInsideTrailer(Rec.EndPos, Owner)) then
    Owner := 0;
  PublishUnitVariable(Name, P, Rec, Owner);
  P := Rec.EndPos;
  Result := True;
end;

/// <summary>
///   Constant record ($25), inside or outside a routine:
///   <code>
///   $25 NL Name &lt;form&gt; &lt;flags&gt; $00 [&lt;token:4&gt;] &lt;type: varint&gt; &lt;kind&gt; ...
///     kind $00            : $00 &lt;value: signed varint&gt;     ordinal
///     kind $06 / $08 / $0A: &lt;size: varint&gt; &lt;size bytes&gt;    float / raw / string
///   </code>
///   form is $0A, or $8A for a constant of the interface section, which
///   carries the link token other units import it by. flags is 0, or names
///   the constant as a member of a type (an element of an enumeration
///   nested in a class, a class constant); such a record is followed by a
///   member trailer (SkipMemberTrailer). type is a type number of the unit
///   the record stands in (Format.md "Type index"); the element of an
///   enumeration carries the enumeration's number.
///
///   The record is consumed as a whole. Left to the single-byte fallback,
///   its name and value bytes are tag-dispatched one by one -- a 'c' in the
///   name is $63 SCOPE_END and closed the routine's scope, so every local
///   declared after a routine-local constant was lost (issue #21), and a
///   value byte of $28 posed as a PROC tag.
///
///   An ordinal constant of a type the unit declares itself goes to
///   FUnitTypes under (unit, type number). The file-wide tables of
///   FEnumDecoder, which key a constant by the raw bytes of that number as
///   if it were one id for the whole file, are still fed for the readers
///   that have no unit to ask with. A constant of form $8A feeds them
///   here, under the conditions it always did: no flags, a name of at most
///   64 ASCII characters, a value of 0 or above and a 1- or 2-byte type
///   number. A constant of form $0A no longer does (it used to when its
///   type number had two bytes, the second being $2E -- the numbers
///   2944..3007, where the types of one particular program lie); the
///   enumerations of the program are published by PublishProgramEnums.
/// </summary>
function TRsmScanner.HandleEnumConstantRecord(var P: NativeInt): Boolean;
const
  FORM_PLAIN         = $0A;
  FORM_LINKED        = $8A;
  // Flag bits seen on member constants: $02 $04 $10 $20 and their sums.
  MEMBER_FLAG_MASK   = $36;
  // Kind byte behind the type number (Format.md §4.6.1).
  CONST_KIND_ORDINAL = $00;
  CONST_KIND_FLOAT   = $06;
  CONST_KIND_RAW     = $08;   // Int64 / set: raw bytes
  CONST_KIND_STRING  = $0A;
  // A string constant's blob is its 12-byte StrRec header plus the
  // UTF-16 text; cap the declared size so a corrupt size cannot skip
  // megabytes of stream.
  MaxConstBlobSize   = $100000;
  LegacyMaxNameLen   = 64;
var
  B        : Byte;
  EndPos   : NativeInt;
  Flags    : Byte;
  Form     : Byte;
  HeadOff  : NativeInt;
  IsOrdinal: Boolean;
  KindOff  : NativeInt;
  Name     : String;
  NameLen  : Byte;
  TypeLen  : Integer;
  TypeNum  : UInt64;
  TypeOff  : NativeInt;
  Value    : Int64;
  ValueLen : Integer;
begin
  Result := False;
  NameLen := ByteAt(P + 1);
  if (NameLen < 1) or (NameLen = $FF) then Exit;
  HeadOff := P + 2 + NameLen;
  if HeadOff + 8 >= FSz then Exit;
  Form := ByteAt(HeadOff);
  if (Form <> FORM_PLAIN) and (Form <> FORM_LINKED) then Exit;
  Flags := ByteAt(HeadOff + 1);
  if ((Flags and not MEMBER_FLAG_MASK) <> 0) or (ByteAt(HeadOff + 2) <> $00) then Exit;
  // The name: identifier characters, or the bytes of a UTF-8 sequence
  // (an identifier may hold letters beyond ASCII).
  for var I: Integer := 0 to NameLen - 1 do
  begin
    B := ByteAt(P + 2 + I);
    if (B < $80) and not RsmIsPrintableAscii(B) then Exit;
  end;
  TypeOff := HeadOff + 3;
  if Form = FORM_LINKED then
    Inc(TypeOff, 4);
  if not RsmReadVarUInt(FBuf, FSz, TypeOff, TypeNum, TypeLen) then Exit;
  KindOff := TypeOff + TypeLen;
  if KindOff + 2 >= FSz then Exit;
  IsOrdinal := False;
  case ByteAt(KindOff) of
    CONST_KIND_ORDINAL:
    begin
      if (ByteAt(KindOff + 1) <> $00) or
         not RsmReadVarInt(FBuf, FSz, KindOff + 2, Value, ValueLen) then Exit;
      EndPos := KindOff + 2 + ValueLen;
      IsOrdinal := True;
    end;
    CONST_KIND_FLOAT, CONST_KIND_RAW, CONST_KIND_STRING:
    begin
      if not RsmReadVarInt(FBuf, FSz, KindOff + 1, Value, ValueLen) or
         (Value < 0) or (Value > MaxConstBlobSize) or
         (KindOff + 1 + ValueLen + Value > FSz) then Exit;
      EndPos := KindOff + 1 + ValueLen + NativeInt(Value);
    end;
  else
    Exit;
  end;

  if IsOrdinal then
  begin
    if (FCurrentSourceFileIdx >= 0) and FCurImportsComplete and
       (TypeNum > FCurImportCount) and (TypeNum <= High(UInt32)) then
      FUnitTypes.AddOrdConst(FCurrentSourceFileIdx, UInt32(TypeNum), Value, P);

    // Form $0A is published after the scan (PublishProgramEnums).
    if (Form = FORM_LINKED) and (Flags = 0) and (NameLen <= LegacyMaxNameLen) and
       (Value >= 0) and (Value <= High(Integer)) then
    begin
      if (TypeLen = 2) and ReadIdentifier(P + 1, Name) then
        FEnumDecoder.RecordCrossUnitRtlConstant(
          UInt32(ByteAt(TypeOff)) or (UInt32(ByteAt(TypeOff + 1)) shl 8), Integer(Value), Name)
      else if (TypeLen = 1) and (ByteAt(TypeOff) <> 0) and ReadIdentifier(P + 1, Name) then
        FEnumDecoder.RecordCrossUnitSameCompConstant(ByteAt(TypeOff), Integer(Value), Name);
    end;
  end;

  if Flags <> 0 then
    EndPos := SkipMemberTrailer(EndPos);
  P := EndPos;
  Result := True;
end;

/// <summary>
///   Enters the enumerations the program (or package) file itself declares
///   into the file-wide tables of FEnumDecoder (EnumTypeIds,
///   EnumConstNames). Those tables key a type by the raw bytes of its type
///   number, which is a number of one unit only; the program is the unit
///   whose numbers they were built for. No reader asks them any more --
///   enums are resolved per unit (TRsmUnitTypes) -- they remain as scanner
///   output (Format.md §6.68). What counts as an
///   enumeration is decided by the unit's enumeration definitions ($43),
///   not by the range the number falls in. Runs after FUnitTypes.Seal.
/// </summary>
procedure TRsmScanner.PublishProgramEnums;
begin
  if FProgramSourceFileIdx < 0 then Exit;
  FUnitTypes.ForEachEnumConst(FProgramSourceFileIdx,
    procedure(const ADef: TRsmUnitEnumDef; AValue: Int64; ARecordPos: NativeUInt)
    var
      Name : String;
      RawId: UInt32;
    begin
      if (AValue < 0) or (AValue > High(Integer)) then Exit;
      // The bytes of the number's prefix varint, read as one integer.
      if ADef.Number < (1 shl 7) then
        RawId := ADef.Number shl 1
      else if ADef.Number < (1 shl 14) then
        RawId := (ADef.Number shl 2) or 1
      else if ADef.Number < (1 shl 21) then
        RawId := (ADef.Number shl 3) or 3
      else if ADef.Number < (1 shl 28) then
        RawId := (ADef.Number shl 4) or 7
      else
        Exit;
      Name := FUnitTypes.NameAt(ARecordPos);
      if Name <> '' then
        FEnumDecoder.RecordProgramLocalConstant(RawId, Integer(AValue), Name);
    end);
end;

/// <summary>
///   The position behind the attribute record ($9C, items, $FF) at APos,
///   as it follows the record of a parameter or local -- for one whose
///   declared type is an alias, for instance. APos itself when no such
///   record stands there or it has an item the grammar does not know
///   (TRsmTypeDefWalker.ReadTrailer). The bytes of the record are no
///   records of their own: read one by one, a number or a text among
///   them that holds the byte $63 would end the scope of the routine.
/// </summary>
function TRsmScanner.SkipAttributeRecord(APos: NativeInt): NativeInt;
begin
  FTrailerWalker.ReadTrailer(APos, Result);
end;

/// <summary>
///   The trailer a record carries that is a member of a type:
///   <code>
///   $9C $01 &lt;symbol: varint&gt; $07 $00 $00 $08 &lt;owner type: varint&gt; $FF
///   </code>
///   Returns the position behind it, or APos unchanged when the bytes at
///   APos are not such a trailer.
/// </summary>
function TRsmScanner.SkipMemberTrailer(APos: NativeInt): NativeInt;
var
  Len  : Integer;
  Q    : NativeInt;
  Value: UInt64;
begin
  Result := APos;
  if (APos + 9 > FSz) or (ByteAt(APos) <> $9C) or (ByteAt(APos + 1) <> $01) then Exit;
  Q := APos + 2;
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) then Exit;
  Inc(Q, Len);
  if (Q + 5 >= FSz) or not DwordAtEquals(Q, $07, $00, $00, $08) then Exit;
  Inc(Q, 4);
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) then Exit;
  Inc(Q, Len);
  if (Q >= FSz) or (ByteAt(Q) <> $FF) then Exit;
  Result := Q + 1;
end;

/// <summary>
///   Type-registry entry ($2A), read for the per-unit type table:
///   <code>
///   $2A NL Name &lt;form&gt; &lt;flags&gt; &lt;third: $00 | $08&gt; [&lt;token:4&gt;] &lt;type: varint&gt; ...
///   </code>
///   type is the number the unit the entry stands in gives the type.
///   third is $08 for the instance of a generic type, which is a type of
///   the unit that instantiates it; its name is the unit of the generic
///   type in braces and the generic type with its arguments
///   ({System.Generics.Collections}TList&lt;System.Integer&gt;). The
///   form bit $80 says that a link token follows -- the token an importing
///   unit's $66 entry for the type carries. The other form bits seen
///   ($40, $20, $10, $08) do not change this head; $40 occurs in Win64
///   files only. flags is not 0 for an entry that stands inside another
///   type (the short-named second entry of a nested type). The bytes behind
///   the number (a location for a type with run-time type information, a
///   member trailer) are not read here.
///   HandleTypeRegistryRecord reads the same record for the file-wide
///   tables.
/// </summary>
procedure TRsmScanner.HandleUnitTypeEntry(P: NativeInt);
const
  FORM_HAS_TOKEN    = $80;
  // Form bits seen: $80 $40 $20 $10 $08. The low three never occur in a
  // real entry, which makes them the filter against chance hits.
  FORM_UNKNOWN_BITS = $07;
  MEMBER_FLAG_MASK  = $36;
  // Third head byte of the entry of a generic instance.
  THIRD_INSTANCE    = $08;

  function IsTypeEntryAscii(AB: Byte): Boolean; inline;
  begin
    Result := RsmIsPrintableAscii(AB) or
      (AB = Ord(':')) or (AB = Ord('{')) or (AB = Ord('}')) or
      (AB = Ord('`')) or (AB = Ord('(')) or (AB = Ord(')'));
  end;

var
  B      : Byte;
  Entry  : TRsmUnitTypeEntry;
  HeadOff: NativeInt;
  I      : Integer;
  NameLen: Integer;
  NameOff: NativeInt;
  Number : UInt64;
  NumLen : Integer;
  NumOff : NativeInt;
  RawLen : Byte;
begin
  if FCurrentSourceFileIdx < 0 then Exit;
  RawLen := ByteAt(P + 1);
  if RawLen = 0 then Exit;
  if RawLen = $FF then
  begin
    if P + 6 >= FSz then Exit;
    NameLen := Integer(DwordAt(P + 2));
    if (NameLen < 255) or (NameLen > 4096) then Exit;
    NameOff := P + 6;
  end
  else
  begin
    NameLen := RawLen;
    NameOff := P + 2;
  end;
  HeadOff := NameOff + NameLen;
  if HeadOff + 8 >= FSz then Exit;
  Entry.Form := ByteAt(HeadOff);
  if (Entry.Form and FORM_UNKNOWN_BITS) <> 0 then Exit;
  Entry.Flags := ByteAt(HeadOff + 1);
  if (Entry.Flags and not MEMBER_FLAG_MASK) <> 0 then Exit;
  // The name of an instance starts with the unit of its generic type in
  // braces; a chance hit with the instance byte has no such name.
  Entry.IsInstance := ByteAt(HeadOff + 2) = THIRD_INSTANCE;
  if Entry.IsInstance then
  begin
    if ByteAt(NameOff) <> Ord('{') then Exit;
  end
  else if ByteAt(HeadOff + 2) <> $00 then Exit;
  I := 0;
  while I < NameLen do
  begin
    B := ByteAt(NameOff + I);
    if B < $80 then
    begin
      if not IsTypeEntryAscii(B) then Exit;
      Inc(I);
    end
    else if (B >= $C2) and (B <= $DF) then
    begin
      if (I + 1 >= NameLen) or ((ByteAt(NameOff + I + 1) and $C0) <> $80) then Exit;
      Inc(I, 2);
    end
    else if (B >= $E0) and (B <= $EF) then
    begin
      if (I + 2 >= NameLen) or
         ((ByteAt(NameOff + I + 1) and $C0) <> $80) or
         ((ByteAt(NameOff + I + 2) and $C0) <> $80) then Exit;
      Inc(I, 3);
    end
    else if (B >= $F0) and (B <= $F4) then
    begin
      if (I + 3 >= NameLen) or
         ((ByteAt(NameOff + I + 1) and $C0) <> $80) or
         ((ByteAt(NameOff + I + 2) and $C0) <> $80) or
         ((ByteAt(NameOff + I + 3) and $C0) <> $80) then Exit;
      Inc(I, 4);
    end
    else
      Exit;
  end;
  NumOff := HeadOff + 3;
  Entry.HasToken := (Entry.Form and FORM_HAS_TOKEN) <> 0;
  Entry.Token := 0;
  if Entry.HasToken then
  begin
    Entry.Token := DwordAt(NumOff);
    Inc(NumOff, 4);
  end;
  if not RsmReadVarUInt(FBuf, FSz, NumOff, Number, NumLen) or
     (Number = 0) or (Number > High(UInt32)) then Exit;
  Entry.SourceFileIdx := FCurrentSourceFileIdx;
  Entry.Number := UInt32(Number);
  Entry.RecordPos := UInt32(P);
  FUnitTypes.AddType(Entry);
end;

/// <summary>
///   Enumeration definition ($43), one per enumerated type a unit declares
///   -- named or not, with or without run-time type information. It stands
///   among the unit's type definitions, has no name of its own and is
///   found through the type number:
///   <code>
///   $43 &lt;rtti: varint&gt; &lt;size: varint&gt; &lt;symbol: varint&gt; &lt;owner type: varint&gt;
///       &lt;first element symbol: varint&gt; &lt;scoped: $00 | $02&gt; &lt;base type: varint&gt;
///       &lt;lowest value: signed varint&gt; &lt;highest value: signed varint&gt; &lt;varint&gt;
///   </code>
///   size is the storage size in bytes (1, 2 or 4), owner the number of the
///   type the enumeration is nested in (0 for none). base type is the
///   number of the enumeration the values belong to. For an enumeration
///   that is its own number, and first element symbol is set. The same
///   record with first element symbol 0 defines a SUBRANGE of the
///   enumeration base type (TLeftRight = taLeftJustify..taRightJustify);
///   the subrange's own number is not in the record, and such a record is
///   skipped here. The elements are the unit's constant records ($25) with
///   the enumeration's type number.
///
///   The tag byte is the letter 'C' and nothing but the field layout marks
///   the record, so this only collects candidates: the layout must parse,
///   the number must be one of the unit's own types and the size must hold
///   the value range. TRsmUnitTypes.Seal keeps the candidates the unit's
///   constants confirm. The record is not consumed.
/// </summary>
procedure TRsmScanner.HandleEnumTypeDefRecord(P: NativeInt);
var
  Def    : TRsmUnitEnumDef;
  Len    : Integer;
  Need   : Integer;
  Q      : NativeInt;
  SizeRaw: Byte;
  Value  : UInt64;
begin
  if P + 12 >= FSz then Exit;
  Q := P + 1;
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) then Exit;
  Inc(Q, Len);
  SizeRaw := ByteAt(Q);
  if (SizeRaw <> $02) and (SizeRaw <> $04) and (SizeRaw <> $08) then Exit;
  Def.Size := SizeRaw shr 1;
  Inc(Q);
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) then Exit;
  Inc(Q, Len);
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) or (Value > High(UInt32)) then Exit;
  Def.OwnerNumber := UInt32(Value);
  Inc(Q, Len);
  // No first element: a subrange of the enumeration, not the enumeration.
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) or (Value = 0) then Exit;
  Inc(Q, Len);
  if Q + 4 >= FSz then Exit;
  case ByteAt(Q) of
    $00: Def.Scoped := False;
    $02: Def.Scoped := True;
  else
    Exit;
  end;
  Inc(Q);
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) or
     (Value <= FCurImportCount) or (Value > High(UInt32)) then Exit;
  Def.Number := UInt32(Value);
  Inc(Q, Len);
  if not RsmReadVarInt(FBuf, FSz, Q, Def.MinValue, Len) then Exit;
  Inc(Q, Len);
  if not RsmReadVarInt(FBuf, FSz, Q, Def.MaxValue, Len) or (Def.MinValue > Def.MaxValue) then Exit;
  Inc(Q, Len);
  if not RsmReadVarUInt(FBuf, FSz, Q, Value, Len) then Exit;
  if (Def.MinValue >= -128) and (Def.MaxValue <= 255) then
    Need := 1
  else if (Def.MinValue >= -32768) and (Def.MaxValue <= 65535) then
    Need := 2
  else
    Need := 4;
  if Def.Size < Need then Exit;
  Def.SourceFileIdx := FCurrentSourceFileIdx;
  Def.RecordPos := UInt32(P);
  FUnitTypes.AddEnumDef(Def);
end;

/// <summary>
///   Enum type-definition record ($03): the AUTHORITATIVE source for
///   a (unit, type) pair's element list in declaration order.
///   <code>
///     $03 NL TypeName $01 $00 $00 $00 $00 &lt;max-ord&gt; $00 $00 $00 $00 $00 $00 $00
///       (&lt;elem-len&gt; &lt;elem-name&gt;) * (max-ord + 1)
///       &lt;unit-len&gt; &lt;unit-name&gt;
///   </code>
///   Two units declaring the same type name produce TWO independent
///   $03 records; the (unit, type) pair disambiguates same-name
///   cross-unit enums that the $2A registry collapses last-wins.
///
///   Doesn't try to advance the dispatcher's P past the unit name --
///   the record's trailer varies. Single-byte advance is fine; the
///   outer loop's $03 dispatch will skip the inner bytes harmlessly.
/// </summary>
procedure TRsmScanner.HandleEnumDefRecord(P: NativeInt);
var
  NameLen: Byte;
  Name   : String;
begin
  NameLen := ByteAt(P + 1);
  if (NameLen < 2) or (NameLen > 40) then Exit;
  if P + 2 + Integer(NameLen) + 13 >= FSz then Exit;
  if (ByteAt(P + 2 + NameLen)      <> $01) or
     (ByteAt(P + 2 + NameLen + 1)  <> $00) or
     (ByteAt(P + 2 + NameLen + 2)  <> $00) or
     (ByteAt(P + 2 + NameLen + 3)  <> $00) or
     (ByteAt(P + 2 + NameLen + 4)  <> $00) or
     (ByteAt(P + 2 + NameLen + 6)  <> $00) or
     (ByteAt(P + 2 + NameLen + 7)  <> $00) or
     (ByteAt(P + 2 + NameLen + 8)  <> $00) or
     (ByteAt(P + 2 + NameLen + 9)  <> $00) or
     (ByteAt(P + 2 + NameLen + 10) <> $00) or
     (ByteAt(P + 2 + NameLen + 11) <> $00) or
     (ByteAt(P + 2 + NameLen + 12) <> $00) then Exit;
  if not ReadIdentifier(P + 1, Name) then Exit;
  // Number of elements = max-ord + 1 (max-ord at payload byte
  // +5 relative to the post-name position).
  var MaxOrd: Integer := ByteAt(P + 2 + NameLen + 5);
  var ElemCount: Integer := MaxOrd + 1;
  // Sanity cap. Real enums rarely exceed ~256 elements; cap
  // generously to bail on a coincidental $03 byte hit.
  if (ElemCount < 1) or (ElemCount > 512) then Exit;
  // The element list follows a VARIABLE-LENGTH zero padding after the
  // `$01 $00 $00 $00 $00 <MaxOrd>` 6-byte prefix. Different Delphi
  // toolchains emit different pad widths: DebugTarget's build emits 7
  // pad bytes (first element at +13), but DPT.exe's build emits 11
  // (first element at +17). Hard-coding +13 made HandleEnumDefRecord
  // read a $00 ElemLen and bail on DPT.rsm, so NONE of its $03 records
  // parsed -- every enum fell through to the lossy $25/$2A synthesis
  // (§6.25). Skip the zero run to the first real ElemLen instead of
  // assuming a fixed header size. The first element's length byte is
  // always in [1, 64] and never $00, so a zero is unambiguously padding.
  var CursorPos: NativeInt := P + 2 + NameLen + 6;
  var PadStop: NativeInt := CursorPos + 32;
  if PadStop > FSz then PadStop := FSz;
  while (CursorPos < PadStop) and (ByteAt(CursorPos) = $00) do
    Inc(CursorPos);
  var Elements: IList<TRsmEnumElement> :=
    Collections.NewPlainList<TRsmEnumElement>;
  for var EI: Integer := 0 to ElemCount - 1 do
  begin
    if CursorPos >= FSz then Exit;
    var ElemLen: Byte := ByteAt(CursorPos);
    if (ElemLen < 1) or (ElemLen > 64) or
       (CursorPos + 1 + ElemLen > FSz) then Exit;
    var ElemName: String;
    if not ReadIdentifier(CursorPos, ElemName) then Exit;
    // Ordinal defaults to list index. The $03 record format is
    // only emitted by the linker for contiguous 0..N-1 enums --
    // sparse / explicit-value enums (<c>type T = (a = 1, b = 5)</c>)
    // skip the $03 channel entirely (see DebugTarget.dpr's
    // TSparseEnum + Test.DPT.Rsm.Scanner.
    // TestSparseEnumResolvesViaEnumConstNames32, plus §4.7/§6.1
    // of DPT.Rsm.Format.md). For sparse enums the per-element
    // ordinals come through the $25 channel and EnumDefs simply
    // doesn't list them.
    var Elem: TRsmEnumElement;
    Elem.Name    := ElemName;
    Elem.Ordinal := EI;
    Elements.Add(Elem);
    CursorPos := CursorPos + 1 + ElemLen;
  end;
  // Unit name comes right after the element list. Optional in
  // theory but in practice always present for user enums.
  var UnitName: String := '';
  if CursorPos < FSz then
  begin
    var UnitLen: Byte := ByteAt(CursorPos);
    if (UnitLen >= 1) and (UnitLen <= 64) and
       (CursorPos + 1 + UnitLen <= FSz) then
      ReadIdentifier(CursorPos, UnitName);
  end;
  var Def: TRsmEnumDef;
  Def.TypeName := Name;
  Def.UnitName := UnitName;
  Def.Elements := Elements;
  Def.Synthesized := False;  // authoritative $03 ENUM_DEF source
  FEnumDecoder.RecordEnumDef(Def);
end;

/// <summary>
///   Type-registry entry ($2A NL Name &lt;body-flag&gt; $00 $00 &lt;primary-id&gt;
///   [&lt;payload&gt;]). The body-flag byte at +0 selects the body shape (NOT
///   the type kind -- see Test.DPT.Rsm.Scanner.
///   Test2ATypeRegistryFlagIsBodyShapeNotKind32 and §4.8 of
///   DPT.Rsm.Format.md). Parses the header + secondary candidate,
///   recovers the owning unit name via a forward-scan when
///   same-compilation $25 constants are pending, then hands the parsed
///   data to FEnumDecoder which performs the primary/secondary bridge,
///   pending-buffer flush, and EnumDef synthesis.
///
///   Doesn't advance the dispatcher's P -- the outer loop's
///   single-byte advance is sufficient; subsequent bytes are
///   re-dispatched harmlessly.
/// </summary>
procedure TRsmScanner.HandleTypeRegistryRecord(P: NativeInt);
var
  NameLen     : Byte;
  Name        : String;
  Primary     : UInt32;
  SecCandidate: UInt32;
  UnitNameSparse: String;
begin
  NameLen := ByteAt(P + 1);
  if (NameLen < 2) or (NameLen > 40) then Exit;
  if P + 2 + Integer(NameLen) + 5 >= FSz then Exit;
  if (ByteAt(P + 2 + NameLen + 1) <> $00) or
     (ByteAt(P + 2 + NameLen + 2) <> $00) then Exit;
  if not ReadIdentifier(P + 1, Name) then Exit;
  Primary :=
    UInt32(ByteAt(P + 2 + NameLen + 3)) or
    (UInt32(ByteAt(P + 2 + NameLen + 4)) shl 8);
  // Only the +7,+8 slot has been observed to consistently
  // hold the secondary id in genuine enum $2A entries.
  SecCandidate := 0;
  if P + 2 + NameLen + 8 < FSz then
    SecCandidate :=
      UInt32(ByteAt(P + 2 + NameLen + 7)) or
      (UInt32(ByteAt(P + 2 + NameLen + 8)) shl 8);
  // Locate the OWNING UNIT via forward-scan only when same-comp
  // $25 constants are actually pending; otherwise the unit name
  // has no consumer and the scan would be wasted work.
  //
  // The unit-init proc carries the owning unit name (a dotted
  // NAMESPACE, e.g. "DPT.Dcu.Diff", "System.Variants"), but it sits at
  // the END of the unit's symbol block -- after the unit's method PROC
  // records. So the FIRST dotted proc after the $2A is usually a class
  // METHOD ("TDcuDiff.ListEntries"), NOT the unit. Grabbing that method
  // as the unit name was the RsmDesk "UnitName: TDcuDiff.ListEntries"
  // defect (§6.25).
  //
  // The unit-init proc is the first dotted proc that is a clean dotted
  // NAMESPACE -- distinguished from the noise between it and the $2A by
  // two rules (verified against DPT.rsm):
  //   * first segment is NOT a Delphi type identifier (T-class,
  //     E-exception or I-interface followed by an uppercase letter),
  //     which rejects method names like "TDcuDiff.ListEntries";
  //   * the name carries no generic angle brackets, which rejects
  //     specialization procs like "Collections.NewList<System.string>".
  // The current unit's methods/specializations all precede its init
  // proc, so the FIRST clean namespace encountered IS the owning unit
  // (no overshoot into the next unit). The window is generous because a
  // large class pushes the init proc far out (TMcpServer ~21 KB). If no
  // clean namespace turns up we fall back to the first dotted proc so
  // the enum is NEVER dropped -- an earlier attempt that dropped the
  // def when no clean unit name was found collapsed DPT.rsm 95 -> 22.
  UnitNameSparse := '';
  if (Primary <> 0) and FEnumDecoder.HasPendingConstants then
  begin
    var Start: NativeInt := P + 2 + NameLen + 5;

    // SYNTHESIS GATE (tight, 1 KB). Synthesise an EnumDef only when a
    // dotted proc sits within 1 KB of the $2A. This is the original
    // gate and it must stay tight: widening it lets many non-enum $2A
    // entries (whose nearest proc is far) flush their pending const
    // pile into a bogus EnumDef -- a 1 KB->64 KB widening alone took
    // DebugTarget 132 -> 166 synthesised defs. The gate is decoupled
    // from the name search below precisely so name quality can improve
    // without changing WHICH entries synthesise.
    var GateName: String := '';
    var Qg: NativeInt := Start;
    var GateStop: NativeInt := Start + 1024;
    if GateStop > FSz - 2 then GateStop := FSz - 2;
    while Qg < GateStop do
    begin
      if ByteAt(Qg) = TRsmTag.PROC_TAG then
      begin
        var GNL: Byte := ByteAt(Qg + 1);
        if (GNL >= 2) and (GNL <= 64) and (Qg + 2 + GNL <= FSz) then
        begin
          var GName: String;
          if ReadIdentifier(Qg + 1, GName) and GName.Contains('.') then
          begin
            GateName := GName;
            Break;
          end;
        end;
      end;
      Inc(Qg);
    end;

    if GateName <> '' then
    begin
      // §6.25 R2 closure: the owning unit is the §4.18 `$70` source-file
      // introducer the scan has already entered (FCurrentSourceFileIdx) --
      // the SAME trusted declaring-unit anchor HandleProcRecord stamps onto
      // procs. Each unit's `$2A` block is immediately preceded by its own
      // `$70` introducer (§4.18 stream layout), so this is the
      // structurally-correct owning unit.
      //
      // This REPLACES the former 1 MB forward "name search" that scanned
      // for the unit-init proc's dotted namespace and used a
      // `T`/`E`/`I`+Upper naming-convention filter to reject method names.
      // That heuristic (a) overshot into unrelated namespaces (TFW
      // `TIdPortList` -> `Winapi.WinSock`, actually `IdGlobal`), (b) could
      // not reject `C`-prefix method names the convention filter didn't
      // cover (`TZUGFeRDXMLObjectTyp` -> `CZUGFeRD….GetSequence` instead of
      // `Base.Xsd.ZUGFeRD.Types`), and (c) fell back to a nearby method
      // when the init proc sat > 1 MB out (the R2 defect). The `$70` anchor
      // fixes all three AND retires the naming-convention crutch.
      //
      // GateName (the nearby dotted proc) remains the fallback ONLY for the
      // rare early-RTL `$2A` with no preceding `$70`
      // (FCurrentSourceFileIdx < 0); every such entry is phantom-filtered
      // downstream (§6.25 (c) / `FilterPhantomEnumDefs`), so the fallback's
      // quality is immaterial. Verified on TFW: all 55 surviving synth
      // enums have FCurrentSourceFileIdx >= 0.
      if (FCurrentSourceFileIdx >= 0) and
         (FCurrentSourceFileIdx < FSourceFiles.Count) then
        UnitNameSparse := FSourceFiles[FCurrentSourceFileIdx].UnitName
      else
        UnitNameSparse := GateName;
    end;
  end;
  FEnumDecoder.RecordTypeRegistry(Primary, SecCandidate, Name,
    UnitNameSparse);
end;

/// <summary>
///   §6.21 cross-unit symbol-import segment introducer. Layout:
///
///   <code>
///     $64 &lt;NL: u8&gt; &lt;UnitName&gt; $00 $00 $00
///     (
///       $66 &lt;NL: u8&gt; &lt;TypeName&gt;   &lt;4-byte LE token&gt;
///       $67 &lt;NL: u8&gt; &lt;SymbolName&gt; &lt;4-byte LE token&gt;
///       $70 &lt;NL: u8&gt; &lt;FileName&gt;   &lt;4-byte LE token&gt;
///     )*
///     $63                                          &lt;- SCOPE_END (optional)
///   </code>
///
///   Structural anchor: the three trailing zero bytes immediately after
///   the unit name. Without them an incidental $64 byte inside another
///   record's payload would fire here, so we reject the open and fall
///   through to the dispatcher's single-byte advance.
///
///   Each $66/$67/$70 entry's payload is a 4-byte little-endian OPAQUE
///   LINKER TOKEN (NOT an image RVA -- a former §6.29 side-item
///   mislabelled it): it matches the $2A entry body bytes +3..+6 for $66,
///   and the §4.6.2 $25 enum-constant token (per-element +3 stride) for
///   $67 enum-element siblings. Its magnitude exceeds the image size, so
///   no address arithmetic applies.
///
///   Bail conditions inside the segment walk:
///   <list type="bullet">
///     <item>Hit $63 SCOPE_END -- normal close; consume the byte.</item>
///     <item>Hit a tag outside {$66, $67, $70, $63} -- segment ended without
///     an explicit close (the next thing on the wire is some other
///     record); leave P pointing at that byte, the outer dispatcher
///     reroutes.</item>
///     <item>Inner entry's name length is out of [1..64] or name fails the
///     printable-ASCII validator -- treat as the segment ending here
///     (the same gracefulness the rest of the scanner has).</item>
///     <item>Payload all-zero ($00 $00 $00 $00) -- reject, to dodge false
///     positives where a long zero run mimics the shape.</item>
///   </list>
///
///   Perf note: $64 is a VERY common byte value in real .rsm files
///   (TFW.rsm has tens of thousands of incidental $64 bytes inside
///   proc-address payloads, type-id bytes, ordinal slots, etc.). The
///   fast-reject path therefore uses direct PByte arithmetic instead
///   of going through ByteAt's call indirection, and bails as soon as
///   the length byte or the trailing-zero anchor disagrees. Only the
///   genuine anchors (a few thousand in TFW) go through the heavier
///   ReadIdentifier validator and the entry walk.
/// </summary>
function TRsmScanner.HandleUnitUseIntroRecord(var P: NativeInt): Boolean;
const
  REF_TYPE   = TRsmTag.UNIT_USE_TYPE;
  REF_SYMBOL = TRsmTag.UNIT_USE_SYMBOL;
  REF_FILE   = TRsmTag.UNIT_USE_FILE;
var
  NameLen: Byte;
  UnitName: String;
  Q       : NativeInt;
  Seg     : TRsmUnitUseSegment;
  Tag     : Byte;
  EntryLen: Byte;
  EntryName: String;
  EntryPayloadOff: NativeInt;
  LinkToken: UInt32;
  Ref     : TRsmUnitUseRef;
  AnchorPtr: PByte;
begin
  Result := False;
  if P + 5 >= FSz then Exit;
  // Direct buffer access for the fast-reject path: 4 byte reads + a
  // length-byte range check, all without method-call indirection.
  NameLen := (FBuf + P + 1)^;
  if (NameLen < 1) or (NameLen > 64) then Exit;
  if P + 2 + Integer(NameLen) + 3 > FSz then Exit;
  // The trailing three zero bytes are the structural anchor.
  AnchorPtr := FBuf + P + 2 + NameLen;
  if (AnchorPtr[0] <> $00) or (AnchorPtr[1] <> $00) or
     (AnchorPtr[2] <> $00) then Exit;
  // Past the fast-reject gate: validate the name with the standard
  // printable-ASCII walker.
  if not ReadIdentifier(P + 1, UnitName) then Exit;

  Seg.UnitName      := UnitName;
  Seg.StartOffset   := NativeUInt(P);
  // §4.17: attribute this segment to the source-file (`$70`) record
  // that most recently introduced the surrounding `$64` run. -1 when
  // no `$70` preceded it (no orphans observed in practice -- see §4.17).
  Seg.SourceFileIdx := FCurrentSourceFileIdx;
  Seg.Refs          := Collections.NewPlainList<TRsmUnitUseRef>;

  Q := P + 2 + Integer(NameLen) + 3;
  while Q + 1 < FSz do
  begin
    Tag := ByteAt(Q);
    if Tag = TRsmTag.SCOPE_END then
    begin
      // Consume the SCOPE_END and stop.
      Inc(Q);
      Break;
    end;
    if (Tag <> REF_TYPE) and (Tag <> REF_SYMBOL) and (Tag <> REF_FILE) then
      Break;
    EntryLen := ByteAt(Q + 1);
    if (EntryLen < 1) or (EntryLen > 64) then Break;
    EntryPayloadOff := Q + 2 + Integer(EntryLen);
    if EntryPayloadOff + 4 > FSz then Break;
    if not ReadIdentifier(Q + 1, EntryName) then Break;
    // Reject all-zero payload as a structural anchor for "this byte
    // run isn't an entry, the segment ended one tag ago".
    if DwordAtEquals(EntryPayloadOff, 0, 0, 0, 0) then
      Break;
    LinkToken := UInt32(ByteAt(EntryPayloadOff))            or
           (UInt32(ByteAt(EntryPayloadOff + 1)) shl 8)  or
           (UInt32(ByteAt(EntryPayloadOff + 2)) shl 16) or
           (UInt32(ByteAt(EntryPayloadOff + 3)) shl 24);
    Ref.Name := EntryName;
    Ref.LinkToken := LinkToken;
    case Tag of
      REF_TYPE  : Ref.Kind := uukType;
      REF_SYMBOL: Ref.Kind := uukSymbol;
    else
      Ref.Kind := uukFile;
    end;
    Seg.Refs.Add(Ref);
    Q := EntryPayloadOff + 4;
  end;

  FUnitUseSegments.Add(Seg);
  P := Q;
  Result := True;
end;

/// <summary>
///   §4.17 / §4.18: derive the Delphi unit name from a $70 source-file
///   name by stripping the directory prefix and the source extension.
///   The program/package main file arrives as a FULL path with a .dpr /
///   .dpk extension, so the directory strip is what turns
///   C:\...\DebugTarget.dpr into DebugTarget. Dotted unit names
///   (System.SysConst.pas -&gt; System.SysConst) survive because only the
///   exact trailing extension is removed, never the last dot.
/// </summary>
function SourceFileToUnitName(const AFile: String): String;
var
  D: Integer;
begin
  Result := AFile;
  D := LastDelimiter('\/:', Result);
  if D > 0 then
    Result := Copy(Result, D + 1, MaxInt);
  if Length(Result) >= 4 then
  begin
    var Ext: String := LowerCase(Copy(Result, Length(Result) - 3, 4));
    if (Ext = '.pas') or (Ext = '.inc') or
       (Ext = '.dpr') or (Ext = '.dpk') then
      SetLength(Result, Length(Result) - 4);
  end;
end;

/// <summary>
///   §4.17 / §4.18: a standalone $70 &lt;SourceFile&gt; &lt;token:4&gt; $00 record that
///   INTRODUCES the run of records belonging to the unit whose source
///   file this is. Shape + tight anchor:
///
///   <code>
///     $70 &lt;NL&gt; &lt;SourceFile .pas/.inc/.dpr/.dpk&gt; &lt;token:4 LE&gt; $00 (\$64|\$65)...
///                                                              ^ next opener
///   </code>
///
///   Two introducer flavours share this shape:
///   <list type="bullet">
///     <item>an IMPORTED unit's uses-block, followed by $00 $64 (the $64
///     import-segment opener) — the §4.17 case;</item>
///     <item>the PROGRAM / package main file, carried as a FULL path with a
///     .dpr / .dpk extension and followed by $00 $65 (the used-unit
///     list opener) — the §4.18 case that anchors the program module's
///     procs to the program unit. (The former §6.28 rejected this and
///     so froze the cursor on the last imported .pas, mis-attributing
///     every program proc.)</item>
///   </list>
///
///   The trailing $00 then a $64/$65 byte is what distinguishes an
///   introducer from an incidental $70 byte. System.pas is the one
///   .pas introducer followed by $65 (it imports no type, see below).
///   On a hit we record/dedup the source file, set
///   FCurrentSourceFileIdx, and advance P to the $64 so the dispatcher
///   hands it to HandleUnitUseIntroRecord, which stamps the segment's
///   SourceFileIdx (a $65 has no handler and is stepped over).
/// </summary>
function TRsmScanner.HandleSourceFileIntroRecord(var P: NativeInt): Boolean;
var
  NameLen   : Byte;
  FileName  : String;
  PayloadOff: NativeInt;
  LinkToken : UInt32;
  UnitName  : String;
  LowerKey  : String;
  Idx       : Integer;
  SF        : TRsmSourceFile;
  ExtLower  : String;

  // A source-file name may be a bare basename (an imported unit's
  // .pas/.inc, all identifier chars) OR a FULL path (the program /
  // package main file's .dpr/.dpk), which additionally contains
  // path separators, a drive colon, and spaces (e.g.
  // C:\Program Files (x86)\...). The global identifier validator
  // rejects those, so read the name here with a path-aware charset.
  // Kept LOCAL to this handler so the identifier alphabet used by
  // every other record stays unchanged.
  function ReadSourceFileName(ALen: Byte; out AName: String): Boolean;
  var
    I: Integer;
    B: Byte;
  begin
    Result := False;
    AName := '';
    for I := 0 to ALen - 1 do
    begin
      B := ByteAt(P + 2 + I);
      if RsmIsPrintableAscii(B) or (B = Ord('\')) or (B = Ord('/')) or
         (B = Ord(':')) or (B = Ord(' ')) or (B = Ord('(')) or
         (B = Ord(')')) or (B = Ord('-')) then
        AName := AName + Chr(B)
      else
        Exit;
    end;
    Result := AName <> '';
  end;

begin
  Result := False;
  NameLen := ByteAt(P + 1);
  // The name takes whatever one length byte can say. A cap below that
  // drops the unit: its records then count as part of the unit in front
  // of it (a file name of 67 characters did that in a large program).
  // $FF is no length -- it announces a 32-bit one, a form no sample has
  // shown for a source file yet.
  if (NameLen < 1) or (NameLen = $FF) then Exit;
  PayloadOff := P + 2 + Integer(NameLen);     // 4-byte token starts here
  // Need token(4) + trailer(1) + the introducing $64/$65 (1) in range.
  if PayloadOff + 5 >= FSz then Exit;
  if ByteAt(PayloadOff + 4) <> $00 then Exit;
  if not ReadSourceFileName(NameLen, FileName) then Exit;
  // Tight extension gate: only a real Delphi source file introduces a
  // uses-block. .pas/.inc cover units/includes; .dpr/.dpk cover the
  // program / package main file (carried as a full path).
  if Length(FileName) < 5 then Exit;
  ExtLower := LowerCase(Copy(FileName, Length(FileName) - 3, 4));
  // The introducer-follower byte (at PayloadOff+5) distinguishes the
  // two flavours and is gated PER EXTENSION so the widening is
  // surgical:
  //   * an IMPORTED unit's .pas/.inc uses-block is followed by a $64
  //     import-segment opener (UNIT_USE_INTRO) -- the §4.17 case.
  //     System.pas alone is followed by $65: it imports no type, only
  //     symbols of SysInit, and those stand in a $65 segment. It is
  //     recorded like every other unit -- the types every unit imports
  //     from System (Integer, Boolean, the System enums) are declared
  //     in its block and can only be followed there.
  //   * the PROGRAM / package main file (.dpr/.dpk, full path) is
  //     followed by a $65 used-unit list -- the §4.18 case that anchors
  //     the program module's procs to the program unit. (The former
  //     §6.28 rejected this and so froze the cursor on the last
  //     imported .pas.)
  if (ExtLower = '.pas') or (ExtLower = '.inc') then
  begin
    if (ByteAt(PayloadOff + 5) <> TRsmTag.UNIT_USE_INTRO) and
       (ByteAt(PayloadOff + 5) <> TRsmTag.USED_UNIT_LIST) then Exit;
  end
  else if (ExtLower = '.dpr') or (ExtLower = '.dpk') then
  begin
    if ByteAt(PayloadOff + 5) <> TRsmTag.USED_UNIT_LIST then Exit;
  end
  else
    Exit;

  LinkToken := UInt32(ByteAt(PayloadOff))             or
         (UInt32(ByteAt(PayloadOff + 1)) shl 8)  or
         (UInt32(ByteAt(PayloadOff + 2)) shl 16) or
         (UInt32(ByteAt(PayloadOff + 3)) shl 24);
  UnitName := SourceFileToUnitName(FileName);
  LowerKey := IdentifierKey(UnitName);
  if not FSourceFileByName.TryGetValue(LowerKey, Idx) then
  begin
    SF.SourceFile  := FileName;
    SF.UnitName    := UnitName;
    SF.StartOffset := NativeUInt(P);
    SF.LinkToken   := LinkToken;
    // The import block opens right behind the introducer; its type
    // entries are what this unit's type indices count through.
    SF.ImportBlockOffset := NativeUInt(PayloadOff + 5);
    CollectTypeImports(PayloadOff + 5, SF.TypeImportOffsets, SF.TypeImportSegments,
      SF.TypeImportsComplete);
    FSourceFiles.Add(SF);
    Idx := FSourceFiles.Count - 1;
    FSourceFileByName[LowerKey] := Idx;
    if (FProgramSourceFileIdx < 0) and ((ExtLower = '.dpr') or (ExtLower = '.dpk')) then
      FProgramSourceFileIdx := Idx;
  end
  else
    SF := FSourceFiles[Idx];
  FCurrentSourceFileIdx := Idx;
  // The numbers count within a unit: constants of the previous unit that
  // no routine claimed stay unclaimed.
  FPendingRoutineConsts.Clear;
  FCurImportCount := UInt32(Length(SF.TypeImportOffsets));
  FCurImportsComplete := SF.TypeImportsComplete;
  // Advance to the introducing $64; the dispatcher handles it next
  // (Continue, no Inc) and stamps the segment's SourceFileIdx.
  P := PayloadOff + 5;
  Result := True;
end;

/// <summary>
///   Walks a unit's import block (DPT.Rsm.Format.md §4.17) and returns the
///   stream offsets of its type-import entries in order. The block is a run
///   of segments, one per unit the importer takes symbols from:
///   <code>
///   ($64 | $65) NL UnitName &lt;varint&gt; 00 00
///     $66 NL TypeName   &lt;token:4&gt;            imported type        (counts)
///     $6E NL BaseName   &lt;varint&gt; &lt;token:4&gt;   imported alias type  (counts)
///     $67 NL SymbolName &lt;token:4&gt;            imported symbol
///     $9F &lt;token:4&gt;                          unnamed reference
///     $9C ($08 &lt;varint&gt; &lt;varint len&gt; &lt;text&gt;)* $FF   directive text
///   $63
///   </code>
///   A name longer than 254 bytes is written as $FF and a 32-bit length.
///   Only the $66 and $6E entries take a type index; the first of them is
///   index 1. The block ends where the unit's own records ($35) or its
///   DLL-import segments ($68 / $6F, which list no types) begin; then
///   AComplete is True. Any other byte ends the walk with AComplete False
///   and the entries collected so far, which stay valid because nothing
///   behind them can change their numbers. ASegments holds, for each
///   entry, the offset of the segment header it stands under -- the unit
///   that declares the type. This walk only reads: the dispatcher still
///   hands the segments to HandleUnitUseIntroRecord.
/// </summary>
procedure TRsmScanner.CollectTypeImports(ABlockPos: NativeInt;
  out AOffsets, ASegments: TArray<NativeUInt>; out AComplete: Boolean);
var
  FoundPos: NativeInt;
begin
  WalkImportBlock(ABlockPos, '', AOffsets, ASegments, AComplete, 0, FoundPos);
end;

/// <summary>
///   The unit from which the unit ASourceFileIdx imports the symbol
///   ASymbolName (a variable, constant or routine; the name as declared):
///   the name in the header of the segment whose $67 entry names the
///   symbol. Empty when the unit's import block has no such entry -- the
///   unit does not refer to a symbol of that name in another unit.
/// </summary>
function TRsmScanner.SymbolImportUnit(ASourceFileIdx: Integer; const ASymbolName: String): String;
var
  Complete: Boolean;
  FoundPos: NativeInt;
  Offsets : TArray<NativeUInt>;
  SegPos  : NativeInt;
  Segments: TArray<NativeUInt>;
begin
  Result := '';
  if (FBuf = nil) or (ASourceFileIdx < 0) or (ASourceFileIdx >= FSourceFiles.Count) or
     (ASymbolName = '') then Exit;
  SegPos := WalkImportBlock(NativeInt(FSourceFiles[ASourceFileIdx].ImportBlockOffset),
    UTF8Encode(ASymbolName), Offsets, Segments, Complete, 0, FoundPos);
  if SegPos >= 0 then
    Result := TypeImportName(NativeUInt(SegPos));
end;

/// <summary>
///   The declaration of another unit that the unit ASourceFileIdx refers
///   to under the number ANumber. The declarations of a unit are numbered
///   in the order of its records, and the records of the import block come
///   first: every segment header and every entry with a name ($66, $6E,
///   $67) takes the next number, the first of them the number 2; the
///   unnamed reference ($9F) and the directive text ($9C) take none.
///   ATag is the tag of the record -- $66 or $6E for a type, $67 for a
///   variable, constant or routine, $64 or $65 for a unit as a whole --,
///   AName its name as the importing unit writes it (a method with the
///   name of its type in front) and AUnitName the unit that declares it.
///   False for a number that is none of the import block: 0, 1, or a
///   declaration of the unit itself.
/// </summary>
function TRsmScanner.ImportedDeclaration(ASourceFileIdx: Integer; ANumber: UInt32; out ATag: Byte;
  out AName, AUnitName: String): Boolean;
var
  Complete: Boolean;
  FoundPos: NativeInt;
  Offsets : TArray<NativeUInt>;
  SegPos  : NativeInt;
  Segments: TArray<NativeUInt>;
begin
  Result := False;
  ATag := 0;
  AName := '';
  AUnitName := '';
  if (FBuf = nil) or (ASourceFileIdx < 0) or (ASourceFileIdx >= FSourceFiles.Count) or
     (ANumber < 2) then Exit;
  SegPos := WalkImportBlock(NativeInt(FSourceFiles[ASourceFileIdx].ImportBlockOffset), '',
    Offsets, Segments, Complete, ANumber, FoundPos);
  if (SegPos < 0) or (FoundPos < 0) then Exit;
  ATag := ByteAt(FoundPos);
  AName := TypeImportName(NativeUInt(FoundPos));
  AUnitName := TypeImportName(NativeUInt(SegPos));
  Result := AName <> '';
end;

/// <summary>
///   Reads the definition of the type <paramref name="ANumber"/> of the
///   unit <paramref name="ASourceFileIdx"/> as ReadTypeDef does and
///   returns the members of a class, record, object, helper or interface.
/// </summary>
function TRsmScanner.ReadTypeDefMembers(ASourceFileIdx: Integer; ANumber: UInt32; out ADef: TRsmTypeDef;
  out AMembers: TArray<TRsmTypeDefMember>): Boolean;
var
  Pos: NativeUInt;
begin
  ADef := Default(TRsmTypeDef);
  AMembers := nil;
  Result := FUnitTypes.FindTypeDef(ASourceFileIdx, ANumber, Pos) and
    FTypeDefScanner.Walker.ReadMembers(NativeInt(Pos), ADef, AMembers);
end;

/// <summary>
///   The name of a member ReadTypeDefMembers returned.
/// </summary>
function TRsmScanner.TypeDefMemberName(const AMember: TRsmTypeDefMember): String;
begin
  Result := FTypeDefScanner.Walker.MemberName(AMember);
end;

/// <summary>
///   The walk behind CollectTypeImports and SymbolImportUnit. With an
///   empty AFindSymbol it collects the type-import entries as described
///   there and returns -1. With a symbol name it collects nothing and
///   returns the offset of the header of the first segment that has a $67
///   entry of exactly that name, -1 when the block has none.
/// </summary>
function TRsmScanner.WalkImportBlock(ABlockPos: NativeInt; const AFindSymbol: RawByteString;
  out AOffsets, ASegments: TArray<NativeUInt>; out AComplete: Boolean;
  AFindNumber: UInt32; out AFoundPos: NativeInt): NativeInt;
const
  SEG_UNIT      = TRsmTag.UNIT_USE_INTRO;   // $64
  SEG_USED_UNIT = TRsmTag.USED_UNIT_LIST;   // $65
  ENT_TYPE      = TRsmTag.UNIT_USE_TYPE;    // $66
  ENT_SYMBOL    = TRsmTag.UNIT_USE_SYMBOL;  // $67
  ENT_ALIAS     = $6E;
  ENT_UNNAMED   = $9F;
  ENT_DIRECTIVE = $9C;
  SEG_DLL_A     = $68;
  SEG_DLL_B     = $6F;
  OWN_RECORDS   = $35;
  MaxNameLen    = 4096;
var
  Count    : Integer;
  Number   : UInt32;
  Q        : NativeInt;
  Searching: Boolean;
  SegPos   : NativeInt;
  Tag      : Byte;

  // Skips a length-prefixed name; APos is left behind it.
  function SkipName(var APos: NativeInt): Boolean;
  var
    I  : NativeInt;
    Len: NativeInt;
  begin
    Result := False;
    if APos >= FSz then Exit;
    Len := ByteAt(APos);
    Inc(APos);
    if Len = $FF then
    begin
      if APos + 4 > FSz then Exit;
      Len := NativeInt(DwordAt(APos));
      Inc(APos, 4);
    end;
    if (Len < 1) or (Len > MaxNameLen) or (APos + Len > FSz) then Exit;
    for I := 0 to Len - 1 do
      if ByteAt(APos + I) < $20 then Exit;
    Inc(APos, Len);
    Result := True;
  end;

  // Skips one prefix varint.
  function SkipVarInt(var APos: NativeInt): Boolean;
  var
    Len  : Integer;
    Value: UInt64;
  begin
    Result := RsmReadVarUInt(FBuf, FSz, APos, Value, Len);
    if Result then
      Inc(APos, Len);
  end;

  // Skips the directive item whose $9C tag is at APos.
  function SkipDirective(var APos: NativeInt): Boolean;
  var
    Len    : Integer;
    TextLen: UInt64;
  begin
    Result := False;
    Inc(APos);
    while APos < FSz do
    begin
      if ByteAt(APos) = $FF then
      begin
        Inc(APos);
        Exit(True);
      end;
      if ByteAt(APos) <> $08 then Exit;
      Inc(APos);
      if not SkipVarInt(APos) then Exit;
      if not RsmReadVarUInt(FBuf, FSz, APos, TextLen, Len) then Exit;
      Inc(APos, Len);
      if (TextLen > MaxNameLen) or (APos + NativeInt(TextLen) > FSz) then Exit;
      Inc(APos, NativeInt(TextLen));
    end;
  end;

  procedure AddEntry(APos: NativeInt);
  begin
    if Count = Length(AOffsets) then
    begin
      SetLength(AOffsets, Count * 2 + 16);
      SetLength(ASegments, Length(AOffsets));
    end;
    AOffsets[Count] := NativeUInt(APos);
    ASegments[Count] := NativeUInt(SegPos);
    Inc(Count);
  end;

  // Whether the name of the entry whose tag is at APos is AFindSymbol.
  function IsWantedSymbol(APos: NativeInt): Boolean;
  var
    Len: NativeInt;
  begin
    Result := False;
    if APos + 2 > FSz then Exit;
    Len := ByteAt(APos + 1);
    if (Len <> Length(AFindSymbol)) or (APos + 2 + Len > FSz) then Exit;
    Result := CompareMem(FBuf + APos + 2, Pointer(AFindSymbol), Len);
  end;

begin
  Result := -1;
  AOffsets := nil;
  ASegments := nil;
  AComplete := False;
  AFoundPos := -1;
  Count := 0;
  // The declarations of a unit are numbered from 2 on; the first record
  // of the import block is the first of them.
  Number := 1;
  Q := ABlockPos;
  SegPos := ABlockPos;
  Searching := (AFindSymbol <> '') or (AFindNumber <> 0);
  try
    while Q + 1 < FSz do
    begin
      Tag := ByteAt(Q);
      if (Tag = OWN_RECORDS) or (Tag = SEG_DLL_A) or (Tag = SEG_DLL_B) then
      begin
        AComplete := True;
        Exit;
      end;
      if (Tag <> SEG_UNIT) and (Tag <> SEG_USED_UNIT) then Exit;
      // Segment header: unit name, a varint, two zero bytes.
      SegPos := Q;
      Inc(Q);
      if not SkipName(Q) then Exit;
      if not SkipVarInt(Q) then Exit;
      if (Q + 2 > FSz) or (ByteAt(Q) <> 0) or (ByteAt(Q + 1) <> 0) then Exit;
      Inc(Q, 2);
      Inc(Number);
      if Number = AFindNumber then
      begin
        AFoundPos := SegPos;
        Exit(SegPos);
      end;
      // Entries up to the segment's $63.
      while True do
      begin
        if Q >= FSz then Exit;
        Tag := ByteAt(Q);
        if Tag = TRsmTag.SCOPE_END then
        begin
          Inc(Q);
          Break;
        end;
        case Tag of
          ENT_TYPE, ENT_SYMBOL, ENT_ALIAS:
          begin
            var EntryPos: NativeInt := Q;
            Inc(Q);
            if not SkipName(Q) then Exit;
            if (Tag = ENT_ALIAS) and not SkipVarInt(Q) then Exit;
            if Q + 4 > FSz then Exit;
            Inc(Q, 4);
            Inc(Number);
            if Number = AFindNumber then
            begin
              AFoundPos := EntryPos;
              Exit(SegPos);
            end;
            if Searching then
            begin
              if (AFindSymbol <> '') and (Tag = ENT_SYMBOL) and IsWantedSymbol(EntryPos) then
                Exit(SegPos);
            end
            else if Tag <> ENT_SYMBOL then
              AddEntry(EntryPos);
          end;
          ENT_UNNAMED:
          begin
            if Q + 5 > FSz then Exit;
            Inc(Q, 5);
          end;
          ENT_DIRECTIVE:
            if not SkipDirective(Q) then Exit;
        else
          Exit;
        end;
      end;
    end;
  finally
    SetLength(AOffsets, Count);
    SetLength(ASegments, Count);
  end;
end;

function TRsmScanner.TypeImportName(AEntryPos: NativeUInt): String;
var
  Len: NativeInt;
  P  : NativeInt;
  Raw: RawByteString;
begin
  Result := '';
  P := NativeInt(AEntryPos) + 1;
  if (FBuf = nil) or (P < 1) or (P >= FSz) then Exit;
  Len := ByteAt(P);
  Inc(P);
  if Len = $FF then
  begin
    if P + 4 > FSz then Exit;
    Len := NativeInt(DwordAt(P));
    Inc(P, 4);
  end;
  if (Len < 1) or (Len > 4096) or (P + Len > FSz) then Exit;
  SetString(Raw, PAnsiChar(FBuf + P), Len);
  Result := UTF8ToString(Raw);
end;

/// <summary>
///   The link token of the type-import entry at AEntryPos: the four bytes
///   behind the name of a $66 entry, behind the name and one varint of a
///   $6E entry. The registry entry ($2A) of the type in the unit that
///   declares it carries the same token.
/// </summary>
function TRsmScanner.TypeImportToken(AEntryPos: NativeUInt; out AToken: UInt32): Boolean;
var
  Len   : NativeInt;
  P     : NativeInt;
  Value : UInt64;
  VarLen: Integer;
begin
  Result := False;
  AToken := 0;
  P := NativeInt(AEntryPos);
  if (FBuf = nil) or (P < 0) or (P + 2 >= FSz) then Exit;
  var Tag: Byte := ByteAt(P);
  Inc(P);
  Len := ByteAt(P);
  Inc(P);
  if Len = $FF then
  begin
    if P + 4 > FSz then Exit;
    Len := NativeInt(DwordAt(P));
    Inc(P, 4);
  end;
  if (Len < 1) or (Len > 4096) or (P + Len > FSz) then Exit;
  Inc(P, Len);
  if Tag = $6E then
  begin
    if not RsmReadVarUInt(FBuf, FSz, P, Value, VarLen) then Exit;
    Inc(P, VarLen);
  end
  else if Tag <> TRsmTag.UNIT_USE_TYPE then
    Exit;
  if P + 4 > FSz then Exit;
  AToken := DwordAt(P);
  Result := True;
end;

/// <summary>
///   Index of the source-file record of the unit AUnitName, -1 when the
///   file has none (the System unit, a unit without debug information).
/// </summary>
function TRsmScanner.FindSourceFileByUnitName(const AUnitName: String): Integer;
begin
  if not FSourceFileByName.TryGetValue(IdentifierKey(AUnitName), Result) then
    Result := -1;
end;

/// <summary>
///   Index of the source-file record whose unit block the stream offset
///   AOffset lies in: the last record that starts at or before it. A unit's
///   records form one block that runs to the next unit's introducer, and
///   the introducers are recorded in stream order. -1 for an offset before
///   the first introducer.
/// </summary>
function TRsmScanner.FindSourceFileAt(AOffset: NativeUInt): Integer;
var
  Hi, Lo, Mid: Integer;
begin
  Lo := 0;
  Hi := FSourceFiles.Count;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if FSourceFiles[Mid].StartOffset <= AOffset then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  Result := Lo - 1;
end;

/// <summary>
///   Walk the RSM symbol stream and dispatch each record to its
///   per-tag handler. Handlers update P themselves when they
///   successfully consume a record and return True; on rejection
///   they leave P untouched and return False, so the outer loop
///   falls through to the single-byte advance below. Tag-byte
///   definitions live in &lt;see cref="TRsmTag"/&gt; (in DPT.Rsm.Model);
///   locally aliased here so the case-labels stay readable.
///
///   FScanSeenLocalSinceProc guards SCOPE_END from closing the
///   proc scope while we're still inside the proc's address-
///   payload bytes. The $A0 sub-form's payload runs ~18 bytes of
///   essentially arbitrary data (timestamp/type-ref/encoded VA/
///   trailer) and on large binaries routinely contains a $63 byte.
///   Without this guard, an incidental $63 would fire SCOPE_END
///   BEFORE the first real param/local record had been read -- on
///   TFW every class-method's Self / params silently vanished. The
///   flag flips True only once we've actually parsed a local-
///   shaped record ($20 / $21 / $22) since the last PROC_TAG.
/// </summary>
procedure TRsmScanner.ScanSymbolStream;
const
  PROC_TAG          = TRsmTag.PROC_TAG;
  LOCAL_TAG         = TRsmTag.LOCAL_TAG;
  PARAM_TAG         = TRsmTag.PARAM_TAG;
  REGVAR_TAG        = TRsmTag.REGVAR_TAG;
  RESULT_TAG        = TRsmTag.RESULT_TAG;
  GLOBAL_PRIM_TAG   = TRsmTag.GLOBAL_PRIM_TAG;
  ENUM_CONST_TAG    = TRsmTag.ENUM_CONST_TAG;
  TYPE_REGISTRY_TAG = TRsmTag.TYPE_REGISTRY_TAG;
  ENUM_DEF_TAG      = TRsmTag.ENUM_DEF_TAG;
  ENUM_TYPE_DEF_TAG = TRsmTag.ENUM_TYPE_DEF_TAG;
  UNIT_USE_INTRO    = TRsmTag.UNIT_USE_INTRO;
  UNIT_USE_FILE     = TRsmTag.UNIT_USE_FILE;
  SCOPE_END         = TRsmTag.SCOPE_END;
var
  P  : NativeInt;
  Tag: Byte;
begin
  FScanInProc := False;
  FScanSeenLocalSinceProc := False;
  FScanRegParam := 0;
  FScanProcIdx := -1;
  FTrailerWalker.Init(FBuf, FSz);
  FPendingRoutineConsts.Clear;
  FCurrentSourceFileIdx := -1;
  FCurImportCount := 0;
  FCurImportsComplete := False;
  FProgramSourceFileIdx := -1;
  P := 0;
  while P + 2 < FSz do
  begin
    Tag := ByteAt(P);
    case Tag of
      PROC_TAG:
        if HandleProcRecord(P) then Continue;
      PARAM_TAG, REGVAR_TAG, RESULT_TAG:
        if FScanInProc and (FProcs.Count > 0) and
           HandleParamRecord(P) then Continue;
      LOCAL_TAG:
        if FScanInProc and (FProcs.Count > 0) then
        begin
          if HandleLocalRecord(P) then Continue;
        end
        else if not FScanInProc then
        begin
          if HandleModuleGlobalLocalTagRecord(P) then Continue;
        end;
      GLOBAL_PRIM_TAG:
        if HandleGlobalPrimRecord(P) then Continue;
      ENUM_CONST_TAG:
        if HandleEnumConstantRecord(P) then Continue;
      ENUM_DEF_TAG:
        HandleEnumDefRecord(P);
      TYPE_REGISTRY_TAG:
      begin
        HandleUnitTypeEntry(P);
        HandleTypeRegistryRecord(P);
      end;
      ENUM_TYPE_DEF_TAG:
        if FCurImportsComplete then
          HandleEnumTypeDefRecord(P);
      UNIT_USE_INTRO:
        if HandleUnitUseIntroRecord(P) then Continue;
      UNIT_USE_FILE:
        if HandleSourceFileIntroRecord(P) then Continue;
      SCOPE_END:
        if FScanSeenLocalSinceProc then
        begin
          FScanInProc := False;
          FScanSeenLocalSinceProc := False;
        end;
    end;
    Inc(P);
  end;
  FUnitTypes.Seal(FBuf, FSz, FSourceFiles.Count);
  PublishProgramEnums;
end;

/// <summary>
///   Finds the type definitions of every unit whose type imports were read
///   completely -- only then is the number of the unit's first own type
///   known -- and stores their positions in the per-unit type table
///   (TRsmTypeDefScanner.ScanUnit). Runs behind ScanSymbolStream, which
///   seals that table. See DPT.Rsm.Format.md, type definitions of a unit.
/// </summary>
procedure TRsmScanner.ScanTypeDefinitions;
var
  EndOff : NativeInt;
  Hi     : Integer;
  LastRec: TArray<NativeInt>;
  Lo     : Integer;
  Mid    : Integer;
  Pos    : NativeInt;
  SF     : TRsmSourceFile;
begin
  FTypeDefScanner.Init(FBuf, FSz);
  // The record of the last routine of each unit: the run of definitions
  // follows the routines, so the search can start there.
  SetLength(LastRec, FSourceFiles.Count);
  for var I: Integer := 0 to High(LastRec) do
    LastRec[I] := -1;
  for var I: Integer := 0 to FProcs.Count - 1 do
  begin
    Pos := NativeInt(FProcs[I].StreamOffset);
    // The unit whose block holds the record: the last one that starts at
    // or in front of it.
    Lo := 0;
    Hi := FSourceFiles.Count - 1;
    while Lo < Hi do
    begin
      Mid := (Lo + Hi + 1) shr 1;
      if NativeInt(FSourceFiles[Mid].StartOffset) <= Pos then
        Lo := Mid
      else
        Hi := Mid - 1;
    end;
    if (Hi >= 0) and (NativeInt(FSourceFiles[Lo].StartOffset) <= Pos) and (Pos > LastRec[Lo]) then
      LastRec[Lo] := Pos;
  end;
  for var I: Integer := 0 to FSourceFiles.Count - 1 do
  begin
    SF := FSourceFiles[I];
    if not SF.TypeImportsComplete then Continue;
    if I + 1 < FSourceFiles.Count then
      EndOff := NativeInt(FSourceFiles[I + 1].StartOffset)
    else
      EndOff := FSz;
    FTypeDefScanner.ScanUnit(I, NativeInt(SF.StartOffset), EndOff, UInt32(Length(SF.TypeImportOffsets)),
      LastRec[I]);
  end;
end;

/// <summary>
///   Reads the definition of the type <paramref name="ANumber"/> that the
///   unit <paramref name="ASourceFileIdx"/> declares. False for an
///   imported type and for a unit whose definitions were not found.
/// </summary>
function TRsmScanner.ReadTypeDef(ASourceFileIdx: Integer; ANumber: UInt32; out ADef: TRsmTypeDef): Boolean;
var
  EndPos: NativeInt;
  Pos   : NativeUInt;
begin
  ADef := Default(TRsmTypeDef);
  Result := FUnitTypes.FindTypeDef(ASourceFileIdx, ANumber, Pos) and
    FTypeDefScanner.Walker.ReadDefinition(NativeInt(Pos), ADef, EndPos);
end;

/// <summary>
///   Size of the type <paramref name="ANumber"/> that the unit
///   <paramref name="ASourceFileIdx"/> declares, as the head of its
///   definition gives it, without reading the definition. False for an
///   imported type and for a unit whose definitions were not found.
/// </summary>
function TRsmScanner.TypeDefSizeOf(ASourceFileIdx: Integer; ANumber: UInt32; out ASize: UInt64): Boolean;
var
  Pos: NativeUInt;
begin
  ASize := 0;
  Result := FUnitTypes.FindTypeDef(ASourceFileIdx, ANumber, Pos) and
    FTypeDefScanner.Walker.ReadSize(NativeInt(Pos), ASize);
end;

/// <summary>
///   Tag byte of the definition of the type <paramref name="ANumber"/>
///   that the unit <paramref name="ASourceFileIdx"/> declares
///   (<c>TRsmTypeDefTag</c>), without reading the definition. 0 for an
///   imported type and for a unit whose definitions were not found.
/// </summary>
function TRsmScanner.TypeDefTagOf(ASourceFileIdx: Integer; ANumber: UInt32): Byte;
var
  Pos: NativeUInt;
begin
  Result := 0;
  if FUnitTypes.FindTypeDef(ASourceFileIdx, ANumber, Pos) and (NativeInt(Pos) < FSz) then
    Result := (FBuf + Pos)^;
end;

/// <summary>
///   Each proc record stores only its starting RVA; the size is not
///   emitted, so estimate it from the gap to the next proc whose
///   SegmentOffset is greater. Build a sorted index over the procs and
///   assign Size := nextStart - thisStart (capped to a sane upper
///   bound; the last proc gets the $1000 placeholder). Procs whose
///   SegmentOffset is 0 (address decoding failed; the symbol-stream
///   encoding for the proc's address wasn't recognized) get Size = 0
///   and are treated as name-only entries.
/// </summary>
procedure TRsmScanner.RecomputeProcSizes;
const
  MaxProcSize  = $4000;
  LastFallback = $1000;
var
  Idx        : TIntegerDynArray;
  I, J, RunEnd: Integer;
  NextStart  : NativeUInt;
  RunOffset  : NativeUInt;
  Size       : NativeUInt;
  Gap        : Int64;
  P          : TRsmProc;
begin
  if FProcs.Count < 2 then Exit;
  FProcs.Sort(Idx, @CompareProcBySegmentOffset);

  // Assign sizes by walking runs of equal offset. Each run shares
  // one Size value (gap to the first subsequent offset > theirs).
  I := 0;
  while I <= High(Idx) do
  begin
    RunOffset := FProcs[Idx[I]].SegmentOffset;
    RunEnd := I;
    while (RunEnd + 1 <= High(Idx)) and
          (FProcs[Idx[RunEnd + 1]].SegmentOffset = RunOffset) do
      Inc(RunEnd);

    if RunOffset = 0 then
      Size := 0
    else if RunEnd = High(Idx) then
      Size := LastFallback
    else
    begin
      NextStart := FProcs[Idx[RunEnd + 1]].SegmentOffset;
      Gap := Int64(NextStart) - Int64(RunOffset);
      if Gap > MaxProcSize then Gap := MaxProcSize;
      Size := NativeUInt(Gap);
    end;

    for J := I to RunEnd do
    begin
      P := FProcs[Idx[J]];
      P.Size := Size;
      FProcs[Idx[J]] := P;
    end;
    I := RunEnd + 1;
  end;
end;

end.
