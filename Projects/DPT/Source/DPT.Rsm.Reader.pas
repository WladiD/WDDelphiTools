// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.Reader;

// Public facade over the RSM (CSH7) symbol container. Coordinates a
// <see cref="DPT.Rsm.Scanner.TRsmScanner"/> instance and runs the
// post-process passes (Format-A field linking, class-parent
// derivation, cross-unit parent resolution) on the scanner's
// outputs. All Find/Is/TryGet lookups consumers depend on live here.
//
// The single source of debug information used by the debugger.

interface

uses

  System.SysUtils,

  mormot.core.collections,

  DPT.Rsm.Model,
  DPT.Rsm.Scanner,
  DPT.Rsm.FormatALinker,
  DPT.Rsm.TypeDefs,
  DPT.Rsm.UnitTypes;

type

  /// <summary>
  ///   Reader for the RSM (CSH7) symbol container produced by the
  ///   Delphi linker option -VR. Composes a TRsmScanner for the byte
  ///   stream walk and runs the post-process passes that need access
  ///   to the freshly-scanned data on top.
  /// </summary>
  TRsmReader = class
  private
    FScanner             : TRsmScanner;
    /// Maps an RSM 2-byte type id (as encoded in $66 $00 $00
    /// <lo><hi> payloads on locals / globals and on $2A registry
    /// entries) to the index of the matching struct in Classes.
    /// Populated by the scan of the type registry
    /// (TRsmFormatALinker). Needed because Classes[i].TypeIdx holds the file
    /// offset of the class name (used as a unique internal token),
    /// NOT the RSM 2-byte id; without this map a lookup from a
    /// global's encoded type id would never find the right struct.
    FRsmTypeIdToClassIdx : IKeyValue<UInt32, Integer>;
    /// Lowercased type-name -> primary 2-byte type id, populated by
    /// ScanTypeRegistry from $2A entries. The field linker looks up
    /// pointer aliases (<c>P&lt;X&gt;</c>) in it.
    FTypeIdByName        : IKeyValue<String, UInt32>;
    /// Second-pass linker that walks the byte stream for Format-A
    /// records ($2A type-registry + $2C field) and patches each
    /// class member's TypeIdx / PrimitiveTypeId. Counterpart to the
    /// scanner's Format-B (offset-only) field walk; both encodings
    /// sit in the same byte stream and together give full member-
    /// name + member-type information.
    FFormatALinker            : TRsmFormatALinker;
    /// Per index into <c>Classes</c>: the struct of the parent, -1 for
    /// none (ResolveDeclaredParents). Shorter than <c>Classes</c> when
    /// structs were added after the pass.
    FDeclaredParent           : TArray<Integer>;
    /// FollowTypeNumber results: (unit shl 32) or number -> (declaring
    /// unit + 1) shl 32 or number there; 0 for a type that was not found.
    FTypeDefCache             : IKeyValue<UInt64, UInt64>;
    /// (unit shl 32) or number of the definition of an instance of a
    /// generic type -> the number the generic type has in that unit
    /// (GenericTypeOf). Filled unit by unit, as FGenericUnitsDone says.
    FGenericOfInstance        : IKeyValue<UInt64, UInt32>;
    FGenericUnitsDone         : TArray<Boolean>;
    /// The first and the last routine of each unit as indexes into
    /// <c>Procs</c>, -1 and -2 for a unit without one (ProcRangeOfUnit).
    /// Empty until the first question.
    FProcFirstOfUnit          : TArray<Integer>;
    FProcLastOfUnit           : TArray<Integer>;
    /// Registry name of a generic instance -> index into Classes of the
    /// struct listed for it in another unit, -1 for none
    /// (FindInstanceStruct).
    FInstanceStructByName     : IKeyValue<String, Integer>;
    /// Lower-cased name -> the first struct listed under it, for the names
    /// more than one struct is listed under (BuildSameNameClassChain). The
    /// name index of the scanner answers with the last one.
    FFirstSameNameClass       : IKeyValue<String, Integer>;
    /// Parallel to Classes: index of the next discovered struct with the
    /// same lower-cased Name in stream order, -1 for none
    /// (BuildSameNameClassChain).
    FNextSameNameClass        : TArray<Integer>;
    procedure BuildSameNameClassChain;
    function  ClassChainOfDefinition(ADefSourceFileIdx: Integer; ADefNumber: UInt32;
      AMaxStructs: Integer): TArray<Integer>;
    function  DecodeTypeIndex(ATypeIdx: UInt32; out ANumber: UInt32): Boolean;
    function  EncodeTypeIndex(ANumber: UInt32): UInt32;
    function  FieldRecordType(ASourceFileIdx: Integer; AUnitTypeIdx: UInt32;
      out AStructIdx: Integer; out ATypeName: String; out ADefTag: Byte;
      out APointerTargetIdx: Integer): Boolean;
    function  FindInstanceStruct(const AInstanceName: String): Integer;
    function  FindStructByTypeNumber(ASourceFileIdx: Integer; ANumber: UInt32): Integer;
    function  PointerTargetOfTypeDef(ADefSourceFileIdx: Integer; ADefNumber: UInt32;
      out ADefTag: Byte): Integer;
    function  FindStructInRangeByUnitTypeName(const AName: String;
      AMinOff, AMaxOff: NativeUInt; AOrdinalInUnit: Integer = 0): Integer; overload;
    function  FindStructInRangeByUnitTypeName(const AName: String;
      AMinOff, AMaxOff: NativeUInt; AOrdinalInUnit: Integer;
      out AHasMoreInRange: Boolean): Integer; overload;
    function  ResolveStructInUnit(ASourceFileIdx: Integer; ANumber: UInt32;
      const AName: String; AMinOff, AMaxOff: NativeUInt): Integer;
    function  SameNameTypeOrdinal(ASourceFileIdx: Integer; ANumber: UInt32;
      const AName: String): Integer;
    procedure GetSourceFileRange(ASourceFileIdx: Integer;
      out AStartOff, AEndOff: NativeUInt);
    function  DefNeedsFinalization(ADefSourceFileIdx: Integer; ADefNumber: UInt32): Boolean;
    function  FollowTypeNumber(ASourceFileIdx: Integer; ANumber: UInt32;
      out ADefSourceFileIdx: Integer; out ADefNumber: UInt32): Boolean;
    function  GetOnPhase: TProc<String>;
    procedure SetOnPhase(const AValue: TProc<String>);
    function  GetProcs: IList<TRsmProc>;
    function  GetClasses: IList<TRsmClassInfo>;
    function  GetEnumDefs: IList<TRsmEnumDef>;
    function  GetUnitUseSegments: IList<TRsmUnitUseSegment>;
    function  GetSourceFiles: IList<TRsmSourceFile>;
    procedure RunPostProcess;
    procedure FilterPhantomEnumDefs;
    procedure ApplyPropertyTarget(const AMember: TRsmTypeDefMember; AKind: TRsmPropertyRead;
      ADefSourceFileIdx: Integer; ADefNumber: UInt32; AIsOwn: Boolean; var AProperty: TRsmClassProperty);
    function  FindPropertyTarget(const AMembers: TArray<TRsmTypeDefMember>; ANumber: UInt32;
      out AKind: TRsmPropertyRead): Integer;
    function  GenericTypeOf(ASourceFileIdx: Integer; ANumber: UInt32; out AGenericNumber: UInt32): Boolean;
    procedure ProcRangeOfUnit(ASourceFileIdx: Integer; out AFirst, ALast: Integer);
    function  MatchPropertyTarget(const AMembers: TArray<TRsmTypeDefMember>; ADefSourceFileIdx: Integer;
      ADefNumber: UInt32; AIsOwn: Boolean; ANumber: UInt32; var AProperty: TRsmClassProperty): Boolean;
    function  MatchThroughGenericType(AInstanceUnit: Integer; AInstanceNumber: UInt32;
      const AInstanceMembers: TArray<TRsmTypeDefMember>; ASourceFileIdx: Integer; ANumber: UInt32;
      var AProperty: TRsmClassProperty): Boolean;
    procedure OwnerOfGenericMethod(ASourceFileIdx: Integer; const ADef: TRsmTypeDef;
      var AProperty: TRsmClassProperty);
    procedure MethodOwnerOf(ADefSourceFileIdx: Integer; ADefNumber: UInt32;
      out AClassName, AUnitName: String);
    procedure NameVirtualGetter(ASourceFileIdx: Integer; const ADef: TRsmTypeDef;
      var AProperty: TRsmClassProperty);
    procedure ListDeclaredFields(ASourceFileIdx, AClassIdx: Integer; const AMembers: TArray<TRsmTypeDefMember>);
    procedure ResolveDeclaredMembers;
    procedure ResolveDeclaredParents;
    procedure ResolvePropertyRead(ASourceFileIdx: Integer; ADefNumber: UInt32; const ADef: TRsmTypeDef;
      const AMembers: TArray<TRsmTypeDefMember>; ANumber: UInt32; var AProperty: TRsmClassProperty);
  public
    constructor Create;
    destructor Destroy; override;

    procedure LoadFromFile(const AExePath: String);
    procedure LoadFromBytes(const ABytes: TBytes);
    procedure LoadFromBuffer(ABuf: PByte; ASize: NativeInt);
    function  FindProcContaining(ASegmentOffset: NativeUInt): Integer;
    function  FindProcByName(const AName: String): Integer;
    function  FindProcByNameAt(const AName: String;
      ASegmentOffset: NativeUInt): Integer;
    function  FindClassByName(const AName: String): Integer; overload;
    function  FindClassByName(const AName, AUnitName: String): Integer; overload;
    function  FindGlobalTypeIdx(const AName: String): UInt32;
    function  TryGetGlobalVa(const AName: String; out AVa: UInt32): Boolean;
    function  FindClassIdxByRsmTypeId(ARsmId: UInt32): Integer;
    function  FindTypeIdByName(const AName: String): UInt32;
    function  FindRecordsByMemberName(const AFieldName: String): TArray<Integer>;
    function  FindRecordBySizeAndMemberName(ARecordSize: UInt32;
      const AFieldName: String): Integer;
    function  FindBestRecordForGlobalAndField(const AGlobalName,
      AFieldName: String): Integer;
    function  FindStructByTypeIdx(ATypeIdx: UInt32): Integer;
    function  FindStructByUnitTypeIndex(ASourceFileIdx: Integer; ATypeIdx: UInt32): Integer;
    function  FindClassMember(const AClassName, AFieldName: String;
      out AMember: TRsmClassMember): Boolean; overload;
    function  FindClassMember(AClassIdx: Integer; const AFieldName: String;
      out AMember: TRsmClassMember): Boolean; overload;
    /// <summary>
    ///   Looks up a property by name on a class. The walk follows
    ///   the parents of the class (<c>ParentOf</c>), so callers can
    ///   resolve properties declared on an ancestor exactly like
    ///   they resolve inherited fields. Returns False when no
    ///   property of that name exists anywhere in the chain.
    ///   See <see cref="TRsmClassProperty"/> for the field-backed vs
    ///   getter-backed distinction.
    /// </summary>
    function  FindClassProperty(const AClassName, APropertyName: String;
      out AProperty: TRsmClassProperty): Boolean; overload;
    /// As above, but also reports the class the property was actually
    /// declared on (AOwnerClass) -- the start class or an ancestor.
    /// The caller needs it to qualify a
    /// getter-backed property's accessor (e.g. TControl.GetText, not
    /// TFormAd.GetText) when resolving the getter's proc address.
    function  FindClassProperty(const AClassName, APropertyName: String;
      out AProperty: TRsmClassProperty; out AOwnerClass: String): Boolean; overload;
    function  FindClassProperty(AClassIdx: Integer; const APropertyName: String;
      out AProperty: TRsmClassProperty; out AOwnerIdx: Integer): Boolean; overload;
    function  FindClassProperty(AClassIdx: Integer; const APropertyName: String;
      out AProperty: TRsmClassProperty; out AOwnerClass: String): Boolean; overload;
    function  FindOwnProperty(AClassIdx: Integer; const APropertyName: String;
      out AProperty: TRsmClassProperty): Boolean;
    function  PropertyAsMember(const AProperty: TRsmClassProperty): TRsmClassMember;
    function  FindMethodProc(const AClassName, AUnitName, AMethodName: String): Integer;
    function  FindStructMemberByTypeIdx(ATypeIdx: UInt32; const AFieldName: String;
      out AMember: TRsmClassMember): Boolean;
    function  IsRecordTypeIdx(ATypeIdx: UInt32): Boolean;
    procedure RecomputeProcSizes;

    property  Procs: IList<TRsmProc> read GetProcs;
    property  Classes: IList<TRsmClassInfo> read GetClasses;
    /// <summary>
    ///   Underlying scanner. Exposed (read-only) so callers can read
    ///   raw bytes via <c>ByteAt</c>/<c>DwordAt</c>, inspect the
    ///   <c>Is64Bit</c> arch flag, or run targeted diagnostics that
    ///   need byte-level access without re-mapping the .rsm file.
    /// </summary>
    property  Scanner: TRsmScanner read FScanner;
    /// <summary>
    ///   The <c>$03</c> ENUM_DEF records the scanner extracted, in
    ///   first-seen order. Each entry binds a (unit, type) pair to
    ///   its ordered element list -- the authoritative source for
    ///   disambiguating same-name enums declared in sibling units.
    ///   Two units that both export <c>TStatus</c> produce TWO
    ///   entries here, not one.
    /// </summary>
    property  EnumDefs: IList<TRsmEnumDef> read GetEnumDefs;
    /// <summary>
    ///   §6.21 cross-unit symbol-import segments produced by the
    ///   scanner. One entry per <c>$64 NL UnitName $00 $00 $00</c>
    ///   structural anchor on the wire; the <c>Refs</c> list inside
    ///   each segment carries the <c>$66</c> / <c>$67</c> / <c>$70</c>
    ///   entries that follow it. Read-only forwarding of
    ///   <c>Scanner.UnitUseSegments</c>.
    /// </summary>
    property  UnitUseSegments: IList<TRsmUnitUseSegment> read GetUnitUseSegments;
    /// <summary>
    ///   §4.17 source-file (`$70`) records, one per distinct importing
    ///   unit. A <see cref="TRsmUnitUseSegment.SourceFileIdx"/> indexes
    ///   into this list -- the importing unit's name is stored ONCE
    ///   here, not copied per segment. Read-only forwarding of
    ///   <c>Scanner.SourceFiles</c>.
    /// </summary>
    property  SourceFiles: IList<TRsmSourceFile> read GetSourceFiles;
    /// <summary>
    ///   Returns the deduplicated list of unit name(s) that DECLARE
    ///   the given type, derived from the cross-unit symbol-import
    ///   table: walks every <c>$64</c> segment and returns the
    ///   distinct <c>UnitName</c> values whose <c>$66</c> entries
    ///   include <c>ATypeName</c>. The wire shape is
    ///   <c>$64 &lt;DeclaringUnit&gt; ... $66 &lt;TypeName&gt;</c> --
    ///   so a hit means the imported-from unit is the result, e.g.
    ///   <c>UnitsDeclaringType('TLandTyp')</c> returns
    ///   <c>['Base.Types']</c>. The INVERSE question -- "which units
    ///   IMPORT this type?" -- is answered exactly by
    ///   <see cref="UnitsImporting"/> via the <c>$70</c> source-file
    ///   attribution (§4.17), no longer only heuristically. Names are
    ///   deduplicated case-insensitively while preserving first-seen
    ///   order.
    /// </summary>
    function  UnitsDeclaringType(const ATypeName: String): TArray<String>;
    /// <summary>
    ///   The exact inverse of <see cref="UnitsDeclaringType"/>: returns
    ///   the deduplicated unit name(s) that IMPORT <paramref
    ///   name="ATypeName"/>. Walks every <c>$64</c> segment whose
    ///   <c>$66</c> entries include the type and returns the
    ///   <c>UnitName</c> of the <c>$70</c> source-file record that
    ///   introduced each such segment's block
    ///   (<c>SourceFiles[Seg.SourceFileIdx].UnitName</c>, §4.17). E.g.
    ///   <c>UnitsImporting('TLandTyp')</c> returns every TFW unit whose
    ///   <c>uses</c> pulls in <c>TLandTyp</c>. Segments with no
    ///   introducer (<c>SourceFileIdx &lt; 0</c>) are skipped. Names are
    ///   deduplicated case-insensitively while preserving first-seen
    ///   order.
    /// </summary>
    function  UnitsImporting(const ATypeName: String): TArray<String>;
    /// <summary>
    ///   §4.18: the declaring unit of the proc at index
    ///   <paramref name="AProcIdx"/> in <see cref="Procs"/>, resolved
    ///   through the proc's <c>SourceFileIdx</c> foreign key into
    ///   <see cref="SourceFiles"/>. Each unit's proc block in the RSM
    ///   symbol stream is immediately preceded by exactly one <c>$70</c>
    ///   source-file introducer naming that unit's own source file
    ///   (a <c>.pas</c>/<c>.inc</c> for a unit, the full-path
    ///   <c>.dpr</c>/<c>.dpk</c> for the program/package main file);
    ///   the scanner stamps the live introducer cursor onto every proc
    ///   it creates. Returns the empty string for a proc whose
    ///   <c>SourceFileIdx &lt; 0</c> — i.e. one that precedes the first
    ///   introducer, which in practice is a linker-synthesised import
    ///   thunk (<c>MoveFile</c>, <c>CloseHandle</c>, …) that genuinely
    ///   has no Delphi declaring unit in the <c>.rsm</c>. Out-of-range
    ///   indices also return the empty string. This SUPERSEDES the
    ///   former §6.28 "no proc → declaring-unit edge" negative result,
    ///   which was wrong: it had rejected the program's own
    ///   <c>.dpr</c> introducer and so froze the cursor on the last
    ///   imported unit.
    /// </summary>
    function  DeclaringUnitOfProc(AProcIdx: Integer): String;
    function  ResolveProcTypeIndex(AProcIdx: Integer; ATypeIdx: UInt32;
      out ATypeName: String): TRsmTypeIndexOrigin;
    function  ResolveUnitTypeIndex(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      out ATypeName: String): TRsmTypeIndexOrigin;
    function  FindGlobalSourceFileIdx(const AName: String): Integer;
    function  ResolveGlobalTypeIndex(const AName: String; out ATypeIdx: UInt32;
      out ATypeName: String): TRsmTypeIndexOrigin;
    function  GetUnitVariables: IList<TRsmUnitVariable>;
    /// The variables declared at unit level, in stream order.
    property  UnitVariables: IList<TRsmUnitVariable> read GetUnitVariables;
    function  FindUnitVariable(const AName: String; AFromSourceFileIdx: Integer;
      out AVariable: TRsmUnitVariable; out ACandidates: TArray<String>;
      AFromProcOffset: NativeUInt = 0): TRsmUnitVariableMatch;
    function  SplitUnitVariablePrefix(const AName: String; AFromSourceFileIdx: Integer;
      out AVariablePart, ARest: String): Boolean;
    function  DescribeUnitType(ASourceFileIdx: Integer; ATypeIdx: UInt32): TRsmTypeDescription;
    function  TypeSizeOf(ASourceFileIdx: Integer; ATypeIdx: UInt32): UInt32;
    function  DeclaredClassChain(ASourceFileIdx: Integer; ATypeIdx: UInt32): TArray<Integer>;
    function  ParentOf(AClassIdx: Integer): Integer;
    function  ResolveTypeDefinition(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      out ADefSourceFileIdx: Integer; out ADefTypeNumber: UInt32;
      out ATypeName: String): Boolean;
    function  ClassifyEnumTypeIndex(ASourceFileIdx: Integer; ATypeIdx: UInt32): TRsmEnumAnswer;
    function  TryGetEnumElementName(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      AOrdinal: Int64; out AName: String): Boolean;
    function  TryGetTypeDef(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      out ADefSourceFileIdx: Integer; out ADef: TRsmTypeDef): Boolean;
    function  TypeNeedsFinalization(ASourceFileIdx: Integer; ATypeIdx: UInt32): Boolean;
    function  TryGetEnumTypeDef(ASourceFileIdx: Integer; ATypeIdx: UInt32;
      out ADef: TRsmUnitEnumDef): Boolean;
    function  TryGetSetType(ASourceFileIdx: Integer; ATypeIdx: UInt32; out AInfo: TRsmSetTypeInfo): Boolean;
    /// <summary>
    ///   Convenience overload of <see cref="DeclaringUnitOfProc"/> that
    ///   resolves a proc by (case-insensitive) name first. Returns the
    ///   empty string when the name is unknown or the proc has no
    ///   declaring unit (see the index overload).
    /// </summary>
    function  DeclaringUnitOfProcNamed(const AProcName: String): String;
    /// <summary>
    ///   Optional progress callback fired by the scanner at each
    ///   major parsing phase. Lets callers surface what the parser
    ///   is doing on very large RSM files, where a single phase can
    ///   run for many seconds and otherwise looks indistinguishable
    ///   from a hang.
    /// </summary>
    property OnPhase: TProc<String> read GetOnPhase write SetOnPhase;
  end;

implementation

uses

  System.StrUtils,

  DPT.Identifiers,
  DPT.Rsm.BufferIO;

{ TRsmReader }

constructor TRsmReader.Create;
begin
  inherited Create;
  FScanner                   := TRsmScanner.Create;
  FRsmTypeIdToClassIdx       := Collections.NewPlainKeyValue<UInt32, Integer>;
  FTypeIdByName              := Collections.NewPlainKeyValue<String, UInt32>;
  FTypeDefCache              := Collections.NewPlainKeyValue<UInt64, UInt64>;
  FGenericOfInstance         := Collections.NewPlainKeyValue<UInt64, UInt32>;
  FInstanceStructByName      := Collections.NewKeyValue<String, Integer>;
  FFirstSameNameClass        := Collections.NewKeyValue<String, Integer>;
  FFormatALinker             := TRsmFormatALinker.Create(
    FScanner.Classes, FScanner.ClassByName,
    FRsmTypeIdToClassIdx, FTypeIdByName);
end;

destructor TRsmReader.Destroy;
begin
  FFormatALinker.Free;
  FScanner.Free;
  inherited;
end;

function TRsmReader.GetOnPhase: TProc<String>;
begin
  Result := FScanner.OnPhase;
end;

procedure TRsmReader.SetOnPhase(const AValue: TProc<String>);
begin
  FScanner.OnPhase := AValue;
end;

function TRsmReader.GetProcs: IList<TRsmProc>;
begin
  Result := FScanner.Procs;
end;

function TRsmReader.GetClasses: IList<TRsmClassInfo>;
begin
  Result := FScanner.Classes;
end;

function TRsmReader.GetEnumDefs: IList<TRsmEnumDef>;
begin
  Result := FScanner.EnumDefs;
end;

function TRsmReader.GetUnitUseSegments: IList<TRsmUnitUseSegment>;
begin
  Result := FScanner.UnitUseSegments;
end;

function TRsmReader.GetSourceFiles: IList<TRsmSourceFile>;
begin
  Result := FScanner.SourceFiles;
end;

/// <summary>
///   Walks every cross-unit symbol-import segment (<c>$64</c>) the
///   scanner collected and returns the declaring-unit names whose
///   <c>$66</c> type-references include <c>ATypeName</c>. The
///   segment's <c>UnitName</c> field IS the declaring/source unit
///   for its <c>$66</c>/<c>$67</c>/<c>$70</c> entries (verified
///   empirically: <c>$64 'Base.Types'</c> segments list types
///   declared in <c>Base.Types.pas</c> such as <c>THttpImplementation</c>
///   and <c>S_3</c>). Comparison is case-insensitive (matching the
///   rest of the reader); the returned array is deduplicated
///   case-insensitively while preserving the first-seen order, so
///   callers can trust the result as a set without re-sorting.
/// </summary>
function TRsmReader.UnitsDeclaringType(const ATypeName: String): TArray<String>;
var
  Segments: IList<TRsmUnitUseSegment>;
  Seen    : IKeyValue<String, Boolean>;
  Hits    : IList<String>;
  I, J    : Integer;
  Seg     : TRsmUnitUseSegment;
  Ref     : TRsmUnitUseRef;
  LowerName: String;
  LowerUnit: String;
  Match   : Boolean;
begin
  Result := nil;
  Segments := FScanner.UnitUseSegments;
  if (Segments = nil) or (Segments.Count = 0) or (ATypeName = '') then Exit;
  LowerName := IdentifierKey(ATypeName);
  Seen := Collections.NewPlainKeyValue<String, Boolean>;
  Hits := Collections.NewPlainList<String>;
  for I := 0 to Segments.Count - 1 do
  begin
    Seg := Segments[I];
    if Seg.Refs = nil then Continue;
    Match := False;
    for J := 0 to Seg.Refs.Count - 1 do
    begin
      Ref := Seg.Refs[J];
      if (Ref.Kind = uukType) and (IdentifierKey(Ref.Name) = LowerName) then
      begin
        Match := True;
        Break;
      end;
    end;
    if not Match then Continue;
    LowerUnit := IdentifierKey(Seg.UnitName);
    if Seen.ContainsKey(LowerUnit) then Continue;
    Seen[LowerUnit] := True;
    Hits.Add(Seg.UnitName);
  end;
  SetLength(Result, Hits.Count);
  for I := 0 to Hits.Count - 1 do
    Result[I] := Hits[I];
end;

function TRsmReader.UnitsImporting(const ATypeName: String): TArray<String>;
// Inverse of UnitsDeclaringType: same segment/$66 match, but returns
// the IMPORTING unit (the $70 source-file record that introduced the
// segment's block, SourceFiles[Seg.SourceFileIdx].UnitName) instead of
// the declaring unit (Seg.UnitName). See §4.17.
var
  Segments  : IList<TRsmUnitUseSegment>;
  SrcFiles  : IList<TRsmSourceFile>;
  Seen      : IKeyValue<String, Boolean>;
  Hits      : IList<String>;
  I, J      : Integer;
  Seg       : TRsmUnitUseSegment;
  Ref       : TRsmUnitUseRef;
  LowerName : String;
  Importer  : String;
  LowerImp  : String;
  Match     : Boolean;
begin
  Result := nil;
  Segments := FScanner.UnitUseSegments;
  SrcFiles := FScanner.SourceFiles;
  if (Segments = nil) or (Segments.Count = 0) or (ATypeName = '') then Exit;
  LowerName := IdentifierKey(ATypeName);
  Seen := Collections.NewPlainKeyValue<String, Boolean>;
  Hits := Collections.NewPlainList<String>;
  for I := 0 to Segments.Count - 1 do
  begin
    Seg := Segments[I];
    if Seg.Refs = nil then Continue;
    // Only segments attributed to a $70 introducer can name an importer.
    if (Seg.SourceFileIdx < 0) or (SrcFiles = nil) or
       (Seg.SourceFileIdx >= SrcFiles.Count) then Continue;
    Match := False;
    for J := 0 to Seg.Refs.Count - 1 do
    begin
      Ref := Seg.Refs[J];
      if (Ref.Kind = uukType) and (IdentifierKey(Ref.Name) = LowerName) then
      begin
        Match := True;
        Break;
      end;
    end;
    if not Match then Continue;
    Importer := SrcFiles[Seg.SourceFileIdx].UnitName;
    LowerImp := IdentifierKey(Importer);
    if Seen.ContainsKey(LowerImp) then Continue;
    Seen[LowerImp] := True;
    Hits.Add(Importer);
  end;
  SetLength(Result, Hits.Count);
  for I := 0 to Hits.Count - 1 do
    Result[I] := Hits[I];
end;

function TRsmReader.DeclaringUnitOfProc(AProcIdx: Integer): String;
// §4.18: resolve a proc to its declaring unit through the
// SourceFileIdx foreign key the scanner stamped from the live $70
// source-file introducer cursor. Empty string for thunks (SourceFileIdx
// < 0) and out-of-range indices.
var
  Procs   : IList<TRsmProc>;
  SrcFiles: IList<TRsmSourceFile>;
  Idx     : Integer;
begin
  Result := '';
  Procs := FScanner.Procs;
  if (Procs = nil) or (AProcIdx < 0) or (AProcIdx >= Procs.Count) then Exit;
  Idx := Procs[AProcIdx].SourceFileIdx;
  SrcFiles := FScanner.SourceFiles;
  if (SrcFiles = nil) or (Idx < 0) or (Idx >= SrcFiles.Count) then Exit;
  Result := SrcFiles[Idx].UnitName;
end;

/// <summary>
///   Resolves the type index a parameter / local record of the routine
///   <paramref name="AProcIdx"/> carries (<c>TRsmLocal.TypeIdx</c>, the raw
///   little-endian bytes of the index varint). The index is local to the
///   routine's unit: 1..N are the unit's type imports in the order of its
///   import block, everything above is a type the unit declares itself
///   (DPT.Rsm.Format.md §4.17 "Type index"). For an import the function
///   returns <c>tioImported</c> and the imported name -- for an alias
///   import (<c>$6E</c>) that is the name of the type the alias is based
///   on. <c>tioUnitOwn</c> is only reported when the import block was read
///   to its end; the name is then the one of the unit's type-registry
///   entry with that number, empty for a type without one.
///   <c>tioUnknown</c>: the routine has no unit (import thunks), the block
///   could not be read that far, or the bytes are not a well-formed index
///   (a width the scanner mis-judged).
/// </summary>
function TRsmReader.ResolveProcTypeIndex(AProcIdx: Integer; ATypeIdx: UInt32;
  out ATypeName: String): TRsmTypeIndexOrigin;
var
  Procs: IList<TRsmProc>;
begin
  Result := tioUnknown;
  ATypeName := '';
  Procs := FScanner.Procs;
  if (Procs = nil) or (AProcIdx < 0) or (AProcIdx >= Procs.Count) then Exit;
  Result := ResolveUnitTypeIndex(Procs[AProcIdx].SourceFileIdx, ATypeIdx, ATypeName);
end;

/// <summary>
///   Resolves a type index in the numbering of the unit
///   <paramref name="ASourceFileIdx"/> (an index into
///   <c>Scanner.SourceFiles</c>); see <c>ResolveProcTypeIndex</c> for what
///   the index is and what the results mean.
/// </summary>
function TRsmReader.ResolveUnitTypeIndex(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  out ATypeName: String): TRsmTypeIndexOrigin;
var
  Entry   : TRsmUnitTypeEntry;
  Number  : UInt32;
  SrcFile : TRsmSourceFile;
  SrcFiles: IList<TRsmSourceFile>;
begin
  Result := tioUnknown;
  ATypeName := '';
  SrcFiles := FScanner.SourceFiles;
  if (SrcFiles = nil) or (ASourceFileIdx < 0) or (ASourceFileIdx >= SrcFiles.Count) then Exit;
  if not DecodeTypeIndex(ATypeIdx, Number) then Exit;

  SrcFile := SrcFiles[ASourceFileIdx];
  if Number <= UInt32(Length(SrcFile.TypeImportOffsets)) then
  begin
    ATypeName := FScanner.TypeImportName(SrcFile.TypeImportOffsets[Integer(Number) - 1]);
    if ATypeName <> '' then
      Result := tioImported;
  end
  else if SrcFile.TypeImportsComplete then
  begin
    Result := tioUnitOwn;
    // The unit's registry entry for the number names the type; a type
    // without a name of its own (an anonymous enumeration, the type of a
    // literal constant) has none.
    if FScanner.UnitTypes.FindType(ASourceFileIdx, Number, Entry) then
      ATypeName := FScanner.UnitTypes.NameAt(Entry.RecordPos);
  end;
end;

/// <summary>
///   Byte range <c>[AStartOff, AEndOff)</c> of unit
///   <paramref name="ASourceFileIdx"/> in the symbol stream.
/// </summary>
procedure TRsmReader.GetSourceFileRange(ASourceFileIdx: Integer;
  out AStartOff, AEndOff: NativeUInt);
var
  SrcFiles: IList<TRsmSourceFile>;
begin
  SrcFiles := FScanner.SourceFiles;
  if (SrcFiles = nil) or (ASourceFileIdx < 0) or (ASourceFileIdx >= SrcFiles.Count) then
  begin
    AStartOff := 1;
    AEndOff := 0;
    Exit;
  end;
  AStartOff := SrcFiles[ASourceFileIdx].StartOffset;
  if ASourceFileIdx + 1 < SrcFiles.Count then
    AEndOff := SrcFiles[ASourceFileIdx + 1].StartOffset
  else
    AEndOff := High(NativeUInt);
end;

/// <summary>
///   Matches a <c>$2A</c> type-registry name against the discovered
///   <c>Classes</c> whose stream anchor (<c>TypeIdx</c>) lies inside
///   <c>[AMinOff, AMaxOff)</c>. Tries the verbatim name first, then strips
///   leading <c>.</c> / <c>{Unit}</c> / <c>@</c> prefixes (generic
///   instantiations such as
///   <c>{DebugTarget.UnitEnums.Fields}TUefHolder&lt;System.Integer&gt;</c>
///   are discovered without the unit prefix), and finally tries the
///   unqualified tail behind the last top-level dot outside
///   <c>&lt;...&gt;</c> / <c>(...)</c> (nested types discovered by short
///   name). A leading <c>@</c> is first read as the underscore it stands
///   for: the unit System writes the registry name of an interface type
///   that begins with an underscore with an at-sign
///   (<c>@CACHE_DESCRIPTOR</c> for <c>_CACHE_DESCRIPTOR</c>), while the
///   type information keeps the source name.
///   Requiring the struct to lie in the unit's own stream range
///   prevents same-named types in other units (<c>TItem</c>,
///   <c>TEnumerator</c>) from colliding. For a name with a unit in
///   braces the class must also be of that unit
///   (<c>TRsmClassInfo.UnitName</c>): the instances of two generic
///   classes of one name stand in the range of the unit that uses both.
/// </summary>
function TRsmReader.FindStructInRangeByUnitTypeName(const AName: String;
  AMinOff, AMaxOff: NativeUInt; AOrdinalInUnit: Integer): Integer;
var
  DummyMore: Boolean;
begin
  Result := FindStructInRangeByUnitTypeName(AName, AMinOff, AMaxOff, AOrdinalInUnit, DummyMore);
end;

function TRsmReader.FindStructInRangeByUnitTypeName(const AName: String;
  AMinOff, AMaxOff: NativeUInt; AOrdinalInUnit: Integer;
  out AHasMoreInRange: Boolean): Integer;
var
  OfUnit: String;

  function NextSameName(AIdx: Integer): Integer;
  begin
    if (AIdx >= 0) and (AIdx < Length(FNextSameNameClass)) then
      Result := FNextSameNameClass[AIdx]
    else
      Result := -1;
  end;

  // The struct stands in the byte range, and it is of the unit the name
  // gives in braces: the unit of the generic type an instance is of. A
  // unit can use the instances of two generic classes of one name, and
  // both are listed inside it. A record has no unit to compare.
  function InRange(AIdx: Integer): Boolean;
  var
    Info: TRsmClassInfo;
  begin
    Info := FScanner.Classes[AIdx];
    Result := (Info.TypeIdx >= AMinOff) and (Info.TypeIdx < AMaxOff) and
      ((OfUnit = '') or (Info.UnitName = '') or SameIdentifier(Info.UnitName, OfUnit));
  end;

  function MatchInRange(const ACandidate: String): Integer;
  var
    Idx      : Integer;
    Remaining: Integer;
  begin
    Result := -1;
    AHasMoreInRange := False;
    if (ACandidate = '') or (AOrdinalInUnit < 0) then Exit;
    if not FFirstSameNameClass.TryGetValue(IdentifierKey(ACandidate), Idx) then
      Idx := FindClassByName(ACandidate);
    Remaining := AOrdinalInUnit;
    while Idx >= 0 do
    begin
      if InRange(Idx) then
      begin
        if Remaining = 0 then
        begin
          Result := Idx;
          Idx := NextSameName(Idx);
          while Idx >= 0 do
          begin
            if InRange(Idx) then
            begin
              AHasMoreInRange := True;
              Break;
            end;
            Idx := NextSameName(Idx);
          end;
          Exit;
        end;
        Dec(Remaining);
      end;
      Idx := NextSameName(Idx);
    end;
  end;

var
  CloseBrace: Integer;
  Clean     : String;
  Depth     : Integer;
  I         : Integer;
  TopDot    : Integer;
begin
  AHasMoreInRange := False;
  OfUnit := '';
  Result := MatchInRange(AName);
  if Result >= 0 then Exit;

  Clean := AName;
  if Clean.StartsWith('.') then
    Clean := Clean.Substring(1);
  if Clean.StartsWith('{') then
  begin
    CloseBrace := Clean.IndexOf('}');
    if CloseBrace >= 0 then
    begin
      OfUnit := Clean.Substring(1, CloseBrace - 1);
      Clean := Clean.Substring(CloseBrace + 1);
    end;
  end;
  // Try the name right after stripping {Unit} before touching a leading '@':
  // generic closure instances such as
  // {System.Generics.Collections}@TList`1.Pack[1]$ActRec<System.Integer>
  // keep their '@' in the class trailer.
  if Clean <> AName then
  begin
    Result := MatchInRange(Clean);
    if Result >= 0 then Exit;
  end;
  if Clean.StartsWith('@') then
  begin
    Result := MatchInRange('_' + Clean.Substring(1));
    if Result >= 0 then Exit;
    Clean := Clean.Substring(1);
    Result := MatchInRange(Clean);
    if Result >= 0 then Exit;
  end;

  Depth := 0;
  TopDot := -1;
  for I := 1 to Length(Clean) do
    case Clean[I] of
      '<', '(': Inc(Depth);
      '>', ')': if Depth > 0 then Dec(Depth);
      '.':      if Depth = 0 then TopDot := I - 1;
    end;
  if TopDot >= 0 then
    Result := MatchInRange(Clean.Substring(TopDot + 1));
end;

/// <summary>
///   Zero-based ordinal of type <paramref name="ANumber"/> among the own
///   types of unit <paramref name="ASourceFileIdx"/> that register the exact
///   name <paramref name="AName"/>. Used to disambiguate distinct closure
///   classes that share a name in one unit (e.g. implementation-only
///   overloads both named <c>Foo[0]$ActRec</c>), whose <c>$2A</c> entries
///   and <c>$07</c> class trailers stand in matching declaration order.
/// </summary>
function TRsmReader.SameNameTypeOrdinal(ASourceFileIdx: Integer; ANumber: UInt32;
  const AName: String): Integer;
var
  EndIdx  : Integer;
  Entry   : TRsmUnitTypeEntry;
  FirstIdx: Integer;
  I       : Integer;
  LastNum : UInt32;
begin
  Result := 0;
  if not FScanner.UnitTypes.TypeRange(ASourceFileIdx, FirstIdx, EndIdx) then Exit;
  LastNum := 0;
  for I := FirstIdx to EndIdx - 1 do
  begin
    Entry := FScanner.UnitTypes.TypeAt(I);
    if Entry.Number >= ANumber then Break;
    if Entry.Number = LastNum then Continue;
    if SameIdentifier(FScanner.UnitTypes.NameAt(Entry.RecordPos), AName) then
    begin
      Inc(Result);
      LastNum := Entry.Number;
    end;
  end;
end;

/// <summary>
///   The discovered struct that type <paramref name="ANumber"/> of unit
///   <paramref name="ASourceFileIdx"/>, registered as
///   <paramref name="AName"/>, stands for: the struct of that name inside
///   the unit's byte range, and where the range holds several of one name
///   (classes of captured variables of overloads) the one whose position
///   among them is that of the type among the unit's types of the name
///   (SameNameTypeOrdinal). -1 when the range has no struct of the name.
/// </summary>
function TRsmReader.ResolveStructInUnit(ASourceFileIdx: Integer; ANumber: UInt32;
  const AName: String; AMinOff, AMaxOff: NativeUInt): Integer;
var
  HasMore: Boolean;
  OrdIdx : Integer;
begin
  Result := FindStructInRangeByUnitTypeName(AName, AMinOff, AMaxOff, 0, HasMore);
  if (Result >= 0) and HasMore then
  begin
    OrdIdx := SameNameTypeOrdinal(ASourceFileIdx, ANumber, AName);
    if OrdIdx > 0 then
      Result := FindStructInRangeByUnitTypeName(AName, AMinOff, AMaxOff, OrdIdx, HasMore);
  end;
end;

/// <summary>
///   The type of a field as a struct: follows the type index
///   <paramref name="AUnitTypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> to the declaration of the type and
///   reports its name there and, when it is a discovered class or record
///   of the declaring unit, that struct. For a type whose definition is
///   known, <paramref name="ADefTag"/> is the tag of the definition and,
///   when that is a pointer type, <paramref name="APointerTargetIdx"/> the
///   record it points to (<c>PointerTargetOfTypeDef</c>). False when the
///   declaration cannot be located (<c>ResolveTypeDefinition</c>).
/// </summary>
function TRsmReader.FieldRecordType(ASourceFileIdx: Integer; AUnitTypeIdx: UInt32;
  out AStructIdx: Integer; out ATypeName: String; out ADefTag: Byte;
  out APointerTargetIdx: Integer): Boolean;
var
  DefNumber: UInt32;
  DefUnit  : Integer;
begin
  AStructIdx := -1;
  ADefTag := 0;
  APointerTargetIdx := -1;
  Result := ResolveTypeDefinition(ASourceFileIdx, AUnitTypeIdx, DefUnit, DefNumber, ATypeName) and
    (DefUnit >= 0);
  if not Result then Exit;
  APointerTargetIdx := PointerTargetOfTypeDef(DefUnit, DefNumber, ADefTag);
  if (ATypeName = '') or (ADefTag = TRsmTypeDefTag.POINTER) then Exit;
  AStructIdx := FindStructByTypeNumber(DefUnit, DefNumber);
end;

/// <summary>
///   The class or record the type <paramref name="ANumber"/> of the unit
///   <paramref name="ASourceFileIdx"/> is, as an index into
///   <c>Classes</c>; -1 when the type is no discovered struct of that
///   unit. The number must be one of the unit's own types. A type can
///   have several names in its unit (<c>TAlias = TOriginal</c>, one
///   registry entry each, all with the number of the type); the struct is
///   known under one of them, so each is tried. An instance of a generic
///   type that is listed in another unit is taken from there
///   (<c>FindInstanceStruct</c>).
/// </summary>
function TRsmReader.FindStructByTypeNumber(ASourceFileIdx: Integer; ANumber: UInt32): Integer;
var
  DefEnd  : NativeUInt;
  DefStart: NativeUInt;
  EndIdx  : Integer;
  Entry   : TRsmUnitTypeEntry;
  FirstIdx: Integer;
begin
  Result := -1;
  if not FScanner.UnitTypes.FindTypeEntries(ASourceFileIdx, ANumber, FirstIdx, EndIdx) then Exit;
  GetSourceFileRange(ASourceFileIdx, DefStart, DefEnd);
  for var I: Integer := FirstIdx to EndIdx - 1 do
  begin
    Entry := FScanner.UnitTypes.TypeAt(I);
    Result := ResolveStructInUnit(
      ASourceFileIdx, ANumber, FScanner.UnitTypes.NameAt(Entry.RecordPos), DefStart, DefEnd);
    if Result >= 0 then Exit;
  end;
  for var I: Integer := FirstIdx to EndIdx - 1 do
  begin
    Entry := FScanner.UnitTypes.TypeAt(I);
    if not Entry.IsInstance then Continue;
    Result := FindInstanceStruct(FScanner.UnitTypes.NameAt(Entry.RecordPos));
    if Result >= 0 then Exit;
  end;
end;

/// <summary>
///   The struct listed for the generic instance with the registry name
///   <paramref name="AInstanceName"/> ({Unit}Name&lt;Arguments&gt;), wherever
///   in the file it is listed. Every unit that uses an instance registers
///   it as a type of its own, with the same name and the same layout, but
///   a class is listed once per name and unit, a record once per name.
///   A class is the one of the bare name whose unit is the unit in
///   braces. A record has no unit: the struct of the bare name is taken
///   when the unit it stands in registers an instance under exactly this
///   name -- the unit in braces and the qualified arguments make the name
///   one type, where the bare struct name could be the instance of
///   another unit's generic type of the same name. -1 when there is none.
/// </summary>
function TRsmReader.FindInstanceStruct(const AInstanceName: String): Integer;
var
  CloseBrace: Integer;
  Entry     : TRsmUnitTypeEntry;
  UnitIdx   : Integer;
begin
  if FInstanceStructByName.TryGetValue(AInstanceName, Result) then Exit;
  Result := -1;
  CloseBrace := AInstanceName.IndexOf('}');
  if AInstanceName.StartsWith('{') and (CloseBrace > 0) then
  begin
    Result := FindClassByName(AInstanceName.Substring(CloseBrace + 1),
      AInstanceName.Substring(1, CloseBrace - 1));
    if Result < 0 then
    begin
      Result := FindClassByName(AInstanceName.Substring(CloseBrace + 1));
      if (Result >= 0) and (FScanner.Classes[Result].UnitName <> '') then
        Result := -1
      else if Result >= 0 then
      begin
        UnitIdx := FScanner.FindSourceFileAt(FScanner.Classes[Result].TypeIdx);
        if (UnitIdx < 0) or not FScanner.UnitTypes.FindTypeByName(UnitIdx, AInstanceName, Entry) or
           not Entry.IsInstance then
          Result := -1;
      end;
    end;
  end;
  FInstanceStructByName[AInstanceName] := Result;
end;

/// <summary>
///   Looks at the definition of the type <paramref name="ADefNumber"/>
///   that the unit <paramref name="ADefSourceFileIdx"/> declares
///   (DPT.Rsm.Format.md, type definitions of a unit).
///   <paramref name="ADefTag"/> is its tag, 0 when the definitions of the
///   unit were not found. For a pointer type the result is the record it
///   points to, as an index into <c>Classes</c>: the definition names the
///   target as a type number of its unit, which is followed to the unit
///   that declares the target. -1 for a pointer to anything else (a
///   built-in type, another pointer, a class) and for every other tag.
/// </summary>
function TRsmReader.PointerTargetOfTypeDef(ADefSourceFileIdx: Integer; ADefNumber: UInt32;
  out ADefTag: Byte): Integer;
var
  Def         : TRsmTypeDef;
  TargetNumber: UInt32;
  TargetUnit  : Integer;
begin
  Result := -1;
  ADefTag := FScanner.TypeDefTagOf(ADefSourceFileIdx, ADefNumber);
  if ADefTag <> TRsmTypeDefTag.POINTER then Exit;
  if not FScanner.ReadTypeDef(ADefSourceFileIdx, ADefNumber, Def) or (Def.RefNumber = 0) then Exit;
  if not FollowTypeNumber(ADefSourceFileIdx, Def.RefNumber, TargetUnit, TargetNumber) then Exit;
  Result := FindStructByTypeNumber(TargetUnit, TargetNumber);
  if (Result >= 0) and (FScanner.Classes[Result].Kind <> skRecord) then
    Result := -1;
end;

/// <summary>
///   Resolves the per-unit type index <paramref name="ATypeIdx"/> of unit
///   <paramref name="ASourceFileIdx"/> to its discovered struct index in
///   <see cref="Classes"/> (-1 when the type is not a discovered struct in
///   its declaring unit, e.g. a primitive, pointer alias, or enum).
/// </summary>
function TRsmReader.FindStructByUnitTypeIndex(ASourceFileIdx: Integer; ATypeIdx: UInt32): Integer;
var
  DefTag   : Byte;
  TargetIdx: Integer;
  TypeName : String;
begin
  FieldRecordType(ASourceFileIdx, ATypeIdx, Result, TypeName, DefTag, TargetIdx);
end;

/// <summary>
///   The structs the type index <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> is declared from, as indices into
///   <c>Classes</c>: the type itself first, then its parent, the parent of
///   that and so on. The parent is the one the definition of a class names
///   (DPT.Rsm.Format.md, type definitions of a unit) -- a type number of
///   the declaring unit, followed to the unit that declares the parent --
///   the same source <c>ParentOf</c> has, read for this type alone. A type
///   on the way that is no discovered struct is left out, and the chain
///   goes on behind it.
///   Only a type whose definition is that of a class, a record or an
///   old-style object counts:
///   the struct of a type is looked up by the names of the type, and a
///   struct can have the name of a type that is none (<c>INT16</c>, a
///   name of <c>SmallInt</c>, in the unit System of a large program).
///   The chain ends where a definition names no parent -- a record never
///   does -- and where a definition cannot be read or a parent not
///   followed to its declaration. Empty when the index itself cannot be
///   followed to a declaration, and for a type that is none of the three.
/// </summary>
function TRsmReader.DeclaredClassChain(ASourceFileIdx: Integer; ATypeIdx: UInt32): TArray<Integer>;
var
  DefNumber: UInt32;
  DefUnit  : Integer;
  Number   : UInt32;
begin
  Result := nil;
  if not (DecodeTypeIndex(ATypeIdx, Number) and
          FollowTypeNumber(ASourceFileIdx, Number, DefUnit, DefNumber)) then Exit;
  Result := ClassChainOfDefinition(DefUnit, DefNumber, MaxInt);
end;

/// <summary>
///   The chain of DeclaredClassChain for the definition
///   <paramref name="ADefNumber"/> of the unit that declares the type,
///   <paramref name="ADefSourceFileIdx"/>, cut off behind
///   <paramref name="AMaxStructs"/> structs.
/// </summary>
function TRsmReader.ClassChainOfDefinition(ADefSourceFileIdx: Integer; ADefNumber: UInt32;
  AMaxStructs: Integer): TArray<Integer>;
const
  MaxDepth = 64;
var
  Def       : TRsmTypeDef;
  DefNumber : UInt32;
  DefUnit   : Integer;
  NextNumber: UInt32;
  NextUnit  : Integer;
  StructIdx : Integer;
begin
  Result := nil;
  DefUnit := ADefSourceFileIdx;
  DefNumber := ADefNumber;
  for var Depth: Integer := 1 to MaxDepth do
  begin
    if not FScanner.ReadTypeDef(DefUnit, DefNumber, Def) then Break;
    if (Def.Tag <> TRsmTypeDefTag.CLASS_TYPE) and (Def.Tag <> TRsmTypeDefTag.RECORD_TYPE) and
       (Def.Tag <> TRsmTypeDefTag.OBJECT_TYPE) then Break;
    StructIdx := FindStructByTypeNumber(DefUnit, DefNumber);
    if StructIdx >= 0 then
    begin
      Result := Result + [StructIdx];
      if Length(Result) >= AMaxStructs then Break;
    end;
    if Def.RefNumber = 0 then Break;
    if not FollowTypeNumber(DefUnit, Def.RefNumber, NextUnit, NextNumber) then Break;
    DefUnit := NextUnit;
    DefNumber := NextNumber;
  end;
end;

/// <summary>
///   Sets the parent of every class and old-style object from the type
///   definitions (DPT.Rsm.Format.md, type definitions of a unit): the
///   definition of a class names its parent as a type number of the
///   declaring unit. For every class and object definition of every unit
///   the struct it defines gets, as its parent, the first discovered
///   struct among its ancestors (ClassChainOfDefinition) -- the parent
///   itself, or the nearest ancestor above it when the parent is no
///   discovered struct. The result is <c>FDeclaredParent</c>, which
///   <c>ParentOf</c> answers from, and <c>ParentName</c>, the name of that
///   struct.
///   An instance of a generic class has a definition in every unit that
///   uses it; all of them lead to the one struct and name the same
///   parent. Where definitions that lead to one struct name different
///   parents, the struct stands for more than one type -- two generic
///   classes of one name, of which one struct was discovered -- and it
///   gets no parent, as a struct no definition leads to gets none.
///   Nothing here looks at a layout or at a name: a class of captured
///   variables has TInterfacedObject, as its definition says.
/// </summary>
procedure TRsmReader.ResolveDeclaredParents;
const
  Unseen    = -2;
  Ambiguous = -3;
var
  Chain    : TArray<Integer>;
  Classes  : IList<TRsmClassInfo>;
  Def      : TRsmTypeDef;
  DefCount : Integer;
  First    : UInt32;
  Info     : TRsmClassInfo;
  Number   : UInt32;
  Own      : Integer;
  Parent   : Integer;
  ParentNo : UInt32;
  ParentU  : Integer;
  Tag      : Byte;
begin
  Classes := FScanner.Classes;
  SetLength(FDeclaredParent, Classes.Count);
  for var I: Integer := 0 to High(FDeclaredParent) do
    FDeclaredParent[I] := Unseen;
  for var U: Integer := 0 to FScanner.SourceFiles.Count - 1 do
  begin
    DefCount := FScanner.UnitTypes.TypeDefCount(U);
    First := FScanner.UnitTypes.TypeDefFirstNumber(U);
    for var D: Integer := 0 to DefCount - 1 do
    begin
      Number := First + UInt32(D);
      Tag := FScanner.TypeDefTagOf(U, Number);
      if (Tag <> TRsmTypeDefTag.CLASS_TYPE) and (Tag <> TRsmTypeDefTag.OBJECT_TYPE) then Continue;
      Own := FindStructByTypeNumber(U, Number);
      if Own < 0 then Continue;
      Parent := -1;
      if FScanner.ReadTypeDef(U, Number, Def) and
         FollowTypeNumber(U, Def.RefNumber, ParentU, ParentNo) then
      begin
        Chain := ClassChainOfDefinition(ParentU, ParentNo, 1);
        if Length(Chain) > 0 then
          Parent := Chain[0];
      end;
      if FDeclaredParent[Own] = Unseen then
        FDeclaredParent[Own] := Parent
      else if FDeclaredParent[Own] <> Parent then
        FDeclaredParent[Own] := Ambiguous;
    end;
  end;
  for var I: Integer := 0 to High(FDeclaredParent) do
  begin
    if FDeclaredParent[I] < 0 then
      FDeclaredParent[I] := -1;
    Info := Classes[I];
    if FDeclaredParent[I] >= 0 then
      Info.ParentName := Classes[FDeclaredParent[I]].Name
    else
      Info.ParentName := '';
    Classes[I] := Info;
  end;
end;

/// <summary>
///   Looks among the members of one definition for the declaration with
///   the number <paramref name="ANumber"/> that a property reads. The
///   result is the index of the member, -1 for none, and
///   <paramref name="AKind"/> what it is: a field (the number is that of
///   the field), a method called directly (the number is that of its
///   routine), a virtual method (the number is that of the method as a
///   member; it is called through its slot) or a class variable.
/// </summary>
function TRsmReader.FindPropertyTarget(const AMembers: TArray<TRsmTypeDefMember>; ANumber: UInt32;
  out AKind: TRsmPropertyRead): Integer;
begin
  AKind := prNone;
  for var I: Integer := 0 to High(AMembers) do
    case AMembers[I].Tag of
      TRsmTypeDefMemberTag.FIELD:
        if AMembers[I].Symbol = ANumber then
        begin
          AKind := prField;
          Exit(I);
        end;
      TRsmTypeDefMemberTag.METHOD:
        if AMembers[I].Symbol = ANumber then
        begin
          AKind := prVirtualMethod;
          Exit(I);
        end
        else if AMembers[I].Value = ANumber then
        begin
          AKind := prStaticMethod;
          Exit(I);
        end;
      TRsmTypeDefMemberTag.CLASS_VAR:
        if AMembers[I].Value = ANumber then
        begin
          AKind := prClassVar;
          Exit(I);
        end;
    end;
  Result := -1;
end;

/// <summary>
///   Fills in <paramref name="AProperty"/> that it reads the member
///   <paramref name="AMember"/> as <paramref name="AKind"/>
///   (FindPropertyTarget). The member is one of the definition of the
///   type <paramref name="ADefNumber"/> of the unit
///   <paramref name="ADefSourceFileIdx"/>; with
///   <paramref name="AIsOwn"/> that is the definition that declares the
///   property, and a field found there is named.
/// </summary>
procedure TRsmReader.ApplyPropertyTarget(const AMember: TRsmTypeDefMember; AKind: TRsmPropertyRead;
  ADefSourceFileIdx: Integer; ADefNumber: UInt32; AIsOwn: Boolean; var AProperty: TRsmClassProperty);
begin
  AProperty.Read := AKind;
  case AKind of
    prField:
    begin
      AProperty.FieldOffset := UInt32(AMember.Value);
      if AIsOwn then
        AProperty.UnderlyingField := FScanner.TypeDefMemberName(AMember);
    end;
    prStaticMethod, prVirtualMethod:
    begin
      if AKind = prVirtualMethod then
        AProperty.GetterSlot := Integer(AMember.Slot);
      AProperty.GetterName := FScanner.TypeDefMemberName(AMember);
      MethodOwnerOf(ADefSourceFileIdx, ADefNumber, AProperty.GetterClass, AProperty.GetterUnit);
    end;
  end;
end;

/// <summary>
///   FindPropertyTarget and ApplyPropertyTarget for the members of one
///   definition. False when none of them has the number.
/// </summary>
function TRsmReader.MatchPropertyTarget(const AMembers: TArray<TRsmTypeDefMember>; ADefSourceFileIdx: Integer;
  ADefNumber: UInt32; AIsOwn: Boolean; ANumber: UInt32; var AProperty: TRsmClassProperty): Boolean;
var
  Idx : Integer;
  Kind: TRsmPropertyRead;
begin
  Idx := FindPropertyTarget(AMembers, ANumber, Kind);
  Result := Idx >= 0;
  if Result then
    ApplyPropertyTarget(AMembers[Idx], Kind, ADefSourceFileIdx, ADefNumber, AIsOwn, AProperty);
end;

/// <summary>
///   The generic type the definition <paramref name="ANumber"/> of the
///   unit <paramref name="ASourceFileIdx"/> is an instance of, as the type
///   number it has in that unit. A unit that uses
///   <c>TList&lt;Integer&gt;</c> has a definition of the instance, with
///   its fields at their offsets, and a definition that joins it to the
///   generic type and the type arguments (DPT.Rsm.Format.md, type
///   definitions, instance of a generic type): its <c>InstanceNumber</c>
///   is the instance, its <c>RefNumber</c> the generic type. False for a
///   definition that is no instance.
/// </summary>
function TRsmReader.GenericTypeOf(ASourceFileIdx: Integer; ANumber: UInt32; out AGenericNumber: UInt32): Boolean;
var
  Def   : TRsmTypeDef;
  First : UInt32;
  Key   : UInt64;
  Number: UInt32;
begin
  AGenericNumber := 0;
  if Length(FGenericUnitsDone) <> FScanner.SourceFiles.Count then
    SetLength(FGenericUnitsDone, FScanner.SourceFiles.Count);
  if not FGenericUnitsDone[ASourceFileIdx] then
  begin
    FGenericUnitsDone[ASourceFileIdx] := True;
    First := FScanner.UnitTypes.TypeDefFirstNumber(ASourceFileIdx);
    for var D: Integer := 0 to FScanner.UnitTypes.TypeDefCount(ASourceFileIdx) - 1 do
    begin
      Number := First + UInt32(D);
      if (FScanner.TypeDefTagOf(ASourceFileIdx, Number) <> TRsmTypeDefTag.GENERIC_INSTANCE) or
         not FScanner.ReadTypeDef(ASourceFileIdx, Number, Def) or
         (Def.InstanceNumber = 0) or (Def.RefNumber = 0) then Continue;
      Key := (UInt64(ASourceFileIdx) shl 32) or Def.InstanceNumber;
      if not FGenericOfInstance.ContainsKey(Key) then
        FGenericOfInstance[Key] := Def.RefNumber;
    end;
  end;
  Result := FGenericOfInstance.TryGetValue((UInt64(ASourceFileIdx) shl 32) or ANumber, AGenericNumber);
end;

/// <summary>
///   A property that reads a member of an ancestor which is an instance of
///   a generic type of the same unit carries the number the member has in
///   the definition of the generic type, not in that of the instance
///   (<c>TChild = class(TBase&lt;Int64&gt;)</c> with
///   <c>property P: Integer read FOfBase</c>). The instance
///   <paramref name="AInstanceNumber"/> of the unit
///   <paramref name="AInstanceUnit"/> has the same members in the same
///   order, with the offsets and routines of the instance: the member at
///   the position of the one found in the generic type is the one read.
///   False when the definition is no instance, the generic type is not of
///   the unit <paramref name="ASourceFileIdx"/> whose number
///   <paramref name="ANumber"/> is, it has no member of that number, or
///   the instance has another member at that position.
/// </summary>
function TRsmReader.MatchThroughGenericType(AInstanceUnit: Integer; AInstanceNumber: UInt32;
  const AInstanceMembers: TArray<TRsmTypeDefMember>; ASourceFileIdx: Integer; ANumber: UInt32;
  var AProperty: TRsmClassProperty): Boolean;
var
  Def          : TRsmTypeDef;
  GenericNo    : UInt32;
  GenericNumber: UInt32;
  GenericUnit  : Integer;
  Idx          : Integer;
  Kind         : TRsmPropertyRead;
  Members      : TArray<TRsmTypeDefMember>;
begin
  Result := False;
  if not GenericTypeOf(AInstanceUnit, AInstanceNumber, GenericNumber) or
     not FollowTypeNumber(AInstanceUnit, GenericNumber, GenericUnit, GenericNo) or
     (GenericUnit <> ASourceFileIdx) or
     not FScanner.ReadTypeDefMembers(GenericUnit, GenericNo, Def, Members) then Exit;
  Idx := FindPropertyTarget(Members, ANumber, Kind);
  if (Idx < 0) or (Idx > High(AInstanceMembers)) or (AInstanceMembers[Idx].Tag <> Members[Idx].Tag) or
     not SameIdentifier(FScanner.TypeDefMemberName(AInstanceMembers[Idx]),
       FScanner.TypeDefMemberName(Members[Idx])) then Exit;
  ApplyPropertyTarget(AInstanceMembers[Idx], Kind, AInstanceUnit, AInstanceNumber, False, AProperty);
  Result := True;
end;

/// <summary>
///   A method of a generic type in another unit is imported under the
///   name of the generic type (<c>TBase`1.GetValue</c>), which no struct
///   has: the routine belongs to the instance the class descends from.
///   Among the ancestors of the definition <paramref name="ADef"/> of the
///   unit <paramref name="ASourceFileIdx"/> the instance of the generic
///   type <c>GetterClass</c> of the unit <c>GetterUnit</c> is looked for,
///   and its struct takes their place. They stay when no ancestor is one.
/// </summary>
procedure TRsmReader.OwnerOfGenericMethod(ASourceFileIdx: Integer; const ADef: TRsmTypeDef;
  var AProperty: TRsmClassProperty);
const
  MaxDepth = 64;
var
  CurUnit      : Integer;
  Def          : TRsmTypeDef;
  Entry        : TRsmUnitTypeEntry;
  GenericNo    : UInt32;
  GenericNumber: UInt32;
  GenericUnit  : Integer;
  NextNo       : UInt32;
  NextUnit     : Integer;
begin
  CurUnit := ASourceFileIdx;
  Def := ADef;
  for var Depth: Integer := 1 to MaxDepth do
  begin
    if (Def.RefNumber = 0) or not FollowTypeNumber(CurUnit, Def.RefNumber, NextUnit, NextNo) then Exit;
    if GenericTypeOf(NextUnit, NextNo, GenericNumber) and
       FollowTypeNumber(NextUnit, GenericNumber, GenericUnit, GenericNo) and
       SameIdentifier(FScanner.SourceFiles[GenericUnit].UnitName, AProperty.GetterUnit) and
       FScanner.UnitTypes.FindType(GenericUnit, GenericNo, Entry) and
       SameIdentifier(FScanner.UnitTypes.NameAt(Entry.RecordPos), AProperty.GetterClass) then
    begin
      MethodOwnerOf(NextUnit, NextNo, AProperty.GetterClass, AProperty.GetterUnit);
      Exit;
    end;
    if not FScanner.ReadTypeDef(NextUnit, NextNo, Def) then Exit;
    CurUnit := NextUnit;
  end;
end;

/// <summary>
///   The names a method of the type <paramref name="ADefNumber"/> of the
///   unit <paramref name="ADefSourceFileIdx"/> has its routine under
///   (FindMethodProc): the name of the type and the unit that declares
///   it. A listed struct says the name, a class also its unit, for an
///   instance of a generic class that of the generic class. The table of
///   the unit's types can name the number otherwise: a type has an entry
///   for each of its names (<c>TAlias = TType</c>), and an alias declared
///   in front of the class comes first. A record has no unit of its own:
///   it is the unit of the definition, or, for an instance of a generic
///   record, the unit its name in the table has in braces. A type that is
///   no listed struct goes by that name alone.
/// </summary>
procedure TRsmReader.MethodOwnerOf(ADefSourceFileIdx: Integer; ADefNumber: UInt32;
  out AClassName, AUnitName: String);
var
  Close   : Integer;
  Entry   : TRsmUnitTypeEntry;
  Registry: String;
  Struct  : Integer;
begin
  AClassName := '';
  AUnitName := '';
  Registry := '';
  if FScanner.UnitTypes.FindType(ADefSourceFileIdx, ADefNumber, Entry) then
    Registry := FScanner.UnitTypes.NameAt(Entry.RecordPos);
  Close := Registry.IndexOf('}');
  if Registry.StartsWith('{') and (Close > 0) then
  begin
    AUnitName := Registry.Substring(1, Close - 1);
    Registry := Registry.Substring(Close + 1);
  end;
  Struct := FindStructByTypeNumber(ADefSourceFileIdx, ADefNumber);
  if Struct >= 0 then
  begin
    AClassName := FScanner.Classes[Struct].Name;
    if FScanner.Classes[Struct].UnitName <> '' then
      AUnitName := FScanner.Classes[Struct].UnitName;
  end
  else
    AClassName := Registry;
  if AUnitName = '' then
    AUnitName := FScanner.SourceFiles[ADefSourceFileIdx].UnitName;
end;

/// <summary>
///   A property that reads a virtual method of an ancestor in another
///   unit names it through a member without a name, which says the slot
///   alone. The method has its name where an ancestor declares or
///   overrides it: the nearest one with that slot gives
///   <c>GetterName</c>, <c>GetterClass</c> and <c>GetterUnit</c>. They
///   stay empty when no definition of an ancestor has the slot.
/// </summary>
procedure TRsmReader.NameVirtualGetter(ASourceFileIdx: Integer; const ADef: TRsmTypeDef;
  var AProperty: TRsmClassProperty);
const
  MaxDepth = 64;
var
  CurUnit : Integer;
  Def     : TRsmTypeDef;
  Members : TArray<TRsmTypeDefMember>;
  NextNo  : UInt32;
  NextUnit: Integer;
begin
  CurUnit := ASourceFileIdx;
  Def := ADef;
  for var Depth: Integer := 1 to MaxDepth do
  begin
    if (Def.RefNumber = 0) or not FollowTypeNumber(CurUnit, Def.RefNumber, NextUnit, NextNo) then Exit;
    if not FScanner.ReadTypeDefMembers(NextUnit, NextNo, Def, Members) then Exit;
    CurUnit := NextUnit;
    for var I: Integer := 0 to High(Members) do
      if (Members[I].Tag = TRsmTypeDefMemberTag.METHOD) and (Members[I].NameLen > 0) and
         ((Members[I].Form and TRsmTypeDefMemberTag.FormVirtual) <> 0) and
         (Members[I].Slot = AProperty.GetterSlot) then
      begin
        AProperty.GetterName := FScanner.TypeDefMemberName(Members[I]);
        MethodOwnerOf(NextUnit, NextNo, AProperty.GetterClass, AProperty.GetterUnit);
        Exit;
      end;
  end;
end;

/// <summary>
///   Finds what a property reads. <paramref name="ANumber"/> is the
///   number its record carries: a declaration number of the unit
///   <paramref name="ASourceFileIdx"/>, 0 for a property without a read
///   part. The declaration is, in this order,
///   <list type="bullet">
///     <item>a member of the definition that declares the property
///       (<paramref name="AMembers"/>) -- also for a field of a field, an
///       element of an array field, a field of an ancestor in another
///       unit and a virtual method of such an ancestor: the definition
///       has a member without a name for each, with the offset or the
///       slot;</item>
///     <item>a member of an ancestor that the same unit declares, for an
///       ancestor that is an instance of a generic type of the unit a
///       member of that generic type (MatchThroughGenericType);</item>
///     <item>a routine of another unit, which the import block of the unit
///       names as <c>&lt;Type&gt;.&lt;Method&gt;</c> under the unit that
///       declares it (Scanner.ImportedDeclaration): a method of an
///       ancestor there that is called directly. For a method of a
///       generic type the instance among the ancestors is its owner
///       (OwnerOfGenericMethod).</item>
///   </list>
///   <c>prUnresolved</c> when the number is none of them.
/// </summary>
procedure TRsmReader.ResolvePropertyRead(ASourceFileIdx: Integer; ADefNumber: UInt32; const ADef: TRsmTypeDef;
  const AMembers: TArray<TRsmTypeDefMember>; ANumber: UInt32; var AProperty: TRsmClassProperty);
const
  MaxDepth = 64;
var
  Def       : TRsmTypeDef;
  Dot       : Integer;
  ImportName: String;
  ImportTag : Byte;
  ImportUnit: String;
  Members   : TArray<TRsmTypeDefMember>;
  NextNo    : UInt32;
  NextUnit  : Integer;
begin
  AProperty.Read := prNone;
  if ANumber = 0 then Exit;
  if MatchPropertyTarget(AMembers, ASourceFileIdx, ADefNumber, True, ANumber, AProperty) then
  begin
    if (AProperty.Read = prVirtualMethod) and (AProperty.GetterName = '') then
    begin
      AProperty.GetterClass := '';
      AProperty.GetterUnit := '';
      NameVirtualGetter(ASourceFileIdx, ADef, AProperty);
    end;
    Exit;
  end;
  Def := ADef;
  for var Depth: Integer := 1 to MaxDepth do
  begin
    if (Def.RefNumber = 0) or
       not FollowTypeNumber(ASourceFileIdx, Def.RefNumber, NextUnit, NextNo) or
       (NextUnit <> ASourceFileIdx) or
       not FScanner.ReadTypeDefMembers(NextUnit, NextNo, Def, Members) then Break;
    if MatchPropertyTarget(Members, NextUnit, NextNo, False, ANumber, AProperty) or
       MatchThroughGenericType(NextUnit, NextNo, Members, ASourceFileIdx, ANumber, AProperty) then Exit;
  end;
  AProperty.Read := prUnresolved;
  if FScanner.ImportedDeclaration(ASourceFileIdx, ANumber, ImportTag, ImportName, ImportUnit) and
     (ImportTag = TRsmTag.UNIT_USE_SYMBOL) then
  begin
    Dot := ImportName.LastIndexOf('.');
    if (Dot > 0) and (Dot < Length(ImportName) - 1) then
    begin
      AProperty.Read := prStaticMethod;
      AProperty.GetterClass := ImportName.Substring(0, Dot);
      AProperty.GetterName := ImportName.Substring(Dot + 1);
      AProperty.GetterUnit := ImportUnit;
      OwnerOfGenericMethod(ASourceFileIdx, ADef, AProperty);
    end;
  end;
end;

/// <summary>
///   Size of the type with the index <paramref name="ATypeIdx"/> of the
///   unit <paramref name="ASourceFileIdx"/>: the index is followed to the
///   definition of the type in the unit that declares it, and the head of
///   that definition gives the size. 0 for a type whose definition is not
///   found.
/// </summary>
function TRsmReader.TypeSizeOf(ASourceFileIdx: Integer; ATypeIdx: UInt32): UInt32;
var
  DefNumber: UInt32;
  DefUnit  : Integer;
  Number   : UInt32;
  Size     : UInt64;
begin
  Result := 0;
  if DecodeTypeIndex(ATypeIdx, Number) and FollowTypeNumber(ASourceFileIdx, Number, DefUnit, DefNumber) and
     FScanner.TypeDefSizeOf(DefUnit, DefNumber, Size) and (Size <= High(UInt32)) then
    Result := UInt32(Size);
end;

/// <summary>
///   Gives the struct <paramref name="AClassIdx"/> the fields its type
///   definition declares, <paramref name="AMembers"/> of a definition of
///   the unit <paramref name="ASourceFileIdx"/>: each named field member
///   with its name, its offset and its type, in the order of the
///   definition, which is that of the declaration. Whatever the struct
///   listed before is replaced: a field the definition does not have is
///   none of this type. An unnamed field member is the storage of a
///   property without a field of its own and no field to name.
///   <para>The type of a field as a struct comes from the declaration
///   of its type (FieldRecordType): a class or record gives
///   <c>TypeIdx</c>, a pointer type whose definition names a record
///   <c>PointerTargetTypeIdx</c>. The size of a field is the size of its
///   type by the definition of that type (TypeSizeOf), not the distance
///   to the next field: the distance counts the padding in front of the
///   next field in, is nothing for the last field of a class and nothing
///   for the fields of a variant part that share an offset.</para>
/// </summary>
procedure TRsmReader.ListDeclaredFields(ASourceFileIdx, AClassIdx: Integer;
  const AMembers: TArray<TRsmTypeDefMember>);
var
  DefTag       : Byte;
  Info         : TRsmClassInfo;
  List         : IList<TRsmClassMember>;
  Member       : TRsmClassMember;
  PointerTarget: Integer;
  StructIdx    : Integer;
  TypeName     : String;
begin
  Info := FScanner.Classes[AClassIdx];
  List := Collections.NewPlainList<TRsmClassMember>;
  for var M: Integer := 0 to High(AMembers) do
  begin
    if (AMembers[M].Tag <> TRsmTypeDefMemberTag.FIELD) or (AMembers[M].NameLen = 0) then Continue;
    Member := Default(TRsmClassMember);
    Member.Name := FScanner.TypeDefMemberName(AMembers[M]);
    Member.Offset := UInt32(AMembers[M].Value);
    Member.UnitTypeIdx := EncodeTypeIndex(AMembers[M].TypeNo);
    Member.SourceFileIdx := ASourceFileIdx;
    Member.Size := TypeSizeOf(ASourceFileIdx, Member.UnitTypeIdx);
    if FieldRecordType(ASourceFileIdx, Member.UnitTypeIdx, StructIdx, TypeName, DefTag, PointerTarget) then
    begin
      if StructIdx >= 0 then
        Member.TypeIdx := FScanner.Classes[StructIdx].TypeIdx
      else if (DefTag = TRsmTypeDefTag.POINTER) and (PointerTarget >= 0) then
        Member.PointerTargetTypeIdx := FScanner.Classes[PointerTarget].TypeIdx;
    end;
    List.Add(Member);
  end;
  Info.Members := List;
  FScanner.Classes[AClassIdx] := Info;
end;

/// <summary>
///   Lists the fields and the properties of every class, record and
///   old-style object from the type definitions (DPT.Rsm.Format.md, type
///   definitions of a unit, "Members"): the definition of a type has a
///   member for each field and each property it declares. The struct the
///   definition leads to (FindStructByTypeNumber) gets the fields as
///   <c>Members</c> (ListDeclaredFields) and the properties, with the
///   type of each, its index and the declaration it reads, as
///   <c>Properties</c>.
///   An instance of a generic type has a definition in every unit that
///   uses it; the first one is taken. A property declared again without a
///   type (<c>property Name;</c>, to change its visibility) has no type
///   number and is not listed: the ancestor that declares it has it.
///   The field or property of an ancestor is not listed for the
///   descendant; FindClassMember and FindClassProperty follow the
///   parents.
/// </summary>
procedure TRsmReader.ResolveDeclaredMembers;
var
  Classes : IList<TRsmClassInfo>;
  Def     : TRsmTypeDef;
  DefCount: Integer;
  Done    : TArray<Boolean>;
  First   : UInt32;
  Info    : TRsmClassInfo;
  List    : IList<TRsmClassProperty>;
  Members : TArray<TRsmTypeDefMember>;
  Number  : UInt32;
  Own     : Integer;
  Prop    : TRsmClassProperty;
  Signature: TRsmTypeDef;
  Tag     : Byte;
begin
  Classes := FScanner.Classes;
  SetLength(Done, Classes.Count);
  for var I: Integer := 0 to Classes.Count - 1 do
    if Classes[I].Properties <> nil then
    begin
      Info := Classes[I];
      Info.Properties := nil;
      Classes[I] := Info;
    end;
  for var U: Integer := 0 to FScanner.SourceFiles.Count - 1 do
  begin
    DefCount := FScanner.UnitTypes.TypeDefCount(U);
    First := FScanner.UnitTypes.TypeDefFirstNumber(U);
    for var D: Integer := 0 to DefCount - 1 do
    begin
      Number := First + UInt32(D);
      Tag := FScanner.TypeDefTagOf(U, Number);
      if (Tag <> TRsmTypeDefTag.CLASS_TYPE) and (Tag <> TRsmTypeDefTag.RECORD_TYPE) and
         (Tag <> TRsmTypeDefTag.OBJECT_TYPE) then Continue;
      Own := FindStructByTypeNumber(U, Number);
      if (Own < 0) or Done[Own] then Continue;
      if not FScanner.ReadTypeDefMembers(U, Number, Def, Members) then Continue;
      Done[Own] := True;
      ListDeclaredFields(U, Own, Members);
      List := nil;
      for var M: Integer := 0 to High(Members) do
      begin
        if (Members[M].Tag <> TRsmTypeDefMemberTag.PROP) or (Members[M].TypeNo = 0) or
           (Members[M].NameLen = 0) then Continue;
        Prop := Default(TRsmClassProperty);
        Prop.Name := FScanner.TypeDefMemberName(Members[M]);
        Prop.UnitTypeIdx := EncodeTypeIndex(Members[M].TypeNo);
        Prop.SourceFileIdx := U;
        Prop.HasIndex := Members[M].PropIndex <> TRsmTypeDefMemberTag.PropertyNoIndex;
        if Prop.HasIndex then
          Prop.Index := Integer(Members[M].PropIndex);
        Prop.IsDefault := (Members[M].Form and TRsmTypeDefMemberTag.FormDefault) <> 0;
        // A property with parameters has a signature as its type: a
        // procedural type without a declaration, whose result is the type
        // of the elements. The type of an event has a declaration.
        if (FScanner.TypeDefTagOf(U, Members[M].TypeNo) = TRsmTypeDefTag.PROCEDURAL) and
           FScanner.ReadTypeDef(U, Members[M].TypeNo, Signature) and (Signature.Symbol = 0) then
        begin
          Prop.IsArray := True;
          Prop.UnitTypeIdx := EncodeTypeIndex(Signature.RefNumber);
        end;
        Prop.IsClassProperty := (Members[M].Flags and TRsmTypeDefMemberTag.FlagOfClass) <> 0;
        ResolvePropertyRead(U, Number, Def, Members, Members[M].PropRead, Prop);
        if List = nil then
          List := Collections.NewPlainList<TRsmClassProperty>;
        List.Add(Prop);
      end;
      if List <> nil then
      begin
        Info := Classes[Own];
        Info.Properties := List;
        Classes[Own] := Info;
      end;
    end;
  end;
end;

/// <summary>
///   The parent of the struct <paramref name="AClassIdx"/> as an index
///   into <c>Classes</c>, -1 when it has none: the struct
///   <c>ParentName</c> names. Following it from struct to struct gives
///   the ancestors without a lookup by name, which matters where two
///   structs have one name.
/// </summary>
function TRsmReader.ParentOf(AClassIdx: Integer): Integer;
begin
  Result := -1;
  if (AClassIdx >= 0) and (AClassIdx <= High(FDeclaredParent)) then
    Result := FDeclaredParent[AClassIdx];
end;

/// <summary>
///   The type index of a type number as the records carry it: the bytes
///   of its varint, the first in the low byte (DecodeTypeIndex reads it
///   back). 0 for a number that takes more than four bytes.
/// </summary>
function TRsmReader.EncodeTypeIndex(ANumber: UInt32): UInt32;
begin
  if ANumber < $80 then
    Result := ANumber shl 1
  else if ANumber < $4000 then
    Result := (ANumber shl 2) or 1
  else if ANumber < $200000 then
    Result := (ANumber shl 3) or 3
  else if ANumber < $10000000 then
    Result := (ANumber shl 4) or 7
  else
    Result := 0;
end;

/// <summary>
///   The number a type index stands for. <paramref name="ATypeIdx"/> holds
///   the raw little-endian bytes of the index varint as the records carry
///   it. False when the bytes are not a well-formed index: every stored
///   byte must belong to the varint, and the varint must be the shortest
///   one for its value (a 1-byte form holds 0..127, each further byte adds
///   7 bits) -- otherwise a width was mis-judged where the bytes were read.
/// </summary>
function TRsmReader.DecodeTypeIndex(ATypeIdx: UInt32; out ANumber: UInt32): Boolean;
var
  ByteLen: Integer;
  Raw    : array[0..4] of Byte;
  Value  : UInt64;
begin
  Result := False;
  ANumber := 0;
  if ATypeIdx = 0 then Exit;
  Raw[0] := Byte(ATypeIdx);
  Raw[1] := Byte(ATypeIdx shr 8);
  Raw[2] := Byte(ATypeIdx shr 16);
  Raw[3] := Byte(ATypeIdx shr 24);
  Raw[4] := 0;
  if not RsmReadVarUInt(@Raw[0], SizeOf(Raw), 0, Value, ByteLen) then Exit;
  if (ByteLen < 1) or (ByteLen > 4) then Exit;
  if (ByteLen < 4) and ((ATypeIdx shr (8 * ByteLen)) <> 0) then Exit;
  if (ByteLen > 1) and (Value < (UInt64(1) shl (7 * (ByteLen - 1)))) then Exit;
  if Value = 0 then Exit;
  ANumber := UInt32(Value);
  Result := True;
end;

/// <summary>
///   Follows the type number <paramref name="ANumber"/> of the unit
///   <paramref name="ASourceFileIdx"/> to the unit that declares the type
///   and the number the type has there. A number above the unit's import
///   count is one of its own types and already the answer. An import is
///   followed through its segment header, which names the declaring unit,
///   to that unit's registry entry with the import's link token (or, when
///   no entry carries the token, with the imported name); the number of
///   that entry is looked at the same way, because the entry can itself
///   stand for a type the declaring unit imports (an alias). False when
///   the chain cannot be followed: the declaring unit has no source-file
///   record, its import list was not read to the end, or no registry entry
///   matches.
/// </summary>
function TRsmReader.FollowTypeNumber(ASourceFileIdx: Integer; ANumber: UInt32;
  out ADefSourceFileIdx: Integer; out ADefNumber: UInt32): Boolean;
const
  MaxHops = 8;
var
  Cached    : UInt64;
  CacheKey  : UInt64;
  DeclUnit  : Integer;
  Entry     : TRsmUnitTypeEntry;
  EntryPos  : NativeUInt;
  Found     : Boolean;
  ImportName: String;
  Number    : UInt32;
  SrcFile   : TRsmSourceFile;
  SrcFiles  : IList<TRsmSourceFile>;
  Token     : UInt32;
  UnitIdx   : Integer;
begin
  Result := False;
  ADefSourceFileIdx := -1;
  ADefNumber := 0;
  SrcFiles := FScanner.SourceFiles;
  if (SrcFiles = nil) or (ASourceFileIdx < 0) or (ASourceFileIdx >= SrcFiles.Count) or (ANumber = 0) then Exit;
  CacheKey := (UInt64(ASourceFileIdx) shl 32) or ANumber;
  if FTypeDefCache.TryGetValue(CacheKey, Cached) then
  begin
    if Cached = 0 then Exit;
    ADefSourceFileIdx := Integer(Cached shr 32) - 1;
    ADefNumber := UInt32(Cached);
    Exit(True);
  end;

  UnitIdx := ASourceFileIdx;
  Number := ANumber;
  for var Hop: Integer := 0 to MaxHops do
  begin
    SrcFile := SrcFiles[UnitIdx];
    if Number > UInt32(Length(SrcFile.TypeImportOffsets)) then
    begin
      if SrcFile.TypeImportsComplete then
      begin
        ADefSourceFileIdx := UnitIdx;
        ADefNumber := Number;
        Result := True;
      end;
      Break;
    end;
    if Length(SrcFile.TypeImportSegments) < Integer(Number) then Break;
    EntryPos := SrcFile.TypeImportOffsets[Integer(Number) - 1];
    DeclUnit := FScanner.FindSourceFileByUnitName(
      FScanner.TypeImportName(SrcFile.TypeImportSegments[Integer(Number) - 1]));
    if DeclUnit < 0 then Break;
    ImportName := FScanner.TypeImportName(EntryPos);
    Found := FScanner.TypeImportToken(EntryPos, Token) and
      FScanner.UnitTypes.FindTypeByToken(DeclUnit, Token, ImportName, Entry);
    if not Found then
      Found := FScanner.UnitTypes.FindTypeByName(DeclUnit, ImportName, Entry);
    if not Found then Break;
    UnitIdx := DeclUnit;
    Number := Entry.Number;
  end;

  if Result then
    FTypeDefCache[CacheKey] := (UInt64(ADefSourceFileIdx + 1) shl 32) or ADefNumber
  else
    FTypeDefCache[CacheKey] := 0;
end;

/// <summary>
///   The unit that declares the unit-level variable
///   <paramref name="AName"/> (bare or qualified with its unit), as an
///   index into SourceFiles; -1 when no unit or more than one unit
///   declares the name, or its unit has no record. This is the unit in
///   whose numbering the variable's type index counts. A caller that
///   knows where in the program the name is used asks
///   <c>FindUnitVariable</c> instead.
/// </summary>
function TRsmReader.FindGlobalSourceFileIdx(const AName: String): Integer;
var
  Candidates: TArray<String>;
  Variable  : TRsmUnitVariable;
begin
  Result := -1;
  if FindUnitVariable(AName, -1, Variable, Candidates) = uvmFound then
    Result := Variable.SourceFileIdx;
end;

/// <summary>
///   The type of the unit-level variable <paramref name="AName"/> (bare or
///   qualified with its unit): its type index and what the index means in
///   the unit that declares the variable. The index of a variable is as
///   local to its unit as that of a parameter; the same number is another
///   type in the next unit. The index is 0 when no unit declares the name
///   or more than one does; see <c>FindUnitVariable</c>.
/// </summary>
function TRsmReader.ResolveGlobalTypeIndex(const AName: String; out ATypeIdx: UInt32;
  out ATypeName: String): TRsmTypeIndexOrigin;
var
  Candidates: TArray<String>;
  Variable  : TRsmUnitVariable;
begin
  Result := tioUnknown;
  ATypeName := '';
  ATypeIdx := 0;
  if FindUnitVariable(AName, -1, Variable, Candidates) <> uvmFound then Exit;
  ATypeIdx := Variable.TypeIdx;
  Result := ResolveUnitTypeIndex(Variable.SourceFileIdx, ATypeIdx, ATypeName);
end;

function TRsmReader.GetUnitVariables: IList<TRsmUnitVariable>;
begin
  Result := FScanner.UnitVariables;
end;

/// <summary>
///   Which unit-level variable the name <paramref name="AName"/> means
///   when it is used in the unit <paramref name="AFromSourceFileIdx"/>
///   (-1: no particular unit).
///
///   A name qualified with a unit (<c>Unit.Name</c>, the unit name being
///   everything in front of the last dot) means the variable of that unit.
///   A bare name is looked up the way the source would bind it, as far as
///   the file tells:
///   <list type="number">
///     <item>the variable the unit itself declares;</item>
///     <item>the variable the unit imports under that name -- its import
///       block names the symbol under the unit that declares it;</item>
///     <item>the variable of the only unit that declares the name.</item>
///   </list>
///   When several units declare the name and neither of the first two
///   steps picks one, the result is <c>uvmAmbiguous</c> and
///   <paramref name="ACandidates"/> lists the qualified names.
///
///   A typed constant local to a routine has a record of its own
///   (<c>TRsmUnitVariable.OwnerNumber</c>). Within its unit the name means
///   the constant of the routine <paramref name="AFromProcOffset"/>
///   (<c>TRsmProc.StreamOffset</c>, 0: no particular routine), else the
///   unit-level variable, and only when the unit has neither the first
///   constant of that name local to another routine -- which the source
///   could not name from there, but a debugger may show. Outside its unit
///   such a constant is no candidate while any unit declares the name at
///   unit level.
/// </summary>
function TRsmReader.FindUnitVariable(const AName: String; AFromSourceFileIdx: Integer;
  out AVariable: TRsmUnitVariable; out ACandidates: TArray<String>;
  AFromProcOffset: NativeUInt): TRsmUnitVariableMatch;
var
  AllHits   : TArray<Integer>;
  BareName  : String;
  DotPos    : Integer;
  Hits      : TArray<Integer>;
  I         : Integer;
  Idx       : Integer;
  SrcFiles  : IList<TRsmSourceFile>;
  UnitIdx   : Integer;
  Variables : IList<TRsmUnitVariable>;

  function UnitNameOf(ASourceFileIdx: Integer): String;
  begin
    if (SrcFiles <> nil) and (ASourceFileIdx >= 0) and (ASourceFileIdx < SrcFiles.Count) then
      Result := SrcFiles[ASourceFileIdx].UnitName
    else
      Result := '';
  end;

  // The variable the name means in the unit AUnitIdx, among all records
  // of the name (ordered last to first): the constant local to the
  // routine asked from, else the first unit-level one in stream order,
  // else -- only with AOtherRoutines -- the first constant local to
  // another routine.
  function PickOfUnit(AUnitIdx: Integer; AOtherRoutines: Boolean): Boolean;
  var
    K        : Integer;
    OtherProc: Integer;
    UnitLevel: Integer;
  begin
    OtherProc := -1;
    UnitLevel := -1;
    for K := High(AllHits) downto 0 do
    begin
      if Variables[AllHits[K]].SourceFileIdx <> AUnitIdx then Continue;
      if Variables[AllHits[K]].OwnerNumber = 0 then
      begin
        if UnitLevel < 0 then
          UnitLevel := AllHits[K];
      end
      else if (AFromProcOffset <> 0) and
              (Variables[AllHits[K]].ScopeProcOffset = AFromProcOffset) then
      begin
        AVariable := Variables[AllHits[K]];
        Exit(True);
      end
      else if OtherProc < 0 then
        OtherProc := AllHits[K];
    end;
    if (UnitLevel < 0) and AOtherRoutines then
      UnitLevel := OtherProc;
    Result := UnitLevel >= 0;
    if Result then
      AVariable := Variables[UnitLevel];
  end;

begin
  Result := uvmNone;
  AVariable := Default(TRsmUnitVariable);
  AVariable.SourceFileIdx := -1;
  AVariable.PrevSameName := -1;
  ACandidates := nil;
  Variables := FScanner.UnitVariables;
  SrcFiles := FScanner.SourceFiles;
  if (Variables = nil) or (AName = '') then Exit;

  BareName := AName;
  UnitIdx := -1;
  DotPos := AName.LastIndexOf('.');
  if DotPos >= 0 then
  begin
    UnitIdx := FScanner.FindSourceFileByUnitName(AName.Substring(0, DotPos));
    if UnitIdx < 0 then Exit;
    BareName := AName.Substring(DotPos + 1);
  end;

  Idx := FScanner.LastUnitVariableNamed(BareName);
  while Idx >= 0 do
  begin
    AllHits := AllHits + [Idx];
    if Variables[Idx].OwnerNumber = 0 then
      Hits := Hits + [Idx];
    Idx := Variables[Idx].PrevSameName;
  end;
  if Length(AllHits) = 0 then Exit;
  // Across units only the unit-level declarations count, unless the name
  // exists as a constant local to routines only.
  if Length(Hits) = 0 then
    Hits := AllHits;

  if DotPos >= 0 then
  begin
    if PickOfUnit(UnitIdx, True) then
      Result := uvmFound;
    Exit;
  end;

  // 1. Declared by the unit the name is used in.
  if (AFromSourceFileIdx >= 0) and PickOfUnit(AFromSourceFileIdx, False) then
    Exit(uvmFound);
  // 2. Imported by that unit.
  if AFromSourceFileIdx >= 0 then
    for I := High(Hits) downto 0 do
    begin
      UnitIdx := Variables[Hits[I]].SourceFileIdx;
      if (UnitIdx >= 0) and SameIdentifier(
           FScanner.SymbolImportUnit(AFromSourceFileIdx, Variables[Hits[I]].Name),
           UnitNameOf(UnitIdx)) and PickOfUnit(UnitIdx, False) then
        Exit(uvmFound);
    end;
  // 3. Declared by one unit only.
  UnitIdx := Variables[Hits[0]].SourceFileIdx;
  for I := 1 to High(Hits) do
    if Variables[Hits[I]].SourceFileIdx <> UnitIdx then
    begin
      Result := uvmAmbiguous;
      Break;
    end;
  if Result <> uvmAmbiguous then
  begin
    PickOfUnit(UnitIdx, True);
    Exit(uvmFound);
  end;
  for I := High(Hits) downto 0 do
  begin
    var Qualified: String := UnitNameOf(Variables[Hits[I]].SourceFileIdx) + '.' + Variables[Hits[I]].Name;
    var Known: Boolean := False;
    for var Seen in ACandidates do
      if SameIdentifier(Seen, Qualified) then
        Known := True;
    if not Known then
      ACandidates := ACandidates + [Qualified];
  end;
end;

/// <summary>
///   Splits a dotted expression that begins with a unit-qualified variable
///   (<c>Unit.Name.Field.Field</c>) into the qualified variable and the
///   rest behind it. The longest leading part that names a variable of a
///   unit wins, so a unit whose name itself has dots is read whole. False
///   when no leading part with at least one dot is such a variable -- the
///   expression then starts with a bare name.
/// </summary>
function TRsmReader.SplitUnitVariablePrefix(const AName: String; AFromSourceFileIdx: Integer;
  out AVariablePart, ARest: String): Boolean;
var
  Candidates: TArray<String>;
  DotPos    : Integer;
  Variable  : TRsmUnitVariable;
begin
  Result := False;
  AVariablePart := '';
  ARest := '';
  DotPos := AName.LastIndexOf('.');
  while DotPos > 0 do
  begin
    AVariablePart := AName.Substring(0, DotPos);
    if AVariablePart.Contains('.') and
       (FindUnitVariable(AVariablePart, AFromSourceFileIdx, Variable, Candidates) = uvmFound) then
    begin
      ARest := AName.Substring(DotPos + 1);
      Exit(True);
    end;
    DotPos := AName.LastIndexOf('.', DotPos - 1);
  end;
  AVariablePart := '';
end;

/// <summary>
///   What the type index <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> stands for: its name, the unit that
///   declares it and, when the type is a class or record discovered in
///   that unit, the struct. For a pointer type the record it points to
///   is reported as the pointer's target: the definition of the pointer
///   type names its target type by number (<c>PointerTargetOfTypeDef</c>),
///   so the name of the pointer type plays no part and a pointer type
///   without a name has a target as well. Only where the definitions of
///   the declaring unit were not found (<c>DefTag</c> 0) is a pointer
///   type named after a record of its unit (<c>PX = ^TX</c>) taken to
///   point to that record.
/// </summary>
function TRsmReader.DescribeUnitType(ASourceFileIdx: Integer; ATypeIdx: UInt32): TRsmTypeDescription;
var
  DefEnd   : NativeUInt;
  DefName  : String;
  DefNumber: UInt32;
  DefStart : NativeUInt;
  DefUnit  : Integer;
  TargetIdx: Integer;
begin
  Result := Default(TRsmTypeDescription);
  Result.DefSourceFileIdx := -1;
  Result.StructIdx := -1;
  Result.PointerTargetIdx := -1;
  Result.Origin := ResolveUnitTypeIndex(ASourceFileIdx, ATypeIdx, Result.TypeName);
  if Result.Origin = tioUnknown then Exit;
  if not (ResolveTypeDefinition(ASourceFileIdx, ATypeIdx, DefUnit, DefNumber, DefName) and
          (DefUnit >= 0)) then Exit;
  Result.Located := True;
  Result.DefSourceFileIdx := DefUnit;
  Result.PointerTargetIdx := PointerTargetOfTypeDef(DefUnit, DefNumber, Result.DefTag);
  if DefName = '' then Exit;
  if Result.TypeName = '' then
    Result.TypeName := DefName;
  if Result.DefTag = TRsmTypeDefTag.POINTER then Exit;
  GetSourceFileRange(DefUnit, DefStart, DefEnd);
  Result.StructIdx := FindStructByTypeNumber(DefUnit, DefNumber);
  if (Result.DefTag = 0) and (Result.StructIdx < 0) and (Length(DefName) >= 2) and (DefName[1] = 'P') and
     CharInSet(DefName[2], ['A'..'Z']) then
  begin
    TargetIdx := FindStructInRangeByUnitTypeName('T' + DefName.Substring(1), DefStart, DefEnd);
    if (TargetIdx >= 0) and (FScanner.Classes[TargetIdx].Kind = skRecord) then
      Result.PointerTargetIdx := TargetIdx;
  end;
end;

/// <summary>
///   Follows a type index of the unit <paramref name="ASourceFileIdx"/> to
///   the declaration of the type: the unit that declares it, its number in
///   that unit and its name there (empty for a type without a name of its
///   own). False when the declaration cannot be located; see
///   <c>FollowTypeNumber</c>.
/// </summary>
function TRsmReader.ResolveTypeDefinition(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  out ADefSourceFileIdx: Integer; out ADefTypeNumber: UInt32; out ATypeName: String): Boolean;
var
  Entry : TRsmUnitTypeEntry;
  Number: UInt32;
begin
  ADefSourceFileIdx := -1;
  ADefTypeNumber := 0;
  ATypeName := '';
  Result := DecodeTypeIndex(ATypeIdx, Number) and
    FollowTypeNumber(ASourceFileIdx, Number, ADefSourceFileIdx, ADefTypeNumber);
  if Result and FScanner.UnitTypes.FindType(ADefSourceFileIdx, ADefTypeNumber, Entry) then
    ATypeName := FScanner.UnitTypes.NameAt(Entry.RecordPos);
end;

/// <summary>
///   The definition of the type index <paramref name="ATypeIdx"/> of the
///   unit <paramref name="ASourceFileIdx"/>, read in the unit that
///   declares the type (<paramref name="ADefSourceFileIdx"/>). Every type
///   number in <paramref name="ADef"/> counts in that unit. False when the
///   declaration cannot be located, when the type is none the declaring
///   unit defines (a built-in type) or when the definitions of that unit
///   were not found.
/// </summary>
function TRsmReader.TryGetTypeDef(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  out ADefSourceFileIdx: Integer; out ADef: TRsmTypeDef): Boolean;
var
  DefNumber: UInt32;
  Number   : UInt32;
begin
  ADef := Default(TRsmTypeDef);
  ADefSourceFileIdx := -1;
  Result := DecodeTypeIndex(ATypeIdx, Number) and
    FollowTypeNumber(ASourceFileIdx, Number, ADefSourceFileIdx, DefNumber) and
    FScanner.ReadTypeDef(ADefSourceFileIdx, DefNumber, ADef);
end;

/// <summary>
///   Whether the compiler has to finalise a value of the type with the
///   index <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> (DefNeedsFinalization). False for
///   a type whose definition is not found.
/// </summary>
function TRsmReader.TypeNeedsFinalization(ASourceFileIdx: Integer; ATypeIdx: UInt32): Boolean;
var
  DefNumber: UInt32;
  DefUnit  : Integer;
  Number   : UInt32;
begin
  Result := DecodeTypeIndex(ATypeIdx, Number) and FollowTypeNumber(ASourceFileIdx, Number, DefUnit, DefNumber) and
    DefNeedsFinalization(DefUnit, DefNumber);
end;

/// <summary>
///   Whether the compiler has to finalise a value of the type
///   <paramref name="ADefNumber"/> the unit
///   <paramref name="ADefSourceFileIdx"/> defines: a long string, an
///   interface, a dynamic array or a Variant; an array of such a type; a
///   record whose definition says so (<c>TRsmRecordFlag.MANAGED</c>: a
///   field of such a type, or one of the operators Initialize, Finalize
///   and Assign); an object with a field of such a type, whose
///   definition has no such flags. An instance of a generic type is what
///   its definition with the arguments put in is.
/// </summary>
function TRsmReader.DefNeedsFinalization(ADefSourceFileIdx: Integer; ADefNumber: UInt32): Boolean;
var
  Def    : TRsmTypeDef;
  Members: TArray<TRsmTypeDefMember>;

  function NumberNeedsIt(ANumber: UInt32): Boolean;
  var
    Number: UInt32;
    Source: Integer;
  begin
    Result := FollowTypeNumber(ADefSourceFileIdx, ANumber, Source, Number) and
      DefNeedsFinalization(Source, Number);
  end;

begin
  Result := False;
  if not FScanner.ReadTypeDefMembers(ADefSourceFileIdx, ADefNumber, Def, Members) then Exit;
  case Def.Tag of
    TRsmTypeDefTag.ANSI_STRING, TRsmTypeDefTag.WIDE_STRING, TRsmTypeDefTag.UNICODE_STRING,
    TRsmTypeDefTag.VARIANT, TRsmTypeDefTag.INTERFACE_TYPE, TRsmTypeDefTag.DYNAMIC_ARRAY:
      Result := True;
    TRsmTypeDefTag.ARRAY_TYPE:
      Result := NumberNeedsIt(Def.RefNumber);
    TRsmTypeDefTag.GENERIC_INSTANCE:
      Result := NumberNeedsIt(Def.InstanceNumber);
    TRsmTypeDefTag.RECORD_TYPE:
      Result := (Def.RecordFlags and TRsmRecordFlag.MANAGED) <> 0;
    TRsmTypeDefTag.OBJECT_TYPE:
      for var I: Integer := 0 to High(Members) do
        if (Members[I].Tag = TRsmTypeDefMemberTag.FIELD) and NumberNeedsIt(Members[I].TypeNo) then
          Exit(True);
  end;
end;

/// <summary>
///   Whether the type index <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> is an enumerated type: the unit
///   that declares the type has an enumeration definition for it
///   (<c>TRsmUnitTypes.FindEnumDef</c>). <c>eaUnknown</c> when the
///   declaration cannot be located; there is no other table to ask then.
/// </summary>
function TRsmReader.ClassifyEnumTypeIndex(ASourceFileIdx: Integer; ATypeIdx: UInt32): TRsmEnumAnswer;
var
  Def: TRsmUnitEnumDef;
begin
  Result := eaUnknown;
  if TryGetEnumTypeDef(ASourceFileIdx, ATypeIdx, Def) then
    Result := eaEnum
  else if Def.SourceFileIdx >= 0 then
    Result := eaNotEnum;
end;

/// <summary>
///   The enumeration definition of the type index
///   <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/>: storage size, lowest and highest
///   value. For a subrange of an enumeration (<c>TSub = eB..eC</c>) size
///   and value range are those of the subrange, while
///   <c>ADef.SourceFileIdx</c> and <c>ADef.Number</c> name the enumeration
///   it is a subrange of -- the type its elements are constants of. When
///   the function returns False, <c>ADef.SourceFileIdx</c> still tells
///   whether the declaration was located (0 or above: the type is no
///   enumeration) or not (-1).
/// </summary>
function TRsmReader.TryGetEnumTypeDef(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  out ADef: TRsmUnitEnumDef): Boolean;
var
  BaseNumber: UInt32;
  BaseUnit  : Integer;
  DefNumber : UInt32;
  DefUnit   : Integer;
  Number    : UInt32;
  TypeDef   : TRsmTypeDef;
begin
  Result := False;
  ADef := Default(TRsmUnitEnumDef);
  ADef.SourceFileIdx := -1;
  if not DecodeTypeIndex(ATypeIdx, Number) or
     not FollowTypeNumber(ASourceFileIdx, Number, DefUnit, DefNumber) then Exit;
  Result := FScanner.UnitTypes.FindEnumDef(DefUnit, DefNumber, ADef);
  if Result then Exit;
  // A subrange of an enumeration: the definition has the tag of an
  // enumeration, no first element, and names the enumeration as its base
  // type. The elements are the enumeration's; range and size are the
  // subrange's own.
  if FScanner.ReadTypeDef(DefUnit, DefNumber, TypeDef) and (TypeDef.Tag = TRsmTypeDefTag.ENUMERATION) and
     (TypeDef.FirstElement = 0) and (TypeDef.RefNumber <> 0) and (TypeDef.Size >= 1) and (TypeDef.Size <= 4) and
     FollowTypeNumber(DefUnit, TypeDef.RefNumber, BaseUnit, BaseNumber) and
     FScanner.UnitTypes.FindEnumDef(BaseUnit, BaseNumber, ADef) then
  begin
    ADef.MinValue := TypeDef.MinValue;
    ADef.MaxValue := TypeDef.MaxValue;
    ADef.Size := Byte(TypeDef.Size);
    Exit(True);
  end;
  ADef := Default(TRsmUnitEnumDef);
  ADef.SourceFileIdx := DefUnit;
  ADef.Number := DefNumber;
end;

/// <summary>
///   The set type the type index <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/> is: how many bytes a value has,
///   which element its first bit stands for, and its element type. The
///   definition of a set names its element type by a type number of the
///   unit that declares the set, so the element type is handed out as a
///   type index of that unit -- the names of an enumeration's elements
///   are asked for with it (TryGetEnumElementName). False for a type that
///   is no set.
/// </summary>
function TRsmReader.TryGetSetType(ASourceFileIdx: Integer; ATypeIdx: UInt32; out AInfo: TRsmSetTypeInfo): Boolean;
var
  Def        : TRsmTypeDef;
  DefUnit    : Integer;
  ElementDef : TRsmTypeDef;
  ElementUnit: Integer;
begin
  AInfo := Default(TRsmSetTypeInfo);
  AInfo.ElementSourceFileIdx := -1;
  Result := TryGetTypeDef(ASourceFileIdx, ATypeIdx, DefUnit, Def) and (Def.Tag = TRsmTypeDefTag.SET_TYPE);
  if not Result then Exit;
  AInfo.Size := Integer(Def.Size);
  AInfo.FirstOrdinal := Integer(Def.FirstByte) * 8;
  AInfo.ElementSourceFileIdx := DefUnit;
  AInfo.ElementTypeIdx := EncodeTypeIndex(Def.RefNumber);
  if TryGetTypeDef(DefUnit, AInfo.ElementTypeIdx, ElementUnit, ElementDef) then
    AInfo.ElementTag := ElementDef.Tag;
end;

/// <summary>
///   The name of the constant with the value <paramref name="AOrdinal"/>
///   of the enumerated type <paramref name="ATypeIdx"/> of the unit
///   <paramref name="ASourceFileIdx"/>. For a value inside the type's
///   range that is the element; a value outside it has a name when the
///   declaring unit gives it one (<c>const X = TMyEnum(100)</c>). False
///   for a type that is no enumeration and for a value without a name.
/// </summary>
function TRsmReader.TryGetEnumElementName(ASourceFileIdx: Integer; ATypeIdx: UInt32;
  AOrdinal: Int64; out AName: String): Boolean;
var
  Def      : TRsmUnitEnumDef;
  RecordPos: NativeUInt;
begin
  AName := '';
  Result := TryGetEnumTypeDef(ASourceFileIdx, ATypeIdx, Def) and
    FScanner.UnitTypes.FindOrdConst(Def.SourceFileIdx, Def.Number, AOrdinal, RecordPos);
  if Result then
  begin
    AName := FScanner.UnitTypes.NameAt(RecordPos);
    Result := AName <> '';
  end;
end;

function TRsmReader.DeclaringUnitOfProcNamed(const AProcName: String): String;
var
  Idx: Integer;
begin
  Result := '';
  if AProcName = '' then Exit;
  if not FScanner.ProcByName.TryGetValue(IdentifierKey(AProcName), Idx) then Exit;
  Result := DeclaringUnitOfProc(Idx);
end;

procedure TRsmReader.LoadFromFile(const AExePath: String);
begin
  FScanner.LoadFromFile(AExePath);
  RunPostProcess;
end;

procedure TRsmReader.LoadFromBytes(const ABytes: TBytes);
begin
  FScanner.LoadFromBytes(ABytes);
  RunPostProcess;
end;

procedure TRsmReader.LoadFromBuffer(ABuf: PByte; ASize: NativeInt);
begin
  FScanner.LoadFromBuffer(ABuf, ASize);
  RunPostProcess;
end;

/// <summary>
///   Links the structs that are listed under one name: FNextSameNameClass
///   leads from each to the next one in stream order, FFirstSameNameClass
///   names the first. Several structs share a name where routines of one
///   unit, or of several units, have classes of captured variables under
///   the same name.
/// </summary>
procedure TRsmReader.BuildSameNameClassChain;
var
  Classes : IList<TRsmClassInfo>;
  Count   : Integer;
  I       : Integer;
  Key     : String;
  LastSeen: IKeyValue<String, Integer>;
  Prev    : Integer;
begin
  FFirstSameNameClass.Clear;
  Classes := FScanner.Classes;
  if Classes = nil then
    Count := 0
  else
    Count := Classes.Count;
  SetLength(FNextSameNameClass, Count);
  if Count = 0 then Exit;
  LastSeen := Collections.NewPlainKeyValue<String, Integer>;
  for I := 0 to Count - 1 do
  begin
    FNextSameNameClass[I] := -1;
    Key := IdentifierKey(Classes[I].Name);
    if LastSeen.TryGetValue(Key, Prev) then
    begin
      FNextSameNameClass[Prev] := I;
      if not FFirstSameNameClass.ContainsKey(Key) then
        FFirstSameNameClass[Key] := Prev;
    end;
    LastSeen[Key] := I;
  end;
end;

procedure TRsmReader.RunPostProcess;
var
  ReportPhase: TProc<String>;

  procedure Report(const APhase: String);
  begin
    if Assigned(ReportPhase) then
      ReportPhase(APhase);
  end;

begin
  FRsmTypeIdToClassIdx.Clear;
  FTypeIdByName.Clear;
  FTypeDefCache.Clear;
  FGenericOfInstance.Clear;
  FGenericUnitsDone := nil;
  FProcFirstOfUnit := nil;
  FProcLastOfUnit := nil;
  FInstanceStructByName.Clear;
  FFirstSameNameClass.Clear;
  FNextSameNameClass := nil;
  FDeclaredParent := nil;
  if (FScanner.Buf = nil) or (FScanner.Sz < 8) then Exit;
  BuildSameNameClassChain;
  ReportPhase := FScanner.OnPhase;
  // §6.25 R1: drop phantom synthesised EnumDefs. The scanner already
  // populated EnumDefs (both $03 and synthesised) and FClasses inside
  // FScanner.LoadFromFile, and no post-process pass adds EnumDefs, so
  // filtering here is complete.
  FilterPhantomEnumDefs;
  Report('FilterPhantomEnumDefs');
  FFormatALinker.Run(FScanner.Buf, FScanner.Sz);
  Report('ScanTypeRegistry');
  // Last, when no pass adds a struct any more: the parents are indices.
  ResolveDeclaredParents;
  Report('DeriveClassParents');
  ResolveDeclaredMembers;
  Report('ResolveDeclaredMembers');
  Report('done');
end;

procedure TRsmReader.FilterPhantomEnumDefs;
// §6.25 R1 closure. The same-compilation $2A flush synthesises an
// EnumDef from whatever $25 enum constants are pending when a $2A
// surfaces -- even when that $2A is a non-enum type (a class / record /
// interface). The constants it grabs actually belong to ANOTHER enum;
// the result is a phantom (RsmDesk's <c>TPublishableVariantType</c>, a
// class in System.TypInfo, carrying TTypeKind's element names). The flush
// ALSO produces a redundant synthesised duplicate of every contiguous
// enum that already has a $03.
//
// Drops a SYNTHESISED def (never a $03-sourced one) on any of (a)/(c)/(d)/(b):
//   (a) its type name is a real VMT class (skClass) -- a class is not an
//       enum. This catches class phantoms whose borrowed constants are
//       NOT in any $03 (named consts / sparse-enum elements), which (b)
//       can't see. skClass ONLY. Whether a record of the name would be
//       as safe a sign has not been examined. The examples once given
//       against it do not hold: TThreadPriority/TUnicodeBreak are no
//       records on TFW, and TZUGFeRDXMLObjectTyp, a real 131-element
//       enum (xmlNone, xmlC...), was listed as an empty record only by
//       the property pass that ran behind this filter and is gone
//       (§4.16); no struct has its name. See §6.25.
//   (b) all its elements map to ONE $03-sourced enum. The $03 ENUM_DEF is
//       the authoritative enum oracle (RE probe, §6.25: every contiguous
//       enum has exactly one $03, no class/record has any). A different
//       $03 type name => a phantom that borrowed those constants
//       (TPublishableVariantType <- TTypeKind); the SAME name => a
//       redundant synthesised duplicate of a contiguous enum. Both are
//       superseded by the $03 def and removed.
//   (c) its name follows a definitively-non-enum convention (interface /
//       pointer alias / C / Windows struct) and shadows no $03 -- the
//       inline IsNonEnumTypeName drop (§6.25 closure (c)).
//   (d) it shares its (TypeName, UnitName) with a $03-sourced def -- the
//       same Delphi type (names are unit-unique), so the $03 is
//       authoritative and the synth is a duplicate/const-polluted view.
//       Unit-scoped, so a cross-unit homonym (different unit) survives.
//       Closes the TTokenKind-style doubling that (b) misses when shared
//       element names across sibling enums make the element->type map
//       ambiguous (§6.25; TFW: 24 such same-unit synth duplicates dropped,
//       the lone cross-unit TDataType kept).
// Sparse enums survive: the linker emits no $03 for them, so their
// elements map to no $03 and their name is not a class. They are exactly
// why the synthesis must stay. The residual still leaking after this:
// record/interface/struct phantoms (not in FClasses) that borrowed
// non-$03 constants -- fenced only by the dup-ordinal guard in
// TRsmEnumDecoder.RecordTypeRegistry when the borrow spans families.
//
// NB: the bulk win here is upstream -- the $03 reading-gap fix in
// HandleEnumDefRecord (variable header padding) that made DPT.rsm's 730
// $03 enums parse at all; before it, this filter had nothing to dedup
// against (every DPT enum was synthesised).

  // §6.25 closure (c). True when ANAME follows a definitively-non-enum
  // naming convention, so a SYNTHESISED EnumDef carrying that name is a
  // phantom (the $25 enum-constant run got flushed under a non-enum $2A
  // -- an interface, a pointer alias, or a C/Windows struct). Genuine
  // Delphi enums are T<Upper> WITHOUT exception on the corpus, so that
  // shape is protected FIRST (TZO, TLandTyp, TZUGFeRDXMLObjectTyp). The
  // matched conventions are the high-confidence ones only; E*/C* class
  // families are intentionally left (codebase-specific, higher FP risk)
  // and remain fenced by the dup-ordinal guard.
  function IsNonEnumTypeName(const AName: String): Boolean;
  var
    K        : Integer;
    AllCaps  : Boolean;
    HasLetter: Boolean;
  begin
    Result := False;
    if Length(AName) < 2 then Exit;
    // Protect every genuine enum: T<Upper>. Must come first so all-caps
    // T-names (TZO) never fall through to the ALL-CAPS rule below.
    if (AName[1] = 'T') and CharInSet(AName[2], ['A'..'Z']) then Exit;
    // Interface alias I<Upper> (IRichChunk, ISpellChecker).
    if (AName[1] = 'I') and CharInSet(AName[2], ['A'..'Z']) then Exit(True);
    // Pointer alias P<Upper> (PCLSID, PBlobRef). PtrInt (P + lowercase)
    // is intentionally NOT matched -- stay conservative.
    if (AName[1] = 'P') and CharInSet(AName[2], ['A'..'Z']) then Exit(True);
    // C-translated struct with a leading underscore (_QOS_SD_MODE).
    if AName[1] = '_' then Exit(True);
    // Windows struct tag<Upper> (tagXFORM, tagMSG).
    if (Length(AName) >= 4) and (AName[1] = 't') and (AName[2] = 'a') and
       (AName[3] = 'g') and CharInSet(AName[4], ['A'..'Z']) then Exit(True);
    // ALL-CAPS API typedef: every char A-Z/0-9/_, >=1 letter, len >= 4
    // (QOS_OBJECT_HDR, NET_STRING, GETTEXTEX, D3DVALUE). T<Upper> is
    // already excluded above.
    if Length(AName) >= 4 then
    begin
      AllCaps := True;
      HasLetter := False;
      for K := 1 to Length(AName) do
        if CharInSet(AName[K], ['A'..'Z']) then
          HasLetter := True
        else if not CharInSet(AName[K], ['0'..'9', '_']) then
        begin
          AllCaps := False;
          Break;
        end;
      if AllCaps and HasLetter then Exit(True);
    end;
  end;

var
  Defs       : IList<TRsmEnumDef>;
  ElemToType : IKeyValue<String, String>;  // lc element name -> owning $03 type name
  Names03    : IKeyValue<String, Boolean>; // lc names of $03-sourced enums
  Names03Unit: IKeyValue<String, Boolean>; // "lc name|lc unit" of $03-sourced enums
  I, J, Ci   : Integer;
  Lc, Common : String;
  LcName     : String;  // IdentifierKey(TypeName) of the current def, cached
  AllMapped  : Boolean;
  OwnerName  : String;
begin
  Defs := FScanner.EnumDefs;
  // Map every $03-sourced element name to its owning type (first-wins,
  // stable). Synthesised defs are excluded -- only $03 is authoritative.
  // Also collect the $03-sourced TYPE names so the (c) name-convention
  // drop never removes a synth def that shadows a real $03 enum, and the
  // (name|unit) keys so the (d) same-type duplicate drop is unit-scoped.
  ElemToType  := Collections.NewPlainKeyValue<String, String>;
  Names03     := Collections.NewPlainKeyValue<String, Boolean>;
  Names03Unit := Collections.NewPlainKeyValue<String, Boolean>;
  for I := 0 to Defs.Count - 1 do
    if (not Defs[I].Synthesized) and (Defs[I].Elements <> nil) then
    begin
      LcName := IdentifierKey(Defs[I].TypeName);
      Names03[LcName] := True;
      Names03Unit[LcName + '|' + IdentifierKey(Defs[I].UnitName)] := True;
      for J := 0 to Defs[I].Elements.Count - 1 do
      begin
        Lc := IdentifierKey(Defs[I].Elements[J].Name);
        if not ElemToType.ContainsKey(Lc) then
          ElemToType[Lc] := Defs[I].TypeName;
      end;
    end;
  // Drop a synthesised def whose elements ALL map to one and the same
  // $03 type. Two sub-cases, both redundant against the authoritative
  // $03 def and therefore removed:
  //   * SAME type name  -> a synthesised duplicate of a contiguous enum
  //     that also has a $03 (the $03 is authoritative; keep only it).
  //   * DIFFERENT name  -> a phantom that borrowed that enum's constants
  //     under a non-enum $2A (TPublishableVariantType carrying TTypeKind).
  // Genuine sparse enums survive: their elements appear in NO $03 (the
  // linker emits none for sparse), so they never map to a Common type.
  for I := Defs.Count - 1 downto 0 do
  begin
    if (not Defs[I].Synthesized) or (Defs[I].Elements = nil) or
       (Defs[I].Elements.Count = 0) then Continue;
    // (a) A synthesised def whose name is a real VMT CLASS is a phantom:
    // a class is never an enum. Catches class phantoms that borrowed
    // NON-$03 constants (named consts / sparse-enum elements), which the
    // $03-coverage rule below cannot see (no $03 to map them to) -- e.g.
    // TIdSchedulerOfThreadDefault. skClass only; a record of the name
    // has not been examined as a sign (§6.25). The big non-FClasses
    // phantom residual (P*/I*/ALL_CAPS Windows-struct names) is handled
    // by (c) below via a naming-convention drop.
    Ci := FindClassByName(Defs[I].TypeName);
    if (Ci >= 0) and (FScanner.Classes[Ci].Kind = skClass) then
    begin
      Defs.Delete(I);
      Continue;
    end;
    // (c) §6.25 closure: a synth def whose NAME follows a
    // definitively-non-enum convention (interface/pointer alias, C /
    // Windows struct) is a phantom. These borrowed $25 records under a
    // non-enum $2A; most are NOT in FClasses (so (a) can't see them) and
    // carry non-$03 constants (so (b) can't either). Guards: T<Upper>
    // names are never matched (IsNonEnumTypeName protects them), and a
    // name shadowing a real $03 enum is never dropped.
    LcName := IdentifierKey(Defs[I].TypeName);  // reused by (c) and (d)
    if IsNonEnumTypeName(Defs[I].TypeName) and
       not Names03.ContainsKey(LcName) then
    begin
      Defs.Delete(I);
      Continue;
    end;
    // (d) §6.25 same-type duplicate drop (the TTokenKind-doubling closure).
    // A synthesised def that shares its (TypeName, UnitName) with a
    // $03-sourced def IS that same Delphi type -- a type name is unique
    // within a unit -- so the $03 is its authoritative form and the synth
    // is a redundant or const-polluted view. (b) misses these: element
    // names shared across sibling enums make the first-wins element->type
    // map ambiguous, so a synth whose elements all live in its own $03 can
    // still map some element to a DIFFERENT $03 enum and fail the
    // "all map to one type" test (observed on TFW: TLngTyp 28/28 in-$03 yet
    // not dropped). Unit-scoped, so a genuine cross-unit homonym survives
    // (TFW's TDataType: a synth in VCLTee.TeeSpline keeps its own identity
    // because the same-name $03 lives in bmpfilt, a DIFFERENT unit -- and
    // DebugTarget's EnumAlpha/Beta/Gamma TStatus trio likewise).
    if Names03Unit.ContainsKey(LcName + '|' + IdentifierKey(Defs[I].UnitName)) then
    begin
      Defs.Delete(I);
      Continue;
    end;
    // (b) $03-coverage dedup.
    AllMapped := True;
    Common := '';
    for J := 0 to Defs[I].Elements.Count - 1 do
    begin
      if not ElemToType.TryGetValue(IdentifierKey(Defs[I].Elements[J].Name),
        OwnerName) then
      begin
        AllMapped := False;
        Break;
      end;
      if Common = '' then
        Common := OwnerName
      else if not SameIdentifier(Common, OwnerName) then
      begin
        AllMapped := False;  // elements span multiple $03 enums -- not a clean cover
        Break;
      end;
    end;
    if AllMapped and (Common <> '') then
      Defs.Delete(I);
  end;
end;

/// <summary>
///   Recompute the Size field of every proc as the gap to the
///   next proc by SegmentOffset. Callers may patch each proc's
///   SegmentOffset from a side channel (e.g. the .map file)
///   and then invoke this method to refresh sizes.
/// </summary>
procedure TRsmReader.RecomputeProcSizes;
begin
  FScanner.RecomputeProcSizes;
end;

function TRsmReader.FindProcContaining(ASegmentOffset: NativeUInt): Integer;
var
  I    : Integer;
  Procs: IList<TRsmProc>;
begin
  Procs := FScanner.Procs;
  for I := 0 to Procs.Count - 1 do
    if (Procs[I].SegmentOffset <= ASegmentOffset) and
       (ASegmentOffset < Procs[I].SegmentOffset + Procs[I].Size) then
      Exit(I);
  Result := -1;
end;

function TRsmReader.FindProcByName(const AName: String): Integer;
begin
  // Hot path: case-insensitive direct hit via the name index, which
  // is populated whenever a proc is added. The "@"-prefixed alias
  // is a Delphi linker convention -- some procs are stored as
  // "@MyName" but should be findable by the bare "MyName" too --
  // so the index carries both keys at insert time.
  if FScanner.ProcByName.TryGetValue(IdentifierKey(AName), Result) then
    Exit;
  Result := -1;
end;

/// <summary>
///   Index of the proc named <c>AName</c> whose code starts at
///   <c>ASegmentOffset</c>. One <c>$28</c> name can belong to several
///   routines (overloads, same-named nested routines, same-named
///   routines of other units); FindProcByName returns only the name's
///   index owner, this lookup picks the routine by its start address.
///   -1 when no proc of that name starts there.
/// </summary>
function TRsmReader.FindProcByNameAt(const AName: String;
  ASegmentOffset: NativeUInt): Integer;
begin
  Result := FScanner.FindProcByNameAt(AName, ASegmentOffset);
end;

function TRsmReader.FindClassByName(const AName: String): Integer;
begin
  if FScanner.ClassByName.TryGetValue(IdentifierKey(AName), Result) then
    Exit;
  Result := -1;
end;

/// <summary>
///   The class <paramref name="AName"/> that the unit
///   <paramref name="AUnitName"/> declares, as an index into
///   <c>Classes</c>; -1 when the file lists none. Two units can declare a
///   class of one name, and an instance of a generic class has the unit
///   of the generic class (TRsmClassInfo.UnitName). A record and an
///   interface have no unit and are not found here.
/// </summary>
function TRsmReader.FindClassByName(const AName, AUnitName: String): Integer;
begin
  if not FFirstSameNameClass.TryGetValue(IdentifierKey(AName), Result) then
    Result := FindClassByName(AName);
  while Result >= 0 do
  begin
    if SameIdentifier(FScanner.Classes[Result].UnitName, AUnitName) then Exit;
    if Result < Length(FNextSameNameClass) then
      Result := FNextSameNameClass[Result]
    else
      Result := -1;
  end;
end;

/// <summary>
///   Returns the type index of the unit-level variable <c>AName</c> (the
///   raw bytes of its varint), or 0 when the name is not known. The
///   locals of routines are entered under their names as well (see
///   TRsmScanner.HandleLocalRecord). The index is local to the unit of
///   the variable; <c>ResolveGlobalTypeIndex</c> says what it means there.
/// </summary>
function TRsmReader.FindGlobalTypeIdx(const AName: String): UInt32;
begin
  if not FScanner.GlobalByName.TryGetValue(IdentifierKey(AName), Result) then
    Result := 0;
end;

/// <summary>
///   Returns True with the static address the $27 / $20 record of the
///   unit-level variable carries as its location. Platform semantics:
///   on Win32 this is the absolute VA (image base $00400000 already
///   included); on Win64 this is the RVA relative to image base
///   $140000000. Caller knows the platform via the loaded EXE and
///   applies the offset accordingly. Returns False when the variable is
///   not known or its record has no address (a variable the linker
///   removed).
/// </summary>
function TRsmReader.TryGetGlobalVa(const AName: String;
  out AVa: UInt32): Boolean;
begin
  Result := FScanner.GlobalVa.TryGetValue(IdentifierKey(AName), AVa);
end;

/// <summary>
///   Resolves an RSM 2-byte type id (as encoded in $66 $00 $00
///   payload on a local / global record, or in a $2A registry
///   entry) directly to the Classes index of the matching
///   struct. Returns -1 when the id is unknown.
/// </summary>
function TRsmReader.FindClassIdxByRsmTypeId(ARsmId: UInt32): Integer;
begin
  if not FRsmTypeIdToClassIdx.TryGetValue(ARsmId, Result) then
    Result := -1;
end;

/// <summary>
///   Resolves a type name (case-insensitive) to the 2-byte
///   primary type id captured from its <c>$2A</c> registry entry.
///   Returns 0 when the name isn't registered. The id is the raw one of
///   the whole file, not a type index of a unit.
/// </summary>
function TRsmReader.FindTypeIdByName(const AName: String): UInt32;
begin
  if not FTypeIdByName.TryGetValue(IdentifierKey(AName), Result) then
    Result := 0;
end;

/// <summary>
///   Returns the indices of every <c>skRecord</c> entry in
///   <c>Classes</c> that has a member named
///   <paramref name="AFieldName"/> (case-insensitive). Used by
///   the dotted-walk in <c>TDebugger.EvaluateVariable</c> as a
///   reliable fallback when a global's encoded type id does
///   not match the registry's id for the same type.
/// </summary>
function TRsmReader.FindRecordsByMemberName(const AFieldName: String): TArray<Integer>;
var
  Hits    : IList<Integer>;
  I, M    : Integer;
  Info    : TRsmClassInfo;
  FClasses: IList<TRsmClassInfo>;
begin
  // Linear over FClasses (~few thousand entries on TFW-class
  // binaries) but only ever called from the dotted-walk's
  // fallback path, so the cost is bounded by user actions.
  Hits := Collections.NewPlainList<Integer>;
  FClasses := FScanner.Classes;
  for I := 0 to FClasses.Count - 1 do
  begin
    Info := FClasses[I];
    if Info.Kind <> skRecord then Continue;
    for M := 0 to Info.Members.Count - 1 do
      if SameIdentifier(Info.Members[M].Name, AFieldName) then
      begin
        Hits.Add(I);
        Break;
      end;
  end;
  Result := Hits.AsArray;
end;

function TRsmReader.FindRecordBySizeAndMemberName(ARecordSize: UInt32;
  const AFieldName: String): Integer;
// §6.36 nested-record bridge, for a record-typed member of another
// record whose type leads to no listed struct (Member.TypeIdx = 0; a
// member whose type is a listed record has that record as TypeIdx and
// needs none of this). Two structural signals recover it: (1) the
// member's Size -- the size of its type -- is the nested record's byte
// size, and (2) the next dotted segment names a field of that nested
// record.
// Among skRecords whose summed layout extent == ARecordSize AND which
// declare AFieldName, return the index iff exactly one qualifies --
// the unique-match guard from the §6.18 / §6.19 pointer-to-record
// fallbacks, so a size+name collision declines rather than mis-navigates.
var
  FClasses          : IList<TRsmClassInfo>;
  I, M              : Integer;
  Info              : TRsmClassInfo;
  Total, Ext        : UInt32;
  HasField          : Boolean;
  FoundIdx, MatchCnt: Integer;
begin
  Result := -1;
  if (ARecordSize = 0) or (AFieldName = '') then Exit;
  FClasses := FScanner.Classes;
  FoundIdx := -1;
  MatchCnt := 0;
  for I := 0 to FClasses.Count - 1 do
  begin
    Info := FClasses[I];
    if Info.Kind <> skRecord then Continue;
    Total    := 0;
    HasField := False;
    for M := 0 to Info.Members.Count - 1 do
    begin
      Ext := Info.Members[M].Offset + Info.Members[M].Size;
      if Ext > Total then Total := Ext;
      if SameIdentifier(Info.Members[M].Name, AFieldName) then HasField := True;
    end;
    // ARecordSize is the size of the member's type, which can exceed the
    // extent of the nested record's fields (Total) by the padding at the
    // end of that record, up to 7 bytes; a caller that knows only the
    // slot of the member in its parent adds the padding in front of the
    // next field to that. Accept Total <= ARecordSize when the slack is
    // pure alignment padding (< 8, the largest standard Delphi record
    // alignment); the member-name match + the MatchCnt = 1 unique-match
    // guard still protect against a wrong-record pick.
    if HasField and (Total <= ARecordSize) and (ARecordSize - Total < 8) then
    begin
      if MatchCnt = 0 then FoundIdx := I;
      Inc(MatchCnt);
    end;
  end;
  if MatchCnt = 1 then Result := FoundIdx;
end;

/// <summary>
///   Resolves the record type behind a global variable by combining
///   two structural signals -- neither of which depends on the
///   global's encoded 2-byte type id (which is unreliable on
///   real-world binaries):
///   <list type="number">
///     <item>Name hint: a record literally named <c>T</c> +
///       <paramref name="AGlobalName"/> that carries
///       <paramref name="AFieldName"/> wins outright.</item>
///     <item>Proximity: among all records carrying
///       <paramref name="AFieldName"/>, the one whose definition
///       in the RSM byte stream lies closest to the global's $20
///       record wins.</item>
///   </list>
///   Returns -1 when no record carrying the field exists, or
///   when the global has not been seen by the reader.
/// </summary>
function TRsmReader.FindBestRecordForGlobalAndField(
  const AGlobalName, AFieldName: String): Integer;
var
  GlobalOff   : NativeInt;
  HintIdx     : Integer;
  BestIdx     : Integer;
  BestDist    : NativeInt;
  I, M        : Integer;
  Info        : TRsmClassInfo;
  HasField    : Boolean;
  Dist        : NativeInt;
  HintHasField: Boolean;
  FClasses    : IList<TRsmClassInfo>;
begin
  Result := -1;
  FClasses := FScanner.Classes;

  // Name hint: a record literally named "T<global>" is a strong
  // Delphi-convention signal that the global's type IS that record.
  // Verify the candidate carries AFieldName before accepting --
  // otherwise the convention misleads us into a wrong record.
  HintIdx := FindClassByName('T' + AGlobalName);
  if (HintIdx >= 0) and (FClasses[HintIdx].Kind = skRecord) then
  begin
    HintHasField := False;
    Info := FClasses[HintIdx];
    for M := 0 to Info.Members.Count - 1 do
      if SameIdentifier(Info.Members[M].Name, AFieldName) then
      begin
        HintHasField := True;
        Break;
      end;
    if HintHasField then
    begin
      Result := HintIdx;
      Exit;
    end;
  end;

  // Proximity: among all records carrying AFieldName, the one whose
  // file-offset definition lies closest to the global's $20 record
  // wins. Records and the globals that hold them are emitted in the
  // same per-unit section of the RSM byte stream, so the closest
  // record-with-this-field IS the global's record type.
  if not FScanner.GlobalFileOffset.TryGetValue(IdentifierKey(AGlobalName), GlobalOff) then
    Exit;

  BestIdx  := -1;
  BestDist := High(NativeInt);
  for I := 0 to FClasses.Count - 1 do
  begin
    Info := FClasses[I];
    if Info.Kind <> skRecord then Continue;
    if Info.TypeIdx = 0 then Continue;
    HasField := False;
    for M := 0 to Info.Members.Count - 1 do
      if SameIdentifier(Info.Members[M].Name, AFieldName) then
      begin
        HasField := True;
        Break;
      end;
    if not HasField then Continue;
    Dist := NativeInt(Info.TypeIdx) - GlobalOff;
    if Dist < 0 then Dist := -Dist;
    if Dist < BestDist then
    begin
      BestDist := Dist;
      BestIdx  := I;
    end;
  end;
  Result := BestIdx;
end;

function TRsmReader.FindStructByTypeIdx(ATypeIdx: UInt32): Integer;
var
  I       : Integer;
  FClasses: IList<TRsmClassInfo>;
begin
  FClasses := FScanner.Classes;
  for I := 0 to FClasses.Count - 1 do
    if FClasses[I].TypeIdx = ATypeIdx then
      Exit(I);
  Result := -1;
end;

function TRsmReader.IsRecordTypeIdx(ATypeIdx: UInt32): Boolean;
var
  Idx: Integer;
begin
  Idx := FindStructByTypeIdx(ATypeIdx);
  Result := (Idx >= 0) and (FScanner.Classes[Idx].Kind = skRecord);
end;

/// <summary>
///   The field <paramref name="AFieldName"/> of the first struct named
///   <paramref name="AClassName"/>, own or inherited.
/// </summary>
function TRsmReader.FindClassMember(const AClassName, AFieldName: String;
  out AMember: TRsmClassMember): Boolean;
begin
  Result := FindClassMember(FindClassByName(AClassName), AFieldName, AMember);
end;

/// <summary>
///   Looks up a field by name in the struct <paramref name="AClassIdx"/>
///   and then in its ancestors (ParentOf), so callers resolve an inherited
///   field the same way as an own one: of a class, and of an old-style
///   object, which is listed as a record. The offset of an inherited field
///   holds for the descendant as well. The parents come from the
///   definitions and end at a struct without one; the depth cap is a guard
///   against a chain that does not.
/// </summary>
function TRsmReader.FindClassMember(AClassIdx: Integer; const AFieldName: String;
  out AMember: TRsmClassMember): Boolean;
const
  MaxChainDepth = 64;
var
  ClsIdx, I, Steps: Integer;
  Info            : TRsmClassInfo;
  FClasses        : IList<TRsmClassInfo>;
begin
  Result := False;
  AMember := Default(TRsmClassMember);
  FClasses := FScanner.Classes;
  ClsIdx := AClassIdx;
  Steps := 0;
  while (ClsIdx >= 0) and (Steps < MaxChainDepth) do
  begin
    Info := FClasses[ClsIdx];
    for I := 0 to Info.Members.Count - 1 do
      if SameIdentifier(Info.Members[I].Name, AFieldName) then
      begin
        AMember := Info.Members[I];
        Exit(True);
      end;
    ClsIdx := ParentOf(ClsIdx);
    Inc(Steps);
  end;
end;

function TRsmReader.FindClassProperty(const AClassName, APropertyName: String;
  out AProperty: TRsmClassProperty): Boolean;
var
  OwnerClass: String;
begin
  Result := FindClassProperty(AClassName, APropertyName, AProperty, OwnerClass);
end;

function TRsmReader.FindClassProperty(const AClassName, APropertyName: String;
  out AProperty: TRsmClassProperty; out AOwnerClass: String): Boolean;
begin
  Result := FindClassProperty(FindClassByName(AClassName), APropertyName, AProperty, AOwnerClass);
end;

function TRsmReader.FindClassProperty(AClassIdx: Integer; const APropertyName: String;
  out AProperty: TRsmClassProperty; out AOwnerClass: String): Boolean;
var
  OwnerIdx: Integer;
begin
  AOwnerClass := '';
  Result := FindClassProperty(AClassIdx, APropertyName, AProperty, OwnerIdx);
  if Result then
    AOwnerClass := FScanner.Classes[OwnerIdx].Name;
end;

/// <summary>
///   The property <paramref name="APropertyName"/> of the struct
///   <paramref name="AClassIdx"/> or of the nearest of its ancestors that
///   declares one of that name (ParentOf). <paramref name="AOwnerIdx"/>
///   is the struct that declares it.
/// </summary>
function TRsmReader.FindClassProperty(AClassIdx: Integer; const APropertyName: String;
  out AProperty: TRsmClassProperty; out AOwnerIdx: Integer): Boolean;
const
  MaxChainDepth = 64;
var
  ClsIdx: Integer;
  Steps : Integer;
begin
  Result := False;
  AProperty := Default(TRsmClassProperty);
  AOwnerIdx := -1;
  ClsIdx := AClassIdx;
  Steps := 0;
  while (ClsIdx >= 0) and (Steps < MaxChainDepth) do
  begin
    if FindOwnProperty(ClsIdx, APropertyName, AProperty) then
    begin
      AOwnerIdx := ClsIdx;
      Exit(True);
    end;
    ClsIdx := ParentOf(ClsIdx);
    Inc(Steps);
  end;
end;

/// <summary>
///   The property <paramref name="APropertyName"/> that the struct
///   <paramref name="AClassIdx"/> declares itself; the properties of its
///   ancestors do not count.
/// </summary>
function TRsmReader.FindOwnProperty(AClassIdx: Integer; const APropertyName: String;
  out AProperty: TRsmClassProperty): Boolean;
var
  List: IList<TRsmClassProperty>;
begin
  Result := False;
  AProperty := Default(TRsmClassProperty);
  if (AClassIdx < 0) or (AClassIdx >= FScanner.Classes.Count) then Exit;
  List := FScanner.Classes[AClassIdx].Properties;
  if List = nil then Exit;
  for var I: Integer := 0 to List.Count - 1 do
    if SameIdentifier(List[I].Name, APropertyName) then
    begin
      AProperty := List[I];
      Exit(True);
    end;
end;

/// <summary>
///   The value of a property as a member: what reads a field of an object
///   can read it, and what types a field types it. The member has the
///   name of the property and its declared type -- the type index with
///   its unit, and the struct of a class or record type as the field
///   linker gives it to a field (FieldRecordType). For a property
///   that reads a field, <c>Offset</c> is where the value stands; for
///   every other it is 0 and says nothing.
/// </summary>
function TRsmReader.PropertyAsMember(const AProperty: TRsmClassProperty): TRsmClassMember;
var
  DefTag       : Byte;
  PointerTarget: Integer;
  StructIdx    : Integer;
  TypeName     : String;
begin
  Result := Default(TRsmClassMember);
  Result.Name := AProperty.Name;
  if AProperty.Read = prField then
    Result.Offset := AProperty.FieldOffset;
  Result.UnitTypeIdx := AProperty.UnitTypeIdx;
  Result.SourceFileIdx := AProperty.SourceFileIdx;
  if (AProperty.UnitTypeIdx = 0) or
     not FieldRecordType(AProperty.SourceFileIdx, AProperty.UnitTypeIdx, StructIdx, TypeName, DefTag,
       PointerTarget) then Exit;
  if StructIdx >= 0 then
    Result.TypeIdx := FScanner.Classes[StructIdx].TypeIdx;
end;

/// <summary>
///   The range of <c>Procs</c> the routines of the unit
///   <paramref name="ASourceFileIdx"/> stand in: its first and its last
///   one. A routine of another unit can stand between them, so the unit
///   of each is still to be asked. An empty range
///   (<paramref name="ALast"/> below <paramref name="AFirst"/>) for a
///   unit without a routine. The ranges of all units are taken in one
///   pass over the routines at the first question.
/// </summary>
procedure TRsmReader.ProcRangeOfUnit(ASourceFileIdx: Integer; out AFirst, ALast: Integer);
var
  Procs: IList<TRsmProc>;
  Src  : Integer;
begin
  if Length(FProcFirstOfUnit) <> FScanner.SourceFiles.Count then
  begin
    SetLength(FProcFirstOfUnit, FScanner.SourceFiles.Count);
    SetLength(FProcLastOfUnit, FScanner.SourceFiles.Count);
    for var U: Integer := 0 to High(FProcFirstOfUnit) do
    begin
      FProcFirstOfUnit[U] := -1;
      FProcLastOfUnit[U] := -2;
    end;
    Procs := FScanner.Procs;
    for var I: Integer := 0 to Procs.Count - 1 do
    begin
      Src := Procs[I].SourceFileIdx;
      if (Src < 0) or (Src > High(FProcFirstOfUnit)) then Continue;
      if FProcFirstOfUnit[Src] < 0 then
        FProcFirstOfUnit[Src] := I;
      FProcLastOfUnit[Src] := I;
    end;
  end;
  AFirst := -1;
  ALast := -2;
  if (ASourceFileIdx < 0) or (ASourceFileIdx > High(FProcFirstOfUnit)) then Exit;
  AFirst := FProcFirstOfUnit[ASourceFileIdx];
  ALast := FProcLastOfUnit[ASourceFileIdx];
end;

/// <summary>
///   The routine of the method <paramref name="AMethodName"/> of the type
///   <paramref name="AClassName"/> that the unit
///   <paramref name="AUnitName"/> declares, as an index into
///   <c>Procs</c>; -1 when the file has none. A routine is named
///   <c>&lt;Type&gt;.&lt;Method&gt;</c>, and two units can each declare a
///   type of one name: the routine must stand in the named unit. The
///   method of an instance of a generic type stands in the unit that
///   uses the instance and has the unit of the generic type in front of
///   its name (<c>{Unit}Type&lt;Arguments&gt;.Method</c>). Without a unit
///   name the first routine of the name is taken.
/// </summary>
function TRsmReader.FindMethodProc(const AClassName, AUnitName, AMethodName: String): Integer;
var
  First : Integer;
  Last  : Integer;
  Name  : String;
  Procs : IList<TRsmProc>;
  SrcIdx: Integer;
begin
  Name := AClassName + '.' + AMethodName;
  Result := FindProcByName(Name);
  if AUnitName = '' then Exit;
  Procs := FScanner.Procs;
  SrcIdx := FScanner.FindSourceFileByUnitName(AUnitName);
  if (Result >= 0) and (Procs[Result].SourceFileIdx = SrcIdx) then Exit;
  if (Result >= 0) and (SrcIdx >= 0) then
  begin
    // Only the routines of the unit are looked through: a program has
    // hundreds of thousands, and the method of an instance of a generic
    // type, found above under its name in another unit, gets here.
    ProcRangeOfUnit(SrcIdx, First, Last);
    for var I: Integer := First to Last do
      if (Procs[I].SourceFileIdx = SrcIdx) and SameIdentifier(Procs[I].Name, Name) then
        Exit(I);
  end;
  Result := FindProcByName('{' + AUnitName + '}' + Name);
end;

function TRsmReader.FindStructMemberByTypeIdx(ATypeIdx: UInt32;
  const AFieldName: String; out AMember: TRsmClassMember): Boolean;
var
  Idx, I  : Integer;
  Info    : TRsmClassInfo;
  FClasses: IList<TRsmClassInfo>;
begin
  Result := False;
  AMember := Default(TRsmClassMember);
  Idx := FindStructByTypeIdx(ATypeIdx);
  if Idx < 0 then
    Exit;
  FClasses := FScanner.Classes;
  Info := FClasses[Idx];
  for I := 0 to Info.Members.Count - 1 do
    if SameIdentifier(Info.Members[I].Name, AFieldName) then
    begin
      AMember := Info.Members[I];
      Exit(True);
    end;
end;

end.
