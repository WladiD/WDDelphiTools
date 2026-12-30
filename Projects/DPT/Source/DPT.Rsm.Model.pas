// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.Model;

// Data types and tag constants for the RSM (CSH7) reader. Kept
// dependency-light on purpose: no mORMot, no Windows, no I/O -- just
// the records, enums and tag byte values shared across the
// DPT.Rsm.Scanner and DPT.Rsm.Reader units (and across their test
// fixtures). Splitting the model out keeps the heavier reader/scanner
// units focused on logic.

interface

uses

  mormot.core.collections;

type

  /// <summary>
  ///   How a local/parameter is reached from the executing thread:
  ///   either as a BP-relative stack slot (lkBpRel) where the address
  ///   is FramePtr + BpOffset, or as a register parameter (lkRegister)
  ///   where the value lives in a CPU register at the time of the
  ///   call. Register parameters appear for the first few arguments of
  ///   a Delphi proc under the default "register" / Win64 ABI -- they
  ///   are NOT spilled to stack slots, so callers must read them out of
  ///   the thread's register file instead of from FramePtr + offset.
  ///
  ///   <c>lkRegisterResident</c> (§6.35) is a non-parameter LOCAL that the
  ///   optimiser kept wholly in a CPU register with no stack home at all.
  ///   It is emitted with the <c>$16 00 00 &lt;type&gt; &lt;2*regindex&gt;</c>
  ///   LOCAL form (vs the stack form's <c>$66 00 00 &lt;type&gt;
  ///   &lt;2*offset&gt;</c>); the register is carried in <c>CpuRegIndex</c>
  ///   (not <c>RegParamIdx</c>, whose index space is the param-only
  ///   EAX/EDX/ECX order).
  ///
  ///   <c>lkStackParam</c> is a parameter the CALLER put on the stack (the
  ///   fourth scalar onwards on Win32, the fifth onwards on Win64, and on
  ///   Win32 everything that never travels in a register, such as a
  ///   Double). <c>BpOffset</c> is positive and counts from the slot the
  ///   caller's frame pointer is saved in -- the address EBP holds in a
  ///   Win32 routine with a stack frame, 4 bytes below the stack pointer at
  ///   entry in one without, and the <c>push rbp</c> slot on Win64. That is
  ///   not always the anchor of the routine's own locals (lkBpRel), which
  ///   is why the kind is kept apart (DPT.Rsm.Format.md §4.3).
  ///
  ///   <c>lkNoLocation</c> is a local whose record declares no storage
  ///   (neither <c>TRsmLocalForm.IN_REGISTER</c> nor
  ///   <c>TRsmLocalForm.IN_MEMORY</c>): the variables of a routine written
  ///   in assembler, a result or temporary the compiler never materialised.
  ///   There is nothing to read; <c>BpOffset</c> is 0.
  /// </summary>
  TRsmLocalKind = (lkBpRel, lkRegister, lkRegisterResident, lkStackParam, lkNoLocation);

  /// <summary>
  ///   Bits of the form field of a parameter / local sub-record
  ///   (<c>TRsmLocal.Form</c>, DPT.Rsm.Format.md §4.2 "Sub-record
  ///   grammar"). The field is a prefix varint; the bits are given here as
  ///   they stand in a one-byte field (<c>$66</c> = IN_MEMORY + $40 +
  ///   ASSIGNABLE + $02), so a two-byte field continues at <c>$100</c>.
  ///   Bits <c>$02</c> and <c>$40</c> are not decoded (§6.60).
  /// </summary>
  TRsmLocalForm = record
  const
    /// Clear for a <c>const</c> parameter and a typed constant.
    ASSIGNABLE  = $004;
    /// The location is a register number.
    IN_REGISTER = $010;
    /// The location is a frame offset or, for a unit-level variable, a
    /// static address.
    IN_MEMORY   = $020;
    /// A 4-byte link token stands in front of the type index: the token
    /// of the variable's <c>$67</c> import entry in the units that use it.
    HAS_LINK_TOKEN = $080;
    /// An <c>out</c> parameter.
    OUT_PARAM   = $100;
  end;

  /// <summary>
  ///   A single local variable extracted from an RSM symbol stream:
  ///   its source name, its signed offset relative to the procedure's
  ///   base pointer (EBP/RBP), and the RSM type-id of its declared
  ///   type.
  /// </summary>
  TRsmLocal = record
    Name    : String;
    BpOffset: Int32;
    TypeIdx : UInt32;
    Kind    : TRsmLocalKind;
    /// <summary>
    ///   Zero-based index of the parameter within the calling-
    ///   convention's register order: 0 = 1st reg param, 1 = 2nd, etc.
    ///   Only meaningful when Kind = lkRegister. The concrete register
    ///   is platform-specific (x86 Delphi default: EAX, EDX, ECX;
    ///   Win64 ABI: RCX, RDX, R8, R9), so the higher layer resolves
    ///   index -> register name when reading the value.
    /// </summary>
    RegParamIdx: Byte;
    /// <summary>
    ///   §6.35: which CPU register holds the value when
    ///   <c>Kind = lkRegisterResident</c>. Zero-based index into the
    ///   allocatable x86 GP set <c>[EAX, ECX, EDX, EBX, ESI, EDI]</c>
    ///   (so 3 = EBX, 4 = ESI, 5 = EDI), decoded as the `$16` form's
    ///   byte+4 div 2.
    ///   For <c>Kind = lkRegister</c> it is the register the parameter's
    ///   record itself declares (register form <c>$16</c> / <c>$12</c>, the
    ///   same numbering), or <c>$FF</c> when the record declares a memory
    ///   location or none. The debugger reads a parameter from the
    ///   register its record declares; the position (<c>RegParamIdx</c>)
    ///   is for a record that declares none. Meaningless for the other
    ///   kinds.
    /// </summary>
    CpuRegIndex: Byte;
    /// <summary>
    ///   The form field of the sub-record, see <c>TRsmLocalForm</c>.
    /// </summary>
    Form: Word;
    /// <summary>
    ///   The record is marked as belonging to a block of the routine
    ///   (<c>n = 1</c> in the sub-record grammar): an inline variable, or a
    ///   temporary of the compiler. Several blocks can each declare an
    ///   inline variable of one name, so a routine can have more than one
    ///   such local of a name; the record does not say which part of the
    ///   routine's code is the block.
    /// </summary>
    BlockScoped: Boolean;
    /// <summary>
    ///   The caller passes a reference: the register or the slot of the
    ///   parameter holds the address of the value, not the value. The
    ///   record has the tag <c>$22</c> -- a <c>var</c> or <c>out</c>
    ///   parameter, one without a type, a <c>const [Ref]</c> one, an open
    ///   array, and the <c>Self</c> of a method of a record -- or the tag
    ///   <c>$23</c>: the hidden parameter a function returns its
    ///   <c>Result</c> through. A value or <c>const</c> parameter that the
    ///   calling convention passes by reference has the tag <c>$21</c> and
    ///   is not marked.
    /// </summary>
    ByReference: Boolean;
    /// <summary>
    ///   File offset of the sub-record's tag byte (<c>$20</c> ..
    ///   <c>$22</c>) in the RSM symbol stream, so a reader of the model can
    ///   go back to the bytes the entry was decoded from.
    /// </summary>
    StreamOffset: NativeUInt;
  end;

  /// <summary>
  ///   The calling convention of a routine, as the definition record of
  ///   the routine names it behind the owner class: a byte <c>$81</c> ..
  ///   <c>$84</c> whose low part is the ordinal value here, and none for
  ///   the register convention (DPT.Rsm.Format.md §4.1 "Code size and
  ///   tail").
  /// </summary>
  TRsmCallingConvention = (ccRegister, ccCdecl, ccPascal, ccStdCall, ccSafeCall);

  /// <summary>
  ///   Bits of the attributes of a routine (<c>TRsmProc.Attributes</c>),
  ///   as far as they are read (DPT.Rsm.Format.md §4.1 "Code size and
  ///   tail").
  /// </summary>
  TRsmProcAttribute = record
  public const
    /// The method is declared <c>abstract</c>: it has no body, its code
    /// is a jump to the routine that reports the call, and its
    /// parameter records are those of the declaration.
    ABSTRACT = $20;
  end;

  /// <summary>
  ///   A procedure scope extracted from an RSM symbol stream, with
  ///   all of its locals attached. <c>SegmentOffset</c> is the RVA
  ///   of the procedure's first instruction within the executable's
  ///   code segment, in the same convention as the TD32 reader uses.
  /// </summary>
  TRsmProc = record
    Name         : String;
    SegmentOffset: NativeUInt;
    Size         : NativeUInt;
    Locals       : IList<TRsmLocal>;
    /// File offset of this proc's <c>$28</c> tag byte in the RSM
    /// symbol stream. Used to bind the proc to its declaring source
    /// file by nearest-preceding-<c>$70</c> proximity — see
    /// <c>TRsmReader.DeclaringUnitOfProc</c> and §4.18.
    StreamOffset : NativeUInt;
    /// Foreign key into <c>TRsmScanner.SourceFiles</c> naming the
    /// source file (and therefore the declaring unit) this proc was
    /// compiled from, stamped from the live <c>$70</c> source-file
    /// introducer cursor at scan time. <c>-1</c> for procs that
    /// precede the first <c>$70</c> introducer — in practice the
    /// linker-synthesised import thunks (<c>MoveFile</c>,
    /// <c>CloseHandle</c>, …), which genuinely have no Delphi
    /// declaring unit in the <c>.rsm</c>. See §4.18.
    SourceFileIdx: Integer;
    /// True while the entry is known only from address-less
    /// <c>$28</c> reference records (the <c>$80</c> / <c>$00</c>
    /// payload forms: an external or cross-unit reference that carries
    /// the callee's parameter records but no code address). The
    /// routine's definition record, when the stream has one, promotes
    /// the entry: it sets the address, replaces the reference's
    /// parameter list with its own and clears this flag. See §4.1
    /// "Duplicate-name handling".
    ReferenceOnly: Boolean;
    /// The calling convention the definition record names. An entry
    /// known from reference records only, and a routine whose record
    /// has another signature block than that of a routine compiled
    /// from Pascal source, is left at <c>ccRegister</c>.
    CallingConvention: TRsmCallingConvention;
    /// The type index of the result as the signature block of the
    /// definition record has it -- the raw bytes of its varint, like
    /// <c>TRsmLocal.TypeIdx</c>, to be resolved in the type list of the
    /// unit (<c>SourceFileIdx</c>). A procedure has the index of a type
    /// without a value there. 0 where no block was read.
    ResultTypeIdx: UInt32;
    /// The attributes of the routine as the signature block has them
    /// (TRsmProcAttribute). 0 where no block was read.
    Attributes: UInt32;
  end;

  /// <summary>
  ///   A field of a Delphi class, record or old-style object, as the
  ///   definition of the type declares it (DPT.Rsm.Format.md, type
  ///   definitions of a unit, "Members"): the field's name, its byte
  ///   offset within the parent instance, and its type.
  ///   For class fields the offset is relative to the instance pointer
  ///   (so the first field sits at offset SizeOf(Pointer), past the
  ///   VMT slot); for record fields the offset is relative to the
  ///   start of the record.
  /// </summary>
  TRsmClassMember = record
    Name   : String;
    Offset : UInt32;
    /// <c>TRsmClassInfo.TypeIdx</c> of the class or record the field's
    /// type is; 0 for every other type and for a type whose struct is
    /// not listed.
    TypeIdx: UInt32;
    /// Byte width of the field: the size of its type, as the head of
    /// the type's definition gives it. 0 for a type whose definition was
    /// not found and for a type of no size (an empty record). Used by
    /// <c>EvaluateVariable</c> to clamp the read at a sub-DWORD field
    /// (e.g. Word at offset 20 in TMdt, where the user asks for type
    /// "int" -- without the clamp, the read pulls 4 bytes and visibly
    /// concatenates the next field's bytes into the result).
    /// <para>The fields of a struct that has no type definition of its
    /// own in reach -- the second record of one name -- are still the
    /// ones the struct discovery listed, and their size is still the
    /// gap to the next field's offset.</para>
    Size   : UInt32;
    /// Primitive type id of a value that is no field of a type
    /// definition: the debugger gives it to the member it makes up for
    /// a published property resolved through the run-time type
    /// information, keyed like its fixed table of built-in types. The
    /// reader leaves it 0: the type of a field is <c>UnitTypeIdx</c>.
    PrimitiveTypeId: UInt16;
    /// File-offset-based <c>TypeIdx</c> of the record this field's
    /// declared type POINTS AT, for pointer-to-record fields like
    /// <c>FRecPtr: PMixedRec</c> or <c>FAd: PAd</c>. Zero for every
    /// other shape (class-typed, inline-record-typed, primitive-typed).
    /// It comes from the definition of the pointer type, which names
    /// the type it points to (<c>TRsmReader.PointerTargetOfTypeDef</c>).
    /// When the inter-segment context-priming of
    /// <c>DPT.Debugger.EvaluateVariable</c> sees this field is non-zero,
    /// it performs the pointer dereference and routes the next segment
    /// through the record-hop branch directly.
    PointerTargetTypeIdx: UInt32;
    /// The type index of the field, as the raw little-endian bytes of
    /// its varint (the convention of <c>TRsmLocal.TypeIdx</c>). It counts
    /// through the types of the unit whose definition declares the
    /// field, <c>SourceFileIdx</c>; resolve it with
    /// <c>TRsmReader.ResolveUnitTypeIndex</c> or follow it to the
    /// definition with <c>TRsmReader.TryGetTypeDef</c>. 0 for a field
    /// that no type definition lists -- then <c>SourceFileIdx</c> means
    /// nothing.
    UnitTypeIdx  : UInt32;
    /// Index into <c>TRsmScanner.SourceFiles</c> of the unit whose
    /// definition declares the field. Only valid with
    /// <c>UnitTypeIdx &lt;&gt; 0</c>.
    SourceFileIdx: Integer;
  end;

  /// <summary>
  ///   What a property reads: nothing (it has no read part), a field, a
  ///   method that is called directly, a method that is called through
  ///   the virtual method table, a class variable. <c>prUnresolved</c>:
  ///   the declaration its record names was not found.
  /// </summary>
  TRsmPropertyRead = (prNone, prField, prStaticMethod, prVirtualMethod, prClassVar, prUnresolved);

  /// <summary>
  ///   A property of a class, a record or an old-style object, as the
  ///   definition of the type declares it (DPT.Rsm.Format.md, type
  ///   definitions of a unit, "Members": the member with the tag
  ///   <c>$31</c>). Private and protected properties are listed like
  ///   public and published ones, with or without runtime type
  ///   information. A property declared again without a type
  ///   (<c>property Name;</c>) is not listed; the ancestor has it.
  /// </summary>
  TRsmClassProperty = record
    Name           : String;
    /// What the property reads; the fields below say which one.
    Read           : TRsmPropertyRead;
    /// <c>prField</c>: the offset of the value in the object or record.
    /// It is the offset of the field itself, of a field inside a record
    /// field (<c>read FPoint.Y</c>), of an element of an array field
    /// (<c>read FItems[2]</c>) or of the field of an ancestor.
    FieldOffset    : UInt32;
    /// <c>prField</c>: the name of the field when the type that declares
    /// the property declares the field too. Empty for a field of an
    /// ancestor and for a value inside a field.
    UnderlyingField: String;
    /// <c>prStaticMethod</c>, <c>prVirtualMethod</c>: the name of the
    /// method, the type that declares it -- the type of the property or
    /// an ancestor -- and the unit of that type. The class is empty when
    /// that type is no listed struct. A virtual method an ancestor of
    /// another unit declares is named after the nearest ancestor that
    /// declares or overrides it; all three are empty when none was found,
    /// the slot is known all the same.
    GetterName     : String;
    GetterClass    : String;
    GetterUnit     : String;
    /// <c>prVirtualMethod</c>: the slot of the method in the virtual
    /// method table, counted from the first slot a class can add; the
    /// code address stands at slot times pointer size from the start of
    /// the table of the object's class. A virtual method of TObject
    /// stands before that start and has a negative slot (ToString: -9 on
    /// Win32). Without meaning for the other kinds.
    GetterSlot     : Integer;
    /// The type of the property: a type index in the numbering of the
    /// unit <c>SourceFileIdx</c> (an index into the source files), kept
    /// like <c>TRsmClassMember.UnitTypeIdx</c>. An array property has the
    /// type of its elements there.
    UnitTypeIdx    : UInt32;
    SourceFileIdx  : Integer;
    /// The property passes <c>Index</c> to its accessors
    /// (<c>index 1 read GetItem</c>).
    HasIndex       : Boolean;
    Index          : Integer;
    /// The property has parameters (<c>property Items[I: Integer]</c>).
    IsArray        : Boolean;
    /// The default property of the type (<c>default;</c> behind an array
    /// property): <c>Obj[I]</c> reads it.
    IsDefault      : Boolean;
    /// A class property: it reads a class variable or a class method.
    IsClassProperty: Boolean;
  end;

  /// <summary>
  ///   Whether a structured type from the RSM type stream is a Delphi
  ///   class (with a VMT pointer at instance offset 0), a Delphi
  ///   record (no VMT, fields start at offset 0), or an interface
  ///   (a reference to an IMT, not a VMT). Decides whether navigation
  ///   through this type dereferences the holding slot (class) or
  ///   treats it as inline data (record).
  ///
  ///   <c>skInterface</c> entries are synthesized from the $2A type
  ///   registry by name convention (<c>I&lt;Upper&gt;</c>) -- interfaces
  ///   carry no VMT class-trailer and no $0E record sentinel, so the
  ///   struct discoverer never finds them; the registry is the only
  ///   place their name + 2-byte id appear together. They carry an
  ///   (empty, non-nil) Members list and zero parent id, so every
  ///   <c>Kind = skClass</c> / <c>Kind = skRecord</c> consumer branch
  ///   safely skips them (an interface is neither a class instance to
  ///   format as 'object' nor a record to record-hop into). New
  ///   ordinal MUST stay trailing (skClass=0 / skRecord=1 are relied
  ///   on by existing comparisons).
  /// </summary>
  TRsmStructKind = (skClass, skRecord, skInterface);

  /// <summary>
  ///   A class or record declared in the debugged binary, parsed from
  ///   the RSM type stream: its short name, its RSM type-id (used by
  ///   record-typed field navigation, where the holding field's static
  ///   TypeIdx is the only key to identify the inline record's layout),
  ///   the kind, and the ordered list of its member fields.
  /// </summary>
  TRsmClassInfo = record
    Name      : String;
    TypeIdx   : UInt32;
    Kind      : TRsmStructKind;
    Members   : IList<TRsmClassMember>;
    /// <summary>
    ///   The properties this class or record declares itself, from its
    ///   type definition (TRsmReader.ResolveDeclaredMembers). Nil for
    ///   a type that declares none and for one whose definition was not
    ///   read. The properties of an ancestor are in its own list.
    /// </summary>
    Properties: IList<TRsmClassProperty>;
    /// <summary>
    ///   The unit that declares the class, as the type information of the
    ///   class names it (DPT.Rsm.Format.md, class trailer). A class is one
    ///   type by its name and this unit: two units can each declare a
    ///   class of one name, and an instance of a generic class has the
    ///   unit of the generic class. Empty for a record and an interface.
    /// </summary>
    UnitName: String;
    /// <summary>
    ///   Name of the parent of a class or of an old-style object: the
    ///   struct the definition of the type names as its parent, or the
    ///   nearest ancestor above it that is a discovered struct
    ///   (TRsmReader.ResolveDeclaredParents; TRsmReader.ParentOf gives
    ///   the same struct as an index). Empty for TObject, for a record,
    ///   for a struct no definition was found for, and for a struct that
    ///   definitions with different parents lead to.
    /// </summary>
    ParentName: String;
    /// <summary>
    ///   Size of a record in bytes, as its type information states it; 0
    ///   for a class. A record whose <see cref="Members"/> list is empty
    ///   but whose size is not has fields its type information does not
    ///   list (declared with the type information of fields switched off).
    /// </summary>
    Size: UInt32;
  end;

  /// <summary>
  ///   Kind of a cross-unit reference entry inside a §6.21
  ///   <c>$64</c> unit-use segment: a type reference (<c>$66</c>),
  ///   a symbol reference (<c>$67</c>) such as an enum element or
  ///   a procedure / method, or a source-file reference
  ///   (<c>$70</c>) carrying the imported unit's <c>.pas</c> /
  ///   <c>.inc</c> file name. The three kinds share a common
  ///   wire layout (<c>tag NL Name 4-byte-token</c>) but differ in
  ///   what the name space resolves to.
  /// </summary>
  TRsmUnitUseKind = (uukType, uukSymbol, uukFile);

  /// <summary>
  ///   A single reference entry inside a §6.21 unit-use segment.
  ///   <c>LinkToken</c> is the 4-byte LE payload after the name. It is
  ///   an OPAQUE LINKER TOKEN of the same family as the §4.6.2
  ///   <c>$25</c> enum-constant token, NOT an in-image RVA (a former
  ///   §6.29 side-item mislabelled it): for a <c>$67 'ltInland'</c>
  ///   element it equals the canonical <c>$25 'ltInland'</c> block's
  ///   +3..+6 bytes (pinned), and its magnitude (e.g. <c>$62BC8138</c>
  ///   for <c>$66 'Boolean'</c> ≈ 1.66 GB) far exceeds any image, so it
  ///   cannot be an RVA. The decoder exposes it raw; no consumer does
  ///   address arithmetic on it. See §4.17.
  /// </summary>
  TRsmUnitUseRef = record
    Kind: TRsmUnitUseKind;
    Name: String;
    LinkToken: UInt32;
  end;

  /// <summary>
  ///   One <c>$64</c> cross-unit symbol-import segment (§6.21):
  ///   the imported unit's name plus the ordered list of type /
  ///   symbol / source-file references appearing between this
  ///   <c>$64</c> introducer and the next <c>$63 SCOPE_END</c>
  ///   (or the next non-{$66/$67/$70} byte that ends the run
  ///   without an explicit close).
  ///   The <c>StartOffset</c> is the file offset of the <c>$64</c>
  ///   tag itself -- consumers (the §6.20 closure path being one)
  ///   use it to associate a segment with an enclosing scope by
  ///   file-offset proximity (the same pattern §6.10's BlockOwner
  ///   walk and the §6.9 nearest-$2A bridge already use).
  /// </summary>
  TRsmUnitUseSegment = record
    UnitName     : String;
    StartOffset  : NativeUInt;
    /// Index into <see cref="TRsmScanner.SourceFiles"/> of the
    /// <c>$70</c> source-file record that introduces this segment's
    /// block (the unit whose <c>uses</c> this segment belongs to), or
    /// <c>-1</c> when the segment was seen before any <c>$70</c>
    /// introducer. This is a normalized foreign key: the importing
    /// unit's name lives ONCE in <c>SourceFiles[SourceFileIdx]</c>, not
    /// copied per segment. See §4.17.
    SourceFileIdx: Integer;
    Refs         : IList<TRsmUnitUseRef>;
  end;

  /// <summary>
  ///   One <c>$70 &lt;SourceFile&gt;</c> record (§4.17). In the RSM
  ///   stream each compilation unit is declared by its source-file
  ///   name; when the unit has a <c>uses</c> clause, the <c>$70</c>
  ///   record INTRODUCES the run of <c>$64</c> segments that follow
  ///   (those segments' <c>SourceFileIdx</c> points back here). The
  ///   record is named after what it carries on the wire -- a source
  ///   file -- not after the importing role it plays relative to the
  ///   following segments.
  /// </summary>
  TRsmSourceFile = record
    /// The raw <c>$70</c> name including directory and extension, e.g.
    /// <c>'DPT.Application.pas'</c> or
    /// <c>'..\..\sys\System.SysConst.pas'</c>.
    SourceFile : String;
    /// The Delphi unit name derived from <c>SourceFile</c> (directory
    /// prefix and <c>.pas</c>/<c>.inc</c> extension stripped), e.g.
    /// <c>'DPT.Application'</c>, <c>'System.SysConst'</c>.
    UnitName   : String;
    /// File offset of the <c>$70</c> tag byte.
    StartOffset: NativeUInt;
    /// The 4-byte LE payload following the name. An OPAQUE LINKER TOKEN
    /// of the same family as the <c>$66</c>/<c>$67</c> ref payloads
    /// (see <see cref="TRsmUnitUseRef.LinkToken"/>), NOT an image RVA.
    LinkToken  : UInt32;
    /// Stream offsets of the unit's TYPE-import entries (<c>$66</c> and
    /// <c>$6E</c>) in the order the import block lists them. Entry
    /// <c>N - 1</c> is the type a sub-record of this unit means by the
    /// type index <c>N</c>: the indices are per unit and start at 1 with
    /// the imported types; the unit's own types follow. See
    /// DPT.Rsm.Format.md §4.17 "Type index".
    TypeImportOffsets  : TArray<NativeUInt>;
    /// For each entry of <c>TypeImportOffsets</c> the stream offset of the
    /// segment header (<c>$64</c> / <c>$65</c>) it stands under. The header
    /// names the unit the type is imported from.
    TypeImportSegments : TArray<NativeUInt>;
    /// True when the import block was read to its end, so that an index
    /// above <c>Length(TypeImportOffsets)</c> is known to be one of the
    /// unit's own types. False when the walk met an item it does not
    /// know; the entries collected up to there are still valid.
    TypeImportsComplete: Boolean;
    /// Stream offset of the unit's import block: the first segment header
    /// behind the source-file record. The block lists, per unit the
    /// importer takes anything from, the imported types and symbols.
    ImportBlockOffset  : NativeUInt;
  end;

  /// <summary>
  ///   What a type index of a routine's parameter / local record was
  ///   resolved to (<c>TRsmReader.ResolveProcTypeIndex</c>): an imported
  ///   type whose name is known, a type the routine's unit declares
  ///   itself, or nothing (no unit for the routine, an import block that
  ///   could not be read that far, or an index the scanner mis-read).
  /// </summary>
  TRsmTypeIndexOrigin = (tioUnknown, tioImported, tioUnitOwn);

  /// <summary>
  ///   What the per-unit tables say about a type index
  ///   (<c>TRsmReader.ClassifyEnumTypeIndex</c>): the type's declaration
  ///   was found and it has named ordinal constants (<c>eaEnum</c>), it was
  ///   found and has none (<c>eaNotEnum</c>), or its declaration could not
  ///   be located (<c>eaUnknown</c>) -- only then is a caller left with the
  ///   file-wide id lookups.
  /// </summary>
  TRsmEnumAnswer = (eaUnknown, eaNotEnum, eaEnum);

  /// <summary>
  ///   A variable with static storage: one declared at unit level
  ///   (interface or implementation section, or a typed constant there),
  ///   or a typed constant declared inside a routine. The record of the
  ///   unit that declares it. What tells such a record from the local of a
  ///   routine is the static address it carries; a variable the linker
  ///   removed has none and is not listed -- its record cannot be told
  ///   from the locals of a routine that was removed as well, which stand
  ///   outside any routine scope too.
  /// </summary>
  TRsmUnitVariable = record
    Name         : String;
    /// Index into <c>SourceFiles</c> of the unit the record stands in, the
    /// unit that declares the variable; -1 when the record precedes every
    /// source-file record. <c>TypeIdx</c> counts in this unit's numbering.
    SourceFileIdx: Integer;
    /// Raw bytes of the type index varint, as in <c>TRsmLocal.TypeIdx</c>.
    TypeIdx      : UInt32;
    /// Stream offset of the record's body (behind its name).
    RecordPos    : NativeUInt;
    /// The static address of the record: the virtual address at the
    /// preferred image base on Win32, the address relative to the image
    /// base on Win64.
    Address      : UInt32;
    /// Index of the previous variable of the same name (compared without
    /// case) in the list, -1 for the first one. Several units can declare
    /// a variable of one name.
    PrevSameName : Integer;
    /// 0 for a variable declared at unit level. Otherwise the record is
    /// followed by a "declared inside" trailer and this is the number the
    /// trailer gives for the enclosing declaration -- a typed constant
    /// local to a routine (DPT.Rsm.Format.md §4.4).
    OwnerNumber  : UInt32;
    /// <c>TRsmProc.StreamOffset</c> of the routine a typed constant is
    /// local to; 0 for a unit-level variable and for a local constant
    /// whose routine the stream did not identify.
    ScopeProcOffset: NativeUInt;
  end;

  /// <summary>
  ///   Result of looking a variable name up from a place in the program
  ///   (<c>TRsmReader.FindUnitVariable</c>): no unit declares it, exactly
  ///   one declaration is meant, or several units declare it and nothing
  ///   says which one is meant.
  /// </summary>
  TRsmUnitVariableMatch = (uvmNone, uvmFound, uvmAmbiguous);

  /// <summary>
  ///   A set type, as its definition gives it
  ///   (<c>TRsmReader.TryGetSetType</c>).
  /// </summary>
  TRsmSetTypeInfo = record
    /// Bytes a value of the set type takes.
    Size                : Integer;
    /// Ordinal value of the element the lowest bit of the first byte
    /// stands for; the bits follow in ascending order, eight to a byte.
    FirstOrdinal        : Integer;
    /// The element type: a type index, and the unit in whose numbering it
    /// counts (the unit that declares the set type).
    ElementSourceFileIdx: Integer;
    ElementTypeIdx      : UInt32;
    /// Tag of the element type's definition (<c>TRsmTypeDefTag</c>): an
    /// enumeration or a subrange of one, or an ordinal range of numbers,
    /// characters or Booleans. 0 when the element type was not followed
    /// to a definition.
    ElementTag          : Byte;
  end;

  /// <summary>
  ///   What a type index of a unit stands for, as far as the tables of the
  ///   file say (<c>TRsmReader.DescribeUnitType</c>).
  /// </summary>
  TRsmTypeDescription = record
    /// Import, own type of the unit, or not resolvable.
    Origin        : TRsmTypeIndexOrigin;
    /// Name of the type: of the declaration when it was located, else the
    /// name the unit imports it under; empty for a type without a name.
    TypeName      : String;
    /// True when the index was followed to the unit that declares the
    /// type. Only then do <c>StructIdx</c> and <c>PointerTargetIdx</c>
    /// say something when they are -1: the type is not a discovered class
    /// or record there.
    Located       : Boolean;
    /// The unit that declares the type, -1 when not located.
    DefSourceFileIdx: Integer;
    /// Index into <c>Classes</c> when the type is a discovered class,
    /// record or interface of its declaring unit, else -1.
    StructIdx     : Integer;
    /// Index into <c>Classes</c> of the record a pointer type points to,
    /// else -1. Taken from the definition of the pointer type, which
    /// names the type it points to (<c>DefTag</c> is the pointer tag
    /// then). Where the definitions of the declaring unit were not found
    /// (<c>DefTag</c> 0), a pointer type named after a record of its unit
    /// (<c>PX = ^TX</c>) is taken to point to that record.
    PointerTargetIdx: Integer;
    /// Tag byte of the type's definition in its declaring unit
    /// (<c>TRsmTypeDefTag</c>: pointer, record, class, set, ...); 0 when
    /// the definition was not read.
    DefTag        : Byte;
  end;

  /// <summary>
  ///   Tag-byte constants used by the RSM symbol-stream scanner. Kept
  ///   together as a record-of-constants so the scanner and the
  ///   tests refer to one canonical set of values; the previous code
  ///   had these as a private const block inside ScanSymbolStream
  ///   where tests couldn't see them.
  /// </summary>
  TRsmTag = record
  public
  const
    /// Procedure-record tag. Followed by <NameLen> <Name> <addr payload>.
    PROC_TAG         = $28;
    /// BP-relative local / module-level global record tag.
    LOCAL_TAG        = $20;
    /// Open-array / stack-parameter record tag.
    PARAM_TAG        = $22;
    /// Register-passed parameter record tag (Self, AOwner, ... in
    /// methods whose params ride EAX/EDX/ECX or RCX/RDX/R8/R9).
    REGVAR_TAG       = $21;
    /// Record of the hidden parameter a function returns through that
    /// does not return in a register (a string, a record, ...): the
    /// address the result is written to. Named Result, behind the
    /// declared parameters.
    RESULT_TAG       = $23;
    /// Top-level primitive global tag (Integer / string / Int64 /
    /// ShortString / object-typed nil). Distinct from LOCAL_TAG so
    /// the global-name -> primitive-id map can be populated.
    GLOBAL_PRIM_TAG  = $27;
    /// Enum-constant record. One per element of an enumerated type;
    /// carries (typeId, ordinal, name) for the enum formatter.
    ENUM_CONST_TAG   = $25;
    /// Type-registry entry. Carries the enum/class/record's primary
    /// 2-byte type id immediately after the name.
    TYPE_REGISTRY_TAG = $2A;
    /// Record-name sentinel (precedes every record name in the type
    /// stream): the type kind of the record's type information, tkRecord.
    /// A class has the kind tkClass ($07) and is found by its trailer.
    RECORD_SENTINEL  = $0E;
    /// The type kind of a record that declares the operators Initialize /
    /// Finalize (tkMRecord). The type information behind the name has the
    /// layout of a record's.
    MANAGED_RECORD_SENTINEL = $16;
    /// Scope-end marker. Closes a proc scope when SCOPE_END fires
    /// after at least one local-shaped record has been read since
    /// the most recent PROC_TAG.
    SCOPE_END        = $63;
    /// Enum-type-definition record. Carries the complete element list
    /// of an enumerated type in declaration order plus the owning
    /// unit's name -- the canonical bridge from a (unit, type) pair
    /// to the ordered element names. Layout:
    ///   $03 <NL> <type-name>
    ///       $01 $00 $00 $00 $00 <max-ord> $00
    ///       $00 $00 $00 $00 $00 $00                (12-byte header)
    ///   (<elem-len> <elem-name>) * (max-ord + 1)
    ///   <unit-len> <unit-name>
    /// where <max-ord> = element-count - 1.
    ENUM_DEF_TAG     = $03;
    /// Enumeration definition among a unit's type definitions: storage
    /// size, type number in the unit, lowest and highest value. Has no
    /// name; see <c>TRsmScanner.HandleEnumTypeDefRecord</c> for the layout.
    ENUM_TYPE_DEF_TAG = $43;
    /// Property-declaration record tag (Format-A property). One per
    /// `property &lt;Name&gt;: &lt;Type&gt; read &lt;Field-or-Getter&gt;`
    /// clause. Layout:
    ///   $FF $31 &lt;NL&gt; &lt;Name&gt; $00 $02 $00 &lt;prim-type: u8&gt;
    ///       $FE $0F $00 $00 $00 $80 &lt;target-lo&gt; &lt;target-hi&gt; ...
    /// where &lt;target&gt; matches a $2C field record's secondary id
    /// (byte +7..+8) for field-backed properties, or points at a
    /// method otherwise.
    PROPERTY_TAG     = $31;
    /// Cross-unit symbol-import segment introducer (§6.21). Opens a
    /// per-unit symbol-import block:
    ///   $64 &lt;NL&gt; &lt;UnitName&gt; $00 $00 $00
    /// followed by zero or more $66 / $67 / $70 reference entries,
    /// closed by $63 SCOPE_END (or end-of-block).
    UNIT_USE_INTRO   = $64;
    /// Cross-unit type reference (§6.21). One per imported type
    /// referenced inside the surrounding $64 segment:
    ///   $66 &lt;NL&gt; &lt;TypeName&gt; &lt;4-byte LE token&gt;
    /// The 4-byte payload is an opaque linker token (NOT an image RVA),
    /// matching the $2A &lt;TypeName&gt; entry's body bytes +3..+6.
    UNIT_USE_TYPE    = $66;
    /// Cross-unit symbol reference (§6.21). Enum elements, procs,
    /// methods imported by the surrounding $64 segment:
    ///   $67 &lt;NL&gt; &lt;SymbolName&gt; &lt;4-byte LE token&gt;
    /// Same payload shape as $66; siblings of a single enum carry
    /// tokens stepping by +3 across the ordinals (the §4.6.2 family).
    UNIT_USE_SYMBOL  = $67;
    /// Used-unit list opener. Follows the program / package main
    /// file's $70 introducer (the .dpr / .dpk full-path source-file
    /// record) in place of the $64 import-segment opener that an
    /// imported unit's $70 introducer carries. Accepting this as a
    /// valid introducer-follower is what lets the source-file cursor
    /// advance onto the program module so its procs resolve to the
    /// program unit — see §4.18.
    USED_UNIT_LIST   = $65;
    /// Cross-unit source-file reference (§6.21) AND, in the proc
    /// stream, the per-unit source-file introducer that anchors
    /// proc → declaring-unit (§4.18). Carries the source-file name:
    ///   $70 &lt;NL&gt; &lt;FileName.pas|.inc|.dpr|.dpk&gt; &lt;4-byte LE token&gt;
    UNIT_USE_FILE    = $70;
    /// CSH7 file-header signature: 'CSH7' on disk in LE byte order.
    SigCSH7          = UInt32($37485343);
  end;

  /// <summary>
  ///   A single enum-element entry: its identifier name plus the
  ///   explicit ordinal value the source assigned to it. Delphi
  ///   enums need NOT start at 0 and are not required to be
  ///   contiguous (<c>type TFoo = (a = 1, b = 2, c = 5);</c> is a
  ///   legal declaration), so element index in the list is NOT a
  ///   reliable substitute for the actual ordinal -- callers must
  ///   look up by <see cref="Ordinal"/> rather than by list index.
  /// </summary>
  TRsmEnumElement = record
    Name   : String;
    Ordinal: Integer;
  end;

  /// <summary>
  ///   A complete enum-type definition extracted from the RSM's
  ///   <c>$03</c> ENUM_DEF record: the type name, the owning unit's
  ///   name, and the list of <see cref="TRsmEnumElement"/> entries
  ///   that name the enum's constants together with each one's
  ///   explicit ordinal value. This is the authoritative source for
  ///   "which constant lives at which ordinal of which (unit, type)"
  ///   -- the $25 records carry ordinals but not the canonical
  ///   declaration order, and the $2A registry carries the primary
  ///   type id but not the element list. Two enums that share a
  ///   type name (because they're declared in sibling units) produce
  ///   TWO separate entries, one per (unit, type) pair -- the name
  ///   index alone collapses them last-wins.
  /// </summary>
  TRsmEnumDef = record
    TypeName: String;
    UnitName: String;
    Elements: IList<TRsmEnumElement>;
    /// <summary>
    ///   True when this def was SYNTHESIZED by the same-compilation
    ///   <c>$2A</c> flush (<c>TRsmEnumDecoder.RecordTypeRegistry</c>)
    ///   rather than parsed from an authoritative <c>$03 ENUM_DEF</c>
    ///   record. The synthesis is necessary for sparse same-comp enums
    ///   (which the linker emits no <c>$03</c> for) but it also guesses,
    ///   so it can attribute another enum's pending <c>$25</c> constants
    ///   to a non-enum <c>$2A</c> (a class/record/interface), producing a
    ///   phantom enum. <c>$03</c>-sourced defs leave this False and are
    ///   authoritative; the reader's post-process drops synthesized defs
    ///   already covered by a <c>$03</c> (§6.25 R1).
    /// </summary>
    Synthesized: Boolean;
    /// <summary>
    ///   Returns the element whose <see cref="TRsmEnumElement.Ordinal"/>
    ///   matches <paramref name="AOrdinal"/>, or False when no
    ///   element has that ordinal (the value is out of the enum's
    ///   declared range OR the enum is sparse and AOrdinal sits in
    ///   one of the gaps).
    /// </summary>
    function TryFindByOrdinal(AOrdinal: Integer; out AName: String): Boolean;
  end;

function RsmIsClosureClassName(const AName: String): Boolean;
function RsmClassOfUnitKey(const AClassName, AUnitName: String): String;

implementation

uses

  System.SysUtils;

/// <summary>
///   True for the name the compiler gives the class of the variables an
///   anonymous method captures: the name of the routine with
///   <c>$ActRec</c> behind it (<c>TForm1.Run$ActRec</c>,
///   <c>Sort[1]$ActRec</c>), type arguments behind that for a method of a
///   generic class, and <c>.$N$Body$ActRec</c> for an anonymous method
///   inside another. The dollar sign cannot stand in a declared name.
/// </summary>
function RsmIsClosureClassName(const AName: String): Boolean;
begin
  Result := Pos('$ActRec', AName) > 0;
end;

/// <summary>
///   The key under which a class of a unit is remembered: one string for
///   the name of the class and the name of its unit, case ignored. The
///   two are separated by the character #1, which stands in no name.
///   <para>Not by #0: the string keys of the collections in use here are
///   compared as zero-terminated text, so two keys that differ only
///   behind a #0 are the same key whenever their hashes meet in the
///   table. The hash is seeded anew in every process -- a class that
///   shares its name with one of another unit was then left out in one
///   run and listed in the next.</para>
/// </summary>
function RsmClassOfUnitKey(const AClassName, AUnitName: String): String;
begin
  Result := LowerCase(AClassName) + #1 + LowerCase(AUnitName);
end;

{ TRsmEnumDef }

function TRsmEnumDef.TryFindByOrdinal(AOrdinal: Integer;
  out AName: String): Boolean;
var
  I: Integer;
begin
  AName  := '';
  Result := False;
  if Elements = nil then Exit;
  for I := 0 to Elements.Count - 1 do
    if Elements[I].Ordinal = AOrdinal then
    begin
      AName  := Elements[I].Name;
      Result := True;
      Exit;
    end;
end;

end.
