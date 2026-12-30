// ======================================================================
// Copyright (c) 2026 Waldemar Derr. All rights reserved.
//
// Licensed under the MIT license. See included LICENSE file for details.
// ======================================================================

unit DPT.Rsm.TypeDefs;

// The type definitions of a unit (DPT.Rsm.Format.md, "Type definitions of
// a unit").
//
// Behind its declarations a unit lists one definition per type it
// declares, in the order of the type numbers: the first definition is the
// type behind the unit's last type import, the next one the number after
// it. A definition does not carry its number and has no name; it says what
// the type is -- a pointer names the type it points to, a set its element
// type, a record its fields -- and every type it refers to is again a
// number of the unit. The run ends with the unit's code block:
//
//   <definition> ... <definition>  $6C <length> <code and data>  $6D ...
//
// Nothing marks the start of the run. TRsmTypeDefScanner finds it by
// trying: a walk from a definition tag that follows the grammar strictly,
// reaches the code block and agrees with what the unit says elsewhere
// about its types (see Validate) is the run.

interface

uses

  System.SysUtils,

  DPT.Rsm.UnitTypes;

type

  /// <summary>
  ///   Tag bytes of the type definitions.
  /// </summary>
  TRsmTypeDefTag = record
  public const
    FIRST            = $40;
    LAST             = $5B;
    UNTYPED          = $40;
    BOOLEAN_RANGE    = $41;
    CHAR_RANGE       = $42;
    ENUMERATION      = $43;
    INTEGER_RANGE    = $44;
    POINTER          = $45;
    CLASS_TYPE       = $46;
    METACLASS        = $47;
    PROCEDURAL       = $48;
    FLOAT            = $49;
    SET_TYPE         = $4A;
    SHORT_STRING     = $4B;
    ARRAY_TYPE       = $4C;
    RECORD_TYPE      = $4D;
    /// The old-style <c>object</c> type.
    OBJECT_TYPE      = $4E;
    /// <c>file</c> and <c>file of T</c>.
    FILE_TYPE        = $4F;
    /// <c>Text</c>.
    TEXT_FILE        = $50;
    WIDECHAR_RANGE   = $51;
    /// <c>AnsiString</c> and its variants with a code page.
    ANSI_STRING      = $52;
    /// <c>Variant</c> and <c>OleVariant</c>.
    VARIANT          = $53;
    INTERFACE_TYPE   = $54;
    WIDE_STRING      = $55;
    INT64_RANGE      = $56;
    HELPER           = $57;
    DYNAMIC_ARRAY    = $58;
    GENERIC_PARAM    = $59;
    GENERIC_INSTANCE = $5A;
    UNICODE_STRING   = $5B;
  end;

  /// <summary>
  ///   Format of a floating-point type (<c>TRsmTypeDef.FloatKind</c>): the
  ///   byte behind the head of its definition.
  /// </summary>
  TRsmFloatKind = record
  public const
    REAL48   = 0;
    SINGLE   = 1;
    DOUBLE   = 2;
    EXTENDED = 3;
    COMP     = 4;
    CURRENCY = 5;
  end;

  /// <summary>
  ///   One type definition, as far as it is read.
  /// </summary>
  /// <summary>
  ///   Bits of <c>TRsmTypeDef.RecordFlags</c>, the number behind the
  ///   alignment in the head of a record definition, as far as they are
  ///   read.
  /// </summary>
  TRsmRecordFlag = record
  public const
    /// The record has a field the compiler finalises: a long string, an
    /// interface, a dynamic array, a Variant, or a record or an array
    /// of such.
    MANAGED_FIELDS = $10;
    /// The record declares the operator Initialize.
    INITIALIZE     = $20;
    /// The record declares the operator Finalize.
    FINALIZE       = $40;
    /// The record declares the operator Assign.
    ASSIGN         = $80;
    /// A value of the record is not just its bytes: the compiler
    /// initialises, finalises or copies it by a routine.
    MANAGED        = MANAGED_FIELDS or INITIALIZE or FINALIZE or ASSIGN;
  end;

  PRsmTypeDef = ^TRsmTypeDef;
  TRsmTypeDef = record
    /// Stream offset of the tag byte.
    RecordPos   : UInt32;
    Tag         : Byte;
    /// Storage size of a value of the type in bytes.
    Size        : UInt64;
    /// Number of the type's declaration among the declarations of the
    /// unit, 0 for a type that has none (a type without a name).
    Symbol      : UInt32;
    /// Number of the type this one is declared inside, 0 for none.
    OwnerNumber : UInt32;
    /// The type the definition refers to, as a type number of the unit:
    /// the type a pointer points to, the class of a metaclass, the
    /// element type of a set, an array or a short string, the array a
    /// dynamic array stands for, the base type of an ordinal range or an
    /// enumeration, the parent of a class or an interface, the result
    /// type of a procedural type. 0 when the definition has none.
    RefNumber   : UInt32;
    /// Index type of an array or a short string, else 0.
    IndexNumber : UInt32;
    /// Declaration number of the first element of an enumeration; 0 for
    /// a subrange of an enumeration and for every other tag.
    FirstElement: UInt32;
    /// Value range of an ordinal range, an enumeration or a subrange.
    MinValue    : Int64;
    MaxValue    : Int64;
    /// Code page of an AnsiString type; 0 for the type without one
    /// (<c>AnsiString</c> itself) and for every other tag.
    CodePage    : UInt32;
    /// Format of a floating-point type (<c>TRsmFloatKind</c>); 0 for
    /// every other tag.
    FloatKind   : Byte;
    /// Of a set: which byte its first one is when the bits are counted
    /// from the element with the ordinal value 0, eight to a byte. A set
    /// type has no bytes in front of that of its lowest element (12 for
    /// a <c>set of 100..200</c>), and the type of a set constant none in
    /// front of the first its elements need; 0 for every other tag.
    FirstByte   : Byte;
    /// The type number the members of a class, record or interface name
    /// as the type they belong to; 0 when no member names one.
    MemberOwner : UInt32;
    /// The members name more than one owner.
    OwnerClash  : Boolean;
    /// Highest type number the definition refers to.
    MaxRef      : UInt32;
    /// Instance of a generic type: the number of the definition the
    /// instance has -- the class, record or interface with the arguments
    /// put in. 0 for an instance inside generic code, whose arguments are
    /// type parameters. The generic type itself is <c>RefNumber</c>.
    InstanceNumber: UInt32;
    /// Instance of a generic type: the number of type arguments, and the
    /// first of them as type numbers of the unit.
    ArgCount    : Byte;
    Args        : array[0..3] of UInt32;
    /// Record: what the compiler has to do for a value of the type
    /// (<c>TRsmRecordFlag</c>); 0 for every other tag.
    RecordFlags : UInt32;
    function HasSizeOfItsTag: Boolean;
    function IsOrdinalRange: Boolean;
  end;

  /// <summary>
  ///   One member of the definition of a class, record, object, helper or
  ///   interface, as far as it is read.
  /// </summary>
  TRsmTypeDefMember = record
    /// <c>TRsmTypeDefMemberTag</c>.
    Tag      : Byte;
    /// Stream offset of the first byte of the name and its length in
    /// bytes; the length is 0 for a member without a name.
    NamePos  : UInt32;
    NameLen  : UInt32;
    Form     : UInt32;
    Flags    : Byte;
    /// Number of the member's declaration among the declarations of the
    /// unit; 0 when the member carries none.
    Symbol   : UInt32;
    /// Field, class variable, property: its type, as a type number of the
    /// unit. 0 for a property that is only declared again.
    TypeNo   : UInt32;
    /// Field: its offset in the struct. Class variable: the declaration
    /// number of the variable. Method: the declaration number of the
    /// routine, 0 for a method without code of its own.
    Value    : UInt64;
    /// Method of a class: the slot of a virtual method in the virtual
    /// method table, counted from the first slot a class can add.
    Slot     : Int64;
    /// Property: the index its accessors are called with
    /// (<c>PropertyNoIndex</c> for none) and the declaration numbers of
    /// what it reads and writes, 0 for none.
    PropIndex: UInt32;
    PropRead : UInt32;
    PropWrite: UInt32;
  end;

  /// <summary>
  ///   Tag bytes of the members of a definition, and what their lead says.
  /// </summary>
  TRsmTypeDefMemberTag = record
  public const
    CONSTANT       = $25;
    NESTED_TYPE    = $2A;
    FIELD          = $2C;
    CLASS_VAR      = $2D;
    METHOD         = $2E;
    CONSTRUCTOR_   = $2F;
    DESTRUCTOR_    = $30;
    PROP           = $31;
    /// Bit of <c>Form</c> of a method: it is called through the virtual
    /// method table.
    FormVirtual    = $40;
    /// Bit of <c>Form</c> of a property: it is the default property of
    /// the type (<c>default;</c> behind a property with parameters).
    FormDefault    = $20;
    /// Bit of <c>Flags</c>: a member of the class, not of the object
    /// (class property, class method).
    FlagOfClass    = $20;
    /// <c>PropIndex</c> of a property without an index.
    PropertyNoIndex = $80000000;
  end;

  /// <summary>
  ///   Strict reader of the grammar of the type definitions. A read that
  ///   meets a byte the grammar does not allow fails as a whole.
  /// </summary>
  TRsmTypeDefWalker = class
  private
    FBuf  : PByte;
    FDef  : TRsmTypeDef;
    FLimit: NativeInt;
    FOk   : Boolean;
    FP    : NativeInt;
    FSz   : NativeInt;
    /// Members of the definition being read; only filled while
    /// FCollectMembers is set.
    FCollectMembers: Boolean;
    FMemberCount   : Integer;
    FMembers       : TArray<TRsmTypeDefMember>;
    /// Declaration number the last trailer carried, 0 for none.
    FTrailerSymbol : UInt32;
    procedure ArgBlock(ADepth: Integer);
    procedure Args;
    procedure ArgTail;
    procedure Attribute;
    function  B: Byte; inline;
    procedure ConstValue;
    function  Cur: Byte; inline;
    procedure DefaultValues;
    procedure Definition;
    procedure Fail; inline;
    procedure GenericArgs;
    procedure Group(ADepth: Integer);
    procedure Members;
    procedure Name(AAllowEmpty: Boolean);
    procedure NameBehindLength;
    procedure NoteOwner(AOwner: UInt64);
    function  EndsNumberRecord(APos: NativeInt): Boolean;
    procedure Ref(ANumber: UInt32); inline;
    function  S: Int64;
    procedure Skip(ACount: UInt64); inline;
    procedure Template;
    procedure Trailer(ANoteOwner: Boolean);
    procedure TypeDesc;
    function  TypeNo: UInt32;
    function  U: UInt64;
    function  U32: UInt32;
  public
    procedure Init(ABuf: PByte; ASz: NativeInt);
    function  MemberName(const AMember: TRsmTypeDefMember): String;
    function  ReadDefinition(APos: NativeInt; out ADef: TRsmTypeDef; out AEnd: NativeInt): Boolean;
    function  ReadMembers(APos: NativeInt; out ADef: TRsmTypeDef; out AMembers: TArray<TRsmTypeDefMember>): Boolean;
    function  ReadFiller(APos: NativeInt; out AEnd: NativeInt): Boolean;
    function  ReadSize(APos: NativeInt; out ASize: UInt64): Boolean;
    function  ReadTrailer(APos: NativeInt; out AEnd: NativeInt): Boolean;
    function  SettleStart(APos, AFrom: NativeInt; out AFits: Boolean): NativeInt;
    function  IsCodeBlockAt(APos: NativeInt): Boolean;
    /// Reads stop in front of this offset; Init sets it to the end of
    /// the buffer.
    property Limit: NativeInt read FLimit write FLimit;
  end;

  /// <summary>
  ///   Finds the run of type definitions of each unit and hands the
  ///   positions of its definitions to the per-unit type table.
  /// </summary>
  TRsmTypeDefScanner = class
  private
    FBuf        : PByte;
    FCodeBlock  : NativeInt;
    FDead       : TArray<UInt32>;
    FDeadCount  : Integer;
    FDefCount   : Integer;
    FDefs       : TArray<TRsmTypeDef>;
    FJoinIdx    : Integer;
    FOwnCount   : Integer;
    FSz         : NativeInt;
    FTail       : TArray<TRsmTypeDef>;
    FTailCount  : Integer;
    FTailEnd    : NativeInt;
    FStartMoved : Boolean;
    FStartRefused: Boolean;
    FStartsMoved: Integer;
    FStartsRefused: Integer;
    FUnitTypes  : TRsmUnitTypes;
    FUnitsByHint: Integer;
    FUnitsByNames: Integer;
    FUnitsFound : Integer;
    FUnitsTried : Integer;
    FWalker     : TRsmTypeDefWalker;
    FWalkEnd    : NativeInt;
    procedure ClearDead;
    function  DefAt(AIndex: Integer): PRsmTypeDef; inline;
    function  FindInTail(APos: UInt32): Integer;
    function  ImpliedSkip(AImportCount: UInt32): Integer;
    function  IsDead(APos: UInt32): Boolean;
    procedure KeepWalk;
    procedure MarkDead(APos: UInt32);
    procedure MarkWalkDead;
    function  ScanRange(ASourceFileIdx: Integer; AFrom, ATo: NativeInt; AImportCount: UInt32;
      AExactOnly: Boolean): Boolean;
    function  Validate(ASourceFileIdx: Integer; AImportCount: UInt32; ASkip: Integer;
      out AExact: Boolean): Boolean;
    function  WalkRun(AStart: NativeInt): Boolean;
  public
    constructor Create(AUnitTypes: TRsmUnitTypes);
    destructor Destroy; override;
    procedure Init(ABuf: PByte; ASz: NativeInt);
    function  ScanUnit(ASourceFileIdx: Integer; AStart, AEnd: NativeInt; AImportCount: UInt32;
      AHint: NativeInt): Boolean;
    /// Units ScanUnit was asked for, units whose run it found, and those
    /// of them it found from the hint. UnitsByNames counts the runs taken
    /// although no member in them names its own type: they fit the names
    /// the unit registers and nothing more.
    /// StartsMoved counts the units whose first definition starts at
    /// another byte than the walk read it from, StartsRefused those where
    /// a reading in front of the run was not taken for its first
    /// definition (TRsmTypeDefWalker.SettleStart).
    property StartsMoved: Integer read FStartsMoved;
    property StartsRefused: Integer read FStartsRefused;
    property UnitsByHint: Integer read FUnitsByHint;
    property UnitsByNames: Integer read FUnitsByNames;
    property UnitsFound: Integer read FUnitsFound;
    property UnitsTried: Integer read FUnitsTried;
    property Walker: TRsmTypeDefWalker read FWalker;
  end;

implementation

const
  // Bounds on the counts the grammar carries; a larger value is no
  // definition but a chance hit.
  // The fewest bytes an attribute takes (three numbers and the count of
  // its arguments) and one of its arguments ($00, a number, the kind of
  // the value and a byte of it). Neither count has a bound of its own --
  // a test method carries its cases as attributes by the hundred --, so
  // what is left of the buffer bounds them.
  MinAttributeBytes    = 4;
  MinAttributeArgBytes = 4;
  MaxGenericArgs   = 64;
  MaxGroupDepth    = 32;
  MaxGroupItems    = 4096;
  MaxInterfaces    = 256;
  MaxNameLength    = 4096;
  MaxPathItems     = 32;
  MaxScopeDepth    = 8;
  MaxTailItems     = 16;
  // Count of a generic argument's tail that announces two names instead.
  TailIsNamedType  = 6;
  // A walk that reached the code block may have started in front of the
  // run; so many leading definitions are tried as not belonging to it.
  MaxLeadingDefs   = 16;
  // A walk of at least so many definitions that arrives at a code block
  // has found the code block of the unit; a shorter one may be a chance
  // hit in front of the run.
  MinDefsForBound  = 16;
  // Flags of trailer item $01: the number of the owning type follows;
  // the value of the constant follows as a template (Template).
  TrailerHasOwner    = $800000;
  TrailerHasTemplate = $40000;
  // Bounds on the symbol table of a template and on the numbers behind
  // it.
  MaxTemplateSymbols = 1 shl 20;
  MaxTemplateRefs    = 1 shl 20;
  // Bits of the third lead byte of a member: an extra byte $04 follows
  // (a variable declared inline in a block), and three more that change
  // nothing in what follows.
  ThirdExtraByte   = $01;
  ThirdKnownBits   = $1B;
  // Flag bits of a property of a dispatch interface: it has a dispatch
  // id and no accessors.
  MemberByDispId   = $18;
  // No read may touch the last bytes of the buffer: the widest primitive
  // (a 64-bit varint) spans nine.
  TailGuard        = 16;

{ TRsmTypeDef }

/// <summary>
///   Whether the size is one a type of this tag can have. A reference --
///   a pointer, a class, a class reference, an interface, a helper, a
///   dynamic array, a long string -- has the size of a pointer, an
///   ordinal type 1, 2 or 4 bytes (8 as well when its bounds are 64 bits
///   wide), a character type its one size, a floating-point type one of
///   four, a set at most 32 bytes, a Variant 16 or 24. A record, an
///   array, a short string, a procedural type and the rest have no size
///   of their kind, and every size fits.
///   <para>Bytes that are no definition can still follow the grammar of
///   one (TRsmTypeDefWalker.SettleStart); the size they give is then a
///   number of another meaning.</para>
/// </summary>
function TRsmTypeDef.HasSizeOfItsTag: Boolean;
begin
  case Tag of
    TRsmTypeDefTag.BOOLEAN_RANGE, TRsmTypeDefTag.ENUMERATION, TRsmTypeDefTag.INTEGER_RANGE:
      Result := (Size = 1) or (Size = 2) or (Size = 4);
    TRsmTypeDefTag.INT64_RANGE:
      Result := (Size = 4) or (Size = 8);
    TRsmTypeDefTag.CHAR_RANGE, TRsmTypeDefTag.GENERIC_PARAM:
      Result := Size = 1;
    TRsmTypeDefTag.WIDECHAR_RANGE:
      Result := Size = 2;
    TRsmTypeDefTag.POINTER, TRsmTypeDefTag.CLASS_TYPE, TRsmTypeDefTag.METACLASS, TRsmTypeDefTag.INTERFACE_TYPE,
    TRsmTypeDefTag.HELPER, TRsmTypeDefTag.DYNAMIC_ARRAY, TRsmTypeDefTag.ANSI_STRING, TRsmTypeDefTag.WIDE_STRING,
    TRsmTypeDefTag.UNICODE_STRING:
      Result := (Size = 4) or (Size = 8);
    TRsmTypeDefTag.FLOAT:
      Result := (Size = 4) or (Size = 6) or (Size = 8) or (Size = 10);
    TRsmTypeDefTag.SET_TYPE:
      Result := (Size >= 1) and (Size <= 32);
    TRsmTypeDefTag.VARIANT:
      Result := (Size = 16) or (Size = 24);
  else
    Result := True;
  end;
end;

function TRsmTypeDef.IsOrdinalRange: Boolean;
begin
  case Tag of
    TRsmTypeDefTag.BOOLEAN_RANGE, TRsmTypeDefTag.CHAR_RANGE, TRsmTypeDefTag.INTEGER_RANGE,
    TRsmTypeDefTag.WIDECHAR_RANGE, TRsmTypeDefTag.INT64_RANGE:
      Result := True;
  else
    Result := False;
  end;
end;

{ TRsmTypeDefWalker }

procedure TRsmTypeDefWalker.Init(ABuf: PByte; ASz: NativeInt);
begin
  FBuf := ABuf;
  FSz := ASz;
  FLimit := ASz - TailGuard;
  FOk := False;
  FP := 0;
end;

procedure TRsmTypeDefWalker.Fail;
begin
  FOk := False;
end;

/// <summary>
///   The byte at the read position, 0 and failure at the limit.
/// </summary>
function TRsmTypeDefWalker.Cur: Byte;
begin
  if FOk and (FP < FLimit) then
    Result := (FBuf + FP)^
  else
  begin
    FOk := False;
    Result := 0;
  end;
end;

/// <summary>
///   Reads one raw byte.
/// </summary>
function TRsmTypeDefWalker.B: Byte;
begin
  if FOk and (FP < FLimit) then
  begin
    Result := (FBuf + FP)^;
    Inc(FP);
  end
  else
  begin
    FOk := False;
    Result := 0;
  end;
end;

procedure TRsmTypeDefWalker.Skip(ACount: UInt64);
begin
  if FOk and (ACount <= UInt64(FLimit - FP)) then
    Inc(FP, NativeInt(ACount))
  else
    FOk := False;
end;

/// <summary>
///   Reads an unsigned prefix varint (DPT.Rsm.Format.md, "Prefix varint"):
///   the trailing 1-bits of the first byte count the further bytes, $0F
///   introduces four raw bytes and $FF eight.
/// </summary>
function TRsmTypeDefWalker.U: UInt64;
var
  B0: Byte;
begin
  Result := 0;
  if (not FOk) or (FP >= FLimit) then
  begin
    FOk := False;
    Exit;
  end;
  B0 := (FBuf + FP)^;
  if (B0 and $01) = 0 then
  begin
    Result := B0 shr 1;
    Inc(FP);
  end
  else if (B0 and $03) = $01 then
  begin
    Result := PWord(FBuf + FP)^ shr 2;
    Inc(FP, 2);
  end
  else if (B0 and $07) = $03 then
  begin
    Result := (PCardinal(FBuf + FP)^ and $00FFFFFF) shr 3;
    Inc(FP, 3);
  end
  else if (B0 and $0F) = $07 then
  begin
    Result := PCardinal(FBuf + FP)^ shr 4;
    Inc(FP, 4);
  end
  else if B0 = $0F then
  begin
    Result := PCardinal(FBuf + FP + 1)^;
    Inc(FP, 5);
  end
  else if B0 = $FF then
  begin
    Result := PUInt64(FBuf + FP + 1)^;
    Inc(FP, 9);
  end
  else
    FOk := False;
end;

/// <summary>
///   Reads a signed prefix varint: the value bits of the short forms are
///   sign-extended from their top bit.
/// </summary>
function TRsmTypeDefWalker.S: Int64;
var
  B0  : Byte;
  Bits: Integer;
  Raw : UInt64;
begin
  Result := 0;
  if (not FOk) or (FP >= FLimit) then
  begin
    FOk := False;
    Exit;
  end;
  B0 := (FBuf + FP)^;
  if B0 = $0F then
  begin
    Result := PInteger(FBuf + FP + 1)^;
    Inc(FP, 5);
    Exit;
  end;
  if B0 = $FF then
  begin
    Result := PInt64(FBuf + FP + 1)^;
    Inc(FP, 9);
    Exit;
  end;
  if (B0 and $01) = 0 then Bits := 7
  else if (B0 and $03) = $01 then Bits := 14
  else if (B0 and $07) = $03 then Bits := 21
  else if (B0 and $0F) = $07 then Bits := 28
  else
  begin
    FOk := False;
    Exit;
  end;
  Raw := U;
  if Raw >= (UInt64(1) shl (Bits - 1)) then
    Result := Int64(Raw) - (Int64(1) shl Bits)
  else
    Result := Int64(Raw);
end;

function TRsmTypeDefWalker.U32: UInt32;
var
  Value: UInt64;
begin
  Value := U;
  if Value > High(UInt32) then
  begin
    FOk := False;
    Exit(0);
  end;
  Result := UInt32(Value);
end;

/// <summary>
///   Reads a type number and notes it as a reference of the definition.
/// </summary>
function TRsmTypeDefWalker.TypeNo: UInt32;
begin
  Result := U32;
  Ref(Result);
end;

procedure TRsmTypeDefWalker.Ref(ANumber: UInt32);
begin
  if ANumber > FDef.MaxRef then
    FDef.MaxRef := ANumber;
end;

/// <summary>
///   Skips a name: a length byte and that many bytes, or $FF and a 32-bit
///   length. No byte of a name is a control character.
/// </summary>
procedure TRsmTypeDefWalker.Name(AAllowEmpty: Boolean);
var
  Len: UInt64;
begin
  Len := B;
  if Len = $FF then
  begin
    if (not FOk) or (FP + 4 > FLimit) then
    begin
      FOk := False;
      Exit;
    end;
    Len := PCardinal(FBuf + FP)^;
    Inc(FP, 4);
  end;
  if not FOk then Exit;
  if Len = 0 then
  begin
    if not AAllowEmpty then
      FOk := False;
    Exit;
  end;
  if (Len > MaxNameLength) or (Len > UInt64(FLimit - FP)) then
  begin
    FOk := False;
    Exit;
  end;
  for var I: NativeInt := 0 to NativeInt(Len) - 1 do
    if (FBuf + FP + I)^ < $20 then
    begin
      FOk := False;
      Exit;
    end;
  Inc(FP, NativeInt(Len));
end;

/// <summary>
///   Skips a name written as a number and that many bytes less one. The
///   number is never 0 or 1 here: the reader asks only where a name
///   stands.
/// </summary>
procedure TRsmTypeDefWalker.NameBehindLength;
var
  Len: UInt64;
begin
  Len := U;
  if (not FOk) or (Len < 2) or (Len - 1 > MaxNameLength) or (Len - 1 > UInt64(FLimit - FP)) then
  begin
    FOk := False;
    Exit;
  end;
  Dec(Len);
  for var I: NativeInt := 0 to NativeInt(Len) - 1 do
    if (FBuf + FP + I)^ < $20 then
    begin
      FOk := False;
      Exit;
    end;
  Inc(FP, NativeInt(Len));
end;

/// <summary>
///   A value as a constant carries it: a kind byte, then for kind $00 a
///   zero byte and a signed number, for the kinds $02, $04, $06, $08 and
///   $0A a length and that many bytes (the image of a string, a set, a
///   floating-point value, ...).
/// </summary>
procedure TRsmTypeDefWalker.ConstValue;
begin
  case B of
    $00:
    begin
      if B <> $00 then
        Fail;
      S;
    end;
    $02, $04, $06, $08, $0A:
      Skip(U);
  else
    Fail;
  end;
end;

/// <summary>
///   One of the two type descriptions of a trailer item $17.
/// </summary>
procedure TRsmTypeDefWalker.TypeDesc;
var
  Len: UInt64;
begin
  case B of
    $00: ;
    $02: U;
    $14: Skip(U);
    $0C:
      for var I: Integer := 1 to 2 do
      begin
        Len := U;
        if Len = 0 then
          Fail
        else
          Skip(Len - 1);
      end;
  else
    Fail;
  end;
end;

/// <summary>
///   The attributes behind a trailer item $01 whose flags have bit 31: a
///   count, and per attribute its type, a number, its constructor and the
///   arguments (a count, and per argument $00, a number and a value).
///   The counts are taken as they stand, bounded by nothing but the
///   bytes that are left: a walk that began on a chance hit ends at the
///   first argument that does not begin with $00.
/// </summary>
procedure TRsmTypeDefWalker.Attribute;
var
  Args : UInt64;
  Count: UInt64;
begin
  Count := U;
  if (Count = 0) or (not FOk) or (Count > UInt64(FLimit - FP) div MinAttributeBytes) then Fail;
  if not FOk then Exit;
  for var A: Int64 := 1 to Int64(Count) do
  begin
    U;
    U;
    U;
    Args := U;
    if (not FOk) or (Args > UInt64(FLimit - FP) div MinAttributeArgBytes) then Fail;
    if not FOk then Exit;
    for var I: Int64 := 1 to Int64(Args) do
    begin
      if B <> $00 then Fail;
      U;
      ConstValue;
      if not FOk then Exit;
    end;
  end;
end;

procedure TRsmTypeDefWalker.NoteOwner(AOwner: UInt64);
begin
  if (AOwner = 0) or (AOwner > High(UInt32)) then
    FDef.OwnerClash := True
  else if FDef.MemberOwner = 0 then
    FDef.MemberOwner := UInt32(AOwner)
  else if FDef.MemberOwner <> AOwner then
    FDef.OwnerClash := True;
end;

/// <summary>
///   The value of a typed constant that a generic type declares. It
///   cannot be computed before the type is instantiated, so the file
///   keeps what the compiler needs to compute it then:
///   <code>
///   $00 $1A &lt;length&gt; &lt;code&gt;
///   &lt;7 numbers&gt; &lt;count&gt; &lt;x&gt; &lt;y&gt; &lt;n&gt;  n * &lt;32 bit&gt;
///   count * (&lt;symbol&gt; &lt;5 numbers&gt;)
///   &lt;numbers&gt; ... &lt;symbol of the type&gt; $00
///   </code>
///   The numbers behind the symbol table refer to types and symbols; how
///   they are grouped is not known. They end with the declaration number
///   of the type the constant belongs to and a zero, and the trailer of
///   the member ends right behind that -- which is what is looked for.
/// </summary>
procedure TRsmTypeDefWalker.Template;
var
  Count: UInt64;
  Words: UInt64;
begin
  if (B <> $00) or (B <> $1A) then Fail;
  Skip(U);
  for var I: Integer := 1 to 7 do
    U;
  Count := U;
  U;
  U;
  Words := U;
  if (Count > MaxTemplateSymbols) or (Words > MaxTemplateSymbols) then Fail;
  if not FOk then Exit;
  Skip(Words * 4);
  for var I: Integer := 1 to Integer(Count) do
  begin
    U;
    U;
    U;
    U;
    U;
    U;
    if not FOk then Exit;
  end;
  for var I: Integer := 1 to MaxTemplateRefs do
  begin
    if (U = FDef.Symbol) and FOk and (FP + 1 < FLimit) and (PWord(FBuf + FP)^ = $FF00) then
    begin
      Inc(FP);
      Exit;
    end;
    if not FOk then Exit;
  end;
  Fail;
end;

/// <summary>
///   The trailer of a member or an argument, if one follows: $9C, items,
///   $FF. Item $01 names the type the member belongs to when its flags
///   have bit 23; the item of an argument has no such number. With bit 18
///   the value of the member follows as a template (a typed constant of a
///   generic type).
/// </summary>
procedure TRsmTypeDefWalker.Trailer(ANoteOwner: Boolean);
var
  Count: UInt64;
  Flags: UInt64;
  Kind : UInt64;
  Owner: UInt64;
begin
  if Cur <> $9C then Exit;
  Inc(FP);
  while FOk do
    case B of
      $FF:
        Exit;
      $01:
      begin
        FTrailerSymbol := U32;
        Flags := U;
        if (Flags and TrailerHasOwner) <> 0 then
        begin
          Owner := U;
          if ANoteOwner and FOk then
            NoteOwner(Owner);
        end;
        if (Flags and TrailerHasTemplate) <> 0 then
          Template;
        if (Flags and $01) <> 0 then
          Skip(U);
        if (Flags and $80000000) <> 0 then
          Attribute;
      end;
      $08:
      begin
        U;
        Skip(U);
      end;
      $09, $11:
      begin
        U;
        U;
      end;
      $14:
      begin
        U;
        U;
        Count := U;
        if Count > MaxPathItems then Fail;
        if not FOk then Exit;
        // The steps of a path: a field (type, offset, name) or an
        // element of it (type, index).
        for var I: Integer := 1 to Integer(Count) do
        begin
          Kind := U;
          U;
          U;
          case Kind of
            0: Skip(U);
            1: ;
          else
            Fail;
          end;
          if not FOk then Exit;
        end;
      end;
      $17:
      begin
        U;
        TypeDesc;
        TypeDesc;
      end;
    else
      Fail;
    end;
end;

/// <summary>
///   The members of a class, record, object or interface up to the closing
///   $63:
///   <code>
///   &lt;tag&gt; &lt;name&gt; &lt;form&gt; &lt;flags: byte&gt; &lt;third: byte&gt; [$04] ...
///   </code>
///   Between two members a routine marker ($9E and a number) or $A3 and a
///   number may stand.
/// </summary>
procedure TRsmTypeDefWalker.Members;
var
  ByDisp : Boolean;
  Flags  : Byte;
  Form   : UInt64;
  Member : TRsmTypeDefMember;
  NameAt : NativeInt;
  OfIntf : Boolean;
  Proc   : UInt64;
  Tag    : Byte;
  Third  : Byte;
begin
  while FOk do
  begin
    Tag := B;
    case Tag of
      $63:
        Exit;
      $9E:
      begin
        S;
        Continue;
      end;
      $A3:
      begin
        U;
        Continue;
      end;
      $25, $2A, $2C, $2D, $2E, $2F, $30, $31, $32: ;
    else
      Fail;
      Exit;
    end;
    // A field may have no name (the accessor of a variant part, the
    // field a property reads through another field), and so may a method
    // (a slot nothing is declared for).
    NameAt := FP;
    Name(Tag in [$2C, $2E, $2F, $30]);
    Member := Default(TRsmTypeDefMember);
    Member.Tag := Tag;
    if FOk then
    begin
      // One length byte in front of the name, or $FF and four.
      if (FBuf + NameAt)^ = $FF then
        Member.NamePos := UInt32(NameAt + 5)
      else
        Member.NamePos := UInt32(NameAt + 1);
      Member.NameLen := UInt32(FP) - Member.NamePos;
    end;
    Form := U;
    Flags := B;
    Third := B;
    if (Third and not ThirdKnownBits) <> 0 then Fail;
    if FOk and ((Third and ThirdExtraByte) <> 0) and (B <> $04) then Fail;
    if not FOk then Exit;
    Member.Form := UInt32(Form and High(UInt32));
    Member.Flags := Flags;
    ByDisp := (Flags and MemberByDispId) = MemberByDispId;
    OfIntf := FDef.Tag = TRsmTypeDefTag.INTERFACE_TYPE;
    case Tag of
      $2C:
      begin
        Member.TypeNo := TypeNo;
        Member.Value := U;
        if Cur <> $9C then Fail;
      end;
      $2A:
        Member.TypeNo := TypeNo;
      $2D, $32:
      begin
        Member.TypeNo := TypeNo;
        Member.Value := U;
      end;
      $2E, $2F, $30:
        if OfIntf then
        begin
          // slot, dispatch id (0 for none), flags: the method of an
          // interface has no code of its own.
          Member.Slot := Int64(U);
          S;
          U;
        end
        else
        begin
          // The slot is a signed number: the slots in front of the first
          // one a class can add (Destroy) are negative.
          Member.Slot := S;
          Proc := U;
          Member.Value := Proc;
          if FOk and (Proc <> 0) and (B <> $01) then Fail;
          U;
        end;
      $31:
        if ByDisp then
        begin
          // type, access, dispatch id
          Member.TypeNo := TypeNo;
          U;
          S;
        end
        else
        begin
          // type, position among the published properties (127 for a
          // property that is not published), index, read, write, stored,
          // two numbers, default value. The type is not noted as a
          // reference of the definition: a property declared again
          // without a type has 0 there.
          Member.TypeNo := U32;
          U;
          Member.PropIndex := U32;
          Member.PropRead := U32;
          Member.PropWrite := U32;
          for var I: Integer := 1 to 4 do
            U;
        end;
      $25:
      begin
        if (Form and $40) <> 0 then
          Skip(4);
        Member.TypeNo := TypeNo;
        ConstValue;
      end;
    end;
    FTrailerSymbol := 0;
    Trailer(True);
    if FOk and FCollectMembers then
    begin
      Member.Symbol := FTrailerSymbol;
      if FMemberCount = Length(FMembers) then
        SetLength(FMembers, FMemberCount * 2 + 32);
      FMembers[FMemberCount] := Member;
      Inc(FMemberCount);
    end;
  end;
end;

/// <summary>
///   The arguments of a procedural type: records of the tags $21..$24
///   with the grammar of a parameter record.
/// </summary>
procedure TRsmTypeDefWalker.Args;
var
  Form: UInt64;
begin
  while FOk do
  begin
    case Cur of
      $21..$24: ;
    else
      Exit;
    end;
    Inc(FP);
    Name(False);
    Form := U;
    if B <> $00 then Fail;
    case B of
      $00: ;
      $01: if B <> $04 then Fail;
    else
      Fail;
    end;
    if (Form and $40) <> 0 then
      Skip(4);
    TypeNo;
    S;
    Trailer(False);
  end;
end;

/// <summary>
///   The default values of the parameters of a procedural type: constants
///   shaped like the constant member of a type.
/// </summary>
procedure TRsmTypeDefWalker.DefaultValues;
var
  Form: UInt64;
begin
  while FOk and (Cur = $25) do
  begin
    Inc(FP);
    Name(False);
    Form := U;
    B;
    if (B and $EF) <> 0 then Fail;
    if (Form and $40) <> 0 then
      Skip(4);
    TypeNo;
    ConstValue;
    if FOk and (Cur = $9C) then
      Trailer(False);
  end;
end;

/// <summary>
///   $6A, arguments, an inner block for a type with a hidden Self, $6B.
///   The default values stand in front of the $6B or behind it.
/// </summary>
procedure TRsmTypeDefWalker.ArgBlock(ADepth: Integer);
begin
  if B <> $6A then Fail;
  Args;
  if Cur = $6A then
  begin
    if ADepth >= MaxScopeDepth then
    begin
      Fail;
      Exit;
    end;
    ArgBlock(ADepth + 1);
  end;
  DefaultValues;
  if B <> $6B then Fail;
  DefaultValues;
end;

/// <summary>
///   What stands behind a generic argument: a count and that many
///   numbers, or the count 6 and two names -- the argument's type and its
///   unit, for a type the unit cannot import.
/// </summary>
procedure TRsmTypeDefWalker.ArgTail;
var
  Count: UInt64;
begin
  Count := U;
  if FOk and (Count = TailIsNamedType) then
  begin
    NameBehindLength;
    NameBehindLength;
    Exit;
  end;
  if Count > MaxTailItems then Fail;
  if not FOk then Exit;
  for var I: Integer := 1 to Integer(Count) do
    U;
end;

/// <summary>
///   $A7 record: a generic type, a count and that many arguments.
/// </summary>
procedure TRsmTypeDefWalker.GenericArgs;
var
  Count: UInt64;
begin
  if B <> $A7 then Fail;
  U;
  Count := U;
  if Count > MaxGenericArgs then Fail;
  if not FOk then Exit;
  for var I: Integer := 1 to Integer(Count) do
  begin
    U;
    ArgTail;
    if not FOk then Exit;
  end;
end;

/// <summary>
///   $A1 group of a record with a variant part: five numbers, the last a
///   count of further ones, nested groups, $A2.
/// </summary>
procedure TRsmTypeDefWalker.Group(ADepth: Integer);
var
  Count: UInt64;
begin
  if B <> $A1 then Fail;
  U;
  U;
  U;
  U;
  Count := U;
  if Count > MaxGroupItems then Fail;
  if not FOk then Exit;
  for var I: Integer := 1 to Integer(Count) do
    U;
  while FOk and (Cur = $A1) do
  begin
    if ADepth >= MaxGroupDepth then
    begin
      Fail;
      Exit;
    end;
    Group(ADepth + 1);
  end;
  if B <> $A2 then Fail;
end;

/// <summary>
///   One definition at the read position into FDef:
///   <code>
///   &lt;tag&gt; &lt;rtti&gt; &lt;size&gt; &lt;symbol&gt; &lt;owner&gt; ...
///   </code>
///   and what the tag adds (DPT.Rsm.Format.md lists it per tag).
/// </summary>
procedure TRsmTypeDefWalker.Definition;
var
  Arg  : UInt32;
  Count: UInt64;
  Kind : Byte;
  Maps : UInt64;
begin
  FDef := Default(TRsmTypeDef);
  FDef.RecordPos := UInt32(FP);
  FDef.Tag := B;
  U;
  FDef.Size := U;
  FDef.Symbol := U32;
  FDef.OwnerNumber := U32;
  if not FOk then Exit;
  case FDef.Tag of
    TRsmTypeDefTag.BOOLEAN_RANGE, TRsmTypeDefTag.CHAR_RANGE, TRsmTypeDefTag.INTEGER_RANGE,
    TRsmTypeDefTag.WIDECHAR_RANGE, TRsmTypeDefTag.INT64_RANGE:
    begin
      FDef.RefNumber := TypeNo;
      FDef.MinValue := S;
      FDef.MaxValue := S;
      U;
    end;
    TRsmTypeDefTag.ENUMERATION:
    begin
      FDef.FirstElement := U32;
      Kind := B;
      if (Kind <> $00) and (Kind <> $02) then Fail;
      FDef.RefNumber := TypeNo;
      FDef.MinValue := S;
      FDef.MaxValue := S;
      U;
    end;
    TRsmTypeDefTag.POINTER, TRsmTypeDefTag.METACLASS, TRsmTypeDefTag.DYNAMIC_ARRAY:
    begin
      FDef.RefNumber := TypeNo;
      U;
    end;
    TRsmTypeDefTag.UNTYPED:
      B;
    TRsmTypeDefTag.FLOAT:
    begin
      FDef.FloatKind := B;
      if (FDef.FloatKind and $80) <> 0 then
        B;
    end;
    TRsmTypeDefTag.SET_TYPE:
    begin
      FDef.FirstByte := B;
      FDef.RefNumber := TypeNo;
    end;
    TRsmTypeDefTag.ARRAY_TYPE:
    begin
      B;
      FDef.IndexNumber := TypeNo;
      FDef.RefNumber := TypeNo;
    end;
    TRsmTypeDefTag.SHORT_STRING, TRsmTypeDefTag.WIDE_STRING, TRsmTypeDefTag.UNICODE_STRING:
    begin
      B;
      FDef.IndexNumber := TypeNo;
      FDef.RefNumber := TypeNo;
      U;
    end;
    TRsmTypeDefTag.ANSI_STRING:
    begin
      B;
      FDef.IndexNumber := TypeNo;
      FDef.RefNumber := TypeNo;
      FDef.CodePage := U32;
    end;
    TRsmTypeDefTag.FILE_TYPE:
      FDef.RefNumber := TypeNo;
    TRsmTypeDefTag.TEXT_FILE: ;
    TRsmTypeDefTag.VARIANT:
      B;
    TRsmTypeDefTag.GENERIC_PARAM:
    begin
      Count := U;
      if Count > MaxGenericArgs then Fail;
      if not FOk then Exit;
      for var I: Integer := 1 to Integer(Count) do
        U;
      U;
    end;
    TRsmTypeDefTag.GENERIC_INSTANCE:
    begin
      // The generic type, the arguments and the instance are type numbers
      // of the unit. They are kept without Ref: an argument the unit
      // cannot import is described by its tail and has no number.
      U;
      FDef.RefNumber := U32;
      Count := U;
      if Count > MaxGenericArgs then Fail;
      if not FOk then Exit;
      FDef.ArgCount := Byte(Count);
      for var I: Integer := 1 to Integer(Count) do
      begin
        Arg := U32;
        if I <= Length(FDef.Args) then
          FDef.Args[I - 1] := Arg;
        ArgTail;
        if not FOk then Exit;
      end;
      FDef.InstanceNumber := U32;
    end;
    TRsmTypeDefTag.PROCEDURAL:
    begin
      U;
      FDef.RefNumber := TypeNo;
      // Calling-convention bytes.
      while FOk and (Cur >= $80) and (Cur <= $8F) do
        Inc(FP);
      if Cur = $A5 then
      begin
        Inc(FP);
        case Cur of
          $A7: GenericArgs;
          $A8:
          begin
            Inc(FP);
            U;
          end;
        else
          Fail;
        end;
      end;
      if Cur = $6A then
        ArgBlock(0);
      if B <> $63 then Fail;
    end;
    TRsmTypeDefTag.RECORD_TYPE:
    begin
      U;
      B;
      B;
      FDef.RecordFlags := UInt32(U);
      U;
      U;
      U;
      Members;
    end;
    TRsmTypeDefTag.OBJECT_TYPE:
    begin
      U;
      B;
      B;
      FDef.RefNumber := TypeNo;
      S;
      U;
      U;
      U;
      Members;
    end;
    TRsmTypeDefTag.CLASS_TYPE, TRsmTypeDefTag.HELPER:
    begin
      U;
      B;
      B;
      FDef.RefNumber := TypeNo;
      U;
      U;
      U;
      U;
      S;
      U;
      U;
      U;
      Count := U;
      if FDef.Tag = TRsmTypeDefTag.HELPER then
      begin
        U;
        U;
      end
      else
      begin
        // The interfaces the class implements.
        if Count > MaxInterfaces then Fail;
        if not FOk then Exit;
        for var I: Integer := 1 to Integer(Count) do
        begin
          TypeNo;
          U;
          S;
          Maps := U;
          if Maps > MaxInterfaces then Fail;
          if not FOk then Exit;
          for var M: Integer := 1 to Integer(Maps) do
          begin
            U;
            U;
            if B <> $01 then Fail;
            Name(False);
            if not FOk then Exit;
          end;
          U;
          U;
          // The name the class lists the interface under, when that is
          // not the interface's own (an alias): its length plus one, and
          // the characters. 0 for none.
          if Cur = $00 then
            Inc(FP)
          else
            NameBehindLength;
          if not FOk then Exit;
        end;
      end;
      Members;
    end;
    TRsmTypeDefTag.INTERFACE_TYPE:
    begin
      U;
      FDef.RefNumber := TypeNo;
      U;
      Skip(16);
      U;
      U;
      U;
      Members;
    end;
  else
    Fail;
  end;
end;

/// <summary>
///   Reads the definition at <paramref name="APos"/>. False when the
///   bytes there do not follow the grammar of a definition.
/// </summary>
function TRsmTypeDefWalker.ReadDefinition(APos: NativeInt; out ADef: TRsmTypeDef; out AEnd: NativeInt): Boolean;
begin
  ADef := Default(TRsmTypeDef);
  AEnd := APos;
  if (FBuf = nil) or (APos < 0) or (APos >= FLimit) then Exit(False);
  FP := APos;
  FOk := True;
  Definition;
  Result := FOk;
  if Result then
  begin
    ADef := FDef;
    AEnd := FP;
  end;
end;

/// <summary>
///   Whether a record that registers a type number ends directly in front
///   of <paramref name="APos"/>: the byte $A9 and the number as a prefix
///   varint, whose first byte says how many bytes it has. A unit lists the
///   numbers of its types without a name this way, behind those with a
///   name, and the last of the list is the record in front of its type
///   definitions.
/// </summary>
function TRsmTypeDefWalker.EndsNumberRecord(APos: NativeInt): Boolean;
const
  NumberTag = $A9;
var
  B0  : Byte;
  Len : Integer;
  Head: NativeInt;
begin
  Result := False;
  for var K: Integer := 1 to 5 do
  begin
    Head := APos - K - 1;
    if Head < 0 then Exit;
    if (FBuf + Head)^ <> NumberTag then Continue;
    B0 := (FBuf + Head + 1)^;
    if (B0 and $01) = 0 then
      Len := 1
    else if (B0 and $03) = $01 then
      Len := 2
    else if (B0 and $07) = $03 then
      Len := 3
    else if (B0 and $0F) = $07 then
      Len := 4
    else if B0 = $0F then
      Len := 5
    else
      Len := 0;
    if Len = K then Exit(True);
  end;
end;

/// <summary>
///   The start of the first definition of a run, which
///   <paramref name="APos"/> was taken for. Nothing in the file says
///   where the run of a unit begins, so every position is tried. The end
///   of the first definition is certain -- the second one starts there --
///   but its start is not:
///   <list type="bullet">
///     <item>the last bytes of the record in front of the run can follow
///       the grammar of a definition together with the first definition
///       itself (the start is then too early);</item>
///     <item>a walk from further in front can arrive inside the first
///       definition, whose last bytes then read as a definition of their
///       own (the start is then too late).</item>
///   </list>
///   Either reading ends where the first definition ends. Two things tell
///   the definition from such a reading: its size is one a type of its
///   tag can have (TRsmTypeDef.HasSizeOfItsTag), and it starts where a
///   record that registers a type number ends (EndsNumberRecord), the
///   record most units have in front of their definitions. Every position
///   from <paramref name="AFrom"/> on that starts a definition ending at
///   the same byte is weighed by these two; one that outweighs
///   <paramref name="APos"/> and every other is the start. Else
///   <paramref name="APos"/> stays: nothing better is known.
///   <paramref name="AFits"/> says whether the reading at the result has a
///   size of its tag. One that has none is no definition at all.
/// </summary>
function TRsmTypeDefWalker.SettleStart(APos, AFrom: NativeInt; out AFits: Boolean): NativeInt;
var
  Alt     : TRsmTypeDef;
  AltEnd  : NativeInt;
  Best    : Integer;
  BestFits: Boolean;
  BestPos : NativeInt;
  Def     : TRsmTypeDef;
  DefEnd  : NativeInt;
  Tag     : Byte;
  Unique  : Boolean;
  Weight  : Integer;

  function WeightOf(APosition: NativeInt; AHasSize: Boolean): Integer;
  begin
    Result := 0;
    if AHasSize then
      Inc(Result, 2);
    if EndsNumberRecord(APosition) then
      Inc(Result);
  end;

begin
  Result := APos;
  AFits := False;
  if not ReadDefinition(APos, Def, DefEnd) then Exit;
  AFits := Def.HasSizeOfItsTag;
  Best := WeightOf(APos, AFits);
  BestPos := APos;
  BestFits := AFits;
  Unique := True;
  if AFrom < 0 then
    AFrom := 0;
  for var Q: NativeInt := AFrom to DefEnd - 1 do
  begin
    if Q = APos then Continue;
    Tag := (FBuf + Q)^;
    if (Tag < TRsmTypeDefTag.FIRST) or (Tag > TRsmTypeDefTag.LAST) then Continue;
    if (not ReadDefinition(Q, Alt, AltEnd)) or (AltEnd <> DefEnd) then Continue;
    Weight := WeightOf(Q, Alt.HasSizeOfItsTag);
    if Weight > Best then
    begin
      Best := Weight;
      BestPos := Q;
      BestFits := Alt.HasSizeOfItsTag;
      Unique := True;
    end
    else if (Weight = Best) and (BestPos <> APos) then
      Unique := False;
  end;
  if Unique then
  begin
    Result := BestPos;
    AFits := BestFits;
  end;
end;

/// <summary>
///   Reads the size of the type whose definition stands at
///   <paramref name="APos"/>: the second number behind the tag. Nothing
///   behind it is read, so the answer costs the same for a class with a
///   thousand members as for a Byte.
/// </summary>
function TRsmTypeDefWalker.ReadSize(APos: NativeInt; out ASize: UInt64): Boolean;
begin
  ASize := 0;
  if (FBuf = nil) or (APos < 0) or (APos >= FLimit) then Exit(False);
  FP := APos;
  FOk := True;
  B;
  U;
  ASize := U;
  Result := FOk;
end;

/// <summary>
///   Reads the attribute record at <paramref name="APos"/> -- $9C, items,
///   $FF, as it stands behind a member, an argument, and behind the record
///   of a parameter or local of a routine -- and returns the position
///   behind it. False when no such record stands there or an item is not
///   one the grammar has (Trailer).
/// </summary>
function TRsmTypeDefWalker.ReadTrailer(APos: NativeInt; out AEnd: NativeInt): Boolean;
const
  TrailerTag = $9C;
begin
  AEnd := APos;
  if (FBuf = nil) or (APos < 0) or (APos >= FLimit) or ((FBuf + APos)^ <> TrailerTag) then Exit(False);
  FP := APos;
  FOk := True;
  Trailer(False);
  Result := FOk;
  if Result then
    AEnd := FP;
end;

/// <summary>
///   Reads the definition at <paramref name="APos"/> as ReadDefinition
///   does and returns the members of a class, record, object, helper or
///   interface in the order of the file. Empty for every other
///   definition.
/// </summary>
function TRsmTypeDefWalker.ReadMembers(APos: NativeInt; out ADef: TRsmTypeDef;
  out AMembers: TArray<TRsmTypeDefMember>): Boolean;
var
  EndPos: NativeInt;
begin
  AMembers := nil;
  FMemberCount := 0;
  FCollectMembers := True;
  try
    Result := ReadDefinition(APos, ADef, EndPos);
  finally
    FCollectMembers := False;
  end;
  if Result then
    AMembers := Copy(FMembers, 0, FMemberCount);
end;

/// <summary>
///   The name of a member ReadMembers returned; empty for a member without
///   one.
/// </summary>
function TRsmTypeDefWalker.MemberName(const AMember: TRsmTypeDefMember): String;
var
  Raw: RawByteString;
begin
  Result := '';
  if (AMember.NameLen = 0) or (FBuf = nil) or
     (NativeInt(AMember.NamePos) + NativeInt(AMember.NameLen) > FSz) then Exit;
  SetString(Raw, PAnsiChar(FBuf + AMember.NamePos), AMember.NameLen);
  Result := UTF8ToString(Raw);
end;

/// <summary>
///   Reads one of the records that stand between definitions, at
///   <paramref name="APos"/>: conditional text ($A0), the groups of a
///   record with a variant part ($A1 .. $A2), a generic annotation ($A5,
///   $A7, $A8), the pair of numbers behind a procedural type with default
///   values ($9A) or an export ($69). False when none of them stands
///   there.
/// </summary>
function TRsmTypeDefWalker.ReadFiller(APos: NativeInt; out AEnd: NativeInt): Boolean;
begin
  AEnd := APos;
  if (FBuf = nil) or (APos < 0) or (APos >= FLimit) then Exit(False);
  FP := APos;
  FOk := True;
  case Cur of
    $A0:
    begin
      Inc(FP, 2);
      Skip(U);
    end;
    $A1:
      Group(0);
    $A2, $A5:
      Inc(FP);
    $A7:
      GenericArgs;
    $A8:
    begin
      Inc(FP);
      U;
    end;
    $9A:
    begin
      Inc(FP);
      U;
      U;
    end;
    $69:
    begin
      Inc(FP);
      Name(False);
      U;
      U;
      U;
    end;
  else
    Fail;
  end;
  Result := FOk;
  if Result then
    AEnd := FP;
end;

/// <summary>
///   True when the code block of a unit starts at
///   <paramref name="APos"/>:
///   <code>
///   $6C &lt;length&gt; &lt;code and data&gt; $6D &lt;number&gt; $00 $00
///   </code>
///   The closing tag stands <c>length</c> bytes on. The two zero bytes
///   behind its number are part of the check: without them the letters
///   "l" and "m" of a long name pass for a block.
/// </summary>
function TRsmTypeDefWalker.IsCodeBlockAt(APos: NativeInt): Boolean;
var
  Len: UInt64;
begin
  Result := False;
  if (FBuf = nil) or (APos < 0) or (APos >= FLimit) or ((FBuf + APos)^ <> $6C) then Exit;
  FP := APos + 1;
  FOk := True;
  Len := U;
  if (not FOk) or (Len >= UInt64(FSz - FP)) or ((FBuf + FP + NativeInt(Len))^ <> $6D) then Exit;
  Inc(FP, NativeInt(Len) + 1);
  U;
  Result := FOk and (FP + 1 < FSz) and (PWord(FBuf + FP)^ = 0);
end;

{ TRsmTypeDefScanner }

constructor TRsmTypeDefScanner.Create(AUnitTypes: TRsmUnitTypes);
begin
  inherited Create;
  FUnitTypes := AUnitTypes;
  FWalker := TRsmTypeDefWalker.Create;
end;

destructor TRsmTypeDefScanner.Destroy;
begin
  FWalker.Free;
  inherited;
end;

procedure TRsmTypeDefScanner.Init(ABuf: PByte; ASz: NativeInt);
begin
  FBuf := ABuf;
  FSz := ASz;
  FWalker.Init(ABuf, ASz);
  FDefs := nil;
  FDefCount := 0;
  FOwnCount := 0;
  FJoinIdx := -1;
  FTail := nil;
  FTailCount := 0;
  FDead := nil;
  FDeadCount := 0;
  FStartsMoved := 0;
  FStartsRefused := 0;
  FUnitsByHint := 0;
  FUnitsByNames := 0;
  FUnitsFound := 0;
  FUnitsTried := 0;
end;

// The dead set holds the positions of the definitions of walks that broke
// on the grammar. A later walk that arrives at one of them would repeat
// the rest of that walk and break at the same byte, so it stops there. An
// open-addressing table of stream offsets; 0 marks a free slot.

procedure TRsmTypeDefScanner.ClearDead;
const
  SmallCapacity = 1024;
begin
  if (FDeadCount = 0) and (Length(FDead) > 0) then Exit;
  FDeadCount := 0;
  if Length(FDead) <> SmallCapacity then
  begin
    FDead := nil;
    SetLength(FDead, SmallCapacity);
  end
  else
    FillChar(FDead[0], Length(FDead) * SizeOf(UInt32), 0);
end;

function TRsmTypeDefScanner.IsDead(APos: UInt32): Boolean;
var
  Mask: Integer;
  Slot: Integer;
begin
  if FDeadCount = 0 then Exit(False);
  Mask := Length(FDead) - 1;
  Slot := Integer(((UInt64(APos) * 2654435761) shr 7) and UInt64(Mask));
  while FDead[Slot] <> 0 do
  begin
    if FDead[Slot] = APos then Exit(True);
    Slot := (Slot + 1) and Mask;
  end;
  Result := False;
end;

procedure TRsmTypeDefScanner.MarkDead(APos: UInt32);
var
  Mask: Integer;
  Old : TArray<UInt32>;
  Slot: Integer;
begin
  if APos = 0 then Exit;
  if (FDeadCount + 1) * 2 > Length(FDead) then
  begin
    Old := FDead;
    FDead := nil;
    SetLength(FDead, Length(Old) * 2);
    FDeadCount := 0;
    for var I: Integer := 0 to High(Old) do
      if Old[I] <> 0 then
        MarkDead(Old[I]);
  end;
  Mask := Length(FDead) - 1;
  Slot := Integer(((UInt64(APos) * 2654435761) shr 7) and UInt64(Mask));
  while FDead[Slot] <> 0 do
  begin
    if FDead[Slot] = APos then Exit;
    Slot := (Slot + 1) and Mask;
  end;
  FDead[Slot] := APos;
  Inc(FDeadCount);
end;

procedure TRsmTypeDefScanner.MarkWalkDead;
begin
  for var I: Integer := 0 to FOwnCount - 1 do
    MarkDead(FDefs[I].RecordPos);
end;

/// <summary>
///   The definition <paramref name="AIndex"/> of the current walk: one of
///   those the walk read itself (FDefs), or behind them one of the kept
///   walk it joined (FTail from FJoinIdx on). The joined part is never
///   copied: a unit with a long kept walk has a start that joins it at
///   every few bytes.
/// </summary>
function TRsmTypeDefScanner.DefAt(AIndex: Integer): PRsmTypeDef;
begin
  if AIndex < FOwnCount then
    Result := @FDefs[AIndex]
  else
    Result := @FTail[FJoinIdx + (AIndex - FOwnCount)];
end;

/// <summary>
///   Makes the current walk the kept one. Only called for a walk that is
///   longer than the kept one, so a joined part moves towards the end.
/// </summary>
procedure TRsmTypeDefScanner.KeepWalk;
var
  Rest: Integer;
begin
  Rest := FDefCount - FOwnCount;
  if FDefCount > Length(FTail) then
    SetLength(FTail, FDefCount * 2);
  if Rest > 0 then
    Move(FTail[FJoinIdx], FTail[FOwnCount], Rest * SizeOf(TRsmTypeDef));
  if FOwnCount > 0 then
    Move(FDefs[0], FTail[0], FOwnCount * SizeOf(TRsmTypeDef));
  FTailCount := FDefCount;
  FTailEnd := FWalkEnd;
end;

/// <summary>
///   Index in FTail of the definition at <paramref name="APos"/>, -1 when
///   the kept walk has none there. FTail is ordered by position.
/// </summary>
function TRsmTypeDefScanner.FindInTail(APos: UInt32): Integer;
var
  Hi, Lo, Mid: Integer;
begin
  Lo := 0;
  Hi := FTailCount;
  while Lo < Hi do
  begin
    Mid := Lo + (Hi - Lo) shr 1;
    if FTail[Mid].RecordPos < APos then
      Lo := Mid + 1
    else
      Hi := Mid;
  end;
  if (Lo < FTailCount) and (FTail[Lo].RecordPos = APos) then
    Result := Lo
  else
    Result := -1;
end;

/// <summary>
///   Walks from <paramref name="AStart"/> definition by definition into
///   FDefs. True when the walk arrives at the code block of the unit.
///   A walk that arrives at a definition of the kept walk (FTail) takes
///   the rest from there instead of reading it again (FJoinIdx, see
///   DefAt); FOwnCount is the number of definitions the walk read itself,
///   FDefCount the number of all its definitions.
/// </summary>
function TRsmTypeDefScanner.WalkRun(AStart: NativeInt): Boolean;
var
  Def    : TRsmTypeDef;
  Next   : NativeInt;
  P      : NativeInt;
  Tag    : Byte;
  TailIdx: Integer;
begin
  Result := False;
  FDefCount := 0;
  FOwnCount := 0;
  FJoinIdx := -1;
  P := AStart;
  while P < FWalker.Limit do
  begin
    Tag := (FBuf + P)^;
    if (Tag >= TRsmTypeDefTag.FIRST) and (Tag <= TRsmTypeDefTag.LAST) then
    begin
      if IsDead(UInt32(P)) then Exit;
      TailIdx := FindInTail(UInt32(P));
      if TailIdx >= 0 then
      begin
        FJoinIdx := TailIdx;
        Inc(FDefCount, FTailCount - TailIdx);
        FWalkEnd := FTailEnd;
        Exit(True);
      end;
      if not FWalker.ReadDefinition(P, Def, Next) then Exit;
      if FOwnCount = Length(FDefs) then
        SetLength(FDefs, FOwnCount * 2 + 256);
      FDefs[FOwnCount] := Def;
      Inc(FDefCount);
      Inc(FOwnCount);
      P := Next;
    end
    else if Tag = $6C then
    begin
      Result := FWalker.IsCodeBlockAt(P);
      if Result then
        FWalkEnd := P;
      Exit;
    end
    else if FWalker.ReadFiller(P, Next) then
      P := Next
    else
      Exit;
  end;
end;

/// <summary>
///   Whether the definitions of the current walk from index
///   <paramref name="ASkip"/> on are the types of the unit behind its
///   <paramref name="AImportCount"/> imports, in the order of the type
///   numbers. The unit must agree:
///   <list type="bullet">
///     <item>the members of a class, record or interface name the number
///       of their type;</item>
///     <item>an enumeration is its own base type, or a copy of an earlier
///       enumeration with the same first element;</item>
///     <item>no definition refers to a type number behind the last
///       one;</item>
///     <item>every type the unit registers by name in front of the run is
///       one of the definitions, and that definition names a
///       declaration.</item>
///   </list>
///   A run that none of this ties to its numbers is not accepted.
///   <paramref name="AExact"/> says that a definition names its own
///   number (the members of a type, an ordinal type that is its own
///   base): that fixes the numbering, where the registered names only
///   fail to contradict it.
/// </summary>
function TRsmTypeDefScanner.Validate(ASourceFileIdx: Integer; AImportCount: UInt32; ASkip: Integer;
  out AExact: Boolean): Boolean;
var
  Anchors : Integer;
  Base    : PRsmTypeDef;
  BaseIdx : Int64;
  Def     : PRsmTypeDef;
  Entry   : TRsmUnitTypeEntry;
  EntryEnd: Integer;
  EntryIdx: Integer;
  Exact   : Integer;
  Last    : UInt64;
  Number  : UInt32;
  RunStart: UInt32;
begin
  Result := False;
  AExact := False;
  if (ASkip < 0) or (ASkip >= FDefCount) then Exit;
  Last := UInt64(AImportCount) + UInt64(FDefCount - ASkip);
  if Last > High(UInt32) then Exit;
  RunStart := DefAt(ASkip).RecordPos;
  Anchors := 0;
  Exact := 0;
  for var I: Integer := ASkip to FDefCount - 1 do
  begin
    Def := DefAt(I);
    Number := AImportCount + UInt32(I - ASkip) + 1;
    if Def.OwnerClash or (Def.MaxRef > Last) then Exit;
    if Def.MemberOwner <> 0 then
    begin
      if Def.MemberOwner <> Number then Exit;
      Inc(Exact);
    end;
    if (Def.Tag = TRsmTypeDefTag.ENUMERATION) and (Def.FirstElement <> 0) then
    begin
      if Def.RefNumber = Number then
        Inc(Exact)
      else if Def.RefNumber > AImportCount then
      begin
        BaseIdx := Int64(Def.RefNumber) - Int64(AImportCount) - 1 + ASkip;
        if (BaseIdx < ASkip) or (BaseIdx >= I) then Exit;
        Base := DefAt(Integer(BaseIdx));
        if (Base.Tag <> TRsmTypeDefTag.ENUMERATION) or (Base.FirstElement <> Def.FirstElement) then Exit;
      end;
    end
    else if Def^.IsOrdinalRange and (Def.RefNumber = Number) then
      Inc(Exact);
  end;
  if FUnitTypes.TypeRange(ASourceFileIdx, EntryIdx, EntryEnd) then
    while EntryIdx < EntryEnd do
    begin
      Entry := FUnitTypes.TypeAt(EntryIdx);
      Inc(EntryIdx);
      if (Entry.Flags <> 0) or (Entry.Number <= AImportCount) or (Entry.RecordPos >= RunStart) or
         FUnitTypes.IsInternalName(Entry.RecordPos) then
        Continue;
      if Entry.Number > Last then Exit;
      Def := DefAt(Integer(Entry.Number - AImportCount) - 1 + ASkip);
      if (Def.Symbol = 0) and (Def.Tag <> TRsmTypeDefTag.GENERIC_INSTANCE) then Exit;
      Inc(Anchors);
    end;
  AExact := Exact > 0;
  Result := (Anchors > 0) or AExact;
end;

/// <summary>
///   The number of leading definitions of the walk that cannot belong to
///   the run, told by the last definition whose members name the type they
///   belong to: that name is the definition's own type number, which fixes
///   where the numbering starts. -1 when no definition of the walk has
///   such a member, or the number it names lies in front of the walk.
/// </summary>
function TRsmTypeDefScanner.ImpliedSkip(AImportCount: UInt32): Integer;
var
  Skip: Int64;
begin
  Result := -1;
  for var I: Integer := FDefCount - 1 downto 0 do
    if DefAt(I).MemberOwner <> 0 then
    begin
      Skip := Int64(I) - (Int64(DefAt(I).MemberOwner) - Int64(AImportCount) - 1);
      if (Skip >= 0) and (Skip <= I) then
        Result := Integer(Skip);
      Exit;
    end;
end;

/// <summary>
///   Tries every definition tag in [<paramref name="AFrom"/>,
///   <paramref name="ATo"/>) as the start of the run, in rising order, so
///   that the run is met at its first definition before any later one.
///   True when a walk is accepted; its definitions are then stored in the
///   unit's type table.
///
///   A walk in which a definition fixes the numbering (Validate) is taken
///   at once. One that only fits the names the unit registers is weak
///   evidence -- a few bytes of a long name pass for a definition and a
///   code block, and one registered name is quickly matched. Such a walk
///   is kept and the search goes on; it is taken only when no walk with a
///   fixed numbering turns up, the longest of them, and never with
///   <paramref name="AExactOnly"/>.
///
///   Two memories keep the tries linear:
///   <list type="bullet">
///     <item>a walk that breaks on the grammar breaks again from each of
///       its definitions, so their positions are not tried and end every
///       walk that arrives there (the dead set);</item>
///     <item>a walk that arrives at the code block but is not the run is
///       kept (FTail). A later walk that joins it takes the rest from it,
///       and a start on one of its definitions is no new walk at
///       all.</item>
///   </list>
///   Such a kept walk must not end later walks: it may have read across
///   the first definition of the run and joined the run behind it. But
///   behind the code block it arrived at there is nothing to try.
/// </summary>
function TRsmTypeDefScanner.ScanRange(ASourceFileIdx: Integer; AFrom, ATo: NativeInt; AImportCount: UInt32;
  AExactOnly: Boolean): Boolean;
var
  ByNames  : TArray<UInt32>;
  ByNamesMoved: Boolean;
  Candidate: NativeInt;
  Exact    : Boolean;
  Fits     : Boolean;
  Implied  : Integer;
  MaxSkip  : Integer;
  Positions: TArray<UInt32>;
  Skip     : Integer;
  Start    : NativeInt;
  Tag      : Byte;
begin
  Result := False;
  ByNames := nil;
  ByNamesMoved := False;
  FStartMoved := False;
  Candidate := AFrom;
  while Candidate < ATo do
  begin
    if (FCodeBlock >= 0) and (Candidate >= FCodeBlock) then Break;
    Tag := (FBuf + Candidate)^;
    if (Tag >= TRsmTypeDefTag.FIRST) and (Tag <= TRsmTypeDefTag.LAST) and
       not IsDead(UInt32(Candidate)) then
    begin
      if not WalkRun(Candidate) then
      begin
        if FOwnCount >= 2 then
          MarkWalkDead;
      end
      else if FOwnCount > 0 then
      begin
        if FDefCount >= MinDefsForBound then
          FCodeBlock := FWalkEnd;
        // The walk may have started in front of the run and joined it.
        // Where a member names its type the start of the numbering is
        // known (ImpliedSkip); else the first few definitions are tried
        // as not belonging to the run.
        MaxSkip := FDefCount - 1;
        if MaxSkip > MaxLeadingDefs then
          MaxSkip := MaxLeadingDefs;
        Implied := ImpliedSkip(AImportCount);
        for var Attempt: Integer := -1 to MaxSkip do
        begin
          if Attempt < 0 then
            Skip := Implied
          else
            Skip := Attempt;
          if (Skip < 0) or ((Attempt >= 0) and (Skip = Implied)) then Continue;
          if not Validate(ASourceFileIdx, AImportCount, Skip, Exact) then Continue;
          if (not Exact) and (AExactOnly or (FDefCount - Skip <= Length(ByNames))) then Continue;
          // The first definition is the only one whose start no definition
          // in front of it fixes; the walk may have reached it from the
          // bytes of whatever stands in front of the run. A reading with a
          // size its tag cannot have is no definition, and the run does
          // not start with it: the numbering would be off by one.
          Start := FWalker.SettleStart(DefAt(Skip).RecordPos, DefAt(0).RecordPos, Fits);
          if not Fits then
          begin
            FStartRefused := True;
            Continue;
          end;
          SetLength(Positions, FDefCount - Skip);
          for var I: Integer := Skip to FDefCount - 1 do
            Positions[I - Skip] := DefAt(I).RecordPos;
          Positions[0] := UInt32(Start);
          FStartMoved := Start <> NativeInt(DefAt(Skip).RecordPos);
          if Exact then
          begin
            FUnitTypes.SetTypeDefs(ASourceFileIdx, AImportCount + 1, Positions);
            Exit(True);
          end;
          ByNames := Positions;
          ByNamesMoved := FStartMoved;
          Positions := nil;
        end;
        if FDefCount > FTailCount then
          KeepWalk;
      end;
    end;
    Inc(Candidate);
  end;
  FStartMoved := False;
  if ByNames <> nil then
  begin
    FUnitTypes.SetTypeDefs(ASourceFileIdx, AImportCount + 1, ByNames);
    FStartMoved := ByNamesMoved;
    Inc(FUnitsByNames);
    Result := True;
  end;
end;

/// <summary>
///   Finds the run of type definitions of the unit
///   <paramref name="ASourceFileIdx"/>, whose records lie in
///   [<paramref name="AStart"/>, <paramref name="AEnd"/>) and which
///   imports <paramref name="AImportCount"/> types, and hands the
///   positions of the definitions to the per-unit type table. False when
///   no walk is the run.
///
///   The run stands behind the routines of the unit, so the first record
///   that announces "no routine" ($9E with the number -1) is in front of
///   it. <paramref name="AHint"/> is a position the caller knows to lie
///   in front of the run and close to it -- the record of the unit's last
///   routine -- or a negative number for none. From the hint only a walk
///   whose numbering is fixed is taken: a hint that lies inside the run
///   would else pass a later part of the run off as the whole. Without
///   such a walk the unit is tried from its first "no routine" record.
/// </summary>
function TRsmTypeDefScanner.ScanUnit(ASourceFileIdx: Integer; AStart, AEnd: NativeInt;
  AImportCount: UInt32; AHint: NativeInt): Boolean;
var
  First: NativeInt;
begin
  Result := False;
  if (FBuf = nil) or (AStart < 0) or (AEnd > FSz) or (AStart >= AEnd) then Exit;
  Inc(FUnitsTried);
  if AEnd > FSz - TailGuard then
    AEnd := FSz - TailGuard;
  First := AStart;
  while (First + 1 < AEnd) and (PWord(FBuf + First)^ <> $FE9E) do
    Inc(First);
  Inc(First, 2);
  if First >= AEnd then Exit;
  FWalker.Limit := AEnd;
  ClearDead;
  FTailCount := 0;
  FCodeBlock := -1;
  FStartRefused := False;
  if (AHint > First) and (AHint < AEnd) then
  begin
    Result := ScanRange(ASourceFileIdx, AHint, AEnd, AImportCount, True);
    if Result then
      Inc(FUnitsByHint)
    else
      // A walk the hint pass kept may be the run after all; the pass
      // from the front must be free to take it.
      FTailCount := 0;
  end;
  if not Result then
    Result := ScanRange(ASourceFileIdx, First, AEnd, AImportCount, False);
  if Result then
  begin
    Inc(FUnitsFound);
    if FStartMoved then
      Inc(FStartsMoved);
    if FStartRefused then
      Inc(FStartsRefused);
  end;
  FWalker.Limit := FSz - TailGuard;
end;

end.
