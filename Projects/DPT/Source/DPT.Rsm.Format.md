# RSM (CSH7) Symbol Container — Format Reference

This document describes the on-disk layout of the **RSM** symbol container
emitted by the Delphi linker under the `-VR` switch, as understood by the
`DPT.Rsm.*` units. It is reverse-engineered from real binaries (the
`DebugTarget` test fixture plus the much larger `TFW.rsm` corpus) — there
is no official specification.

The source of truth is the Pascal code in
[Projects/DPT/Source/](.). Where a comment in the code disagrees with what
the code actually does, the **code wins**. Sections marked with
`UNCERTAIN` or `GAP` flag shapes that are only partially understood or
known to be missing.

---

## 1. High-level picture

* **File extension**: `.rsm`, sitting next to the `.exe` / `.dll` it
  describes (e.g. `MyApp.exe` + `MyApp.rsm`). Produced by the Delphi
  linker option `-V -VR`.
* **Signature**: the first 4 bytes are the little-endian DWORD
  `$37485343`, i.e. the ASCII string `CSH7`. Anything else makes
  `TRsmScanner.LoadFromBuffer` early-exit without populating any
  collection. See [`TRsmTag.SigCSH7`](DPT.Rsm.Model.pas) and
  [`TRsmScanner.LoadFromBytes`](DPT.Rsm.Scanner.pas).
* **Not BER / ASN.1**: despite carrying tagged records, RSM has **no
  Tag-Length-Value framing**. There is no length octet after the tag;
  the body length is encoded structurally (per-tag fixed shapes,
  content-discriminated body variants, LSB-as-continuation tricks, and
  explicit sentinel bytes such as `$63 SCOPE_END`). The scanner is a
  tolerant byte-walker that single-byte-advances on shape mismatch and
  relies on tight anchor patterns to keep false positives low.
* **Two complementary "formats"** sitting in the same byte stream:
  * **Format B** (offset-only) — fields emitted right after their
    parent record name (`$0E ... $02 NameLen ...`). Decoded by
    `TRsmStructDiscoverer.ScanFieldsForwardFromRecordName` /
    `ScanFieldsBackwardFromClassName`.
  * **Format A** (named, typed) — `$2A` type-registry entries plus
    `$2C` field records that join each field to its declaring type and
    parent record. Decoded by `TRsmFormatALinker.LinkFieldsFromFormatA`.
  Both encodings cover overlapping but not identical information; the
  reader runs Format-B first (during the scanner's struct-discovery
  phase) and Format-A as a post-process to fill in member type ids and
  prune over-collected members.
* **Endianness**: little-endian throughout for multi-byte integers.
* **String encoding**: ANSI (`TEncoding.ANSI.GetString`), see
  [DPT.Rsm.BufferIO.pas `RsmReadIdentifier`](DPT.Rsm.BufferIO.pas).

The scanner walks the stream byte-by-byte from offset 0, dispatching on
the tag byte:

```
while P + 2 < Sz do
  case Buf[P] of
    $28: HandleProcRecord(P);            // proc
    $21, $22: HandleParamRecord(P);      // parameter (in proc)
    $20: HandleLocalRecord(P)            // local (in proc)
         or HandleModuleGlobalLocalTagRecord(P); // unit-level variable (out of proc)
    $27: HandleGlobalPrimRecord(P);      // initialised unit-level variable
    $25: HandleEnumConstantRecord(P);    // enum constant
    $03: HandleEnumDefRecord(P);         // enum type def
    $2A: HandleTypeRegistryRecord(P);    // type registry
    $63: SCOPE_END
  end;
  // single-byte fallback advance on miss
  Inc(P);
```

After the symbol-stream walk completes, the scanner runs
`TRsmStructDiscoverer.Run` (class / record discovery, Format-B field
walks) and the reader's post-process passes
(`TRsmFormatALinker.Run` → `TRsmClassParentDeriver.Run` →
`TRsmCrossUnitParentResolver.Run` → `TRsmPropertyLinker.Run`).

---

## 2. Common primitives

### Length-prefixed identifier

Most record names use the same shape:

```
<NameLen: u8>  <name-bytes>
```

`NameLen` is rejected outside `[1, 64]` by default. Each name byte must
be one of `A-Z`, `a-z`, `0-9`, `_`, `.`, `$`, `<`, `>`, `,`, `@`. The
dotted / generic / `@`-prefixed punctuation accepts identifiers such as
`TFormMain.Create`, `TList<TFoo>.Add`, `@MyName`,
`TFormMain.Create$ActRec`. See `RsmIsPrintableAscii` and
`RsmReadIdentifier` in [DPT.Rsm.BufferIO.pas](DPT.Rsm.BufferIO.pas).

The cap of 64 is **not a property of the format** — the length prefix is
one byte and the linker writes longer names. It is a false-positive
filter for records that have no other structural anchor.
`RsmReadIdentifier` has an overload with a caller-chosen cap for records
that validate the bytes behind the name themselves; the `$28` proc
record has its own reader (`RsmReadRoutineName`), which allows up to 255
bytes and the extra characters a routine name may hold (§4.1). Some
record variants impose narrower limits (e.g. `$27` global-prim caps
`NameLen` at 40); the per-record sections below give exact bounds.

### Prefix varint

The emitter's general-purpose integer. The number of trailing 1-bits in
the first byte is the number of extra bytes; the value is the
little-endian integer over all bytes, shifted right by that count plus
one:

| First byte          | Bytes | Value bits | Value                     |
|---------------------|-------|------------|---------------------------|
| `xxxxxxx0`          | 1     | 7          | `b0 >> 1`                 |
| `xxxxxx01`          | 2     | 14         | `LE16 >> 2`               |
| `xxxxx011`          | 3     | 21         | `LE24 >> 3`               |
| `xxxx0111`          | 4     | 28         | `LE32 >> 4`               |
| `00001111` (`$0F`)  | 5     | 32         | the next four bytes, raw  |
| `11111111` (`$FF`)  | 9     | 64         | the next eight bytes, raw |

The nine-byte form stands where a value needs more than 32 bits — the
bounds of a 64-bit range among the type definitions (§4.21). Only the
reader of the type definitions ([DPT.Rsm.TypeDefs.pas](DPT.Rsm.TypeDefs.pas),
`TRsmTypeDefWalker.U` / `S`) takes it; the two readers below end at
`$0F`.

Two flavours share the length prefix
([DPT.Rsm.BufferIO.pas](DPT.Rsm.BufferIO.pas)):

* `RsmReadVarInt` — **signed**: the shift is arithmetic, the sign comes
  from the top bit of the last byte. Constant values, sizes, frame
  offsets. Samples from the value bytes of proc-local integer constants
  (dcc32 37.0): `1E` = 15, `7E` = 63, `01 01` = 64, `FD 7F` = 8191,
  `03 00 01` = 8192, `07 00 00 01` = 1048576, `0F FF FF FF 7F` = MaxInt,
  `FE` = −1, `80` = −64, `FD FE` = −65, `03 CB F3` = −100000.
* `RsmReadVarUInt` — **unsigned**: no sign extension. Code addresses,
  which are written with the fewest bytes that hold the magnitude:
  `83 B8 A5` = `$14B710` (the signed reading would be negative),
  `07 D5 DB 04` = `$4DBD50`.

Pinned by `Test.DPT.Issue21.TestVarIntDecodesCapturedSamples` and
`…TestVarUIntDecodesCapturedAddressSlots`.

Several encodings that this document describes separately are this one
primitive seen at a single width:

* the proc address forms of §4.1 — Win32 "`(VA shl 4) or $07`" is the
  4-byte form, the Win64 "21-bit packed" form the 3-byte one;
* "LSB-as-continuation" (below) — the 1-byte / 2-byte forms;
  `(W - 1) div 4` is `W >> 2` for an odd `W`;
* the "2-byte RSM type id" (next section) — see the note there.

The proc address slot, the `$25` constant record (§4.6.1), the proc-name
cap and every parameter / local / unit-level variable record (§4.2,
§4.4, §4.5) are read with the varint readers.

### 2-byte RSM type id

Most type references are 2 bytes wide (`Lo Hi`, LE). The **high byte**
acts as a kind discriminator:

| Hi byte | Meaning                                                          |
|---------|------------------------------------------------------------------|
| `$2E`   | Program-local enum primary id (e.g. `TLightStatus`)              |
| `$2F`   | Some Win64 set-types and structured ids                          |
| `$1E`   | Scope-local enum **alias** (per-(unit,type) ids for same-compilation cross-unit enums) |
| `$04`   | Observed as a cross-unit RTL primary (e.g. `$0441` `TThreadPriority`) |
| `$00`   | Same-compilation shared **secondary** (e.g. `$0002` collides across sibling enums) |
| other   | Plain primitive byte (Integer, string, Int64, ShortString, ...) is encoded as a **single byte** with whatever follows being the next field |

The parameter, local and unit-variable handlers of the scanner used to
decide between a 1-byte and a 2-byte id by this byte; they read the id
as the varint it is now (§4.2 "Sub-record grammar"), and so does the
`$25` constant handler (§4.6.1). The last two consumers that tested for
`$1E` are removed (§5.3).

> **The width is the varint's, not a kind marker, and the number is a
> per-unit type index.** A 2-byte id `Lo Hi` with an odd `Lo` is the
> 2-byte prefix varint of the number `(Hi shl 8 or Lo) >> 2`; `$2E` /
> `$2F` as the hi byte just means that number lies in `$B80..$BFF`. The
> number counts through the **type imports of the unit the record sits
> in** (1 = the unit's first imported type) and continues with the
> unit's own types — decoded in §4.17 "Type index". `Integer` is `02` in
> DebugTarget.dpr because it is that program's first import, and `04` in
> DebugTarget.Issue21, which imports `TObject` first; DebugTarget.dpr
> imports about 2900 types, which is why its own types land in
> `$B80..$BFF`. In the small unit `DebugTarget.Issue21` a class is **one
> byte** wide: `Self` of `TI21Window.Arrange` has type `$32` (Win32) /
> `$36` (Win64), while `Self` of `TDerived.TouchSelf` in DebugTarget.dpr
> has `21 2E`. The hi-byte table above therefore describes where
> DebugTarget.dpr's and TFW's own types happen to land, which depends on
> nothing but how many types the program imports: while the fixture unit
> DebugTarget.SubRecords declared its 200 padding types in its
> interface, the program imported them, `TInner` moved from `$2Exx` to
> `71 31`, and every gate and pin test then keyed on `$2E` failed
> (§4.20).

The well-known compiler-built-in primitive ids — `Integer = $03FD`,
`Word = $0415`, `Double = $041D`, etc. — are documented as a comment on
`TRsmClassMember.PrimitiveTypeId` in
[DPT.Rsm.Model.pas](DPT.Rsm.Model.pas).

### LSB-as-continuation encoding

(The 1- and 2-byte forms of the prefix varint above, described here as
the handlers that predate it implement them.)

Several fields use the LSB of the first byte as a "wide encoding" flag:
when the LSB is 0 the field is a single signed byte; when it is 1 a
following byte extends it into a 16-bit word and the recovered value is
`(W - 1) div 2` (for ordinals) or `(W - 1) div 4` (for BPRel offsets and
some sparse ordinals). This shows up in:

* [`TRsmScanner.HandleEnumConstantRecord`](DPT.Rsm.Scanner.pas) sparse-ordinal form

(The frame offset of a local was the other user; `HandleLocalRecord`
reads it with the varint reader now, §4.4.)

---

## 3. Record taxonomy

Tag constants live in [`TRsmTag`](DPT.Rsm.Model.pas).

| Tag    | Name                | Purpose                                                                                                 |
|--------|---------------------|---------------------------------------------------------------------------------------------------------|
| `$03`  | `ENUM_DEF_TAG`      | Authoritative enum type definition: ordered element list + owning unit name                             |
| `$0E`  | `RECORD_SENTINEL`   | Marker preceding every record-type name in the type stream (no sentinel for classes)                    |
| `$20`  | `LOCAL_TAG`         | Local of a routine (inside a proc scope) **or** uninitialised unit-level variable — told apart by the record's location, §4.4 |
| `$21`  | `REGVAR_TAG`        | Value parameter, wherever it is passed (register, home slot, stack); the constant's name is historical — §4.2 |
| `$22`  | `PARAM_TAG`         | `var` / `out` / open-array parameter — same body, same handler as `$21` (§4.2)                           |
| `$25`  | `ENUM_CONST_TAG`    | One true constant of a unit; an enum element is an ordinal constant whose type is an enumeration. Forms `$0A` and `$8A` (with link token) — §4.6 |
| `$27`  | `GLOBAL_PRIM_TAG`   | Initialised unit-level variable or typed constant, of any type — same body as `$20` (§4.5)              |
| `$28`  | `PROC_TAG`          | Procedure / method: definition (address, code size, signature) or reference; validated by its payload header |
| `$2A`  | `TYPE_REGISTRY_TAG` | Type-registry entry — a type's name, link token and number in its unit (per-unit table, §4.20); the file-wide readers still take a 2-byte "primary id" from it (§4.8, §6.63) |
| `$2C`  | (Format-A field)    | Named field record carrying the field's type and parent record id                                       |
| `$31`  | `PROPERTY_TAG`      | Property declaration (read-source target); sits in the same Format-A block as the class's $2C records  |
| `$43`  | `ENUM_TYPE_DEF_TAG` | Enumeration definition among a unit's type definitions: value range, storage size, scoped flag. No name of its own; collected as a candidate and confirmed by the unit's constants — §4.20 |
| `$40` .. `$5B` | (`TRsmTypeDefTag`) | The type definitions of a unit: one record per own type, in the order of the type numbers, in front of the unit's code block. Read by a phase of their own, not by the dispatcher — §4.21 |
| `$63`  | `SCOPE_END`         | Closes the current proc scope (only effective after at least one local-shaped record has been seen)     |
| `$64`  | `UNIT_USE_INTRO`    | Opens a cross-unit symbol-import segment (`$64 NL UnitName $00 $00 $00`); see §4.17                     |
| `$65`  | `USED_UNIT_LIST`    | Opens a used-unit list. Follows the program/package main file's `$70` `.dpr`/`.dpk` introducer in place of `$64`; accepting it anchors the program module's procs to the program unit — see §4.18 |
| `$66`  | `UNIT_USE_TYPE`     | Imported type reference inside a `$64` segment (`$66 NL TypeName <token: u32 LE>` — an opaque linker token, not an RVA; see §4.17)             |
| `$67`  | `UNIT_USE_SYMBOL`   | Imported symbol reference inside a `$64` segment (`$67 NL SymbolName <token: u32 LE>` — the §4.6.2 linker-token family; see §4.17)         |
| `$70`  | `UNIT_USE_FILE`     | Source-file record (`$70 NL FileName <token: u32 LE>`); the **introducer** of a unit's uses block (`$64` for an imported `.pas`/`.inc`, `$65` for the program's full-path `.dpr`/`.dpk`), decoded into the `SourceFiles` table and used as the proc → declaring-unit anchor — see §4.17 / §4.18 |

`$28 PROC_TAG`, `$25`, `$03`, `$2A`, `$2C`, `$31`, `$43` and the `$64`
unit-use family are valid both inside and outside a proc scope —
the structural anchors on each handler are tight enough that the
scope state isn't needed to disambiguate. `$21` and `$22` are only read
inside a proc scope (`FScanInProc`); `$20` goes to `HandleLocalRecord`
inside one and to `HandleModuleGlobalLocalTagRecord` outside; `$27` is
read in either state. A fourth sub-record tag, `$23` (the hidden result
parameter), has no constant and no handler (§6.54).

The dispatcher uses **single-byte fallback advance** on shape mismatch:
when a handler rejects a candidate record (`Result := False`), the
outer loop simply `Inc(P)` and re-dispatches the next byte. There is no
indication of "record length" outside the per-tag shape rules, so this
fallback is the only mechanism that lets the parser recover from
incidental tag-byte collisions in arbitrary binary data such as proc
address payloads.

---

## 4. Per-record encoding

### 4.1 `$28` PROC_TAG — procedure / method record

```
$28  <NameLen: u8>  <Name>  <header: 3 or 4 bytes>  [<token: 4 bytes>]
     [<address: varuint>  <code size: varint>]  <tail>  <sub-records ...>
```

`NameLen` ∈ `[1, 255]` — the full range of the length byte, read by
[`RsmReadRoutineName`](DPT.Rsm.BufferIO.pas) (called from
[`TRsmScanner.HandleProcRecord`](DPT.Rsm.Scanner.pas) behind the
payload-header gate). Besides the identifier alphabet (§2), a routine
name may hold:

* **braces `{` `}`** — a routine of an instance of a generic type starts
  with the declaring unit of the generic type in braces:
  `{DebugTarget.GenericInstances}TGiBox<System.Byte>.GiCount`,
  `{System.Generics.Collections}TList<System.Integer>.Add`;
* **a backtick `` ` ``** — a routine of the uninstantiated generic type,
  named by its parameter count: `TList`1.Pack`;
* **an ampersand `&`** — an operator routine: `TGiPoint.&op_Addition`,
  `TTextFormatFlags.&op_Implicit` (closes §6.74);
* **parentheses `(` `)`** — a type argument declared local to a routine
  carries that routine's parameter list in the instantiated name.

Plain methods are stored as `Class.Method` **without** the unit, `@`-aliased
RTL routines with a leading `@`, closures with the `$ActRec` suffix, a
nested routine under its **bare** name, and overloads under one shared
name. The name therefore does not identify a routine (see
"Duplicate-name handling" below). For a routine of a generic instance
(`{Unit}Type<Arguments>.Routine`), `HandleProcRecord` also registers the
name **without** the leading `{Unit}` in `FProcByName` when no routine
owns that key yet. Pinned by
`Test.DPT.Rsm.GenericInstances.TestRoutinesOfInstancesAndOperators32/64`,
`…TestRoutineNamesMatchMap32/64` (every addressed routine whose name
contains one of the six characters matches the `.map` at offset 0),
`…TestGenericMethodLive32/64` (`RsmOnly` twins included) and
`…TestOperatorLive32/64` (`RsmOnly` twins included); on TFW by
`TestTfwTypeIndexConsumers` (`TTextFormatFlags.&op_Implicit` is
registered and claims its local constant) and by
`TestTfwRoutineNamesMatchMap`, the same comparison with the `.map`.

Measured (`AuditRoutineNames`), routines with an address whose name
holds one of the six characters, and how many of them the `.map` does
not list at that address under that name:

| File | Routines | Not in the `.map` | brace | backtick | ampersand | parenthesis |
|---|---|---|---|---|---|---|
| DebugTarget Win32 | 2,247 | 0 | 2,198 | 42 | 49 | 0 |
| DebugTarget Win64 | 2,334 | 0 | 2,285 | 42 | 49 | 0 |
| TFW Win32 | 179,419 | 0 | 178,954 | 690 | 1,013 | 270 |
| TFW Win64 | 181,572 | 0 | 181,107 | 694 | 1,013 | 270 |

With the references that have no address, TFW Win32 went from 233,728
routines to 544,127 and from 973,614 parameters and locals to
1,986,022. A name with parentheses is that of a type argument local to
a routine, written with the routine's parameter list:
`{System.TypInfo}TPropSet<System.TypInfo.GetDynArrayProp(System.TObject,System.TypInfo.PPropInfo).TDynamicArray>.GetProc`;
the fixture has such routines as references without an address only.

The length used to be capped at 64 like every other identifier (§2).
That silently dropped each routine whose qualified name is longer — the
record was walked byte by byte and never registered, and a PC inside the
routine was attributed to the *preceding* registered routine (issue #21).
Pinned by `Test.DPT.Issue21.TestLongQualifiedProcNameIsRegistered32/64`
on a 103-character `Class.Method` name. Names beyond 255 characters
cannot be written with a one-byte length; how the linker stores those is
unknown (§6.50).

#### Payload header — the record's structural anchor

[`TRsmScanner.IsProcPayloadHeaderAt`](DPT.Rsm.Scanner.pas) validates the
bytes behind the name *before* the name itself. The payload opens with a
flags byte whose bits 1..4 are clear:

| Flag bit | Meaning                                                                      |
|----------|------------------------------------------------------------------------------|
| `$80`    | a 4-byte opaque token follows the header (same family as §4.6.2's token)     |
| `$40`, `$20` | the record has an address slot                                           |
| `$01`    | nested routine; the header is 4 bytes `<flags> $02 $10 $00` instead of 3     |

followed by `$00`, `$10` or `$80` when bit 0 is clear, or by `$02 $10`
when bit 0 is set. Header forms seen in the corpora:

| Header                         | Record                                                        | Address slot at |
|--------------------------------|---------------------------------------------------------------|-----------------|
| `$20 <b1> <b2>`                | definition                                                    | payload+3       |
| `$A0 <b1> $00 <token>`         | definition with token (the usual form in large binaries)      | payload+7       |
| `$41 $02 $10 $00`              | nested routine                                                | payload+4       |
| `$60 …`, `$E0 … <token>`       | Win64 only; like `$20` / `$A0`                                | +3 / +7         |
| `$40 …`, `$C0 … <token>`       | Win64 only; the slot is present but holds 0 (§6.51)           | +3 / +7 (empty) |
| `$01 $02 $10 $00 $00`          | nested routine without an address                             | —               |
| `$80 $00 $00 <token>`, `$80 $80 $00 <token>` | **external reference** (§6.7 closure): the routine is defined in another unit; the record re-emits its parameters (`$21` / `$22` sub-records, `$63`) but no address. 43,330 occurrences in TFW vs 155,649 `$A0` | — |
| `$00 …`                        | **cross reference** (§6.7 closure): like `$80` without the token. 2,802 occurrences in TFW | — |

Everything else is not a proc record. Before the anchor existed, any
`$28 <len> <printable run>` was accepted, which registered phantom procs
from text, parameter-name tables and x64 code bytes — and, worse, could
**swallow a real record**. The reported case of issue #21, captured from a
dcc32 37.0 compile with the reporter's identifiers:

```
... 9C 11 5D 28 65 28 FF 6B 9E 65 28 | 28 31 'TfrmEdycjiObiektuDomyslne.UporzadkujKontrolkiWewn' 20 00 00 ...
                                  ^^   ^^ ^^
       last byte of the preceding     |  NameLen 49 = '1', printable
       routine's scope trailer        real PROC tag = "NameLen 40"
```

The stray `$28` (the last byte of a symbol-index varint in the nested
routine's scope trailer, §4.10) followed by the real record's tag `$28`
(read as a length of 40) and its length byte `$31` (read as the first
name character `'1'`) formed a well-shaped 40-character "proc". The
scanner registered it and advanced past the real record's tag, so the
method `TfrmEdycjiObiektuDomyslne.UporzadkujKontrolkiWewn` was never
registered and a PC inside it resolved to the nested routine in front of
it. With the anchor the phantom is rejected (its "payload" starts with
name characters), the walk advances one byte, and the real record is
found. Pinned by
`Test.DPT.Issue21.TestProcRecordBehindStray28ByteIsRegistered` on the 167
captured bytes, with leakage guards (exactly the two real procs, each
with exactly its own locals).

#### Address slot

[`TRsmScanner.DecodeProcAddrPayload`](DPT.Rsm.Scanner.pas) reads the slot
as **one unsigned prefix varint** (§2, "Prefix varint";
`RsmReadVarUInt`):

| Platform | Slot value                              | `SegmentOffset` =  | Width                                   |
|----------|-----------------------------------------|--------------------|-----------------------------------------|
| Win32    | virtual address, image base included    | value − `$401000`  | always 4 bytes (`$401000` needs 23 bits) |
| Win64    | RVA                                     | value − `$1000`    | 3 bytes below 2 MB, 4 bytes above       |

Samples: `07 D5 DB 04` → `$4DBD50` (Win32 `TI21Derived.SetBounds`, .map
`0001:000DAD50`); `83 B8 A5` → `$14B710` (Win64 first `I21Scale` overload,
.map `0001:0014A710`). The result must lie in `(0, $10000000)`. The
bitness comes from `TRsmScanner.Is64Bit`, set in `LoadFromFile` from the
.exe's PE header; when the scanner is fed through `LoadFromBytes` /
`LoadFromBuffer` the flag keeps its previous value, and a slot shorter
than 4 bytes is then taken for an RVA (a Win32 address never fits one).

Earlier revisions of this document described the same bytes as three
unrelated encodings — the Win32 "DWORD `(VA shl 4) or $07`" (the 4-byte
varint), the Win64 "21-bit packed form, `(byte0 and $7F) = $03`" (the
3-byte varint) and the Win64 "`$A0` variant A / B" (4- and 3-byte
varints again; §6.2 / §6.7 closures) — and decoded them with three
hand-written routines. The one for the Win64 `$20` form additionally
demanded the byte run `04 ?? ?? 2E` behind the slot (§6.17 / §6.22),
which only part of the records carry: `I21Scale`'s
`20 00 00 83 B8 A5 44 04 09 20 04 00 …` has no `$2E` there. Such
routines came out with `SegmentOffset = 0` and were given an address
only by the consumer's .map **name** patch
(`TDebugger.PatchRsmProcAddressesFromMap`), which cannot tell two
routines of one name apart. The `$60` / `$E0` forms and the Win64 `$41`
form were not decoded at all.

Verification against the sibling `.map` (every record with an address
slot; "match" = a .map public of that name starts at the decoded
offset):

| Corpus                       | Match   | Other | The others                                              |
|------------------------------|---------|-------|---------------------------------------------------------|
| DebugTarget Win32            | 3,660   | 28    | records named after a unit (`System`, `SysInit`, the program) — the .map lists that code under another name |
| DebugTarget Win64            | 3,779   | 38    | the `$40` / `$C0` forms with an empty slot (§6.51)       |
| Test.Lib (Win32, 261 MB .rsm) | 121,982 | 767   | unit-named records, as above                            |

Pinned by `Test.DPT.Issue21.TestProcAddressesMatchMap32/64` (expected
addresses taken from the .map line table: plain routine, method, both
same-named nested routines, both overloads, the long-named method) and
`…TestVarUIntDecodesCapturedAddressSlots`.

Verified on TFW.Win64 by
[Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwWin64ProcAddressDecodesAboveCap](../Test/Test.DPT.Rsm.Taifun.pas):
`TFormMain.Create` payload `A0 00 00 F4 A2 28 8C 07 05 E1 7B` -- header
`A0 00 00`, token `F4 A2 28 8C`, slot `07 05 E1 7B` = `$07BE1050`,
`-$1000 = $07BE0050`, which matches the .map entry
`0001:07BE0050 Tfw.Main.Form.TFormMain.Create` byte-exactly. The
three other pinned probes (`TFormMain.AfterMenuRebuild`,
`TFormVBh.Create`, `TFormVBh.CreateGsVBhBridge`) cover the same
window; together they pin the [~94 MB, ~129 MB] RVA range that the
historical 21-bit decoder mishandled.

A 4-byte slot holds 28 bits (256 MB); beyond that the varint has the
5-byte `$0F` form. No corpus reaches that size, so the 5-byte address
slot is unobserved.

#### Code size and tail

Right behind the address slot follows the routine's **code size** as a
prefix varint: `AC` → 86 for Win64 `I21Depth` (`0001:0014A780`, whose
`ret` is the 86th byte), `9E` → 79 for Win32 `TI21Derived.SetBounds` (the
80-byte slot to the next routine minus one alignment `nop`). The scanner
does not consume it; proc extents are still estimated from the distance
to the next recorded routine (§6.49).

The bytes between the code size and the first sub-record are a short
signature block. Read as varints they are, in every sample looked at,

```
<$02 on Win32 | $04 on Win64>  <attributes: varint>  <result type: varint>  <owner class: varint | $00>  [<$9E | $B6> <varint>]
```

* *attributes* — `$10` plain procedure, `$98` / `$88` instance method,
  bit `$04` set for functions (`$04`, `$14`, `$9C`), wider values for
  constructors (`31 03`) and overloads (`09 20`, `13 40 02`);
* *result type* — the type index of the result (`02` / `04` = Integer,
  `06` = Boolean in the units sampled); procedures carry one fixed index
  per unit and platform there (`11 2E` in DebugTarget.dpr Win32, `3D 2E`
  Win64, `26` / `2A` in DebugTarget.Issue21);
* *owner class* — for a method the type index of its class, the same
  value its `Self` sub-record carries; `$00` otherwise.

No reader path consumes any of it; the layout is recorded as an
observation, not a decoded contract (§6.50).

**The "`$04` marker" of §6.22, re-read.** §6.22 described the same bytes
as a variable-length marker `$04 <middle> <platform-anchor> $2E
<owner-ref>`. The table it was built on (bytes of the build in which
the program's own types had the numbers 2944 .. 3007):

| Proc | bytes from `$04` onward | owner-ref |
|---|---|---|
| `TargetProcedure` (plain) | `04 81 03 02 10 11 2E 00` | `$00` → no owner |
| `LocalsProcedure` (plain) | `04 A1 05 02 10 11 2E 00` | `$00` → no owner |
| `TDerived.TouchSelf` | `04 F0 02 98 11 2E 21 2E` | `$2E21` LE = `TDerived` ✓ |
| `TStaleSelfHost.Probe` | `04 F1 02 02 98 11 2E E5 2E` | `$2EE5` LE = `TStaleSelfHost` ✓ |
| `TPropHost.Create` | `04 01 02 02 31 03 11 2E D5 2E` | `$2ED5` LE = `TPropHost` ✓ |
| `TPropHost.GetCalcInt` | `04 34 02 9C 02 D5 2E` *(short form)* | `$2ED5` LE = `TPropHost` ✓ (same class, no `$11 2E` middle anchor) |

In the terms above: on Win32 the leading `$04` is the **top byte of the
address slot** (every DebugTarget address is `$004x_xxxx`), the next one
or two bytes are the code size (`81 03` = 224, `F0` = 120), `$02` is the
fixed lead byte, then attributes, result type and owner. The "platform
anchor + `$2E`" pair `11 2E` (`3D 2E` on Win64) is one 2-byte varint —
the result-type slot of a procedure — and it is absent from the "short
form" simply because `TPropHost.GetCalcInt` is a function: its
attributes are `$9C` and its result type is the 1-byte `02` (Integer).
On Win64 the same block reads `<3-byte address> <size> 04 <attributes>
3D 2E <owner>`, where `04` is the lead byte. The owner values (`21 2E` =
`TDerived`, …) are the class's type number in the table of the routine's
unit (§4.20).

`Test.DPT.Rsm.Scanner.TestProcMarkerOwnerRefDecodes32/64` pins the block
in these terms: it reads header, address, code size, lead byte,
attributes and result type by their grammar and compares the owner
varint with the number of the class's `$2A` entry in the program's
table — for a plain procedure (owner 0), two methods, a constructor and
a function. No byte value is asserted, so the pin holds whatever the
program imports (it searched for the byte `$2E` before; §4.20).

Two cautions follow. The byte patterns `… 11 2E <owner>` / `… 3D 2E
<owner>` are properties of **DebugTarget.dpr's own index range**, not of
the platform: in the unit DebugTarget.Issue21 the
same fields are the 1-byte values `26` / `2A` and `18` / `1C`. And the
"§6.23 `$9C` primitive prefix" is the attribute byte of a method that
returns a value, not a type tag. (§6.23 itself stays closed as
"decoded-but-not-useful": the information is repeated in full by the
`Result` sub-record, and accessor-name-anchored type binding is void on
TFW — `TAd` is a plain record without methods; see §4.15 Pass 3.)

#### Duplicate-name handling

One name can belong to several routines: overloads, same-named nested
routines of different methods, same-named routines of different units —
and one routine is usually mentioned several times (reference records
in every unit that uses it, one definition). `HandleProcRecord` therefore
keys on the name **and** the decoded address:

| Record                                                            | Action                                                                 |
|-------------------------------------------------------------------|------------------------------------------------------------------------|
| name not seen yet                                                 | new entry, indexed by name; `ReferenceOnly` set for a `$80` / `$00` header |
| reference, or address-less form, of a known name                  | no entry; its sub-records are parsed and **discarded**                 |
| definition of a name known only from references (`ReferenceOnly`) | **promotes** the entry: address, fresh `Locals`, declaring-unit cursor |
| definition at the address the entry already has                   | no entry; sub-records discarded                                        |
| definition at a **different** address                             | a separate **twin** entry, indexed by `(name, address)`                |

`FProcByName` keeps pointing at the first routine of a name (so
`FindProcByName` is unchanged for unique names); twins are reached
through [`TRsmReader.FindProcByNameAt(Name, SegmentOffset)`](DPT.Rsm.Reader.pas)
or by address (`FindProcContaining`). When the first entry of a name has
no address (an address-less form), the name index is moved to the twin
that has one.

Before, the first record of a name created the entry and a later one
could only patch a missing address into it. The second overload and the
second same-named nested routine were dropped — and their sub-records
were appended to **whatever proc had been registered last**, because the
scope target was "the last entry of `FProcs`". In DebugTarget Win32 507
routines are twins by this rule; each one's address is a .map public of
that name. Pinned by
`Test.DPT.Issue21.TestSameNamedNestedRoutinesAreBothRegistered32/64`
(two `FitToScroll`, each with its own locals and none of the other's)
and `…TestOverloadsKeepTheirOwnLocals32/64`.

#### Scope side-effect

A successful `$28` opens the scope its `$20` / `$21` / `$22` sub-records
are collected into (`BeginProcScope`): `FScanInProc := True`,
`FScanRegParam` reset, `FScanSeenLocalSinceProc`
cleared, and `FScanProcIdx` set to the record's **own** entry — or to
`-1` for the discard cases of the table above. `AddLocalToScope` appends
to `FProcs[FScanProcIdx]` and drops the record when the index is `-1`.

#### Consumer notes (`DPT.Debugger`)

* [`TDebugger.PatchRsmProcAddressesFromMap`](DPT.Debugger.pas) still
  copies a .map address into entries without one, by name — but only
  into the entry the name index points at, so an address-less twin
  cannot be given the address of the routine that owns the name.
* [`TDebugger.MapCorrectedProcIdx`](DPT.Debugger.pas) (the §6.39 .map
  cross-check behind `get_locals`, `evaluate` and the current-procedure
  name) now also compares **start addresses**. When the proc found by
  address has the .map's name but starts elsewhere, the twin starting at
  the .map start is preferred. When the .rsm has no proc under the
  .map's name at all and the proc found by address starts elsewhere, the
  answer is "no proc": that entry is a different routine whose estimated
  extent merely reaches across the unrecorded one, and handing out its
  locals is the symptom issue #21 reported (`get_locals` showed the
  nested routine's variables, `Self` was unknown). A proc that starts
  exactly at the .map start is kept even under a name the bridge cannot
  match (generic instantiations). Pinned by
  `Test.DPT.Issue21.TestProcMissingFromRsmYieldsNoForeignLocals32/64` on
  a copy of the fixture whose `.rsm` has one proc tag blanked.

### 4.2 `$21` / `$22` — parameter records, and the body every variable record shares

#### Sub-record grammar (`$20` .. `$23`, `$27`)

Parameters, locals and unit-level variables are written with one body.
The width of every field follows from its own bytes, so the extent of a
record is known without looking at what stands behind it:

```
<tag>  <NL: u8>  <Name>  <form: varint>  $00  <n: u8>  [$04 when n = 1]  [<token: 4 bytes> when form has $080]  <type: varint>  <location: varint>
```

* **tag** — `$20` a local of a routine or an uninitialised unit-level
  variable (§4.4); `$21` a value parameter, `const` ones included even
  where the ABI passes a reference (`ADelta: TSrPoint` below); `$22` a
  `var` / `out` / open-array parameter; `$23` the hidden result
  parameter of a function that returns through a pointer (`23 06
  'Result' 66 00 00 35 03 E8`; no handler, §6.54); `$27` an initialised
  unit-level variable or typed constant (§4.5).
* **form** — an unsigned prefix varint (§2) of one or two bytes that
  holds flags. `TRsmLocal.Form` and `TRsmSubRecord.Form` keep its value
  **doubled**, so that a one-byte field reads as its raw byte (`66` is
  `$066`) and the two-byte field `CD 02` as `$166`. In that notation
  ([`TRsmLocalForm`](DPT.Rsm.Model.pas)):

  | Bit            | Meaning |
  |----------------|---------|
  | `$004`         | Assignable. Clear on `const` parameters and typed constants: `$062` / `$022` / `$012` where a `var`-list item has `$066` / `$026` / `$016`. |
  | `$010`         | The variable lives in a **register**; *location* is the register number ("Register numbers" below). |
  | `$020`         | The variable lives in **memory**; *location* is a frame offset, or a static address when it is written with four bytes or more. |
  | `$080`         | A four-byte link token stands in front of the type. |
  | `$100`         | `out` parameter (tag `$22` only). The bit makes the field two bytes long: `AText CD 02 00 00 35 03 E8`. |
  | `$002`, `$040` | Not decoded (§6.60). `$040` is set on the locals and the spilled register parameters of a routine and clear on a Win32 parameter the caller pushed; that difference is all the scanner uses of it. |

  With neither `$010` nor `$020` the record declares no storage:
  parameters of imported and assembler routines, locals the compiler
  never materialised.
* **n** — `00` for a declaration in the routine's `var` / parameter
  list or at unit level; `01` followed by `$04` for a variable declared
  in a nested block (inline `var`) and for the compiler's own
  temporaries, which are named `.` (§4.4).
* **token** — the link token of an exported unit-level variable: the
  four bytes other units name it by in the `$67` entry of their import
  segments (§4.17). Of the variables in DebugTarget.rsm (Win32) that
  carry the field and are imported by some unit, 57 have the token of
  that entry and one is imported by an entry without a token. Pinned by
  `Test.DPT.Rsm.SubRecords.TestExtraBytesAreTheLinkToken32/64`. The
  scanner skips the field. `$2A` type-registry entries have the same
  field, with the token of the type's `$66` entry (§6.63).
* **type** — the per-unit type index (§2, §4.17 "Type index"): an
  unsigned prefix varint of at most four bytes, always in its shortest
  form.
* **location** — a signed prefix varint.

Records of the fixture unit DebugTarget.SubRecords (Win32 unless
stated; the type numbers are those of the build at the time of writing):

| Record | Bytes behind the name | Reading |
|---|---|---|
| `Self` of `TSrShape.MoveBy` (`$21`) | `66 00 00 51 03 F8` | memory, type 212 (the unit's own class), frame offset −4 |
| `ADelta: TSrPoint`, `const` (`$21`) | `62 00 00 49 03 F0` | not assignable, memory, −8 |
| `ASteps: Integer` (`$21`) | `66 00 00 02 E8` | type 1, −12 |
| `ARatio: Double`, `const` (`$21`) | `22 00 00 3D 03 10` | pushed by the caller, +8 (Win64: `62 00 00 3D 03 30`, home slot +24) |
| `ACount`, `var` (`$22`) | `66 00 00 02 F8` | the slot holds the reference |
| `AText`, `out` (`$22`) | `CD 02 00 00 35 03 E8` | form `$166` |
| `ASeed` of `SrOptimized` (`$21`) | `16 00 00 02 06` | register 3 = EBX |
| `LSrCount: TSrCount` (`$20`) | `16 00 00 29 03 08` | register 4 = ESI, 2-byte type |
| `LSrInline`, inline `var` (`$20`) | `16 00 01 04 02 0A` | `n = 1`, register 5 = EDI |
| `LSrBoxA` of `SrOptimized` (`$20`) | `66 00 00 49 03 00` | offset 0 from ESP (frameless routine) |
| `GSrSink: Integer`, unit level (`$20`) | `66 00 00 02 87 8C F2 04` | static address `$4F28C8` |
| `GSrOrigin: TSrPoint = (…)` (`$27`) | `66 00 00 49 03 47 E1 EA 04` | static address `$4EAE14` |

[`TRsmScanner.ReadSubRecord`](DPT.Rsm.Scanner.pas) reads the body for
all four handlers (`HandleParamRecord`, `HandleLocalRecord`,
`HandleModuleGlobalLocalTagRecord`, `HandleGlobalPrimRecord`). There is
no length field to tell a record from a byte run that merely starts
like one, so the reader rejects what the emitter never writes: a type
varint that is not in its shortest form, and a register form whose
location is not a register number (0..63). A rejected candidate falls
back to the dispatcher's single-byte advance.

The grammar is checked against every record, not only the fixture's:
`Test.DPT.Rsm.SubRecords.TestEveryLocalMatchesItsRecord32/64` re-reads
each parameter and local of DebugTarget.rsm (the RTL included, more than
20,000 records) with a varint reader of its own and compares form, type
and location with what the scanner stored;
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwEveryLocalMatchesItsRecord`
does the same for TFW — 972,981 records in the Win32 file, 958,350 in
the Win64 file, no difference.

#### Register numbers

The location of a register form:

| Number  | Win32 | Win64 |
|---------|-------|-------|
| 0       | EAX   | RAX   |
| 1       | EDX   | RCX   |
| 2       | ECX   | RDX   |
| 3       | EBX   | RBX   |
| 4       | ESI   | (RSP — not seen) |
| 5       | EDI   | (RBP — not seen) |
| 6       | seen, not identified (§6.61) | RSI |
| 7       |       | RDI   |
| 8 .. 15 |       | R8 .. R15 |
| 16 ..   | 16 .. 21 seen, not identified (§6.61) | XMM0 .. (16 + n) |

Win32 numbers the three parameter registers in the order the `register`
convention fills them; Win64 uses the processor's encoding. The table
was not taken from anywhere but derived from the calling convention: a
parameter that is still in a parameter register is in the one of its
position, so position 0 / 1 / 2 must read 0 / 1 / 2 on Win32 and
1 / 2 / 8 / 9 (or 16 .. 19 for a floating-point parameter) on Win64 —
`Test.DPT.Rsm.SubRecords.TestDeclaredRegisterFollowsPosition32/64`
counts that over every routine of the fixture file whose parameters are
all in registers. Live: `…TestScratchRegisterLocalsLive32/64` (locals
of the leaf `SrLeaf` in EDX / EBX, RDX / R8) and
`…TestOptimizedRoutineLive32/64` (EBX / ESI / EDI, RBX / RSI / RDI). An
earlier table (§6.35) had 1 = ECX and 2 = EDX; nothing read those two
numbers then. [`TDebugger.TryGetRecordRegister`](DPT.Debugger.pas) maps
the integer registers; a variable in any other register has no value.

#### Stack-passed parameters (`lkStackParam`)

A parameter the **caller** put on the stack says so in its record: a
memory form with a **positive** offset. The scanner used to treat
every `$21` / `$22` record as a register parameter numbered by position,
so such a parameter had no value at all (issue #21 follow-up: the third
parameter of a method showed `bp_offset 0`, an empty value and "Unknown
variable" in `evaluate`).

* **Win32** — a memory form **without** bit `$040` (`$026`, or `$022`
  for a `const` parameter) with a positive offset from EBP of a routine
  with a stack frame. Delphi's `register`
  convention pushes left to right, so the last parameter is at `+8`, the
  one before it at `+12`. A register parameter the prologue spilled has
  form `$066` / `$062` and a negative offset instead. (A few `$06x`
  records with a positive offset exist; they are not understood, §6.61.)
  `TI21Derived.SetBounds(ALeft, ATop, AWidth, AHeight)`:
  `Self 66 00 00 <T> F8`, `ALeft 66 00 00 04 F0`, `ATop 66 00 00 04 E8`,
  `AWidth 26 00 00 04 18` (+12), `AHeight 26 00 00 04 10` (+8). A
  stack-passed parameter takes **no register**: in
  `I21MixedParams(ARatio: Double; ACount: Integer)` the Double is
  `26 00 00 10 10` (+8) and `ACount` is the first register parameter
  (EAX).
* **Win64** — no form of its own. All memory offsets ≥ 0 count from the
  slot of the routine's first `push` (the saved RBP): the four register
  parameters own the home slots `+16` .. `+40`, the fifth parameter
  onwards sits at `+48` and above. `SetBounds` again: `Self 66 00 00
  <T> 20` (+16), `ALeft` +24, `ATop` +32, `AWidth` +40, `AHeight 66 00 00 04
  60` (+48). Every argument has a slot, so a stack parameter still
  counts for the positions behind it ("Win64: the record names the
  argument slot" below).
  [`TRsmScanner.IsStackPassedParam`](DPT.Rsm.Scanner.pas) therefore
  takes every memory form at `+48` or above as a stack parameter and
  leaves the home slots to the register-parameter logic.

Stored as `TRsmLocal` with `Kind = lkStackParam`, the offset in
`BpOffset` and the type index in `TypeIdx`.

> **Consumer note — the anchor is the saved-frame-pointer slot.**
> [`TDebugger.TryGetStackParamBase`](DPT.Debugger.pas): on Win32 that is
> where EBP points in a routine with a stack frame. On Win64 RBP is
> loaded **after** the allocation (`push rbp; [push reg]…; sub rsp,N;
> mov rbp,rsp`), so the slot lies `N + 8 * (pushes − 1)` above RBP —
> `AHeight` of `SetBounds` is read from `[rbp + N + 48]` (one push), the
> fifth parameter of `I21OptimizedSum` from `[rbp + $80]` (three pushes,
> `N = $40`). This is **not** the anchor of the routine's negative
> offsets (`Win64LocalsAnchorOffset`, §4.4) once a second register is
> saved, which is why the kind is kept apart from `lkBpRel`.
> `get_locals` reports the displacement from the frame pointer itself
> in `bp_offset`, as for a spilled register parameter. A Win32 routine
> without an EBP frame is declined (§6.57).
> Pinned by `Test.DPT.Issue21.TestStackParamRecordsDecoded32/64`
> (offsets derived from the calling convention),
> `…TestStackParamAndBlockScopedInlineVarsDecode` (captured record),
> `…TestStackParamBehindRegisterParamsLive32/64`,
> `…TestStackParamsOfMethodLive32/64` and
> `…TestRegisterParamBehindStackParamLive32/64`.

#### Register-declared parameters (form `$016` / `$012`)

Under `{$O+}` a parameter the optimiser keeps in a register is written
with the register form. `I21OptimizedSum(AOne .. AFive)`, Win32:
`AOne 16 00 00 04 00` (EAX), `ATwo 66 00 00 04 F8`, `AThree 66 00 00 04
F0` (both spilled), `AFour 16 00 00 04 08` (ESI) and `AFive 16 00 00 04
06` (EBX) — the two **stack-passed** parameters are loaded into
callee-saved registers by the prologue (`mov ebx,[ebp+8]`, `mov
esi,[ebp+$C]`), and their records give no stack offset. Win64: `AOne 16
00 00 04 02` = RCX, `ATwo` `04` = RDX, `AThree` `10` = R8, `AFour` `06` =
RBX, `Result` `0C` = RSI.

The scanner records the number in `TRsmLocal.CpuRegIndex` and numbers
the parameter by position (`RegParamIdx`).
[`TDebugger.GetLocals`](DPT.Debugger.pas) looks for a spill slot or a
register-to-register spill first, then reads a declared **callee-saved**
register — EBX / ESI / EDI, or RBX / RSI / RDI / R12..R15
([`TryReadDeclaredParamRegister`](DPT.Debugger.pas)) — which is the only
way to `AFour` and `AFive` above, and falls back to the inbound register
of the position. Pinned by
`Test.DPT.Issue21.TestStackParamsOfOptimizedRoutineLive32/64` (Win64
covers the three-push anchor of the stack parameter) and
`Test.DPT.Rsm.SubRecords.TestOptimizedRoutineLive32/64` (`ASeed` in EBX
/ RBX). A parameter declared in a scratch register that is not the one
it arrived in is still read from the inbound register (§6.61).

#### Win64: the record names the argument slot

Win64 gives every argument one slot: position N arrives in RCX / RDX /
R8 / R9 (XMM0..XMM3 for a floating-point value) and owns the home slot
at `+16 + 8 * N`; from position 4 on that slot is where the caller put
the argument. A memory-form record holds exactly that offset, and a
register form that is still in a parameter register names the position
through the register.

The position in the **declaration** is not the same thing. Two hidden
arguments take a slot in front of the declared parameters (behind
`Self`): the pointer a string / record / interface result is returned
through, and the parent frame of a nested routine. The result pointer
has a `$23` record, but behind the declared parameters; the parent frame
has none. Fixture DebugTarget.SubRecords, Win64:

| Routine | Records | Slots |
|---|---|---|
| `SrLabel(ACount, AScale): string` | `ACount 66 00 00 02 30`, `AScale … 40`, `$23 Result 66 00 00 35 03 20` | result pointer +16, `ACount` +24, `AScale` +32 |
| `TSrShape.LabelOf(AScale): string` | `Self … 20`, `AScale … 40`, `$23 Result … 30` | `Self` +16, result pointer +24, `AScale` +32 |
| nested `SrInner(AStep)` | `AStep 66 00 00 02 30` | parent frame +16, `AStep` +24 |

A count of the records in stream order is therefore one short for these
parameters: `get_locals` read `ACount` of `SrLabel` from the spill slot
of RCX and showed the result pointer (`-969935048` instead of 12).
[`TRsmScanner.Win64DeclaredParamPosition`](DPT.Rsm.Scanner.pas) takes
the position from the record instead — a home slot is exact; a register
only moves the count forward, because the optimiser may have moved a
parameter into a scratch register that happens to be an earlier
parameter register (`A`, `B`, `Epsilon` of an RTL comparison: XMM6,
XMM7, XMM0) — and `HandleParamRecord` counts on from there for a record
that names neither. In the Win64 fixture file about 92 % of the
parameters that are still in a parameter register sit in the one of
their declaration order (3,747 of 4,061 integer-register parameters
when measured); the others are one further on.

On Win32 nothing shifts: the result pointer is passed behind the
declared parameters (`Result 66 00 00 35 03 E8` of `SrLabel`, spilled
from ECX to −12) and the parent frame on the stack.

A **floating-point** parameter among the first four arrives in an XMM
register and is stored to its home with `movss` / `movsd`, which the
spill search for the integer register of the position does not find.
`GetLocals` then reads the home slot the record names, from the anchor
of the stack-passed parameters (`ARatio 62 00 00 3D 03 30` of
`SrConstParams`: +24).

Pinned by `Test.DPT.Rsm.SubRecords.TestParamsBehindHiddenParameterLive32/64`
(the three routines above and an optimised string function),
`…TestDeclaredRegisterFollowsPosition64` (every parameter behind a
hidden one has the `RegParamIdx` of its register) and
`…TestConstAndVarParamsLive32/64` (the `Double`).

#### `$9A` items — default parameter values

Behind a routine's last sub-record and before its `$63` there is one
`$9A <varint> <varint>` item per parameter that has a default value,
next to the unnamed `$25` constant (`25 01 2E 0A 00 00 …`) that holds
the value. Both numbers step by one from item to item; what they index
is not decoded. `TI21Window.Arrange` with
three defaulted parameters ends in `9A 3D 02 31 02  9A 41 02 35 02  9A
45 02 39 02  63`; in DebugTarget.rsm (Win32) 241 of 248 routines with
such items have as many of them as unnamed constants. The items are not
consumed (§6.56). They matter because they follow the last local: a
decoder that expects a record tag behind a local's offset finds `$9A`
instead (§4.4 inline-variable form).

#### Parameter handler

[`TRsmScanner.HandleParamRecord`](DPT.Rsm.Scanner.pas) reads `$21` and
`$22` alike and stores a `TRsmLocal` with the record's `Form` and
`TypeIdx`:

* stack-passed ("Stack-passed parameters" above) — `Kind =
  lkStackParam`, the offset in `BpOffset`;
* otherwise — `Kind = lkRegister`, `RegParamIdx` = its position among
  the routine's register parameters (on Win64: its argument slot); a
  register form adds the number in `CpuRegIndex`, a memory form the home
  slot the prologue spills it to in `BpOffset`; a record without a
  location (imported and assembler routines) adds neither.

An open array takes two positions. Its hidden high index is a parameter
record of its own, named `.` (`AItems 62 00 00 59 03 F8`, then `21 01
'.' 62 00 00 5D 03 F0` in `SrSum`), so it takes its position like any
other record.

> **What the earlier handlers did.** Until the grammar was read as
> written, `$22` records were recognised by the anchor `62 00 00` and
> `$21` records by `66 00 00`, the type was taken as one or two bytes
> depending on the second byte (`$2E` / `$2F`) or on where the next tag
> byte stood, and nothing behind the type was read. An open array was
> detected by peeking for `$20 $21` behind the record. Consequences,
> all gone with the varint reading:
> * a 2-byte type number outside `$2Exx` / `$2Fxx` was cut to its first
>   byte wherever the lookahead failed — `Self` of TFW's
>   `TFormAd.Create` was stored as the single byte `$49` in the Win64
>   file, the first byte of a two-byte number;
> * records with a form no special case knew (low nibble `4` / `0`, the
>   two-byte `out` forms, the forms with a link token) were not read;
> * on Win64 the `.` record of an open array was counted **and** the
>   peek counted it again, so `AFactor` of `SrSum(const AItems: array of
>   TSrPoint; AFactor: Integer)` was looked up one register too far;
> * byte runs that only resembled a record became locals: 396 in the
>   Win32 TFW file.
>
> On TFW the share of parameters and locals whose type number resolves
> through the unit's import list (§4.17) went from 600,527 of 969,765
> (62 %) to 970,043 of 970,045 in the Win32 file, and to 954,702 of
> 954,705 in the Win64 file. Pinned by
> `Test.DPT.Rsm.SubRecords.TestFixtureTypeNumbers32/64`,
> `…TestFixtureLocations32/64`, `…TestParamFormBits32/64`,
> `…TestParamBehindOpenArrayLive32/64` and
> `Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwLocalTypeIndexResolvesViaUnitImports`
> (lower bound 99 %).

> **Consumer note — the debugger finds a register parameter's home in
> the prologue.** The record of a spilled register parameter names its
> home (`Self 66 00 00 51 03 F8`: −4), and the scanner keeps it in
> `TRsmLocal.BpOffset`; `GetLocals` does not use it except on Win64 for
> a parameter without an integer-register store (above), because the
> prologue also tells it the width of the store (below) and the code
> predates the decoded offset (§6.61). Delphi receives `Self` and the
> leading scalar params in EAX/EDX/ECX (Win32) or RCX/RDX/R8/R9 (Win64),
> but a method *with a stack frame* immediately spills each to a frame
> home in the prologue and reloads it from there for every later access.
> So at any PC past the prologue the live register is **stale** — reading
> it yields whatever the body last computed (the original `evaluate
> Self.FAd` → wrong pointer on TFW's `TFormAd`). The debugger therefore
> recovers the home slot by scanning the prologue for the spill store
> (`mov [ebp-NN], eax` = `89 45 NN` on Win32; `mov [rbp+NN], rcx` =
> `48 89 4D NN` on Win64) rather than trusting the register —
> [DPT.Debugger.pas TryFindRegParamSpillDisp](DPT.Debugger.pas) feeding
> `GetLocals`. When no spill was emitted (leaf / unspilled param) it
> falls back to the live register. Pinned by
> `Test.DPT.MCP.Server.TestMcpEvaluateSelfFromSpillHomeAfterRegisterClobber`.
>
> **This covers value-typed register params too, not just `Self`.** A
> `const String` param (a pointer-sized reference in EDX/ECX) reads back
> correctly at a post-clobber PC because `GetLocals` sources its bytes from
> the spill home and `evaluate … (string)` dereferences that pointer (it
> uses the bytes, not a stack address — so register params need no
> `GetLocalAddress`). Pinned by
> `Test.DPT.MCP.Server.TestMcpEvaluateConstStringRegParamAfterClobber`
> (`DebugTarget.dpr` `TConstStrParamHost.Probe(const AFirst, ASecond:
> String)`: a `Writeln` clobbers EDX/ECX, the BP line names neither param,
> both are used afterwards ⇒ both live in spill homes ⇒
> `evaluate AFirst (string)` = "Hallo", `evaluate ASecond` = "Welt").
>
> **Hard limit — this only works when the compiler EMITS a home.** The
> recovery is reading a spill slot the prologue actually wrote. A home is
> emitted in debug builds (`{$O-}`, as `DebugTarget` is) and whenever a
> param must survive a call. But under `{$O+}` the optimiser may keep a
> once-used register param in its register and then reuse the register with
> **no home at all** — at a later PC the original value exists **nowhere**
> (not the register, not memory). No debugger, the Delphi IDE included, can
> recover it; the IDE reports "inaccessible value". This is the observed
> difference on the OPTIMIZED `Test.Lib` build, where
> `Test(const AWords,Input: String; …)`'s params read as stale-register
> garbage a few lines into the method (`get_locals` shows `bp_offset = 0`,
> no home), versus the debug `DebugTarget` fixture above where they recover
> cleanly (`bp_offset = -8 / -12`). It is a property of optimised native
> code, **not** a `.rsm` decode gap — there is nothing to decode when the
> value was never spilled. The actionable guidance is therefore: to inspect
> register params throughout a method, debug a `{$O-}` build (or break at
> the method entry on an optimised one).

> **Consumer note — frameless (ESP-addressed) procedures (§6.35
> closure).** The above assumes the classic x86 frame
> `push ebp; mov ebp,esp; sub esp,N`, where the TD32 frame-relative
> offsets are negative displacements off **EBP**. The optimiser
> (`{$STACKFRAMES OFF}`, the default once `{$O+}` lets the frame be
> elided) emits a **frameless** form instead: a run of callee-saved
> register pushes — which may include `push ebp` saving it merely as a
> **scratch** register — followed directly by `sub esp,N`, with **no
> `mov ebp,esp`**. The locals then live at `[esp+N]` (positive offsets
> from the frame bottom), and EBP holds whatever the body last computed.
> Athens compiles DUnitX's RTTI-`Invoke`-dispatched test methods this way
> (observed live on Test.Lib's `TestTVariantDbValue.Implicit`: prologue
> `53 81C4… 8BDA…`, an `Int64` local read back as a stack-address
> garbage value off the caller's EBP). The reader records the offsets
> **correctly** (ESP-relative); the defect was purely that the consumer
> applied them to EBP. [DPT.Debugger.pas ProcUsesEbpFrame](DPT.Debugger.pas)
> classifies the prologue (skip leading `push` opcodes `$50..$57`; a
> following `mov ebp,esp` ⇒ EBP frame, a bare `sub esp`/`add esp,-imm` ⇒
> frameless; ambiguous ⇒ EBP, so a real frame is never mis-rebased), and
> `GetLocals` / `GetLocalAddress` read frameless locals off **ESP** (the
> frame bottom = `Regs.Esp` at a statement-boundary PC) instead of EBP.
> Pinned by `Test.DPT.MCP.Server.TestMcpEvaluateFramelessProcLocalsDecoded`
> (the `DebugTarget.dpr` `TFramelessHost.Probe` fixture, built
> `{$STACKFRAMES OFF}{$O+}` with six live `Int64` locals so the overflow
> spills to `[esp+N]`).
>
> **Register parameters in such a proc are spilled into a callee-saved
> register, not a frame slot** (`mov esi,eax` = Self → ESI, `mov ebx,edx`
> = 2nd param → EBX), so the live inbound register is stale once the body
> reuses it. [DPT.Debugger.pas TryFindRegParamRegSpill](DPT.Debugger.pas)
> scans the prologue's register-move run (after the pushes + `sub esp`)
> for the spill of the param's inbound register into EBX/ESI/EDI and reads
> that register at the BP — tried in `GetLocals` after the memory-spill
> path and only for frameless procs, before the live-register fallback.
> Pinned by `Test.DPT.MCP.Server.TestMcpEvaluateFramelessRegParamFromCalleeSavedSpill`
> (`Self` → ESI, EAX clobbered before the BP).
>
> **Sub-4-byte register params are spilled to memory with a NARROW
> store** even in a normal EBP frame — `mov [ebp-NN],dl` = `88 55 NN`
> (byte), `66 89 55 NN` (word) — which share the dword store's ModRM byte
> and so differ from `89 55 NN` only in the opcode. `TryFindRegParamSpillDisp`
> now matches the `88` / `66 89` forms too and returns the **store width**;
> `GetLocals` reads exactly that many bytes and zero-extends, so a
> `Byte`/`Word`/`Boolean`/`enum` param reads back clean (e.g. `199 =
> 0x000000C7`) instead of leaking the inbound register's stale high bytes
> (`0x00B9FDC7`). Pinned by
> `Test.DPT.MCP.Server.TestMcpEvaluateByteParamFromMemorySpill`.
>
> **Win64: a parameter of 4 bytes or less is spilled WITHOUT the REX.W
> prefix** — `mov [rbp+40h],ecx` = `89 4D 40`, where a pointer-sized one
> is `48 89 4D 40`. The byte scan only knew the REX.W forms, so every
> `Integer` / `Boolean` / enum register parameter of a Win64 routine fell
> back to the live register, which is stale as soon as the body reuses
> it. [DPT.Debugger.pas `TryFindRegParamSpillInX64Prologue`](DPT.Debugger.pas)
> now decodes the prologue **instruction by instruction** (`push rbp`,
> further pushes, `sub rsp,N`, `mov rbp,rsp`, then the run of
> `mov [rbp+disp],reg` stores, skipping `movss` / `movsd` spills) and
> returns the store's operand size; it ends at the first instruction
> that is not such a store, so no body code and no tail of another
> instruction can match. The byte scan remains the fallback. A 4-byte
> store is read as 4 bytes, zero-extended (the upper half of the 8-byte
> home slot is not written). Pinned by
> `Test.DPT.Issue21.TestStepOverRecursiveCallStaysInActivation64`, which
> reads `ALevel` / `ATopLevel` of `I21Depth` (`89 4D 40 89 55 48`).
>
> **Win64: stores of a constant stand in front of the parameter
> stores.** A routine that creates an anonymous method clears its managed
> locals first — `mov qword ptr [rbp+disp],0` = `48 C7 45 <disp> 00 00 00
> 00`, one per local (`__frame`, `$life`, an interface variable) — and
> only then spills its register parameters. The prologue decoder ended at
> the first of them; the byte scan took over and found the store, but
> the width stayed at four bytes, so `Self` of such a method was read as
> half a pointer and every `Self.<field>` failed. The decoder now steps over
> `[REX.W] C7 /0` with an RBP base (disp8 or disp32), and a hit of the
> byte scan, whose patterns all carry REX.W, is read as 8 bytes. Pinned
> by `Test.DPT.Rsm.Closures.TestMethodAndGenericLive64` (`Self.FClBase`
> in `TClHost.ClMake`) and `TestNestedLive64`.
>
> **Win64 frame anchor: RBP + (N and not 15), not RBP + N.** The frame
> offsets of a Win64 routine are relative to the highest 16-byte
> boundary inside the `sub rsp,N` allocation. With only `push rbp` in
> front, N is a multiple of 16 and that is its top. With a second pushed
> register the compiler allocates 8 bytes more to keep the stack
> aligned, and the padding lies above the locals: `I21PlaceNextTo`
> (`push rbp; push rbx; sub rsp,$48`) keeps `LI21Top` (offset −4) at
> `[rbp+$3C]`, `EdgeCaseLocalsProcedure` (`push rbp; push rdi; sub
> rsp,$88`) keeps `LocalBoolean` (offset −57) at `[rbp+$47]`. `GetLocals`
> / `GetLocalAddress` added N itself and read every local of such a
> routine 8 bytes too high — in the Win64 fixture 1,007 of 2,157 framed
> routines have an even push count, and N mod 16 = 8 for exactly those.
> [DPT.Debugger.pas `Win64LocalsAnchorOffset`](DPT.Debugger.pas); pinned
> by `Test.DPT.Issue21.TestInlineVarsAfterProcLocalConstLive64`.
>
> **Win64 stack walk through such a routine.** For the same prologue the
> saved RBP is at `[RBP + N + 8*(K-1)]` (K = number of pushes) and the
> return address right above it. `GetStackTrace` skipped only `push rbp`,
> found no `sub rsp` behind it, and continued from `[RBP]` — inside the
> locals — so the trace ended, or went on with garbage, one frame in.
> The step-over stop test compares frame depths, so stepping in those
> routines was affected too. Pinned by
> `Test.DPT.Issue21.TestStackTraceThroughRoutineSavingSecondRegister64`.
>
> **A LOCAL the optimiser keeps wholly in a register** (no stack home at
> all) has the register form of the grammar: `16 00 00 <type> <register>`
> where a frame local has `66 00 00 <type> <offset>` (`LExtra` and
> `LScratch` are both Integer `02` yet differ in the form). The location
> is the register number of the table above, written as a varint, hence
> `06` / `08` / `0A` for EBX / ESI / EDI.
> The scanner ([DPT.Rsm.Scanner.pas HandleLocalRecord](DPT.Rsm.Scanner.pas))
> stores `Kind = lkRegisterResident` + `CpuRegIndex`, also for a 2-byte
> type and for the inline form `16 00 01 04`, which the first version of
> this decode (§6.35: one type byte, x86 only) did not cover; `GetLocals`
> reads the live register on both platforms
> ([`TryGetRecordRegister`](DPT.Debugger.pas)).
> Before §6.35, the register byte (`$0A`) was misread as `2*offset` →
> bogus `BpOffset=5` and an `[ebp+5]` garbage read. Pinned by
> `Test.DPT.Rsm.Scanner.TestRegisterResidentLocalUsesDistinctForm32` (the
> `$16`-vs-`$66` discriminator) and
> `Test.DPT.MCP.Server.TestMcpEvaluateRegisterResidentLocal` (RR1→EBX,
> RR2→ESI, RR3→EDI read back their sentinels) and
> `Test.DPT.Rsm.SubRecords.TestOptimizedRoutineLive32/64` /
> `…TestScratchRegisterLocalsLive32/64` (2-byte type, inline variable,
> scratch registers, Win64).

> **Consumer note — VMT trumps RSM TypeIdx for class-instance dotted
> walks.** The dotted-walk evaluator (`DPT.Debugger.EvaluateVariable`)
> has a *priming* step that flips it into record-hop mode when the
> first segment's RSM TypeIdx resolves to a record. For register-passed
> `Self` / class params this priming must be **skipped**: the alias id
> the scanner reads from the `$22` / `$21` payload can map to an
> entirely unrelated record in a different build's type registry,
> while the live VMT is authoritative for the actual class. Observed
> on a TFW build: `Self`'s PARAM-record `TypeIdx = $073D` resolved to
> `TMemoryPoolPos` (a record), wrongly routing every `Self.<field>`
> evaluate into the record-hop branch and exiting before ever calling
> `FindClassMember`. The fix: when the first hop is `lkRegister` and a
> VMT walk on its value yields a class name present in `FClasses`,
> bypass the record-hop priming and let the class-hop branch use the
> VMT-derived class name. (Records by-reference still prime, because
> the VMT walk fails on a non-class pointer.)
>
> **§6.32 closure — the VMT-priority override now covers BP-relative and
> global object locals, not just register `Self`/params.** The same
> alias hazard applies to an ordinary object *local*: an inline-declared
> `var V := CJwksValidator.Create(...)` carries a per-proc reference id
> in its `$20` record (§4.4 inline-var form), and that id can collide
> with an unrelated record in the registry — so the record-hop priming
> flipped `ContextIsRecord := True` and every `V.<field>` evaluate failed
> even though `CJwksValidator` and its fields were correctly discovered
> (verified: the standalone reader resolves `CJwksValidator.FExpectedTenantId`
> at offset 16 on the 172 MB `Test.Lib.rsm`). The priming-skip probe now,
> for a non-register first hop, **dereferences the slot** (`Addr`) to get
> the candidate instance pointer and VMT-walks *that*; a record-typed
> slot derefs to inline data whose VMT walk fails, so records still prime
> correctly. With the skip in place the class-hop branch resolves
> `V → CJwksValidator → FindClassMember` and
> `evaluate V.FExpectedTenantId` (`type=string`) returns `tenant-1`
> live. A single-unit program such as DebugTarget.dpr cannot reproduce the
> alias collision (type numbers are per unit, §4.17), so this is verified against the live large-binary MCP
> session rather than a DebugTarget unit pin. (Bare `evaluate` without an
> explicit `type=` now *auto*-types these String fields too: §6.33's
> three defects — the `$2C` guard, the body=9 offset-baked id, and the
> unit-local-colliding parent-id attribution — are all closed; see §4.9.)

> **The type number of a parameter or local is the per-unit type index
> — the earlier "per-proc reference, design limit" reading is refuted.**
> This document used to say (§6.27, closed as a design limit) that the
> type slot of a `$21` / `$22` record holds a reference into a per-proc
> table the format does not expose, so that a class-typed parameter
> could never be resolved statically. The four observations behind it
> on TFW's `TFormMain.Create`, and what they really were:
> - *"`Self` is `$84`, not a registry id"* — `$84` was the first byte of
>   a number the width guessing had cut; and the "registry primary" it
>   was compared with was itself a misread (next point).
> - *"`TFormMain`'s `$2A` primary is a wholly different id"* — the `$2A`
>   entry of an exported class has a four-byte link token in front of
>   its number (`2A 09 'TFormMain' A8 00 00 74 58 78 32 96 …`: token,
>   then the number `96`), and the registry reader takes the first two
>   token bytes for the id (§6.63). The number behind the token is the
>   one `Self` has (`Self 66 00 00 96 F8`).
> - *"type-stable within a class"* — true, it is the class's number in
>   its unit.
> - *"not an index into the unit's import table: `AOwner: TComponent` is
>   `$10` in one unit and `$66` in another, and `TFormMain` is not in
>   its unit's table at all"* — a different number per unit is what a
>   per-unit index looks like; the comparison was made against a list
>   that left out part of the imports; and a unit's own types are
>   numbered behind its imports.
>
> Pinned by
> [Test.DPT.Rsm.Taifun.TestTfwSelfTypeIdxIsUnitTypeIndexOfItsClass](../Test/Test.DPT.Rsm.Taifun.pas)
> (`Self` is a unit-own type with one number per class, and the class's
> `$2A` entry carries that number behind the token) and
> [TestTfwParamTypeNumberIsUnitImportIndex](../Test/Test.DPT.Rsm.Taifun.pas)
> (`AOwner`'s number is the position of `TComponent` in each unit's
> import list; `Self`'s number lies behind the last import). They
> replace `TestTfwSelfTypeIdxIsPerProcRefNotRegistryId` and
> `TestTfwPerProcRefIsNotUnitUseTableIndex`, which asserted the
> observations above.
>
> What follows for a consumer:
> - A type the unit **imports** is known by name
>   (`TRsmReader.ResolveProcTypeIndex` → `tioImported`, §4.17).
> - A type the unit **declares** (`tioUnitOwn`) has the number of its
>   `$2A` entry, but the reader does not join the two per unit yet
>   (§6.58), and its registry ids are wrong for exported types (§6.63).
>   Until then `FindClassIdxByRsmTypeId` on a parameter's `TypeIdx` is
>   only right inside a single-unit program such as DebugTarget.dpr
>   ([TestSelfTypeIdxResolvesInCleanRegime32/64](../Test/Test.DPT.Rsm.LocalsReader.pas)),
>   and the consumers keep deriving the class of `Self` from the live
>   VMT or the qualified routine name.
> - The compiler's temporaries (the unnamed `.` locals) carry a type
>   number like any other record.

### 4.3 `$21` REGVAR_TAG — value parameter

```
$21  <NL: u8>  <Name>  <body of §4.2>
```

Same body and same handler as `$22` (§4.2). The tag says "value
parameter", not "register": a `$21` record with a positive stack offset
is a stack-passed parameter, one with the register form names its
register, and `Self` and the other spilled register parameters have a
memory form with their home slot. The constant keeps its historical
name `REGVAR_TAG`.

### 4.4 `$20` LOCAL_TAG — local of a routine OR unit-level variable

One tag, one body (§4.2 "Sub-record grammar"); what the record is
follows from its location.

#### Local of a routine (when `FScanInProc` is True)

```
$20  <NL: u8>  <Name>  <body of §4.2>
```

Decoded by [`HandleLocalRecord`](DPT.Rsm.Scanner.pas):

| Record | `TRsmLocal.Kind` | Stored |
|---|---|---|
| memory form, location of one to three bytes | `lkBpRel` | `BpOffset` = the signed frame offset |
| register form | `lkRegisterResident` | `CpuRegIndex` = the register number (§4.2 "Register numbers") |
| neither | `lkNoLocation` | nothing — the local was never materialised; `get_locals` lists it without a value |
| memory form, location of four bytes or more | — (no local) | a unit-level variable, see "Unit-level variable" below |

The frame offset is negative in a routine with a frame and **not
negative** in a frameless x86 routine, whose locals count from ESP
(`LSrBoxA 66 00 00 49 03 00` in `SrOptimized`: offset 0; §4.2 consumer
note on frameless procedures). On Win64 the offsets count from the
anchor of `Win64LocalsAnchorOffset` (§4.2 consumer notes).

`Form`, `TypeIdx` (the raw bytes of the type varint) and `StreamOffset`
(the record's position) are stored with every local.

> **What the earlier "Shape A / B / C" rules were.** The handler used to
> look for the anchor `66 00 00` and then guess the widths: a second
> type byte was assumed when it was `$2E` / `$2F` / `$1E` (Shape A),
> otherwise the type was one byte and the offset one or two bytes
> depending on where the next tag stood (Shape B, with the §6.40 rule
> that a wide offset starts with an odd byte), and a fallback tried the
> offset one byte later (Shape C, §6.36). A local none of them matched
> got the placeholder offset `-10000 - 4 * index`. Each rule is a
> special case of "type varint, then signed offset varint":
>
> | Sample | Bytes | Varint reading |
> |---|---|---|
> | `CxPtr: PComplexRec` (the Shape A `$1E` case) | `66 00 00 B1 1E F8` | type `B1 1E`, offset −4 |
> | `AdrLoc: TXAdresse` (§6.36) | `66 00 00 A5 1E 9D FD` | type `A5 1E`, offset `9D FD` = −153 |
> | TFW `KonsMis: PKonsMis` (§6.40) | `66 00 00 E5 02 E8` | type `E5 02`, offset −12 |
> | `LSrFrom: TSrPoint` | `66 00 00 49 03 D8` | type `49 03`, offset −20 |
>
> The last one is the case the rules got wrong: a 2-byte type number
> whose second byte is odd and not a marker. Shape B took `03` for the
> start of a wide offset and stored `bp_offset −2559` (Win64: −1023), so
> a record-typed local of a unit with more than 127 types was read from
> far outside the frame. The pins of the individual rules still hold
> under the one reader:
> [`Test.DPT.Rsm.Reader.TestComplexRecLayoutAndPointerLocalOffset32`](../Test/Test.DPT.Rsm.Reader.pas),
> [`…TestCrossUnitRecordLocalOffsetAndLayout32`](../Test/Test.DPT.Rsm.Reader.pas),
> [`Test.DPT.Rsm.Scanner.TestCrossUnitPtrLocalNonMarkerHiByteOffset`](../Test/Test.DPT.Rsm.Scanner.pas),
> `TestEdgeCaseLocalsAllDecoded`, `TestLocalsHaveDistinctOffsets`. The
> new case is pinned by
> `Test.DPT.Rsm.SubRecords.TestFixtureLocations32/64` and, live,
> `…TestLocalsOfTwoByteTypesLive32/64`.

#### Inline-declared var form (`var X := expr;` in a proc body) — §6.30 closure

Delphi inline variable declarations set `n = 1` in the body (§4.2
"Sub-record grammar"). Where a `var`-block local opens with
`$66 $00 $00`, the inline form opens with `$66 $00 $01 $04`, which
shifts the type and the offset one byte to the right:

```
$20  <NL>  <Name>   $66 $00 $01 $04   <type: varint>   <offset: varint>
                    └── anchor ──┘
```

The type index and the frame offset are prefix varints (§2), so the
record's extent is known without looking at what follows it. The
compiler's unnamed temporaries (name `.`) use the same form, and so does
an inline variable the optimiser keeps in a register (`LSrInline 16 00
01 04 02 0A`: EDI). The reader keeps the mark as `TRsmLocal.BlockScoped`;
what it is needed for — several inline variables of one name in one
routine — is §4.23.

* **type** — the per-unit type index (§4.17 "Type index"); one byte for
  an index below 128, two for a larger one.
* **offset** — signed. Negative for a routine with a frame; **positive**
  in a frameless x86 routine, whose locals count from ESP (§6.35).

The decoder ([Scanner.pas `HandleLocalRecord`](DPT.Rsm.Scanner.pas) via
`ReadSubRecord`) is the one of every other local; the inline form was
the first to be read this way.

> **What the earlier rule got wrong (issue #21 follow-up).** It probed
> "type is 1 byte, then 2 bytes" and accepted the first reading whose
> offset was non-positive **and followed by a known record tag**. Two
> failures: (1) the last local of a routine with default-valued
> parameters is followed by `$9A` items (§4.2), not by a tag, so both
> probes failed and the local kept its placeholder — the reporter's
> for-loop variable at `bp_offset -10020`; (2) a 2-byte type index whose
> **second byte is odd** made the 1-byte probe read that byte as the
> start of a wide offset, which validates whenever a tag happens to
> follow — `C1 05 E0` (type `$05C1`, offset −16) was read as type `$C1`,
> offset −2047, the reporter's `-2047`. Measured over all records of the
> form (varint reading vs. earlier rule): DebugTarget.rsm Win32 1,346
> records / 67 different / 470 without an offset before; Win64 1,578 /
> 314 / 13; Test.Lib.rsm 56,467 / 3,076 / 14,903. The byte behind the
> varint pair is one of `$20`, `$63`, `$9C $17`, `$9A`, `$25` in every
> one of them.

Pinned by `Test.DPT.Issue21.TestStackParamAndBlockScopedInlineVarsDecode`
and `…TestInlineVarWithTwoByteTypeIndexDecodes` (the captured record of
`TI21Window.Arrange`, once as compiled and once with the 2-byte type
index `C1 05`), `…TestInlineForLoopVarLive32/64` (three iterations),
and the earlier `Test.DPT.Rsm.LocalsReader.TestInlineVarLocalsDecoded32/64`
(single/2-byte type, single/wide offset) and
`TestInlineVarWideOffsetMonotonic32/64` (24 inline ints stepping `-4`
across the single→wide boundary).

Concrete Win32 evidence (`DebugTarget.InlineVarLocalsProcedure`):

| local | bytes after anchor | type | offset |
|---|---|---|---|
| `LocalIVStr` (string) | `06 F8 9C 17…` | 1-byte | `ShortInt($F8)/2` = −4 |
| `LocalIVObj` (TStringList) | `69 06 F0 20` | 2-byte | `ShortInt($F0)/2` = −8 |
| `LocalIVRec` (record) | `3D 2E E0 20` | 2-byte (`$2E` hi) | `ShortInt($E0)/2` = −16 |
| `LocalIVBig` (512-byte array) | `09 2F A1 F7 9C 17…` | 2-byte (`$2F` hi) | `(SmallInt($F7A1)−1)/4` = −536 |

> **Before this was decoded** (§6.30), every inline-var local mis-decoded:
> the short forms misfired into Shape-B's wide path (`(W−1)/4` reading the
> type byte as part of the offset → ~128× too large), and the
> literal-init long form fell to the synthesized fallback. On
> `Test.Lib.CTestJwksValidator.Validate_Success` this made
> `V` (a `var V := CJwksValidator.Create(...)`) decode to BpOffset −4587
> instead of −36, so `evaluate V.FExpectedTenantId` read a garbage object
> pointer. The fix restores `V` to −36 and the four expected fields
> resolve (verified live).

Also: every `$20` record of a proc scope is additionally published
into the by-name maps (`FGlobalByName`, `FGlobalFileOffset`,
`FGlobalSourceFileIdx`; [`PublishUnitVariable`](DPT.Rsm.Scanner.pas)),
frame locals included. These maps are what is left of the days when a
local could not be told from a unit-level variable; the evaluator's
older recoveries for record-typed locals (§6.41 / §6.42) look a local up
there, and they are reached only for a variable whose type declaration
cannot be located ("Which variable a name means" below). The list of
unit-level variables takes none of these records.

#### Unit-level variable

```
$20  <NL: u8>  <Name>  <body of §4.2, the location being a static address>
```

An uninitialised unit-level variable (`var GSrSink: Integer;`) is a
`$20` record whose location is its address: `GSrSink 66 00 00 02 87 8C
F2 04`, `GSrText 66 00 00 35 03 C7 8C F2 04`. An address needs the
4-byte varint form (28 bits, low nibble `7` — the `(Value shl 4) or
$07` of §4.5 "VA slot encoding") or the 5-byte form (`$0F` and four raw
bytes) above that; no frame offset is that long, which is how
`TRsmSubRecord.HasStaticAddress` tells the two apart. A variable the
linker removed has a record without a location.

Outside a proc scope the record goes to
[`HandleModuleGlobalLocalTagRecord`](DPT.Rsm.Scanner.pas). Inside one
it goes to `HandleLocalRecord`, which happens often: the scope of a
routine without locals is not closed by its `$63` (the
`FScanSeenLocalSinceProc` guard), so the unit's variables behind it
arrive there. `HandleLocalRecord` publishes them the same way and
attaches no local to the routine.

Published per variable ([`PublishUnitVariable`](DPT.Rsm.Scanner.pas)),
keyed by the lower-case name:

| Map | Value |
|---|---|
| `FGlobalByName` | the raw bytes of the type varint — a type index of the unit the record stands in |
| `FGlobalFileOffset` | position of the record |
| `FGlobalSourceFileIdx` | the unit (index into `SourceFiles`) whose numbering the type index uses |
| `FGlobalVa` | the address, when the record has one (§4.5 for what the value is per platform) |

The names in these maps are not qualified, so two units that each
declare a variable of the same name overwrite each other's entries, and
so does a frame local of that name. No consumer decides by them which
variable a name means any more; that is the list below.

Before the common reader, this handler read `66 00 00`, two type bytes
and a 4-byte address; a variable with a 1-byte type number was shifted
by one byte, and one with another form (not assignable, with a link
token) was not read.

Pinned by `Test.DPT.Rsm.SubRecords.TestUnitLevelVariableAddresses32/64`
(addresses against the `.map`, 1-byte and 2-byte type numbers) and
`…TestUnitLevelVariablesLive32/64`.

#### The list of variables with static storage

`TRsmScanner.UnitVariables` / `TRsmReader.UnitVariables`
(`TRsmUnitVariable`) holds one entry per record **with a static
address**, in stream order: name, the unit the record stands in
(`SourceFileIdx`, whose numbering `TypeIdx` uses), the record's position,
its address, and the index of the previous entry of the same name
(`PrevSameName`; `LastUnitVariableNamed` starts the chain). No entry
replaces another.

The static address is the criterion, not "outside a proc scope". Records
with the local tag stand outside every proc scope for another reason
too: the linker keeps the locals of a routine it removed, without the
routine. In the Win32 fixture roughly 9,400 `$20` / `$27` records stand
outside a proc scope and fewer than 500 of them have an address (most of
the rest repeat a name within their unit — `Result`, `I`, `Self` …). A unit-level variable
the linker removed has no address either and is not listed; its record
cannot be told from such a local.

The address is the variable's own (§4.5 "VA slot encoding"). Measured
against the `.map` by `AuditTypeIndexConsumers`
([Test.DPT.Rsm.TypeIndex.pas](../Test/Test.DPT.Rsm.TypeIndex.pas)):
every unit-level variable whose qualified name the `.map` lists sits at
one of the addresses listed for that name — fixture 453 of 453 (Win32)
and 464 of 464 (Win64), TFW 16,454 of 16,454 and 17,543 of 17,543. The
`.map` lists a qualified name more than once (a routine and a constant
of one name, the compiler's nameless `..` symbols, typed constants of
one name in different routines), which is why
`TMapFileParser.VAsFromUnitAndProcName` returns all of them. The
debugger therefore takes the address from the record
([DPT.Debugger.pas `UnitVariableAddress`](DPT.Debugger.pas): Win64
`image base + value`; Win32 `value − preferred image base + image
base`, the preferred base read from the executable's PE header) and
asks the `.map` only when that header could not be read.

A typed constant declared inside a routine has static storage as well
and is in the list, marked by `OwnerNumber` (§4.5 "Typed constant local
to a routine").

#### Which variable a name means

[`TRsmReader.FindUnitVariable`](DPT.Rsm.Reader.pas) answers for a name
used in a unit (and, optionally, in a routine of it), the way the source
would bind it as far as the file tells:

1. `Unit.Name` — everything in front of the last dot is the unit — is
   the variable of that unit, or none.
2. A bare name is the typed constant local to the routine asked from,
   else the unit-level variable the unit itself declares.
3. Else the variable the unit **imports**: its import block names the
   symbol in a `$67` entry under the segment of the unit that declares
   it ([`TRsmScanner.SymbolImportUnit`](DPT.Rsm.Scanner.pas), §4.17).
4. Else the variable of the only unit that declares the name. Several
   units and nothing that picks one: `uvmAmbiguous`, with the qualified
   names as candidates.

A constant local to a routine is no candidate outside its unit while
any unit declares the name at unit level, and inside its unit it ranks
behind the unit-level variable unless the question comes from its own
routine. A name that exists only as such a constant is still found (the
first one of the unit): the source could not name it from another
routine, a debugger may show it.

`FindGlobalSourceFileIdx` and `ResolveGlobalTypeIndex` answer through
the same lookup without a unit, so they report nothing for a name
several units declare.

> **Consumer note.** [DPT.Debugger.pas `ResolveUnitVariable`](DPT.Debugger.pas)
> asks with the unit and the routine the thread is paused in
> (`GetPausedRoutine`). [DPT.Debugger.Evaluate.pas `Evaluate`](DPT.Debugger.Evaluate.pas)
> uses it for a whole name that is no local and for the first segment of
> a field chain; `SplitUnitVariablePrefix` finds the qualified variable
> in front of a chain (`DebugTarget.TypeIndex.GTiPair.TiRight` — the
> unit name has dots of its own). An ambiguous name fails with the
> candidates in the hint instead of showing one of the variables. A
> local without an address is not looked up as a variable, and neither
> is the first segment of a chain that starts with a local. Only a name
> the list does not know at all goes to the `.map`
> (`GetAddressFromSymbol`). Before, the by-name maps answered:
> `evaluate GTiShared` in DebugTarget.TypeIndex showed the `string` of
> DebugTarget.TypeIndex.Other, and `TiTotal` — a frame local of one
> routine, a unit-level enum variable of the other unit — was typed by
> whichever record came last.

Pinned by `Test.DPT.Rsm.TypeIndex.TestUnitVariableLookup32/64` (each of
the four steps, the candidates of an ambiguous name, a frame local that
is no candidate, the `$67` import of a variable and of a routine),
`…TestSameNamedUnitVariablesLive32/64`,
`…TestFrameLocalsOfOtherRoutinesLive32/64`,
`…TestTypeIndexAudit32/64`, and on the large corpus
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwTypeIndexConsumers` (TFW Win32:
17,283 variables, 359 names declared by several units covering 1,090
variables).

### 4.5 `$27` GLOBAL_PRIM_TAG — initialised unit-level variable / typed constant

```
$27  <NL: u8>  <Name>  <body of §4.2, the location being a static address>
```

The same body once more. The tag is written for a unit-level variable
with an initial value and for a typed constant, of any type — not only
"primitive" ones, as the constant's name suggests: `GSrOrigin: TSrPoint
= (SrX: 1; SrY: 2)` is `27 09 'GSrOrigin' 66 00 00 49 03 47 E1 EA 04`,
`GSrSmall: ShortInt = -5` is `27 08 'GSrSmall' 66 00 00 39 03 C7 E1 EA
04`. Their addresses lie in the initialised data, those of the `$20`
variables of the same unit in the zero-initialised part (`$4EAExx`
against `$4F28xx` in the Win32 fixture).

Decoded by [`HandleGlobalPrimRecord`](DPT.Rsm.Scanner.pas), which
publishes the variable exactly as the `$20` form does (§4.4
"Unit-level variable").

#### Typed constant local to a routine

A typed constant declared inside a routine is a `$27` record too — it
has static storage — but it does not stand among the unit's variables.
The declarations made inside a routine stand **in front of** that
routine's proc record, in a bracket, each followed by an attribute
record that says where it belongs:

```
$6A                                             ; declarations inside a routine
  $27 <NL> <Name> <body>                        ; typed constant
  $9C  [$01 <number> <varint> [<varint>]]       ; attribute record
       $11 <number> <owner>  $FF                ;   "declared inside <owner>"
  ...                                           ; local types, nested routines
$6B
$9E <owner>                                     ; number of the next declaration
$28 <NL> <RoutineName> ...                      ; the routine
```

* `<number>` and `<owner>` are numbers of declarations, counted within
  the unit: `<number>` is the constant's own, `<owner>` the routine's.
  In the `$9C` record they are unsigned prefix varints; the operand of
  `$9E` is a **signed** one (76 is `98` in the item and `31 01` behind
  `$9E`).
* The `$11` item is the only item of the record or follows one `$01`
  item for the same declaration, which carries one or two more varints
  that are not decoded (§6.73).
* A unit-level variable has no such record behind it.
* Nested routines stand between the constants and the routine, each
  with its own proc record and, behind its scope, a `$9C $11 <number>
  <owner> $FF` of its own. So the proc record that follows a constant is
  **not** necessarily its routine: `Format`, a constant of the nested
  `AppendNumber` in `System.SysUtils.DateTimeToString`, is followed by
  `$6B $28 'AppendChars'` and `'AppendString'` before `$9E 25 3B $28
  'AppendNumber'`. Only the number says which routine it is.

```
63 6A 27 06 'TiKept' 66 00 00 02 47 E2 EC 04  9C 11 96 98 FF  6B  9E 31 01  28 0C 'TiConstFirst' ...
                                  └ $4ECE24 ┘       └75┘└76┘          └ 76 ┘
```

[`ReadDeclaredInsideTrailer`](DPT.Rsm.Scanner.pas) reads the item and
stores the owner in `TRsmUnitVariable.OwnerNumber` (0 for a unit-level
variable); [`ClaimRoutineConstants`](DPT.Rsm.Scanner.pas) gives the
waiting constants of that number to the proc record that `$9E <owner>`
announces (`ScopeProcOffset` = the routine's `TRsmProc.StreamOffset`).
A proc record without a `$9E` in front of it claims nothing.

Measured (`AuditTypeIndexConsumers`): fixture Win32 33 constants, all
with their routine; Win64 40 of 40; TFW 823 of 824 (Win32) and 873 of
874 (Win64). The one without a routine belongs to a routine the linker
removed (`providers` in `iexVirtualBitmaps`, §6.73); the three constants
of operator routines now find their routine through `RsmReadRoutineName`
(§4.1). In every file all of them sit at one of the addresses the `.map`
lists under `Unit.Name`.

Pinned by `Test.DPT.Rsm.TypeIndex.TestRoutineLocalConstants32/64` (two
routines with a constant of one name, a routine and the routine nested
in it — the leakage guard for "the next proc record" —, a constant named
like a unit-level variable of another unit, and the unit-level variables
in front of a unit's first routine, which belong to none) and
`…TestRoutineLocalConstantsLive32/64`.

Important: this branch does **not** gate on `not FScanInProc`. The tag
never stands for a frame local, and early-region globals (`GGlobalInt`,
`GGlobalString`) would be skipped when an earlier proc opened `InProc`
but emitted no local/param record to flip `FScanSeenLocalSinceProc`.

> **About "the `$1E` hi byte marks a scope-local enum alias".** The
> earlier text explained a 2-byte type id with hi byte `$1E` as an alias
> the compiler allocates per consuming unit for an enum declared in a
> sibling unit. It is the unit's type index like every other one: an
> imported type has a number in every unit that imports it, and in
> DebugTarget.dpr the numbers `$780..$7BF` are written with `$1E` as
> the second byte — `CxPtr`'s `B1 1E` is number 1964, the program's
> import `PComplexRec` from DebugTarget.ComplexRec, and `AdrLoc`'s
> `A5 1E` is 1961, `TXAdresse` from DebugTarget.RecTypes (of 2,958
> imports; the program's own types follow, `GGlobalLight`'s `AD 2E` is
> 2987). All variables of one `(unit, type)` pair carry the same number;
> the removed scope-local enum bridge gated on the `$1E`, the same kind
> of range coincidence as `$2E` (§5.3).

#### VA slot encoding

The location of a unit-level variable is a prefix varint (§2). An
address of up to 28 bits is the 4-byte form, which read as one LE DWORD
is

```
DWORD = (Value shl 4) or $07
```

— the form the Win32 `$28 PROC_TAG` address slot has as well (§4.1). A
larger value is written in the 5-byte form (`$0F` followed by the four
raw bytes). The decoded `Value` is platform-specific:

| Platform | `Value` is                                          | Recover absolute VA via |
|----------|-----------------------------------------------------|-------------------------|
| Win32    | Absolute VA (image base $00400000 already included) | `Value` (no math)       |
| Win64    | RVA relative to the image base ($140000000)         | `$140000000 + Value`    |

Pinned by
[Test.DPT.Rsm.Scanner.TestGlobalVADecodedFromGlobalRecord32/64](../Test/Test.DPT.Rsm.Scanner.pas)
against `DebugTarget.map` ground truth (`GGlobalInt` 1-byte type number,
`GGlobalLight` 2-byte, `GFieldHost` `$20` form) and
`Test.DPT.Rsm.SubRecords.TestUnitLevelVariableAddresses32/64`. The
decoded value is published via `FGlobalVa[lower(name)]` on the scanner
and surfaced through `TRsmReader.TryGetGlobalVa`.

### 4.6 `$25` ENUM_CONST_TAG — true constant (an enum element is one)

One grammar covers every `$25` record. §4.6.1 describes it; §4.6.2 to
§4.6.4 are the three byte patterns the file-wide enum tables were built
on — special cases of the `$8A` form, kept because those tables are
still fed from them.

#### 4.6.1 The record — a true constant declared in this unit

```
$25  <NL>  <Name>  <form: $0A | $8A>  <flags>  $00  [<token: 4 bytes> when $8A]
     <type: varint>  <kind: u8>  <value>  [<item list>]

kind $00            :  $00  <value: signed varint>          ordinal
kind $06, $08, $0A  :  <size: varint>  <size bytes>          blob
```

* **form** `$8A` is a constant of the interface section. It carries the
  link token under which other units import it (their `$67` entries,
  §4.17). `$0A` is a constant other units cannot see: declared in an
  implementation section, in the program file, or local to a routine. No
  other form occurs (DebugTarget.rsm and both TFW files; unlike `$2A`
  entries, Win64 adds no bit here).
* **flags** is `$00` for a constant at unit level. A constant declared
  inside a type — a class constant, the element of an enumeration nested
  in a class — has `$02`, `$04`, `$20`, `$22` or `$30` (the reader accepts
  the mask `$36`); it is the byte the field records have in the same
  place (§4.9). Which bit says what is not decoded (visibility is the
  candidate).
* **type** is a type number of the unit the record stands in (§4.17
  "Type index"). The element of an enumeration carries the enumeration's
  number.
* **name**: up to 254 bytes, and it may hold UTF-8 sequences — an
  identifier with letters beyond ASCII is written as the compiler got it
  (`ueuGrün` is `75 65 75 47 72 C3 BC 6E`).
* **item list**: most records end here, the rest continue with a `$9C`
  list up to `$FF`. A constant with flags ≠ 0 has the member trailer
  `$9C $01 <symbol: varint> $07 $00 $00 $08 <owner type: varint> $FF`
  (all 495 such constants of DebugTarget.rsm), which the handler skips.
  The other lists (the `$13` item of some 8,700 Winapi constants, texts
  of `deprecated` and of conditional directives) are left to the
  single-byte fallback — §6.65.

Every true constant of the unit — at unit level or **local to a
routine** — is written this way, an enum element being just the case
"ordinal constant whose type is an enum":

| Kind  | Constant                                   | Value bytes                                                                 |
|-------|--------------------------------------------|-----------------------------------------------------------------------------|
| `$00` | integer, Boolean, Char, enum element, `nil` | one signed prefix varint (§2): `1E` = 15, `0F FF FF FF 7F` = MaxInt, `FE` = −1 |
| `$06` | floating point                              | size `14` (10) + the 10-byte Extended                                       |
| `$08` | Int64, set                                  | size + raw bytes (`10` + 8 bytes for an Int64, `02 05` for a one-byte set)  |
| `$0A` | string                                      | size + the 12-byte StrRec header (code page, element size, refcount −1, length) + UTF-16 text + terminator |

A fifth kind, `$02`, was seen once (`sLineBreak` in System, `… 02 1E E4
04 01 00 FF FF FF FF 02 00`) and is not read — §6.65.

[`TRsmScanner.HandleEnumConstantRecord`](DPT.Rsm.Scanner.pas) consumes
the record **as a whole**. What it keeps of an ordinal constant:

* **Per unit** (§4.20): when the type number lies behind the unit's
  completely read import list — a type the unit declares itself — the
  constant goes to `TRsmUnitTypes` under (unit, type number), whatever
  its form, flags, value or name length. These are the elements of the
  unit's enumerations, together with the ordinal constants of its other
  types; which numbers are enumerations is decided by the `$43`
  definitions.
* **File-wide, form `$8A` only** — the tables of `TRsmEnumDecoder`
  (§5.1), under the conditions they always had: no flags, a name of at
  most 64 ASCII characters, a value of 0 or above, and a 1- or 2-byte
  type number (§4.6.2 to §4.6.4).
* **File-wide, the program's enumerations**: after the scan,
  [`TRsmScanner.PublishProgramEnums`](DPT.Rsm.Scanner.pas) enters the
  elements of every enumeration the program file declares through
  `RecordProgramLocalConstant(rawId, ordinal, name)`, `rawId` being the
  bytes of the number's varint read as one integer — the key those tables
  have always used for the program's types.

Until this was written, the third path was a rule inside the handler: a
`$0A` constant was recorded "when the type is a 2-byte id with hi byte
`$2E`", i.e. for the type numbers 2944 .. 3007. That is where the types
of DebugTarget.dpr lie because it imports 2,958 types, and nowhere else
(§2). The earlier description of the form — fixed 8-byte body `$0A $00
$00 <typeId-lo> $2E $00 $00 <2*ordinal>` — is that special case: a
2-byte type, kind `$00`, and a value small enough for one byte. Pinned
by `Test.DPT.Rsm.UnitEnums` (§4.20).

Anything the first rule did not match was left to the single-byte
fallback, and its bytes were tag-dispatched one by one. That is the
cause of issue #21's "locals after a constant are missing": in

```pascal
procedure PlaceNextTo (const p_Obj : TDerived; const p_Ref : TDerived);
const
  cGap = 15;
begin
  var pomTop := ...;
  var pomWidth := p_Obj.FWidth + 127;
```

(the issue's own sample) the name of `cGap` starts with `c` = `$63`, which is `SCOPE_END`
(§4.10) — the proc scope was closed and every local declared after the
constant was dropped. A value or text byte `$28` could likewise pose as
a PROC tag. Pinned by
`Test.DPT.Issue21.TestProcLocalConstantKindsAreConsumed` (477 captured
bytes: a routine with constants of every kind above between its
parameter and its only variable — the string constant contains `(`, `c`,
`d` and `p`, i.e. the tag bytes `$28`, `$63`, `$64`, `$70`; exactly one
proc with exactly those two locals must result) and, on the fixture, by
`…TestLocalsAfterProcLocalConstAreKept32/64` and
`…TestInlineVarsAfterProcLocalConstLive32/64`.

#### 4.6.2 Cross-unit RTL form (12-byte body)

```
$25  <NL>  <Name>
$8A $00 $00  <linker-token: u32>  <typeId-lo>  <typeId-hi != $00>  $00 $00  <2*ordinal: u8>
```

In the terms of §4.6.1: form `$8A`, no flags, a **2-byte type number**
(`41 04` is number 272 of the unit), kind `$00` and a value that fits
one byte. "Cross-unit RTL" is what the pattern was taken for; it is any
exported constant of a type whose number in its unit is 128 or above.

Anchor: `$8A $00 $00` opens the body, `typeId-hi` is non-zero (real
cross-unit primary, e.g. `$04` for `TThreadPriority` → id `$0441`).

The 4-byte slot at body offset +3..+6 was historically labelled
"RVA" (§6.5 in earlier revisions), but a direct dump across
DebugTarget Win32 and Win64 (whose image bases and section layouts
differ wildly) shows **identical values byte-for-byte for the same
source-level enum constant**. The values follow the linear pattern
`base + ord * 3` across an enum's elements (e.g. for `TThreadPriority`:
`tpIdle=$914BDCE9`, `tpLowest=$914BDCEC`, `tpLower=$914BDCEF`, ...,
`tpTimeCritical=$914BDCFB`) — a 3-byte stride per ordinal that does
not correspond to any plausible code or data offset in the binary,
and is too large (28 bits set) to be an in-image RVA at all. The
slot is an **opaque linker token** (likely a `.dcu`-internal symbol
id or similar) that the debugger has no use for. The decoder
correctly skips it.

Ordinal is `body[11] >> 1`. Reaches `RecordCrossUnitRtlConstant`.

#### 4.6.3 Same-compilation cross-unit, single-byte ordinal (11-byte body)

```
$25  <NL>  <Name>
$8A $00 $00  <linker-token: u32>  <secId-lo>  $00 $00 $00  <2*ordinal: u8>
```

(Same opaque linker token as §4.6.2; see that section for its
observed `base + ord * 3` behaviour.)

In the terms of §4.6.1: form `$8A`, no flags, a **1-byte type number**
(below 128), kind `$00`, a 1-byte value. The "secondary id" is that
number as its varint byte, and it "collides across sibling-unit enums"
because every unit counts its types from 1.

`typeId-hi == 0` AND `body[10]` LSB == 0. Ordinal = `body[10] >> 1`.

The secondary id is `body[7]` (single byte); the `$00`s at +8, +9, +10
form the padding before the ordinal.

Reaches `RecordCrossUnitSameCompConstant(secId, ordinal, name)` —
constants are **buffered** until the matching `$2A` registry entry
arrives (because the secondary collides across sibling-unit enums).

#### 4.6.4 Same-compilation cross-unit, sparse / 2-byte ordinal (12-byte body)

```
$25  <NL>  <Name>
$8A $00 $00  <linker-token: u32>  <secId-lo>  $00 $00 $00  <ord-byte-lo>  <ord-byte-hi>
```

`typeId-hi == 0` AND `body[10]` LSB == 1.

The ordinal uses Delphi's LSB-as-continuation form:
`W = body[10] | (body[11] << 8); ordinal = (W - 1) >> 2` — the 2-byte
case of the value varint of §4.6.1; the handler reads the varint in any
width.

Also reaches `RecordCrossUnitSameCompConstant`. Used for enums with
explicit ordinal values like `(a = 1, b = 100)` or sparse `(a = 128, ...)`.

> **Named `const`s also emit `$25` records — and carry NO per-record
> discriminator (§6.26 closure, refuted premise).** The `$25` tag is not
> exclusive to enum *elements*: the linker emits the same record shape
> for named ordinal **constants** (`crDefault`, `vkLButton`,
> `CSIDL_APPDATA`, `mrYesToAll`, `mrOk`, `IDOK`, …). They are not merely
> "similar" — they are **byte-structurally identical** to genuine enum
> elements. A direct dump of DebugTarget.rsm pins this: the enum element
> `saReady` (`TStatus`) and the consts `mrOk` (`TModalResult`),
> `crDefault` (`TCursor`), `vkReturn` all carry the same-comp body
> `$8A $00 $00 <token: u32> <secId> $00 $00 <2*ord>` with the HiByte at
> +8 == `$00` for the element AND the consts alike — i.e. they all
> decode through §4.6.3's same-comp path. The only varying slots are the
> opaque token (+3..+6, §4.6.2) and the 2-byte `secId` (+7), and the
> `secId` is a **type identity, not a kind flag**: it differs between two
> const families (`mrOk` `$20` vs `crDefault` `$7A`) AND collides across
> distinct types (`vkReturn` shares `mrOk`'s `$20`). There is therefore
> no byte at any fixed offset that the scanner could read to reject a
> const up front. Win32 and Win64 bodies are byte-identical for these
> probes. Pinned by
> [Test.DPT.Rsm.Scanner.Test25NoConstVsEnumElementDiscriminator32/64](../Test/Test.DPT.Rsm.Scanner.pas).
>
> The **only** signal that separates a genuine enum element's type from a
> const's subrange type is **type-level**: the enum's type has a
> `$03 ENUM_DEF` record (`TStatus`, `TLightStatus`, `TMsgDlgBtn` each
> have one), while a const's subrange type does not (`TModalResult`,
> `TCursor` have none). That is exactly the discriminator
> `TRsmReader.FilterPhantomEnumDefs` (§7) exploits downstream — it is not
> a stopgap awaiting a per-record signal, because no such per-record
> signal exists. Until the flush runs, the consts land in the same
> pending buffer and are flushed into `FEnumConstNames` like any other
> constant; the over-collection this causes in the synthesized `EnumDef`
> list is fenced off by the guards documented in §4.8 (jobs 3–4), §5.1,
> and the `$03`-coverage filter (§6.25). The constants themselves remain
> available for `(typeId, ord)` lookup.

### 4.7 `$03` ENUM_DEF_TAG — enum type definition

```
$03  <NL: u8>  <TypeName>
$01 $00 $00 $00 $00  <MaxOrd: u8>
( $00 ) * P                          ← VARIABLE-length zero padding
( <ElemLen: u8>  <ElemName> ) * (MaxOrd + 1)
<UnitLen: u8>  <UnitName>
```

`NL` ∈ `[2, 40]`. The fixed header prefix after the name is
`$01 $00 $00 $00 $00 <MaxOrd>` (6 bytes): the `$01` at +0, zero bytes at
+1..+4, and the max-ordinal at +5. **It is followed by a
VARIABLE-length run of zero bytes `P` before the first element.** The
pad width is toolchain-dependent: DebugTarget's build emits `P = 7`
(first element at +13, the historically-assumed fixed offset), but
DPT.exe's build emits `P = 11` (first element at +17). The reader
**skips the zero run to the first non-zero `ElemLen`** rather than
assuming a fixed +13 — hard-coding +13 made `HandleEnumDefRecord` read a
`$00` length on DPT.rsm and bail, so NONE of its `$03` records parsed
and all ~730 of its enums fell through to the lossy `$25`/`$2A`
synthesis (§6.25). The anchor (`$01`, zeros at +1..+4 and +6..+12) still
holds for both widths since +6..+12 are within the pad run. Pinned by
[Test.DPT.Rsm.Scanner.TestEnumDefParsesWithVariableHeaderPadding](../Test/Test.DPT.Rsm.Scanner.pas)
(synthetic CSH7 buffer, both 7- and 11-pad). A zero is unambiguously
padding because `ElemLen` ∈ `[1, 64]` is never `$00`.

Element count is capped at 512 to defend against coincidental `$03`
byte hits. Each element name is a `[1, 64]` length-prefixed identifier.
The unit name follows immediately after the last element.

**The dispatcher does NOT advance `P` past the body** (see the comment in
[`TRsmScanner.HandleEnumDefRecord`](DPT.Rsm.Scanner.pas)). The single-byte
fallback advance re-walks the body but, since none of the inner bytes
form a valid record start under the strict shape checks of other
handlers, this is harmless.

Element ordinals default to **sequential `0..N-1`**. Sparse /
explicit-value enums (`type T = (a = 1, b = 5)`) skip the `$03`
channel entirely — the linker does **not** emit an `ENUM_DEF` record
for them at all (verified by
[Test.DPT.Rsm.Scanner.TestSparseEnumResolvesViaEnumConstNames32](../Test/Test.DPT.Rsm.Scanner.pas)
against `TSparseEnum = (seAlpha = 1, seBeta = 5, seGamma = 11)`).
Per-element ordinals for sparse enums arrive through the `$25` channel
instead, where the program-local form's `body[7] >> 1` already
recovers the explicit ordinal. The consequence is that
`TRsmReader.EnumDefs` does NOT list sparse enums; consumers that walk
the element list directly will miss them, while a lookup by unit, type
index and ordinal (`TryGetEnumElementName`, §4.20) finds them. A
synthetic `EnumDef` could be built from the buffered `$25` records
the way the same-comp cross-unit case does (see §5.1) — the scanner
already has all the pieces, only the synthesis step is missing —
but that is a design choice, not a format gap.

The decoded record is appended to `FEnumDefs` (i.e. two sibling units
declaring the same `TStatus` produce two `TRsmEnumDef` entries, not
one).

### 4.8 `$2A` TYPE_REGISTRY_TAG — type-registry entry

```
$2A  <NL: u8>  <Name>  <BodyFlag: u8>  $00 $00  <primary-lo>  <primary-hi>  <payload? (variable)>
```

> **Read this section with §4.20 and §6.63.** The entry has the head of a
> variable record (§4.2 "Sub-record grammar"): `BodyFlag` is the form
> field, a form with bit `$80` carries a 4-byte link token in front of
> the type number, and the type number and the "RTTI pointer" behind it
> are varints. `HandleUnitTypeEntry` reads the head that way for the
> per-unit type table (§4.20). What follows describes the **file-wide**
> reader, `HandleTypeRegistryRecord` — a fixed 2-byte id directly behind
> `$00 $00` — which is the type number only for the forms without `$80`
> and a 2-byte number.

`NL` ∈ `[2, 40]`. The `$00 $00` at +1, +2 after the name is the only
hard anchor; the **`BodyFlag` byte at +0 is a body-shape selector**,
NOT a kind discriminator. Observed values within DebugTarget's
program-local registry cluster:

* **`$00` — narrow body**: the entire payload after the primary id is
  a single `$00` pad byte at +5; the next record (`$2A` again, or any
  other tag) starts immediately at +6. Both program-local enums
  (`TLightStatus`, `TSyncDirection`, ...) and "lightweight" records
  (`TPoint3D`, `TNarrowInts`, `TFloats`, `TEnumHostRec`,
  `TFieldStatusHost`, ...) use this form. The bytes the existing
  scanner reads from +7, +8 as `SecCandidate` for these entries
  belong to the next record — see §5.1 for why this is harmless.
* **`$20` — wide body**: at +5..+8 sits a 4-byte LE DWORD encoding
  a pointer to the type's RTTI structure. The wire format matches the
  per-platform proc-address encoding documented in §4.1:
  * **Win32**: `(VA shl 4) or $07` — recover `VA = DWORD shr 4`.
    Example: TInner's `87 2F DB 04` LE = `$04DB2F87`, `>> 4` =
    `$004DB2F8`, which lands 172 bytes past the .map symbol
    `DebugTarget..TInner` (`0001:000DA24C` → VA `$004DB24C`),
    i.e. inside the per-class RTTI metadata the linker emits there.
  * **Win64**: 21-bit packed form `(byte0 and $7F)==$03; bit 7=VA
    bit 4; byte 1=VA bits 5..12; byte 2=VA bits 13..20`. Example:
    TInner's `03 10 A5 26` decodes to SegmentOffset `$149200`.
  All program-local classes use this form (TInner, TDerived,
  TDeepDerived, TClassFieldHost, TWithRec, TNoFPrefixHost,
  TThPriHost, ...) plus the subset of records the linker emits
  full RTTI for. The record discriminator (§6.6.2 closure, pinned
  by `TestRecordRttiFlagDiscriminator32`):

  > A record gets `$20` iff it has **at least one RTTI-managed
  > field** (string / dynarray / interface / Variant / WideString
  > — i.e. `managed-field count > 0` in §4.13's simple-shape
  > header byte 0) **OR** it appears as a **non-variant field
  > type** of another record / class. Variant-case references
  > don't promote the flag.

  In DebugTarget the rule sorts cleanly:

  | Record           | managed | non-variant ref       | Flag |
  |------------------|---------|------------------------|------|
  | TPoint2D         | 0       | TRect2D, TWithRec      | `$20`|
  | TRect2D          | 0       | TWithRec               | `$20`|
  | TWhdrHeader      | 0       | TWithHeader            | `$20`|
  | TPair            | 1       | TWithRec               | `$20`|
  | TMixedRec        | 1       | —                      | `$20`|
  | TWithHeader      | 1       | —                      | `$20`|
  | TPrimitives      | 2       | —                      | `$20`|
  | TPoint3D         | 0       | —                      | `$00`|
  | TFloats          | 0       | —                      | `$00`|
  | TNarrowInts      | 0       | — (packed)             | `$00`|
  | TVariantSlot     | 0       | — (variant)            | `$00`|
  | TFieldStatusHost | 0       | — (packed)             | `$00`|
  | TEnumVariantHost | 0       | — (packed variant)     | `$00`|
  | TEnumHostRec     | 0       | TEnumVariantHost.FInner (**variant-case only**) | `$00`|

  TEnumHostRec is the pin's canonical "variant-refs do not
  promote" probe: it IS referenced by TEnumVariantHost, but only
  inside a `case ... of` branch, and the flag stays `$00`.
  The word at +7/+8 is also what the scanner reads as
  `SecCandidate` for the enum bridge; it's the high half of the
  RTTI-pointer DWORD and carries a legitimate value only because
  the address ends up in the `$04xxxxxx` window in DebugTarget.
* **`$08`, `$80`, `$88`, `$98`, `$A8`, `$B8`** — **cross-unit RTL body
  shapes** (§6.6 closure). All six carry the same 5-byte header
  (`<flag> $00 $00 <primary-lo> <primary-hi>`) the existing scanner
  reads, followed by a per-shape body. Empirically pinned against
  102,243 `$2A` entries in TFW.rsm with the distribution `$00`: 39,797 ·
  `$20`: 3,390 · `$A8`: 27,570 · `$88`: 21,177 · `$80`: 9,856 · `$98`:
  306 · `$B8`: 118 · `$08`: 29.

  | Flag | Type family                                                                                  | Body content (after the 5-byte header)                                                                                                                                                                                                                                       |
  |------|----------------------------------------------------------------------------------------------|----|
  | `$08` | Array helper types only (`TByteArray`, `TWordArray` — 2 distinct names, 29 hits)             | `$9C $11 <2-byte ref>` then a `$FF $2A <NL> <Name>` sibling cross-reference (e.g. `PByteArray`). Fixed ~13-byte body.                                                                                                                                                        |
  | `$80` | Primitive aliases (`WideChar`, `LongInt`, `LongWord`, `NativeInt`, `Int16`, `UTF8Char`, ...) | Two sub-shapes: ~38% extend with `$9C $13 <2-byte ref>` (alias to a registered primitive); ~44% are bare 9-byte name-alias headers immediately followed by the next `$2A` record.                                                                                            |
  | `$88` | Heavier primitive aliases (`Real`, `Real48`, `Extended80`, `Openstring`, `Text`, `PFixedInt`, `TVisibilityClass`, `TDispatchMessage`) | Same family as `$80` plus extra payload — typically `$9C $13 <2-byte ref> $08 $08` (primitive-with-extra) or `$08 $50 <NL> <C-decorated-name> $00`. Body length clusters at 9, 10, 19, 20.                                                                       |
  | `$98` | WinAPI typed handles (`HANDLE_PTR`, `HCOLORSPACE`, `HGLRC`, `HDESK`, `HSTR`, `HTASK`)         | Very uniform: `$F6 $FF $81 $02 <primary> <secondary> $9C $12 <2-byte ref> $2A $13 <same ref>`, with the body carrying the Pascal-to-C mangled `B p<n>H<NAME>` handle decoration. Body length 18-27.                                                                          |
  | `$A8` | Densest flag: core primitives + all RTL classes + structural records (`Boolean`, `Char`, `Integer`, `TObject`, `TGUID`, `TPersistent`, `TStrings`, `TComponent`, `TInterfaceEntry`, `TMethod`, `Pointer`, ...) | Fixed 12-byte prefix `<flag> $00 $00 <prim4> <2-byte sec> $01 $04`; ~65% extend past 32 bytes with `$9C $13 <2-byte ref> $08 ...` followed by C-equivalent name strings or sub-records (`$A0`, `$26`, `$42` markers all appear). |
  | `$B8` | Typed aliases with cross-references (`TFontName`, `TAlphaColor`, `TImageIndex`, `HWND`, `HHOOK`, `TScrollStyle`)                          | Same 12-byte `... $01 $04` prefix as `$A8`, then `$9C $12 <2-byte ref> $08 <len>` followed by an `$FF $2A <NL> <Name>` cross-reference to a related type.                                                                                                                      |

  The 4 bytes at +3..+6 in all six forms show uniform-nibble
  distribution — they are NOT the `(VA shl 4) | $07` RTTI-pointer
  encoding the `$20` form uses, but an opaque DCU-internal symbol
  token (no usable VA). The `$9C $1x <2-byte ref>` sub-marker that
  most bodies carry is a type-alias to another registered name —
  redundant with the `FRsmTypeIdToClassIdx` lookups the Reader gets
  for free via the primary id. The `$FF $2A`-prefixed cross-references
  re-point at already-registered siblings. **Net Reader value: zero**
  — every name that matters is also registered as its own `$2A`
  entry, and the only field that isn't redundant (the 4-byte token at
  +3..+6) is not resolvable to anything the debugger needs without an
  additional reverse-engineering pass into DCU-internal symbol tables.
  The decoder walks past these bodies via the single-byte fallback
  and the resulting state is complete for every observed evaluation
  path.

The kind hypothesis ("flag distinguishes class vs. record vs. enum
vs. primitive") is **refuted**: classes and records both appear under
`$20`, while enums and records both appear under `$00`. The pinning
test
[Test.DPT.Rsm.Scanner.Test2ATypeRegistryFlagIsBodyShapeNotKind32](../Test/Test.DPT.Rsm.Scanner.pas)
fixes this finding against DebugTarget.

The primary 2-byte id sits at +3, +4.

Crucially, the registry entry can be parsed **even when it isn't an
enum** — class names and record names also register here, populating
`FRsmTypeIdToClassIdx` (via `TRsmFormatALinker.ScanTypeRegistry`) and
`FTypeIdByName` (via the same pass).

**Interfaces register here too — and the `$2A` registry is their ONLY
discovery anchor (§6.36-A static route).** An interface has no VMT
class-trailer (§4.11) and no `$0E` record sentinel (§4.12), so
`TRsmStructDiscoverer` never finds it — yet its name + 2-byte id sit in
the `$2A` registry exactly like a class's (e.g. DebugTarget's user
interface `IDbgRecoverable`: body `2A 0F 'IDbgRecoverable' 20 00 00
<idLo> <idHi>`, id `$4712` Win32 / `$0312` Win64 — per-build,
platform-divergent). Because the body-flag is shape, not kind (above),
the only available interface signal at the `$2A` level is the
`I<Upper>` name convention (the same basis §6.25's phantom-enum drop
uses). `ScanTypeRegistry` therefore admits `I<Upper>` names alongside
`T`/`P`, and **synthesizes a `skInterface` `TRsmClassInfo`** for each
such name that no discovered class already claims — appended to
`FClasses` after the registry walk (so every pre-existing index and the
skRecord-only offset/owner indices stay valid), registered in
`FClassByName`, and mapped into `FRsmTypeIdToClassIdx` under its id
(only when that id is free). The synthesized entry carries a **non-nil
empty** `Members` list (`TRsmClassParentDeriver` reads `Members.Count`
unconditionally) and zero parent id, so every
`Kind = skClass` / `Kind = skRecord` consumer branch skips it — an
interface is neither formatted as `'object'` (§4.16 `ClassLookup`) nor
record-hopped into (the §6.36 mis-typing hazard cannot reach an
`skInterface`). This is a **static**-route win — it surfaces interfaces
by name + id to the no-process viewer (RsmDesk) and lets a class
*member* typed as an interface resolve its id to the interface name. It
does **not** fix the live `Lst: ILazyUniqueList<TObject>` case, whose
one-byte stack-local type code is lossy (§6.36 mechanism) and reaches
no interface id at all. Pinned by
[Test.DPT.Rsm.Reader.TestInterfaceDiscoveredAsStruct32/64](../Test/Test.DPT.Rsm.Reader.pas)
(name → `skInterface`, non-zero id round-trips via
`FindClassIdxByRsmTypeId`, non-nil empty members; leakage guards:
`TMixedRec` stays `skRecord`, `TDerived` stays `skClass`).

**Interface METHODS are not surfaceable (recon, not pursued).** The
synthesized `skInterface` carries an empty `Members` list by design:
interface methods are abstract slots with no code, so the linker emits
**no `$28` proc** for `IDbgRecoverable.Marker` — only for the concrete
`TDbgRecoverableImpl.Marker` (verified: `IDbgRecoverable.Marker` is absent
from `DebugTarget.rsm`; only the impl-class method exists). Attaching
methods to the interface would require reverse-engineering the
**implements** relationship (`IDbgRecoverable → TDbgRecoverableImpl`) from
the unexplained bytes between the two `$2A` entries
(`… 12 47 | f9 da 04 36 00 20 00 00 c7 fd da 04 b8 02 26 14 2e | "TDbgRecoverableImpl"`)
and then back-mapping the impl's methods — a likely confident-negative,
deliberately not pursued. The static route delivers interface *name + id*,
not its method list.

**Owning-unit resolution** (only when same-comp $25 constants are
pending). The synthesized `EnumDef` needs the owning unit name. Two
decoupled steps (`HandleTypeRegistryRecord`):

* **Synthesis gate (tight, 1 KB):** synthesize an `EnumDef` only when a
  dotted proc sits within 1 KB of the `$2A`. This keeps the synthesis
  set tight — widening the gate floods the `EnumDef` list with non-enum
  `$2A` entries whose nearest proc is far (a 1 KB→64 KB widening alone
  took DebugTarget 132→166 synthesized defs). This gate decides *which*
  `$2A` synthesize; it is decoupled from the unit name below.
* **Unit name — the §4.18 `$70` introducer (§6.25 R2 closure):** for a
  gated entry, the owning unit is `SourceFiles[FCurrentSourceFileIdx]`
  — the `$70` source-file introducer the scan is currently inside, the
  SAME trusted declaring-unit anchor `HandleProcRecord` stamps onto
  procs (each unit's `$2A` block is preceded by its own `$70`
  introducer, §4.18). This is a structural O(1) lookup, not a search.
  It **replaced** a former 1 MB forward "name search" that hunted for
  the unit-init proc's dotted namespace and used a `T`/`E`/`I`+Upper
  naming-convention filter to reject method names — a crutch that
  overshot into unrelated namespaces, missed `C`-prefix method names,
  and fell back to a method when the init proc sat >1 MB out (the R2
  defect). The `$70` anchor fixes all three and retires the crutch. The
  rare early-RTL `$2A` with no preceding `$70`
  (`FCurrentSourceFileIdx < 0`) falls back to the nearby gate proc so
  the enum is **never dropped**; all such entries are phantom-filtered
  downstream (§7), so the fallback's quality is immaterial. (An earlier
  attempt that *dropped* the def when no clean unit name was found
  collapsed DPT.rsm 95→22 — never drop; §6.25.)

Pinned by
[Test.DPT.Rsm.Scanner.TestEnumDefsNotOverCollected32](../Test/Test.DPT.Rsm.Scanner.pas)
(no synth `EnumDef.UnitName` is a `TClass.Method`; DebugTarget's
sibling-unit `TStatus` resolves to its `DebugTarget.*` unit) and
[Test.DPT.Rsm.Taifun.TestTfwSynthEnumPhantomResidual](../Test/Test.DPT.Rsm.Taifun.pas)
step (5) (TFW: no surviving synth EnumDef carries a method-name unit).

The dispatcher does not advance `P` past the body (single-byte fallback
re-walks; harmless under tight shape checks).

`TRsmEnumDecoder.RecordTypeRegistry` then runs four jobs:

1. Bridge `primary → secondary` alias list — but only when the
   secondary candidate has been seen in a prior cross-unit `$25` record
   with the **exact same 2-byte secondary id** (filter via
   `FCrossUnitEnumIds`).
2. **Append a `(SecondaryLow, Primary, $2A file offset)` entry to
   `FLowByteEnumRefs`** when the secondary's LOW byte was seen by any
   prior same-comp $25 record (looser filter via `FCrossUnitLowBytes`).
   The $2A side routinely carries a HI byte the $25 side didn't (e.g.
   $25 registers `$002A`, the matching $2A surfaces `$072A`), so the
   exact-2-byte filter in job 1 rejects most same-comp cross-unit enums;
   this looser bridge captures them and the `$2C` field linker uses it
   via `FindNearestPrimaryByLowByte` to resolve enum-typed field bodies
   to their owning-unit primary (see §4.9).
3. Flush every pending same-comp $25 constant under the primary id, so
   `FEnumConstNames[primary:ordinal] := name`.
4. Synthesise an `EnumDef` from the pending buffer when an owning unit
   name was resolved (the §4.18 `$70` introducer above) — **but only if
   the buffered constants carry unique ordinals**. A genuine Delphi enum cannot have two
   elements sharing an ordinal, so a buffer with duplicate ordinals is
   not one enum but an over-collection of unrelated named-`const`
   families (e.g. `Winapi.SHFolder`'s `CSIDL_*` and `SHGFP_*` both start
   at ordinal 0; `Vcl.Controls`/`System.UITypes`' `cr*`/`mr*`/`vk*` runs
   merged under a `LongWord` alias `$2A` like `TColorRef`). Such a buffer
   is still flushed into `FEnumConstNames` (job 3) for `(typeId, ord)`
   lookup but produces **no** `EnumDef`. This duplicate-ordinal guard is
   the sole over-collection fence (the class-method unit-name rejection
   that once accompanied it was reverted — see the owning-unit note
   above and §6.25). Pinned by
   [Test.DPT.Rsm.Scanner.TestEnumDefsNotOverCollected32](../Test/Test.DPT.Rsm.Scanner.pas).

### 4.9 `$2C` field record (no separate `TRsmTag` constant)

One record per field of a class or record, in the block of the unit that
declares the struct. It is the **typed** source of member information:
name, type number, offset and the struct the field belongs to. (The
other source, the field tables of §4.13 / §4.14, gives names and offsets
only.) [`TRsmFormatALinker.LinkFieldsFromFormatA`](DPT.Rsm.FormatALinker.pas)
reads the records after the scanner and the struct discoverer are done.

#### The record

```
$2C  <NL: 1..254>  <Name>  <lead>  <type: varint>  <offset: varint>
     $9C  <item> ...  $FF

lead:
  $00 <flags> $00      a declared field
  $04 $00 $00          a captured variable (§4.22)
  $04 $00 $01 $04      a captured inline variable (§4.22)

item:
  $01 <sym>  <decl flags: varint>  <owner: varint>  [<message>]  [<attribute>]
  $09 <sym>  <varint>
  $08 <sym>  <len: varint>  <bytes>
  $17 <sym>  $02 <type: varint> $00
           | $14 <len: varint> <bytes> $00
           | $0C <byte> <zero-terminated text>
```

All numbers are prefix varints (§2).

* `type` — the field's type, a type number of the unit the record stands
  in (§4.17 "Type index").
* `offset` — the field's offset in the instance or record.
* `flags` — the member byte also found on constants declared inside a
  type (§4.6.1). `$02` on the fixture program's plain fields, `$00` for a
  property-backing field, `$10`, `$14` and others on larger programs
  (§6.33); only the two zero bytes around it are checked.
* `lead` of a captured variable — the field of a class the compiler
  makes for the variables an anonymous method captures (§4.22) begins
  like a variable record (§4.2 "Sub-record grammar": form, a zero byte,
  `n`, and `$04` when `n = 1`): `04 00 00` for a variable of the `var`
  list, a parameter (a `const` one too), `Self` and the link to the
  enclosing routine's class; `04 00 01 04` for an inline variable,
  whatever block declares it. No other lead that starts with `$04` occurs
  in the fixture files or in TFW (Win32 file: 5,186 and 223 records).
  What the `$04` says is not decoded (§6.69).
* `sym` — the field's own symbol number in its unit; every item of one
  record repeats it.
* **`$01` — the declaration.** `owner` is the type number, in the same
  unit, of the class or record the field belongs to. `decl flags` has bit
  23 set in every record seen (`07 00 00 08` is the 4-byte varint of
  `$00800000`, the "end marker" of earlier descriptions).
  * Bit 0 — `deprecated`. The message follows the owner as
    `<len: varint> <bytes>`.
  * Bit 1 — `platform`. Nothing follows.
  * Bit 31 (a 5-byte varint, `0F 00 00 80 8x`) — the field has an
    attribute. Behind the owner (and the message) follows
    `$02 <attribute type: varint> $00 <constructor: varint> $00`. Read
    only in this form, for an attribute without constructor arguments;
    with arguments more bytes follow that are not decoded (§6.69).
* **`$17 $02` — the declared type** when it is an alias of the type the
  record's `type` names: `FOwningThread: TThreadID` has `type` 9 and the
  item names 875 = `TThreadID`; an `Integer` field has the item with the
  number of `Integer`.
* **`$17 $14` / `$17 $0C`** — the type as text for the C++ header
  generator: `System::AnsiChar`, `char *` (`$14`), `TBytes
  System.SysUtils` (`$0C`).
* **`$08`** — text: the lines of a documentation comment (`///`) on the
  field; also seen with the content `NEXTGEN`.
* **`$09`** — one varint, the same value for all fields of one struct or
  group of structs (20, 75, 76, 371 … in the fixture). Meaning unknown
  (§6.69).

The items come in any order (`01`; `17:02 01`; `01 09`; `09 01`;
`09 01 17:02`; `08 01`; …). In the Win32 fixture file: 3,213 records
with `01` alone, 2,895 `17:02 01`, 313 `01 09`, 135 `09 01 17:02`, 99
`09 01`, 79 with an attribute, 71 `17:02 01 09`, 12 `17:14 01`, 9
`17:0C 01`, 8 `08 01`, 5 with `platform`. Of 353,719 candidates in
TFW.rsm (`$2C`, a name, `$00 x $00`, two varints, `$9C`) 353,667 read to
their `$FF` with this grammar; the remaining 52 carry an attribute with
constructor arguments.

Sample — `TUefItems.FUefOld: TUeColor deprecated 'use FUefAfterOld'`:
after the name (Win32 fixture) `00 02 00 28 12 9C 01 55 03 17 00 00 08
4C 20 'use FUefAfterOld' FF`: type 20, offset 9, symbol `55 03`, decl
flags `17 00 00 08` = `$00800001`, owner 38, message length 16.

[`TRsmFormatALinker.TryReadFieldRecord`](DPT.Rsm.FormatALinker.pas) reads
a candidate by this grammar. It demands one of the three leads, a non-zero
type number of at most four bytes, the `$9C`, the same symbol number in
every item and exactly one declaration with bit 23. It stops at the
first item it cannot read; the record counts when the declaration was
read before that point, and the hunt for the next `$2C` continues behind
the last item read. Requiring `$FF` directly behind the owner, as an
intermediate version did, rejects every record with a message, an
attribute or an item behind the declaration — about 12 % of TFW's
records.

> **Earlier readings.** The record was first described with fixed
> widths: a "field id" of two bytes (the first two bytes of the type
> varint — for a one-byte type number the second byte is the offset
> varint, "2 × offset"), a "terminator" `07 00 00 08` searched in a
> window (the decl flags), a "parent id" of two bytes behind it (the
> first two bytes of the owner varint — the "narrow encoding" with
> `$FF` as second byte is a one-byte owner followed by the closing
> `$FF`) and an optional `$FF` "prefix" (the previous record's closing
> byte). Section references to §6.33 and §6.9 elsewhere in this document
> use those terms.

#### Whose field: the owner

[`TRsmReader.FieldRecordOwner`](DPT.Rsm.Reader.pas) is asked for every
record (`TRsmFormatALinker.OnFieldOwner`). It finds the unit the record
stands in (`TRsmScanner.FindSourceFileAt`), takes the `$2A` entry with
the owner number in that unit's type table (§4.20) and looks for a
discovered struct of that name **inside the unit's byte range**
([`FindStructInRangeByUnitTypeName`](DPT.Rsm.Reader.pas): the name as it
stands; without a leading `.`, `{Unit}` or `@`; the part behind the last
dot outside `<…>` / `(…)` for a nested type). The answer is one of
(`TRsmFieldOwnerKind`):

| Kind | Meaning | What the linker does |
|------|---------|----------------------|
| `fokResolved` | the owner is this discovered struct | the record belongs to it |
| `fokNamedNoStruct` | the unit names a type with that number, but no discovered struct of the unit has the name | the record is **skipped** — no other rule may hand it to a neighbour |
| `fokUnnamed` | the unit is known but has no `$2A` entry with that number (a compiler-made type without a registry head) | fallback below |
| `fokUnknown` | the unit is not known, or its import list is not read completely | fallback below |

Fallback for the last two: the first two bytes at the owner are looked
up as a file-wide registry id (`FindClassIdxForRawId`), then the
block-owner index ([`BuildBlockOwnerIndex`](DPT.Rsm.FormatALinker.pas),
which pairs a unit's field blocks with its `$0E` record sentinels in
declaration order) is asked. Both answers are dropped when the unit is
known and the struct they name lies in another unit. These are the
rules the linker had before it read the owner number; file-wide 2-byte
ids collide between units (`$0391` is 18 different types in Test.Lib,
§6.33), which is why they come last and are confined to the unit.

`fokNamedNoStruct` has two causes: the struct was not discovered, or it
was discovered under its name **in another unit** — the discoverer
keeps one struct per name for the whole file (§6.67).

The unit System writes the registry name of an interface type that
begins with an underscore with an at-sign instead: type 326 of System is
`@CACHE_DESCRIPTOR` (and its aliases `CACHE_DESCRIPTOR`,
`TCacheDescriptor` with the same number), `_ShortStr` is `@ShortStr`.
The type information keeps the source name `_CACHE_DESCRIPTOR`, so
`FindStructInRangeByUnitTypeName` reads a leading `@` as `_` first.
Types of the implementation section (`_CopyRecordProcType`) and of other
units (`Winapi.Windows._LIST_ENTRY`) keep the underscore in the registry.

#### Members from the field records

A struct the discoverer registered **without a single field** takes its
members from its field records
([`TRsmFormatALinker.AddMemberFromFieldRecord`](DPT.Rsm.FormatALinker.pas),
decided once at the start of `LinkFieldsFromFormatA`): a class or record
declared with the type information of fields switched off
(`{$RTTI EXPLICIT FIELDS([])}`, §4.13) has no field table, while its
field records name every field with type and offset. Name and `offset`
of the record become the member; the sizes are the distances between
the offsets afterwards (`DeriveMemberSizes`). The `offset` of a field
record is the offset the type information gives — compared for the
records of the fixture with at least three fields whose field list
occurs once: 112 of 113 (Win32) and 111 of 112 (Win64) agree on every
field, the remaining one is the definition of a generic type
(`TValueMDataImpl<T>`) matched against an instantiation. For a class it
counts from the start of the instance (`TUefPlain.FUefKind` 4 / 8).

Members are added only for the owner kind `fokResolved`, only to a
struct that had no member at all (a record additionally needs a size
above 0, and the offset must lie inside it), and only when no member of
that name exists. A record without fields has the size 0; a class
without fields of its own has no field records.

A **class of captured variables** always takes its members from its
field records, whatever the discoverer listed for it: those members are
dropped first, and a field is told from another by name **and** offset
(§4.22 "Fields").

#### Typing the member

In the owner, the first member of that name without a type is filled:

1. `SourceFileIdx` and `UnitTypeIdx` (the raw bytes of the type varint)
   are stored whenever the unit is known. Every per-unit lookup starts
   from these two (§4.20).
2. [`TRsmReader.FieldRecordType`](DPT.Rsm.Reader.pas)
   (`TRsmFormatALinker.OnFieldType`) follows the type number to the
   declaration (`ResolveTypeDefinition`, §4.20: own type, or through the
   unit's import list to the declaring unit) and asks
   [`FindStructByTypeNumber`](DPT.Rsm.Reader.pas) for the struct of that
   `(DefUnit, DefNumber)`: it tries every `$2A` name of the number in the
   declaring unit's byte range first, and for an entry marked
   `IsInstance` (§4.20) falls back to [`FindInstanceStruct`](DPT.Rsm.Reader.pas),
   which locates the struct listed once in the file for that generic
   instance when its unit registers an `IsInstance` entry of the exact
   same `{Unit}Name<Arguments>` name (§4.21 "Instances of generic types").
   * A struct: `Member.TypeIdx` is that struct. This is the edge from a
     field to the class or record it holds — inline record, object
     reference, same unit or another one.
   * A pointer type whose definition names a record (§4.21):
     `Member.PointerTargetTypeIdx` is that record, whatever the pointer
     type is called. `Member.TypeIdx` stays 0, which is how the walker
     tells a pointer to a record from an inline record.
   * The definitions of the declaring unit were not found, and the name
     is a pointer alias bound to its record by the `P<X> = ^T<X>` rule
     of §6.19 (`FAliasToTargetTypeIdx`, a file-wide map by name):
     `Member.PointerTargetTypeIdx` from there. The branch is left for
     a unit without a run of definitions (§6.78).
   * Anything else declared: no struct type. The file-wide registry is
     **not** asked — the same bytes mean another type in every unit.
3. Only when the type could not be followed (unit unknown, declaration
   not located): the first two bytes of the type number against the
   file-wide registry and the alias map, as before.
4. `Member.PrimitiveTypeId`, the key of the evaluator's fixed formatter
   table, is taken from three byte shapes that fit the main program's
   records: the low byte of a one-byte type number when the declaration
   follows directly (`$04` string, `$0C` ShortString, `$1C` AnsiString,
   `$1E` WideString — §6.33), and the two bytes of the `$17 $02` item's
   type number when the record is 14 or 15 bytes long up to the decl
   flags (`$03FD` Integer, `$0401` UnicodeString, `$0425` Boolean,
   `$0429` Currency, …). The evaluator uses it only for a field whose
   type number resolves to no name (§4.20 consumer note).

A record's member is also marked **confirmed**.
[`PruneSpuriousMembers`](DPT.Rsm.FormatALinker.pas) then drops from every
class with at least one confirmed member the members no record
confirmed (the class field scan of §4.14 over-collects). Records are not
pruned, and a class without any confirmed member is left as it is.

> **The field → type edge is in the `.rsm`.** Earlier versions of this
> document (§6.34, §6.45) concluded that the type of a field declared in
> another unit "is not statically recoverable": the two bytes read as a
> field id matched no registry id, differed per parent for the same
> type, and no per-unit numbering was known. All three observations
> follow from the number being an index into the unit's type list:
> `TComputer.OS` is type *n* of `TComputer`'s unit, and import *n* of
> that unit names `TComputerOS`. Pinned on the fixture
> (`TXAdresse.Anschrift → TXAnschrift`, `TComplexRec.CxR1 → TCxRec1`,
> `TWithHeader.WhdrHeader → TWhdrHeader` in
> `Test.DPT.Td32.Reader.Td32AndRsmResolveCrossUnitMemberTypeEdge`, where
> the TD32 reader gives the same answers) and on TFW (`TComputer.OS →
> TComputerOS`, `TUser.RecHeader → TRecHeader` in
> `TestTfwFieldTypesAgreeWithTd32`; `TComputerOS` in
> `TestComputerLocalRecordBridgePreconditions`). The comparison with
> TD32 over whole files is in §6.45, the coverage counts in §6.67.

#### §6.33-C: member-name-set attribution

A block of records whose owner could not be named by any rule above is
still attributed when its field-name **set** matches exactly one
discovered struct that has no typed member yet.
[`BindUnresolvedWideBlocksByMemberNameSet`](DPT.Rsm.FormatALinker.pas)
runs after the prune:

1. Every struct without any typed member is indexed by its sorted
   member-name set, once for the whole file and once per unit, with a
   collision count.
2. The records are grouped into blocks (a block starts at a record not
   directly preceded by a record's closing `$FF`).
3. A block whose name set matches exactly one such struct gives each
   matching member the record's unit type index (when struct and block
   are in the same unit) and the `PrimitiveTypeId` of step 4 above.
   Ambiguous and unmatched blocks are skipped.

On Test.Lib this was the only way to the fields of `CJwksValidator`
(name set `FCache|FExpectedAudience|FExpectedIssuer|FExpectedProductId|
FExpectedTenantId`, unique among 14,405 classes) while the owner was read
as a colliding 2-byte id. Pinned by
[Test.DPT.Rsm.Taifun.TestWideBlockNameSetBindsCJwksValidatorStrings](../Test/Test.DPT.Rsm.Taifun.pas)
and the record shape by
[TestExpectedTenantIdFieldRecordShapePinned](../Test/Test.DPT.Rsm.Taifun.pas)
(both need the Test.Lib corpus); the managed-string ids by
[Test.DPT.Rsm.Reader.TestManagedStringFieldIdsOffsetIndependent32](../Test/Test.DPT.Rsm.Reader.pas).
How many blocks still reach this pass now that the owner number is read
has not been counted (§6.67).

#### Fields without a record: `F<X>` → `P<X>`

[`BindPointerAliasMembersByNameConvention`](DPT.Rsm.FormatALinker.pas)
is the last pass. A member that has no type of any kind **and no unit
type index** (so no field record was read for it), and whose name is
`F` + an upper-case letter, gets `PointerTargetTypeIdx` when a pointer
alias `P<rest>` exists and is bound to `T<rest>`. It is a naming
convention kept for members the record pass does not reach; a member
with a record is typed by its declared type (`TFormAd.FAd: PAd` in TFW
— `TestTfwPointerAliasFAdBindsToTAd` asserts the type name `PAd`).

#### Pins

* `Test.DPT.Rsm.UnitEnums.TestRecordFieldTables32/64` — `TUefBare` and
  `TUefBareClass` (declared with `$RTTI EXPLICIT FIELDS([])`) get their
  members from the field records, at the offsets of `TUefBareTwin`, typed
  like any member; `TUefAfterBare`, which follows `TUefBare`, keeps
  exactly its own two (leakage guard). `_CACHE_DESCRIPTOR._Type` and
  `_SYSTEM_LOGICAL_PROCESSOR_INFORMATION.Cache` pin the at-sign name.
  `TestRecordFieldTablesLive32/64` reads the values in a running fixture.

[Test.DPT.Rsm.UnitEnums](../Test/Test.DPT.Rsm.UnitEnums.pas), fixture
unit `DebugTarget.UnitEnums.Fields`:

* `TestFieldRecordItems32/64` — `TUefItems` declares one field per item
  form: `[Volatile]`, `deprecated` with a message, `platform`, an alias
  type, a documentation comment, `TBytes`, `PAnsiChar`. All ten members
  are present with their type names and ascending offsets, the field
  **behind** each special one included, and the count is exact (leakage
  guard: nothing from the neighbouring types).
* `TestFieldStructTypes32/64` — an inline record, a pointer to a record,
  an object reference and an `Integer`: struct, pointer target, struct,
  and no struct.
* `TestEnumFieldsOfOddStructsResolve32/64` — fields of a generic class,
  a nested class, an anonymous record, a record with more than 32
  fields and a class with a 128-byte name.
* `TestFieldItemsLive32/64`, `TestEnumFieldsOfOddStructsLive32/64` —
  the same through `evaluate` in the running fixture.

The two leads of captured variables are pinned by
`Test.DPT.Rsm.Closures.TestFieldRecordLeads32/64` and
`TestTwinInlineVariables32/64` (§4.22).


### 4.10 `$63` SCOPE_END

A single byte. Closes the active proc scope **only when**
`FScanSeenLocalSinceProc` is True (see
[`TRsmScanner.ScanSymbolStream`](DPT.Rsm.Scanner.pas)'s SCOPE_END
arm). The guard
prevents incidental `$63` bytes in the proc's address payload (the
`$A0` sub-form's payload is ~18 bytes of arbitrary data that routinely
contains `$63`) from prematurely closing the scope before
`Self`/params/locals have been read.

Note: `$63` is a regular byte that happens to be the chosen tag, so it
collides with the literal letter `c` (ASCII `$63`) in identifier
characters too. The `SeenLocalSinceProc` guard plus the
single-byte-advance fallback keep this tolerable only as long as every
record inside a proc scope is consumed as a whole: an unconsumed record
whose name contains a `c` closes the scope. That happened with
proc-local constants until their `$25` form was decoded (§4.6.1).

`$63` is followed by a short **scope trailer** that no handler consumes
(§6.50). Shapes seen behind the `$63` of the fixture routines:

```
9C 01 <varint> 07 00 00 08 <varint> FF      method
9C 11 <varint> <varint> FF 6B 9E <varint>   nested routine
9E <varint>                                 plain routine
```

The varints are symbol indices, so the trailer's last byte is arbitrary
— `$28` in the capture that produced issue #21's phantom proc (§4.1).

### 4.11 Class trailer pattern (no tag byte — discovered by shape)

Classes are not introduced by a `$0E` sentinel; instead the
`TRsmStructDiscoverer.Run` byte walker recognises them by a duplicated
length-prefixed name with a `$07` type tag between, after a 4-byte
(Win32) or 8-byte (Win64) zero pad:

**Win32 trailer**:
```
<NL>  <name>  04 00 00 00  07  <NL>  <name>  58 00 00 00
```

**Win64 trailer**:
```
<NL>  <name>  08 00 00 00 00 00 00 00  07  <NL>  <name>  C8 00 00 00 00 00 00 00
```

The duplicated length-prefixed name with the `$07` tag between is the
stable cross-platform marker. The constant DWORDs (`$58` / `$C8`) at
the end are the class-record size pointers but are not used by the
discoverer.

**For classes that declare methods**: the method records sit between
the first class-name and the trailer, pushing the trailer past the
tight `NameEnd + 4` / `NameEnd + 8` offsets. The discoverer falls back
to `FindClassTrailerWithin` which scans up to **16 KB** forward for the
trailer pattern ([StructDiscoverer.pas:597-648](DPT.Rsm.StructDiscoverer.pas#L597-L648),
call site [#L723](DPT.Rsm.StructDiscoverer.pas#L723)). The method-block
header is a **small DWORD at NameEnd+1..+4 whose high three bytes are
zero** (`+2..+4 = 0`; the low byte at `+1` is the actual record count /
size and varies per build — observed `0x1D` on the deployment build's
`TFormAd`). The type-record region's same-name occurrence has non-zero
garbage at all four bytes, so the high-three-zero filter cleanly
separates the two. Note: an earlier version of this filter also
required `+1 = 0` and happened to work on the C:\MSE\TFW corpus where
that byte was incidentally zero — but missed every method-bearing class
on builds emitting a non-zero count.

The 16 KB window (raised from an earlier 8 KB) is needed because a
class's method block can be large — `TFormAd` (~12.6 KB) and RTL
`TStream`/`TWriter` exceeded 8 KB and so were never discovered. But the
window cannot simply be widened: a class name occurs many times in the
stream, and an earlier *spurious* occurrence that also passes the
4-zero method-header gate can, with a wide window, reach and **steal a
far class-def's trailer**, winning the `FindClassIdxByName` dedup with
the wrong anchor (this regressed `TComponent` field discovery on
DebugTarget). So `FindClassTrailerWithin` aborts when it meets a
**closer same-name occurrence that is itself class-def-shaped** (4-zero
header, or the tight `04 00 00 00 07` / Win64 `08…07` marker via
`SecondNameMatchesBytes`) — the trailer belongs to that nearest
class-def, not a far one. Correctness is therefore window-independent;
16 KB is only the perf/coverage balance (`DiscoverAndParseAllStructs`
~20 s vs the 45 s budget; 64 KB was ~54 s). Pinned by
`Test.DPT.Rsm.Taifun.TestTfwClassInstanceFieldResolves` (TFormAd
discovered) with `TestMcpEvaluateInheritedFieldViaVmtWalk` (TComponent
not mis-anchored) green on both platforms.

**Name-convention-free candidate gate (§6.31 closure).** The byte-walk's
cheap pre-filter (`IsClassNameCandidate`) used to require the candidate's
first byte be `'T'` ("every class/record name we care about starts with
T"). That silently dropped every non-`T` class — `C`-prefixed
(`CJwksValidator`, `CTestJwksValidator`), `E`-prefixed exceptions, etc. —
so their fields never resolved in `evaluate`. The gate is now
convention-free: it admits any candidate that carries a **structural
anchor** near the name (the `$07` class-trailer marker at `NameEnd+4`/`+8`,
the method-block 3-zero header, or the `$0E` record sentinel before it),
not a particular first letter. The `'T'` gate was, however,
*load-bearing for performance* — it kept the per-byte-position printable
scan and the 16 KB forward scan rare. To stay fast convention-free, `Run`
**precomputes a sorted index of every class-trailer marker position**
(`TrailerStarts`, one O(N) pass using LE-DWORD reads of the
`04 00 00 00 07` / `08…07` prefixes), and `FindClassTrailerWithin` then
**visits only the markers inside a candidate's window** (binary-searched
via `LowerBoundTrailer`) instead of byte-scanning it; the closer-same-name
defer (§6.16) is bounded by the matched trailer. Net result:
`DiscoverAndParseAllStructs` on TFW is ~10 s — *faster* than the ~14 s
`'T'`-gated baseline — so the `Tfw` per-phase budget is **unchanged**.
Pinned by `TestNonTPrefixClassDiscovered32/64` (DebugTarget's
`CNonTPrefixHost` discovered with fields; neighbour `TInner` still
found) and `TestLargeBinaryNonTClassDiscovered`
(`CJwksValidator.FExpectedTenantId @16` in the 172 MB `Test.Lib.rsm`).
This is the first of the reader's naming-convention crutches to be
retired; the `IsPrintableAscii` charset and the §4.15 `F`/`T` field-name
bridges remain conventions for later increments.

Within the trailer-finding loop, the **two bytes immediately before**
the class name's length byte are captured as `ParentRawId`:

```
<parent-id-lo>  <parent-id-hi>  <NL>  <name>  ...
```

This 16-bit id is non-zero only when the class declares a **cross-unit
parent** (e.g. user class inheriting `TComponent`); same-unit
inheritance leaves these zero and is resolved by
`TRsmClassParentDeriver`'s layout heuristic.

### 4.12 `$0E` / `$16` record sentinel (no length-prefixed body)

```
$0E  <NL: u8>  <RecordName>  <type information of the record, §4.13>
$16  <NL: u8>  <RecordName>  <the same, for a record with the operators Initialize / Finalize>
```

The byte and the name are the head of the record's run-time type
information (`TTypeInfo`: kind, name): `$0E` is the type kind
`tkRecord`, `$16` is `tkMRecord`, the kind of a record that declares the
operators `Initialize` / `Finalize` ("managed record"). `$07` in the
class trailer (§4.11) is `tkClass`.

Recognised by `TRsmStructDiscoverer.Run` when the byte before a
length-prefixed identifier is one of the two
(`TRsmTag.RECORD_SENTINEL`, `TRsmTag.MANAGED_RECORD_SENTINEL`; the byte
is the structural anchor the §6.31 convention-free gate keys on — no
first-letter assumption). Records have NO trailer pattern. The sentinel
alone is weak — the byte also occurs as a length or inside other data —
so a record is only registered when the bytes behind the name read as a
field table (§4.13).

Before `$16` was accepted, managed records were not listed at all
(`TLightweightMREW`; TFW has 9 of them, e.g. `TTblQueryEnumerator`).
Pin: `TUefManaged` in `Test.DPT.Rsm.UnitEnums.TestRecordFieldTables32/64`
(members, enum type of a member, kind `skRecord`) and
`TestRecordFieldTablesLive32/64`.

### 4.13 Field table of a record (type information behind the record name)

Behind the name the symbol file holds the record part of the run-time
type information (`TTypeData` of `tkRecord`), with every pointer the
linker would fill in left zero:

```
<size: u32>
<managed count: u32>  { <type ref: ptr = 0>  <offset: ptr-sized> }      fields the compiler must finalise
<operator count: u8>  { <operator: ptr = 0> }                           0 for a plain record, 4 for TLightweightMREW / TUefManaged
<field count: u32>
{ <type ref: ptr = 0>  <offset: ptr-sized>  <visibility: u8>  <NL>  <name>  <attribute data> }
<attribute data of the record>
<method count: u16> ...
```

* `ptr` is 4 bytes in a Win32 file and 8 in a Win64 file. The width is
  not stored; [`TryReadRecordFieldTable`](DPT.Rsm.StructDiscoverer.pas)
  tries 4, then 8, and a width counts only if every entry reads cleanly
  with it (zero type reference, an offset inside the record, a
  visibility of 0..3, a printable name, well-formed attribute data) and
  the attribute data of the record follows the last entry.
* `visibility`: 0 private (also strict private), 1 protected, 2 public,
  3 published.
* `attribute data` (`TAttrData`): a 16-bit length that counts itself,
  then per attribute `<attribute type: ptr = 0> <constructor: ptr = 0>
  <argument length: u16> <arguments>`. No attribute: `02 00`
  ([`AttributeDataLength`](DPT.Rsm.StructDiscoverer.pas)).
* Every field has its own offset. The size of a member is the distance
  to the next higher offset; the last one reaches to `size`. Fields of a
  variant part share an offset and keep the size 0.

**Field count 0** has two meanings, told apart by `size`:

* `size = 0` — a record without fields (`_TP_WAIT`, `TUefEmpty`).
* `size > 0` — a record declared with the type information of fields
  switched off (`{$RTTI EXPLICIT FIELDS([])}`): `TUefBare` has the size
  16 and no table. Its fields are in the field records only (§4.9,
  "Members from the field records").

Both are registered with an empty member list and `TRsmClassInfo.Size`.

Counted over every `$0E` / `$16` byte followed by a name of struct-name
characters (first occurrence per name):

| File | table with fields | count 0 | no table |
|------|-------------------|---------|----------|
| DebugTarget Win32 | 1,017 + 2 (`$16`) | 18 | 13 + 4 |
| DebugTarget Win64 | 1,033 + 2 | 17 | 1 + 8 |
| TFW Win32 | 10,339 + 9 | 13,738 | 336 + 200 |
| TFW Win64 | 10,320 + 9 | 13,770 | 174 + 235 |

Every candidate without a table is a coincidence (`Ym`, `Winapi.PropSys`
behind a length byte `$0E`, pieces of mangled names); no record needs
another reading. The 13,738 records of TFW with the count 0 are almost
all instantiations of generic collection types declared with the type
information switched off (`TIteratorBlock<…>.TItem`,
`TCollectionThunks<…>`, `THashMapInnerCollection<…>.TEnumerator`).

> **What this replaced.** The table was first read as a pattern:
> `$02 <NL> <name> $02 $00 <last-flag> $00 $00 $00` per field (the
> visibility byte `$02` of a public field, the name, the attribute data
> `02 00`, and the zero type reference of the next entry — or, at the
> last field, the attribute data of the record and the method count),
> the "next offset" behind it (the offset of the next entry), found by
> scanning up to 4 KB forward from the name, and a "simple-shape header"
> of `17 + N * 8` / `25 + N * 16` bytes (size, managed count and
> entries, operator count, field count, the first entry's type
> reference and offset). That walk only saw public fields without
> attributes, and for a record with the field count 0 it ran on into
> the type information of the **next** record and registered that
> record's fields under the first one's name. It is removed.
> `RsmIsValidFieldTypeinfoPrefix` (the 6 bytes behind a field name)
> remains in [DPT.Rsm.BufferIO.pas](DPT.Rsm.BufferIO.pas) for the tests
> that pin those bytes
> ([TestTfwSimpleRecordHeaderCoversTfwRecords](../Test/Test.DPT.Rsm.Taifun.pas),
> [TestSimpleRecordHeaderFieldCount32/64](../Test/Test.DPT.Rsm.Scanner.pas)).

Pins: `Test.DPT.Rsm.UnitEnums.TestRecordFieldTables32/64` — `TUefEmpty`
has no members and `TUefAfterEmpty` exactly its two; `TUefGuarded`
(private field, attribute, method) in `TestFieldRecordItems32/64`.

### 4.14 Format-B field record (for classes, between fields and class trailer)

For **classes**, the field walker is **backward**, not forward —
`TRsmStructDiscoverer.ScanFieldsBackwardFromClassName`. Each field
record has the shape:

```
<DWORD field-offset>  <NL: u8>  <field-name>  $02 $00 <section-flag> $00  <pad..>
```

The DWORD must satisfy `1 <= Off <= $FFFF`: high two bytes zero, and
`Off = 0` is reserved for the VMT pointer (no real class field can
sit at offset 0). The backward window is bounded by `ScanWindow =
64 KB` upward but capped at the previous class's anchor
(`AMinStartOff`) to prevent cross-class leakage.

Up to `MaxFields = 2048` candidates are captured per class. This cap
exists only to bound the `O(Count^2)` overlap-reject and offset-sort
loops; cross-class leakage is prevented by `AMinStartOff`, **not** by
the cap. It must be generous: large legacy VCL forms carry far more
fields than intuition suggests — TFW's `TFormAd` has ~496 (published
controls + strict-private `F`-fields), and the historical `128` cap
silently truncated the list to the earliest-positioned 128, dropping
`FAd` (offset `0x0C5C`) and every later private field. That was the
live `evaluate("Self.FAd")` failure on `Tfw.Ad.Form:2274`; pinned by
`Test.DPT.Rsm.Taifun.TestTfwClassInstanceFieldResolves` (TFormAd.FAd
resolves at `0x0C5C`, with a leakage guard asserting the neighbouring
`TAdPriorityInfo.FPriorityInfoGUID` does not bleed in).

**What the entries are**: the class's extended field table of the
run-time type information (`TVmtFieldExEntry`), pointers left zero:

```
<visibility: u8>  <type ref: ptr = 0>  <offset: u32>  <NL>  <field-name>  <attribute data>
```

`visibility` and `attribute data` are as in §4.13 (0 private, 1
protected, 2 public, 3 published; `02 00` without attributes).

**Structural anchor**: the 4 bytes immediately after `<field-name>`
must form `$02 $00 <x> $00` — the attribute data `02 00` of this entry,
then the **visibility byte of the next entry** and the first byte of its
type reference. Byte +2 was first taken for a marker of the field
itself; it is the next field's visibility, and the field's own stands
in front of its entry. `TestVisibilityMarkerTaxonomy32` reads both for
the fields of `TNoFPrefixHost` (one per visibility section, in
declaration order private, strict private, protected, protected,
strict protected, public, published):

| Field | own visibility (byte in front of the entry) | byte +2 behind the name |
|-------|---------------------------------------------|-------------------------|
| private, strict private | 0 | visibility of the following field |
| protected, strict protected | 1 | " |
| public | 2 | " |
| published | 3 | " |
| last field of the class | as declared | 0 or 2 — first byte of what follows the table |

The earlier table ("`$00` terminal or private, `$01` strict private /
protected, `$02` strict protected / public, `$03` public in `$M+`
classes") was this column shifted by one field.

The walker predicate accepts `byte+2 in [$00..$0F]` -- looser than
the observed set so future visibility additions (interface fields,
class-helper-added members, ...) surface as discovered phantoms
rather than as silently dropped fields. The surrounding bytes 0/1/3
of the anchor still pin the shape tightly. This
is the same anchor's leading 4 bytes that the forward record-field
walker validates via `RsmIsValidFieldTypeinfoPrefix` (which checks 6
bytes). The shorter
4-byte form is used here because the terminal field of a class that
declares methods carries non-zero data at byte +4 of its typeinfo
(e.g. `TDerived.FDerivedLabel` ends with `02 00 00 00 01 00 BC 00 ...`);
a strict 6-byte check would drop those fields. The 4-byte anchor plus
the `Off > 0` floor proved sufficient on the DebugTarget + TFW corpus
to filter every phantom match (the known case being the
`<00 00 00 00> 04 Self <typeinfo>` byte sequence that every method-
bearing class emits via its implicit `Self` register-var record). See
[StructDiscoverer.pas:224-261](DPT.Rsm.StructDiscoverer.pas#L224-L261)
for the implementation and
[Test.DPT.Rsm.Scanner.TestNonFPrefixClassFieldsDiscovered32/64](../Test/Test.DPT.Rsm.Scanner.pas)
for the cross-platform pinning test (TNoFPrefixHost surfaces non-F
fields, TDerived/TClassFieldHost keep their terminal fields, no class
acquires a phantom `Self`).

The backward walker tends to **over-collect** (the window is wide and
matches every `<DWORD-off> <namelen> <name>` triple that passes the
4-byte anchor), so the Format-A linker's `PruneSpuriousMembers` runs
as a post-process to drop members that the `$2C` records never
confirmed (see §4.9 and
[DPT.Rsm.FormatALinker.pas `PruneSpuriousMembers`](DPT.Rsm.FormatALinker.pas)).

> **The field block IS preceded by an own-field COUNT — but it cannot
> tighten the `ScanWindow`.** Immediately before the first (offset-4)
> field record sits `<count:u16> 02 00 00 00 00`, where the `u16` is the
> number of the class's OWN fields. Verified across distinct counts:
> `TInner`=2, `TOuter`=3, `TClassFieldHost`=3, `TWithRec`=5,
> `TDeepDerived`=1, `TMyComp`=1 (pinned by
> [Test.DPT.Rsm.Scanner.TestClassFieldBlockOwnFieldCount32](../Test/Test.DPT.Rsm.Scanner.pas)).
> This is the "length" the 64 KB backward `ScanWindow` heuristic stands
> in for — but it is **not usable as a scan bound**, because the intro's
> `02 00 00 00 00` is byte-identical to the inter-field separator: a
> non-terminal field ends `… 02 00 <flag=02> 00`, so the seven bytes
> before the *next* field's offset-DWORD read as `02 00 02 00 00 00 00`
> — i.e. a spurious "count = 2" followed by the same `02 00 00 00 00`.
> The genuine count is therefore only distinguishable **at field 1**, and
> field 1 cannot be located by pattern alone (that is exactly what the
> backward walk is trying to find). So the count can *validate* an
> already-bounded run but cannot *bound* the scan; the `ScanWindow` +
> `AMinStartOff` + `PruneSpuriousMembers` remains the robust collector.
> (The decode is recorded as knowledge by the pin above; the negative is
> the reason this heuristic window stays.)

> **Superseded in part (§4.9).** The two notes below describe the reader
> before the field records were read by their grammar. A field of a
> record has a field record like a field of a class; its type number is
> followed to the declaration of the type, so a record-typed field gets
> `Member.TypeIdx` and a pointer-alias field `PointerTargetTypeIdx`
> wherever the owner of the record resolves (fixture: 405 of 405 fields
> that TD32 types with a uniquely named struct and the reader lists). The name-based
> fallbacks described here still exist in the evaluator and are reached
> only by members that stayed untyped.
>
> **Consumer note — `Member.TypeIdx = 0` is the common case for
> record-typed fields.** The Format-A linker populates
> `Member.TypeIdx` for class-typed fields that resolve to a
> registry-known class, but for **record-typed** and
> **pointer-to-record** fields it leaves `TypeIdx = 0` (the `$2C`
> payload is present but not translated into a usable type id, since
> records share `TypeIdx` with `Classes[]` only via the file-offset
> token, not the 2-byte registry id space). The dotted-walk evaluator
> therefore needs a **name-based fallback** at hops where the
> previous segment was a pointer-to-record (e.g. TFW's
> `TFormAd.FAd: PAd = ^TAd`; DebugTarget's
> `TPtrToRecHost.FRecPtr: PMixedRec`). At the next hop the class-hop's
> `ReadRuntimeClassName` fails on the dereferenced pointer (records
> have no VMT), and the walker falls back to searching `FClasses` for
> a record whose `Members` contain the next segment name. If exactly
> one record matches, `ObjPtr` is treated as that record's base
> address and the hop proceeds as a record-hop. Pinned by
> `Test.DPT.MCP.Server.TestMcpEvaluateClassFieldPointerToRecordDeref`
> against `TPtrToRecHost.Probe` (DebugTarget.dpr:678,
> `FMixedInt = $1F2E3D4C`). After the §6.19 closure (see below)
> the fallback is no longer reached for canonical Delphi pointer
> aliases — it now serves as the backup for non-canonical aliases
> (e.g. a hypothetical `PFoo = ^TBar` that breaks the strict
> `P<X> = ^T<X>` naming convention) so the unique-match guard still
> protects against silent wrong-record picks for those.
>
> **§6.19 closure — pointer-alias TypeIdx binding via the
> `P<X> = ^T<X>` convention.** Two pins:
> `Test.DPT.MCP.Server.TestMcpEvaluateAmbiguousMemberNameDisambiguation`
> (DebugTarget, `$2C`-driven path) and
> `Test.DPT.Rsm.Taifun.TestTfwPointerAliasBindingDiagnoses` (TFW,
> name-convention bridge for `$2C`-less strict-private fields).
> Three pieces of work, all needed:
>
> 1. **`ScanTypeRegistry` captures pointer aliases.** The first-byte
>    filter now accepts both `T` and `P`. For each `P`-prefixed
>    entry whose name is followed by an uppercase letter — the
>    Delphi-canonical shape — the linker strips the leading `P`,
>    prepends `T`, looks the result up in `FClassByName`, and stores
>    the alias's raw id → target record's `TypeIdx` in a new
>    `FAliasToTargetTypeIdx` map. `FRsmTypeIdToClassIdx` is
>    intentionally NOT touched here so a pointer-to-record field's
>    `TypeIdx` stays 0 (the dotted walk uses that to distinguish
>    pointer-to-record from inline record).
> 2. **`LinkFieldsFromFormatA` populates `PointerTargetTypeIdx` for
>    fields whose `$2C` body carries a pointer-alias id.** When
>    `FindClassIdxForRawId` fails the linker consults
>    `FAliasToTargetTypeIdx` and writes the matched target's
>    `TypeIdx` to `Member.PointerTargetTypeIdx`. Covers DebugTarget's
>    `TPtrToRecHost.FRecPtr: PMixedRec` and any field of any class
>    whose `$2C` record the linker actually sees.
> 3. **`BindPointerAliasMembersByNameConvention` covers the
>    `$2C`-less case.** TFW's strict-private F-prefixed instance
>    fields (`TFormAd.FAd: PAd`) are NOT emitted as `$2C` records —
>    only the backward Format-B scan picks them up, and that carries
>    no type information. A new post-process pass after
>    `LinkFieldsFromFormatA` walks every Member where TypeIdx /
>    PrimitiveTypeId / PointerTargetTypeIdx are all 0 and the name
>    starts with `F` + uppercase. If `FTypeIdByName[lower('P' +
>    suffix)]` returns a hit AND that alias has a registered target
>    in `FAliasToTargetTypeIdx`, the member's `PointerTargetTypeIdx`
>    is set to that target. The combined F-name + matching P-alias
>    condition is what keeps the pass from over-binding (`FName:
>    AnsiString`, `FCount: Integer`, etc. have no matching P-alias
>    in the registry).
>
> The consumer in `DPT.Debugger.EvaluateVariable` sees
> `PointerTargetTypeIdx != 0` between segments AND
> `I < High(Segments)` (non-terminal — the terminal-segment guard is
> what makes `evaluate Self.FAd (int)` correctly return the FAd
> pointer value rather than the first DWORD of the dereferenced
> record). On a non-terminal hit it dereferences `FieldAddr` via
> `ReadTargetPointer`, sets `PrevContextIdx` from the target
> record's `TypeIdx`, and the next segment goes through the normal
> record-hop branch — the §6.18 name-based fallback is bypassed
> entirely for canonical aliases. TFW's `Self.FAd.Land` resolves
> through this path now: live `evaluate Self.FAd.Land (type=int)`
> returns `0` = `ltInland` ordinal, matching the manual
> `read_memory` ground-truth byte at `[FAd + 0x169D]`.
>
> **§6.36 closure — record-context bridges for cross-unit record
> locals and inline NESTED records (no usable type id anywhere).**
> A value-type record **local** of a cross-unit type carries no
> resolvable type id at all (`AdrLoc: TXAdresse` decodes with
> `Local.TypeIdx = $1EA5`, a per-binary alias that resolves to no
> registry struct), and a record-typed **member** of another record
> (`TXAdresse.Anschrift: TXAnschrift`) carries `Member.TypeIdx = 0`
> (the record-field-id-is-zero gap above). The id-based priming
> (`FindClassIdxByRsmTypeId` / `FindStructByTypeIdx`) therefore can't
> establish record context at either hop, and a record has no VMT for
> the §6.32 priming to lean on. Two structural bridges in
> `DPT.Debugger.EvaluateVariable` close it, both unique-match-guarded
> like §6.18/§6.19:
>
> 1. **First hop (record local — inline OR pointer).** When the first
>    segment is a local whose id resolves to no record AND the
>    global-proximity fallback can't apply (locals have no `$20` file
>    offset), `FindRecordsByMemberName(Segments[1])` returns the records
>    that declare the accessed field name; if exactly one is a record, it
>    is the local's (pointed-to) type. Recovers `AdrLoc` → `TXAdresse`
>    via the field `Anschrift`.
>    A **typed-pointer** first segment (`CxPtr: PComplexRec := @CxLoc`)
>    resolves the same record TYPE here, but its slot holds a *pointer to*
>    the record, not the record inline — so the record-hop base must be
>    `*Addr`, not `Addr`. The cross-unit pointer alias is the same
>    unresolvable §4.2 per-proc id (`CxPtr`'s `$1EB1` ≠ `PComplexRec`'s
>    registry id `$8E80`), so there is no type-based "this is a pointer"
>    signal. The walk **probes at runtime**: gated to `FirstSegIsLocal`
>    (a record-typed *global* is always inline at its VA, and some have a
>    live pointer as their FIRST field — e.g. `GGlobalPrim.FAnsi`, an
>    `AnsiString` — whose readable target would otherwise trip the probe),
>    if the slot contents form an address from which the ENTIRE record
>    reads back, the slot is a pointer and `FieldAddr` is set to `*Addr`.
>    An inline record local's first-field bytes (`CxLoc.CxR1.C1Int =
>    $C1C1C1C1`, or `AdrLoc.Name`'s shortstring length+chars) are
>    virtually never a readable record-sized region, so the inline case
>    keeps `Addr`. Pinned by
>    `Test.DPT.MCP.Server.TestMcpEvaluateComplexRecordAndTypedPointer`
>    (`CxPtr.CxR1.C1Int` etc. must match the `CxLoc.*` reads).
> 2. **Nested hop (inline record member).** When a member resolved
>    via the record-hop branch carries no type id (`TypeIdx = 0`,
>    `PointerTargetTypeIdx = 0`) yet the walk continues, it must be a
>    nested inline record. `FindRecordBySizeAndMemberName(Member.Size,
>    Segments[I+1])` matches on the member's `Size` AND the next field
>    name; a unique hit primes the next record-hop. The size match is
>    **alignment-padding-tolerant**: the member's slot size is the gap to
>    the next field in the PARENT, which can exceed the nested record's
>    own extent by up to 7 bytes of padding the parent inserts to align a
>    following field (`TComplexRec.CxR2`'s slot is 12 though `TCxRec2` is
>    8 bytes, because the Int64-bearing `CxR3` must start 8-aligned). The
>    match accepts `nestedExtent <= slotSize` with `slotSize - nestedExtent
>    < 8`; the unique member-name match + `MatchCnt = 1` guard still
>    protect against a wrong-record pick. (`TXAdresse.Anschrift.Size = 112`
>    = `TXAnschrift`'s `61 + 51` exactly — the pre-padding shortstring
>    fixture that masked this until the aligned `TComplexRec` surfaced it.)
>    `FieldAddr` already points inline at the nested record's base (the
>    record-hop advanced it by `Member.Offset`, no deref), so only the
>    context needs priming.
>
> Note the controlled DebugTarget fixture also surfaced the §6.36
> offset-side decode (the then "Shape C", §4.4 history note): `AdrLoc`'s
> frame offset itself
> failed to decode before that fix, so the address was wrong on top of
> the context-priming gap — both had to land for the dotted walk to
> reach `TXAnschrift.Str`. Pinned end-to-end by
> `Test.DPT.MCP.Server.TestMcpEvaluateCrossUnitRecordLocalDottedWalk`
> (`AdrLoc.Anschrift.Str` = "Hauptstr.", with `AdrLoc.Name` = "Firma X"
> and `AdrLoc.Anschrift.Ort` = "Berlin" as nested-layout leakage
> guards). The Test.Lib manifestation (where the address DID decode but
> the type auto-detected as a stray enum/record) is the same end-user
> symptom reached by a different internal path; the bridges fix both.
>
> **Design limit — these record fields need an explicit `type=`; the
> no-type auto-detect cannot infer them.** The bridges above fix the
> *navigation* (the dotted walk reaches the right address), but
> `AutoDetectFormatterName` still cannot infer the terminal *type* of a
> cross-unit record local or its fields, because the RSM carries no
> usable type id for them: the record local's per-proc id is the
> unresolvable §4.15 alias (`AdrLoc` → `$1EA5`, resolves to no struct),
> and the record-field records the scanner captures hold **no primitive
> type id** — a `string[N]` field's record is just
> `$02 <NL> <name> $02 $00 <last-flag> $00 $00 $00` plus the size DWORD
> (verified byte-level on `TXAnschrift.Str`/`Ort`; the §6.33
> primitive-id decode applies to *class* `$2C` field records, which these
> inline record fields don't get). So `evaluate AdrLoc.Anschrift.Str`
> with no `type=` falls back to **int** (it reads the correct field
> bytes — `$75614809` = `09 'H' 'a' 'u'` — just under the wrong
> formatter), and bare `evaluate AdrLoc` **declines** with
> "could not be auto-typed" rather than fabricating a type. The decline
> is the *correct* behavior: unlike §6.36 manifestation A (where an
> interface local's alias id resolves to a bogus record and auto-detect
> confidently mis-names it), the record-local id resolves to nothing, so
> the consumer honestly refuses to guess. **The contract is: pass
> `type=shortstring` (or the right primitive) for record-field
> terminals.** Pinned by the no-type assertions in
> `TestMcpEvaluateCrossUnitRecordLocalDottedWalk` (bare `AdrLoc` declines
> and does not name a record). (The earlier "is a `$2C`-style sibling record
> with the type id emitted elsewhere?" caveat is now resolved: a byte-level
> sweep found none — the type is genuinely absent, not stored off to the
> side. The §6.33 primitive-id decode is specific to *class* `$2C` field
> records; inline record fields don't get one.)

**Terminal-field byte width** (design limitation). Unlike records
which carry a size DWORD between the name and the field stream
(§4.13's recovery rule), classes carry no equivalent instance-size
slot anywhere in the RSM byte stream. The class trailer ends with
a per-platform constant DWORD (`$58` Win32 / `$C8` Win64) that
documents the trailer's structural size, NOT the class instance
size (TInner and TWithRec — wildly different instance sizes —
both ship `$58` on Win32). The class's true instance size lives in
its VMT in the `.text` section, out of reach of the symbol container
reader. Consequence: the terminal class field's `Size` stays 0 and
the evaluator falls back to the user-requested type's width. This
covers every concrete evaluation path the debugger needs.

**Inheritance visibility for loosely-packed RTL hierarchies** (design
limitation, §6.12 closure). The `AMinStartOff` cap is the load-bearing
defence against cross-class leakage on tightly-packed sibling pairs
(`TDerived → TDeepDerived`) where loosening the cap re-introduces
`FirstOffs` / `DeriveClassParents` corruption. The trade-off: a parent
class whose field records sit *before* the cap (i.e. before the
parent's own class anchor on the byte stream's previous-class side)
never gets its `Members` populated by discovery, and the Format-A
`$2C` pass updates existing members but does not synthesise missing
ones. Symptom: dotted evaluations into non-TComponent RTL hierarchies
(`TStringList.FUpdateCount` via `TStrings`, `TStream` subclasses,
`TList<T>` subclasses with non-TComponent ancestry) lose inherited-
field visibility, while TComponent-rooted hierarchies — which happen
to be packed tightly enough that the cap doesn't bite — resolve fully.
Pinned by
[Test.DPT.Rsm.LocalsReader.DoTestNonComponentRtlInheritance](../Test/Test.DPT.Rsm.LocalsReader.pas#L708-L737),
which asserts the own-field positive (`TStringList.FCount`) and
documents the inherited-field gap. Closure paths that have been
considered but not implemented (each carries non-trivial regression
risk against the leakage defence): (a) `$2C`-driven member synthesis
with an offset taken from the `$2C` body; (b) a second backward scan
gated on the parent class being resolved-but-empty, using a tighter
shape filter; (c) `$25`-region locality matching analogous to the
discarded `FLastSecondary` experiment (§6.11). The gap is left open
as an accepted limitation rather than a `GAP` because every
investigated closure path either (i) over-collects on the
DebugTarget tight-pair fixtures, or (ii) requires a field-offset
source that the `$2C` body shape does not currently carry.

### 4.15 Per-binary RTL type alias → enum bridge (removed)

Until the field records were read by their grammar (§4.9), a field's
enumeration was found by naming rules: `TRsmFieldAliasEnumBridge` (unit
DPT.Rsm.FieldAliasEnumBridge) stripped an `F` or `A` from the field
name, put a `T` in front and looked for an enumeration of that name
(`FPriority` → `TThreadPriority` needed a further rule), then tried the
field name with a suffix taken from the unit name (`TAd.Land` →
`TLandTyp`)
and an acronym of the unit name. A hit was entered into a file-wide
map from the 2-byte id of the field to the enumeration
(`FScopeLocalTypeIdToEnumDef`), which `IsEnumTypeId` /
`TryGetEnumConstantName` answered from.

All of it is removed. A member carries the type index of its field
record and the unit it counts in (`TRsmClassMember.UnitTypeIdx`,
`SourceFileIdx`); `ClassifyEnumTypeIndex` and `TryGetEnumElementName`
(§4.20) answer from the declaration of the type. The fields the rules
were written for are pinned on that path:
`Test.DPT.Rsm.LocalsReader.TestThreadPriorityFieldResolvesByUnit32`
(`TThread.FPriority`) and, on TFW,
`Test.DPT.Rsm.Taifun.TestTfwRecordFieldLandResolvesByUnit`
(`TAd.Land` → `TLandTyp`).

The pointer-alias rule `F<X>` → `P<X>`
(`BindPointerAliasMembersByNameConvention`) still exists for members
without a field record; see §4.9.

### 4.16 `$31` PROPERTY_TAG — property declaration

The Delphi compiler emits one `$31` record per `property <Name>: <Type>
read <Field-or-Getter>` clause on a class. Layout:

```
[$FF]?  $31  <NL: u8>  <Name>
    $00 $02 $00            ; Format-A anchor (same as $2C field)
    <prim-type: u8>        ; $02=Integer, $04=string, ...
    $FE $0F $00 $00 $00 $80
    <target-lo> <target-hi>
    ...
```

The 2-byte target at body+10..+11 identifies the read source:

* **Field-backed property** (`property Foo: Integer read FFoo;`) —
  target matches the secondary alias id at body+7..+8 of one of the
  class's `$2C` field records. The bridge resolves the target to the
  field name so callers can navigate `Obj.Foo` through the field's
  byte offset exactly like `Obj.FFoo`.
* **Getter-backed property** (`property Foo: Integer read GetFoo;`)
  — target points at the getter method record. No `$2C` field
  carries the target, so the bridge leaves
  `TRsmClassProperty.UnderlyingField` empty and the caller can
  detect "getter-only" via that signal.

Owning-class attribution: properties sit in the same Format-A block
as the class's `$2C` field records. The block-owner pairing for
WIDE-encoded parent ids (the common case for `$2A`-registered
classes) is NOT covered by
`TRsmFormatALinker.BuildBlockOwnerIndex` (which only handles the
narrow / per-unit-local-id form by design). The property linker
therefore does its OWN walk, tracking the last `$2C` field record's
wide parent type-id and resolving it via
`FRsmTypeIdToClassIdx`.

**Records with methods / properties** (e.g. `TPropRec` in the test
fixture) get the same `$31` shape as classes — the host's `Kind` is
`skRecord` instead of `skClass`, otherwise identical. These records
are typically NOT visible in `Classes` after the StructDiscoverer's
Format-B walk because the discoverer expects a simpler shape than
records-with-methods emit. The property linker handles this by
walking `$2A` registry entries during the same pass to build a
local `(TypeId → Name)` lookup; when a `$2C` parent type-id misses
`FRsmTypeIdToClassIdx`, the linker SYNTHESIZES a `skRecord`
`TRsmClassInfo` (with an empty Members list) from the registry
name so property attribution can proceed. Dotted field navigation
through the synthetic record stays unsupported — only
`Reader.FindClassProperty` works for these types until the
StructDiscoverer is extended to handle records-with-methods.

A second `$2C` body-anchor variant lives here: `$00 $00 $00` (rather
than the canonical `$00 $02 $00`) marks field records that are the
direct read-target of a property. The block-owner index accepts both
to keep the linker's downstream filters intact while still seeing
the wider block (the strict `$00 $02 $00` filter stays in place for
`LinkFieldsFromFormatA`'s actual member-linking pass — variant blocks
just don't contribute member updates, only block ownership).

Implemented in
[TRsmPropertyLinker](DPT.Rsm.PropertyLinker.pas) and exposed as
`TRsmClassInfo.Properties` plus `Reader.FindClassProperty`. Pinned
against two fixtures in
[DebugTarget.dpr](../Test/DebugTarget.dpr):

* Class properties on `TPropHost` —
  [Test.DPT.Rsm.LocalsReader.TestPropertyLinkerSurfacesFieldAndGetterBackedReads32](../Test/Test.DPT.Rsm.LocalsReader.pas):
    * `PlainProp` (field-backed) → `UnderlyingField = 'FPlainInt'`
    * `CalcProp` (getter-backed) → `UnderlyingField = ''`,
      `PrimitiveTypeId = $02` (Integer)
    * `Greeting` (getter-backed) → `UnderlyingField = ''`,
      `PrimitiveTypeId = $04` (string)
* Record properties on `TPropRec` (skRecord, synthesised by the
  linker) —
  [Test.DPT.Rsm.LocalsReader.TestPropertyLinkerHandlesRecordProperties32](../Test/Test.DPT.Rsm.LocalsReader.pas):
    * `RecPlainProp` (field-backed) → `UnderlyingField = 'FRecPlain'`
    * `RecCalcProp` / `RecLabel` (getter-backed) → empty
      `UnderlyingField`, `PrimitiveTypeId` distinguishes Integer vs
      string.

#### Getter method records (`$2E`) — getter-name recovery

A getter-backed property's `$31` TargetId (body+10..+11) does **not**
match any `$2C` field; it points at the getter's **`$2E` method
record**, which carries the SAME 2-byte id at `name_end+4..+5` behind
the fixed body anchor `00 00 00 E8`:

```
$2E  <NL>  <MethodName>   00 00 00 E8  <id-lo> <id-hi>  01  ...
                          └─ anchor ─┘  └ = TargetId ┘
```

Concrete (DebugTarget Win32): `GetCalcInt` → id `$3391` ==
`CalcProp`'s TargetId; `GetGreeting` → `$339D` == `Greeting`'s
TargetId. [TRsmPropertyLinker](DPT.Rsm.PropertyLinker.pas) builds a
`(method id → short name)` map from the `$2E` records during the same
walk and, for a getter-backed property, sets
`TRsmClassProperty.GetterName` (e.g. `GetCalcInt`). The owning class
(reported by `FindClassProperty`'s `AOwnerClass` out-param) qualifies it
to the getter's proc name `TPropHost.GetCalcInt`, which
`Reader.FindProcByName` resolves to a `SegmentOffset` →
`FBaseAddress + $1000 + SegmentOffset` code address. Pinned by
[Test.DPT.Rsm.LocalsReader.TestPropertyGetterNameRecovered32](../Test/Test.DPT.Rsm.LocalsReader.pas)
(with a leakage guard that field-backed `PlainProp` keeps an EMPTY
`GetterName`).

**The ids are symbol numbers of one unit.** A `$31` TargetId, the alias
id of a `$2C` record and the id of a `$2E` record are numbers the unit
counts for itself (the same numbers the `$9C $01 <symbol>` items of
§4.9 carry); in the next unit they mean other fields and methods. The
linker therefore keeps its `(alias id → field)` and `(method id →
name)` maps for one unit at a time:
[`TRsmPropertyLinker.UnitStarts`](DPT.Rsm.PropertyLinker.pas), which the
reader fills with the offsets of the `$70` introducers, tells the walk
where to drop them. While the maps were file-wide and first-wins, a
property could take the getter of another unit that happened to have
the same number: when the fixture gained two units, `CalcProp` resolved
to `InternalClearByteString` instead of `GetCalcInt`, and with 200 more
type imports to `InternalNotify`. `TestPropertyGetterNameRecovered32`
caught both.

> **Consumer note — the dotted walk resolves properties two ways.** When
> a dotted segment (`Obj.Caption`) is neither an own field nor an inherited
> field on the runtime class chain, the class-hop branch of
> [DPT.Debugger.pas EvaluateVariable](DPT.Debugger.pas) resolves it as a
> property. Two sources are tried, **live RTTI first**:
>
> **1. Live runtime RTTI — primary, collision-proof (the path the Delphi
> IDE uses).** `TryResolveRttiProperty` reads the running instance's
> RTTI straight from the VMT: `[Obj] → VMT`, `[VMT − vmtTypeInfo] →`
> class `TTypeInfo`, then at each level of the `ParentInfo` ancestor chain
> walks **two** property tables for the name
> (`vmtTypeInfo = vmtClassName − 4·PtrSize` = −72 Win32 / −168 Win64; see
> System.TypInfo):
>
> * the **published `PropData`** table (`PropCount:Word` + that many
>   `TPropInfo`), which carries `published` properties (`Caption` etc.);
> * the **extended-RTTI `PropDataEx`** table that immediately follows it
>   (`PropCount:Word` + that many `TPropInfoEx` = `Flags:Byte`,
>   `Info:PPropInfo`, `AttrData(Len:Word` **including itself**`)`), which
>   carries `public` properties — the default `{$RTTI}` state emits
>   property RTTI for `[vcPublic, vcPublished]`. Each `TPropInfoEx.Info`
>   points at a `TPropInfo` of the **identical shape**, so the same decode
>   is reused; entries are gated to visibility `Flags and 3 >= 2`
>   (public/published) so a private/protected entry stays unreachable (§6.38).
>
> The matched `TPropInfo.GetProc` is decoded by its top
> byte/qword: `PROPSLOT_FIELD ($FF…)` → a **field offset** (read inline);
> `PROPSLOT_VIRTUAL ($FE…)` → a **VMT slot** (resolved against the live
> VMT) → call injection; otherwise a **static getter address** → call
> injection. The property type's RTTI kind (`tkUString`/`tkLString`/
> `tkWString` → managed string) drives the call's hidden-`@Result` ABI.
> This is **collision-free** because it reads the actual runtime metadata,
> so it works on arbitrarily large binaries where the RSM Format-A id
> cross-references collide (§6.37 history). It covers any **published or
> public** property. Pinned by
> `Test.DPT.MCP.Server.TestMcpEvaluatePublishedPropertyViaLiveRtti`
> (`DebugTarget` `{$M+} TRttiPropHost`: published `RttiPlain` field-offset,
> `RttiCalc` static-getter + call-injection, `RttiText` managed-string
> getter) and `TestMcpEvaluatePublicPropertyViaExtendedRtti`
> (`{$M+} TExtPubPropHost`: public `ExtPubPlain` field-offset + public
> `ExtPubText` getter, the second guarding the `TPropInfoEx` stride-skip).
> Proven live on TFW: `evaluate Result.Caption` → `001- Adresse suchen`
> (published, the form title the IDE shows) and `evaluate Result.IniName` →
> `TFormAd` (public — `CBaseForm.IniName`, `read GetIniName` returning
> `ClassName`, resolved via the `PropDataEx` walk + getter call injection),
> while the backing field `Result.FText` reads empty (the caption lives in
> native window state, recovered only by running `GetText`).
>
> **2. RSM `$31` property records — fallback (small / clean binaries).**
> When the property is on neither RTTI table (e.g. a `strict private`
> getter property the default `{$RTTI}` does not emit), the walk falls back
> to `FindPropertyViaVmtWalk`
> (`Reader.FindClassProperty` on the runtime class AND each live-VMT
> ancestor). Field-backed (`UnderlyingField <> ''`) bridges to the
> underlying field's offset; getter-backed (`GetterName` via the §4.16
> `$2E` decode + owning class) call-injects the getter. Pinned by
> `TestMcpEvaluateFieldBackedPropertyResolvesUnderlyingField` and
> `TestMcpEvaluateGetterBackedPropertyViaCallInjection`
> (`GGlobalPropHost.PlainProp`/`CalcProp`/`Greeting`). This path is
> reliable on small binaries; on large binaries the `$31`/`$2C`/`$2E`
> 2-byte id cross-references collide (the three-round investigation
> formerly tracked as §6.37), so this fallback is unreliable at TFW scale.
> Both **published and public** properties avoid it entirely now — they go
> through path 1, including via the extended-RTTI `PropDataEx` table (§6.38,
> closed). The only residual is a property emitted on NEITHER RTTI table
> (e.g. a `strict private` getter the default `{$RTTI}` omits) on a huge
> binary: it has no collision-free source and may not resolve — a narrow
> design limit, not a tracked gap, since such properties are rarely the
> inspection target.
>
> **Call-injection mechanism (shared by both paths).** Because the
> debuggee is frozen between `WaitForDebugEvent` / `ContinueDebugEvent` and
> only the sole `TDebuggerThread` may pump events, the MCP worker thread
> cannot run a getter itself: `CallTargetFunction` parks a request
> (`FCallInjectRequest`) and wakes the loop's breakpoint-pause wait;
> `PerformInjectedCallOnDebugThread` (on the debug thread) snapshots the
> paused context, rewrites it into a call frame — `Self` in EAX (Win32) /
> RCX (Win64), the hidden `@Result` pointer in EDX/RDX for a managed
> (`string`) return, the return address pointing at a `$CC` INT3
> trampoline on a `VirtualAllocEx` scratch page, PC = getter, HW
> breakpoints disabled, 16-byte-aligned stack grown below the live frame —
> `ContinueDebugEvent`s, and a self-contained nested event pump waits for
> the trampoline INT3. It captures EAX/RAX (ordinal/pointer) or reads the
> scratch result slot (managed string), restores the snapshot context, and
> leaves the target frozen in the original paused state. The result is
> deposited into the scratch slot so the **normal formatter pipeline**
> reads it through `FieldAddr` exactly like a field.

### 4.17 `$64` / `$66` / `$67` / `$70` — cross-unit symbol-import table

The Delphi linker emits one segment per unit a compilation unit
imports a symbol from. Each segment is bracketed by:

```
$64  <NL: u8>  <UnitName>  $00 $00 $00            ; segment open
  (
    $66  <NL: u8>  <TypeName>    <token: u32 LE>  ; imported type
    $67  <NL: u8>  <SymbolName>  <token: u32 LE>  ; imported symbol
    $70  <NL: u8>  <FileName>    <token: u32 LE>  ; source-file ref
  )*
$63                                                ; SCOPE_END (optional)
```

(This is the subset [`HandleUnitUseIntroRecord`](DPT.Rsm.Scanner.pas)
decodes into `UnitUseSegments`; it stops at the first entry of another
kind. The complete grammar of a block, with the `$65` segments and the
`$6E` / `$9F` / `$9C` entries, is in "Type index" below.)

The `$66` / `$67` / `$70` records may appear in any order and may mix
freely within the segment. The 4-byte payload is an **opaque linker
token**, NOT an in-image RVA. (Earlier revisions of this section, and
the model field — then named `Rva` — labelled it an RVA; that was a
former §6.29 side-item, corrected here. The decoder field is now
`TRsmUnitUseRef.LinkToken` / `TRsmSourceFile.LinkToken`.) Two
independent proofs:

* **Magnitude** — the values far exceed any image RVA: `$66 'Boolean'`
  = `$62BC8138` (≈ 1.66 GB) on the ~1.3 MB DebugTarget, `$66 'TLandTyp'`
  = `$7DA69008` (≈ 2.1 GB) on TFW. No offset into a multi-MB image can
  be that large. Pinned by the `> $10000000` ceiling assertions in
  `TestUnitUseSegmentSystemIsDecoded` (Win32) and
  `TestTfwUnitUseTableContainsTLandTyp` (TFW).
* **Structural identity with the §4.6.2 `$25` token** — the payload is
  the same opaque token the `$25` enum-constant body carries at +3..+6,
  which §4.6.2 already established is byte-identical across Win32/Win64
  (different image bases) and follows a `base + ord*3` stride, so it
  cannot be an address.

What each kind's token mirrors:

* For `$66 <TypeName>` it equals the bytes at body+3..+6 of the
  canonical `$2A <TypeName>` registry entry (verified against
  TFW's `$66 'TLandTyp'` = `08 90 A6 7D` ⇔ `$7DA69008`).
* For `$67 <SymbolName>` referring to an enum element it equals the
  bytes at body+3..+6 of the canonical `$25 <SymbolName>` block (the
  §4.6.2 linker token); siblings of a single enum carry tokens with a
  `+3` LSB stride matching the element's doubled ordinal (TFW's
  `ltInland`/`ltAusland`/`ltEUNetto`/`ltEUBrutto`/`ltBLNetto` carry
  `81 39 A4 10` / `84 39 A4 10` / `87 39 A4 10` / `8A 39 A4 10` /
  `8D 39 A4 10` — first byte `+3` per ordinal, the trailing three
  bytes conserved). The byte-identity between a `$67` use-site and its
  canonical `$25` block is pinned by
  `TestTfwUnitUseTableLtInlandTokenMatchesCanonicalBlock` — and is the
  decisive disproof of "RVA": an address could not be shared verbatim
  across every use-site of the symbol. (Whether procedure / method
  `$67` tokens encode anything address-like is **not** established; no
  consumer reads them.)
* For `$70 <FileName>` it identifies the source file the symbol was
  declared in (`.pas` / `.inc`); the token is decoded into
  `SourceFiles[].LinkToken` but no consumer uses it (proc →
  declaring-unit attribution keys on the name, §4.18).

**Why it is NOT a useful declaration-lookup key (investigated, negative).**
A follow-up explored exposing a `FindClassByLinkToken` / token-keyed
declaration lookup (to give RsmDesk a collision-free "jump to declaration"
and to feed §6.34). A diagnostic over DebugTarget.rsm (382 `$2A` joins,
230 `$25` joins; the diagnostic was converted to the pin below) **refuted
the general primitive**:

* **Types — redundant.** For every `$2A` entry the 4-byte token's **low
  word equals the registry primary id** (token = `primary | (extra << 16)`).
  The primary already identifies the type uniquely, so a token lookup is
  the existing primary-id lookup with 16 redundant bits.
* **Aliases — misleading.** A type-alias *use-site* carries the
  **underlying** type's token, not the alias's own `$2A` token:
  `$66 'DWORD'`/`'HWND'`/`'UINT'`/`'SIZE_T'` all carry `Cardinal`'s token
  (`$281FFF6`), while the `$2A 'DWORD'` registry entry has its own
  distinct token (`$179C0012`, primary `$12`). A name-keyed token lookup
  would therefore navigate `DWORD` to `Cardinal`, not to the `DWORD`
  declaration.
* **Consts — colliding.** Ordinal-0 named consts share a token across
  unrelated families (`varEmpty`, `S_OK`, `CP_ACP` all = `$97E667F1`), so
  the token is not unique for the const/symbol space either.

The **only** clean case is the narrow same-enum identity already pinned
(`$67` element ↔ its own `$25` block, byte-identical, `+3` sibling
stride). Conclusion: no token-keyed reader API was added — RsmDesk
navigation is better served by the existing name + primary-id lookups,
and §6.34's collision problem is not solved by this token (it carries no
field-ownership; §4.15 Pass 3). The token's full internal structure
(type: `primary|extra`; enum: enum-id high bits | ordinal low byte;
const: ordinal-base collisions) is only partially decoded, but has no
consumer, so it is not tracked as an open gap. Pinned by
[Test.DPT.Rsm.Reader.TestLinkTokenSemanticsNotAUsefulLookupKey32](../Test/Test.DPT.Rsm.Reader.pas)
(byte-identity, low-word-equals-primary, alias-resolves-to-underlying,
alias-differs-from-own-`$2A`).

**Structural anchor**. The three trailing zero bytes after the unit
name are what tell the scanner this `$64` byte opens a segment
rather than being incidental data inside another record's payload.
TFW.rsm contains tens of thousands of incidental `$64` bytes
(low-byte of an offset, a type-id byte, an `'d'` ordinal inside a
proc-address payload). The scanner's
[`HandleUnitUseIntroRecord`](DPT.Rsm.Scanner.pas) takes a fast-
reject path that checks the trailing zero anchor and the length-
byte range before calling the printable-ASCII validator.

**Inner-entry termination**. The segment walks consecutive
`$66`/`$67`/`$70` entries until one of:

* `$63` SCOPE_END — consumed, segment closes normally.
* A byte outside `{$66, $67, $70, $63}` — the segment ends without
  an explicit close; the next dispatcher iteration takes the byte.
* An entry's name length is outside `[1..64]`, the name fails
  `RsmIsPrintableAscii`, or the payload is all-zero (the latter
  doubles as a leakage guard against long zero runs mimicking the
  shape).

**Counts on real corpora**. TFW.rsm contains roughly 4442 segments
with `UnitName = 'System'` (99.9% with the canonical `$00 $00 $00`
trailer), 1805 segments for `'Base.Types'`, and 68 segments where
the inner refs include `$66 'TLandTyp'`. DebugTarget.rsm carries a
hundreds-of-segments scale table dominated by `'System'` /
`'System.UITypes'` / `'Winapi.Windows'` entries.

**What this table is NOT**. The `$66` / `$67` records list only the
**code-level uses** of imported symbols (procedure calls, RTTI
queries, generic-argument bindings, default-value initialisers).
A record-field-of-type-TLandTyp **declaration** does NOT cause the
owning unit to emit a `$66 'TLandTyp'` or `$67 'ltInland'` entry
against the field's typed slot — verified experimentally (one of the
structural-decode refutations summarised in §4.15 Pass 3, which is why
`TAd.Land` needs the name-convention heuristic).

**Segment-name semantics — the importer IS encoded.** The
`$64 <UnitName>` is the **imported** unit, not the
importer. Each segment lists symbols that the surrounding
byte-stream scope imports FROM `<UnitName>`. The IMPORTING
unit-of-scope is carried explicitly by a `$70 <SourceFile>` record
that sits as an **introducer immediately before** each run of
`$64` segments — NOT as an inner entry inside a segment (see the
"Introducer vs. inner `$70`" note below). The importing unit name
is the `$70` source-file basename with the directory prefix and
`.pas`/`.inc` extension stripped. The attribution rule is: every
`$64`/`$66`/`$67` reference between one `$70` introducer and the
next belongs to that introducer's unit. Verified byte-exact on
DebugTarget.rsm (`$70 'Winapi.ImageHlp.pas'` @ 2041753 → block at
2041779) and DPT.rsm (`$70 'DPT.Application.pas'` @ 56486628 →
block at 56486654). The decoder **captures** this association in a
**normalized** form: each `$70` introducer becomes one
[`TRsmSourceFile`](DPT.Rsm.Model.pas) entry in
`TRsmScanner.SourceFiles` / `TRsmReader.SourceFiles` (`SourceFile`
= raw `…pas` name, `UnitName` = `StripDirAndExt`, plus `StartOffset`
+ `LinkToken`), and every `$64` segment carries a `SourceFileIdx`
**foreign key** into that list — so the importing unit's name is
stored **once** (deduplicated by name via the scanner's
`FSourceFileByName` map) rather than copied onto every segment of a
block. `HandleSourceFileIntroRecord` recognises the standalone
introducer (`$70 <…pas> <token:4> $00 $64`), records/dedups the
source file, and stamps `FCurrentSourceFileIdx` onto the segments
that follow. `TRsmReader.UnitsImporting(<type>)` is the exact
inverse of `UnitsDeclaringType`, resolving each matching segment to
`SourceFiles[Seg.SourceFileIdx].UnitName`. Pinned by
[Test.DPT.Rsm.Reader.TestSourceFileAttribution32/64](../Test/Test.DPT.Rsm.Reader.pas)
(Win32 + Win64): SourceFiles deduped, `Winapi.ImageHlp.pas` →
`Winapi.ImageHlp` with the uses-edge to `Winapi.Windows`
attributable via the FK, no orphan segments, `System.pas` recorded as
the first source file with no type imports, and
`UnitsImporting('Boolean')` returning many importers vs.
`UnitsDeclaringType('Boolean')`'s single declarer.

**Introducer vs. inner `$70`**. Although the inner-entry grammar
above lists `$70` as a within-segment source-file ref, in practice
**every** `$70 <…pas>` record is a segment-block introducer: it is
followed by `<token:4> $00 $64` and opens the next unit's import
block. Measured: 30/31 such records in DebugTarget.rsm and 362/363
in DPT.rsm are introducers of that shape (the lone exception in each
is the very first `System.pas`: the System unit imports nothing, and
its introducer is followed by `$65` — §4.18); **zero** `$70 …pas`
records occur as an inner entry of an open `$64` segment. `HandleUnitUseIntroRecord`
never mis-decodes a standalone `$70` because there is no open `$64`
before it — the dispatcher walks the introducer's bytes singly.

**Proc → declaring-unit IS recoverable from the `$70` introducer
cursor — see §4.18 (this supersedes the former §6.28 negative
result).** An earlier round concluded the cursor was unusable
because it "froze" on the trailing imported `.pas`
(`DebugTarget.EnumGamma`) and mis-attributed every program proc.
That was a **decode bug, not a format limit**: the program's own
source file is emitted as a full-path `.dpr` `$70` record followed
by `$00 $65` (used-unit list), a shape the handler rejected (wrong
extension + `$65` instead of `$64` trailer), so the cursor never
advanced onto the program module. Once the `.dpr`/`$65` introducer
is accepted the cursor lands on `DebugTarget` and the procs resolve
correctly. The full decode and the supporting evidence live in
§4.18.

#### Type index — the import list is a unit's type number space

The type a parameter / local record names (§4.2 sub-record grammar) is
an **index local to the unit the record sits in**. Index 1 is the
unit's first type import, and the numbers run through the import block
in stream order; the unit's own types continue the count (their `$2A`
entries carry the number: `2A 0A 'TI21Window' 20 00 00 32 …` is index
25 on Win32, and `Self` of its methods has type `32`).

Evidence, all checked against declarations (the numbers are those of the
fixture build at the time of writing; they move when a unit gains an
import, which is why the tests pin names):

| Unit | Import block (type entries in order) | Records |
|---|---|---|
| DebugTarget.Issue21, Win32 | 1 `TObject`, 2 `Integer`, 3 `Boolean`, 4 `string`, 5 `UnicodeString`, 6 `Int64`, 7 `PInteger`, 8 `Double`, 9 `ShortInt`, 10 `Word`, 11 `Cardinal`, 12 `TPoint` | `AExtraRuns: Integer` `04` (2), `AChangeWidth: Boolean` `06` (3), `ARatio: Double` `10` (8), `LI21Size: TPoint` `18` (12) |
| the same unit, Win64 | … 7 `Pointer`, 8 `PByte`, 9 `PInteger`, 10 `Double`, 11 `ShortInt`, 12 `Word`, 13 `Cardinal`, 14 `TPoint` | `ARatio` `14` (10), `LI21Size` `1C` (14); the unit's own classes are 2 higher than on Win32 |
| DebugTarget.dpr | 1 `Integer`, 2 `UnicodeString`, 3 `string`, 4 `Int64`, 5 `Cardinal`, 6 `ShortString`, … 14 `AnsiString`, 15 `WideString` | the "single-byte primitive ids" `$02`, `$04`, `$08`, `$0A`, `$0C`, `$1C`, `$1E` the debugger's table was built from |
| System.UITypes | 1 `string`, 2 `UnicodeString`, 3 *alias of* `string`, 4 `Integer`, … 11 *alias of* `Cardinal`, 12 `Single` | `R`, `G`, `B`, `A`, `Factor` have type 12; `Color` has 11 |
| System.SysUtils | 150 entries | plausible throughout: `TDateTime` ← `Date`, `DateTime`, `LTime`; `TGUID` ← `Guid`, `IID`; `PChar` ← `Buffer`, `BufPtr` … |

So the fixed "primitive id" table is the import order of one particular
program, and the same byte means another type in every other unit.

Which entries count was established on these units. The full grammar of
an import block, as the type-index walk reads it
([`TRsmScanner.CollectTypeImports`](DPT.Rsm.Scanner.pas)):

```
$70 <SourceFile> <token:4> $00                         ; introducer
(
  ($64 | $65)  <NL> <UnitName>  <varint>  $00 $00      ; segment ($65: see below)
    $66  <NL> <TypeName>    <token:4>                  ; imported type        -- takes an index
    $6E  <NL> <BaseName>    <varint> <token:4>         ; imported alias type  -- takes an index
    $67  <NL> <SymbolName>  <token:4>                  ; imported symbol
    $9F  <token:4>                                     ; unnamed reference
    $9C  ( $08 <varint> <varint len> <text> )*  $FF    ; directive / source text
  $63
)*
( $68 | $6F )  <NL> <DllName> …                        ; DLL-import segments, last
$35 …                                                   ; the unit's own records
```

* A name longer than 254 bytes is written as `$FF <length: u32>`
  (`66 FF 09 01 00 00 '{System.SysUtils}T…'` in Test.Lib.dpr's block).
* The segment header's varint is `00` in most segments and `01 02` in
  some (5,041 of 30,216 in Test.Lib.rsm); meaning unknown.
* `$65` opens the segments of the program / package file and, inside a
  unit's block, of units used by its **implementation** section.
* The `$6E` entry's name is the type the alias is based on (`'Cardinal'`
  for index 11 above); the varint behind the name is not decoded.
* DLL-import segments come last and list no types (0 type entries
  behind them in 77 blocks of Test.Lib.rsm and 40 of DPT.rsm), so the
  count is complete when the walk reaches them or the `$35` records.

Coverage, measured with a script that implements the same rules:
DebugTarget.rsm 37 of 37 blocks to the end; DPT.rsm 373 of 373;
Test.Lib.rsm 1,991 of 1,993 — the script rejected two `$9C` texts for
containing line breaks, which the scanner's walk does not look at.
The scanner's own walk (`CollectTypeImports`) reaches the end of every
block in TFW: 4,454 of 4,454 source files in the Win32 file (472,931
type entries), 4,450 of 4,450 in the Win64 file (477,062).

Named probes in TFW, identical in both files: `TFormAd.Create` —
`AOwner` → `TComponent`, `Access` → `TDataAccess`, `Idx` → `Integer`;
`CKonsMisDict.DataLoad` — `Table` → `ITableAccess`, `KonsMis` →
`PKonsMis`, `UserGroup` → `TUserGroup`; `CComputerDict.DataLoad` —
`Computer` → `PComputer`. `TComponent` is number 56 in `Tfw.Ad.Form` and
8 in `Tfw.Main.Form` (Win32 build at the time). Of the parameters and
locals that belong to a unit, 970,043 of 970,045 resolve in the Win32
file and 954,702 of 954,705 in the Win64 file. (While the classic
handlers guessed the width of the number it was 600,527 of 969,765 in
the Win32 file, §4.2 "Parameter handler".)

The scanner stores the stream offsets of the counting entries per source
file (`TRsmSourceFile.TypeImportOffsets`, `TypeImportsComplete`); names
are read on demand ([`TRsmScanner.TypeImportName`](DPT.Rsm.Scanner.pas)).
[`TRsmReader.ResolveProcTypeIndex`](DPT.Rsm.Reader.pas) resolves a
routine's `TRsmLocal.TypeIdx` through the routine's source file to
`tioImported` + name, `tioUnitOwn` (index above a completely read import
list; the name is the one of the unit's `$2A` entry with that number,
§4.20) or `tioUnknown` (no unit — import thunks —, a block that could
not be read that far, or bytes that are not a shortest-form varint).
The System unit has a source-file record like every other unit (§4.18);
its import list is empty, so every number in it is one of its own
types.
[`TRsmReader.ResolveGlobalTypeIndex`](DPT.Rsm.Reader.pas) does the same
for a unit-level variable, through the unit its record stands in (§4.4
"The list of variables with static storage"); both go through
`ResolveUnitTypeIndex`.

[`TRsmReader.DescribeUnitType`](DPT.Rsm.Reader.pas) carries an index to
what the debugger acts on (`TRsmTypeDescription`): the type's name, the
unit that declares it (`ResolveTypeDefinition`), the class or record
discovered **in that unit's range** under that name (`StructIdx`), the
tag of the type's definition (`DefTag`, §4.21), and for a pointer type
the record its definition names (`PointerTargetIdx`). `Located` says whether the declaration
was reached at all; only when it was not may a caller fall back to the
file-wide id routes.

The **symbols** of a block answer one more question: from which unit a
unit takes a variable or routine. A `$67 <Name>` entry stands under the
segment of the unit that declares the symbol, so
[`TRsmScanner.SymbolImportUnit`](DPT.Rsm.Scanner.pas) walks the block
(`WalkImportBlock`, the walk of `CollectTypeImports`) to the first `$67`
entry of exactly that name and returns the segment's unit. A unit that
does not refer to the symbol has no entry: DebugTarget.TypeIndex reads
`DebugTarget.TypeIndex.Other.GTiPicked` and has `$67 'GTiPicked'` under
that unit's segment, although DebugTarget.TypeIndex.Third declares a
`GTiPicked` as well and is used by it too.

A type declared as `T = type Integer` is not a type of its own in this
numbering: it takes a `$6E` entry named after its base type in the
unit's own import list (the 200 padding types of DebugTarget.SubRecords
are 200 entries `'Integer'`, and a variable of the alias type
`TSrCount` resolves to `Integer`).

> **Consumer note.** [`TDebugger.GetLocals`](DPT.Debugger.pas) attaches
> the result to every local (`TLocalVar.TypeOrigin` / `TypeName`).
> `evaluate` without a type argument then picks the formatter of a
> whole-name local by the **name**
> ([DPT.Debugger.Evaluate.pas `FormatterForImportedType`](DPT.Debugger.Evaluate.pas):
> integer, Boolean, floating-point, string types, `TGUID`), clamps the
> read to the type's width (the 8 bytes read from the slot reach into
> the neighbour for a `Byte` / `Word` / `Boolean`) and sign-extends a
> `ShortInt` / `SmallInt`. The fixed table is consulted only while the
> index is `tioUnknown`. A **unit-level variable** is typed the same way
> ([DPT.Debugger.Evaluate.pas `AutoDetectFormatterName`](DPT.Debugger.Evaluate.pas),
> the path of a non-local whole name): before, `evaluate GSrCount` in
> DebugTarget.SubRecords failed with "could not be auto-typed", because
> the number 202 means nothing in the program's table. Before this, `evaluate` of an `Integer` local in
> DebugTarget.Issue21 chose the string formatter (index 2 is the
> program's `UnicodeString`) — it returned an empty string for the value
> 0 and failed for every other one. The width and sign handling also
> applies when TD32 picked the formatter.

Pinned by `Test.DPT.Issue21.TestLocalTypeIndexIsPerUnit32/64` (names of
the fixture unit's and the program's locals; `Integer` under two
different indices; `Self` as a unit-own type that must not be mapped
onto an import; malformed indices) and
`…TestInlineVarsTypedByImportNameLive32/64` (Boolean, ShortInt −5, Word,
Cardinal, Int64, Double, string through `evaluate`), and on the large
corpus by
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwLocalTypeIndexResolvesViaUnitImports`
(every import block read to its end, the probes above by name,
`TComponent` under two numbers with the cross-unit guard, `Self` of
`TFormMain.Create` as a unit-own type, and the resolved share as a lower
bound of 99 %), `…TestTfwParamTypeNumberIsUnitImportIndex` (the number
decoded and looked up in the import list by the test itself) and
`Test.DPT.Rsm.SubRecords.TestUnitLevelVariablesLive32/64` (unit-level
variables: string, an `Integer` alias with a 2-byte number, `ShortInt`
−5). `DescribeUnitType` is pinned by
`Test.DPT.Rsm.TypeIndex.TestDeclaredTypeOfVariables32/64` (record, class
and enum of another unit, a record of the unit itself, `PTioPoint` with
its record, `TTioPointRef = ^TTioPoint` without one) and on TFW by
`…TestTfwTypeIndexConsumers` (`KonsMis: PKonsMis` → `TKonsMis`,
`Computer: PComputer` → `TComputer`; of 17,283 unit-level variables and
1,986,022 parameters and locals on TFW Win32 every type declaration is
located — 0 not located, 0 unresolved). Open ends: §6.56, §6.58.

> **Consumer note — the first segment of a field chain.**
> [DPT.Debugger.Evaluate.pas `Evaluate`](DPT.Debugger.Evaluate.pas) asks
> `DescribeUnitType` before anything else, for a local with the unit of
> its routine and for a unit-level variable with the unit that declares
> it:
>
> * a record that declares the next segment — the variable is that
>   record, inline;
> * a pointer to such a record — the slot holds the record's address
>   (`"X" is nil.` when it holds none);
> * a class — the class hop, by the live VMT.
>
> For the first two the VMT of the slot's content is **not** probed.
> The probe (§6.32) reads the first pointer-sized bytes as an instance
> pointer, and a record whose first field is an object reference
> (`TTiHolder.TiShape`) starts with a valid one, so `LTiHolder.TiCount`
> was looked up in the class of that field. A pointer to a record whose
> first field is a small integer made that integer the "VMT":
> `GTiPtr.TioX` raised an integer overflow in `ReadClassNameFromVMT`
> (the class-name slot lies below the VMT address; a value below that
> distance is rejected now).
>
> The file-wide routes — `FindClassIdxByRsmTypeId` on the raw number,
> the by-name map, `FindBestRecordForGlobalAndField`, the `T<localName>`
> bridge, the unique field name (§6.36, §6.41, §6.42) — run only while
> the declaration was **not located**, or was located but is no struct
> the reader discovered. Once it is located, the number is known to
> mean that type, and a hit for it in the registry of the whole file is
> another unit's type.
>
> A whole name is typed the same way
> (`AutoDetectFormatterName`, `TryGetRecordTerminalName`): a declared
> record is shown as `record T …` before the slot is probed for a class
> pointer, a declared class as an object. `get_locals` over MCP reports
> the type name of each local it has one for (`"type"`).

Decoders live in
[`TRsmScanner.HandleUnitUseIntroRecord`](DPT.Rsm.Scanner.pas) (the
`$64` segments) and
[`TRsmScanner.HandleSourceFileIntroRecord`](DPT.Rsm.Scanner.pas)
(the `$70` introducers / `SourceFiles` table); the segments are
exposed via `TRsmReader.UnitUseSegments`, the source files via
`TRsmReader.SourceFiles`, and the segment→importer link via
`Seg.SourceFileIdx`. Two reverse-lookups close the loop, both
deduplicated and case-insensitive:

* [`TRsmReader.UnitsDeclaringType`](DPT.Rsm.Reader.pas) — units that
  DECLARE a type (a segment's `UnitName` is the unit that declares
  its `$66`/`$67`/`$70` symbols).
* [`TRsmReader.UnitsImporting`](DPT.Rsm.Reader.pas) — its exact
  inverse: units that IMPORT a type, resolved through the `$70`
  source-file attribution.

Pinned by:

* [`Test.DPT.Rsm.Scanner.TestUnitUseSegmentSystemIsDecoded`](../Test/Test.DPT.Rsm.Scanner.pas)
  — DebugTarget's `$64 'System'` segment decodes with a
  `$66 'Boolean'` entry at the canonical LinkToken `$62BC8138`, and
  asserts it exceeds the `$10000000` RVA ceiling (the not-an-RVA
  proof).
* [`Test.DPT.Rsm.Scanner.TestUnitUseSymbolReferencePayloadHasPlusThreeStride`](../Test/Test.DPT.Rsm.Scanner.pas)
  — three `System.UITypes` `vk*` siblings carry the `+3` LSB stride
  the encoding interpretation depends on (a uniform `+3` step proves
  the payload is a token, not an address).
* [`Test.DPT.Rsm.Scanner.TestUnitUseFalsePositiveRejection`](../Test/Test.DPT.Rsm.Scanner.pas)
  — leakage guard: a synthetic `$64` lacking the trailing-zero
  anchor must not open a segment.
* [`Test.DPT.Rsm.Taifun.TestTfwUnitUseTableContainsTLandTyp`](../Test/Test.DPT.Rsm.Taifun.pas)
  — TFW.rsm carries ≥60 `$66 'TLandTyp'` entries with the canonical
  LinkToken `$7DA69008`, also asserted above the RVA ceiling.
* [`Test.DPT.Rsm.Taifun.TestTfwUnitUseTableLtInlandTokenMatchesCanonicalBlock`](../Test/Test.DPT.Rsm.Taifun.pas)
  — `$67 'ltInland'` payload `$10A43981` matches the bytes at
  file offset 54816766 + 11 (the canonical `$25 'ltInland'` block's
  body), anchoring the cross-record structural relationship and
  proving the payload is the §4.6.2 token (not an RVA).
* [`Test.DPT.Rsm.Reader.TestUnitsDeclaringTypeAggregatesAcrossSegments`](../Test/Test.DPT.Rsm.Reader.pas)
  — `Reader.UnitsDeclaringType('Boolean')` returns a deduplicated
  non-empty list of declaring units.
* [`Test.DPT.Rsm.Model.TestTagConstants`](../Test/Test.DPT.Rsm.Model.pas)
  — `UNIT_USE_INTRO` / `USED_UNIT_LIST` / `UNIT_USE_TYPE` /
  `UNIT_USE_SYMBOL` / `UNIT_USE_FILE` byte values pinned alongside the
  rest of `TRsmTag`.

The proc → declaring-unit anchor that this same `$70` cursor provides
is documented and pinned in §4.18.

### 4.18 `$70` source-file introducer as the proc → declaring-unit anchor

**Embarcadero's docs are right that the `.rsm` carries source-level
information** (it is the *Remote Symbol File* deployed in place of the
`.map` for remote debugging). A prior round concluded "the `.rsm` has
no proc → declaring-unit edge" and "source navigation lives only in
the `.map`" — **both claims were wrong** and are corrected here. The
edge IS present; it is the same `$70` source-file introducer §4.17
decodes, scoped to the proc stream.

#### Stream layout

The symbol stream is partitioned **per compilation unit**. Each unit's
block of records (its `$28` procs, `$2A` types, `$25` consts, …) is
immediately preceded by exactly **one `$70` source-file introducer**
naming that unit's own source file, then a uses/used-unit list
(`$35` module-dependency records) before the procs begin:

```
$70 <NL> <ThisUnit'sSourceFile> <token:4 LE> $00 (\$64|\$65) ; introducer
  ... uses-block ($35 module records / $64 import segments) ...
$28 <NL> <ProcName> <addr payload> ...                       ; procs of ThisUnit
$28 ...
```

Two introducer flavours, distinguished by extension **and** the
trailing opener byte:

| Source file | Extension | Trailer opener | Recorded by |
|---|---|---|---|
| an imported unit | `.pas` / `.inc` (basename) | `$00 $64` (`UNIT_USE_INTRO`) | §4.17 (already) |
| the **program / package main file** | `.dpr` / `.dpk` (**full path**) | `$00 $65` (`USED_UNIT_LIST`) | §4.18 (new) |
| the **System unit** | `System.pas` (basename) | `$00 $65` — it imports no unit, the list that follows is the one of the units it is used with | §4.20: source file 0, with a complete and empty type-import list |

The program's own main file is the case the prior round missed: it is
carried as a **full path** (e.g.
`C:\WDC\…\Test\DebugTarget.dpr`, name-length `$36` = 54) and is
followed by `$00 $65`, not `$00 $64`. The handler rejected it on
three counts — the `.dpr` extension, the `$65` trailer, and the path
characters (`\` `:` ` `) that the global identifier validator forbids
— so the cursor froze on the last imported `.pas`
(`DebugTarget.EnumGamma.pas`) and mis-attributed every program proc to
`DebugTarget.EnumGamma`. The fixes
([`HandleSourceFileIntroRecord`](DPT.Rsm.Scanner.pas)):

* a **per-extension trailer gate** — `.dpr`/`.dpk` require `$65`;
  `.pas`/`.inc` take `$64` or `$65`. The second was added for the
  System unit, the only `.pas` introducer followed by `$65`: as long as
  it was left out, the unit had no source-file record, its routines and
  types belonged to no unit, and an import from System (`Boolean`, the
  enumerations of System itself) could not be followed to its
  declaration (§4.20).
* a **local path-aware name reader** that accepts `\ / : space ( ) -`
  in addition to the identifier alphabet, kept local to this handler
  so the global `RsmIsPrintableAscii` charset (used by every other
  record) is unchanged.
* `SourceFileToUnitName` strips the directory prefix and the
  `.dpr`/`.dpk` extension too, so `C:\…\DebugTarget.dpr` →
  `DebugTarget`.
* the **name takes whatever its length byte says**. The handler capped
  it at 64 characters; a unit whose file name is longer was then not
  recorded at all, and everything it declares counted as part of the
  unit in front of it — its routines got the wrong unit, its types the
  wrong numbering, and that unit showed two runs of type definitions
  (§4.21 "Finding the run"). One unit of TFW has such a name
  (`Tfw.Dashboard.Analysis.PassiveRechnungsabgrenzung.DataCollector.pas`,
  67 characters); the fixture unit
  `DebugTarget.TypeDefs.LongUnitNameBeyondSixtyFourCharactersInTheFileName`
  pins it (`Test.DPT.Rsm.TypeDefs.TestUnitWithLongFileName32/64`).
  The length byte `$FF`, which elsewhere announces a 32-bit length, is
  not taken here (§6.80).

#### Proc binding

`HandleProcRecord` stamps the live introducer cursor onto every proc
it creates: `TRsmProc.SourceFileIdx := FCurrentSourceFileIdx` (and
records `TRsmProc.StreamOffset` for reference). Because each unit's
proc block sits between its own `$70` introducer and the next unit's,
the cursor names the **declaring** unit, not "whose uses-block was
seen last". A later definition `$28` patching a forward declaration
refreshes the cursor (preferring a live `≥ 0` value).

`TRsmProc.SourceFileIdx = -1` means the proc precedes the first `$70`
introducer — in practice the linker-synthesised import **thunks**
(`MoveFile`, `CloseHandle`, …), which genuinely have no Delphi
declaring unit in the `.rsm`. `DeclaringUnitOfProc` returns the empty
string for them.

#### Reader facade

* [`TRsmReader.DeclaringUnitOfProc(AProcIdx): String`](DPT.Rsm.Reader.pas)
  — `SourceFiles[Procs[AProcIdx].SourceFileIdx].UnitName`, or `''`
  for a thunk (`SourceFileIdx < 0`) or out-of-range index.
* [`TRsmReader.DeclaringUnitOfProcNamed(AProcName): String`](DPT.Rsm.Reader.pas)
  — name-keyed convenience overload.

#### Verification (ground truth from the sibling `.map`)

`DebugTarget.map` block `Line numbers for DebugTarget(…DebugTarget.dpr)`
declares `TargetProcedure` in unit `DebugTarget`. The decode resolves
it correctly on **both** platforms:

| Fixture | nearest preceding `$70` | `DeclaringUnitOfProcNamed('TargetProcedure')` |
|---|---|---|
| Win32 | `…\DebugTarget.dpr` (full path, `$65`) | `DebugTarget` ✓ (was the wrong `DebugTarget.EnumGamma`) |
| Win64 | `…\DebugTarget.dpr` (full path, `$65`) | `DebugTarget` ✓ |

Generalises to large binaries: on `C:\MSE\TFW\TFW.rsm` the nearest
preceding `$70` before `TFormMain.Create` is `Tfw.Main.Form.pas`
(a normal `.pas`/`$64` introducer, already captured by §4.17) — the
correct declaring unit, with no intervening source-file `$70` in the
window.

Pinned by
[`Test.DPT.Rsm.Scanner.TestProcDeclaringUnitResolves32`/`…64`](../Test/Test.DPT.Rsm.Scanner.pas)
(positive: `TargetProcedure → DebugTarget`; negative guard: NOT
`DebugTarget.EnumGamma`; leakage guard: any `SourceFileIdx < 0` proc
and out-of-range indices resolve to `''`). The former §6.28 negative
pin `TestProcSourceFileCursorIsNotDeclaringUnit32` was replaced by
this positive pin. `TestSourceFileAttribution32/64` pins that
`System.pas` is the first source file and has no type imports.

> **What is still NOT decoded (§6.29).** The per-statement
> address → line table (the `.map`'s `Line numbers` arrays) is present
> in the `.rsm` per Embarcadero's docs but in an encoding not yet
> isolated: it is **not** a run of proc-entry address tokens. Encoding
> `TargetProcedure`'s line RVAs (`$DA00A`, `$DA032`, …) in the
> `(VA shl 4) or $07` proc-address wire form and scanning the whole
> file finds only the proc-entry RVA `$DA004` (the `$28` record's own
> address), not the per-statement RVAs — confirming the line table is
> delta/RLE-encoded in a dedicated section. The file is a TDS-style
> container with a fully-decoded 32-byte header (`+4` dir offset `$420`,
> `+8` unit count, `+C` version 1, `+10` link timestamp, `+18`
> 8-byte image base) → a typed source-search-path table at `$426` → a
> large HEAD of per-module debug sections (each opened by a `$70
> <SourceFile.pas>` introducer, holding `$67`/`$68` import-symbol refs,
> embedded code, and RTTI strings) → a compact TAIL symbol/type index
> (the `$35` module-dependency tree + the per-unit `$70`/`$2A`/`$28`/
> `$25` records §4.1–§4.18 decode). The per-statement line table is
> NOT in these sections (§6.29 round 4: the per-module bytecode is
> TYPE RTTI/layout, not lines); the proc → **declaring-unit** anchor
> this section delivers does not depend on it.

### 4.19 `61 4D <pb> 00 <ver>` per-unit module record

Every compilation unit (RTL/VCL **and** program) is one **module
record**, and the module records stand back to back through the whole
file. A unit ends with the byte `$61`; behind it the next one opens with
the four bytes the file header has at `+$14` (header layout in
§6.29), a 32-bit size and the head of the unit:

```
$61   4D <pb> 00 <ver>   <size: u32 LE>   <stamp: u32>   <4 bytes>   00 02 <NL> <name>   <body…>   $61
 |    \_ header +$14 _/   \_ to the next boundary _/
 closes the unit in front
```

* **Lead** `4D <pb> 00 <ver>`. `<pb>` is the platform byte, `$03` on
  Win32 and `$23` on Win64. `<ver>` is `$25` in the fixtures and `$24`
  in the TFW and Test.Lib files: 37 and 36, the versions of the
  compilers that built them (Delphi 13 and Delphi 12). The fixture pin
  compares the byte with `CompilerVersion` of the test build. The first
  unit (`System`) has no lead: behind the header comes the name of the
  executable at `+$20`, then its records.
* **`size`** (`+5..+8` from the `$61`) is the distance from this `$61`
  to the one that closes the unit, which is where the next boundary
  stands, and for the last unit the last byte of the file. Walking the
  sizes from the first boundary takes one step per unit behind the
  first (the unit count is header `+8`) and ends on `Sz - 1`, and every
  span between two boundaries holds exactly one `$70` source-file
  record (the span in front of the first boundary that of `System`):

  | File | Units | Steps | Units over 64 KB |
  |---|---|---|---|
  | DebugTarget Win32 | 50 | 49 | 18 |
  | DebugTarget Win64 | 50 | 49 | 18 |
  | TFW Win32 | 4,456 | 4,455 | 1,713 |
  | TFW Win64 | 4,452 | 4,451 | 1,874 |

  (Test.Lib: 1,639 units, 1,638 steps, 589 over 64 KB, counted with a
  script; its tests are skipped while the executable is missing.)

  An earlier reading took `+5..+6` for a u16 size and `+7..+8` for a
  field of flags (`$0000` at the small units, `$0002` at the `.dpr`),
  and the chain for a local one that held between neighbouring small
  units only. The "flags" are the upper half of the size: the chain
  seemed to break at every unit over 64 KB.
* **`stamp`**, the four bytes behind it and the name: not decoded
  (§6.82).
* **Body** holds, in order: the unit's `$70` source-file introducer
  (§4.18) and `$65`/`$64` used-unit list, the `$35` module-dependency
  records (§4.17), the `$25`/`$2A`/`$03` symbol/type/enum definitions,
  then a **type-RTTI / layout bytecode** region (recurring `XX 31`
  anchors + `<even> 05 <small>` triples, terminator `42 00`), a
  **section-name table** (`.text`/`.itext`/`.data`/`.bss`/`.tls` with
  per-section base values), and a trailing **per-segment base-VA table**
  (e.g. `$004DAF84`, `$004E1D68`, … the `.data`/`.bss`/`.tls`
  contributions). The RTTI/layout bytecode is present **even in the
  1-line `EnumAlpha` module** (which has one source line but one enum
  type, `TStatus`) — proving it scales with TYPE complexity, not source
  lines, which is how §6.29 round 4 refuted the round-3 hypothesis that
  this bytecode was the line table.

No current reader path consumes the module-record wrapper, the
RTTI/layout bytecode, or the segment-base table; the scanner walks the
inner `$70`/`$35`/`$2A`/`$28`/`$25` records directly and ignores the
`61 4D` framing (§6.82). Documented here because it is the structural
context §6.29's line-table search runs inside.

Pinned by
[`Test.DPT.Rsm.Scanner.TestModuleRecordChain32`/`…64`](../Test/Test.DPT.Rsm.Scanner.pas)
(`AuditModuleChain`: lead, steps, end of the walk, one source file per
span, the program's source files right behind their boundaries) and on
TFW by
[`Test.DPT.Rsm.Taifun.TestTfwUnitBoundaries`](../Test/Test.DPT.Rsm.Taifun.pas).

### 4.20 `$43` ENUM_TYPE_DEF_TAG — enumeration definition, and enums by unit

Which type is an enumeration, how wide it is stored and what its
elements are called is answered **per unit**, from three records that
all carry the type's number in the unit they stand in (§4.17 "Type
index"):

| Record | Gives |
|---|---|
| `$2A` type-registry entry | number → name, and the link token an importing unit's `$66` entry carries |
| `$25` ordinal constant (§4.6.1) | (number, value) → name of the element |
| `$43` enumeration definition | number → lowest and highest value, storage size, scoped flag |

#### The `$2A` head, as read for this

```
$2A  <NL>  <Name>  <form>  <flags>  <third: $00 | $08>  [<token: 4 bytes> when form has $80]  <type number: varint>  …
```

[`TRsmScanner.HandleUnitTypeEntry`](DPT.Rsm.Scanner.pas) reads exactly
this much of every entry and stores it under (unit, number) in
[`TRsmUnitTypes`](DPT.Rsm.UnitTypes.pas); `HandleTypeRegistryRecord`
goes on reading the same record for the file-wide tables (§4.8). What
the entries show:

* **An instance of a generic type has third byte `$08`
  (`THIRD_INSTANCE`, `Entry.IsInstance = True`).** Every unit that
  instantiates a generic type registers the instance as a type of its
  own, with a type number of that unit and the name
  `{Unit of the generic type}Name<Arguments>` (e.g.
  `{System.Generics.Collections}TList<System.Integer>`,
  `{DebugTarget.GenericInstances}TGiBox<System.Byte>`). Requiring the
  name to open with `'{'` whenever the third byte is `$08` rejects
  chance `$2A` hits that carry `$08` at `HeadOff + 2` (pinned by
  `Test.DPT.Rsm.GenericInstances.TestInstanceLeakageGuards32/64`: a
  synthetic entry with a plain name and `$08` is not registered, and
  every instance entry of the fixture has a brace name).

* **A plain alias is a second entry with the number of the type it
  stands for.** `TUeAlias = TUeColor` (TUeColor imported as number 7):
  `2A 08 'TUeAlias' 00 00 00 0E` — number 7, an *import* number. An
  alias of a type of the same unit carries that type's own number. So
  one number can have several names, and the number of an entry need
  not lie behind the import list.
* **A distinct type (`type T = type X`) has form `$18` and the number of
  a `$6E` import entry named after its base** (§4.17): `TUeDistinct =
  type TUeColor` is `18 00 00 10 …`, number 8. The import leads to the
  same declaration as the base type, so the distinct type resolves like
  it.
* **A type declared inside a routine** has the member trailer in the
  variant `$9C $11 <varint> $FF` behind the number.
* **An entry inside another type** (`TUeHost.TMode`) appears twice: with
  the qualified name and flags `$00`, and with the short name and flags
  ≠ 0. A lookup by number prefers the entry without flags.
* **Form bits.** `$80` = link token. `$20` goes with a location behind
  the number (the type has run-time type information: `TUeColor A8 … 0A
  C7 5E DD 04`, while `TUeLevel 88 … 0C 00`, an enumeration with explicit
  values and therefore without RTTI, has `00` there). `$40` occurs **in
  Win64 files only** — 49 entries of DebugTarget.rsm, 1,491 of TFW's;
  in the fixture program four records with managed fields (`TMixedRec`,
  `TWithHeader`, `TPrimitives`, `TPropRec` — but not every such record:
  `TPair` has a string field and no `$40`), in TFW also enumerations
  and classes. None of the bits changes the head. The low three bits
  are never set in a real entry and serve as the filter against chance
  hits. Meaning of `$40`, `$10`, `$08`: §6.63.

  The `$40` bit is why this needed a Win64 pin: while the reader took it
  for noise, 75 of 6,242 enumerated types of the Win64 TFW file had no
  element names (`TRttiParserType E8 00 00 16 83 05 D6 7D 05` is one) —
  an entry that is not recorded cannot be the target of an import. All
  75 resolve since the bit is accepted. Pinned by
  `Test.DPT.Rsm.UnitEnums.TestWin64FormBitKeepsEntryHead32/64`.

#### From an import to the declaration

A number up to the unit's import count is an import; the type's
enumeration definition and constants stand in the unit that declares
it. [`TRsmReader.FollowTypeNumber`](DPT.Rsm.Reader.pas) follows it:

1. The import's segment header (`$64` / `$65`, §4.17) names the
   declaring unit.
2. In that unit, the `$2A` entry with the **same link token** as the
   import's `$66` entry is the type. Its number is the answer when it
   is one of that unit's own types.
3. When the entry's number is itself an import of that unit (the alias
   case above), or no entry has the token, the walk continues from
   there — in the second case by the imported **name**: a `$66 'DWORD'`
   entry carries the token of the type `DWORD` stands for, which the
   unit that only re-exports the name does not have an entry for. At
   most 8 hops.

The **System unit** takes part like any other: its introducer is the
only `.pas` one followed by `$65` instead of `$64`, and it is recorded
as source file 0 with a complete, empty import list (§4.18).

#### The definition record

```
$43  <rtti: varint>  <size: varint>  <symbol: varint>  <owner type: varint>
     <first element symbol: varint>  <scoped: $00 | $02>  <base type: varint>
     <lowest: signed varint>  <highest: signed varint>  <varint>
```

| Type | Bytes | Fields |
|---|---|---|
| `TUeColor = (ueRed, ueGreen, ueBlue)` | `43 39 01 02 5A 00 42 00 0A 00 04 FD 03` | rtti 78, 1 byte, symbol 45, no owner, first element 33, base 5, 0 .. 2 |
| `TUeLevel = (uelLow = 3, uelMid = 40, uelHigh = 300)` | `43 00 04 5C 00 48 00 0C 06 B1 04 F1 03` | rtti 0, 2 bytes, base 6, 3 .. 300 |
| `TUeSign = (uesMinus = -1, uesZero, uesPlus)` | `43 00 02 5E 00 4E 00 0E FE 02 AA` | rtti 0, 1 byte, base 7, −1 .. 1 |
| `TUeHost.TMode` (nested in a class) | `43 41 01 02 60 12 54 00 10 00 04 FD 03` | owner 9 = `TUeHost`, base 8, 0 .. 2 |
| `TUeScoped = (uescFirst, uescSecond)` under `{$SCOPEDENUMS ON}` | `43 25 01 02 86 00 72 02 22 00 02 FD 03` | scoped `$02`, base 17, 0 .. 1 |
| `TUeSub = ueGreen..ueBlue` | `43 62 02 7C 00 00 00 0E 02 04 FD 03` | first element **0**, base 7 = the import of `TUeColor`, 1 .. 2 |

* **size** is the storage size in bytes: 1, 2 or 4.
* **rtti** is 0 for an enumeration without run-time type information
  (explicit element values) and another number otherwise; what the
  number is was not looked at.
* **owner type** is the number of the type the enumeration is nested
  in, 0 for none.
* **scoped** is `$02` for a type declared under `{$SCOPEDENUMS ON}`
  (`TUeScoped`; 38 enumerations of the RTL units in DebugTarget.rsm,
  `TUnicodeCategory` and `TStringSplitOptions` among them) and `$00`
  otherwise.
* **base type** is the number of the enumeration the values belong to.
  For an enumeration that is its own number, and *first element symbol*
  is set.
* The same record with **first element symbol 0** defines a
  **subrange** of the enumeration *base type*. The subrange's own
  number is not in the record; it is the record's place among the
  definitions of the unit. This handler skips these records;
  `TRsmReader.TryGetEnumTypeDef` reads the subrange from the run of
  definitions (§4.21 "What the reader offers").
* The trailing varint is 255 for every enumeration starting at 0 in the
  samples, 252 for `TUeLevel` and 85 for `TUeSign`; not decoded.

The record has no name. It is one of the unit's **type definitions**,
the run of records at the end of the unit's block, one per type the
unit declares and in the order of the type numbers — §4.21, which
gives every tag. The Boolean types, which a `$03` record lists like an
enumeration (`False`, `True`), have **no** `$43`: their definition is
a range (`$41`).

Because nothing but the field layout marks the record and the tag byte
is the letter `C`, [`TRsmScanner.HandleEnumTypeDefRecord`](DPT.Rsm.Scanner.pas)
only collects **candidates**: the layout must parse, the base type must
be one of the unit's own types (which requires the import list to have
been read to its end), the size must hold the value range, and the
first element symbol must be set. [`TRsmUnitTypes.Seal`](DPT.Rsm.UnitTypes.pas)
keeps a candidate when the unit has a constant of that type with the
lowest value and one with the highest — the first and the last element.
A script that applies the same rules counted 176 definitions in
DebugTarget.rsm and 5,408 in the Win32 TFW file. The record is not
consumed. This candidate pass is older than the reader of the runs and
was left as it is (§6.78).

#### What the reader offers

All take a unit (an index into `SourceFiles`) and a type index in that
unit's numbering, as the records carry it:

* [`TRsmReader.ResolveTypeDefinition`](DPT.Rsm.Reader.pas) — declaring
  unit, number there, and name.
* [`TRsmReader.ClassifyEnumTypeIndex`](DPT.Rsm.Reader.pas) — `eaEnum`,
  `eaNotEnum`, or `eaUnknown` when the declaration cannot be located.
  There is no other source to ask for `eaUnknown`.
* [`TRsmReader.TryGetEnumTypeDef`](DPT.Rsm.Reader.pas) — size and value
  range.
* [`TRsmReader.TryGetEnumElementName`](DPT.Rsm.Reader.pas) — the
  constant of the declaring unit with that type and value; of several
  the one declared first, which is the element (`const X = ueRed` comes
  later). A name of any length, with its non-ASCII letters.
* [`TRsmReader.ResolveUnitTypeIndex`](DPT.Rsm.Reader.pas) names a
  unit-own type from its `$2A` entry now (it returned `tioUnitOwn`
  without a name before).

Where the units and numbers come from: a parameter or local through
its routine (`TRsmProc.SourceFileIdx`, `TRsmLocal.TypeIdx`), a
unit-level variable through `FindGlobalSourceFileIdx`, a **field**
through `TRsmClassMember.SourceFileIdx` / `UnitTypeIdx`, which the
Format-A linker stamps from the field record (§4.9).

> **Consumer note.** [DPT.Debugger.Evaluate.pas `AutoDetectFormatterName`](DPT.Debugger.Evaluate.pas)
> asks the unit's tables first for a field, a whole-name local and a
> asks the unit's tables for a field, a whole-name local and a
> unit-level variable (`UnitEnumLookup`). `eaEnum` selects the `enum`
> formatter; nothing else does. [`TDebugger.FormatEnum`](DPT.Debugger.pas)
> reads exactly the definition's size, sign-extends when the lowest
> value is negative, and prints `Name (ordinal)`, or `<unknown>
> (ordinal)` for a value without a constant.

#### The file-wide tables: removed from the readers

Before, a second path keyed a type by the raw bytes of a number, as if
it were one id for the file: `TRsmReader.IsEnumTypeId` /
`TryGetEnumConstantName`, the scope-local bridge (§5.3), the field-alias
bridge (§4.15) and three fallbacks in the evaluator (`EnumLookup`,
`TryNameBasedEnumLookup`, width probing in `FormatEnum`). Measured
before the removal, with the fallback calls logged:

* The debugger suite on both platforms reached none of the three
  evaluator fallbacks (0 calls).
* In TFW the unit tables left `eaUnknown` for 1,243 of 1,083,507
  parameters and locals and 7 of 58,358 unit-level variables; the ones
  looked at are arrays and procedural types.
* Asked with a unit's type number, `IsEnumTypeId` said "enum" for
  935,786 TFW locals; for 916,638 of them the unit's tables say it is
  none. The lookup answered for a foreign type in nearly every case it
  was consulted.

`TRsmEnumDecoder` still builds its id tables (`EnumTypeIds`,
`EnumConstNames`, `CrossUnitEnumIds`, `EnumAliasesByPrimary`); nothing
outside the tests reads them (§6.68). It remains the source of
`TRsmReader.EnumDefs`, which RsmDesk lists and the audits compare
against. The enumerations of the **program file** are entered there
after the scan by [`TRsmScanner.PublishProgramEnums`](DPT.Rsm.Scanner.pas),
from the program's `$43` definitions. Before, the constant handler
entered a `$0A` constant whose 2-byte type number had the second byte
`$2E` (§4.6.1) — a rule that held the element names of DebugTarget.dpr
and of no program with another import count.

#### Pins

[Test.DPT.Rsm.UnitEnums](../Test/Test.DPT.Rsm.UnitEnums.pas), on the
fixture units DebugTarget.UnitEnums and DebugTarget.UnitEnums.Types
(the units are small, so every type number has one byte and none lies
near 2944):

* `TestOwnEnumVariablesResolve32/64`, `TestImportedEnumVariablesResolve32/64`
  — locals of enumerations the unit declares (also one declared inside
  the routine) and of imported ones; two units' `TStatus` under their
  own elements; values up to 300 and a negative one.
* `TestNonEnumsAreNotEnums32/64` — leakage guard: an `Integer`
  parameter, a local of the unit's own record type and object references
  answer `eaNotEnum` and get no element name, although the unit has a
  plain constant (`UeLimit = 2`) whose value is an element's ordinal.
* `TestTypeNamesAndDefinitions32/64`, `TestUnitVariablesResolve32/64`,
  `TestEnumFieldsResolve32/64` — names and declaring units; unit-level
  variables; fields, including one of an enumeration nested in the
  class.
* `TestDerivedEnumTypes32/64` — alias, alias of an own type, distinct
  type, and a subrange of an imported enumeration (`TUeSub`), which
  resolves to the elements of the enumeration.
* `TestElementNamesUnshortened32/64` — a 71-character element name and
  `ueuGrün`.
* `TestScopedEnumFlag32/64` — the scoped flag, set for `TUeScoped` and
  clear for two other enumerations.
* `TestEnumDefinitionRecordsAgree32/64` — every `$03` definition of the
  file is compared with what the per-unit path gives for the variables
  of that type.
* `TestEnumVariablesLive32/64`, `TestDerivedEnumVariablesLive32/64` —
  `evaluate` and `get_locals` in a running fixture.
* `TestWin64FormBitKeepsEntryHead32/64` — see above.
* `TestMemberTypingCoverage32/64` — how far the members of the whole
  file are typed, with floors. Win32 fixture: 1,364 structs with 6,573
  members, 6,113 with the type index of a field record (5,730 resolve
  to a type name), 816 typed with a class or record, 112 as a pointer
  to a record.

On the large corpus
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwEnumVariablesResolveByUnit`
runs the same comparison: in the Win32 file 15,482 parameters and
locals of 6,297 (unit, type index) pairs, in the Win64 file 15,467 of
6,287, all with the elements of their `$03` record. Left out are 128
pairs whose type shares its name with another type (the `$03` record
cannot be assigned), and the Boolean types (3,261 / 3,198 pairs).
Before the change the comparison found the elements of 40 pairs in the
Win32 file.

### 4.21 `$40` .. `$5B` — the type definitions of a unit

Every type a unit declares has a **definition**: a record that says what
the type is — a pointer names the type it points to, a set its element
type, a record its fields, a class its parent and its members. The
definitions of a unit stand together, as one run, at the end of the
unit's block:

```
$70 <source file> ...            introducer, import block (§4.17, §4.18)
... declarations, routines ...   $2A, $25, $20, $28, ...
<definition> <definition> ...    one per own type, in the order of the type numbers
$6C <length> <code and data> $6D <number> $00 $00     the unit's code block
```

Reader: [DPT.Rsm.TypeDefs.pas](DPT.Rsm.TypeDefs.pas) —
`TRsmTypeDefWalker` reads one definition, `TRsmTypeDefScanner` finds
the run of each unit. The tag constants are `TRsmTypeDefTag`.

#### Numbering

A definition has **no name and does not carry its number**. The number
follows from its place: the first definition of the run is the type
behind the unit's last type import (§4.17 "Type index"), the next one
the number after it. Every type a definition refers to is again a type
number of the unit — an import or one of its own.

The name belongs to the `$2A` registry entry with the same number
(§4.20 "The `$2A` head"). Not every definition has one: the array type
of a field declared as `array[0..3] of Integer`, the range `0..3` in
it, the type of a `class of` written in place — they have a number and
a definition and no entry. A type with two names (`TAlias =
TOriginal`) has two entries with one number and one definition.

The unit `System` imports no type; its numbering starts at 1 with
`Boolean`, and its run holds the tags no other unit has (the string
types, the variants, the file types).

#### The head

```
<tag>  <rtti: varint>  <size: varint>  <symbol: varint>  <owner: varint>  ...
```

* **size** — bytes a value of the type takes; 0 for a type without a
  value size.
* **symbol** — the number of the type's declaration among the
  declarations of the unit (§6.73), 0 for a type no declaration names.
* **owner** — the number of the type this one is declared inside
  (a nested type, the array type of a field), 0 for none.
* **rtti** — 0 for a type without run-time type information; what the
  number is otherwise was not looked at.

Samples from `DebugTarget.TypeDefs.Other` (Win32; the unit imports
three types, `Integer` is import 1):

| Type | Number | Bytes | Reading |
|---|---|---|---|
| `TTdoPoint = record TdX, TdY: Integer end` | 4 | `4D 7C 10 2E 00  00 02 83 00 25 3F 00 00  2C 03 'TdX' 00 02 00 02 00 9C 01 50 07 00 00 08 08 FF  2C 03 'TdY' 00 02 00 02 08 9C 01 52 07 00 00 08 08 FF  63` | size 8, symbol 23; two fields of type 1 at the offsets 0 and 4, each naming type 4 as its owner |
| `PTdoTrap = ^TTdoPoint` | 6 | `45 28 08 32 00 08 00` | size 4, symbol 25, target type 4 |
| `array[0..5] of TTdoPoint` (the type of `GTdoPoints`) | 9 | `4C 00 60 00 00 02 1A 08` | size 48, no symbol, index type 13, element type 4 |
| the base type of the index ranges | 10 | `44 00 08 00 00 14 0F 00 00 00 80 0F FF FF FF 7F A0` | size 4, base type 10 (itself), −2147483648 .. 2147483647 |
| `array[0..3] of Integer` (`TTdoTrap.TdPad`) | 12 | `4C 00 20 00 0A 02 1C 02` | size 16, owner 5 = `TTdoTrap`, index type 14, element type 1 |
| `0..5` | 13 | `44 00 02 00 00 14 00 0A FD 03` | size 1, base type 10, 0 .. 5 |

`PTdoTrap` is named after `TTdoTrap` and points to `TTdoPoint`; its
definition says so. The same holds for `TTdoRef = ^TTdoPoint`, which is
named after no record, and for a pointer type without any name.

#### What each tag adds

`v` is an unsigned prefix varint (§2), `sv` a signed one, `b` a raw
byte, `T` a varint that is a type number of the unit. A field without
a description is read and not used.

| Tag | Type | Behind the head |
|---|---|---|
| `$40` | untyped | `b` |
| `$41` `$42` `$44` `$51` `$56` | ordinal range: Boolean, AnsiChar, integer, WideChar, 64-bit integer | `T` base type, `sv` lowest, `sv` highest, `v` |
| `$43` | enumeration, or a subrange of one | `v` first element symbol, `b` scoped (`$00` / `$02`), `T` base type, `sv` lowest, `sv` highest, `v` (§4.20) |
| `$45` | pointer | `T` target, `v` |
| `$47` | metaclass (`class of`) | `T` class, `v` |
| `$58` | dynamic array | `T` the array type it stands for, `v` |
| `$49` | floating point | `b`, and a second `b` when the first has bit 7 |
| `$4A` | set | `b`, `T` element type |
| `$4C` | array | `b`, `T` index type, `T` element type |
| `$4B` `$55` `$5B` | ShortString, WideString, UnicodeString | `b`, `T` index type, `T` element type, `v` |
| `$52` | AnsiString | `b`, `T` index type, `T` element type, `v` code page (0 for `AnsiString` itself) |
| `$4F` | `file`, `file of T` | `T` element type |
| `$50` | `Text` | — |
| `$53` | Variant, OleVariant | `b` |
| `$48` | procedural type | `v`, `T` result type (0 for a procedure), calling-convention bytes `$80` .. `$8F`, an optional generic annotation (`$A5`, then `$A7 ...` or `$A8 v`), an optional argument block, `$63` |
| `$4D` | record | `v b b v v v v`, members, `$63` |
| `$4E` | `object` (old style) | `v b b`, `T` parent (0 for none), `sv v v v`, members, `$63` |
| `$46` | class | `v b b`, `T` parent, `v v v v sv v v v`, `v` number of implemented interfaces and that many interface entries, members, `$63` |
| `$57` | class or record helper | as the class up to the count, then `v v` in place of the interface entries, members, `$63` |
| `$54` | interface, dispinterface; also the type of a method reference (`reference to`) | `v`, `T` parent, `v`, 16 raw bytes (the GUID), `v v v`, members, `$63` |
| `$59` | type parameter of a generic type | `v` count and that many `v`, `v` |
| `$5A` | instance of a generic type | `v`, `T` generic type (`RefNumber`), `v` count and per argument `T` argument (`Args`) and an argument tail, `T` instance definition (`InstanceNumber`; 0 for an instance inside generic code whose arguments are type parameters) |

An **interface entry** of a class:

```
T interface   v   sv   v count  count * ( v  v  $01  <name> )   v  v   ( $00 | <length + 1: varint> <characters> )
```

The counted items are the method resolution clauses. The last part is
the name under which the class lists the interface when that is not
the interface's own (`TTdmAliased = class(TInterfacedObject, ITdmAlias,
IUnknown)` with `ITdmAlias = ITdmBase`): its length plus one and the
characters; `$00` for none.

An **argument tail** (`$5A`, `$A7`) is a count and that many varints.
The count 6 announces two names instead — the argument's type and its
unit, each as length plus one and the characters — for a type the unit
cannot import; seen in TFW, not reproduced in the fixture.

#### Members

The members of a record, object, class, helper or interface, up to the
closing `$63`:

```
<tag>  <name>  <form: varint>  <flags: b>  <third: b>  [$04]   ...   [ $9C <items> $FF ]
```

`<name>` is a length byte and the characters, or `$FF` and a 32-bit
length. The byte `$04` follows when *third* has bit 0. *third* may have
the bits `$01`, `$02`, `$08` and `$10`, no others.

| Tag | Member | Behind the lead |
|---|---|---|
| `$2C` | field | `T` type, `v` offset; a trailer always follows. The name may be empty (the accessor of a variant part). |
| `$2A` | nested type | `T` type |
| `$2D` | class variable | `T` type, `v` |
| `$32` | read like `$2D`; what it declares was not looked at | `T` type, `v` |
| `$2E` `$2F` `$30` | method, constructor, destructor | in a class, record or object: `v` slot, `v` routine, `$01` when *routine* is not 0, `v`. In an interface: `v` slot, `sv` dispatch id (0 for none), `v`. The name may be empty (a slot nothing is declared for). |
| `$31` | property | nine `v`. In a dispinterface, where *flags* has both bits of `$18`: `T` type, `v` access, `sv` dispatch id. |
| `$25` | constant | four raw bytes when *form* has bit `$40`, `T` type, a value |

A **value** is a kind byte and, for kind `$00`, a zero byte and a
signed varint; for the kinds `$02`, `$04`, `$06`, `$08` and `$0A` a
length and that many bytes (the image of a string, a set, a
floating-point value, ...).

Between two members `$9E <sv>` (the routine marker of §6.73) or `$A3
<v>` may stand; seen in TFW, not reproduced in the fixture.

*third* bit 0 with its `$04` marks a field of the frame class of an
anonymous method that holds a variable declared inside a block
(`TdmClosure$ActRec` of the fixture). The bits `$08` and `$10` were
seen on class variables of generic types (`TTdmGeneric<T>`); what they
and `$02` say is not known.

#### The trailer of a member

`$9C`, items, `$FF` — the attribute record of §6.73, read completely
here:

| Item | Content |
|---|---|
| `$01` | `v` symbol, `v` flags; then, each only with its flag: bit 23 `v` the type the member belongs to; bit 18 a template (below); bit 0 `v` length and that many bytes; bit 31 the attributes |
| `$08` | `v`, `v` length and that many bytes |
| `$09` `$11` | `v v` |
| `$14` | `v v`, `v` count and per step `v` kind, `v v`, and for kind 0 a length and that many bytes — the path of a property that reads a field of a field (kind 0: a field, with its name) or an element of an array field (kind 1) |
| `$17` | `v` and two type descriptions (§4.2) |

**Bit 23 is what ties a run to its numbers**: the member of a type
names the number of that type. `TdX` above ends in `08` = 4, the
number of `TTdoPoint`.

The **attributes** (`[Volatile]`, `[TdmMark(9)]`): a count, and per
attribute `v` its type, `v`, `v` its constructor, `v` the number of
arguments and per argument `$00`, `v` and a value.

A **template** is the value of a typed constant that a generic type
declares (`TTdmThunks<T>.TdmSizes: array[0..1] of Integer = (SizeOf(T),
SizeOf(T) * 2)`). It cannot be computed before the type is
instantiated, so the file keeps what the compiler needs to compute it
then:

```
$00 $1A <length: v> <length bytes>
<7 * v>  <count: v>  <v>  <v>  <n: v>   n * <32 bit>
count * ( <symbol: v>  <5 * v> )
<v> ... <v>  <symbol of the enclosing type: v>  $00
```

The first of the seven numbers is 0 on Win32 and 1 on Win64. The
varints behind the symbol table refer to types and symbols; how they
are grouped is not decoded (§6.75). They end with the declaration
number of the type the constant belongs to — the *symbol* of the
definition's head — and a zero byte, and the trailer's `$FF` follows at
once: the reader steps varint by varint until it stands in front of
that. The same block stands behind the record of a generic routine,
outside the run, and is not read there.

#### Procedural types

The argument block of a `$48`:

```
$6A  <argument> ...  [ <inner block> ]  <default value> ...  $6B  <default value> ...
```

* An **argument** is a record with a tag `$21` .. `$24` and the grammar
  of a parameter record (§4.2): name, `v` form, `$00`, `$00` or `$01
  $04`, four raw bytes when *form* has bit `$40`, `T` type, `sv`, and a
  trailer as above (whose item `$01` has no owner).
* The **inner block** is a second `$6A ... $6B` for a type with a
  hidden `Self` (`procedure of object`, a method reference).
* A **default value** is a constant shaped like the constant member of
  a type (`$25`, name, form, two bytes, type, value); the constants
  stand in front of the `$6B` or behind it.

#### Records between definitions

| Bytes | What |
|---|---|
| `$A0 b <length: v> <bytes>` | conditional text |
| `$A1 v v v v <count: v> count * v`, nested `$A1` groups, `$A2` | the groups of a record with a variant part |
| `$A5`, `$A7 v <count> count * (v <argument tail>)`, `$A8 v` | a generic annotation |
| `$9A v v` | behind a procedural type with default values |
| `$69 <name> v v v` | an export |

What they say is not decoded beyond their length (§6.75).

#### The code block

```
$6C  <length: varint>  <code and data>  $6D  <number: varint>  $00 $00  ...
```

The closing `$6D` stands *length* bytes behind the length. The two
zero bytes behind its number are part of the reader's check
(`IsCodeBlockAt`): without them the letters `l` and `m` of a long name
pass for a block.

#### Finding the run

Nothing marks the first definition. `TRsmTypeDefScanner.ScanUnit` finds
it by trying, for each unit whose type imports were read to the end
(only then is the number of the first own type known):

1. A **walk** starts at a byte that is a definition tag and reads
   definition after definition, and the records between them, strictly
   by the grammar. It is a candidate when it arrives at a code block.
2. A candidate is **accepted** (`Validate`) when the unit agrees with
   the numbers the walk gives its definitions: a member names the
   number of its type; an enumeration or an ordinal range that is its
   own base type names its own number; no definition refers to a
   number behind the last one; every type the unit registers by name
   in front of the run is one of the definitions and that definition
   names a declaration. A walk in which a definition names its own
   number is taken at once. One that only fits the registered names is
   weak evidence — a few bytes of a long name pass for one definition
   and a code block, and one registered name is quickly matched — so
   it is taken only when no better walk turns up, the longest of them
   (`UnitsByNames`).
3. A walk may start a few definitions **in front of the run** and join
   it. The last member that names its type fixes where the numbering
   starts (`ImpliedSkip`); without one, up to 16 leading definitions
   are tried as not belonging to the run.
4. The run follows the routines of the unit. The search first starts
   at the record of the unit's **last routine** and takes only a walk
   whose numbering is fixed; when that finds nothing — the unit has no
   routine, or the last routine's record lies in front of the first
   `$9E $FE` — it starts behind the first `$9E $FE` of the unit.

Three memories keep the tries linear in the size of the unit:

* a walk that breaks on the grammar breaks again from each of its
  definitions, so their positions end every walk that arrives there
  (the dead set);
* a walk that arrives at a code block but is not the run is kept; a
  later walk that reaches one of its definitions takes the rest from
  it without reading or copying it (`DefAt`). Copying the joined part
  made the unit `Spring.Collections` of TFW, 86,960 definitions, take
  21.8 s of a 24.6 s phase;
* a walk of 16 or more definitions that arrives at a code block has
  found the code block of the unit; nothing behind it is tried.

Two ways a run was lost, each with a pin:

* **The unit is missing.** The `$70` introducer names the source file
  behind one length byte. `HandleSourceFileIntroRecord` capped that
  length at 64; a unit whose file name is longer was not recorded, and
  its records — types, routines, run and code block — counted as part
  of the unit in front of it, which then showed two runs.
  `Tfw.Dashboard.Analysis.PassiveRechnungsabgrenzung.DataCollector.pas`
  (67 characters) was the one such unit of TFW; all 114 registered
  types that lay "behind the run of their unit" belonged to it. The
  name now takes whatever the length byte says (§4.18).
* **A template.** Without the template of a typed constant of a
  generic type the walk through `Spring.Collections` broke inside the
  definition that holds one.

#### Instances of generic types

An instance of a generic type is a type of the unit that instantiates
it:

* It has its own type number in that unit, a `$2A` registry entry with
  third head byte `$08` (`IsInstance`) named
  `{Unit of the generic type}Name<Arguments>` (§4.20), and **its own
  definition** of the kind the generic type has (pinned for `$46`
  class and `$4D` record) that lists its fields at the offsets and with
  the types *this* instance has. A nested record of a generic class
  (`TGiBox<T>.TGiSlot`) is instantiated alongside the class as its own
  `$4D` definition with `OwnerNumber` equal to the class instance's
  number.
* Whenever the generic type declares at least one routine, the unit's
  run also holds a `$5A` (`GENERIC_INSTANCE`) definition naming the
  generic type (`RefNumber` — an import when the generic type comes from
  another unit), the type arguments in order (`ArgCount`, `Args[0..3]`)
  and the number of the instance's own definition (`InstanceNumber`).
  An instance of a generic record without routines (`TGiBare<Word>`) has
  its `$4D` definition and no `$5A`.
* Variables, parameters (`Self` of an instantiated generic method
  included) and `$2C` field records carry the number of the **instance**
  (never that of `$5A`). Because every unit that uses an instance
  registers it under its own number while `TRsmStructDiscoverer` lists
  at most one struct per bare name, [`TRsmReader.FindStructByTypeNumber`](DPT.Rsm.Reader.pas)
  falls back to [`FindInstanceStruct`](DPT.Rsm.Reader.pas) (cached in
  `FInstanceStructByName`) when the struct is not in the unit's own byte
  range: it strips the leading `{Unit}`, looks up the struct by name,
  and accepts it only when the unit in which that struct stands also
  registers an `IsInstance` entry with the **exact** `{Unit}Name<Arguments>`
  string — preventing a same-named generic type of another unit from
  being bound.
* Every instance has its own routines: a method of the generic type is
  compiled once per instance, into the unit that instantiates it. The
  `.map` lists the lines of such a routine in a section of the
  instantiating unit whose header names the **source file of the generic
  type** — `Line numbers for DebugTarget.GenericInstances.Other(DebugTarget.GenericInstances.pas)`
  for `TGiBox<Word>` — and a unit has sections with the source files of
  the RTL generics it instantiates (`System.Generics.Collections.pas`).
  So a line of a source file is found by the source file of the line
  entries, not by their unit ([DPT.MapFileParser.pas `RoutinesOfSourceLine`](DPT.MapFileParser.pas),
  `TMapLineNumber.SourceName`): it has code in one routine per instance,
  and in each at the lowest address of the line in that routine (a line
  that heads a loop has code at two places of one routine). A breakpoint
  on the line holds one hardware breakpoint per routine
  ([DPT.Debugger.pas `SetBreakpoint`](DPT.Debugger.pas), the `.map`
  address in `TBreakpoint.MapVA` until the process exists, the routine in
  `RoutineName`), so the target stops in every instance; before, it held
  the first entry whose *unit* matched — one instance, and for a line
  without code of its own (line 47 of `DebugTarget.GenericInstances.pas`,
  the head of a record) the code of an RTL generic the unit
  instantiates. When the free slots of the four do not reach, the first
  routines are armed; pending breakpoints leave one slot for each pending
  line after them (`AKeepFree`), and MCP `set_breakpoint` says how many
  routines the line has, how many are armed and names the others
  ([DPT.MCP.Server.pas `DescribeBreakpoint`](DPT.MCP.Server.pas));
  `list_breakpoints` gives the routine of each address. What is left is
  §6.81.

#### What the reader offers

* [`TRsmUnitTypes.FindTypeDef`, `TypeDefCount`, `TypeDefFirstNumber`](DPT.Rsm.UnitTypes.pas)
  — the position of the definition of a unit's own type number.
* [`TRsmScanner.ReadTypeDef`, `TypeDefTagOf`](DPT.Rsm.Scanner.pas) —
  the definition of an own type as a `TRsmTypeDef`: tag, size, symbol,
  owner, the type it refers to (`RefNumber`: target of a pointer, class
  of a metaclass, element type, base type, parent, result type, generic
  type of a `$5A`), index type, value range, first element, code page,
  and for `$5A` the instance definition (`InstanceNumber`) and type
  arguments (`ArgCount`, `Args`). Definitions are read on demand from
  their stored position; only the positions are kept.
* [`TRsmReader.TryGetTypeDef`](DPT.Rsm.Reader.pas) — the same for a
  type index of any unit: the index is followed to the unit that
  declares the type first (§4.17 "From an import to the declaration").
* [`TRsmReader.DescribeUnitType`](DPT.Rsm.Reader.pas) reports `DefTag`
  and, for a pointer type, `PointerTargetIdx`: the record its
  definition names (`PointerTargetOfTypeDef`), followed across units.
  The name of the pointer type plays no part. Only where the
  definitions of the declaring unit were not found (`DefTag` 0) is a
  pointer type named `PX` still taken to point to the record `TX` of
  its unit.
* [`TRsmReader.TryGetEnumTypeDef`](DPT.Rsm.Reader.pas) resolves a
  **subrange of an enumeration** (`TUeSub = ueGreen..ueBlue`): its
  definition is a `$43` without a first element whose base type is the
  enumeration. The elements are the enumeration's, value range and
  storage size the subrange's own — `TTdmLevel = (tdmLow = 3, tdmMid =
  40, tdmHigh = 300)` takes two bytes, `TTdmLevelSub = tdmLow..tdmMid`
  one.
* [`TRsmFormatALinker.LinkFieldsFromFormatA`](DPT.Rsm.FormatALinker.pas)
  sets `Member.PointerTargetTypeIdx` of a field from the definition of
  the field's pointer type (§4.9 "Typing the member").

> **Consumer note.** The evaluator's first hop through a pointer
> variable or a pointer field (`LTdRef.TdX`, `Self.FTdRef.TdX`) takes
> the record from these two places, so it reads the layout of the
> record the type points to even when the type is named after another
> record or after none. `TDebugger.UseTd32 := False` makes a session
> ignore the TD32 information of the executable; the live pins run
> both ways.

#### Numbers

| | Units with complete imports | With a run | Definitions | By the last routine |
|---|---|---|---|---|
| TFW Win32 | 4,456 | 4,455 | 2,618,341 | 1,750 |
| TFW Win64 | 4,452 | 4,451 | 4,966,948 | 1,765 |

The unit without a run is the program file, which declares no type.
Every run is confirmed by a definition that names its own number; none
is taken by the registered names alone. No definition fails to read
again from its stored position. The phase `ScanTypeDefinitions` takes
2.2 to 2.6 s of the load of the Win32 file and about 3.8 s for the
Win64 file. The whole load of the Win32 file (P-core-pinned) took 19 s
before the phase existed, 22 to 23 s with it, and takes 25 to 27 s
since the routines of generic instances and of operators are read
(§4.1): `ScanSymbolStream` went from about 6 s to about 8 s for 310,399
more routines and a million more parameters and locals.

Of 20,035 named pointer types in TFW Win32 (generic-instance pointer
types such as `{System.Generics.Collections}TList<…>.ParrayofT`
included), 14,527 lead to a discovered record. The naming rule `PX` →
`TX` would have named the same record for 1,786 of them, **another
record for 1,122**, and none for 11,619; 145 pointer types are named
after a record they do not point to (`System.PShortString` is no pointer
to a record `TShortString`).

The Win64 files hold many more definitions because of the untyped ones
(`$40`: 2,352,559 against 5,695) — §6.76.

#### Pins

[Test.DPT.Rsm.TypeDefs.pas](../Test/Test.DPT.Rsm.TypeDefs.pas), each
for Win32 and Win64, on the fixture units `DebugTarget.TypeDefs`,
`DebugTarget.TypeDefs.Other` and `DebugTarget.TypeDefs.Members`:

* `TestDefinitionRunOfEveryUnit` — every unit of the fixture has its
  run, starting at the type behind its imports, and no registered type
  lies behind it.
* `TestDefinitionsFollowTypeNumbers`, `TestDefinitionOwners` — the
  definition at a type's number is that type's; members name their
  type, nested types their owner.
* `TestPointerDefinitionNamesTarget`, `TestPointerTypeTargets`,
  `TestPointerFieldTargets` — a pointer type leads to the record its
  definition names: one named after another record (`PTdoTrap`), one
  named after none, one without a name, one whose name two units
  declare for different records, one across a unit boundary.
* `TestPointerVariablesLive`, `TestPointerFieldsLive` and their
  `RsmOnly` twins — the values read through such pointers in a paused
  program, with and without TD32.
* `TestOrdinalDefinitions`, `TestCompositeDefinitions`,
  `TestSystemIntrinsicDefinitions` — sizes, ranges, element and index
  types, parents; the built-in types of System and the code page of an
  AnsiString type.
* `TestMemberForms` — the forms of `DebugTarget.TypeDefs.Members`:
  `object` types, dispatch ids, an interface listed under another name,
  attributes with arguments, property paths, class variables and typed
  constants of a generic type (the template), default values, a
  variant part, the frame class of an anonymous method.
* `TestRunEndsAtCodeBlock` — the walk from the first definition
  arrives at the code block, and every definition stands where the
  walk arrives.
* `TestEnumSubranges`, `TestEnumSubrangesLive` — the definition, size
  and elements of a subrange of an enumeration, and its live value.
* `TestUnitWithLongFileName` — a unit whose file name has 75
  characters is a unit of its own, with its types, its routine and its
  run.

[Test.DPT.Rsm.GenericInstances.pas](../Test/Test.DPT.Rsm.GenericInstances.pas),
each for Win32 and Win64, on the fixture units
`DebugTarget.GenericInstances` and `DebugTarget.GenericInstances.Other`:

* `TestInstanceIsATypeOfItsUnit` — instances (`TGiBox<Byte>`,
  `TGiBox<TGiPoint>`, `TGiBox<Int64>`, `TGiPair<Byte,Int64>`,
  `TList<Integer>`, nested `TGiSlot`, cross-unit `TGiBox<Word>`) are
  registered as own types of each instantiating unit with distinct
  numbers and definitions of the generic type's kind.
* `TestInstanceDefinitionNamesGenericAndArguments` — `$5A` names the
  generic type, its arguments in order and the instance number; a
  generic record without routines (`TGiBare<Word>`) has no `$5A`.
* `TestInstanceFieldLayout`, `TestInstanceFieldTypes`,
  `TestVariablesOfInstanceTypes` — per-instance field offsets and types
  (including enum elements and cross-unit instance structs) and local
  variables of instance types.
* `TestInstancesLive`, `TestGenericMethodLive`, `TestOperatorLive` and
  their `RsmOnly` twins — live evaluation of instance locals, fields
  (including narrow/signed fields in front of alignment padding on TD32),
  `Self` inside an instantiated generic method — the breakpoint on its
  line stops in the Byte instance and then in the record instance — and
  locals inside an operator routine, with and without TD32.
* `TestBreakpointRoutinesOfGenericMethod` — the line of the generic
  method has code in the four `TGiBox` instances, the Word one in a
  section of the other unit; `Test.DPT.MapFileParser.RoutinesOfSourceLine32/64`
  checks every line of the three fixture units against the `.map` text,
  `Test.DPT.MCP.Server.TestMcpBreakpointOnGenericMethodLine`,
  `TestMcpPendingBreakpointsShareSlots` and
  `TestMcpDescribeBreakpointNamesTenRoutines` the MCP side, and
  `Test.DPT.Rsm.Taifun.TestTfwRoutinesOfSourceLines` the large corpus.
* `TestRoutinesOfInstancesAndOperators`, `TestRoutineNamesMatchMap` —
  `$28` records with `{`, `}`, `` ` ``, `&`, `(`, `)` in their names and
  offset-0 agreement with the `.map`.
* `TestInstanceLeakageGuards` — synthetic and fixture guards for
  `third = $08` without a leading `'{'` and for distinct generic types
  sharing a bare name across two units.

[Test.DPT.Rsm.Taifun.pas `TestTfwTypeDefinitions`](../Test/Test.DPT.Rsm.Taifun.pas)
prints the numbers above and asserts: every unit that registers a type
has a run, no run is taken by names alone, at most a handful of
registered types lie behind their run (§6.79), and the units named
above (`Spring.Collections`, `Base.Tel.Preferences`, the unit with the
long file name) have theirs. `TestTfwLoadDiagnostic` holds a budget
for the phase.

### 4.22 Classes of captured variables (`…$ActRec`)

A routine that contains an anonymous method has no storage of its own
for the variables the anonymous method uses. The compiler makes a class
for them, creates an instance when the routine is entered, and both the
routine and the anonymous method work with the fields of that instance.
The symbol file describes this with records it has anyway — a `$2A`
type, a class trailer, `$2C` field records, `$28` routines — so nothing
here has a tag of its own; what is particular is how the pieces refer to
each other.

#### What the compiler writes

| Source | In the symbol file |
|--------|--------------------|
| routine `ClCaptures` with an anonymous method | class `ClCaptures$ActRec`, a type of the routine's unit |
| method `TClHost.ClMake` | class `TClHost.ClMake$ActRec` |
| method of a generic class, instance `TClBox<Integer>` | class `@TClBox`1.ClGetter$ActRec<System.Integer>`, registered by every unit that instantiates it as `{DebugTarget.Closures}@TClBox`1.ClGetter$ActRec<System.Integer>` (§4.21 "Instances of generic types") |
| the routine itself | two locals more: `__frame`, typed with the class, and `$life`, an `IInterface` that keeps the instance alive |
| the anonymous method | routine `<class>.$0$Body`; its `Self` is typed with the class. A second anonymous method of the routine is `$1$Body` **of the same class** |
| an anonymous method inside an anonymous method | class `ClNested$ActRec.$0$Body$ActRec` for the variables of the outer body, with the routine `ClNested$ActRec.$0$Body$ActRec.$0$0$Body`; its fields `___Parent` (typed with the outer class) and `___ParentLife` (`IInterface`) lead outwards |
| a class that holds an inline variable of a nested block | the routines `<class>.Create` and `<class>.Destroy` as well (`ClInline$ActRec`, `ClTwins$ActRec`) |
| overloads of one name | `ClOverload[0]$ActRec`, `ClOverload[0]$ActRec`, `ClOverload[1]$ActRec` for three implementation-only overloads — **two classes of one name in one unit** (the number: §6.72) |

A captured variable is **no local** of the routine and none of the body:
neither proc record lists it. A captured parameter is both — the
parameter record stays, and the routine copies the argument into the
field on entry and works with the field from then on, so the parameter's
own slot keeps the value the routine was called with. What the anonymous
method does not use stays an ordinary local.

An instance begins with three pointers (12 bytes in a Win32 program, 24
in a Win64 one); the fields follow, each aligned to its type, so the
first field of `ClTwins$ActRec`, an `Int64`, stands at 16 in the Win32
file.

#### Fields

Every field has a `$2C` field record (§4.9) in the unit of the routine,
with the type number of the variable and the class as owner. The bytes
between name and type number are `04 00 00`, or `04 00 01 04` for an
inline variable. `TryReadFieldRecord` reads both leads; before, such a
record was no field record at all, the classes had the members the
backward scan from the class trailer collected (§4.14), without a type,
and for a class without captured variables those of the class in front
of it.

[`TRsmFormatALinker.LinkFieldsFromFormatA`](DPT.Rsm.FormatALinker.pas)
therefore drops what the discoverer listed for such a class and adds the
members from the field records alone
(`AddMemberFromFieldRecord`, `StampMemberUnitTypeIndex` with
`AMatchOffset`). A field is told from another by name **and** offset,
because one class can have two fields of one name: two blocks of a
routine that each declare `var LClTwin` give two field records
`LClTwin`, with their own types and offsets and the same lead. Nothing
found so far says which block a field belongs to (§6.84); for inline
variables that are not captured the TD32 information does (§4.23).

#### Finding the class of a type number

The type index of `__frame`, of a body's `Self` and of `___Parent` is a
type number of the unit (§4.17 "Type index"); `DescribeUnitType` leads
from it to the `$2A` entry and from the entry's name to the discovered
struct. Two things had to change for names that are not unique:

* **The discoverer lists every class of captured variables**, also when
  a struct of that name exists
  ([`TRsmStructDiscoverer.Run`](DPT.Rsm.StructDiscoverer.pas)). Left out
  are the instances of generic methods (`…$ActRec<…>`): each unit that
  uses the instance carries the same class, and one struct stands for
  all of them (§4.21). The scanner's index by name keeps pointing at the
  last struct of a name, as for every other struct.
* **The n-th type of a name is the n-th struct of that name in the
  unit.** [`TRsmReader.ResolveStructInUnit`](DPT.Rsm.Reader.pas) takes
  the first struct of the name inside the unit's byte range; when the
  range holds more, [`SameNameTypeOrdinal`](DPT.Rsm.Reader.pas) counts
  the `$2A` entries of that exact name with a smaller type number in the
  unit, and the struct with that ordinal is taken. `$2A` entries and
  class trailers stand in the order of declaration. The structs of one
  name are chained in file order (`BuildSameNameClassChain`:
  `FFirstSameNameClass`, `FNextSameNameClass`), so the lookup starts at
  the first and walks to the one in range. `FieldRecordOwner` and
  `FindStructByTypeNumber` both go through it; the same rule separates
  `ClSameName$ActRec` of two units by the byte range alone.

`FindStructInRangeByUnitTypeName` tries the name without its `{Unit}`
prefix **before** it strips a leading `@`, because the class trailer of
`{System.Generics.Collections}@TList`1.Pack[1]$ActRec<System.Integer>`
keeps the `@`.

#### Parents

Such a class derives from `TInterfacedObject`, and so its first field
stands where the instance of any class of that size ends. The layout
pass of §5.2 took them for one another and for the parents of declared
classes: in TFW's Win32 file 2,340 of them had a parent, and 1,044
declared classes (`TRttiInstMethParameter`, `TOpenPictureDialog` …) had
one of them as theirs; in the Win64 file 898, four of those through the
type ids of the whole file (`TLabeledEdit` …). They take no part in
either pass now. No other struct's parent changed with that. The 1,044
got another class that ends at the same offset, which need not be the
right one: the real parent is in the definition of the class (§6.78).

#### Reading a captured variable

[`TVariableEvaluator.TryRewriteCapturedVariable`](DPT.Debugger.Evaluate.pas)
turns a name whose first identifier is a captured variable into the
field chain that reads it, before the name is looked up as a local or a
unit variable:

* in the routine: `LClCount` → `__frame.LClCount`;
* in the body: `LClCount` → `Self.LClCount`;
* in a nested body, for a variable of the enclosing routine:
  `LClOuterVar` → `Self.___Parent.LClOuterVar` — the field whose type is
  a class of captured variables is followed, up to eight levels;
* a **captured parameter** is read from the field, although a local of
  the name exists — but only from the class of `__frame` itself, and
  only once `__frame` holds an instance
  ([`IsClosureInstance`](DPT.Debugger.Evaluate.pas): the reference is
  not nil and the object names its own class as a class of captured
  variables). On the first line of the routine it does not: the
  instance is made by the routine's first statements, and until then
  the slot holds what the stack had there — in the Win32 fixture a
  value other than nil, which a check for nil alone let through;
* a name that two fields of the class have — alone, or written out as
  `__frame.LClTwin` / `Self.LClTwin` — is **declined**: the hint names
  both fields with type and offset, and no value is read;
* a name that a field of the class of `__frame` has and a **local that
  is no parameter** as well is declined too. The proc record marks a
  parameter (`$21` / `$22`: `lkRegister`, `lkStackParam`) apart from a
  local (`$20`), and a local of a captured variable's name is another
  variable: an inline variable of a block whose namesake in another
  block was captured (`ClMixed` of the fixture: `LClMix` is the field
  of the first block and the `Int64` local of the second). The `.rsm`
  does not say which of the two a line means; the hint names the
  local's type and the field, and `__frame.LClMix` still reads the
  field. With TD32 information the scope of the local decides where it
  can (§4.23): inside it the name is the local, in front of it the
  captured variable. Behind it the name is still declined (§6.84).

Every type on the way is followed in the numbering of the unit its
record stands in (`DescribeUnitType` with the local's or the member's
unit). The dotted walk then reads the chain like any other, with three
things it did not do before:

* the class of the first hop is the struct the local's type index names;
  when the class name read from the running object is the same, the
  member is taken from **that** struct and not from the first struct of
  that name (`ClOverload[0]$ActRec` twice);
* a `ShortInt` or `SmallInt` field directly in front of the next field
  is sign-extended and then no longer cut back to its width;
* a field whose type index leads to the declaration of a record answers
  `record <name>` for the whole field, as a local of that type does.

In the body of an anonymous method `Self` is the instance of the class
of captured variables. The object of the method that made it is the
field `Self` of that instance: `Self.Self.FClBase` (§6.85).

#### Listing the variables of a paused routine

`get_locals` answers with
[`TDebugger.GetLocalsAndCaptured`](DPT.Debugger.pas): the locals of the
proc record (all of them; `GetLocals`, the list a name is resolved to a
frame slot with, leaves out an inline variable whose name stands for a
namesake of another block, §4.23) and, added by
[`TVariableEvaluator.WithCapturedVariables`](DPT.Debugger.Evaluate.pas),
the captured variables. Until then the list showed `__frame` and `$life`
in their place, and for a captured parameter the slot with the value the
routine was called with (§6.83, closed).

* **Which instances.** The locals `__frame` and `Self` whose type index
  leads to a class of captured variables, and from there the instances
  of the enclosing routines, through the field that is typed with such a
  class (`___Parent`), nearest first. An instance two ways lead to is
  listed once, under the shorter way: in the body in the middle of
  `ClNested` the variables of `ClNested` are those of `Self`, which
  `__frame.___Parent` is as well. A reference that is no instance in the
  paused program (`IsClosureInstance`) contributes nothing, so on the
  first line of a routine the list is that of the locals.
* **Which fields.** Every field of an instance is an entry, with the
  type of its field record and the eight bytes read at its offset.
  Left out are the links: the field typed with a class of captured
  variables, and `___ParentLife` beside it.
* **How an entry is marked.** `TLocalVar.Captured`, with `CapturedIn`
  (the way to the instance: `__frame`, `Self`, `Self.___Parent` …) and
  `FieldOffset`; it has no frame offset. Over MCP: `"captured_in"` and
  `"field_offset"` in place of `"bp_offset"`.
* **Captured parameter.** A parameter that the class of `__frame` has a
  field for is listed once, as that field; the local with the call
  value is left out. In a method that holds for `Self` too: the class
  captures the object, and the list has the field. In the body of the
  anonymous method there are two entries `Self` — the local, the
  instance of the class, and the captured object (§6.85).
* **Two entries of one name.** Two captured inline variables of one
  name (`ClTwins`) are two entries, told apart by type and offset; a
  captured one beside a local that is no parameter (`ClMixed`) likewise,
  and so are two inline variables of one name of which none is captured
  (§4.23) — the list keeps the locals that a name is not resolved to.
  Listing all states what is there; choosing one is what `evaluate`
  does only where the blocks are known (§6.84).

The answer for `ClCaptures` of the Win32 fixture, paused behind the
creation of the anonymous method:

```
ASeed      bp_offset -4          Integer
AText      bp_offset -8          UnicodeString
LClFunc    bp_offset -16         TClFunc
LClNarrow  bp_offset -22         TClNarrow
LClPlain   bp_offset -28         Integer
__frame    bp_offset -32         ClCaptures$ActRec
$life      bp_offset -36         IInterface
AStep      captured_in __frame   field_offset 12   Integer
LClText    captured_in __frame   field_offset 16   UnicodeString
LClByte    captured_in __frame   field_offset 20   Byte
LClShort   captured_in __frame   field_offset 21   ShortInt
LClColor   captured_in __frame   field_offset 22   TClColor
LClPoint   captured_in __frame   field_offset 24   TClPoint
LClCount   captured_in __frame   field_offset 32   Integer
```

#### Numbers

| File | classes | with fields | fields | typed with a class or record | of a name the class has twice |
|------|---------|-------------|--------|------------------------------|-------------------------------|
| TFW Win32 | 3,049 | 2,448 | 4,213 | 2,302 | 2 |
| TFW Win64 | 3,049 | 2,448 | 4,213 | 2,301 | 2 |

Every field has a type index. Before: 3,040 classes with 6,535 members
(Win32 file), seven of them with a type name. The nine classes more are
second classes of a name. The type index of `__frame` leads to such a
class for 2,756 of 2,757 routines of the Win32 file and for all 2,765
of the Win64 file; the `Self` of a body for 3,644 of 3,645 and for all
3,649. The exception is `CKtoChange.ProcessSachKtoMainTable` and its
body, whose type index leads to no named type of the unit; why was not
looked at.

#### Pins

[Test.DPT.Rsm.Closures.pas](../Test/Test.DPT.Rsm.Closures.pas), each
for Win32 and Win64, on the fixture units `DebugTarget.Closures` and
`DebugTarget.Closures.Other`; the live tests run with and without TD32:

* `TestCapturedVariablesAreFields` — the fields of `ClCaptures$ActRec`
  with their types, behind the three pointers; captured variables are no
  locals, the uncaptured one is; the captured parameter is both.
* `TestFieldRecordLeads` — the three leads, and a typed field from
  either captured form.
* `TestSameNamedClasses`, `TestSameNamedClassInTwoUnits` — the three
  overloads and the routine both units declare: each `__frame` and each
  `Self` leads to its own class with its own fields.
* `TestNestedAndGeneric` — `___Parent` leads to the outer class; the
  class of a generic method's instance.
* `TestTwinInlineVariables` — two fields of one name in one class, two
  bodies with one `Self` class, the same lead in both records.
* `TestClosureClassInvariants` — every such class of the fixture, the
  run-time library's included: no parent, a type index on every field,
  no field twice at one offset; no declared struct has such a class as
  parent.
* `TestLeakageGuards` — a class without captured variables has no
  fields; `TClHost`, `TClPoint`, `TClNarrow`, `TClBox<Integer>` keep
  exactly their own; the units list exactly their classes; a field of an
  interface type still leads to the interface.
* `TestCapturedLive`, `TestInlineLive`, `TestSameNamedLive`,
  `TestNestedLive`, `TestMethodAndGenericLive`, `TestTwinLive` — the
  values in a paused program, in the routine and in the body: the
  changed captured parameter, narrow signed fields, a string, an enum, a
  record field, both passes of a loop, every overload, both units,
  three levels of nesting, `Self` of a method, and the declined name.
* `TestListCaptured`, `TestListNested`, `TestListTwins` — the list of
  variables in a paused program: the fields of `__frame` in the routine
  and of `Self` in the body with type, offset and bytes; the captured
  parameter once, with the changed value; `Self` of a method; inline
  variables in both passes of a loop; the variables of enclosing
  routines once and under the shortest way, without the link fields; a
  generic method's body; both twins; and a routine whose anonymous
  method captures nothing, which has the list of its locals. At every
  stop the entries that are no captured variables are compared with
  `GetLocals`.
* `TestListMixed`, with and without TD32 — a captured inline variable
  beside a local of its name: both listed, `__frame.LClMix` read; the
  plain name declined without TD32, and with it the captured variable
  in front of the local's block and the local inside it; and the first
  line of a routine,
  where nothing is listed as captured and `evaluate` reads the
  parameter from its own place.

[Test.DPT.MCP.Server.pas `TestMcpGetLocalsCapturedVariables`](../Test/Test.DPT.MCP.Server.pas)
pins the answer of `get_locals` for `ClCaptures`: `captured_in` and
`field_offset` on the captured parameter, with the changed value and no
`bp_offset`, and an uncaptured local as before.

[Test.DPT.Rsm.Taifun.pas `TestTfwClosureClasses`](../Test/Test.DPT.Rsm.Taifun.pas)
prints the numbers above for both TFW files and asserts: no parent, no
field without a type index or twice at one offset, no declared struct
with such a parent, and floors for the counts and for the share of
`__frame` and `Self` that lead to such a class.

### 4.23 Inline variables and their blocks

An inline variable (`var X := …` in a statement list, `for var I …`) is
a local of its routine like any other: a `$20` record with `n = 1`
(§4.4 "Inline-declared var form"), which the reader keeps as
`TRsmLocal.BlockScoped`. What differs is its scope. Blocks that do not
contain one another can each declare a variable of the same name — a
block and a block inside it cannot (E2004) — so one routine can have
**several locals of one name**. The proc record lists them in the order
of the source, each with its own type and its own frame slot, also where
the types are the same (the loop variables of two `for` loops). Until
this was read, a name meant the first of them on every line of the
routine: in the second block of `IbRecords` of the fixture
`LIbRec.B` showed the field of the first block's record.

#### What the `.rsm` says

Nothing about the block. The records of two such locals are alike up to
the type — `66 00 01 04` in both — and differ in type and offset only.
Looked for in the Win32 fixture file and not found: the address of the
first or of the last byte of a block of `IbSiblings`, as a 4-byte varint
or as four raw bytes.

#### What the TD32 information says

The symbol stream of a routine has a **block record** per inline
variable, closed by an `END` (`$0006`) of its own:

```
u16 length   u16 $0207 (BLOCK32)   u32 parent   u32 end   u32 size   u32 offset   u16 segment   u32 name
```

`offset` counts like the offset of the routine's own record, `size` is
the length of the code range; the name is empty. The record of the
variable follows the block record.

* A block is **the scope of one variable**, not a `begin … end` of the
  source. Its range begins with the declaration and ends with the
  statement list that contains the declaration. A second declaration in
  the same list is a block inside the first that ends at the same
  address (`I21InlineTypes`: seven blocks, each inside the one before,
  all ending at one address).
* A block **begins and ends where the code of a line begins** in the
  `.map` — or at the end of its routine. That holds for all 143 blocks
  of either fixture build.
* The block of a **`for` loop's variable** ends where the body begins,
  where the body is a single statement, and where the code of the
  body's `end` begins otherwise — where the `end` has no code, where
  the next line's code begins. The code that steps the loop belongs to
  the line of the loop. In most loop forms it stands behind the code of
  the `end`, so the block leaves it out; where it comes first, it is
  inside:

  | Loop (Win32) | block | where the block ends | the loop's line again |
  |------|------|------|------|
  | `IbLoops`, body a single statement | `[E81DE, E81F5)` | the body, `E81F5` | `E81FE`, outside |
  | `IbLoopForms`, counting down, body in `begin … end` | `[E884B, E8868)` | its `end`, `E8868` | `E886B`, outside |
  | `IbLoopForms`, over a string | `[E8899, E88EC)` | the `end` has no code; the next line, `E88EC` | `E88E1`, inside |
  | `IbLoopEnumerator`, over a list, body in `begin … end` | `[E8AA7, E8B48)` | its `end`, `E8B48`, the code that frees the enumerator | `E8B0D`, inside |

  In a loop in a loop, each with a single statement as its body
  (`IbLoopNested`), the blocks of both variables end where the innermost
  statement begins.
* A `for` loop **written on one line** has no record at all — neither a
  block nor the variable (`LIbOne` of `IbLoopNested`, the first `LIbHop`
  of `IbLoopLines`) — while the `.rsm` lists the variable as an inline
  variable.
* An inline variable the optimiser keeps **in a register** has a block
  like one in the frame, with a `REGISTER` record (`$0002`) in it:

  ```
  u16 length   u16 $0002 (REGISTER)   u32 type   u16 register   u32 name   00 00 00 00
  u16 length   u16 $0211              u16 count   { u32 start   u32 length   u16 register }
  ```

  In the fixture's own optimised routines the compiler follows every
  `REGISTER` record — of an inline variable, a parameter, `Result` or
  another local alike — with a record `$0211`: 28 such pairs in the
  Win32 build, 31 in the Win64 one, `count` 1 in all of them. The
  register field of the first is 0 then, and the second says in which
  register the variable is and for which part of the code: `start`
  counts from the start of the routine. For the first `LIbReg` of
  `IbRegisters` (Win32) the block is `[E8C75, E8C7F)` and that range
  `[E8C7F, E8C85)`: the body and the code that steps the loop. The
  `REGISTER` records of the run-time library carry their register
  themselves and have no such record — all but three of the Win64
  build (§6.87).
* No block: a captured inline variable — it is a field (§4.22) — and
  the exception variable of a handler (§6.86). A local outside every
  block is a local of the `var` section or a parameter.

[`TTd32Reader.WalkAlignSymbols`](DPT.Td32.Reader.pas) gives a block a
scope of its own and notes its range on the local it holds
(`TTd32Local.BlockOffset` / `BlockSize`; 0 outside every block); a
`REGISTER` record is a local as well (`InRegister`). The record `$0211`
is not read (§6.87). Until then the reader knew no scope but the
routine: the `END` of the first block closed the routine, and every
local behind it was lost — the second `LIbTwin`, and the loop variable
`LI21Run` of `TI21Window.Arrange`, which stands behind the block of
`LI21Size` (§6.59).

#### The scope of a variable

The scope the debugger works with is the block, **up to the last code
of a loop**: the code that steps a loop belongs to the line of the
loop, which is the line of the declaration. So where the line at which
a block begins has code again, and that code reaches behind the block,
the scope reaches to the end of that code
([`TDebugger.Td32ScopeEnd`](DPT.Debugger.pas), with the line table of
the `.map`; the first such code behind the block is taken, and none
behind the routine's end). That adds the body and the stepping code of
a loop and nothing to another block: the line of an ordinary
declaration has no code behind its block. The rule rests on a block
beginning where the code of the declaration's line begins: without a
`.map`, or where no line of it begins at the block, the scope is the
block as recorded.

`TLocalVar.BlockScope` says where the paused address is, seen from that
scope: `lbsBefore`, `lbsInside`, `lbsAfter`, and `lbsNoBlock` where no
block is known (no TD32 information, a local outside every block, or a
local TD32 has no record for). Over MCP an inline variable with a known
block has `"block"`: `"before"`, `"inside"` or `"after"`.

#### Which variable a name stands for

Blocks that declare one name never contain one another, so at most one
of the namesakes is in scope:

> a name stands for the namesake whose scope the paused address is in;
> every other local of the name gives way to it

| Paused | the name is |
|--------|-------------|
| in front of every block of the name | undecided — none is declared yet |
| in the scope of one | that one |
| in the body of a `for` loop, or on the code that steps it | the loop's variable |
| behind a scope and in front of the next, or behind all | undecided — one is out of scope, the next not declared |

On the debugger's side ([DPT.Debugger.pas](DPT.Debugger.pas)):

* `Td32LocalOf` finds the TD32 record of a `.rsm` local. For a local in
  the frame by name and frame offset: the two files agree in both, and
  inline variables of one name never share a slot. A register variable
  has no offset, and two of one name can live in one register (both
  `LIbReg`); both files list the locals of a routine in the order of the
  source, so it is the record with the same position among the register
  locals of its name — provided both files have equally many of them.
* `Td32LocalInScope` is the record of the name whose scope has the
  address; `LocalBlockScope` the position of the address for one local.
* `LocalGivesWay` is true for a local whose name stands for a namesake
  — also for one whose own block is not known (the variable of a loop
  on one line, while the program is in the other loop of the name). The
  namesake must be the record of another local of the routine; a record
  that cannot be told among the locals decides nothing (two register
  variables of one name of which TD32 has one: `IbRegisterLines`).
* `GetLocals` — the list a name is resolved against — leaves out the
  locals that give way. `GetLocalAddress` and
  `TryGetTd32FrameLocalTypeIdx` make the same choice, so the slot and
  the type of a field chain's first name belong to one variable.
* `GetLocalsAndCaptured` — the list for a reader — keeps every local,
  with its `BlockScope`.

#### What `evaluate` does

* **one inline variable of the name** in the routine: it is read on
  every line. Outside its scope the value is what the storage holds —
  not yet set, or the last value — and the call leaves a note that says
  so ([`TVariableEvaluator.OutOfScopeNote`](DPT.Debugger.Evaluate.pas),
  `TDebugger.LastEvaluateNote`; over MCP a line `Note: …` under the
  value);
* **several** ([`NamesSeveralLocals`](DPT.Debugger.Evaluate.pas)): in
  the scope of one the name is that variable. Otherwise the name is
  declined, and the hint names each with type and frame offset and says
  why: the line is in front of all those blocks; or outside all of them;
  or the blocks are not known — **without TD32 information** on every
  line of the routine, and for a variable TD32 has no record for;
* a local beside a **captured variable** of its name (§4.22 "Reading a
  captured variable"): inside the local's scope the name is the local,
  in front of it the captured variable; behind it, and without TD32
  information, the name is declined as before;
* several locals of one name that are **no inline variables** — the
  exception variables of several handlers — are not declined: the name
  is read as the first, as before (§6.86).

#### Numbers

| File | names of a routine with several inline variables | names with several locals that are none | routines with several temporaries `.` |
|------|------|------|------|
| TFW Win32 (`.rsm`) | 132 | 105 | 65,155 |
| TFW Win64 (`.rsm`) | 132 | 105 | 64,165 |

Within one name the locals agree in the mark `n = 1`; the temporaries
of the compiler, all called `.`, do not and are left aside. No two
inline variables of one name share a frame slot.

TD32 block records: 143 in each fixture build, the run-time library's
included; seventy of them are those of the fixture routine `IbMany`,
each inside the one before. In the `.tds` of a later TFW build
(Delphi 12, counted with a script, not by a test): 11,839 blocks in
5,151 routines, each with exactly one frame local and none with a
register local; nested up to 149 deep. `WalkAlignSymbols` therefore
keeps its open scopes on a stack that grows: with a fixed depth of 64
the variables beyond it took the block of the 63rd, and the surplus
`END` records closed the routine before its own. Two of them — both in
`CAccountBookingAnalysisReport.EnsureDefinitionLoaded` — stand inside a
block whose range is over where theirs begins: the block of a loop
variable whose body is a single statement, with the blocks of the
body's variables written inside it. Whether the scope taken from the
line table covers them has not been checked: no `.map` of that build is
at hand (§6.84).

#### Pins

[Test.DPT.InlineBlocks.pas](../Test/Test.DPT.InlineBlocks.pas), each for
Win32 and Win64, on the fixture unit `DebugTarget.InlineBlocks`; the
live tests run with and without TD32:

* `TestRecordsCarryNoBlock` — two locals of one name per routine, in the
  order of the blocks, with the types of their blocks, different
  offsets, the mark of a block, and the same bytes in front of the type.
* `TestTd32BlocksOfTheFile` — every local in a block has a block within
  its routine; the 94 variables of the fixture routines are all there
  (a block does not end its routine; a register variable is a local).
* `TestScopesOfTheFile` — every block of the file begins and ends where
  a line's code begins; every scope lies between the end of its block
  and the end of its routine; the scopes of one name in a routine never
  overlap; 12 scopes of the fixture unit reach
  beyond their blocks, all of them of loops — not the two loops whose
  blocks hold the code that steps them.
* `TestDeepNesting` — seventy inline variables declared one after the
  other: each has a block of its own that begins behind the one before,
  and all end at one address.
* `TestSiblings` — four stops: in front of both blocks (declined), in
  the first, between them (declined, with the other reason), in the
  second (an `Int64` beyond 32 bits, so a read with the other one's type
  shows); the position of each block in the list of variables; how many
  locals of the name are left for resolving it.
* `TestNested` — a block in a block and a third of the inner one's
  name; the only variable of a name read behind its block, with the
  note.
* `TestLoops` — a single statement as the body: the recorded range of
  the loop's variable is over on the line of the body, the scope is
  not, and the name is that variable.
* `TestLoopForms` — loops counting down, over an array, over a string
  and counting up, with a body in `begin … end`: in each body that
  loop's variable, between two loops and behind the last none (the
  leakage guard of the scope taken from the line table); a variable of
  the body read with a note in front of its declaration and behind its
  block.
* `TestLoopEnumerator` — loops over a list, whose enumerator the loop
  frees: the code for that stands behind the loop, on Win64 at the end
  of the routine, and is not part of the scope.
* `TestLoopNested` — a loop in a loop; and the loop on one line, which
  has no TD32 record.
* `TestRegisters` — two loops and two blocks of an optimised routine
  with register variables: TD32 has the blocks, and the position among
  the locals of the name ties them to the `.rsm`.
* `TestNamesakeWithoutRecord` — a namesake TD32 has no record for gives
  way to the one in scope; with register variables nothing is decided.
* `TestRecords` — a field chain from a local of two blocks: slot and
  type of the same variable (`LIbRec.B` is another field at another
  offset in either record type).
* `TestHandlerVariables` — two exception variables `E`: no mark of a
  block in the `.rsm`, no block in TD32, both listed, the name not
  declined.

[Test.DPT.Rsm.Closures.pas `TestListMixed`](../Test/Test.DPT.Rsm.Closures.pas)
pins the local beside a captured variable, with and without TD32;
[Test.DPT.MCP.Server.pas `TestMcpGetLocalsInlineVariableBlocks`](../Test/Test.DPT.MCP.Server.pas)
the `"block"` of `get_locals` and the value `evaluate` reads,
`TestMcpEvaluateNotesInlineVariableOutOfScope` the note in the answer
of `evaluate`;
[Test.DPT.MapFileParser.pas `LineIndexFromAddr32/64`](../Test/Test.DPT.MapFileParser.pas)
the lookup of the line entry an address belongs to;
[Test.DPT.Rsm.Taifun.pas `TestTfwLocalsOfOneName`](../Test/Test.DPT.Rsm.Taifun.pas)
the first table and the two statements under it, for both TFW files.

---

## 5. Cross-record state machines

### 5.1 Enum constant flow (`$25` → `$2A` flush)

> This section is about the **file-wide** tables of `TRsmEnumDecoder`.
> No reader asks them any more (§4.20, §6.68); they remain the source of
> `EnumDefs`. The "program-local" row below is no longer written by the
> constant handler: `PublishProgramEnums` enters the program's
> enumerations after the scan (§4.6.1).

Three pipelines, depending on the `$25` form:

| `$25` form         | Immediate action                                | Resolver use                                            |
|--------------------|-------------------------------------------------|---------------------------------------------------------|
| Program-local      | `FEnumConstNames[typeId:ord] := name`           | none (formerly `TryGetEnumConstantName(typeId, ord)`)   |
| Cross-unit RTL     | Same as above PLUS `FCrossUnitEnumIds[id] := True` | Direct lookup; primary id is unique cross-unit          |
| Same-comp cross-unit | Buffered in `FPendingConstants`                | Flushed when matching `$2A` arrives; keyed by primary id |

The `$2A` flush walks the buffered constants and writes them under the
**primary** id from the registry entry. It also synthesises a
`TRsmEnumDef` (its unit name taken from the §4.18 `$70` introducer the
scan is inside, §6.25 R2) — that's the
only way same-comp enums get an `EnumDef` (the `$03 ENUM_DEF` records
exist for them too in principle, but the scanner picks them up
independently and the synthesis is a belt-and-braces fallback).

**A duplicate-ordinal guard keeps the synthesis from over-collecting**
(see §4.8 job 4 for the byte-level detail). The pending buffer is keyed
only by a collision-prone secondary id, so named-`const` families that
the linker emits as `$25` records (cursor/modal-result/virtual-key
constants, the `CSIDL_*`/`SHGFP_*` shell ids, …) accumulate in it and
never match an enum `$2A` of their own — they sit there until some
unrelated non-enum `$2A` (a `LongWord` alias like `TColorRef`, a
function-pointer type like `PFNSHGETFOLDERPATHA`) flushes the whole
pile. Without a guard the synthesis dumped that pile into one bogus
`TRsmEnumDef` (RsmDesk's `TColorRef = 285 elements`). The guard: skip
the synthesis when the buffer carries **duplicate ordinals** — a real
Delphi enum can't, so duplicates prove the buffer is a multi-family
over-collection. The constants are still flushed into `FEnumConstNames`
for `(typeId, ordinal)` lookup; only the spurious `EnumDef` is
suppressed. Pinned by
[Test.DPT.Rsm.Scanner.TestEnumDefsNotOverCollected32](../Test/Test.DPT.Rsm.Scanner.pas).
The residual cases the ordinal guard cannot reach (a clean-ordinal
const family attributed to a wrong non-enum `$2A`, and mislabeled
`TClass.Method` unit names on legit survivors) are tracked in §6.25.

### 5.2 Class parent resolution (three-stage)

Inheritance is **not** explicitly emitted as a class → parent
reference. Three complementary passes derive it:

1. **`ParentRawId` capture** (during `TRsmStructDiscoverer.Run`): the
   two bytes immediately before the class-name length byte are read as
   a 16-bit candidate parent id. Cross-unit parents (e.g.
   `System.Classes.TComponent`) encode here; same-unit parents leave
   it zero.
2. **`TRsmClassParentDeriver.Run`** (layout heuristic): for each
   class `C` with no explicit parent, find the latest preceding class
   `P` whose computed instance size equals `C`'s first-own-field
   offset. A 16-byte tolerance fallback handles the RTL-ancestor case
   where the offset isn't byte-exact. **Tie-breaking is conservative**:
   when two unrelated classes both end at the same byte boundary,
   `ParentName` stays empty rather than risk picking the wrong one.
3. **`TRsmCrossUnitParentResolver.Run`**: for classes with non-zero
   `ParentRawId` but still-empty `ParentName`, look up the raw id in
   `FRsmTypeIdToClassIdx` (built by `TRsmFormatALinker.ScanTypeRegistry`)
   and set `ParentName` from the matching class's name.

A class of captured variables (§4.22) takes no part in passes 2 and 3,
neither as a child nor as a parent: its `ParentName` stays empty, and it
is never the parent of a declared class
([`RsmIsClosureClassName`](DPT.Rsm.Model.pas)).

### 5.3 Scope-local enum bridge (removed)

`TRsmScopeLocalEnumBridge` (unit DPT.Rsm.ScopeLocalEnumBridge) bound a
unit-level variable whose 2-byte type number had the second byte `$1E`
to an enumeration by the variable's name (`G<X>` → `T<X>`, with a
suffix match as the weaker rule) and stored the pair in
`FScopeLocalTypeIdToEnumDef`. The `$1E` was the range 3840..3967 of
the number in one program's numbering, not a marker (§4.4). Variables,
parameters and locals get their enumeration from the unit's tables
(§4.20); the bridge, its map and the reader functions
`TryResolveByScopeLocalTypeId` / `TryResolveScopeLocalEnum` are gone.

---

## 6. Identified gaps and uncertainties

### 6.25 Same-comp `$25` pending buffer pollutes / mis-attributes synthesized `EnumDef`s (`GAP`)

[DPT.Rsm.EnumDecoder.pas `RecordTypeRegistry`](DPT.Rsm.EnumDecoder.pas)
+ the owning-unit `$70`-introducer lookup in
[DPT.Rsm.Scanner.pas `HandleTypeRegistryRecord`](DPT.Rsm.Scanner.pas).
The same-compilation enum flow buffers every `$25` constant until the
next `$2A` flushes it (§5.1). But the linker emits the **same** `$25`
shape for named ordinal **`const`s** (`cr*`/`mr*`/`vk*`/`CSIDL_*`/…,
see §4.6 note), which are byte-indistinguishable from enum elements, so
they accumulate in the buffer and — having no enum `$2A` of their own —
get flushed under whatever unrelated non-enum `$2A` surfaces next
(`TColorRef` = `LongWord`, `PFNSHGETFOLDERPATHA` = function pointer).
The duplicate-ordinal guard (§4.8 job 4) suppresses the **multi-family**
over-collections (the egregious `TColorRef = 285 elements` case), but
three residuals remain undecoded:

* **R1 — clean-ordinal mis-attribution (closed for the common case).**
  A const family attributed to a wrong non-enum `$2A` produces a bogus
  `EnumDef` the ordinal guard can't see (`TPublishableVariantType`, a
  class, carrying `TTypeKind`'s values; `TObjectList` as an "enum").
  Closed by `TRsmReader.FilterPhantomEnumDefs` (§7), which became
  effective only after the `$03` reading-gap fix gave it authoritative
  `$03` defs to compare against — see the detailed write-up further down
  ("the actual reading gap"). It drops a synthesised def that is either a
  real `skClass` or fully covered by a single `$03` enum. **Residual:**
  record / interface / external-struct phantoms (`QOS_OBJECT_HDR`,
  `IRichChunk`, `tagXFORM`) that borrowed NON-`$03` constants — not in
  `FClasses`, no `$03` to map to. Pinned by
  `Test.DPT.Rsm.Reader.TestEnumDefsExcludeClassNames`.
* **R2 — mislabeled unit names (CLOSED via the §4.18 `$70` anchor).**
  The synthesized def's `UnitName` now comes from the **§4.18 `$70`
  source-file introducer the scan is inside** (`FCurrentSourceFileIdx`) —
  the same trusted declaring-unit anchor `HandleProcRecord` stamps onto
  procs (each unit's `$2A` block is preceded by its own `$70`
  introducer). This **replaced** the former 1 MB forward "name search"
  that grabbed the unit-init proc's dotted namespace and used a
  `T`/`E`/`I`+Upper naming-convention filter to reject method names —
  a heuristic that (a) overshot into unrelated namespaces (TFW
  `TIdPortList → Winapi.WinSock`, actually `IdGlobal`), (b) could not
  reject the `C`-prefix method names the convention filter didn't cover
  (`TZUGFeRDXMLObjectTyp → CZUGFeRD….GetSequence` instead of
  `Base.Xsd.ZUGFeRD.Types`), and (c) fell back to a nearby method when
  the init proc sat >1 MB out (the original R2 defect, e.g.
  `TNumColorsRange → TPlannerColorArrayList.Add`). The `$70` anchor fixes
  all three **and retires the naming-convention crutch** — the
  "offset-indexed post-process" this entry previously prescribed, now
  realised by reusing the §4.18 `SourceFiles` index. Verified on TFW: all
  55 surviving synth enums have `FCurrentSourceFileIdx ≥ 0`; the rare
  early-RTL `$2A` with no preceding `$70` falls back to the nearby dotted
  proc and is phantom-filtered downstream regardless. Pinned by the
  `TestEnumDefsNotOverCollected32` `StatusUnit` / never-method-like
  assertions (DebugTarget) and `TestTfwSynthEnumPhantomResidual` step (5)
  (TFW: no surviving synth EnumDef has a `TClass.Method` unit). Folded
  into §4.8.
* **R3 — dropped polluted enums.** A legit enum whose buffer got
  polluted by a preceding const run inherits duplicate ordinals and is
  therefore dropped by the guard (its element list was already corrupt,
  so dropping is the lesser evil — but the type is then absent from
  `EnumDefs`).

The root cause is the absence of a byte-level signal separating
enum-element `$25` records from named-`const` `$25` records, and of a
reliable "is this `$2A` an enum?" oracle (the `$2A` body-flag is shape,
not kind — §4.8). Closing it needs either such a signal (RE the `$25`
const-vs-element bytes, or the `$2A` enum-vs-other discriminator) or
gating the flush on the primary→secondary bridge having fired for
*this* `$2A`. **Refuted approach:** rejecting class-method forward-scan
unit names — it dropped legit same-comp enums wholesale on real
binaries (DPT.rsm 95 → 22), reverted in favour of the ordinal-only
guard (DPT.rsm settles at 51, all clean-ordinal enums kept). Pin:
`Test.DPT.Rsm.Scanner.TestEnumDefsNotOverCollected32` holds the
duplicate-ordinal invariant + an over-removal floor on DebugTarget; a
real-binary guard is still missing because DebugTarget is too clean to
exhibit R2/R3 (the over-removal regression was invisible there — it
only showed on DPT.rsm).

**Decisive root-cause question — ANSWERED.** Every fix above (dup-ordinal
guard, `skClass` filter, clean-namespace unit scan) is a downstream
cleanup of the SYNTHESIS path, which exists only because the same-comp
`$2A` flush GUESSES the (type, unit, element-set) tuple. The question
was whether the whole synthesis — and therefore all these filters —
could be removed by sourcing enums from the authoritative `$03 ENUM_DEF`
channel instead. **It cannot.** Two experiments settled it:

1. **Raw `$03` probe** (DebugTarget, removed after use): the linker DOES
   emit a `$03 ENUM_DEF` record for **contiguous** same-comp enums and
   our anchor accepts them — `TStatus` (EnumAlpha), `TLightStatus`,
   `TSyncDirection`, `TFieldStatusKind`, `TFieldUnregKind` each have a
   valid `$03` record (`anchorOK=True`). So for contiguous enums the
   synthesis is REDUNDANT with `$03`.
2. **Synthesis-disabled regression**: turning off the `EnumDef`
   synthesis broke exactly one case —
   `TestMcpEvaluateCrossUnitEnumWithSameTypeName` on **`GStatusBeta`**
   (`DebugTarget.EnumBeta.TStatus`, **sparse**: `sbStopped = 10`),
   which then "could not be auto-typed". **Sparse enums skip the `$03`
   channel** (§4.7) — the linker emits NO `$03` for them, so the
   `$25`→`$2A` synthesis is their ONLY source.

**Conclusion.** The synthesis is unavoidable for *sparse* same-comp
enums; it cannot be deleted. So the filters are NOT merely covering a
"we-fail-to-read-an-existing-record" gap — for sparse enums there is no
clean record to read; the format itself carries only loose `$25`
constants plus a collision-prone `$2A`, and the synthesis must guess.

**RE round — the authoritative enum oracle is `$03`, not a `$2A` byte.**
A direct probe of DPT.rsm (`TestDiagnose2AKindBytes32`, removed after
use) settled where the kind lives. The `$2A` body carries NO
position-stable kind byte — eight DPT enums all show flag `$A8`, but so
do most DPT classes, confirming §4.8 (the flag is shape, not kind).
What DOES discriminate cleanly is the **presence of a `$03 ENUM_DEF`
record**:

```
kind     name                  $2A   $03(ENUM_DEF)
ENUM     TDebugState/TStepType/TRsmStructKind/... (×8)   1   1   (all)
CLASS    TDebugger/TDcuDiff/TBreakpoint/...        (×6)   1   0   (all)
RECORD   TStackFrame/TRegisters/TLocalVar/...      (×6)   1   0   (all)
```

Every (contiguous) enum has exactly one `$03`; no class or record has
any. So the discriminator was never a missing byte to decode — it is the
`$03` record. But wiring it in exposed the REAL root cause:

**The actual reading gap — DPT.rsm's `$03` records never parsed.** On
DPT.rsm the reader produced **51 EnumDefs, ALL synthesised, ZERO from
`$03`** — yet the raw probe found valid `$03` records with valid anchors
for every DPT enum. The cause: `$03`'s element list follows a
VARIABLE-length zero padding (§4.7) — DebugTarget emits 7 pad bytes
(elements at +13), DPT.exe emits 11 (+17). `HandleEnumDefRecord`
hard-coded the element offset at +13, so on DPT.rsm it read a `$00`
length and bailed for EVERY `$03`. So this WAS a "we-fail-to-read-an-
existing-record" gap after all — exactly the original suspicion — just
not the one first guessed. Fixing it (skip the zero run to the first
`ElemLen`) took DPT.rsm from **51 → 756 EnumDefs**, with **730 now
authoritatively `$03`-sourced** (DebugTarget unaffected: still 7-pad).
Pinned by `TestEnumDefParsesWithVariableHeaderPadding`.

**Closure (implemented).** Two parts:
1. **`$03` reading-gap fix** (`HandleEnumDefRecord`, §4.7): the bulk win.
   Real enums now come from the authoritative `$03` channel.
2. **`TRsmReader.FilterPhantomEnumDefs`**: with `$03` defs finally
   present, the reader drops a SYNTHESISED def when (a) its name is a
   real `skClass` (a class is not an enum — catches class phantoms whose
   borrowed constants are not in any `$03`), or (b) all its elements map
   to a single `$03` enum (a phantom that borrowed those constants, OR a
   redundant synthesised duplicate of a contiguous enum). `$03`-sourced
   defs are never removed; sparse enums (no `$03`, name not a class)
   survive. `TRsmEnumDef.Synthesized` carries the source tag.

Result on DPT.rsm: the class phantoms (`TPublishableVariantType`,
`TObjectList`, `TIdSchedulerOfThreadDefault`, …) and the synthesised
duplicates are gone; the 730 real `$03` enums + genuine sparse enums
remain.

**Re-investigation against TFW.rsm (the residual is LARGE, not a
handful — this is the open part).** Probing every surviving synthesised
`EnumDef` on `C:\MSE\TFW\TFW.rsm`
([Test.DPT.Rsm.Taifun.TestTfwSynthEnumPhantomResidual](../Test/Test.DPT.Rsm.Taifun.pas))
shows **114 synthesised survivors** (of 4140 total `EnumDef`s), the
**majority clear phantoms** — far more than the "single-family
const-borrow" remnant this entry previously implied. They cluster by a
**definitively-non-enum naming convention** the filters don't yet use:

* **Pointer aliases `P<Upper>`** — `PtrInt`, `PCLSID`, `PBlobRef`,
  `PAviFileInfoA`, `PKernelEntry`, `PNZWCH`, `PID3D10Blob`, …
* **Interfaces `I<Upper>`** — `IRichChunk`, `IWICDevelopRawNotificationCallback`,
  `IPropertySystem`, `IPenInputPanel`, `IAVIStream`, `ISpellChecker`, …
* **Windows ALL_CAPS / `_`-leading / `tag<lower>` structs** —
  `QOS_OBJECT_HDR`, `_QOS_SD_MODE`, `tagXFORM`, `NET_STRING`,
  `GETTEXTEX`, `DXGI_COLOR_SPACE_TYPE`, `D3DVALUE` (a float typedef!), …
* **Exception / static-class names `E<Upper>` / `C<Upper>`** —
  `EAplError`, `EAppExec`, `CExcel`, `CBarcode`, `CMainForm`, … (these
  are codebase-specific conventions, lower-confidence than `P*`/`I*`).

Genuine sparse enums (`TPictureFormat`, `TLngTyp`, `TKeyIndex`, `TZO`,
`TProgressStatus`, …) are almost all `T<Name>`-prefixed and must
survive. Only ~9 of the 114 are in `FClasses` at all, so a type-kind
oracle can see only those few; the rest carry NON-`$03` constants
(named `const`s / sparse-enum elements) with no `$03` and no `FClasses`
entry — exactly the §6.26-refuted case (no per-record byte
discriminator).

**The `skRecord` kind-oracle is UNSAFE (corrects the stale
`FilterPhantomEnumDefs` comment).** The code comment claims filter (a)
must stay `skClass`-only because the record heuristic mis-registers
`TThreadPriority` / `TUnicodeBreak` as `skRecord`. On current TFW that
example is **refuted** — both are `<not-in-FClasses>`, not `skRecord`.
The *real* counterexample is **`TZUGFeRDXMLObjectTyp`**: a genuine
131-element enum (`xmlNone`, `xmlC…`) that the record discoverer ALSO
registers as `skRecord` in `FClasses`. Extending filter (a) to
`skRecord` would delete it. So `skClass`-only is correct, but for a
different reason than the comment states.

**Closure (c) — naming-convention drop (IMPLEMENTED).**
`FilterPhantomEnumDefs` now has a third drop condition
([DPT.Rsm.Reader.pas `IsNonEnumTypeName`](DPT.Rsm.Reader.pas)): a
SYNTHESISED `EnumDef` (never a `$03`-sourced one, never a name shadowing
a real `$03`) whose name follows a high-confidence non-enum convention
is dropped —
* `I<Upper>` (interface alias): `IRichChunk`, `ISpellChecker`, …
* `P<Upper>` (pointer alias): `PCLSID`, `PBlobRef`, … (`PtrInt` —
  `P`+lowercase — is intentionally NOT matched; conservative.)
* leading `_` (C-translated struct): `_QOS_SD_MODE`, …
* `tag<Upper>` (Windows struct): `tagXFORM`, `tagMSG`.
* ALL-CAPS API typedef (every char `A-Z`/`0-9`/`_`, ≥1 letter, len ≥ 4):
  `QOS_OBJECT_HDR`, `NET_STRING`, `GETTEXTEX`, `D3DVALUE`,
  `DXGI_COLOR_SPACE_TYPE`, …

Leakage guard — **`T<Upper>` is protected first**, so every genuine
enum survives, including the dangerous all-caps `TZO`
(`zoNone`/`zoBilanz`/`zoGuV`) and the dual-registered
`TZUGFeRDXMLObjectTyp` (enum + `skRecord`). Pinned by
[Test.DPT.Rsm.Taifun.TestTfwSynthEnumPhantomResidual](../Test/Test.DPT.Rsm.Taifun.pas)
(asserts the representative phantoms are gone, that NO surviving synth
def still matches a dropped convention, and the leakage guards above);
`TestTfwRecordFieldLandResolvesByUnit` /
`TestTfwEnumTypedFieldResolvesToPrimary` confirm real enum binding is
unaffected.

**Same-`(name,unit)` synth duplicates — CLOSED (condition (d)).** A
synthesised `EnumDef` that shares its `(TypeName, UnitName)` with a
`$03`-sourced def is the **same Delphi type** (a type name is unit-unique),
so the `$03` is authoritative and the synth is a redundant or
const-polluted view. `FilterPhantomEnumDefs` now drops it (condition (d),
[DPT.Rsm.Reader.pas `FilterPhantomEnumDefs`](DPT.Rsm.Reader.pas)).
Condition (b) missed these: element names shared across sibling enums make
the first-wins element→type map ambiguous, so a synth whose elements all
live in its *own* `$03` can still map an element to a *different* `$03`
enum and fail the "all map to one type" test — e.g. TFW's `TLngTyp`
(28/28 elements in its `$03`, yet not dropped by (b)), and the
zero-overlap pollution cases `TCalFirstWeekMode` (0/5), `TThumbButtonState`
(0/1). A reconnaissance diagnostic found **24** such same-unit synth
duplicates on `C:\MSE\TFW\TFW.rsm`. The drop is **unit-scoped**, so a
genuine cross-unit homonym survives — TFW's `TDataType` (synth in
`VCLTee.TeeSpline`, `$03` in `bmpfilt`, 0/5 overlap) keeps its own
identity, as do DebugTarget's `EnumAlpha`/`Beta`/`Gamma` `TStatus` trio.
This subsumes the former "`TTokenKind` doubles" residual (TTokenKind isn't
doubled on the current TFW build, but the mechanism is identical). Pinned
by
[Test.DPT.Rsm.Taifun.TestTfwEnumDefNoSameUnitSynthDuplicate](../Test/Test.DPT.Rsm.Taifun.pas)
(invariant: no synth survivor shares `(name,unit)` with a `$03` def;
leakage/non-vacuity: a cross-unit homonym still survives).

**Remaining residual (smaller, not high-confidence-droppable).** After
(c)/(d), what still leaks is:
* **`T<Upper>`-named const-borrow phantoms** (`TWMNotifyRE`,
  `TIdPortList`, … carrying named `const`s, with **no** `$03` of their
  own) — name is byte- and convention-indistinguishable from a real enum,
  and §6.26 refuted any per-record byte discriminator, so these are the
  **irreducible** remainder. (d) cannot help: there is no same-name `$03`
  to supersede them. The `skRecord` kind-oracle can't safely prune them
  either (the `TZUGFeRDXMLObjectTyp` counterexample). The multi-family
  subset is still caught by the dup-ordinal guard.
* **`E<Upper>` / `C<Upper>` families** (`EAplError`, `CExcel`, …) —
  droppable by extending the convention list, but **deferred by design**
  (codebase-specific conventions, higher false-positive risk than
  `I*`/`P*`/Windows-struct).
* **R3 (dropped polluted enums)** as before — deferred (lesser-evil
  tradeoff). (**R2 is now CLOSED** — see the R2 bullet above: the
  synthesized def's unit comes from the §4.18 `$70` introducer, retiring
  the name-search + its `T`/`E`/`I` convention crutch.)

---

> **Next-gap numbering:** §6 numbers are **stable identifiers**, not
> sequence positions. §6.28 (the proc → declaring-unit attribution
> gap) was reopened **three times** and is now **closed — RESOLVED,
> not refuted.** The first two closures concluded "no proc → unit
> anchor in the `.rsm`"; **both were wrong-premised.** Round 1 refuted
> only the *uses-introducer* cursor reuse. Round 2 ("re-affirmed
> closed: source navigation lives in the `.map`, the `.rsm` carries no
> line table / no proc source index, the program's own source file is
> not even a `$70` record") was the most wrong: its byte search looked
> for line RVAs in the **proc-entry address wire form**
> (`(VA shl 4) or $07`), which structurally cannot find a
> delta-encoded line table even when present, and it missed the
> program's own `$70` because that record is a **full path** with a
> `.dpr` extension and a `$65` (not `$64`) trailer that the handler
> rejected. Round 3 (this one, prompted by Embarcadero's RSM Debug
> File docs) **found the anchor**: the per-unit `$70` source-file
> introducer, scoped to the proc stream, names the declaring unit; the
> handler now accepts the program's full-path `.dpr`/`$65` introducer
> and `HandleProcRecord` stamps `TRsmProc.SourceFileIdx`. The full
> decode, the per-extension `$65` gate, the path-aware name reader, the
> `DeclaringUnitOfProc` facade, the Win32/Win64 `TargetProcedure →
> DebugTarget` verification, and the TFW `TFormMain.Create →
> Tfw.Main.Form` generalisation are in **§4.18**, pinned by
> `Test.DPT.Rsm.Scanner.TestProcDeclaringUnitResolves32`/`…64`. This
> RESOLVES RsmDesk `RD-6`: the declaring unit of a proc IS surfaceable
> from the `.rsm`. (The `.map` remains DPT's source-line navigator for
> breakpoints; that is a consumer choice, not a `.rsm` limit — the
> per-statement line table does exist in the `.rsm` but in an
> un-decoded encoding, now tracked as **§6.29** below.) §6.27 was the local/param
> `$21`/`$22` `TypeIdx` per-proc-ref vs. registry-id confusion) — now
> **closed and removed**: a re-investigation refuted the last decode
> lead (Hypothesis D — that the per-proc ref indexes the §4.17
> `$64`/`$66` unit-use table; see the §4.2 consumer note and
> `Test.DPT.Rsm.Taifun.TestTfwPerProcRefIsNotUnitUseTableIndex`), leaving
> a verified **design limit** (the per-proc local type table is not in
> the `.rsm` and the consumer doesn't need it). **That closure was
> wrong:** the number is the type index of the routine's unit, and both
> "refutations" were measured on misread bytes — see the §4.2 note "The
> type number of a parameter or local is the per-unit type index"; the
> test named here was replaced. The per-proc-ref facts
> and the four-hypothesis history are folded into the §4.2 consumer
> note; nothing open remains. §6.26 was the `$25`
> const-vs-enum-element decode signal — **closed as a refuted
> premise**: the `$25` record carries no per-record const-vs-element
> discriminator (enum-element and const bodies are byte-structurally
> identical; the only signal is type-level `$03` presence), folded into
> the §4.6 "Named `const`s also emit `$25`" callout and pinned by
> `Test25NoConstVsEnumElementDiscriminator32/64`. §6.25 is the same-comp
> `$25`-pending-buffer pollution / `EnumDef` mis-attribution gap (plus
> the `$03` variable-header-padding reading-gap fix). §6.24 was the
> Pfad-3.5 heuristic enum late-binding option for record fields — now
> **implemented and closed**: it lives as Pass 3 of the §4.15 field-alias
> bridge (`BindZeroIdFieldsByEnumNameConvention`), binds TFW's
> `TAd.Land → TLandTyp` (and sibling domain enums) by name convention
> under hard leakage guards, and is pinned by
> `TestTfwRecordFieldEnumNameConventionBindsLand` (now
> `TestTfwRecordFieldLandResolvesByUnit`; the convention bridge itself is
> removed, §4.15) +
> `TestRecordFieldEnumNameConventionDoesNotPhantomBind32`. §6.23 was the `$28` marker middle-bytes
> investigation — opened and closed in a single Round-1,
> decoded-but-not-useful, the `$9C` primitive-prefix
> observation folded into §4.1 as a footnote. §6.20 (the `$67`
> enum-use-site / `TAd.Land` saga) was **closed and removed**: `$67`
> and the importer attribution decoded into §4.17, the structural
> `TAd.Land → TLandTyp` decode refuted (folded into §4.15 Pass 3), and
> the enum NAME delivered by the §6.24 heuristic — nothing open
> remained.
> §6.30 (inline-declared `var X := expr;` local BPRel-offset
> mis-decode) is **closed** — the `$66 $00 $01 $04` inline-var form is
> decoded in §4.4, pinned by `TestInlineVarLocalsDecoded32/64` +
> `TestInlineVarWideOffsetMonotonic32/64`. §6.31 (the `'T'`-prefix
> class-name discovery crutch) is **closed** — the candidate gate is now
> convention-free (structural-anchor based) with the trailer-index
> perf restoration in §4.11, pinned by `TestNonTPrefixClassDiscovered32/64`
> + `TestLargeBinaryNonTClassDiscovered`. §6.32 (the dotted-walk
> record-hop priming wrongly firing on a class-instance **local** whose
> per-proc `TypeIdx` aliases to a record) is **closed** — the VMT-priority
> priming-skip now covers BP-relative/global object locals, folded into
> the §4.2 consumer note; verified live (the four `V.FExpected*` fields
> resolve on `Test.Lib`).
> The last number used is **§6.34** (enum/class-typed fields of
> unit-local-colliding convention classes) — now **closed as a design
> limit** after three refuted decode rounds (nearest-LOW-byte, global
> registry uniqueness → garbage, file-offset proximity → matches absent
> or 5–79 MB away): the field-type id in these `marker@+6/+7`,
> `byte+5 != $0C` records is a per-unit local reference, not a `$2A`
> registry primary — the field-side analogue of the §6.27 / §4.2 design
> limit (refuted since for parameters and locals; for fields see §6.58).
> Folded into **§4.9** (the `§6.34 (closed — design limit)`
> subsection). §6.33 — the large-binary `string`-field
> auto-typing stack — is **closed** (all three defects fixed, folded into
> §4.9). **§6.35** (frameless x86 procs) is now **fully closed** — all
> four halves (frame-base ESP rebase, reg→reg param spill, narrow-memory
> param spill, and register-resident locals via the `$16` LOCAL form →
> `lkRegisterResident`) are decoded and folded into the §4 register-param
> consumer note. **§6.36 manifestation B** (cross-unit record LOCAL
> dotted walk — `AdrLoc.Anschrift.Str`) is now **closed**: it needed
> the §4.4 Shape-C offset decode (the 2-byte cross-unit type alias
> pushes the BPREL offset to `+5`) **plus** two record-context bridges
> in the dotted walk (first-hop `FindRecordsByMemberName` for the
> type-id-less record local, nested-hop `FindRecordBySizeAndMemberName`
> for the inline nested record), folded into §4.4 + the §4.14 consumer
> note and pinned by `TestMcpEvaluateCrossUnitRecordLocalDottedWalk` +
> `TestCrossUnitRecordLocalOffsetAndLayout32`. The same manifestation was
> later extended to a cross-unit **pointer-to-record** local
> (`CxPtr: PComplexRec`) and a deeper aggregate with alignment padding
> (`TComplexRec` embedding three records): three more decode fixes landed
> together — (a) the then §4.4 "Shape A" admitted the `$1E` 2-byte-alias Hi byte
> (a pointer local's offset was decoding to a bogus out-of-frame `-504`);
> (b) the §4.14 nested-record bridge tolerates alignment-padding slack
> (`slotSize - nestedExtent < 8`, not exact equality); (c) the first-hop
> bridge derefs a typed-pointer first segment at runtime. Pinned by
> `TestMcpEvaluateComplexRecordAndTypedPointer` +
> `TestComplexRecLayoutAndPointerLocalOffset32`. **§6.36 manifestation A**
> (an *interface*-typed local auto-detecting as an unrelated record) is now
> **closed** — the layout-gated live recovery in `EvaluateVariable` /
> `TryRecoverReferenceType` names the runtime implementing class instead of
> the bogus record (see the §6.36 entry). Its former static-route residual —
> interface support for the no-process RsmDesk viewer — is **also closed**:
> `ScanTypeRegistry` now admits `I<Upper>` `$2A` names and synthesizes
> discovered `skInterface` structs (new `TRsmStructKind` ordinal), pinned by
> `TestInterfaceDiscoveredAsStruct32/64` and written up in §4.8. (The live
> `Lst` one-byte-truncation loss remains a documented design limit in §6.36,
> not an open gap.) **§6.37** (getter-backed / published property
> evaluation) and **§6.39** (`.rsm` proc `SegmentOffset` drift, fixed
> consumer-side via the `.map` fallback) are also **closed**. The only
> still-OPEN tagged §6 entry is **§6.29** (per-statement line table) — and
> that is now a *confident negative* (four rounds: the Athens `-VR` linker
> appears not to emit the table at all; lines live only in the `.map`), with
> its residual closure items explicitly parked as cost/payoff-unfavourable.
> (That status line predates the later entries: §6.25, §6.49 – §6.54 and
> §6.56 – §6.67 are open as well. §6.48 — the width heuristics of the
> classic parameter / local forms — and §6.55 — register forms — are
> closed and removed; their content is in §4.2, §4.4 and §4.5.) The
> highest §6 number ever used is **§6.88**; the next
> gap discovered MUST be numbered **§6.89**. Numbers are never reused or recycled — commit
> messages, code comments, and pin docstrings reference closed §6.N entries
> by their original number long after the §6 entry itself is gone, and
> renumbering would silently invalidate those references.

### 6.29 Per-statement address → line table encoding (`GAP`)

[DPT.Rsm.Scanner.pas `HandleSourceFileIntroRecord`](DPT.Rsm.Scanner.pas)
decodes the `$70` source-file records (incl. the proc → declaring-unit
anchor, §4.18) but **not** the per-statement address → line table that
Embarcadero's RSM Debug File docs say the container carries (the
equivalent of the `.map`'s `Line numbers for <Unit>` arrays).

**Container framing — now fully decoded** (a reconnaissance round on
`DebugTarget.rsm`, both platforms; pinned by
[`TestContainerHeaderLayout32`/`…64`](../Test/Test.DPT.Rsm.Scanner.pas)).
The 32-byte header is fixed-field:

```
+0  (4) magic 'CSH7'
+4  (4) directory offset   = $420
+8  (4) unit count         -- the number of $70 source-file introducers,
        System included. (Read as "header size $20" while the fixture
        had 32 units; it grows with every unit added.)
+C  (4) version            = 1
+10 (4) link timestamp     -- Unix-epoch link stamp; CHANGES every
        rebuild (observed $5CC3424A then $5CC372B0), so non-zero only
+14 (4) unit lead          -- 4D <pb> 00 <ver>: <pb> = $03 (Win32) /
        $23 (Win64), <ver> = version of the compiler ($25 = 37 in the
        fixtures, $24 = 36 in the TFW files). The same four bytes
        stand in front of every unit but the first (§4.19)
+18 (8) image base         = $00400000 (Win32) / $140000000 (Win64),
        8-byte LE -- matches the base the scanner trusts in §4.5
```

The directory at `$420` is the **source-search-path table**: a chain of
typed `{u16 type, u32 size, payload}` records starting at `$426` (type 4
= search-path list, type 3/2/1 = the program dir + RTL `\lib\...\release\`
paths), ending in a zero-padding run ~`$5FA`. It is NOT the line table.

**Two-region file layout (NEW — the prior round assumed one inline
stream).** `DebugTarget.rsm` (7.7 MB) splits into:

* **HEAD** (~`$700` … ~`$742000`, the bulk): per-module debug sections,
  each opened by a HEAD `$70 <NL> <SourceFile.pas>` introducer
  (`System.pas` @ `$717`, then `SysInit.pas`, `System.Types.pas`, …,
  `System.Classes.pas` @ `$583AEB` — RTL/VCL units only). Within a
  section sit `$65` used-unit lists, `$67`/`$68` imported-symbol
  references carrying 4-byte linker tokens (`$67 <NL> @DelayLoadHelper2
  <token>`, `kernel32.dll` thunks, … — see the §4.17 not-an-RVA
  finding), interleaved with **embedded x86 machine
  code** (e.g. `$6F0000`: `8D 45 F8 8B D3 85 D2 …` = `lea eax,[ebp-8];
  mov edx,ebx; test edx,edx …`, with `E8 00 00 00 00` relocatable
  calls), RTTI **strings** (`$500000`: `"…will dispatch to the client's
  code."`), and 2-byte-id type/field data (`$600000`). Round 1 guessed
  the line table lived here; **round 2 refuted that** (these are RTL/VCL
  units, which carry NO `.map` line numbers — see below).
* **TAIL** (~`$742000` … EOF, ~140 KB): the compact symbol/type INDEX —
  per program-unit `$70`/`$64`/`$35`(module-dependency)/`$25`/`$2A`/
  `$28`/`$2C`/`$0E` records. This is the stream §4.1–§4.18 decode. The
  program's OWN units (`DebugTarget.dpr` @ `$7432CF`, `DebugTarget.EnumAlpha`,
  …) appear ONLY here; their `$28` procs carry an inline address but **no
  line table** (`$28 TargetProcedure 20 00 00 47 00 DB 04 81 03 02 10 11
  2E 00 63` → entry `$DA004`, then immediately the next `$28`).

**Round-2 reframe — which units even HAVE a line table.** `DebugTarget.map`
emits a `Line numbers for <Unit>` block for **only the 4 program units**
compiled with debug info — `DebugTarget.EnumAlpha` / `EnumBeta` /
`EnumGamma` (one entry each, line @ offset 0) and `DebugTarget` (the
`.dpr`, a large `.text` + `.itext` table). **No RTL/VCL unit** (System,
SysUtils, Winapi.*, …) has a `.map` line block at all. The 4 program
units live ONLY in the TAIL; their TAIL regions are `$70`/`$65`/`$66`
(imported type) / `$67` (imported symbol) descriptors + `$2A`/`$28`/`$25`
definitions, with **no dense numeric block** (instrumented around
`$70 …DebugTarget.dpr` @ `$7432CF` and `$28 TargetProcedure` @ `$7560D9`).
So round 1's "the table lives in a HEAD section" was wrong: the HEAD is
all RTL (no line numbers), and the units that DO have line numbers sit in
a TAIL that contains no table.

**Refutations (encodings the line table is NOT)** — whole-buffer search,
finder verified by a control (`47 00 DB 04`, the proc-entry token, IS
found at `$7560ED`). For the `.dpr` offsets line 18 @ `$DA004` (entry),
19 @ `$DA00A`, 20 @ `$DA032`, 21 @ `$DA040`, 25 @ `$DA059`, 26 @ `$DA067`:

| Encoding | proc ENTRY `$DA004` | every mid-statement line |
|---|---|---|
| proc-addr token `(O+$401000) shl 4 or 7` | **present** (its `$28` slot) | absent |
| plain absolute VA `O+$401000` | absent | absent |
| raw u32 segment offset `O` | no neighbouring pair † | no neighbouring pair † |
| raw 3-byte offset `O` | no neighbouring pair † | no neighbouring pair † |

† A single 3-byte needle occurs in a 7.7 MB file by chance with
p = 1 − e^(−Sz/2²⁴) ≈ 37 %, so "absent" was never a sound claim for this
form: after a fixture rebuild moved `TargetProcedure` to `$DB420`, the
bytes `20 B4 0D` turned up once, inside an unrelated proc record. The
u32 form is no safer once the offset has a zero byte: with a statement
at `$DCD00` the needle is `00 CD 0D 00`, and that occurred as well. What
a raw line *table* would show — the offsets of two neighbouring source
lines within a few bytes of each other — does not occur in either width,
and that is what the pin asserts now (64-byte window).

Plus: NOT a plain `lines[]` array in source order — neither `0D 00 0E 00
0F 00 10 00` (lines 13–16 u16) nor `E2 02 E3 02 E4 02` (`.itext` lines
738–740) nor the byte/delta runs (`04 07 30 1D 06 28 0E 14 …` advances,
`12 13 14 15 18 19 1A 1C` absolute lines, the interleaved `{addr,line}`
forms) occurs anywhere. ~9 encodings refuted in total.

**Round-2 conclusion (integer-form negative).** Only the proc ENTRY
address is in the file, and only in the `$28` token form; NO
per-statement line address is present in ANY integer-address form
anywhere. This is fully consistent with a **delta/opcode bytecode**
(which never stores absolute addresses) — so it pins "not stored as
integers" but does NOT prove the table is absent. Round 2 leaned toward
"not emitted at all"; **round 3 (below) retracts that lean** after
finding name-free bytecode blobs in the TAIL.

Pinned by
[`Test.DPT.Rsm.Scanner.TestLineStatementAddrAbsentInAllIntegerForms32`](../Test/Test.DPT.Rsm.Scanner.pas)
(the multi-encoding absence + entry-only-in-token control),
[`…TestRsmProcEntryRvaNotInLineTableWireForm32`](../Test/Test.DPT.Rsm.Scanner.pas)
(the narrow original negative), and the container header by
[`…TestContainerHeaderLayout32`/`…64`](../Test/Test.DPT.Rsm.Scanner.pas).

**Round-3 findings — TAIL gap analysis (the "absent" lean is
RETRACTED).** Scanning the TAIL (`$742000`…EOF, 139 439 bytes) for
maximal runs containing no length-≥4 printable identifier surfaced 69
name-free blobs. The TAIL has exactly **4 `$70` introducers** — the only
4 units with `.map` line tables — `DebugTarget.EnumAlpha` @ `$742A76`,
`EnumBeta` @ `$742D58`, `EnumGamma` @ `$742FDC`, and the `.dpr` (full
path, `$65`) @ `$74329B`, the **last** one; so everything past `$7432CF`
is the `.dpr` region. Three blob CLASSES, hand-classified:

* **UTF-16 string pool** (`$75BA0B`, ~12.5 KB): `{?,count,$FFFFFFFF,
  len:u32, UTF-16 chars}` descriptors — `"CompName"`, `"EmptyName"`,
  `"stderr-tag-line"`, … the program's string literals. NOT lines.
* **Uniform field/VMT records** (`$742000`, ~2.5 KB): repeated 11-byte
  `04 26 00 <id> 80 02 00 02 00 <id2> 55` with `<id>` stepping `$10` and
  `<id2>` stepping `$18`. NOT lines.
* **Opcode bytecode** (`$75ED06`, ~19.8 KB, in the `.dpr` region): the
  prime suspect. Recurring 2-byte anchors `XX 31` whose low byte steps
  (`45 31`,`49 31`,`4D 31`,`55 31`,`5D 31`,`61 31`,`7D 31`,`81 31`)
  interleaved with `<even> 05/06 <small>` triples (`0A 05 10`,`10 05 12`,
  `0A 05 14`,`0A 06 0E`,…) whose third byte is line-number-magnitude and
  whose even first byte smells of the §2 LSB-as-continuation address
  advance (`0A`→5, `10`→8). A run terminator `42 00` separates groups.

So the TAIL is NOT fully accounted for by simple records — there is real
bytecode here, which is why "absent" can no longer be the leading
hypothesis. **BUT the `$75ED06` blob is NOT yet validated as the line
table, and there is a strong competing explanation:** it sits
immediately after a uses/dependency list naming `System.Rtti` and
`System.TypInfo`, and its triples do **not** align to the `.dpr`'s known
first entries (`13 @ $D9FAC, 14, 15, 16, 18 …`) — so it may be an **RTTI
/ typeinfo program** rather than a line program. Present-vs-absent for
the line table is therefore **still open**, but narrowed to: "is
`$75ED06` (or a sibling bytecode blob) the line table, or is it RTTI?"

**Round-4 verdict — the `$75ED06` candidate is REFUTED; it is type
RTTI/layout, not lines.** Three findings settle it:

1. **The bytecode is per-unit type data, in a module-record wrapper
   (now decoded as §4.19).** Every unit is wrapped in a `61 4D <pb> 00
   $25 <size:u16> 00 00` record; the 4 program units chain by `size`
   (`EnumAlpha` `$2E2` → `EnumBeta` `$284` → `EnumGamma` `$28B` →
   `.dpr` `$E6E`). (As read in that round. The size is 32 bits wide,
   the `00 00` its upper half, and the chain runs through the whole
   file, §4.19.) The same `XX 31` + `<even> 05 <small>` bytecode, the
   `.text`/`.itext`/`.data`/`.bss`/`.tls` section table, and a segment
   base-VA table sit inside **every** module record — **including the
   1-line `EnumAlpha`** (one source line, but one enum type `TStatus`).
   A line table would scale with source lines; this scales with TYPE
   complexity. So the bytecode is RTTI/layout, not lines.
2. **No address progression matches.** The `.dpr`'s intra-proc
   address-advance run (TargetProcedure: `06 28 0E 14 05 0E 25`) is
   absent in raw, `×2`, `×4`, and `×2+1` scalings everywhere in the
   file; the `$75ED06` advances (mostly `0A`→5, near-uniform) do not
   resemble the `.dpr`'s varied advances. The `XX 31` anchors (`$3145`,
   `$3149`, …) match no `.text`/`.itext` offset.
3. **Size.** `$75ED06` is ~19.8 KB; the `.dpr`'s entire `.map` line
   table is ~280 entries (≈ <1 KB encoded) — orders of magnitude off.

**Re-confirmed conclusion (now a confident negative).** Across four
rounds: no integer-form line address (R2 pin), no delta-advance run in
any scaling (R4), and the only TAIL bytecode positively identified as
**type RTTI/layout** in §4.19 module records (R4) — present even for a
1-line unit. The strong reading is that **this Studio-37 (Athens) `-VR`
linker does not emit a per-statement address→line table at all**; the
line→address mapping lives only in the `.map`. The `.rsm` carries
proc-entry addresses (§4.1), the declaring-unit edge (§4.18), type
RTTI/layout (§4.19) — but not per-statement lines. The DPT debugger's
use of the `.map` for source-line breakpoints is therefore a *correct*
design, not a workaround.

**Residual (what would close §6.29 outright):** (a) a `-GD`/full-TDS
build comparison to confirm no linker switch emits the table into the
`.rsm`; (b) positively decoding the §4.19 RTTI/layout bytecode to prove
it is wholly type data with no line sub-stream. Neither is needed by any
consumer (the `.map` has lines), so the cost/payoff has tilted away from
chasing it further. **Independent side-item — RESOLVED.** The `$70` /
`$66` / `$67` 4-byte fields were mislabelled "RVA" by §4.17/§4.18 and by
the decoder field `Rva`; they are an **opaque linker token** (the §4.6.2
`$25` token family), NOT an in-image RVA — proven two ways: magnitude
(`$66 'Boolean'` = `$62BC8138` ≈ 1.66 GB ≫ image; the HEAD-region RTL
`$67` tokens `$5CBC7F3C` / `$5CBA54BB` are likewise link-stamp-range),
and byte-identity between a `$67` use-site and its canonical `$25` block
(an address could not be shared verbatim across every use-site). The
field is renamed `TRsmUnitUseRef.LinkToken` / `TRsmSourceFile.LinkToken`;
the relabel is documented in §4.17 and pinned by the not-an-RVA ceiling
assertions in `TestUnitUseSegmentSystemIsDecoded` /
`TestTfwUnitUseTableContainsTLandTyp` plus the byte-identity pin
`TestTfwUnitUseTableLtInlandTokenMatchesCanonicalBlock`.

Pinned by
[`…TestModuleRecordChain32`/`…64`](../Test/Test.DPT.Rsm.Scanner.pas)
(the §4.19 module-record framing + chain that carries the RTTI bytecode),
in addition to the integer-form / proc-entry / header pins above.

### 6.36 Cross-unit reference-typed local (interface) mis-typed as an unrelated record (`CLOSED — live recovery names the runtime type`)

[DPT.Debugger.pas AutoDetectFormatterName / TryGetRecordTerminalName /
EvaluateVariable](DPT.Debugger.pas). A stack local whose declared type is a
*reference type from another unit* (an interface, or a cross-unit record) is
auto-detected as an unrelated record, because the one type byte the compact
`.rsm` stack-local form stores does not carry that cross-unit type — it
collides with a same-low-id record in the registry.

**Live repro (current `C:\MSE\TEST\Test.Lib.exe`, Jun-20 08:36).** In
`Test.Base.Collections.TestCLazyUniqueObjectList.AsEnumerable` (source line
213, `.map` RVA `$02186C2C`) the local `Lst: ILazyUniqueList<TObject>`
auto-detects as **`record TICONDIR`** (a Windows icon-directory struct). The
misroute is the **record-terminal fallback** `TryGetRecordTerminalName`
(`FindClassIdxByRsmTypeId(TypeIdx) → skRecord`), NOT `AutoDetectFormatterName`
Path 2 (whose `ClassLookup` only ever returns `'object'`, for `skClass`).
`type=object` → `Object @ <ptr>` (no class — `Lst` is an interface ref so
`[ptr]` is an IMT, not a VMT, and `ReadRuntimeClassName` fails); `type=int` →
the raw ref. Bare `evaluate Lst` is therefore **confidently wrong** — worse than
failing — and `Lst.<Field>` would navigate the bogus record into garbage.
Value-independent: at line 213 `Lst` is still `nil` (slot all-zero) yet the
record label still appears, proving the misroute is purely type-side. (The
gap only became observable after §6.39 — before that the BP mis-mapped to
`TestHtml.WriteLn`. Sibling `InternalList: IList<TObject>` is a separate
closure-capture decode gap, not this one.)

**Mechanism — the stack-local type byte is lossy for cross-unit reference
types (byte-level, this session, live build).** Two local encodings exist and
behave differently:

* **Register-resident** form `16 00 00 <lo> <hi>` carries the **full 2-byte**
  type id and resolves correctly. Verified: the closure body's `Self` and the
  outer `__frame` both decode `$0235` = exactly `AsEnumerable$ActRec`'s `$2A`
  id; `Result` = `$0229`. (The unit assigns its own types a *sequential*
  `$02xx` "page": `Add$ActRec`=`$0225`, `AsEnumerable$ActRec`=`$0235`, … +8.)
* **Stack** form `66 00 00 <type> <offset>` carries only **one type byte**.
  `Lst` = `66 00 00 FA F0`: type `$FA`, offset `$F0`→`−8` — and `−8` is
  correct (live, the `EBP−8` slot holds the real interface ref `$0FF6A0C6`,
  whose `[slot]` is IMT `$021973F8`).

That single byte `$FA` does **not** encode `Lst`'s declared type under any
scheme tested: it is not the type's full id (`ILazyUniqueList\`1`=`$F4B4`,
open spec `{Base.Collections}ILazyUniqueList<T>`=`$18CE`); not the low byte of
either (`$B4`/`$CE` ≠ `$FA`); no `$2A` entry with low byte `$FA` exists in this
unit's block and the `$02xx` page never reaches `$02FA`; the proc header
(`… C1 08 02 98 D4 B2 | 21 04 'Self'`) is a signature descriptor, byte-identical
across procs with different locals, NOT a per-proc local-type table. `$FA`
simply equals `TICONDIR`'s full id `$00FA`, so `FindClassIdxByRsmTypeId($00FA)`
returns `TICONDIR`. **The cross-unit type IS in the `.rsm`** — in the registry
(`ILazyUniqueList\`1`) and in the unit's `$64` import segment (token
`$1807F4B4`) — but the *stack local's one-byte reference to it* is insufficient
to reach it. This is the reduced `.rsm` being lossy for reference-typed stack
locals; the reg-resident and same-unit cases are fine. (Two compounding parser
limits, both real and independently worth fixing, though neither alone fixes
`Lst`: (1) `ScanTypeRegistry` admits only `T`/`P`-prefixed `$2A` names into
`FRsmTypeIdToClassIdx`, dropping every interface; (2) interfaces aren't
discovered as structs — `TRsmStructDiscoverer` knows only the VMT-class trailer
and the `$0E` record sentinel, and `TRsmStructKind` has no `skInterface`.)

**Refuted approach — live-slot validation alone (implemented + reverted this
session).** The obvious tier-1 — at the record-terminal fallback, deref the
slot and (a) re-route to `object` when `ReadRuntimeClassName` resolves a known
class, else (b) suppress the record when the slot "looks like a live
reference" (`P → VMT/IMT → first slot`, three readable pointer hops) — was
built and **reverted as unsafe**. The slot bytes are **byte-identical**
between (i) an interface/object reference mis-typed as a record and (ii) a
*genuine* record whose FIRST field is an object / interface / string
reference. Suppressing (ii) emits a confidently-wrong `object` for a real
record — the very failure class this gap is about — and no leakage guard can
separate the two from the slot alone, so the heuristic merely trades one wrong
answer for another. (The safe direction does hold and was verified live: a
scalar-first record like `GGlobalMixed` keeps `record TMixedRec` under the
heuristic — the hazard is purely the reference-first-field record.)

(§6.39 unblocked observability: before it, the `AsEnumerable` BP mis-mapped to
`TestHtml.WriteLn` so `Lst` wasn't even in scope. DebugTarget can't host a
*pinned* repro — its small registry never produces the id collision — so this
gap needs a live/MCP pin, like §6.38.)

**Working path forward — live recovery, gated by a LAYOUT discriminator (this
supersedes the "gateless / design limit" framing of earlier passes).** The
blind slot-validation above was correctly reverted because the slot bytes alone
can't separate an interface ref from a reference-first record. But we do not
have to look at the slot blind — we have the **resolved record's own member
layout** from `TRsmStructDiscoverer`, and the **live slot** is authoritative and
recoverable (proven: `Lst`→`$0FF6A0C6`, `[Lst]`→IMT `$021973F8`). The gate:

1. When `TryGetRecordTerminalName` resolves a record via a **page-truncated**
   id (`TypeIdx < $0100`, i.e. the high byte was dropped — the low-confidence
   case this gap is about), inspect that record's first members. `TICONDIR`
   begins with `idReserved: Word` / `idType: Word` at offset 0 — non-reference
   scalars. A live `TICONDIR` therefore starts with small word values; it
   **cannot** present as a valid double-indirect pointer.
2. Read the live slot. If it is a valid `P → [P]` double pointer (both into
   image/heap) while the resolved record's leading members are non-reference
   scalars, the record id is a **collision** → suppress it.
3. Recover via the §6.37 live-RTTI mechanism: an interface ref → its
   implementing object → the object's class RTTI + implemented-interfaces table
   → a real, collision-free name.

This is **principled** (resolved layout vs actual bytes), not the refuted blind
guess, and it directly removes the confidently-wrong `record TICONDIR` and the
`Lst.<Field>`-into-garbage hazard. Its honest limit: RTTI names the *runtime*
implementing class / interface, not necessarily the exact declared generic
`ILazyUniqueList<TObject>` — but that is a far better answer than a wrong record,
and a correct one. Needs a live/MCP pin (no standalone `TRsmReader` test).

**Static-route status — the two parser limits are now CLOSED (§4.8).** Both
independently-fixable limits this entry tracked are done: (1) `ScanTypeRegistry`
now admits `I<Upper>` `$2A` names and (2) synthesizes a discovered
`skInterface` `TRsmClassInfo` (the new `TRsmStructKind` ordinal) for each,
appended to `FClasses` / `FClassByName` and mapped into `FRsmTypeIdToClassIdx`
by id. So an interface is now a first-class discovered type (name + id, by-id
round-trip) for the no-process viewer and for class members typed as an
interface — pinned by `Test.DPT.Rsm.Reader.TestInterfaceDiscoveredAsStruct32/64`
(full §4.8 write-up). This does **NOT** fix `Lst`: the deeper blocker for it is the
one-byte stack-local type code itself (see mechanism above) — a reduced-format
loss, NOT proof the type is unrecoverable in principle (Delphi's own debugger
resolves it from richer DCU/TDS info). Leads already checked and refuted so
future passes don't redo them: a per-proc proc-header type table (the header is
a fixed signature descriptor, byte-identical across procs with different
locals); the `$ActRec` field route (the real interface id never sits adjacent
to an `Lst` field, and `$F4B4`/`$18CE` are reused 56/414× — not collision-free);
and a unit-`$02xx`-page alias for `$FA` (none exists; the page never reaches
`$02FA`). The remaining un-refuted static idea is recovering the dropped page
byte from the unit's `$64` import segment by scope (`ILazyUniqueList\`1` is
listed there, token `$1807F4B4`) — speculative, given the `$FA`↔`$B4` low-byte
mismatch, so the live path above is the primary route.

**IMPLEMENTED & live-verified — `evaluate Lst` now NAMES the runtime type.** The
layout-gated guard ships in
[DPT.Debugger.pas `EvaluateVariable` / `TryGetRecordTerminalName` /
`TryRecoverReferenceType` / `StrictObjectClassName`](DPT.Debugger.pas). At the
record-terminal fallback, for a LOCAL whose resolved record's first member is a
sub-pointer scalar (1-2 bytes at offset 0) yet whose live slot is a valid
double-indirect reference (`slot → [slot]`, both readable), the record is
suppressed and the live reference's runtime type recovered:

* `StrictObjectClassName` validates a candidate as a genuine object by the VMT
  self-pointer anchor (`[VMT-88]==VMT` Win32 / `-176` Win64) plus a
  `RsmIsPrintableAscii` name sanity check — strict enough to drive a scan.
* Direct object reference → named from the slot itself.
* Interface reference → the implementing object sits a small **pointer-aligned**
  distance before the (possibly unaligned) interface-field slot. Scan backward
  on the **target** pointer grid (`FTargetIs32Bit` → 4, else 8 — NOT the Win64
  debugger's `SizeOf(Pointer)`; and align first, since the slot can be
  unaligned) for the nearest valid VMT.
* If neither resolves, decline with a precise hint — never the bogus record.

Live-verified on `C:\MSE\TEST\Test.Lib.exe` at
`TestCLazyUniqueObjectList.AsEnumerable` line 222 (`Lst` assigned): bare
`evaluate Lst` now returns
`interface @ <p> (implemented by CLazyUniqueObjectList<System.TObject> @ <base>)`
**instead of** `record TICONDIR`. The interface field was at an *unaligned*
offset 22 inside the object (slot `…A0C6`, base `…A0B0`), which the aligned
target-grid scan handles. Regression-clean: full DptDebugger suite green both
platforms (Win64 232/232; Win32 exit-0, record-terminal and §6.36-B pins
included) — the guard never fires on a legitimate record (a real scalar-first
record can't present a valid double pointer where its leading bytes are a
1-2 byte scalar).

**Honest limit (by design, not a gap).** The recovery names the *runtime
implementing class* (`CLazyUniqueObjectList<System.TObject>`), not the local's
declared *interface* type (`ILazyUniqueList<TObject>`) — that static binding is
the truncated stack-local id, unrecoverable here (above). Naming the declared
interface would need an IMT→interface map from image RTTI; the implementing
class is the collision-free, useful answer and removes the navigation hazard.

> **Manifestation B (cross-unit record LOCAL dotted walk) is closed.**
> `Ad: TAdresse` → `Ad.Anschrift.Str` on Test.Lib (and its controlled
> repro `AdrLoc: DebugTarget.RecTypes.TXAdresse` in
> `RecordLocalNestedProbe`) needed three pieces, all now landed and
> documented elsewhere: (1) the §4.4 **Shape-C** offset decode — a
> cross-unit record local carries a 2-byte type alias (Hi byte not
> `$2E`/`$2F`) that pushes its BPREL offset to `+5`, so the local's
> *address* itself failed to decode (synthesized `-10000` sentinel);
> (2) the first-hop **record-local context bridge**
> (`FindRecordsByMemberName`) and (3) the nested-hop
> **inline-record bridge** (`FindRecordBySizeAndMemberName`), both folded
> into the §4.14 consumer note. Pinned by
> `TestMcpEvaluateCrossUnitRecordLocalDottedWalk` (live walk →
> "Hauptstr.", with `Name`/`Ort` nested-layout guards) +
> `TestCrossUnitRecordLocalOffsetAndLayout32` (the `-153` offset decode +
> record layout). The Test.Lib symptom there ("(enum) 7" auto-detect)
> was the same end-user failure reached by a different internal path —
> the address decoded but the type aliased to an enum; the bridges fix
> the navigation regardless of which way the bad id lands.
>
> One residual, documented as a **design limit in §4.14** (not reopened
> here): the no-`type=` auto-detect still cannot infer the terminal type
> of these record fields (the RSM carries no primitive id for them), so
> bare `evaluate AdrLoc.Anschrift.Str` falls back to `int` and bare
> `evaluate AdrLoc` honestly declines. The contract is to pass
> `type=shortstring` for record-field terminals; the navigation is what
> §6.36-B fixed.

### 6.37 Getter-backed / published property evaluation — CLOSED

Closed: `evaluate Obj.Caption`-style property reads now resolve, including on
large binaries. Mechanism in §4.16 ("Consumer note — the dotted walk
resolves properties two ways"): **live runtime RTTI** (VMT → `vmtTypeInfo`
→ published-property table → `GetProc` decode → field read or getter **call
injection**) is the primary, collision-proof path for published properties,
with the RSM `$31`/`$2C`/`$2E` records as the small-binary fallback for
non-published ones. Proven live on TFW (`Result.Caption` →
`001- Adresse suchen`, the form title the IDE shows) and pinned
deterministically by `TestMcpEvaluatePublishedPropertyViaLiveRtti`,
`TestMcpEvaluateGetterBackedPropertyViaCallInjection`,
`TestMcpEvaluateFieldBackedPropertyResolvesUnderlyingField`, and
`TestPropertyGetterNameRecovered32`.

The three-round consumer-side attribution investigation that preceded the
RTTI solution (member-name-set match; owner-from-getter; file-offset
proximity — all refuted at TFW scale because the RSM Format-A 2-byte id
cross-references collide in a 30k-class binary) is preserved in git history;
its conclusion (why RTTI, not RSM, is authoritative for published properties
at scale) is summarised in §4.16. The narrow residual once noted here — a
NON-published `public` getter property that the published-only walk missed —
was closed by §6.38 (the extended-RTTI `PropDataEx` walk added to
`TryResolveRttiProperty`); see §4.16 path 1. The only remaining limit is a
property emitted on NEITHER RTTI table (e.g. a `strict private` getter the
default `{$RTTI}` omits) on a huge binary, a narrow design limit documented in
§4.16, not a tracked gap.

### 6.39 `.rsm` proc `SegmentOffset` drifts below the true code RVA — CLOSED (consumer-side)

> **Re-measured 2026-12-10 — the "address is not in the `.rsm`"
> conclusion below does not hold for a consistent build.** On a Test.Lib
> build whose `.rsm` and `.map` were written by the same link (identical
> timestamps), the `$A0` address slot at payload+7 — read as the prefix
> varint of §4.1 — equals the .map address for **101,181 of 101,947**
> `$A0 $00` records; the remaining 766 are records named after a unit,
> which the .map lists under another name. The 73-of-69,262 figure of
> the log below is therefore best explained by a `.rsm` that did **not
> belong to** the `.exe` / `.map` it was compared with (a stale sidecar;
> the log itself notes that Test.Lib was rebuilt mid-investigation): a
> delta that is constant over long runs of units and steps up from
> region to region is exactly what two different builds of one program
> produce, and a full-buffer search for the new build's address in the
> old build's `.rsm` must come back empty. The old files are gone, so
> this cannot be replayed; the consumer-side fix stays as it is — it is
> what makes a stale or foreign `.rsm` harmless — but nothing here
> should be read as a limit of the format.

**Closed (live-verified).** The consumer `.map` PC→proc fallback
([DPT.Debugger.pas `MapCorrectedProcIdx`](DPT.Debugger.pas), wired into
`GetLocals`/`GetCurrentProcedureName`/`GetLocalAddress`) resolves the defect.
Verified live on `C:\MSE\TEST\Test.Lib.exe` (a build with a matching detailed
`.map`): at a BP in `TestCLazyUniqueObjectList.AsEnumerable`, `get_locals`
reports `procedure = TestCLazyUniqueObjectList.AsEnumerable` with its real
locals — **including `Lst`** (`evaluate Lst type=object` → `Object @ 101D67D6`,
matching the slot). The earlier session observed the opposite on the
then-current Test.Lib build — the same AsEnumerable PC resolved to
`TestHtml.WriteLn` with only `Self`/`msg`, `Lst` "Unknown variable" — which is
the mis-decode this fix targets. (Caveat: that was a different Test.Lib build,
so this is not a controlled A/B on one binary; the proof here is that the
consumer path is correct-by-construction — prefer the authoritative `.map` on
disagreement — and produces the right result live.) Regression-clean (full DPT
suite green; `TestBreakpointInTarget32` still passes — the override never fires
on correctly-decoded binaries). The mechanism is summarised in the §4.16-style
consumer note below; the underlying reader-level `.rsm` proc-address mis-decode
is NOT repaired (the address is simply absent from the container — see the
investigation log retained below) but is rendered harmless by the `.map`
fallback. Two operational notes surfaced while verifying: the target needs a
detailed `.map` next to it (no `.map` ⇒ `FMapScanner` nil ⇒ no fallback and no
line breakpoints — rebuild with `/p:DCC_MapFile=3`), and a raw-offset gap
sentinel was abandoned because Test.Lib rebuilds shift the layout. This also
unblocks the §6.36 observability (a `public`/interface local is now reachable
to inspect).

--- investigation log (retained) ---

[DPT.Rsm.Scanner.pas `HandleProcRecord` / `DecodeProcAddrPayload`](DPT.Rsm.Scanner.pas)
→ [DPT.Rsm.Reader.pas `FindProcContaining`](DPT.Rsm.Reader.pas) →
[DPT.Debugger.pas `GetLocals`](DPT.Debugger.pas). On `Test.Lib` (the §6.31/§6.36
corpus, committed under `RsmTaifunData`) the proc-address decode records a
`SegmentOffset` that sits **below** the proc's true code RVA, by a
**piecewise-constant** delta that steps up by region (see round-2 root cause
below) — so the live PC→proc lookup
(`SegmentOff := RIP − base − $1000`, fed to `FindProcContaining`) lands in the
wrong, lower-drifted **neighbouring** proc. This is what surfaced as the §6.36
observability blocker: a BP in `TestCLazyUniqueObjectList.AsEnumerable` makes
`get_locals` report `TestHtml.WriteLn`, hiding the in-scope locals.

Reproduced offline against the then-committed Test.Lib fixture (no live session)
for `TestCLazyUniqueObjectList.AsEnumerable` — a standalone `TRsmReader` probe
(`Test.DPT.Rsm.Taifun.TRsmTestLibTests`) showed `FindProcContaining` at the
proc's true `.map` offset returning the drifted neighbour. (The probe is not
kept as a committed test: it pinned raw offsets, which the later Test.Lib
rebuild invalidated — see the verification note at the end of this entry.)
Figures from that build:

| proc | `.map` RVA | `.rsm` SegmentOffset | delta |
|---|---|---|---|
| `TestCLazyUniqueObjectList.AsEnumerable` | `$021960AC` | `$2182648` (size `$3F8`) | **~$13A64** |
| `TestHtml.WriteLn` | `$021A78DC` | `$219304C` (size `$321C`) | **~$14890** |

`FindProcContaining($21950AC)` — the live offset for AsEnumerable
(`.map RVA $021960AC − $1000`) — returns **`TestHtml.WriteLn`**, not
AsEnumerable, exactly reproducing the live mismap. Note the `.rsm` table is
internally **consistent** (each proc round-trips on its own recorded
`SegmentOffset`), and the address did **not** fail to decode (it is non-zero) —
this is distinct from the closed §6.17 (`Size = 0` name-only entries). The two
deltas differ ($13A64 vs $14890), so it is **not** a constant skew: the decode
under-counts. Most procs/binaries are unaffected (TFW's locals + §6.38 worked).

**Root-caused (round 2) — the `$A0` form's fixed +7 address slot is wrong for
extended/forward `$A0` records.** Test.Lib is **Win32** (the `$28` records use
the `$A0` sub-tag; the `.pdata` segment has length 0 — the earlier "Win64"
label in §6.36 was wrong). Ground truth is the **EXE itself**: at the `.map`
RVA `$021970AC` (`= $1000 + segrel $021960AC`) the bytes are
`55 8B EC 33 C9 51 51 51 51 53 …` — a textbook Win32 Delphi prologue, i.e. the
real AsEnumerable. At the `.rsm`-decoded RVA `$2183648` the bytes are RTTI/data,
not code. So **the `.map` is correct and the `.rsm` decode is wrong**.

`DecodeProcAddrPayload`'s `$A0` branch reads the address DWORD at a **fixed
payload+7** (the decoder of that time, `TryWin32(AStartOff+7)`; today
the prefix-varint slot of §4.1). Comparing two records (bytes
from the `$28` tag, payload begins after `$28 NL <name>`):

```
TSingleRec.InternalGetWords (CORRECT, segOff $982C):
  payload: A0 00 00 | 3A A4 7A 0C | C7 82 0A 04 | ...     ; +7 = C7 82 0A 04
           $040A82C7 >>4 - $401000 = $982C   ✓ address IS at +7
TestCLazyUniqueObjectList.AsEnumerable (WRONG, true segOff $021960AC):
  payload: A0 00 00 | 2B 67 6B 3A | 87 64 83 25 | C1 08 02 98 | D4 B2 21 04 | 'Self'…
           +7 = 87 64 83 25 -> $2583648 - $401000 = $2182648  (valid-looking but WRONG)
```

The true address DWORD (`(VA<<4)|7` for VA `$25970AC` = `C7 0A 97 25`) is
**absent** — not just from AsEnumerable's record but from the **entire 240 MB
`.rsm`** (round-3 full-buffer scan below). It is a closure-bearing method
(locals `Self/Enum/Item/Lst/__frame`, plus a separate
`…AsEnumerable$ActRec.$0$Body` proc), so its `$A0` record carries extended
metadata where +7 lands on a non-address field. The piecewise-constant
**plateaus** in the `.rsm`-vs-`.map` delta (0 at the start, then `$37420` over
a VCL run, `$dc6c` over a long ImageEn run, `$13094` over FMX, `$13a64` at the
Test region — identical across dozens of unrelated units, so not join noise)
are the signature of this: within a region the extended-`$A0` records share a
shape, so the +7 mis-read is consistently off; across regions the shape (and
the offset) changes.

**Round 3 — the address is NOT in the `.rsm` at all (decisive).** A survey of
every `$A0` proc record joined against the `.map` (unique `Class.Method` keys)
showed the +7 decode matches the true `.map` offset for **only 73 of 69,262**
procs — it is wrong for **~99.9%**, not a rare edge case. For every wrong proc
the true address is absent from a 64-byte payload window in all three
encodings (`(VA<<4)|7`, raw VA, raw segrel). A full-buffer scan of the 240 MB
`.rsm` for AsEnumerable's address (`C7 0A 97 25` and raw `AC 70 59 02`) returned
**0 hits**, while a control scan for a known-present address
(`TSingleRec.InternalGetWords` = `C7 82 0A 04`) returned **1 hit** — so the
scanner works and the address is genuinely **not stored**. Conclusion: for the
extended `$A0` form, `DecodeProcAddrPayload` reads a metadata DWORD at +7 that
*looks* like a valid VA (passes the `&$0F=7` + range checks) but isn't; the real
code address is simply not present in the container in any DWORD form. The 73
"correct" procs are the simple `$A0` records that genuinely carry the address at
+7.

**Fix — consumer-side `.map` fallback, NOT a decode tweak (IMPLEMENTED;
live-verification pending).** Since the address isn't in the `.rsm`, no decode
change can recover it. The debugger already loads the `.map` (`FMapScanner`) and
uses it authoritatively for breakpoints (`RoutinesOfSourceLine`). Implemented
in [DPT.Debugger.pas `MapCorrectedProcIdx`](DPT.Debugger.pas): after
`FindProcContaining`, resolve the proc the `.map` says is at the PC via
`FMapScanner.ProcNameFromAddr(SegOff)` (ProcNames[].VA and the line table share
one VA space, and the BP resolver uses `base + $1000 + LineInfo.VA`, so
`SegOff = RIP - base - $1000` queries it in the right space by construction);
keep `FindProcContaining` when its name already suffix-matches the `.map` name
(good binaries — no-op, no overload risk), otherwise bridge the `.map`
`Unit.Class.Method` to the `.rsm` `Class.Method` by stripping leading dotted
segments until `FindProcByName` hits, and read that proc's locals (whose
`BpOffset`s are independent of the broken code-address decode). The helper also
returns the **`.map`-corrected proc-start offset** (`SegOff − ProcNameFromAddr`'s
offset out-param) so the x86 prologue reads (`ProcUsesEbpFrame` /
`TryFindRegParamSpillDisp` in `GetLocals`/`GetLocalAddress`) hit real code, not
the drifted address. Wired into all three consumers. Regression-clean: the full
DPT suite stays green (DebugTarget's `.rsm` decodes fine, so the override never
fires there).

**Live verification still pending.** It is consumer-only and live-only, so it
needs a live session at a mis-decoded proc. This was **not** confirmable this
turn: the `C:\MSE\TEST` Test.Lib was rebuilt mid-investigation (the prior build
was TestInsight-conditional), and on the rebuilt binary **no breakpoint in
`Test.Base.Collections` fires** at all — `AsEnumerable` lines 220/222/227/228
AND the always-executed standalone `CountItems` (151/154) resolve to `active`
addresses yet never trigger, though the test runs and passes. (BPs fire normally
on DebugTarget — `TestBreakpointInTarget32` passes — so this is a property of
the rebuilt Test.Lib, not the debugger.) A prior raw-offset gap sentinel was
removed: the rebuild shifted the layout, so its hardcoded `$21950AC` started
resolving to an unrelated proc — exactly the raw-offset fragility the skill
warns against. Closure needs a stable Test.Lib build where line breakpoints fire
(matching `-V -VR` `.rsm` + detailed `.map`, non-TestInsight); then confirm
`get_locals`/`evaluate Lst` at `AsEnumerable` resolve correctly.

### 6.41 Pointer-to-cross-unit-record `var`-block LOCAL: alias TypeIdx unbound to the record layout — CLOSED (consumer-side `T<localName>` bridge)

> **Later finding.** The local's declared type is in the file: its type
> index, read in the numbering of its unit, is the import `PKonsMis`,
> and `TRsmReader.DescribeUnitType` leads from there to `TKonsMis` (§4.17
> consumer note "the first segment of a field chain"). The walk asks
> that first; the `T<localName>` bridge described here is reached only
> for a local whose type declaration cannot be located.

[DPT.Debugger.pas `EvaluateVariable`](DPT.Debugger.pas) (dotted-walk
first-hop priming). Surfaced
by the live realtest after §6.40 closed: in TFW's `CKonsMisDict.DataLoad`
the local `KonsMis: PKonsMis` (`PKonsMis = ^TKonsMis`, `TKonsMis` a
packed record in the sibling unit `Tfw.Kons.Mis.Typ`) now decodes to the
**correct** base pointer — `get_locals` → `bp_offset -12`,
`evaluate KonsMis (int)` → `0xF2498660` (the live record), ground-truth
`Name` at `+0x49` = the ShortString `Volltextsuche` (verified by
`read_memory`). **But before the fix below, every field hop failed**:
`evaluate KonsMis.Name` and even `evaluate KonsMis.Typ` both returned
`Could not navigate`, and `evaluate KonsMis (object)` returned the
type-less `Object @ F2498660` (no class/record name).

**Mechanism (confirmed via the standalone-reader disambiguator,
`TestKonsMisLocalRecordBindingGapPinned`):** the record itself is **not**
the problem — `FindClassByName('TKonsMis')` resolves a **unique**
`skRecord` with the full layout (`Typ` at `0x44` size 1, `Name` at `0x49`
size 41, 29 members). The break is purely the local→record **binding**:

* The scanner records `KonsMis.TypeIdx = $02E5` — read at the time as a
  "per-proc 2-byte alias"; it is the unit's type index of the imported
  `PKonsMis` (§4.17, and the §4.2 note on the refuted design limit),
  **not** a registry primary. `FindClassIdxByRsmTypeId($02E5)` resolves to the **unrelated**
  record `TLogSharing` (a §6.18-style alias collision), and
  `FindStructByTypeIdx($02E5)` / `IsRecordTypeIdx($02E5)` find nothing.
  So the dotted-walk first-hop priming
  ([DPT.Debugger.pas `EvaluateVariable`](DPT.Debugger.pas)) primes the
  **wrong** record and the `Name`/`Typ` member lookup fails.
* The §6.32 VMT-priority override (which rescues *class*-typed locals
  whose alias collides) cannot help here: a **record** local has no VMT
  to read a runtime type name from, so `SkipRecordPriming` stays False
  and the bad alias resolution stands.
* The §6.36 field-name fallback (`FindRecordsByMemberName(Segments[1])`,
  accept iff exactly one record matches) is defeated by ambiguity:
  **321** records carry `Name`, **190** carry `Typ`, **29** carry both —
  never a unique match. And the `P<X>` type name is itself absent
  (`FindClassByName('PKonsMis') = -1`).

This is the **record-typed-`var`-block-local manifestation of the §4.2
per-proc-ref design limit**: the per-proc alias is structurally
unresolvable to the registry primary, so the local→record binding has to
come from a different signal.

**Closure — the consumer-side `T<localName>` record bridge.** The reader
side is left as-is (the §4.2 alias remains a per-proc ref; this is a
design limit, not a decodable gap). The dotted-walk first-hop priming
([DPT.Debugger.pas `EvaluateVariable`](DPT.Debugger.pas)) now recovers the
record by the `P<X>`/`T<X>` naming convention — a local named `X` of type
`PX` (`= ^TX`) binds to the record `TX` — the same family as the §6.19
field bridge and the §6.24 enum bridge. Two guarded steps:

1. **Discard a mis-resolved alias.** After `FindClassIdxByRsmTypeId`, if
   the result is an `skRecord` that does **not** declare the accessed
   field `Segments[1]`, it is the §6.18 collision (`$02E5 → TLogSharing`,
   which has no `Name`) — reset `GStructIdx := -1` so the recovery routes
   below run. (Without this the bad alias short-circuited every fallback.)
2. **`T<localName>` bridge**, tried before the §6.36 field-name fallback
   because it is far less ambiguous (one `TKonsMis` vs. 321 records
   carrying `Name`): bind to `FindClassByName('T' + Segments[0])` iff it
   is a discovered `skRecord` that declares `Segments[1]`. The existing
   live-pointer-deref probe (the slot must point at a region the whole
   record reads back from) is the structural cross-check; class-typed
   locals never reach here (the §6.32 VMT override set
   `SkipRecordPriming`).

Verified live against `C:\MSE-26.05-Mongo\TFW\TFW.exe` under the MCP
debugger: `evaluate KonsMis.Name` (`type=shortstring`) → **`Volltextsuche`**
and `evaluate KonsMis.Typ` → **`14`**, where both returned
`Could not navigate` before. Pinned (reader-side preconditions the bridge
relies on) by
[`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestKonsMisLocalRecordBindingGapPinned`](../Test/Test.DPT.Rsm.Taifun.pas);
the dotted-walk path itself is exercised live (no DebugTarget repro — the
small fixture's field names are unambiguous, so its §6.36 fallback already
binds and never reaches the bridge). **Residual:** bare
`evaluate KonsMis.Name` (no `type=`) auto-types the `S_40` ShortString
member as `int` (`0x6C6F560D` = the `0D 56 6F 6C` length+chars) because the
record member carries no `PrimitiveTypeId` — the navigation is correct,
only the auto-formatter guess is off. That is the §6.24-family
record-member-primitive-type binding, tracked separately; `type=shortstring`
is the workaround.

### 6.42 Pointer-to-record `var`-block LOCAL: GLOBAL-republished alias re-collides without the §6.41 discard — CLOSED (consumer-side)

> **Later finding.** `Computer` is declared `PComputer`; the walk now
> takes `TComputer` from that declaration (§4.17 consumer note "the
> first segment of a field chain") and looks into the by-name map only
> for a local whose type declaration cannot be located. The collision
> described here is what the raw number does when it is taken for a
> file-wide id.

[DPT.Debugger.Evaluate.pas `Evaluate`](DPT.Debugger.Evaluate.pas)
(dotted-walk first-hop priming). Surfaced by the realtest on
`C:\MSE-26.05-Mongo\TFW\TFW.exe`: `CComputerDict.DataLoad` has the local
`Computer: PComputer` (`PComputer = ^TComputer`), and **even the first
hop** `evaluate Computer.Name` / `Computer.OS` returned `Could not
navigate`, although the §6.41 `T<localName>` bridge should bind
`Computer → TComputer` exactly as it binds `KonsMis → TKonsMis`.

**Mechanism (confirmed via `TestComputerLocalRecordBridgePreconditions`).**
The §6.41 closure applied its "does the resolved record declare the
accessed field?" discard guard only to the **`FirstLocalTypeIdx`**
resolution. But the dotted-walk recovery has a *second* registry
resolution right after it: a `$20` stack-local is also republished into
the global map (§4.4), so the recovery calls
`FindGlobalTypeIdx(Segments[0]) → FindClassIdxByRsmTypeId(...)`. For
`Computer` this returns a **non-zero** id (`$F822`) that
`FindClassIdxByRsmTypeId` maps to the unrelated record `TKlkKons` (which
declares neither `OS` nor `Name`) — a §6.18-style alias collision, but on
the GLOBAL id rather than the local one. With no discard guard there, the
colliding record (`GStructIdx ≥ 0`) **pre-empted both** the
`FindBestRecordForGlobalAndField` proximity/`T<global>` recovery (which
resolves the correct `TComputer`) AND the §6.41 `T<localName>` bridge
(both gated on `GStructIdx < 0`), so the walk primed `TKlkKons` and every
field hop failed. `KonsMis` escaped the bug only by luck: its
republished id resolves to nothing (`-1`), so its recovery proceeded.

**Closure.** Re-apply the §6.41 discard to the global-resolved alias: a
record alias that does not declare `Segments[1]` is dropped
(`GStructIdx := -1`) so the recoveries run. Verified live:
`evaluate Computer.Name (shortstring)` → `NB0374`,
`evaluate Computer.OS.MajorVersion (int)` → `10`,
`evaluate Computer.CPU.Name (shortstring)` → the CPU model — all
previously `Could not navigate`. Pinned (reader-level preconditions) by
[`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestComputerLocalRecordBridgePreconditions`](../Test/Test.DPT.Rsm.Taifun.pas).

### 6.43 Nested-record member re-prime fails on ambiguous leaf names — CLOSED (consumer-side `T<outerStem><member>` convention)

[DPT.Debugger.Evaluate.pas `Evaluate`](DPT.Debugger.Evaluate.pas)
(dotted-walk §6.36 nested-record bridge). After §6.42 unblocked the first
hop, `evaluate Computer.OS.Name` (`type=shortstring`) **still** returned
`Could not navigate` while `evaluate Computer.OS.MajorVersion` succeeded —
two leaves of the *same* `TComputerOS` sub-record, differing only in the
leaf name.

**Mechanism (confirmed via the same pin's §6.43 assertions).** A
record-typed member of a record (`TComputer.OS : TComputerOS`) carries
`TypeIdx = 0` (§4.14 record-field-id-is-zero), and its only other type id
(`PrimitiveTypeId = $C94E`) keys **neither** the registry
(`FindClassIdxByRsmTypeId = -1`) **nor** a struct file-offset
(`FindStructByTypeIdx = -1`) — the §4.2 design-limit family. So the
nested re-prime cannot resolve the sub-record by id and falls to the
§6.36 `FindRecordBySizeAndMemberName(Member.Size, Segments[I+1])` bridge,
which disambiguates same-size records **by the next segment's field
name**. That is unique for a rare leaf (`MajorVersion` → `TComputerOS`)
but **ambiguous for a common one** — 321 TFW records declare `Name`, so
`FindRecordBySizeAndMemberName(314, 'Name') = -1`, the re-prime fails, and
the leaf can't be reached. (`Computer.CPU.Name` worked only because CPU's
size+`Name` happened to be unique; `Computer.GPU.Name` failed for the
same reason as OS.)

**Closure.** When the size+next-field bridge is ambiguous (`-1`),
disambiguate by the nested-record NAME convention: a member `<M>` on
record `T<Stem>` whose type is the sibling record `T<Stem><M>`
(`TComputer.OS : TComputerOS`, `.CPU : TComputerCPU`, `.GPU :
TComputerGPU`). Strictly guarded — the outer name must start with `T`,
and the candidate must be a discovered `skRecord` whose layout extent
fits the member's parent slot (the same `<8`-byte alignment tolerance
`FindRecordBySizeAndMemberName` uses) AND declares the next segment — so a
convention miss can never mis-prime. Verified live:
`evaluate Computer.OS.Name` → **`Windows 11`**,
`Computer.GPU.Name` → `Intel(R) UHD Graphics`,
`Computer.OS.BuildNumber` → `26200`, plus `DB`/`Memory`/`CPU` leaves —
all cross-checked against `read_memory`. **Residual:** bare
`evaluate Computer.OS.Name` (no `type=`) still fails because the record
member carries no `PrimitiveTypeId` for the auto-formatter — the same
§6.24-family record-member-primitive-type-binding residual noted under
§6.41; `type=shortstring` is the workaround. Pinned by the §6.43
assertions in
[`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestComputerLocalRecordBridgePreconditions`](../Test/Test.DPT.Rsm.Taifun.pas).

### 6.44 Nested SHARED-record member unreachable by `T<outerStem><member>` — CLOSED (consumer-side `T<member>` convention)

[DPT.Debugger.Evaluate.pas `Evaluate`](DPT.Debugger.Evaluate.pas)
(dotted-walk §6.36 nested-record bridge). The §6.43 convention closes the
case where a nested sub-record is *namespaced under its owner*
(`TComputer.OS : TComputerOS`). But a record just as often embeds a
**shared** record whose name is **not** built from the owner — the
canonical case is a record header: `TUser.RecHeader : TRecHeader`,
`TUser.RecChanges : TRecChanges` (the same `TRecHeader` is reused by
`TComputer`, `TKonsMis`, hundreds of records). Surfaced by the realtest:
`evaluate User.RecHeader.Version` (`User: PUser`, BP
`Base.User.Dict:488`) returned `Could not navigate`, even though every
direct `User.<field>` resolved (§6.42 first hop) and the ground-truth
`Version` (`0x018D7DD0`) sat at the record base.

**Mechanism.** Same root as §6.43 — `RecHeader` carries `TypeIdx = 0`
(§4.14) and an unresolvable type id, so the nested re-prime falls to the
§6.36 size+next-field bridge, which is ambiguous for the common leaf
`Version`. The §6.43 `T<outerStem><member>` candidate misses too:
`'T' + 'User' + 'RecHeader' = 'TUserRecHeader'` does **not** exist
(the type is the shared `TRecHeader`, not a `TUser`-namespaced sibling).

**Closure.** Add a SECOND name-convention candidate to the same bridge:
`T<member>` — a member `<M>` whose type is the record `T<M>`
(`RecHeader → TRecHeader`, `RecChanges → TRecChanges`), the same `T<X>`
family as §6.19/§6.41 applied to a nested member. Both candidates are
tried in order of specificity (`T<outerStem><member>` first, so a
namespaced sub-record still wins when both resolve), each under the
identical guard: a discovered `skRecord` whose layout extent fits the
member's parent slot (`<8`-byte alignment tolerance) AND declares the
next segment — so a convention miss can never mis-prime. Verified live:
`evaluate User.RecHeader.Version (int)` → **`26050000 (0x018D7DD0)`**,
byte-matching `read_memory` at the record base. Reproduced and pinned in
the controlled fixture (a SHARED-header record reached by `T<member>`,
with a same-extent decoy that also declares `Version` to force the
size+name bridge ambiguous, in its OWN compiland so the §6.37
getter-name proximity window stays stable) by
[`Test.DPT.MCP.Server.TMcpServerTests.TestMcpEvaluateSharedHeaderRecordViaTMemberConvention`](../Test/Test.DPT.MCP.Server.pas)
(RED before this change with the exact `Could not navigate` string, GREEN
after). The §6.43 residual applies unchanged: bare `evaluate` (no
`type=`) of a record member still hits the §6.24-family auto-formatter
gap; `type=int` is the workaround.

### 6.45 "The `.rsm` cannot carry the cross-unit member→type edge" — REFUTED; the edge is the type number of the field record

This entry claimed, after several rounds on TFW, that a `$2C` field
record does not say which record a field of a cross-unit record type
is, that the edge lives only in TD32, and that the `T<X>` name
conventions of §6.36 / §6.41 / §6.43 / §6.44 were the ceiling of what
the `.rsm` allows. It is wrong. The edge is in the field record; §4.9
("Typing the member") describes it:

* The "field id" at `After+3..+4` is the **type number** of the field
  as a varint, counted through the types of the record's unit: first
  the unit's import list in order, then its own types (§4.17, §4.20).
* For a type of the same compilation unit that number happens to be the
  one its `$2A` entry carries, which is why the old lookup worked there
  (`TWithHeader.WhdrHeader`). For an imported type it is the position in
  the import list — "a parent-relative positional value" was the right
  observation and the wrong conclusion. `TRecHeader` has another number
  in every unit that imports it (`$2A` for `TComputer.RecHeader`, `$3C`
  for `TUser.RecHeader`) because each unit has its own import list.
* "There is no per-unit numeric id and no import-by-id table": the
  import list (`$64` / `$66` / `$67`) **is** that table; an import's id
  is its position. `ResolveTypeDefinition` follows the number to the
  declaring unit and the name there.

`TRsmReader.FieldRecordType` does this for every field record, and the
struct of that name inside the declaring unit's byte range becomes
`Member.TypeIdx`. Measured against TD32 as the reference (every field
TD32 types with a class or record whose name is unique in the file):

| File | compared | same struct | other struct | untyped | member not listed | struct not listed |
|------|----------|-------------|--------------|---------|-------------------|-------------------|
| DebugTarget Win32 (same build) | 415 | 414 | 0 | 0 | 0 | 1 |
| TFW (`.rsm` of June, `.tds` of October) | 11,097 | 10,059 | 1 | 5 | 147 | 885 |

The comparison matches instances of generic types as well: TD32 names
one `%Name__N$args%` with mangled arguments, the `.rsm`
`Name<Unit.Arg,…>`, and the test helper brings both to one form
(`CompareFieldStructTypes`). Before it did, the rows read 406 / 405 and
7,483 / 7,149, with no field typed with another struct.

The one field of TFW with another struct is a difference between the
two builds, not of the readers: TD32 names
`Nullable<…TAccountBookingCache>` for
`TCorrectionWizardForm.FGivenAccountBooking`, a type the `.rsm` of June
does not contain anywhere; the reader's `CAccountBooking` is what that
build declares. The one struct of the fixture the comparison does not
find is a difference of spelling in the test helper (TD32
`System_@SYSTEM_LOGICAL_PROCESSOR_INFORMATION`). TFW's untyped fields
are `TOFNotifyEx.hdr`, `sockaddr_in6_union.sin6_scope_struct`, two of
`Vcl.Imaging.GIFImg` and one `Current` of an iterator over a `TPair`.
Its unlisted structs are records the reader does not list
(`Winapi.UIAutomation.UIAutomationPropertyInfo`) and instances whose
arguments the helper does not bring to the `.rsm` form (`HWND__`,
`AnsiStringT`, a method pointer inside a `TPair`); which is which is
not counted. 12,501 further fields were left out because the struct's
name is not unique in TD32.

Pins: `Test.DPT.Td32.Reader.RsmFieldStructTypesAgreeWithTd32OnTheFixture`
(none other, none untyped), `Td32AndRsmResolveCrossUnitMemberTypeEdge`
(the three named edges, now resolved by both readers),
`Test.DPT.Rsm.Taifun.TestTfwFieldTypesAgreeWithTd32`
(`TComputer.OS → TComputerOS`, `TUser.RecHeader → TRecHeader` on the
`.rsm` alone; the whole-file comparison runs when a `TFW.tds` lies next
to the fixture files, which is not the case in the repository's test
data).

**What stays.** TD32 is still the preferred reader of the dotted walk
when the binary has it (§6.46): it also types scalars, and it does not
depend on the struct discovery. The name conventions remain in the
evaluator as the path for members that stayed untyped; whether any
field of the test corpora still reaches them has not been counted.

### 6.46 TD32 wired in as the PREFERRED dotted-walk reader, `.rsm` the fallback — CLOSED (consumer-side)

[DPT.Debugger.Evaluate.pas `Evaluate` / `TryTd32DottedWalk`](DPT.Debugger.Evaluate.pas),
[DPT.Debugger.pas](DPT.Debugger.pas) (reader load + seam),
[DPT.Debugger.Types.pas](DPT.Debugger.Types.pas) (`IEvalProcessAccess`),
[DPT.Td32.Reader.pas](DPT.Td32.Reader.pas) (LF_POINTER decode). Closes the
§6.45 follow-up.

**Design decision — selection, not a unified interface.** Two shapes were
weighed (per the task brief): (1) a common `IDebugSymbolReader` implemented
by both readers, or (2) selection — prefer TD32 when present, else RSM.
**Option 2 was chosen** and implemented as a *separate, short, authoritative*
TD32 dotted-walk (`TryTd32DottedWalk`) that runs FIRST; the existing RSM walk
is left **byte-for-byte unchanged** and runs only when TD32 is absent or
declines. Option 1 was rejected: the evaluator calls many RSM-only services
(`FindGlobalTypeIdx`, `FindClassIdxByRsmTypeId`,
`FindBestRecordForGlobalAndField`, the §6.36/§6.41/§6.43/§6.44 conventions,
enum/property resolution) that are *meaningless* for TD32, and the two
readers' member records differ (RSM `TRsmClassMember` carries
`Size`/`PrimitiveTypeId`/`PointerTargetTypeIdx` and class offsets that
already include the VMT slot; TD32 `TTd32ClassMember` carries only
`Name`/`Offset`/`TypeIdx` with *logical* class offsets). A "common core"
would not let the existing heuristic walk run on TD32 unchanged — so the
abstraction does not fit, and the brief's "RSM keeps the heuristic" rules it
out. The **key simplification** the brief flagged holds: with TD32's real
type-indices the entire §6.36 size-bridge + §6.42/§6.43/§6.44 convention
apparatus is UNNECESSARY — the TD32 branch is a direct
`FindStructByTypeIdx(Member.TypeIdx)` walk.

**Reader selection (host).** `TDebugger.LoadDebugInfoFromExe` additively calls
`LoadTd32IfAvailable`: it loads `ChangeFileExt(exe, '.tds')` (dcc32 `-VT`,
preferred) or, absent that, embedded TD32 in the EXE (`-V`); the reader is
kept only when it parsed a non-empty member→type graph (`Classes.Count > 0`),
else freed so `Td32Reader = nil` signals "RSM-only". A parse/IO failure is
swallowed — TD32 is an accelerator, never a requirement. The `.rsm` and
`.tds` coexist; **locals/frames stay RSM-driven** (`GetLocals` /
`GetLocalAddress` / proc resolution are unchanged), so the §6.39 `.map`
SegmentOffset-drift correction and the §6.30/§6.35/§6.40 frame logic are
untouched. Only the member→type *navigation* is TD32's. `TTd32StructKind`'s
constants were renamed `skClass/skRecord → tkClass/tkRecord` so a consumer
unit can `uses` both readers without the bare enum identifiers colliding with
RSM's `TRsmStructKind`.

**The pointer-to-record first hop needed a new decode.** The live evaluator
starts the walk from a LOCAL, and the canonical case is `Computer: PComputer`
(`= ^TComputer`) — a pointer to a record. The reader's struct graph (proven
in §6.45) starts from a struct *by name*; to bind the local's declared type
(the `PComputer` pointer) to `TComputer` convention-free, `DPT.Td32.Reader`
gained **LF_POINTER decoding** (`FPointerTargets` + `TryGetPointerTarget`).
Because the Borland TD32 pointer record's attribute-field width is
version-specific, the underlying type-index is recovered by scanning the
record body for the first plausible large in-range type-index (the
ptrtype/ptrmode/flags are all small) — a mis-pick fails safe because the
caller validates the target via `FindStructByTypeIdx` and declines on a
non-struct. The walk's first hop then derefs the slot and continues
record-hop. `TryGetTd32FrameLocalTypeIdx` (host) resolves the local's TD32
type via the `.tds`'s own GPROC32/BPREL stream (its SegmentOffset is the
direct, drift-free RVA, so no `.map` correction is needed).

**Hop semantics — pure inline-record scope.** Record members carry absolute
offsets (no VMT slot), so each hop is just `base + Member.Offset`: an
inline-record field's address IS the nested record's base; a pointer-to-record
field (`FAd: PAd`) is `TryGetPointerTarget`-resolved and dereffed. The walk
DECLINES (→ RSM) the moment any hop would touch a CLASS instance — a class
root (`Self`, a register-passed object), or a class-typed field — because the
mature RSM walk already owns the VMT-offset/spill-home/register/inheritance
machinery (§6.30/§6.35/§6.40) this short path does not duplicate. (An early
cut that DID walk class hops via TD32 regressed nine DebugTarget MCP tests —
DebugTarget is built `-V`, so its embedded TD32 activated the walk — which is
how the scope was pinned down.) The terminal field's address feeds the
existing formatter pipeline;
an empty `type=` is auto-detected from the TD32 terminal type
(`Td32TerminalFormatterName`: struct → `object`/`record`; CodeView scalar
primitive → `int`/`int64`/`single`/`double`/`extended`/`bool`; for scalar
integer and boolean CodeView primitives `TryTd32DottedWalk` takes width
and signedness from the type index rather than the gap to the next
member's offset, sign-extending `ShortInt`/`SmallInt` so alignment
padding behind a narrow field is not read as part of the value). A
string/array terminal (e.g. `TComputerOS.Name : S_40 = String[40]`, CodeView
type `$55385`) is not a scalar primitive, so bare auto-detect falls through to
`type=shortstring` exactly like the §6.43/§6.44 residual — the *navigation* is
still fully convention-free.

**Proven (reader-level, real `TFW.tds`, 357 MB, ~1 s load, 62 582 structs).**
`Test.DPT.Td32.Tfw` (a test unit that is no longer in the repository; the
TFW comparison of the two readers is now
`Test.DPT.Rsm.Taifun.TestTfwFieldTypesAgreeWithTd32`, and the `.rsm`
reader types `TComputer.OS` as well, §6.45): the pointer-to-record
local `Computer: PComputer ($CB834)` decodes to `TComputer` convention-free;
`TComputer.OS → TComputerOS`, `TUser.RecHeader → TRecHeader`,
`TComputerOS.MajorVersion` carries CodeView scalar id `$75` (`T_UINT4` →
`int`); the same build's `.rsm` returns `TComputer.OS` `TypeIdx = 0` (head to
head). This reader-level proof on the real build is the authoritative
evidence the walk resolves the exact LIVE edge convention-free.

**Wired + no regression.** The full unit + reader suites pass on both
platforms (Win32 210/210, Win64 245/245, 0 failures): the TD32 walk is spliced
into the live evaluate path ahead of the RSM walk with no regression, because
the pure-record scope leaves every class / `Self` / register / spill-home /
enum chain to RSM (an early cut that walked those via TD32 regressed nine
DebugTarget MCP tests — DebugTarget is built `-V`, so its embedded TD32
activated the walk; the scope gate is what fixed them).

**Live end-to-end — CONFIRMED.** Against the real **Win32** `TFW.exe` (the
357 MB `.tds` beside it) under the rebuilt `DPT.exe`, BP
`Base.Computer.Dict:320`/`:322` in `CComputerDict.DataLoad` (local
`Computer: PComputer`, hit during the `Dict` init phase — no FitNesse workload
needed once the Mongo backend is up):
* `evaluate Computer.OS.Name` (`type=shortstring`) → **`Windows 11`**
* `evaluate Computer.OS.MajorVersion` **bare** → auto-typed `int` → **`10`**
  (the `$75`/`T_UINT4` terminal map)
* `evaluate Computer.RecHeader.Version` → **`26050000` (`0x018D7DD0`)** — the
  cross-unit SHARED `TComputer.RecHeader → TRecHeader` (§6.44's edge).

All three are pure-record cross-unit chains the `.rsm` types as
`TComputer.OS TypeIdx = 0`; here they resolve through the `.tds` graph (with a
`.tds` present the TD32 walk runs first and succeeds, so the RSM `T<X>`
conventions are never reached). Byte cross-checked via `read_memory` at the
live `TComputer` base `0xE8437420`: `RecHeader.Version` = `D0 7D 8D 01`
(offset 0); `OS.Name` = `0A 'Windows 11'`; `OS.MajorVersion` = `0A 00 00 00`
(offset 41 in `TComputerOS`) — every evaluator value byte-matches memory. The
record offsets are absolute (TFW is Win32, so pointer reads are 4-byte; the
pure-record scope never needs the VMT-slot adjust).

### 6.47 Whole-name record/reference LOCAL mis-typed as an enum via a truncated-id collision — CLOSED (consumer-side)

[DPT.Debugger.Evaluate.pas `Evaluate` / `AutoDetectFormatterName`](DPT.Debugger.Evaluate.pas).
A bare `evaluate G`, where `G` is a `TGUID` stack local (an RTL packed
record), returned `enum: <unknown> (16)` against the user's `Test.Tfw.exe`.
Root cause is a §6.36-family collision consumed by the auto-detect path, NOT
a new encoding gap:

* A whole-name local is typed from `Locals[I].TypeIdx` (the RSM compact
  stack-local form, which per §6.36 stores only the **LOW byte** of the
  2-byte type id). For `G` that truncated id is `$0E`.
* `AutoDetectFormatterName` Path 3 runs `EnumLookup(MatchedLocalTypeIdx)`
  **before** the record-terminal fallback. `IsEnumTypeId($0E)` is **True** —
  `$0E` numerically collides with a small enum-secondary id `$000E` — so the
  whole-name local is classified `'enum'`, `LastEnumTypeId := $0E`, and
  `FormatEnum` reads ordinal `16` (the GUID's first byte `0x10`), finds no
  constant, and emits the confidently-wrong `<unknown> (16)`.
* The truncated id resolves to **no** record/class (`FindClassIdxByRsmTypeId($0E) < 0`
  and `FindStructByTypeIdx($0E) < 0`), so a reader-side "prefer the record
  over the enum" fix is impossible — the `.rsm` simply cannot recover that
  `G` is a `TGUID` from `$0E` alone (only TD32 carries the full id, and the
  whole-name-local path is RSM-only; TD32 is consulted only on the dotted
  walk, §6.46).

**Fix (consumer-side, value-corroboration).** After `AutoDetectFormatterName`
returns `'enum'` for a whole-name **local** whose matched id is the compact
truncated form (`< $100`) and resolves to no registry class/record, the
classification is trusted only when the live value actually resolves to one of
that enum's constants (the same width-probe `FormatEnum` uses). For a genuine
enum local the ordinal resolves and `'enum'` stands; for the `$0E`/`$000E`
collision it doesn't, so `AType` is cleared and the record-terminal / hint
fallbacks run instead of the bogus enum. The guard is surgical: it never fires
for 2-byte enum local ids (`>= $100`) and never for ids that DO resolve to a
record, so legitimate enum locals are unaffected. Pinned by the reader-level
invariant `TestGuidLocalNotEnum32/64` (`Test.DPT.Rsm.LocalsReader.pas`,
DebugTarget's `GuidLocalProbe`) which guards the common path where a TGUID
local's id is NOT an enum id. The collision itself is binary-specific — the
`$0E`/`$000E` clash observed in `Test.Tfw.exe` — so it has no portable fixture
(the three facts above: truncated id `< $100`, `IsEnumTypeId` True, and no
record/class resolution were confirmed live against that binary and via the
`get_locals`/`evaluate` chain).

**Companion: a `guid` formatter.** With the bogus enum gone, a bare
`evaluate G` correctly declines (the `.rsm` cannot type a TGUID local), so an
explicit `type=guid` is the way to read the value. `FormatGuid`
([DPT.Debugger.pas](DPT.Debugger.pas)) reads the full 16 bytes at the resolved
address (the uniform 8-byte RawBytes slot is too short for a TGUID) and emits
the canonical `{4F9A2C10-1111-2222-3333-444455556666}` brace form. Pinned live
by `TestMcpEvaluateGuidLocalWithGuidType` (`Test.DPT.MCP.Server.pas`, BP at
`GuidLocalProbe`).

**Auto-detect via TD32.** A bare `evaluate G` (no `type=`) now auto-types
correctly too. The whole-name-local path is RSM-only no longer: when a `.tds` /
embedded TD32 is loaded it is consulted FIRST for the local's real type (the
authoritative reader, §6.46), since the RSM compact stack-local id is the
§6.36-truncated low byte that cannot recover the TGUID type. `FHost.TryGetTd32FrameLocalTypeIdx`
resolves the local's TD32 type-index and `Td32TerminalFormatterName` maps it to
a formatter; `TGUID` (a record) is special-cased to `'guid'` so the value is
formatted rather than surfaced as the generic `record` hint. The TD32 result is
adopted only when it yields a formatter this evaluator can apply — TD32 doesn't
decode enums / strings / sets (it returns `''` for those) and `'record'` is not
a registered formatter, so every other shape falls through to the unchanged RSM
auto-detect. Pinned by `TestMcpEvaluateGuidLocalAutoDetectedViaTd32`
(`Test.DPT.MCP.Server.pas`, gated on the DebugTarget `.tds`). When no TD32 is
present the value-corroboration guard above still removes the bogus enum and the
hint fallback fires.

**Later change.** The value-corroboration guard is removed together
with the file-wide enum lookup it guarded (§4.20). `'enum'` is now only
chosen by the tables of the local's unit, which answer `eaNotEnum` for a
`TGUID` local, and the local's type number is read as the varint it is
(§4.2), not as a truncated id — the collision cannot arise.
`TestGuidLocalNotEnum32/64` still pins the outcome.

### 6.49 Proc code size is in the record but extents are still estimated (`unused`)

[DPT.Rsm.Scanner.pas `DecodeProcAddrPayload` / `RecomputeProcSizes`](DPT.Rsm.Scanner.pas)
— the varint behind the address slot is the routine's code size (§4.1:
86 for Win64 `I21Depth`, 79 for Win32 `TI21Derived.SetBounds`; two
samples checked against the code bytes, not a corpus run).
`RecomputeProcSizes` ignores it and sets each proc's `Size` to the
distance to the next recorded start, capped at `$4000`. So an extent
reaches across any routine the scanner has no record of, and
`FindProcContaining` answers with the neighbour. The consumer catches
that by comparing start addresses with the .map
(`TDebugger.MapCorrectedProcIdx`, §4.1 consumer notes) — without a .map
it is not caught. Using the real size would make the lookup exact; it
needs a corpus check of the size varint first (TFW, Test.Lib) and a look
at the `$4000` cap's other users.

### 6.50 Undecoded proc-record surroundings: signature tail, scope trailer, names over 255 characters (`GAP`)

[DPT.Rsm.Scanner.pas `HandleProcRecord`](DPT.Rsm.Scanner.pas) advances
`P` only past the payload **header position** (`P := PayloadOff`); the
rest of the payload is walked byte by byte. Three pieces around a proc
record are not consumed:

* the **signature tail** behind the code size (§4.1 — lead byte,
  attributes, result type, owner class, optional `$9E` / `$B6` items;
  read off about a dozen records, not decoded as a contract);
* the **scope trailer** behind `$63` (§4.10);
* whatever the linker writes for a routine whose qualified name exceeds
  **255 characters** (long generic instantiations) — no sample of a proc
  record. An import entry with such a name exists and writes it as
  `$FF <length: u32>` (§4.17 "Type index"); the proc record very likely
  does the same.

All three are arbitrary bytes to the dispatcher. The payload-header
anchor (§4.1) makes a `$28` among them harmless as a *phantom*, and
`FScanSeenLocalSinceProc` guards `$63`; what remains possible is a byte
run that passes another handler's shape check. Decoding the tail and the
trailer so that `P` can skip them would close that for good.

### 6.51 Win64 proc header flags `$40` / `$60` / `$C0` / `$E0` (`UNCERTAIN`)

[DPT.Rsm.Scanner.pas `DecodeProcAddrPayload`](DPT.Rsm.Scanner.pas) — the
Win64 fixture has proc headers that never occur on Win32: `$60` (66
records) and `$E0` (29) carry a normal address slot — all 95 match the
.map (e.g. `StringListCompareStrings`, `ThreadProc`, `ModuleUnload`,
`TStrings.ReadData`) — while `$40` (10) and `$C0` (28) have a slot that
holds 0 (`DefaultAllocMem`, `@CloseFile`, `DoExitProc`, `VclInit`,
`SameStr`, `SameText`). The decoder treats bit `$40` as "has a slot"
like `$20`, which fits both groups, but what the bit says about the
routine (assembler / unwind-info related? linked out?) is not known, and
neither is why the nested form `$41` has `$40` without `$20` on both
platforms.

### 6.52 Step-over single-steps the callee when all four debug registers are taken (`UNCERTAIN`)

[DPT.Debugger.pas `HandleException`, `HasFreeBreakpointSlot`](DPT.Debugger.pas)
— a stepped-over call is run to its return through a temporary hardware
breakpoint on the return address. With four user breakpoints set there
is no register left, and the callee is single-stepped until control is
back at the return address with the call's stack slot popped. Correct
(pinned by
`Test.DPT.Issue21.TestStepOverWithAllBreakpointSlotsTaken32/64`), but a
callee that runs millions of instructions makes that step take
correspondingly long. A breakpoint on a line of a generic method takes
one register per instance (§4.21), so all four are taken sooner. A
software breakpoint (`$CC`) at the return
address — the mechanism the §6.37 call injection already has a
trampoline for — would remove the limit.

### 6.53 Stack walk and parameter homes inside a prologue (`GAP`)

[DPT.Debugger.pas `GetStackTrace`, `GetLocals`](DPT.Debugger.pas) —
both assume the frame is set up. At a routine's first instruction (where
`step_into` stops) the frame pointer is still the caller's: the EBP /
RBP chain then skips the calling frame, so the trace is one frame short
and exactly as deep as in the caller, and the parameter home slots have
not been written yet, so register parameters read garbage until the
prologue has run. The step-over fix does not depend on the depth at
that point any more (it recognises the CALL instruction), but
`get_stack_trace` and `get_locals` directly after a `step_into` are
affected on both platforms. Fix sketch: when the PC is inside the
decoded prologue, take the return address from `[SP + 8 * pushes done
(+ N)]` and the parameters from the live registers.

### 6.54 `$23` result records have no handler (`GAP`)

[DPT.Rsm.Scanner.pas `ScanSymbolStream`](DPT.Rsm.Scanner.pas) dispatches
`$20`, `$21` and `$22`; a function that returns its result through a
hidden pointer (records, strings, …) describes it with a fourth
sub-record tag, `$23`, with the common body (§4.2 "Sub-record grammar")
and standing behind the declared parameters. Its location is where the
hidden pointer is: on Win64 its argument slot (`Result 66 00 00 35 03
20`, +16 in `SrLabel`; +24 behind `Self` in `TSrShape.LabelOf`) or the
register the optimiser keeps it in (`Result 16 00 00 35 03 06`, RBX, in
`SrOptLabel`), on Win32 the slot the prologue spills it to (−12 in
`SrLabel`). The bytes are walked singly, so `Result` is missing from
`get_locals` for such a function, and a `$23` record is also not what
the `FScanSeenLocalSinceProc` guard waits for. The positions of the
declared parameters no longer depend on it (§4.2 "Win64: the record
names the argument slot"). A handler is one call of `ReadSubRecord`;
what it needs is the consumer side: the slot holds a pointer to the
result, not the value.

### 6.56 Undecoded items around parameter records and in import blocks (`GAP`)

Walked or skipped, never interpreted:

* `$9A <varint> <varint>` behind a routine's last sub-record — one per
  default-valued parameter (§4.2). The scanner walks the bytes singly.
* In an import block (§4.17 "Type index"): the varint behind the name of
  a `$6E` alias entry, the `$9F <token>` entries, the `$9C … $FF`
  directive / source-text items, the segment header's varint (`00` or
  `01 02`), and the DLL-import segments (`$68` / `$6F`, entries `$67` and
  `$B0`).
* `HandleUnitUseIntroRecord` still ends a segment at the first `$6E` /
  `$9F` / `$9C` entry and does not open `$65` segments, so
  `UnitUseSegments` (and `UnitsImporting` / `UnitsDeclaringType`) see
  only the entries in front of them. The type-index walk
  (`CollectTypeImports`) is complete; the two could share one walker.

### 6.57 Stack parameters and parameter homes the frame logic does not reach (`GAP`)

[DPT.Debugger.pas `TryGetStackParamBase`, `GetLocals`](DPT.Debugger.pas):

* **Win32 routine without an EBP frame** that has stack-passed
  parameters: declined (no value). The saved-frame-pointer slot would
  have to be derived from the prologue's pushes and allocation. No
  compiled Pascal routine of that kind was found — `{$STACKFRAMES OFF}
  {$OPTIMIZATION ON}` still produced a frame for `I21OptimizedSum`;
  assembler routines are the likely case.
* **Win64 routine without `push rbp`** (leaf routines): no anchor, so
  neither a stack-passed parameter nor a floating-point parameter's home
  slot is read.

(Closed here: the Win64 floating-point parameter is read from the home
slot its record names, and a hidden result pointer or parent frame no
longer shifts the positions of the declared parameters — §4.2 "Win64:
the record names the argument slot".)

### 6.58 Type index: what the consumers do not use yet (`UNCERTAIN`)

[DPT.Rsm.Reader.pas `DescribeUnitType`, `FindUnitVariable`](DPT.Rsm.Reader.pas),
[DPT.Debugger.Evaluate.pas `Evaluate`, `AutoDetectFormatterName`](DPT.Debugger.Evaluate.pas)
— the per-unit index (§4.17 "Type index", §4.20) decides the formatter
of a built-in type, "is it an enumeration", the record or class a
variable is declared as, and — with the list of §4.4 — which variable a
name means. Still on the old footing:

* **The file-wide routes are still there.** `FindClassIdxByRsmTypeId`
  on the raw number, the by-name maps (`GlobalByName`, §4.4),
  `FindBestRecordForGlobalAndField`, the `T<localName>` bridge and the
  unique-field-name rule run for a first segment whose declaration is
  not located, or is located but names no struct the reader discovered
  (e.g. a second struct sharing a bare name across units, §6.67; a
  pointer to something that is no discovered record). In TFW Win32 the
  declaration of every one of 17,283 unit-level variables and 1,986,022
  parameters and locals is located (0 not located, 0 unresolved), and
  generic instances resolve through `FindStructByTypeNumber` /
  `FindInstanceStruct` (§4.21); how often the remaining no-struct case
  occurs, and whether any expression still needs one of these routes, is
  not counted. The frame locals are published into the by-name maps only
  for them.
* **Fields** use the index for all three decisions: enumeration, class
  or record (`Member.TypeIdx` / `PointerTargetTypeIdx`, set by the
  linker from the declaration the index leads to, §4.9) and the
  formatter of a built-in type by its name. `PrimitiveTypeId` and the
  fixed table `FPrimitiveTypeFormatters` are consulted only for a field
  whose index could not be resolved to a name. A member no `$2C` record
  was matched to has no `UnitTypeIdx` and nothing to go by (§6.67). The
  class hop of a field chain still goes by the live VMT alone; the
  declared class of the field is not compared with it.
* A **pointer type** leads to the record its definition names
  (§4.21). The first-hop recoveries that guessed a record from the name
  of the variable or of its type are still in the evaluator behind it
  (§6.78).
* A name that is **a typed constant local to another routine** of the
  paused routine's unit is shown (the first one of that name) although
  the source could not name it there; two routines with a constant of
  one name cannot be told apart from a third (§4.4 "Which variable a
  name means").

### 6.59 TD32 does not type every whole-name local (`UNCERTAIN`)

[DPT.Debugger.pas `TryGetTd32FrameLocalTypeIdx`](DPT.Debugger.pas),
[DPT.Debugger.Evaluate.pas `Td32TerminalFormatterName`](DPT.Debugger.Evaluate.pas)
— observed on the fixture with embedded TD32: `evaluate LI21Run` (the
inline for-loop variable of `TI21Window.Arrange`) was not typed through
TD32 and fell to the RSM auto-detect, while the parameters of the same
routine and the block-scoped inline variables of `I21InlineTypes` were.
The cause is found and removed: the loop variable stands in the second
block record of the routine, and the reader lost every local behind the
first block (§4.23 "What the TD32 information says"). Not checked
again: whether `evaluate LI21Run` is now typed through TD32. What is
left of this entry: the TD32
path chooses `int` for `ShortInt` / `Word` / `Byte` without a width; the
evaluator now corrects that by the imported type's name when the `.rsm`
resolves it (§4.17 consumer note), and not otherwise.

### 6.60 Form bits `$002` and `$040` of the variable records (`UNCERTAIN`)

[DPT.Rsm.Model.pas `TRsmLocalForm`](DPT.Rsm.Model.pas),
[DPT.Rsm.Scanner.pas `IsStackPassedParam`](DPT.Rsm.Scanner.pas) — two
flags of the form field (§4.2 "Sub-record grammar") are not decoded:

* `$002` is set on nearly every record and clear on variables of a
  procedural type (`ThreadFunc`, `IOProc`, `ACallback`, `AEquals` — the
  forms with low nibble `4` / `0`). Nothing reads it.
* `$040` is set on the locals and the spilled register parameters of a
  routine (`$066` / `$062`) and clear on a Win32 parameter the caller
  pushed (`$026` / `$022`); `IsStackPassedParam` uses exactly that. But
  Win64 writes `$066` for a caller-pushed parameter too (`AHeight 66 00
  00 04 60`, +48), and a few Win32 parameters have `$062` with a
  **positive** offset (§6.61), so "the callee allocated the slot" is
  not the whole meaning.

Next step: tabulate both bits against the declaration (calling
convention, type kind, `const` / `var`) over the RTL records of
DebugTarget.rsm, where the source is at hand.

### 6.61 Variable locations the debugger does not reach or use (`GAP`)

[DPT.Rsm.Scanner.pas `HandleParamRecord`, `IsStackPassedParam`](DPT.Rsm.Scanner.pas),
[DPT.Debugger.pas `GetLocals`, `TryGetRecordRegister`](DPT.Debugger.pas)
— the records are read completely now; these are the places where the
location they give is not, or not correctly, turned into a value:

* **Win32 `$06x` parameter with a positive offset.** `Int(const X:
  Extended)` has `X` with form `$062` and offset +8 — an `Extended` is
  passed on the stack, yet the record has bit `$040`, so the scanner
  takes it for a register parameter (position 0) and every parameter
  behind it is one position late. `TGUID.&op_Inequality` has `Left` /
  `Right` with `$062` and offsets 0 / 4: homes of a frameless routine,
  counted from ESP. Telling the two apart needs the routine's frame
  kind, or the meaning of `$040` (§6.60).
* **Parameters without a location** (declarations of imported `stdcall`
  routines, assembler routines) are stored as register parameters and
  numbered by position, although the convention of an import puts them
  on the stack. The calling convention is not read from the proc record
  (§6.50).
* **The declared home of a spilled register parameter is not used on
  Win32**, and on Win64 only when the prologue scan finds no store
  (§4.2 consumer note). The prologue scan stays the primary source
  because it also yields the store width; using the record would remove
  the dependence on recognised prologue shapes.
* **A parameter declared in a scratch register that is not its inbound
  one** (the RTL has routines with `Dest` in RCX, `Source` in RDX and
  `MaxLen` moved to RAX) is read from the inbound register of its
  position. Only callee-saved registers are read from the declaration
  (`TryReadDeclaredParamRegister`), because at the routine's first
  instructions the parameter is not there yet (§6.53). No fixture
  routine could be made to produce the shape.
* **Registers without a mapping.** Win32 numbers 6 and 16 .. 21 occur
  and are not identified (the floating-point stack and EBP are the
  candidates); Win64 16 and above are XMM registers, which `TRegisters`
  does not carry. A local or parameter kept there has no value.

### 6.63 `$2A` registry entries have the variable-record head — the file-wide reader reads the link token as the id (`GAP`)

[DPT.Rsm.Scanner.pas `HandleTypeRegistryRecord`, `HandleUnitTypeEntry`](DPT.Rsm.Scanner.pas),
[DPT.Rsm.FormatALinker.pas `ScanTypeRegistry`](DPT.Rsm.FormatALinker.pas)
— §4.8 describes the entry as `<BodyFlag> 00 00 <primary-lo>
<primary-hi> <payload>` with a fixed 2-byte id. The head is the one of
§4.2 "Sub-record grammar":

```
$2A  <NL>  <Name>  <form>  <flags>  <third: $00 | $08>  [<token: 4 bytes> when form has $80]  <type number: varint>  [<location: varint>]  …
```

* `TInner 20 00 00 45 2E 07 96 DD 04` — form `$20`, number `45 2E`,
  location `07 96 DD 04` = `$4DD960`, the RTTI address §4.8 found behind
  the "wide body" (a 4-byte varint; the Win64 "21-bit packed form" is
  the 3-byte one). The "narrow body" `$00` is a record without a
  location.
* `Boolean A8 00 00 38 81 BC 62 02 07 00 01 04` — form `$A8`, **token
  `$62BC8138`**, number `02`, location `$401000`. The token is the one
  of `$66 'Boolean'` in every import segment (pinned by
  `TestUnitUseSegmentSystemIsDecoded`).
* TFW: `TFormMain A8 00 00 74 58 78 32 96 …` and `TFormAd A8 00 00 17 8B
  9F 0B 69 07 …` — the numbers `96` and `69 07` behind the tokens are
  the type numbers of `Self` in `TFormMain.Create` and `TFormAd.Create`.

`HandleUnitTypeEntry` reads the head this way and files the entry under
its unit (§4.20); every per-unit lookup goes through that table. The
**file-wide** reader is unchanged. The bit `$80` is set on 4,786 of
5,676 entries with a readable head in DebugTarget.rsm (Win32; forms
`88`, `80`, `A8`, `98`, `B8`) and on about 62,600 of 106,800 in TFW (the
"cross-unit RTL body shapes" of §4.8). For all of them the file-wide
reader's "primary id" is the first two bytes of the token. That is why
those ids work as file-wide identities at all — a token is the same
wherever the type is referenced — with 16 of its 32 bits, and why they
never matched the type number of a parameter (the "large-binary regime"
of the refuted §6.27, §4.2). For a type of a small unit the number has
one byte, and the reader takes the first location byte with it.

Not changed here: the registry ids feed the class and field linkage and
the file-wide enum tables (§4.8, §4.9, §5), which compare them across
units. Replacing them means moving those consumers to (unit, number) or
to the token — the class side of §6.58. The format fact is pinned by
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwSelfTypeIdxIsUnitTypeIndexOfItsClass`
(the `$2A` entries of `TFormMain` and `TFormAd` carry the numbers of
`Self` behind the token, and not each other's).

Open in the head itself:

* **Form bit `$40`** occurs only in Win64 files: 49 entries of
  DebugTarget.rsm (forms `E8`, `C8`, `60`, `40`) and 1,491 of TFW
  (`E8` 1,147, `C8` 179, `60` 132, `D8` 15, `40` 11, `F8` 4, `78` 3),
  none in the Win32 builds of either. In the fixture program it is on
  `TMixedRec`, `TWithHeader`, `TPrimitives` and `TPropRec` — records
  with managed fields, but `TPair` has a string field and not the bit —
  and in TFW also on enumerations (`TRttiParserType E8 00 00 16 83 05 D6
  7D 05`) and classes. It does not move token or number
  (`TestWin64FormBitKeepsEntryHead32/64`); what it says is unknown. The
  candidates to test are "the type has a Win64-only companion record"
  (unwind or exception data) and "the location is of another kind".
* Bits `$08` and `$10` — `18` is the form of a distinct type (`type
  Integer`), whose number is a `$6E` import (§4.20); beyond that not
  decoded. The low three bits are never set in a real entry, which
  `HandleUnitTypeEntry` uses to reject chance hits.
* What follows the location.

### 6.65 `$25` constants: kind `$02` and the item lists behind a constant (`GAP`)

[DPT.Rsm.Scanner.pas `HandleEnumConstantRecord`, `SkipMemberTrailer`](DPT.Rsm.Scanner.pas)
— the handler reads the constant up to its value (§4.6.1). Not read:

* **Kind `$02`.** One record of DebugTarget.rsm has it: `sLineBreak`
  (`… 02 1E E4 04 01 00 FF FF FF FF 02 00`). The kinds `$00` (ordinal) and
  `$06` / `$08` / `$0A` (sized data) cover everything else; `$02` looks
  like a string constant with a length and a reference count of -1, but
  one sample is no grammar.
* **`$9C` item lists behind an ordinal constant.** Only the member
  trailer of a constant declared inside a type is consumed. In the Win32
  fixture file the others are: `9C 13 CD 0D 08 08 00 00 00 FF` on 8,756
  constants (item `$13`, a symbol number, a size and a 32-bit value —
  the Winapi constants, so probably the record of a hint directive or of
  `$EXTERNALSYM`); `9C 01 <symbol> 02 <length> <text>` on 24 (the text
  of a `deprecated` directive); `9C 01 <symbol> 04 FF` on 21; `9C 08
  <symbol> <length> <text>` on 11. The dispatcher walks over them byte
  by byte, which costs time and is where a chance tag byte can start a
  false record.

The list grammar is the one of the field and method records (§4.9,
§4.16): `$9C`, items of the form `<kind> <symbol: varint> …`, `$FF`.
Next step: tabulate the item kinds with their lengths over all record
types and consume the list in one place.

### 6.67 Members without a field record of their struct (`UNCERTAIN`)

[DPT.Rsm.FormatALinker.pas `LinkFieldsFromFormatA`, `StampMemberUnitTypeIndex`](DPT.Rsm.FormatALinker.pas),
[DPT.Rsm.Reader.pas `FieldRecordOwner`](DPT.Rsm.Reader.pas),
[DPT.Rsm.StructDiscoverer.pas `Run`, `ScanFieldsBackwardFromClassName`](DPT.Rsm.StructDiscoverer.pas)
— a `$2C` field record names its struct by the owner number (§4.9). A
member gets its per-unit type index from the record whose owner resolves
to the struct the member is listed in. Where that stands
(`Test.DPT.Rsm.UnitEnums.AuditMemberTyping`; structs with at least one
member):

| File | structs | members | with type index | typed with a struct | structs without any index (members) |
|------|---------|---------|-----------------|---------------------|-------------------------------------|
| DebugTarget Win32 | 1,427 | 6,742 | 6,740 | 991 | 0 |
| DebugTarget Win64 | 1,443 | 6,948 | 6,946 | 1,023 | 0 |
| TFW Win32 | 37,094 | 221,741 | 218,374 | 71,697 | 268 (2,456) |
| TFW Win64 | 37,077 | 221,254 | 218,288 | 72,383 | 238 (2,060) |

What the structs without any index are:

| File | classes of captured variables (`…$ActRec`) | instances of generic types | neither |
|------|--------------------------------------------|----------------------------|---------|
| TFW Win32 | 0 | 154 | 114 |
| TFW Win64 | 0 | 144 | 94 |

Seven of TFW's are records, on either platform.

(Before the classes of captured variables were read, §4.22: TFW Win32
37,132 structs with 224,094 members, 214,188 of them with an index and
69,395 typed with a struct; 2,751 structs with 8,995 members had no
index, 2,484 of them such classes. TFW has fewer members now because
those classes lost the fields of their neighbours.)

(When this entry was opened: 136,922 of 157,874 TFW members with an
index, 2,555 typed with a struct. Before the registry entries of
generic instances were read — third head byte `$08`, §4.20 — TFW Win32
had 32,711 structs with 197,833 members, 150,983 of them with an index
and 51,548 typed with a struct; 12,730 structs with 46,624 members had
no index, 10,952 of them with a `<` in the name.)

Closed since: records with a message, attribute or further item in
their field record; one-character and long field names; struct names
over 40 characters; records with more than 32 fields; System types
whose registry name starts with `@` for `_`; records with the field
count 0, which were listed with the fields of the **next** record
(`_TP_WAIT` with `StackReserve`, `StackCommit`; in TFW 13,738 records,
§4.13); managed records, which were not listed (§4.12); structs
declared without type information of fields, which now take their
members from the field records (§4.9); **instances of generic types**,
which every unit that uses them registers as a type of its own under
`{Unit}Name<Arguments>` (§4.20, §4.21): their field records resolve
now, and an instance listed in another unit is taken from there
(`FindInstanceStruct`); **classes of captured variables**
(`…$ActRec`), whose field records begin with `$04` and which exist
several times under one name (§4.22).

Open, in the order of what they cost:

1. **Classes that list a neighbour's fields.** The fields of a class
   are still collected by a backward scan over a window (§4.14, §6.71).
   A class without fields of its own (`ERegistryException`, listed with
   4 members; `TCustomActionListClass` with 10) picks up a neighbour's
   entries when nothing confirms any member; `TSingleRec` was listed
   with those of `TInitContext`. The owner number of the field records
   says whose they are; a member whose record names another struct is
   wrong where it is. Not used as a check yet. The 154 instances of
   generic types still without an index are of this kind as far as
   their names tell: `TComparer<…>` (56), `TEnumerator<…>` (32),
   `TEqualityComparer<…>` (24), `TSetBase<…>` (10). (An earlier example
   here, `TList<…>` listed with the fields of `TListHelper`, was a
   misreading: `TList<T>` declares `FItems`, `FCount`, `FTypeInfo`,
   `FNotify`, `FCompare` itself, in the layout of `TListHelper`; the
   field records of the instance confirm them, pinned by
   `Test.DPT.Rsm.GenericInstances.TestInstanceFieldTypes32/64`.)
2. **One struct per name for the whole file.** `FindClassIdxByName` in
   the discoverer keeps the first struct of a name; only classes of
   captured variables are listed once per class (§4.22). A second one in
   another unit (`_CACHE_DESCRIPTOR` of System and of Winapi.Windows;
   `TGiSameName<Byte>` of the two fixture units, two different generic
   records of one name) is not listed; its field records answer
   `fokNamedNoStruct` and are skipped, and a field or variable of that
   type leads to no struct. For an instance that is the same type in
   several units, `FindInstanceStruct` takes the one listed struct
   after checking the `{Unit}Name<Arguments>` entry of the unit it
   stands in (§4.21); `TestInstanceLeakageGuards32/64` pins that the
   other unit's type of the same name does not get it.

How many members still get their type from the name-set pass
(`BindUnresolvedWideBlocksByMemberNameSet`) or the `F<X>` → `P<X>`
convention has not been counted.

### 6.68 File-wide enum id tables of `TRsmEnumDecoder` (`unused`)

[DPT.Rsm.EnumDecoder.pas](DPT.Rsm.EnumDecoder.pas),
[DPT.Rsm.Scanner.pas `PublishProgramEnums`](DPT.Rsm.Scanner.pas) —
`EnumTypeIds`, `EnumConstNames`, `CrossUnitEnumIds` and
`EnumAliasesByPrimary` key a type by the raw bytes of its number and
are filled on every load. Since `IsEnumTypeId` /
`TryGetEnumConstantName` were removed (§4.20) only tests read them
(the §6.25 pending-buffer pins among them). `EnumDefs`, which the same
unit produces, is used (RsmDesk, the audits). Removing the tables means
separating them from the `$2A` flush that synthesises `EnumDefs`
(§5.1) and rewriting those pins; not done.

### 6.69 Undecoded parts of the `$2C` field record (`GAP`)

[DPT.Rsm.FormatALinker.pas `TryReadFieldRecord`](DPT.Rsm.FormatALinker.pas)
— see §4.9 for the grammar. Not decoded:

* the `$09` item: one varint, the same value for the fields of one
  struct or group of structs (`UefBareCount` of the fixture: 17);
* an attribute **with constructor arguments** — the reader stops behind
  the owner; 52 of 353,719 TFW records;
* decl-flag bits other than 0 (`deprecated`), 1 (`platform`), 23 (always
  set) and 31 (attribute);
* the second byte behind the name (`$02` in every sample, called
  `flags` in the grammar);
* the lead of a captured variable (§4.22): what the `$04` in the first
  byte says, and the `$01 $04` of an inline variable beyond "declared
  inline". The bytes have the positions of form, `n` and the `$04` item
  of a variable record (§4.2); a captured `const` parameter has the same
  `04 00 00` as a captured `var`-list local, so the `$04` is not the
  "assignable" bit of that form.

### 6.71 The field table of a class is found by a window scan (`UNCERTAIN`)

[DPT.Rsm.StructDiscoverer.pas `ScanFieldsBackwardFromClassName`](DPT.Rsm.StructDiscoverer.pas)
— the entries of a class's field table are known (§4.14,
`TVmtFieldExEntry`), but the table is not read from its start: the
scan walks backward from the class name over up to 64 KB and collects
what looks like an entry, and `PruneSpuriousMembers` drops what no
field record confirms. A class without a table (declared with
`$RTTI EXPLICIT FIELDS([])`, or without fields of its own) can collect
entries of a neighbour when nothing confirms any member (§6.67 item
2). The record side of this is closed (§4.13); for classes the count
and the start of the table still have to be located (the class's type
information precedes the name: `TVmtFieldTable` with a count, then the
extended entries).

### 6.72 The number in square brackets of a closure name (`GAP`)

`UefOverload[0]$ActRec`, `TVirtualInterface.Create[1]$ActRec` — the
compiler writes a number in brackets into the name of a routine's
closure class and bodies. Both overloads of `UefOverload` have `[0]`,
so it is not the overload index; the three overloads of `ClOverload`
(an `Integer`, a `const string` and a `Boolean` parameter, in that
order) have `[0]`, `[0]` and `[1]`. The characters are accepted in names
(`RsmIsPrintableAscii`, pinned by `TestBracketedClosureNames32/64`);
what the number counts is not known. The reader does not use it: classes
of one name are told apart by their order in the unit (§4.22 "Finding
the class of a type number").

### 6.73 Declaration numbers, the `$9C` attribute record and `$9E` (`GAP`)

[DPT.Rsm.Scanner.pas `ReadDeclaredInsideTrailer`, `ClaimRoutineConstants`](DPT.Rsm.Scanner.pas)
— every declaration of a unit has a number, counted within the unit.
The reader uses these numbers for one thing, giving a typed constant to
its routine (§4.5 "Typed constant local to a routine"), and reads just
enough for it:

* **`$9E <signed varint>`** sets the number of the next declaration
  where it does not simply follow the previous one. It is read only
  directly in front of a proc record, and only while constants are
  waiting. `$9E FE` (−1) stands inside proc records in front of the
  parameters; what it means there is not known. A proc record without a
  `$9E` in front of it has the number that follows the previous
  declaration's, which the reader does not count — so `TRsmProc` has no
  number, and a routine can only be found by number when a `$9E`
  announces it.
* **`$9C <items> $FF`** is an attribute record. Read: the item `$11
  <number> <owner>` ("declared inside"), alone or behind one item `$01
  <number> <varint> [<varint>]` — `9C 01 6D 44 07 00 00 08 2D 05 11 6D 44
  71 44 FF` behind `Sizes` of `TRttiFloatType.GetTypeSize`; the first
  varint is `07 00 00 08` or `07 00 00 80` in every sample, the second
  is absent behind the latter. Seen and not read: items `$04`, `$17`
  (behind locals, §4.2), `$20`; the same record in import blocks (§6.56)
  and behind `$25` constants (§6.65).
* A **nested routine** has the `$11` item too, behind its scope (`63 9C
  11 9D 32 35 32 FF` — a routine numbered 3239 inside 3213, which `$9E 35
  32` then announces as `InternalFloatToText`). The parent of a nested
  routine is therefore in the file; no consumer reads it (the debugger
  cannot show the locals of the enclosing routine).
* **`$6A` / `$6B`** bracket the declarations made inside a routine;
  they are not read (the items alone decide). The same pair brackets
  the arguments of a procedural type among the type definitions
  (§4.21 "Procedural types").
* One constant of TFW stays without a routine: `providers` in
  `iexVirtualBitmaps` (1 of 824 on Win32, 1 of 874 on Win64), whose
  routine (`TIESlippyMap.Create`) has only address-less records (the
  linker removed it, the constant stayed). The three constants of
  operator routines now find their routine through `RsmReadRoutineName`
  (§4.1).

Next step: count the declarations of DebugTarget.TypeIndex from its
source-file record on and find which records take a number, so that a
proc record can be numbered without a `$9E`.

### 6.75 Type definitions: what is read past and not decoded (`GAP`)

[DPT.Rsm.TypeDefs.pas `TRsmTypeDefWalker`](DPT.Rsm.TypeDefs.pas) — the
walker knows the length of every part of a definition (§4.21); of many
parts it knows nothing more:

* the **rtti** number of the head, and the last varint of a range or an
  enumeration (255 for most, 80 for the 32-bit base range, 252 and 85
  for the two enumerations of §4.20);
* the numbers and bytes between the head and the members of a record,
  object, class, helper and interface, the numbers of a `$59`, and the
  leading varint and argument tails of a `$5A` (`RefNumber`, `Args` and
  `InstanceNumber` of `$5A` are decoded, §4.21);
* the member lead: *form*, *flags* (only "both bits of `$18`" is used,
  for a property of a dispinterface), and the bits `$02`, `$08`, `$10`
  of the third byte; the slot and the last number of a method; the
  second number of a class variable; the tag `$32`;
* of an attribute the number between its type and its constructor;
* the trailer items `$08`, `$09`, `$11`, `$17` and the two numbers in
  front of a property path (`$14`);
* the **template** of a typed constant of a generic type: the length-
  prefixed block at its start (intermediate code by its look), the
  seven numbers, and above all the varints behind the symbol table,
  which the reader only steps over until it finds the symbol of the
  enclosing type followed by `00 FF`. Samples: `TTdmThunks<T>.TdmSizes`
  (71 bytes of code, 3 symbols, one 32-bit word) and `.TdmTable` in the
  fixture; `VTable` and `Methods` in `Spring.Collections` of TFW;
* the records between definitions — `$A0`, `$A1` .. `$A2`, `$A5` /
  `$A7` / `$A8`, `$9A`, `$69` — beyond their length.

Three forms are read because TFW has them and are **not in the
fixture**: the generic argument given by two names (argument tail with
the count 6), `$9E` / `$A3` between two members, and an attribute
whose middle number is not 0. A change to the walker is checked for
them only by `TestTfwTypeDefinitions`.

### 6.76 Untyped definitions at the end of a Win64 run (`UNCERTAIN`)

On Win64 a run ends with definitions `40 00 <size> 00 00 02` that
Win32 does not have: `DebugTarget.TypeDefs.Other` has one `$40` on
Win32 and nine on Win64 (sizes 12, 12, 12, 12, 8, 12, 4, 12 behind the
one of size 0), the fixture 47 against 19,379, TFW 5,695 against
2,352,559 — nearly half of all definitions of the Win64 file. No `$2A`
entry names them. The sizes are those of the Win64 unwind data
(`RUNTIME_FUNCTION` is 12 bytes, an `UNWIND_INFO` 4 plus its codes), so
"one per piece of unwind data of the unit's routines" is the guess; it
was not checked against the `.pdata` of the executable, and what refers
to these type numbers was not looked for. They cost load time (the
phase reads each one) and nothing else.

### 6.77 The start of a run of definitions is found by trying (`UNCERTAIN`)

[DPT.Rsm.TypeDefs.pas `TRsmTypeDefScanner.ScanUnit`, `ScanRange`](DPT.Rsm.TypeDefs.pas)
— no record or count is known that says where the definitions of a
unit begin, so every definition tag behind a starting point is tried
(§4.21 "Finding the run"). It finds the run of every unit of TFW that
declares a type, each confirmed by a definition that names its own
number. What remains a guess:

* what stands between the record of the unit's last routine and the
  first definition. For 1,750 of 4,455 TFW units the search from the
  last routine's record finds the run; for most of the others that
  record lies in front of the first `$9E $FE` of the unit and the
  search starts there instead. A count or an offset in the unit's
  introducer or in the `61 4D` module record (§4.19) may point at the
  run directly;
* a unit **without a member that names its type** and without an
  ordinal type that is its own base can only be accepted by the names
  it registers (`UnitsByNames`). No unit of TFW or of the fixture is
  taken that way; when one is, a chance walk in front of the run can
  win (`Base.Tel.Preferences` and `Tfw.Select.VerkFilter.Utils` of
  TFW were taken by such a walk — a run of one definition inside a name
  string — until walks with a fixed numbering were preferred);
* the bounds on counts in the walker (`MaxAttributes`, `MaxGroupItems`,
  `MaxTemplateRefs`, ...) and the 16 leading definitions that are tried
  as not belonging to the run are numbers that fit the samples.

### 6.78 What does not use the type definitions yet (`unused`)

[DPT.Rsm.Reader.pas `PointerTargetOfTypeDef`, `TryGetEnumTypeDef`](DPT.Rsm.Reader.pas)
— two consumers read the definitions: the target of a pointer type and
the subrange of an enumeration. Everything else the run says is there
and unused:

* **Enumerations.** `HandleEnumTypeDefRecord` still collects `$43`
  candidates from the byte stream and `TRsmUnitTypes.Seal` confirms
  them by the unit's constants (§4.20). The run gives the same records
  without a guess, with their numbers.
* **Parents.** The definition of a class, object and interface names
  its parent as a type number (`RefNumber`); the parent of a class is
  still derived from layouts and from two-byte ids (§5.2). How often
  that is wrong was not counted. A sign of the size: 1,044 declared
  classes of TFW's Win32 file had a class of captured variables as
  parent until those were taken out of the layout pass (§4.22
  "Parents"), and each of them got another class of the same end offset
  instead.
* **Fields.** The definition of a record or class lists its fields
  with type, offset and name. `TRsmStructDiscoverer` and the field
  linker still find them by shape, by window and by the `$2C` records
  elsewhere in the unit (§4.9, §4.11 .. §4.14, §6.67, §6.71). (Generic
  instances do not need `$5A` to recover their fields: each instance has
  its own `$2A` entry with third byte `$08` and its own class/record
  definition at its concrete offsets, §4.20 / §4.21.)
* **Kinds.** Set, array, dynamic array, metaclass, procedural type,
  interface: the evaluator has no formatter that asks for the element
  type or the index range of a variable's type.
* **Old routes behind the new ones.** The file-wide alias map
  (`FAliasToTargetTypeIdx`) and the `PX` → `TX` rule in
  `DescribeUnitType` remain for a type whose unit has no run (`DefTag`
  0); every unit of the fixture and of TFW that registers a type has
  one. The
  evaluator's first-hop recoveries by name (§6.41, §6.42) and
  `BindPointerAliasMembersByNameConvention` (§4.9) were not removed;
  whether an expression still reaches them was not counted.

### 6.79 The per-unit type table takes chance entries (`UNCERTAIN`)

[DPT.Rsm.Scanner.pas `HandleUnitTypeEntry`](DPT.Rsm.Scanner.pas) — on
the Win64 TFW file three registry entries carry the type number
2,147,483,648 and names that are no names: `)O` and `iP` in
Vcl.ComCtrls, `?` in FMX.Forms. They are bytes of something else that
pass for a `$2A` head. `TestTfwTypeDefinitions` counts them as "named
types behind their run" (its bound is five). A lookup by name or by
number never returns them, but they show that the head check of the
entry is too loose; a number above the unit's last definition is now a
cheap test for such an entry.

### 6.80 Name caps in the uses-segment list; the long form of a file name (`UNCERTAIN`)

[DPT.Rsm.Scanner.pas `HandleUnitUseIntroRecord`, `HandleSourceFileIntroRecord`](DPT.Rsm.Scanner.pas)
— the older list of uses segments (`UnitUseSegments`, read by
`TRsmReader.UnitsImporting` and the uses view of RsmDesk) still caps
the unit name of a `$64` segment and every entry name in it at 64
characters: a segment for a unit with a longer name is not listed, and
a segment ends at the first longer entry (a generic type name easily
is one). The type indices do not depend on it — `WalkImportBlock`
(§4.17) has no cap. The same cap in the `$70` handler hid a whole unit
(§4.18). Raising it here widens what passes for a segment (`$64` is
the letter `d`), so it needs a count of new segments on TFW first.

A file name of 255 characters or more would be written as `$FF` and a
32-bit length, as other names are; no sample has one, and the `$70`
handler rejects the byte.

### 6.81 A line with code in more routines than free debug registers arms only some of them (`GAP`)

[DPT.Debugger.pas `SetBreakpoint`](DPT.Debugger.pas) — a breakpoint on
a line holds one hardware breakpoint per routine the line has code in
(§4.21, *Instances of generic types*), and there are four debug
registers. A line of a method of a generic type with more instances
than free registers stops in the first routines only, in the order of
their addresses; the others run past it. MCP `set_breakpoint` says so
and names them, but cannot arm them. On TFW
(`Test.DPT.Rsm.Taifun.TestTfwRoutinesOfSourceLines`) 9229 of 1343634
source lines with code have code in several routines and 5818 in more
than four, up to 5334 for line 47 of `System.Generics.Defaults.pas`
(Win32) and 3690 for line 5588 of `Spring.Collections.Base.pas` (Win64).
Software breakpoints
(`$CC`, §6.52) would lift the limit. Also seen on TFW Win32: one entry of
that line stands in a section of `Business.UI.Select.Extensions` at an
address the segment table gives to `Business.UI.Widgets.Calls.Form`, in
front of the first public symbol of that module, so `ProcNameFromAddr`
names no routine for it and the entry counts as a routine of its own,
without a name.

### 6.82 Module record: the head behind the size is not decoded, and the chain is not used (`GAP`, `unused`)

[DPT.Rsm.Scanner.pas `ScanSymbolStream`](DPT.Rsm.Scanner.pas) — the
unit boundaries of §4.19 give the exact byte range of every unit, and
no reader path asks for them: a unit's range runs from its `$70`
source-file record to the next one, and the run of type definitions is
searched for because nothing is known to mark its start (§6.77). Behind
the size stand, at every boundary of the fixtures and of TFW:

* a **u32** (`+9..+12` from the `$61`): `$FFFFFFFF` at the units of the
  RTL (25 of 49 in the fixture, 356 of 4,455 in TFW Win32); in the Win32
  fixture the value of header `+$10` at the 22 units compiled with the
  program, in the Win64 fixture and in TFW never that value. A stamp of
  the unit's compilation is the guess;
* **four bytes** (`+13..+16`) with few values per file (4 in the Win32
  fixture, 5 in the Win64 fixture, 9 in TFW Win32; one value covers
  3,452 of TFW's 4,455 units, another the 22 program units of the
  fixture). They group the units by something they share; by what is
  not known;
* `00 02 <NL> <name>`: the name of the unit, or a leading part of it
  (the boundary of a `System.…` unit reads `System`).

Counted with a script, not pinned. Next step: read the head up to the
`$70` record at the three program units of the fixture, and look in it
and at the end of the unit for the offset of the type-definition run.

### 6.84 Inline variables of one name: what is still not told apart (`GAP`)

[DPT.Debugger.Evaluate.pas `TryRewriteCapturedVariable`, `NamesSeveralLocals`](DPT.Debugger.Evaluate.pas),
[DPT.Debugger.pas `LocalGivesWay`](DPT.Debugger.pas) — several blocks of
a routine can each declare an inline variable of one name. For the ones
that are locals the TD32 information records the block, and the
debugger chooses by it (§4.23). Open:

* **Both captured.** Two blocks whose namesakes are both captured give
  one class with two fields of that name (§4.22 "Fields"; `ClTwins` of
  the fixture; in TFW
  `CSIA451Builder.WriteFile[0]$ActRec.RecordType` and
  `CVacationRequestsOverviewTreeData.Reload$ActRec.NeedBreak`). The two
  field records have the same lead `04 00 01 04` and differ in type,
  offset and symbol number only; the routine's proc record lists
  neither, its bodies `$0$Body` / `$1$Body` have the one class as
  `Self`, and TD32 has no block for a captured variable. Nothing read so
  far ties a field to a block or to a body, so `evaluate` declines the
  name and names both fields with type and offset in the hint; there is
  no syntax to ask for one of them. Not looked at: whether the symbol
  numbers of the fields (`5D 06` and `61 06` in the Win32 fixture) are
  in an order or a range that the scope records of the routine (§4.10)
  or the line table (§6.29) could be matched with. Pinned as it is by
  `Test.DPT.Rsm.Closures.TestTwinInlineVariables32/64` and
  `TestTwinLive32/64`.
* **One captured, one a local** (`ClMixed`). Decided inside the local's
  scope and in front of it. Behind it the name is declined: the
  captured namesake has no block, so whether its block comes later is
  not known. `TestListMixed32/64`.
* **Without TD32 information** nothing is decided: the `.rsm` has no
  block for an inline variable as far as it is read, and `evaluate`
  declines the name on every line of the routine. Not looked at:
  whether the scope trailer of the proc record (§6.50) or the item `$17`
  behind some locals (§6.73) says more.
* **The scope of a loop variable is an inference** (§4.23 "The scope of
  a variable"). TD32 ends the block of a loop variable in front of the
  code that steps the loop in most loop forms, and the debugger adds
  the code up to the last code of the loop's line from the line table. That holds for every loop of the fixture — counting
  up and down, over an array, a string and a list, nested, with either
  kind of body, on both platforms. Not checked: a large program (the
  `.tds` of TFW at hand has no `.map` of its build), and whether another
  statement than a loop gives the line of a declaration code behind its
  block. The scope ends with the first code of that line behind the
  block; in the fixture the line has no later code, so whether a later
  one would belong to the scope as well is not known. Without a `.map`
  the body of a loop that is a single statement is outside the scope;
  with a namesake the name is declined there.
* **A loop written on one line** has no TD32 record, so nothing is
  known about the scope of its variable: it is read on every line
  without a note, and with a namesake the name is declined on the line
  of that loop (`IbLoopLines`).
* **Register variables of one name of which TD32 lacks one** — a loop
  on one line among them — cannot be tied to their records, and the
  name is declined on every line (`IbRegisterLines`). The record
  `$0211` names the register; whether that would tie them has not been
  looked at (§6.87).

### 6.85 In the body of an anonymous method `Self` is the class of captured variables (`UNCERTAIN`)

[DPT.Debugger.Evaluate.pas `TryRewriteCapturedVariable`](DPT.Debugger.Evaluate.pas)
— the body's own `Self` parameter is the instance of the class of
captured variables; the object of the method that contains the anonymous
method is the field `Self` of that instance, present only when the
anonymous method uses the object. In the source, `Self.FClBase` inside
the anonymous method means the object. `evaluate` takes the name by the
symbol file: `Self.FClBase` fails there (the class has no such field)
and `Self.Self.FClBase` reads it, which
`TestMethodAndGenericLive32/64` pins. (A field written without `Self`
is not looked up through `Self` in any routine, so `FClBase` alone is
not found here either.) Whether `Self` in a body should mean the
captured object, with the instance reachable under another name, is a
decision that was not taken.

### 6.86 The exception variables of several handlers of one routine cannot be told apart (`GAP`)

[DPT.Debugger.Evaluate.pas `NamesSeveralLocals`](DPT.Debugger.Evaluate.pas),
[DPT.Debugger.pas `GetLocalAddress`](DPT.Debugger.pas) — a routine with
two handlers `on E: EAbort do … on E: Exception do …` has two locals
`E` (`IbHandlers` of the fixture). Each has its own `$20` record with
the type of its handler and its own frame slot — Win32: `20 01 45 66 00
00 1C E0` and `20 01 45 66 00 00 20 D8`, offsets −16 and −20 — and
neither has the mark of a block (`n = 0`). TD32 has two `BPREL32`
records for them and **no block record**. So neither file says which
handler a line belongs to. In TFW 105 names of a routine (either
platform) stand for several such locals; the commonest by far is `E`.

`evaluate` reads the name as the first of them, as it always did: right
in the first handler, and in every other handler the slot of another
handler, which holds whatever it held last. (In the fixture it happens
to hold the very object: the first call of `IbHandlers` leaves its
exception's address in the slot, and the memory manager gives the next
exception the same address.) `get_locals` lists all of them with their
bytes. The name is not declined, unlike that of several inline
variables: declining would take away the first handler too, and there
is no syntax to ask for one of the slots.

Ideas not tried: the slot of the running handler holds an object whose
class is, or descends from, the type of that local, which the other
slots need not; and the exception being handled is the head of the
thread's raise list. Either needs one place that picks the local of a
name for `GetLocals`, `GetLocalAddress` and
`TryGetTd32FrameLocalTypeIdx` alike. Pinned as it is by
`Test.DPT.InlineBlocks.TestHandlerVariables32/64` and counted by
`Test.DPT.Rsm.Taifun.TestTfwLocalsOfOneName`.

### 6.87 TD32 says where a register variable is in its register; the debugger does not read it (`GAP`)

[DPT.Td32.Reader.pas `WalkAlignSymbols`](DPT.Td32.Reader.pas),
[DPT.Debugger.pas `ReadLocals`](DPT.Debugger.pas) — a variable the
optimiser keeps in a register is read from that register on every line
of its routine. The register holds the variable for a part of the code
only; elsewhere the value shown is that of whatever else is in it. For
the units compiled with the fixture, TD32 follows the `REGISTER` record
with a record `$0211` that gives the range and the register (§4.23
"What the TD32 information says"): `01 00 13 00 00 00 06 00 00 00 13 00`
for the first `LIbReg` of `IbRegisters` (Win32) — one range, from
offset `$13` of the routine, 6 bytes long, register code `$13`. The
reader skips the record. Open: the meaning of the register codes
(`$04` and `$11`–`$18` in the Win32 fixture, `$02`–`$06` and
`$11`–`$18` in the Win64 one), whether a `count` above 1 occurs (28 / 31
records, all with 1), whether the `.rsm` has the range too, and what the
consumer does with it — `get_locals` could say that a register variable
is not in its register on the paused line, as `"block"` says for the
scope. The `REGISTER` records of the run-time library have no such
record: 12,228 of 12,256 (Win32) and 11,660 of 11,694 (Win64) carry the
register in the record itself. Not understood: three records of the
Win64 run-time library have the register 0 and no `$0211` either —
`Left` of `Compare_R4` and of `Equals_R4`, `Value` of `GetHashCode_R4`
(counted with a script, not by a test).

### 6.88 `evaluate` cannot type a `Char` local by itself (`GAP`)

[DPT.Debugger.Evaluate.pas `FormatterForImportedType`](DPT.Debugger.Evaluate.pas)
— the name of the declared type picks the formatter of a local, and
`Char` is not among the names it knows. `evaluate LIbItem` in the third
loop of `IbLoopForms` (a `for var LIbItem: Char in …`) answers "could
not be auto-typed", with the right bytes (`6F 00` for `'o'`) at the
right address; `get_locals` lists the variable with the type `Char`.
Not looked at: `AnsiChar` / `WideChar`, and whether a formatter for a
single character exists that the type could be routed to.
`Test.DPT.InlineBlocks.TestLoopForms32/64` therefore checks that
variable through the local the name is resolved to.

---

## 7. Loader contract (caller perspective)

`TRsmReader.LoadFromFile(AExePath)`:

1. Derives `RsmPath := ChangeFileExt(AExePath, '.rsm')`.
2. Memory-maps the file (`mORMot TMemoryMap.Map(..., aForceMap=True)`).
   The mapping is **kept alive** for the lifetime of the reader because
   the Format-A linker and the discoverer walk the same bytes after
   the scanner returns.
3. Verifies the first 4 bytes are `CSH7`; bails silently otherwise.
4. Runs `ScanSymbolStream` → `RecomputeProcSizes` →
   `TRsmStructDiscoverer.Run`.
5. Runs the post-process passes in `RunPostProcess`, in order:
   `FilterPhantomEnumDefs` (drops synthesized phantom `EnumDef`s — those
   named after a VMT `skClass`, following a non-enum naming convention,
   sharing a `$03` def's `(name, unit)`, or fully covered by a single
   authoritative `$03` enum — §6.25; `FClasses` and the `$03`-sourced defs
   are already populated by step 4) →
   `TRsmFormatALinker.Run` (type registry, field records incl. members
   from field records, prune, name-set and pointer-alias passes — §4.9) →
   `TRsmClassParentDeriver.Run` →
   `TRsmCrossUnitParentResolver.Run` →
   `TRsmPropertyLinker.Run`.
6. Reports each phase via `OnPhase: TProc<String>` when assigned.

Failure modes are **silent** by design:

* Missing `.rsm` sidecar → empty reader, no exception.
* Wrong magic → empty reader.
* Buffer too small (< 8 bytes) → empty reader.

The collections always come back in a usable state (initialised
mORMot `IList<T>` / `IKeyValue<K,V>`), so callers can treat `Count = 0`
uniformly without nil checks.

---

## 8. Quick reference — collections produced

| Field on `TRsmReader` / `TRsmScanner` | Source pass                       | Key                                     | Value                          |
|--------------------------------------|-----------------------------------|-----------------------------------------|--------------------------------|
| `Procs: IList<TRsmProc>`             | `HandleProcRecord`; `Locals` by `HandleParamRecord` / `HandleLocalRecord` | (index)       | `TRsmProc { Name, SegmentOffset, Size, Locals }`; a local is `TRsmLocal { Name, Kind, Form, BlockScoped, TypeIdx, BpOffset, RegParamIdx, CpuRegIndex, StreamOffset }` |
| `Classes: IList<TRsmClassInfo>`      | `TRsmStructDiscoverer.Run`        | (index)                                 | `TRsmClassInfo { Name, TypeIdx, Kind, Members, ParentName, ParentRawId, Size }`; a member is `TRsmClassMember { Name, Offset, Size, TypeIdx, PointerTargetTypeIdx, PrimitiveTypeId, UnitTypeIdx, SourceFileIdx }` |
| `ProcByName`                         | `HandleProcRecord`                | lower(name) + lower(stripped `@`) + lower(stripped `{Unit}`) | `Procs` index                  |
| `ClassByName`                        | `TRsmStructDiscoverer.Run`        | lower(name)                             | `Classes` index                |
| `UnitVariables: IList<TRsmUnitVariable>` | `$20` + `$27` records with a static address (`PublishUnitVariable`, §4.4); routine of a local constant by `ClaimRoutineConstants` (§4.5) | (index); by name through `LastUnitVariableNamed` + `PrevSameName` | `TRsmUnitVariable { Name, SourceFileIdx, TypeIdx, RecordPos, Address, PrevSameName, OwnerNumber, ScopeProcOffset }` |
| `GlobalByName`                       | `$20` + `$27` (`PublishUnitVariable`; frame locals of proc scopes included, §4.4) | lower(name)   | raw bytes of the type-index varint (per unit) |
| `GlobalFileOffset`                   | same as above                     | lower(name)                             | byte offset of the `$20`/`$27` record |
| `GlobalSourceFileIdx`                | same as above                     | lower(name)                             | `SourceFiles` index of the unit whose numbering the type index uses |
| `GlobalVa`                           | same as above, records with a static address | lower(name)                  | absolute VA (Win32) or RVA-from-image-base (Win64) |
| `EnumConstNames` (no reader, §6.68)  | `$25` handlers + `$2A` flush      | `"<typeId>:<ordinal>"`                  | enum-constant identifier name  |
| `EnumTypeIds` (no reader, §6.68)     | `$25` handlers + `$2A` flush      | 2-byte type id                          | True                           |
| `CrossUnitEnumIds`                   | cross-unit `$25` forms            | 2-byte secondary id                     | True                           |
| `EnumAliasesByPrimary`               | `$2A` bridge                      | primary 2-byte id                       | `IList<UInt32>` of secondaries |
| `EnumDefs`                           | `$03` + `$2A` synthesis           | (index)                                 | `TRsmEnumDef { TypeName, UnitName, Elements }` |
| `FRsmTypeIdToClassIdx` (reader)      | `TRsmFormatALinker.ScanTypeRegistry` | 2-byte primary id                       | `Classes` index                |
| `FTypeIdByName` (reader)             | same                              | lower(type name)                        | 2-byte primary id              |
| `UnitTypes` (scanner) — type entries | `HandleUnitTypeEntry` (§4.20)     | (source file, type number); also by link token and by name | `TRsmUnitTypeEntry { Number, Token, RecordPos, Form, Flags, HasToken, IsInstance }` |
| `UnitTypes` — ordinal constants      | `HandleEnumConstantRecord` (§4.6.1) | (source file, type number, value)     | position of the `$25` record (the name is read from there) |
| `UnitTypes` — enumeration definitions| `HandleEnumTypeDefRecord`, kept by `TRsmUnitTypes.Seal` (§4.20) | (source file, type number) | `TRsmUnitEnumDef { OwnerNumber, MinValue, MaxValue, Size, Scoped }` |
| `UnitTypes` — type definitions       | `TRsmTypeDefScanner.ScanUnit` (phase `ScanTypeDefinitions`, §4.21) | (source file, own type number) | position of the definition; read on demand into `TRsmTypeDef { Tag, Size, Symbol, OwnerNumber, RefNumber, IndexNumber, FirstElement, MinValue, MaxValue, CodePage, MemberOwner, InstanceNumber, ArgCount, Args }` (`TRsmScanner.ReadTypeDef`) |
| `UnitUseSegments`                    | `HandleUnitUseIntroRecord` (§4.17)| (index)                                 | `TRsmUnitUseSegment { UnitName, StartOffset, SourceFileIdx, Refs }` |
| `SourceFiles`                        | `HandleSourceFileIntroRecord` (§4.17)| (index, deduped by unit name)        | `TRsmSourceFile { SourceFile, UnitName, StartOffset, LinkToken, ImportBlockOffset, TypeImportOffsets, TypeImportsComplete }` — the importing unit a segment's `SourceFileIdx` points at; the type-import offsets are the unit's type-index space (`CollectTypeImports`, §4.17 "Type index") |

---

## 9. File / unit map

| Concern                            | Unit                                    |
|------------------------------------|-----------------------------------------|
| Tag constants, records, model      | [DPT.Rsm.Model.pas](DPT.Rsm.Model.pas)  |
| Byte-level helpers                 | [DPT.Rsm.BufferIO.pas](DPT.Rsm.BufferIO.pas) |
| Symbol-stream walker (single pass) | [DPT.Rsm.Scanner.pas](DPT.Rsm.Scanner.pas) |
| Enum state machine (file-wide)     | [DPT.Rsm.EnumDecoder.pas](DPT.Rsm.EnumDecoder.pas) |
| Types, constants and enums by unit | [DPT.Rsm.UnitTypes.pas](DPT.Rsm.UnitTypes.pas) |
| Type definitions of a unit (grammar, finding the run) | [DPT.Rsm.TypeDefs.pas](DPT.Rsm.TypeDefs.pas) |
| Class / record discovery (Format-B)| [DPT.Rsm.StructDiscoverer.pas](DPT.Rsm.StructDiscoverer.pas) |
| `$2A` + `$2C` linker (Format-A)    | [DPT.Rsm.FormatALinker.pas](DPT.Rsm.FormatALinker.pas) |
| Same-unit inheritance (layout)     | [DPT.Rsm.ClassParentDeriver.pas](DPT.Rsm.ClassParentDeriver.pas) |
| Cross-unit inheritance (type-id)   | [DPT.Rsm.CrossUnitParentResolver.pas](DPT.Rsm.CrossUnitParentResolver.pas) |
| Public facade                      | [DPT.Rsm.Reader.pas](DPT.Rsm.Reader.pas) |
| Scanner-only contract tests        | [Test.DPT.Rsm.Scanner.pas](../Test/Test.DPT.Rsm.Scanner.pas) |
| Reader facade contract tests       | [Test.DPT.Rsm.Reader.pas](../Test/Test.DPT.Rsm.Reader.pas) |
| Wider behavioural tests + perf     | [Test.DPT.Rsm.LocalsReader.pas](../Test/Test.DPT.Rsm.LocalsReader.pas) |
| Model smoke tests (tag constants)  | [Test.DPT.Rsm.Model.pas](../Test/Test.DPT.Rsm.Model.pas) |
| Enums by unit (fixture units `DebugTarget.UnitEnums*`) | [Test.DPT.Rsm.UnitEnums.pas](../Test/Test.DPT.Rsm.UnitEnums.pas) |
| Type definitions (fixture units `DebugTarget.TypeDefs*`) | [Test.DPT.Rsm.TypeDefs.pas](../Test/Test.DPT.Rsm.TypeDefs.pas) |
| Generic instances, instance routines and operators (fixture units `DebugTarget.GenericInstances*`) | [Test.DPT.Rsm.GenericInstances.pas](../Test/Test.DPT.Rsm.GenericInstances.pas) |
