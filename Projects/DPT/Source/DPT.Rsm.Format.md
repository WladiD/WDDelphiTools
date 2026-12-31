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
* **Three descriptions of a struct's fields** sit in the same byte
  stream:
  * **Format B** (offset-only) — the field table of the run-time type
    information, behind a record's name (`$0E ... $02 NameLen ...`) and
    in front of a class's trailer. `TRsmStructDiscoverer` reads the one
    of a record (`ScanFieldsForwardFromRecordName`, §4.13) and finds the
    classes by their trailer (§4.11); the field table of a class is not
    read (§4.14).
  * **Format A** (named, typed) — `$2A` type-registry entries plus
    `$2C` field records that join each field to its declaring type and
    parent record (§4.9).
  * **The type definition** of the class, record or object (§4.21),
    which lists every field with name, offset and type number. The
    `$2C` records are its members: Format A is the definition, met
    without knowing where it starts.
  The member list of a struct is that of its definition
  (`TRsmReader.ResolveDeclaredMembers`, §4.14), and so are the type and
  the size of every member. Of the older readers the discoverer still
  runs first, for the structs themselves and the size of a record; the
  pass that searched the file for `$2C` records is removed (§4.9).
* **Endianness**: little-endian throughout for multi-byte integers.
* **String encoding**: UTF-8. A name of plain ASCII, which most are,
  has one byte per character; see §2 "Names beyond ASCII".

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
`TRsmStructDiscoverer.Run` (class / record discovery, the field tables
of records) and the reader's post-process passes
(`TRsmFormatALinker.Run` → `TRsmReader.ResolveDeclaredParents` →
`TRsmReader.ResolveDeclaredMembers`).

---

## 2. Common primitives

### Length-prefixed identifier

Most record names use the same shape:

```
<NameLen: u8>  <name-bytes>
```

`NameLen` is rejected outside `[1, 64]` by default. It counts bytes.
Each ASCII byte of a name must be one of `A-Z`, `a-z`, `0-9`, `_`, `.`,
`$`, `<`, `>`, `,`, `@`. The dotted / generic / `@`-prefixed punctuation
accepts identifiers such as `TFormMain.Create`, `TList<TFoo>.Add`,
`@MyName`, `TFormMain.Create$ActRec`. A byte from `$80` on belongs to a
character beyond ASCII (next heading). See `RsmIsPrintableAscii`,
`RsmNameCharLen` and `RsmReadIdentifier` in
[DPT.Rsm.BufferIO.pas](DPT.Rsm.BufferIO.pas).

The cap of 64 is **not a property of the format** — the length prefix is
one byte and the linker writes longer names. It is a false-positive
filter for records that have no other structural anchor.
`RsmReadIdentifier` has an overload with a caller-chosen cap for records
that validate the bytes behind the name themselves; the `$28` proc
record has its own reader (`RsmReadRoutineName`), which allows up to 255
bytes and the extra characters a routine name may hold (§4.1). Some
record variants impose narrower limits (e.g. `$27` global-prim caps
`NameLen` at 40); the per-record sections below give exact bounds.

### Names beyond ASCII

The compiler writes every name as **UTF-8**, and a name may hold any
character of the Basic Multilingual Plane from U+0080 on:
`AAufmaßbeleg` is `0D 41 41 75 66 6D 61 C3 9F 62 65 6C 65 67`, `Lλ` is
`03 4C CE BB`, `L数` is `04 4C E6 95 B0`. The length byte counts the
bytes, so a name has fewer characters than its length says. Nothing
else about a record changes: the bytes behind the name are the ones of
a name in plain ASCII.

What the compiler takes (Delphi 13, tried with the fixture unit
DebugTarget.NonAscii, which compiles only because of it):

* a letter of any script, and also a character that is no letter — a
  parameter `A€` and a local `L☺` compile;
* no character outside the Basic Multilingual Plane: a letter (U+10400)
  and an emoji (U+1F600) are both error E2038. A name therefore has
  sequences of two and three bytes and none of four;
* upper and lower case are the same letter beyond ASCII as well:
  `lübertrag` names `LÜbertrag`, `LΛ` names `Lλ`.

**One definition of such a character.**
[`RsmNameCharLen`](DPT.Rsm.BufferIO.pas) gives the length of the
character at a position, 2 or 3, or 0: for a well-formed sequence that
ends inside the name and is neither a longer form of a shorter
character (`C0`/`C1`, `E0` with a second byte below `A0`) nor half of a
surrogate pair (`ED` with a second byte above `9F`) nor a sequence of
four bytes. The readers that had ASCII only ask it for the bytes from
`$80` on: `RsmReadIdentifier` (parameters, locals, unit variables, the
fields of a record's type information), `RsmReadRoutineName` (`$28`)
and the name of a class or record in
[DPT.Rsm.StructDiscoverer.pas](DPT.Rsm.StructDiscoverer.pas)
(`IsStructName`). They decode a name with such a character as UTF-8 and
one without it byte by byte
([`IdentifierFromBytes`](DPT.Identifiers.pas)). Three readers took such
names before and are as they were: the `$2A` entry checks for UTF-8
itself (and would take a sequence of four bytes), the `$25` constant
takes any byte from `$80` on, and the members of the definitions of
§4.21 are not checked for their characters; all three decode with
`UTF8ToString`. No test needs them to be stricter.

Until this was read, a parameter or local with such a name was missing
from its routine (the records behind it were read); a routine with such
a name was no routine, and its code counted as code of the routine in
front of it, whose locals a pause in it showed; a class or record with
such a name was not found; and a record with such a name was looked for
at the wrong place behind its name — the position was computed from
the number of characters.

**The other sources spell names the same way.** The `.map` file
(`0001:00100D5C  DebugTarget.NonAscii.TNaBeleg.Pr C3 BC fe`), the TD32
information and the type information in the running program (the class
name in the VMT, the names of properties and units) are UTF-8 as well.
[DPT.MapFileParser.pas](DPT.MapFileParser.pas) (the names of the public
symbols), [DPT.Td32.Reader.pas](DPT.Td32.Reader.pas) and the debugger
for the class of an instance and of an exception
(`ReadClassNameFromVMT`, which `ReadExceptionClassName` now calls
instead of reading the name a second time) read them with
`IdentifierFromBytes`, which takes bytes that are no UTF-8 in the code
page of the system, as all names were taken before. Before, a routine
with such a name was not found in the `.map` file, and an instance of a
class with such a name had no class for the debugger: `evaluate` of the
instance and of a field only its own class has failed, an interface
reference was not named by the class behind it
(`StrictObjectClassName` took a letter beyond ASCII for no letter), and
an exception of such a class was reported under a garbled name, which
no entry of the ignore list matched. The other names the debugger reads
from the type information — of properties and of the unit — are still
read in the code page of the system (§6.109).

**Comparing names.** `SameText` and `LowerCase` know the letters A to Z
only. [DPT.Identifiers.pas](DPT.Identifiers.pas) has the comparison the
compiler makes: `SameIdentifier` and, for a table of names,
`IdentifierKey` — ASCII letters by their bit, the others by the
system's table that does not depend on the user's language
(`CharLowerBuffW`). The lookups of the reader and the tables of names
behind them (scanner, struct discoverer, field linker), the `.map`
parser, the TD32 reader, the evaluator and the debugger's list of
ignored exception classes use them, so `evaluate lübertrag` finds
`LÜbertrag`. Where two names of the program itself are compared, which
are spelled alike, `SameText` stayed (the debugger's other comparisons,
the MCP server). Two letters the compiler tells apart stay apart:
`Straße` is not `Strasse`. A character literal `#$80`
means the Euro sign to the compiler (it is read in the code page of the
system), which is why that unit writes the border of ASCII as a number.

**What the wider alphabet lets in.** In TFW the reader has, with such a
character, 40 routines (42 on Win64), 4 parameters and locals, 4
classes and records, 2 fields, 13 properties, 1 constant of an
enumeration and 1 unit variable; in every one of them the characters
beyond ASCII are letters. The counts of the whole Win32 file rose by
exactly these: routines 544,123 → 544,163, classes and records 66,068
→ 66,072, parameters and locals 2,093,471 → 2,093,475. So no byte run
that is no name came in with the wider alphabet there. The load time of
TFW did not change (16.8 s before, 16.7 s after).

Pinned by [Test.DPT.NonAsciiNames.pas](../Test/Test.DPT.NonAsciiNames.pas)
(fixture unit DebugTarget.NonAscii), each for Win32 and Win64:
`TestParamsAndLocals…` (a routine has exactly its declared names, in
order, between and behind plain ones; an inline variable; a routine
compiled with optimisation), `TestRoutineWithSuchAName…` (found by
name in either case, its address, the routine in front of it ends
where it begins), `TestTypesAndVariables…` (a record and its fields, a
class with a parent, an enumeration and its constants, a unit
variable), `TestMapFile…`, `TestLive…` and `TestLiveRsmOnly…`
(`get_locals` and `evaluate` of every name, in another case of the
letters, through a record, through `Self`, the dynamic class
`TNaÄnderung` of an instance declared as `TNaBeleg` with a field and a
property only that class has, an interface reference named by
`TNaPrüfer`, the exceptions `ENaGrößer` and `ENaÜberlauf` with the
ignore list — the fixture raises them only when the test has set the
environment variable `DPT_NA_EXCEPTIONS`, so the tests that run the
program to its end see no new exception — and names with `€` and `☺`),
`TestTd32Names32`, and `TestBytesOfAName` for the bytes that are and
are not a character. [Test.DPT.Identifiers.pas](../Test/Test.DPT.Identifiers.pas)
pins the comparison, `NamesBeyondAsciiAreUtf8` of
Test.DPT.MapFileParser a `.map` file with a UTF-8 name and one that is
no UTF-8, and on the corpus
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwNamesBeyondAscii` (the two
parameters `AAufmaßbeleg` and `ARaumbücher`, the class
`COENORMFORMELDeckfläche`, a method in either case, and that every such
character is a letter) and `TRsmTestLibTests.TestNamesBeyondAscii`.

Open: a source file with such a character in its name or path (§6.109).
Not looked at: what the compiler does with a letter that has no single
counterpart in the other case.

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
`Word = $0415`, `Double = $041D`, etc. — are the keys of the debugger's
fixed formatter table
([DPT.Debugger.pas `FPrimitiveTypeFormatters`](DPT.Debugger.pas)). They
are type numbers of the fixture's main program and mean another type in
every unit; the table is the last resort of the evaluator (§4.24,
"§6.95").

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
| `$22`  | `PARAM_TAG`         | parameter whose place holds a reference to the value (`var`, `out`, open array, …) — same body, same handler as `$21` (§4.2 "By-reference parameters") |
| `$23`  | `RESULT_TAG`        | the hidden parameter a function returns through when its result does not come back in a register, named `Result` — same body, same handler (§4.2 "The hidden result parameter") |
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
scope state isn't needed to disambiguate. `$21`, `$22` and `$23` are
only read inside a proc scope (`FScanInProc`); `$20` goes to
`HandleLocalRecord` inside one and to `HandleModuleGlobalLocalTagRecord`
outside; `$27` is read in either state.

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
  carries that routine's parameter list in the instantiated name. They
  come in pairs: a `)` closes a `(`, and none is open at the end of the
  name. A name that breaks this is no routine name (below).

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

**Why the parentheses are counted.** `(` is `$28`, the tag of a routine
record, and `)` is `$29`, a length a name can have. A byte `$28` in
front of a `$2A` type-registry entry whose name is 41 characters long
reads as a routine record: the tag `$2A` is its name length 42, the
entry's length byte `$29` the first character `)` of the name, and the
head `20 00 00` of the entry passes for a payload header. TFW had four
such routines on Win32 — `)CExtAccessRightDefinitionIterationVisitor`,
`)CKtoChange.ProcessSachKtoMainTable$ActRec`, and two named `(` and `)`
alone — and three on Win64. Each swallowed the type entry it was read
from: the class had no type number in its unit, so no definition led to
it, it had no parent and no members. With the pairs counted, 298
routines of TFW have a parenthesis in their name on either platform and
all of them are balanced. Pinned by
`Test.DPT.Rsm.Scanner.TestRoutineNameParenthesesComeInPairs` (the
reader of the name, on the names above) and on TFW by
`TestTfwFieldsFromDefinitions`
(`CExtAccessRightDefinitionIterationVisitor.FResultDict` is listed with
its type).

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
`LoadFromBuffer` the flag keeps its previous value — the caller sets
it beforehand for a 64-bit stream, as
`Test.DPT.EntryParams.TEntryParamTests.TestPositionsInSyntheticStream64`
does —, and a slot shorter than 4 bytes is then taken for an RVA (a
Win32 address never fits one).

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
(`TExeDebugInfo.CompleteProcAddresses`), which cannot tell two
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
<code alignment: 1 byte>  <attributes: varint>  <result type: varint>  <owner class: varint | $00>  [<calling convention: $81 .. $84>]  [$B6 <varint>]  [$9E <varint>]
```

* *code alignment* — one byte, not a varint: the exponent of the
  alignment of the routine's code. `$02` (4 bytes) in a Win32 unit and
  `$04` (16 bytes) in a Win64 unit unless `{$CODEALIGN}` says otherwise;
  measured below;
* *attributes* — `$10` plain procedure, `$98` / `$88` instance method,
  bit `$04` set for functions (`$04`, `$14`, `$9C`), wider values for
  constructors (`31 03`) and overloads (`09 20`, `13 40 02`). These are
  the bytes as they stand; the number they encode has **bit `$20` for
  an abstract method** (`TRsmProcAttribute.ABSTRACT`; `CC` → `$66`
  where the method that overrides it has `8C` → `$46`), measured
  against the code of every routine in §4.2 "A method without a
  body". The other bits are not decoded;
* *result type* — the type index of the result (`02` / `04` = Integer,
  `06` = Boolean in the units sampled); procedures carry one fixed index
  per unit and platform there (`11 2E` in DebugTarget.dpr Win32, `3D 2E`
  Win64, `26` / `2A` in DebugTarget.Issue21);
* *owner class* — for a method the type index of its class, the same
  value its `Self` sub-record carries; `$00` otherwise;
* *calling convention* — one byte for a routine that is not called by
  the `register` convention: `$81` `cdecl`, `$82` `pascal`, `$83`
  `stdcall`, `$84` `safecall`. A `register` routine has none. It stands
  right behind the owner class, in front of the `$B6` and `$9E` items
  (`… 00 83 B6 …`, `… 00 83 9E …`). The definition of a procedural type
  names its convention with a byte of the same range (§4.21, `$48`).

**Attributes, result type and calling convention are read.**
[`TRsmScanner.DecodeProcSignature`](DPT.Rsm.Scanner.pas) goes
through the block as far as the convention byte — past the address
slot and the code size, the alignment byte and the three varints — and
`HandleProcRecord` keeps the attributes in `TRsmProc.Attributes` (the
number), the result type in `TRsmProc.ResultTypeIdx` (the bytes of the
varint, as `TRsmLocal.TypeIdx` has those of a variable, so
`TRsmReader.TryGetTypeDef` takes it with the unit of the routine) and
the convention in `TRsmProc.CallingConvention` (`ccRegister` where the
byte is missing, and for a record without an address slot, which has
no block). A few records with an address have no block either and are
read as if they had (§6.108). The bytes of two fixture routines of
DebugTarget.EntryParams, Win32, from the payload header on:

```
EpRegBehind   20 00 00  87 66 FB 04  9A  02  04  02  00
EpStdShort    20 00 00  C7 F9 FB 04  88  02  04  02  00  83
              header    address      size align attr result owner convention
```

The reader finds 243 `stdcall`, 7 `cdecl`, 6 `pascal` and 5 `safecall`
routines in the Win32 DebugTarget.rsm and 253, 9, 6 and 5 in the Win64
file: the API of Windows (`CloseHandle`, `WriteFile`, …) is `stdcall`,
`cdecl` are helpers the compiler calls with a list of arguments of any
length (`@VarArrayGet`, `@VarArrayPut` in the 32-bit RTL; `@UStrCatN`,
`@DynArraySetLength`, `@DispCallByIDError` in the 64-bit one), and the
rest are fixture routines. What the convention decides is in §4.2
"Where a parameter is at the first instruction" and "Value and `const`
parameters passed as an address".

**The byte in front of the attributes is the code alignment.** Four
`stdcall` functions of DebugTarget.EntryParams with the same body, each
under another `{$CODEALIGN}`, beside one with none and one written in
assembler (from the code size on):

| Routine | Win32 | Win64 |
|---|---|---|
| `EpStdShort`, nothing set | `88  02  04 02 00 83` | `9E  04  04 02 00 83` |
| `EpAsmStd`, an `asm` body | `1A  02  04 02 00 83` | `08  04  04 02 00 83` |
| `EpAlignedStd`, `{$CODEALIGN 16}` | `2A  04  04 02 00 83` | `40  04  04 02 00 83` |
| `EpAligned8Std`, `{$CODEALIGN 8}` | `2A  03  04 02 00 83` | `40  03  04 02 00 83` |
| `EpAligned2Std`, `{$CODEALIGN 2}` | `2A  01  04 02 00 83` | `40  01  04 02 00 83` |
| `EpAligned1Std`, `{$CODEALIGN 1}` | `2A  00  04 02 00 83` | `40  00  04 02 00 83` |

The byte is the binary logarithm of the alignment, and the rest of the
block does not depend on it. That explains `$02` in nearly every record
of a Win32 file and `$04` in every one of a Win64 file — the defaults
of the platforms — and `$04` for `Move` and `_REP_MOVSB` of the 32-bit
RTL, which System.pas puts under `{$CODEALIGN 16}`. Routines linked
from object files have `$00` (`@_FUnloadDelayLoadedDLL2`,
`ShutdownDelayHelp2`). Whether a routine is written in assembler does
not show in it. (Before the alignment was measured the
byte was taken for a mark of the platform, and the scanner read no
convention behind another one: `EpAlignedStd` was a `register` routine
on Win32 then, and its two pushed parameters were looked for in the
wrong order.)

Behind the owner a generic method has `$A5 …` (121 records of the Win32
file when counted) and the two `thunk_InitPropVariantFrom…` routines
from an object file have `$1A …`; neither is decoded (§6.50).

Pinned by `Test.DPT.EntryParams.TEntryParamTests.TestCallingConventions32/64`
— fixture routines of all five conventions, a method and a nested
routine among them, `CloseHandle` and `WriteFile`, the `cdecl` helper
of each RTL, and the six routines of the table, which are `stdcall`
whatever their alignment — and
`TestConventionInSyntheticStream`: the bytes of `EpStdShort` under
another name give `stdcall`; with `$85` in the place of `$83` they give
`register`; and behind a record without an address that referred to
the routine before, whose entry the definition completes, they give
`stdcall` as well.

Nothing else of the block is consumed; attributes and result type are
recorded as an observation, not a decoded contract (§6.50).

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
alignment byte, then attributes, result type and owner. The "platform
anchor + `$2E`" pair `11 2E` (`3D 2E` on Win64) is one 2-byte varint —
the result-type slot of a procedure — and it is absent from the "short
form" simply because `TPropHost.GetCalcInt` is a function: its
attributes are `$9C` and its result type is the 1-byte `02` (Integer).
On Win64 the same block reads `<3-byte address> <size> 04 <attributes>
3D 2E <owner>`, where `04` is the alignment byte. The owner values (`21 2E` =
`TDerived`, …) are the class's type number in the table of the routine's
unit (§4.20).

`Test.DPT.Rsm.Scanner.TestProcMarkerOwnerRefDecodes32/64` pins the block
in these terms: it reads header, address, code size, alignment byte,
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

* [`TExeDebugInfo.CompleteProcAddresses`](DPT.Debugger.DebugInfoCache.pas)
  still copies a .map address into entries without one, by name — but
  only into the entry the name index points at, so an address-less twin
  cannot be given the address of the routine that owns the name. It
  runs once, when the reader is loaded together with a .map file, and
  is the only change a loaded reader ever sees (§7, "Shared between
  debuggers").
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

### 4.2 `$21` / `$22` / `$23` — parameter records, and the body every variable record shares

#### Sub-record grammar (`$20` .. `$23`, `$27`)

Parameters, locals and unit-level variables are written with one body.
The width of every field follows from its own bytes, so the extent of a
record is known without looking at what stands behind it:

```
<tag>  <NL: u8>  <Name>  <form: varint>  $00  <n: u8>  [$04 when n = 1]  [<token: 4 bytes> when form has $080]  <type: varint>  <location: varint>
[ $9C  <item> ...  $FF ]
```

* **tag** — `$20` a local of a routine or an uninitialised unit-level
  variable (§4.4); `$21` a value parameter, `const` ones included even
  where the ABI passes a reference (`ADelta: TSrPoint` below); `$22` a
  parameter whose place holds a reference to the value — `var`, `out`,
  open array and more ("By-reference parameters" below); `$23` the hidden result
  parameter of a function that returns through a pointer (`23 06
  'Result' 66 00 00 35 03 E8`; "The hidden result parameter" below);
  `$27` an initialised unit-level variable or typed constant (§4.5).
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
  | `$080`         | Four bytes stand in front of the type: on a unit-level variable its link token, on a `const [Ref]` parameter something else (§6.102). |
  | `$100`         | `out` parameter (tag `$22`), and the result of a `safecall` function (tag `$23`). The bit makes the field two bytes long: `AText CD 02 00 00 35 03 E8`. |
  | `$002`, `$040` | Not decoded (§6.60). `$040` is set on the locals and the spilled register parameters of a routine and clear on a Win32 parameter the caller pushed; that difference is all the scanner uses of it. |

  With neither `$010` nor `$020` the record declares no storage:
  parameters of imported and assembler routines, locals the compiler
  never materialised.
* **n** — `00` for a declaration in the routine's `var` / parameter
  list or at unit level; `01` followed by `$04` for a variable declared
  in a nested block (inline `var`) and for the compiler's own
  temporaries, which are named `.` (§4.4).
* **token** — on a unit-level variable the link token of an exported
  one: the
  four bytes other units name it by in the `$67` entry of their import
  segments (§4.17). Of the variables in DebugTarget.rsm (Win32) that
  carry the field and are imported by some unit, 57 have the token of
  that entry and one is imported by an entry without a token. Pinned by
  `Test.DPT.Rsm.SubRecords.TestExtraBytesAreTheLinkToken32/64`. The
  scanner skips the field. `$2A` type-registry entries have the same
  field, with the token of the type's `$66` entry (§6.63). A parameter
  declared `const [Ref]` has the bit and four bytes as well; they are no
  token (§6.102).
* **type** — the per-unit type index (§2, §4.17 "Type index"): an
  unsigned prefix varint of at most four bytes, always in its shortest
  form.
* **location** — a signed prefix varint.
* **attribute record** — `$9C`, items, `$FF` may follow the record of a
  parameter or local ("The attribute record behind a record" below).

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
20,000 records) with a varint reader of its own and compares form, type,
location and whether the tag is `$22` or `$23` with what the scanner stored;
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwEveryLocalMatchesItsRecord`
does the same for TFW — 2,093,340 records in the Win32 file, 2,086,074
in the Win64 file, no difference.

#### The attribute record behind a record

The record of a parameter or local may be followed by an attribute
record: `$9C`, items, `$FF` (the items are in §4.21 "The trailer of a
member"). What follows it is the next record of the routine. The item
seen there is `$17 <symbol: varint> <type description> <type
description>`, the one a field record has (§4.9): the declared type
where the variable is declared under another name of the type its
record names. `AChars: MarshaledAString` of `RsChars` in
DebugTarget.Results (Win32):

```
21 06 'AChars'  66 00 00 16 F8   9C 17 D8 02 52 00 FF   21 05 'ASeed' ...
```

— the record names type 11 (`PAnsiChar`), the item the symbol 108 and
type 41 (`MarshaledAString`). In the unit System the
description is text for the C++ header generator instead of a number:
`ResBuffer` of `ConvertResToUILanguages` has `9C 17 E9 50 14 0E 'char
*' 10 00 FF`.

The bytes of an attribute record are no records of their own.
[`TRsmScanner.SkipAttributeRecord`](DPT.Rsm.Scanner.pas) passes over it
as a whole, behind a parameter and behind a local, with the reader of
the type definitions
([`TRsmTypeDefWalker.ReadTrailer`](DPT.Rsm.TypeDefs.pas)); for an
attribute record with an item that reader does not know it answers with
the position of the `$9C`, and the bytes are walked one by one as
before. Until then every one was walked that way, and a byte `$63`
among them — the `c` of `char *`, the second byte of a symbol number
from 6336 to 6399 (`C5 63` is 6385) — was taken for the end of the
routine's scope: the records behind it were lost, the result record and
the locals of `ConvertResToUILanguages` among them. In DebugTarget.rsm
that were 146 (Win32) / 153 (Win64) parameter records directly behind
an attribute record, and 13 / 11 local records. Of TFW.rsm (Win32) the
reader keeps 107,315 records of parameters and locals more than
without the two changes — the result records (99,529, "The hidden
result parameter" below) and the records behind an attribute record.
Counted by `AuditSubRecords` on the records the reader keeps:

| File | Attribute records behind a record | of them with a byte `$63` | not read by the grammar |
|---|---|---|---|
| DebugTarget.rsm Win32 | 11,332 | 268 | 0 |
| DebugTarget.rsm Win64 | 11,533 | 276 | 0 |
| TFW.rsm Win32 | 139,738 | 4,565 | 2 |
| TFW.rsm Win64 | 140,319 | 4,710 | 3 |

The ones not read have an item `$13` (`9C 13 4D 02 08 08 00 00 00 FF`
behind `_errno` in `Winapi.Dwmapi`, §6.73). The item `$17` itself — the
name a variable's type was declared under — is read past and not used.

Pinned by `Test.DPT.Rsm.SubRecords.TestAttributeRecordBehindAParameter32/64`
(the record of `AChars`: the attribute record ends where the record of
`ASeed` begins, and none is read at a parameter record),
`…TestAttributeRecordWithUnknownItem` (the bytes with the item `$13`:
not read, the position stays),
`…TestEveryLocalMatchesItsRecord32/64` (in the whole file no record of
a parameter or local directly behind a record and its attribute record
is missing from the routine's locals, and the file does
hold attribute records with the byte `$63`), the same check on TFW in
`Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwEveryLocalMatchesItsRecord`
(none missing),
and live by `Test.DPT.RefParams.TResultTests.TestBehindText…`
(`ASeed`, `Result` and `LCount` of `RsChars` behind the attribute
record).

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
| 6       | EBP   | RSI   |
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

Win32 number 6 is EBP: a routine without a frame has it as one more
register for a value that must survive a call. `PsFramelessMany` of
DebugTarget.ParamSlots begins `push ebx; push esi; push edi; push ebp;
add esp, -$0C`, computes `LFour` with `mov ebp, ebx; xor ebp, esi`, and
its record is `LFour 16 00 00 04 0C`. Pinned by
`Test.DPT.RefParams.TParamSlotTests.TestRecords32` (the number) and
`…TestFramelessLocals32` (the value, live).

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
  form `$066` / `$062` and a negative offset instead. A pushed
  parameter can have that form as well, with its positive offset
  ("Win32: the record names the slot" below); the scanner takes it for
  a register parameter (§6.61).
  `TI21Derived.SetBounds(ALeft, ATop, AWidth, AHeight)`:
  `Self 66 00 00 <T> F8`, `ALeft 66 00 00 04 F0`, `ATop 66 00 00 04 E8`,
  `AWidth 26 00 00 04 18` (+12), `AHeight 26 00 00 04 10` (+8). A
  stack-passed parameter takes **no register**: in
  `I21MixedParams(ARatio: Double; ACount: Integer)` the Double is
  `26 00 00 10 10` (+8) and `ACount` is the first register parameter
  (EAX).
* **Win64** — no form of its own. All memory offsets ≥ 0 count from the
  slot below the return address (the saved RBP of a routine that begins
  with `push rbp`, the first pushed register or the top of the
  allocation of any other): the four register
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

> **Consumer note — the anchor is the slot below the return address.**
> [`TDebugger.FrameAnchors`](DPT.Debugger.pas) (`CallerSlots`): on Win32
> that is where EBP points in a routine with a stack frame. On Win64 the
> unwind information of the image gives the slot of the return address
> ("Frames: where the offsets count from" below) — `AHeight` of
> `SetBounds` (one push, allocation N) is read from `[rbp + N + 48]`,
> the fifth parameter of `I21OptimizedSum` (three pushes, `N = $40`)
> from `[rbp + $80]`, that of `PsFramelessFive`, which does not set RBP
> (four pushes, `N = $28`), from `[rsp + $70]`. This is **not** the
> anchor of the routine's negative offsets (`Win64LocalsAnchorOffset`,
> §4.4) once a second register is saved, which is why the kind is kept
> apart from `lkBpRel`.
> `get_locals` reports the displacement from the bottom of the frame —
> the frame pointer, where the routine sets one, else RSP — in
> `bp_offset`, as for a register parameter in its home slot
> (`Test.DPT.RefParams.TParamSlotTests.TestSlots64` and
> `TestFrameless64` read the value at that displacement). A Win32
> routine without an EBP frame is declined (§6.57).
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
[`TDebugger.GetLocals`](DPT.Debugger.pas) reads the declared register
first ([`TryReadDeclaredParamRegister`](DPT.Debugger.pas)), whichever
it is: a callee-saved one the prologue moved the parameter to — the
only way to `AFour` and `AFive` above —, or a scratch register in a
routine that calls nothing. That need not be the register of the
parameter's position: `RsLeaf(ASeed: Integer): TRsTriple` of
DebugTarget.Results (Win64) receives the result pointer in RCX and
`ASeed` in RDX, and its records name RAX for `Result` (`16 00 00 28
00`; `mov rax, rcx` is the first instruction behind `push rbp; mov
rbp, rsp`) and RDX for `ASeed`. Only a parameter whose record names no
register, or one the debugger does not read (a floating-point
register), goes on: to the slot its record names, and — a record that
names no place — to the inbound register of the position. The declared
register comes first because such a parameter has no home slot, and a
scan for one finds stores that are something else: in `RpOptimized(var
ACount: Integer; var APoint: TRpPoint)` of DebugTarget.RefParams
(Win32, `ACount` in ESI, `APoint` in EDI) the scan of that time took
`mov [ebp-4], eax` of the body, which stores the result, for the spill
of the first parameter and a store of the routine behind it for the
second. Pinned by
`Test.DPT.RefParams.TestOtherForms…` and by
`Test.DPT.Issue21.TestStackParamsOfOptimizedRoutineLive32/64` (Win64
covers the three-push anchor of the stack parameter),
`Test.DPT.Rsm.SubRecords.TestOptimizedRoutineLive32/64` (`ASeed` in EBX
/ RBX) and `Test.DPT.RefParams.TResultTests.TestRegisters…` (`RsLeaf`
and the method `TRsHost.Corner`: scratch registers). At a routine's
first instruction a parameter the routine moves is not in its declared
register yet; there it is read from the register of its position
("Frames: where the offsets count from" below).

#### Win64: the record names the argument slot

Win64 gives every argument one slot: position N arrives in RCX / RDX /
R8 / R9 (XMM0..XMM3 for a floating-point value) and owns the home slot
at `+16 + 8 * N`; from position 4 on that slot is where the caller put
the argument. A memory-form record with such an offset names the
position; a register form does not (below).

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

**The list is laid out from the proc record.** What the records of the
parameters leave open, the proc record says: a routine is nested by its
payload header (§4.1, bit 0), it has a `Self` when its first parameter
record has that name — no parameter can be declared with it —, and it
has a pointer for its result when a `$23` record follows the declared
parameters. [`HandleParamRecord`](DPT.Rsm.Scanner.pas) gives the
positions in this order:

1. the frame of the routine around a nested one — no record;
   [`BeginProcScope`](DPT.Rsm.Scanner.pas) starts the count at 1;
2. `Self`;
3. the pointer for the result. Its record comes last, so the
   parameters read by then get their positions again when it arrives
   ([`PlaceWin64ResultPointer`](DPT.Rsm.Scanner.pas)). Under `safecall`
   it is the last argument, where its record stands;
4. the declared parameters in the order of their records. The hidden
   high index of an open array is one of them.

A record that names a home slot says the position by itself
([`Win64HomeSlotPosition`](DPT.Rsm.Scanner.pas)), and the count goes on
from it. A register form says nothing: an optimised routine keeps a
parameter in a register of its choice, which may be the parameter
register of another position (`Self` of `TInstHashMap.FreeInstItem` in
R8; `A`, `B`, `Epsilon` of an RTL comparison in XMM6, XMM7, XMM0).

No record has to name a slot for this. That is a parameter the routine
copies ("Value and `const` parameters passed as an address" below),
whose record names the copy — a negative offset —, and every parameter
of a routine compiled with optimisation, whose records name registers
and slots of its own. Fixture DebugTarget.EntryParams, Win64; the
routines marked `{$O+}` are compiled with optimisation:

| Routine | Records | Positions |
|---|---|---|
| `EpStdResult(AShort; ALast): TEpWide` | `AShort 66 00 00 28 F0`, `ALast … 40`, `$23 Result … 20` | result pointer 0, `AShort` 1, `ALast` 2 |
| `EpSafecallResult(AShort; ALast): TEpWide` | `AShort … F0`, `ALast … 30`, `$23 Result CD 02 00 00 22 40` | `AShort` 0, `ALast` 1, result pointer 2 |
| `TEpHost.Make(AShort; ALast): TEpWide` | `Self … 20`, `AShort … F0`, `ALast … 50`, `$23 Result … 30` | `Self` 0, result pointer 1, `AShort` 2, `ALast` 3 |
| nested `EpInnerFirst(AShort; ALast)` | `AShort … F0`, `ALast … 40` | parent frame 0, `AShort` 1, `ALast` 2 |
| `EpOptText(AFirst, ASecond): string`, `{$O+}` | `AFirst 26 00 00 02 E0`, `ASecond 26 00 00 02 E8`, `$23 Result 26 00 00 0C D0` | result pointer 0, `AFirst` 1, `ASecond` 2 |
| `TEpHost.OptName(AFirst, ASecond): string`, `{$O+}` | `Self 16 00 00 5A 02` (RCX), the others as `EpOptText` | `Self` 0, result pointer 1, `AFirst` 2, `ASecond` 3 |
| nested `EpOptInner(AFirst, ASecond): Integer`, `{$O+}` | `AFirst 16 00 00 02 0C` (RSI), `ASecond 16 00 00 02 0E` (RDI) | parent frame 0, `AFirst` 1, `ASecond` 2 |
| nested `EpOptInnerText(AFirst, ASecond): string`, `{$O+}` | as `EpOptText` | parent frame 0, result pointer 1, `AFirst` 2, `ASecond` 3 |
| `TEpHost.OptMake(AFirst, ASecond): TEpWide`, a static class function, `{$O+}` | `AFirst 16 00 00 02 0C` (RSI), `ASecond 16 00 00 02 0E` (RDI), `$23 Result 16 00 00 2E 06` (RBX) | result pointer 0, `AFirst` 1, `ASecond` 2 |
| `EpOptCopy(AWide: TEpWide; AFirst, ASecond): string`, `{$O+}` | `AWide 66 00 00 2E D0` (the copy), `AFirst 26 00 00 02 A0`, `ASecond 26 00 00 02 A8`, `$23 Result 26 00 00 0C 90` | result pointer 0, `AWide` 1, `AFirst` 2, `ASecond` 3 |

That the rule is the compiler's shows where a record does name a home
slot, which says the position without it: of the 6,121 parameter
records of the Win64 DebugTarget.rsm that name one, the rule gives all
but one the position of the slot (`TestLayoutOfTheWholeFile64`; the one
was a method without a body, whose records leave the pointer for its
result out — "A method without a body" below —, and with that pointer
counted the test has no exception left). The scanner used to count the
records and correct the count by a home slot further on and by a
register form that was a parameter register; against that, laying out
changed the positions in 206 routines of the file when measured — 103
functions with a result pointer whose parameters had been counted from
0, 80 nested routines (12 of them functions with a result pointer, off
by two), 18 methods whose `Self` a later record had moved to position 1
or 2, 2 routines whose parameters a register form had moved on, and 3
with a parameter the routine never reads, which takes its position
without a place (`06` form).

**A record without fields takes no position.** For a parameter of such
a type by value or as `const` nothing is passed, on Win64 under every
convention; its record names no place (`06`, `02` as `const`), and the
parameters behind it arrive one position earlier than their order says.
Fixture DebugTarget.EntryParams, Win64:

| Routine | Records | Positions |
|---|---|---|
| `EpEmptyConst(const AEmpty: TEpEmpty; AFirst, ASecond): Integer` — `EpEmptyStd` (by value, `stdcall`) alike | `AEmpty 02 00 00 2E 00`, `AFirst 66 00 00 02 20`, `ASecond 66 00 00 02 30` | `AFirst` 0 (+16), `ASecond` 1 (+24) |
| `EpEmptyText(AEmpty; AFirst, ASecond): string` | `AEmpty 06 00 00 2E 00`, `AFirst 66 00 00 02 30`, `ASecond 66 00 00 02 40`, `$23 Result 66 00 00 0C 20` | result pointer 0, `AFirst` 1, `ASecond` 2 |
| `EpOptEmpty(AEmpty; AFirst, ASecond): Integer`, `{$O+}` | `AEmpty 06 00 00 2E 00`, `AFirst 16 00 00 02 02` (RCX), `ASecond 16 00 00 02 04` (RDX) | `AFirst` 0, `ASecond` 1 |
| `EpOptEmptyText(AFirst; const AEmpty; ASecond): string`, `{$O+}` | `AFirst 26 00 00 02 E0`, `AEmpty 02 00 00 2E 00`, `ASecond 26 00 00 02 E8`, `$23 Result 26 00 00 0C D0` | result pointer 0, `AFirst` 1, `ASecond` 2 |
| `EpOptEmptySafe(AEmpty; AFirst, ASecond): string; safecall`, `{$O+}` | `AEmpty 06 00 00 2E 00`, `AFirst 26 00 00 02 C0`, `ASecond 26 00 00 02 C8`, `$23 Result 4D 02 00 00 0C D0` | `AFirst` 0, `ASecond` 1, result pointer 2 |
| `EpEmptyFar(AEmpty; AOne, ATwo, AThree, AFour: Integer; AOther: TEpEmpty; AWide: TEpWide): Integer` | `AEmpty 06 00 00 2E 00`, `AOne 66 00 00 02 20` … `AFour 66 00 00 02 50`, `AOther 06 00 00 2E 00`, `AWide 66 00 00 30 D0` (the copy) | `AOne` 0 … `AFour` 3, `AWide` 4: its address is in the slot at +48 |
| `EpOptEmptyVar(var AEmpty; AFirst, ASecond): Integer`, `{$O+}` | `$22 AEmpty 06 00 00 2E 00`, `AFirst 16 00 00 02 04` (RDX), `ASecond 16 00 00 02 10` (R8) | `AEmpty` 0, `AFirst` 1, `ASecond` 2 |

As `var` (or `out`) the address is passed, and the parameter takes its
position like any other — the last row; on Win32 it takes its register
as well.

That a type has no fields is in its definition, which the scanner does
not read while it reads the records; it gives such a parameter a
position like any other, and a home slot behind it sets the count right
again. Where none does — the optimised routines, and `AWide` of
`EpEmptyFar` behind `AOther` —
[`TParamPassing.Win64EntryPosition`](DPT.Debugger.ParamPassing.pas)
takes the records without fields out: from the parameter back to the
nearest record that names a home slot, each one passed by value in
front of it is one position less. The pointer for a result stands in
front of the declared parameters and has none in front of it, except
under `safecall`.
`TDebugger.ReadLocals` and `TryGetEntrySlot` ask it for a thread on the
first instruction of a routine; `TRsmLocal.RegParamIdx` itself stays
the position by the order of the records (§6.61).

Pinned by `TEntryParamTests` in
[Test.DPT.EntryParams.pas](../Test/Test.DPT.EntryParams.pas):

* `TestResultPointer64`, `TestFirstBehindHiddenArguments64` — the first
  four routines of the first table and the `cdecl`, `pascal` and
  `register` variants, paused on their `begin`, where `AShort` is read
  from the register of its position.
* `TestOptimised64`, `TestOptimisedOthers64` — the six routines
  compiled with optimisation, paused on their `begin`: every parameter
  has the value the caller passed. With the counting of before each
  showed the argument one position earlier, two earlier in
  `EpOptInnerText`.
* `TestEmptyRecords64`, `TestEmptyRecordsOthers64` — the routines
  with a record without fields, likewise. (`…32`: the same routines on
  Win32, where the record takes no register and, under `stdcall`, no
  slot — "Where a parameter is at the first instruction" below.
  `EpOptEmptyVar` was read one register late there until
  `Win32EntryRegisterPosition` left out only the record passed by
  value.)
* `TestPositionsByDeclaration64` — the positions of the tables for the
  routines whose records name no home slot and for `EpEmptyText` and
  `EpEmptyFar`, the pointer for the result among them, which no live
  test reads.
* `TestLayoutOfTheWholeFile64` — every routine of the Win64
  DebugTarget.rsm: the list laid out by the rule in the test itself
  against the home slots the records name and against the positions
  reader and `TParamPassing` give (34,969 parameters when written,
  6,121 records with a home slot, 233 nested routines, 1,109
  result pointers in front of the declared parameters, 10 records
  without fields).
* `TestParameterPositionsOfTheWholeFile64` — without the rule: in every
  routine the positions of the declared parameters ascend in the order
  of the records, none is the position of the result pointer, and a
  parameter whose record names a home slot has the position of that
  slot (19,513 parameters with a place when written, 116 of
  them copies right behind a result pointer).
* `TestPositionsInSyntheticStream64` — a made-up routine with the four
  records of `TList<T>.ExtractItem` (`Self` in RCX, `Value` in the home
  slot of position 2, `Direction` in R9, the result pointer in the home
  slot of position 1); the same records in front of every routine,
  where they belong to none; and a function with the records of
  `@StrLong` — `val` in RAX, `width` in R8 — and the pointer in the
  home slot of position 0: `val` 1, `width` 2.

On Win32 nothing shifts: the result pointer is passed behind the
declared parameters (`Result 66 00 00 35 03 E8` of `SrLabel`, spilled
from ECX to −12) and the parent frame on the stack. `RegParamIdx` of a
parameter that is not pushed is the number of such parameters in front
of it, in the order of the records —
`TestRegisterPositionsOfTheWholeFile32` holds that for the 32,056 of
the Win32 DebugTarget.rsm, among them 159 of nested routines, 2,692 in
routines with a result pointer and 219 behind a pushed parameter at +16
or above, an offset that names a home slot on Win64.

**A slot of the routine.** A memory form with a **negative** offset is
no argument slot: the routine stored the parameter among its own
locals, and the offset counts as that of a local does (§4.4).
`RsOptimized(ASeed: Integer): string` of DebugTarget.Results, compiled
with `{$O+}`, has `ASeed 26 00 00 02 E8` (−12) and `Result 26 00 00 08
D0` (−24); its prologue is `push rbp; push rbx; sub rsp, $48; mov rbp,
rsp; mov [rbp+$28], rcx; mov [rbp+$34], edx`. Such a record says
nothing about the position — here the order of the records (`ASeed`,
`Result`) is the reverse of the registers — and `GetLocals` needs none:
it reads the slot at the anchor of the locals plus the offset, in front
of the search for a spill, and reports the displacement from RBP
(`$34`, `$28`) in `bp_offset`. Before, it searched for the spill of the
counted position and showed the result pointer as `ASeed`. The Win64
DebugTarget.rsm has 1,657 parameter records in memory with a negative
offset.

On Win32 every record of a stored parameter names its slot; the next
section.

#### Win32: the record names the slot

A parameter record with a memory form and bit `$040` (`$066`; `$062`
for a `const` parameter) names the place the parameter is in while the
body runs. The offset counts like that of a local of the routine
(§4.4): from EBP in a routine with a frame, from ESP in one without.
`GetLocals` reads the parameter there and reports the offset of the
record in `bp_offset`; the position of the parameter among the
registers is not used. Fixture DebugTarget.ParamSlots, Win32:

| Routine | Records | Where |
|---|---|---|
| `PsAddressed(AValue: Double; ASeed: Integer)` | `AValue 66 00 00 06 10`, `ASeed 66 00 00 04 F8` | `AValue` at +8, the slot the caller pushed; `ASeed` at −4, stored from EAX |
| `PsEmptyFirst(const AEmpty: TPsEmpty; ATwin: Integer)` | `AEmpty 62 00 00 0E F8`, `ATwin 66 00 00 04 F8` | `ATwin` at −4, stored from EAX |
| `PsCopied(ASpan: TPsSpan; ASeed: Integer)` | `ASpan 66 00 00 0A F0`, `ASeed 66 00 00 04 E8` | `ASpan` at −8: the routine's copy; `ASeed` at −12, stored from EDX |
| `PsCopiedWide(AWide: TPsWide; ASeed: Integer)` | `AWide 66 00 00 0C C0`, `ASeed 66 00 00 04 F8` | `AWide` at −32: the copy; `ASeed` at −4 |
| `PsFrameless(ASkip, ASeed, AStep: Integer)`, `{$O+}`, no frame | `ASkip 16 00 00 04 08`, `ASeed 66 00 00 04 00`, `AStep 66 00 00 04 08` | `ASkip` in ESI; `ASeed` at [esp], `AStep` at [esp+4] |

* **A pushed parameter with the stored form.** A 32-bit caller pushes
  a `Double` or an `Int64`. The record is the classic one of a stack
  parameter where
  the routine only reads or changes it (`AValue 26 00 00 02 10` of
  `PsModified(AValue: Int64; AFlag: Boolean)`), and has the form `$066`
  with the same positive offset in `PsAddressed`, which passes the
  parameter on as a `var` parameter (`lea eax, [ebp+8]`). The runtime
  library has the shape too (`X 62 00 00 20 10` of `Int(const X:
  Extended)`). The scanner takes such a record for a register parameter
  and counts it, so `ASeed` has the position of EDX although it arrives
  in EAX (§6.61). `GetLocals` used to look for the store of the counted
  register in the prologue: it showed the content of a register as
  `AValue` and an address as `ASeed`.
* **A record without fields** takes no register either: `ATwin`
  arrives in EAX (`push ebp; mov ebp, esp; push ecx; mov [ebp-4], eax`)
  and was read as the second register parameter. That is the record
  passed by value or as `const`; as `var` its address is passed and
  takes a register (`AEmpty` of `EpOptEmptyVar` in
  DebugTarget.EntryParams, `$22 AEmpty 16 00 00 2C 00`: EAX, with
  `AFirst` in EDX and `ASecond` in ECX).
* **A record passed by value** that does not fit a register arrives as
  an address, and the routine copies it into its frame before the body
  (`mov esi, eax; lea edi, [ebp-8]; movsd; movsd` in `PsCopied`, `rep
  movsd` over six doublewords in `PsCopiedWide`). The record of the
  parameter — tag `$21`, not by reference, typed as the record — names
  the copy. The bytes there are the record as the routine sees it;
  the fixture changes the copy before the breakpoint, and the changed
  value is what is read. Before, the slot of the counted register was
  read, which is no place of the record. The copy is a variable in
  memory, and its fields are read at its address (§4.2 "Value and
  `const` parameters passed as an address").
* **A routine without a frame** counts from ESP, like its locals
  (`push ebx; push esi; add esp, -8; mov [esp+4], ecx; mov [esp], edx`
  in `PsFrameless`). `GetLocals` showed the registers the parameters
  arrived in, which the routine had long reused. That the offset is
  applied to the right register depends on the frame kind — consumer
  note "frameless (ESP-addressed) procedures" below.

The offset of every other stored parameter is the home slot the
prologue stores the register to (`Self 66 00 00 <T> F8`: `mov [ebp-4],
eax`). The debugger found that slot by a scan of the routine's first
bytes for the store of the register of the parameter's position, which
also told the width of the store; that scan is gone for 32-bit targets
(the width follows from the type, next section), and with it the scan
for a move into a callee-saved register, whose target the record names
as a register form. When both were compared over the stored
parameters of the Win32 fixture with a negative offset — once, with
the debugger attached — the scan agreed with the record for 2,230,
named another slot for 4 (`digCnt` of `EmitDigits`, `Precision` of
`@Str2Ext`, `Right` of `TTimeSpan.&op_Addition` and `&op_Subtraction`)
and found nothing for 21; where the prologue was read by hand (12
routines), the record was right.

A record that names no place — the parameters of the declaration of an
imported routine, such as `Handle` of `CloseHandle` (form `$006`) — is
read from the register of its position, as before.

Pinned by `Test.DPT.RefParams.TParamSlotTests`: `TestRecords32/64`
(the forms and offsets above, the home slots of the 64-bit file, the
size of the copied records), `TestSlots…` and `TestOptimized…` (the
values, live, with all eight bytes; `{$O+}` variants whose `Integer` is
kept in a register; `PsModified` as the shape that was read before),
`TestFrameless…32` (`PsFrameless` and `PsFramelessOne`, the reported
offsets 0 and 4). Without the rule 30 of the 114 tests on the
reference-parameter and issue-21 fixtures fail.

#### Win64: the home slot is read from the record

A Win64 parameter record with a memory form names the slot the
parameter is in while the body runs, like a Win32 one. An offset of 0
or more is the home slot — the slot of the parameter's position above
the return address, which the prologue stores the register to —, a
negative one a slot among the routine's locals, where the routine put
the parameter instead (`AOne 26 00 00 04 F0`, `ATwo 26 00 00 04 F8` of
`PsFramelessMany`, `{$O+}`: −8 and −4, without bit `$040`). Fixture
DebugTarget.ParamSlots, Win64, routines that do not set RBP:

| Routine | Prologue | Records | Where |
|---|---|---|---|
| `PsFrameless(ASkip, ASeed, AStep: Integer)` | `push rsi; push rbx; sub rsp, $28` | `ASkip 16 00 00 04 06`, `ASeed 66 00 00 04 30`, `AStep 66 00 00 04 40` | `ASkip` in RBX; `ASeed` +24 = `[rsp+$48]`, `AStep` +32 = `[rsp+$50]` |
| `PsFramelessFive(AOne .. AFive: Integer)` | four pushes, `sub rsp, $28` | `ATwo 66 00 00 04 30`, `AFive 26 00 00 04 60` | `ATwo` +24; `AFive` +48, pushed by the caller |
| `PsFramelessMany(AOne, ATwo, AThree: Integer)` | five pushes, `sub rsp, $30` | `AOne 26 00 00 04 F0`, `ATwo 26 00 00 04 F8` | slots of the routine: `[rsp+$28]`, `[rsp+$2C]` |
| `PsFramelessNoParam` | `push rbx; sub rsp, $30` | `LSpan 66 00 00 0E F0` | the local at −8 = `[rsp+$28]` |

`GetLocals` reads the slot from the anchors of the next section; the
position of the parameter among the registers is not used. Pinned by
`Test.DPT.RefParams.TParamSlotTests.TestRecords64` (the forms and
offsets), `TestFrameless64` / `TestFramelessRsmOnly64` and
`TestFramelessLocals64` / `…RsmOnly64` (the values, live). Before, the
first three routines showed other values for the parameters in memory
and the stack trace ended in them.

#### Frames: where the offsets count from

[`TDebugger.FrameAnchors`](DPT.Debugger.pas) gives, for the routine a
thread is paused in, the addresses the offsets of its records count
from: `Locals` for its locals and the parameters it stores in slots of
its own, `CallerSlots` for the slots its caller made — the stack-passed
parameters and, on Win64, the home slots.

* **Win32, routine with a frame** (`push ebp; mov ebp, esp` behind any
  leading pushes, [`ProcUsesEbpFrame`](DPT.Debugger.pas)): both are EBP.
* **Win32, routine without a frame**: the locals and stored parameters
  count from ESP; the slots of the caller are not worked out (§6.57).
* **Win64**: from the unwind information of the image, with or without
  RBP. `Locals` is the bottom of the frame plus `N and not 15` (N = the
  allocation of the prologue; consumer note "Win64 frame anchor"),
  `CallerSlots` the slot below the return address.

**The unwind information of a Win64 image.** This is not in the `.rsm`
but in the program file, and documented by Microsoft (x64 exception
handling). The exception directory — the fourth data directory of the
PE32+ optional header — is a table of 12-byte entries, one per routine,
sorted by address: first address, end, and the
offset of the routine's unwind information. That has four bytes
(version and flags, size of the prologue, number of slots, frame
register and its distance in units of 16) and then 2-byte slots, one
per step of the prologue with the code offset behind which the step is
done, listed from the last step to the first: a pushed register, an
allocation (the size in the slot, or in one or two slots behind it), the
frame pointer being set, a register stored to a slot instead of pushed.
[`TWin64UnwindTable.Unwind`](DPT.Win64.Unwind.pas) undoes the steps the
thread has passed and so finds the slot of the return address at every
address of the routine, inside the prologue too; it also restores the
registers the routine pushed or stored, which the frames above need.
Counted in the Win64 fixture image (8,093 entries): 10,212 pushes,
6,974 small and 207 large allocations, 3,940 routines that set a frame
pointer — always RBP, and with distance 0 in compiled Pascal; four C
routines of the delay-load helper have 32 to 128 —, 24 stores of an
XMM register. Nothing else occurs there: no register stored instead
of pushed, no allocation above 512 KB, no information that continues in
that of another routine, version 1 only. Information of another
version, or one that continues elsewhere, is declined: the routine has
no frame for the debugger then. So about half of the routines
do not set RBP, the runtime library's above all. RBP is pushed first
wherever it is set, and never pushed as a plain register.

Every routine has an entry, whether it changes RSP or not: 788 of the
fixture's entries list no step at all, and of the 7,266 symbols the
`.map` has in the code, the 873 without an entry are no routines — 662
class and type records, 175 jumps to imported routines (`FF 25`), and
36 helpers of delay-loaded imports and single jumps (`E9`) under the
names of abstract methods. In such a jump nothing is pushed, so
[`TDebugger.FrameAnchors`](DPT.Debugger.pas) takes RSP as the address
of the return address for code without an entry, and the slots of the
caller from there ("A method without a body"). The unwind information is what Windows
needs to handle exceptions, so the compiler writes it whatever the
options for optimisation, stack frames and debug information are; the
fixture mixes them as it is (its units with `{$O-}` and stack frames,
single routines with `{$O+}` and `{$STACKFRAMES OFF}`, the runtime
library as delivered). The same count over eight other 64-bit Delphi
images built in other ways — `DPT.exe`, `RsmDesk.exe`, the test
program, and `rtl370.bpl`, `vcl370.bpl`, `fmx370.bpl`, `coreide370.bpl`
and `bds.exe` of the IDE, 267,190 entries together — found version 1
only, no information that continues elsewhere, and besides the steps
of the fixture only one more: an XMM register stored with a short
offset (75 times). Between 4 and 175 routines per image set RBP with a
distance of 16 to 128; which routines these are was not looked up.

The system's unwinder does not go by this information everywhere: where
the code at the address is the routine's epilogue — it tells from the
bytes: pops, and a return or a jump away — it takes off what the
epilogue has left, counted from RSP. `TWin64UnwindTable` does not know
epilogues (§6.57). At an epilogue's first instruction the two agree,
RSP being where the frame pointer left it. Seen in two routines of the
test program's image that only jump to an imported routine, `push rbp;
mov rbp, rsp; pop rbp; jmp [rip+x]` (`55 48 89 E5 5D 48 FF 25 …`),
whose epilogue begins right behind the prologue: given another RSP
than the frame pointer says, the system counts from RSP there.

A routine with parameters and a local in memory got a frame pointer in
the fixture (`PsFramelessLocal`); one without parameters did not
(`PsFramelessNoParam`, and `PsFramelessWide` with an array of 256
bytes).

Pinned by `Test.DPT.Win64.Unwind`:
`TestEveryPrologueStepAgainstTheSystemUnwinder` maps the fixture image
into a buffer (nothing of it is run) and compares, for every entry,
before the first instruction and behind each step, the return address
and all sixteen registers with `RtlVirtualUnwind`;
`TestStepsNotInTheFixtureAgainstTheSystemUnwinder` does the same for a
made-up image of six routines with the steps the fixture lacks (the
large allocation, a register stored with a short and a long offset,
before and behind the frame pointer is set, a stored XMM register);
`TestUnknownUnwindInformationIsDeclined` for information this reader
does not follow (another version, a continuation, an unknown step),
where the registers must stay untouched;
`TestTheImageOfThisProgramAgainstTheSystemUnwinder` makes the
comparison over the image of the test program itself, which is built
with stack frames throughout and the runtime library with debug
information, is five times the fixture's size and has the stored XMM
register and the frame pointers with a distance;
`TestAnEpilogueRightBehindThePrologue` has the jump routine above in a
made-up image: the system counts from RSP there, and with RSP where the
frame pointer left it the reader agrees.

**Before the first instruction.** A breakpoint on the `begin` of a
routine and `step_into` stop there. No frame is built and no parameter
stored or moved, so:

* The return address is at `[ESP]` / `[RSP]`. The Win64 unwind
  information says so by itself (no step is passed); on Win32
  [`TryGetWin32TopFrame`](DPT.Debugger.pas) takes it from there. The
  stack trace used to skip the caller: it followed the frame pointer,
  which is still the caller's.
* The anchors are where they will be: on Win32 the slot below the
  return address for a routine with a frame, on Win64 the bottom of
  the frame the prologue will build. A parameter the caller pushed is
  in its slot already and is read as in the body.
* A register parameter is read from the register of its position,
  whatever place of the body its record names — a slot not written
  yet, or the register the body keeps it in (`AOne` of
  `PsFramelessFive` is recorded in ESI / RBX and arrives in EAX / RCX).
  On Win64 the
  position is `TRsmLocal.RegParamIdx`. On Win32 that count is off
  behind a record that takes no register (§6.61), so
  [`TParamPassing.Win32EntryRegisterPosition`](DPT.Debugger.ParamPassing.pas)
  counts again and leaves out every parameter the caller pushed
  ([`IsPushedByCaller`](DPT.Debugger.ParamPassing.pas): an offset of +8 or above in
  a routine with a frame, whether the record is the classic one of a
  stack parameter or has the stored form — in a routine without a
  frame such an offset is a slot of the routine, as `AThree 66 00 00 04
  10` of `PsFramelessThree`) and the record without fields that is not
  passed by reference. A record
  with fields that is passed by value takes a register, for its
  address (`ASpan` of `PsCopied`). That holds for the `register`
  convention; under the others nothing arrives in a register, and a
  parameter whose record does not name its pushed slot gets the slot
  from its neighbours ("Where a parameter is at the first instruction"
  below).
* On Win64 a `Single` or a `Double` passed by value — `Extended` is a
  `Double` there, in its type definition too — arrives in an XMM
  register, which the debugger does not read: no value
  ([`ArrivesInXmmRegister`](DPT.Debugger.ParamPassing.pas), from the definition of
  the type). A `Currency` is an integer and arrives in an integer
  register; so does the address of a `var` parameter of any type.

Pinned by `Test.DPT.RefParams.TParamSlotTests.TestAtBegin…` (four
routines on their `begin`: a pushed `Double` in front of an `Integer`,
a record without fields in front of one, five parameters, and an
`Integer`, a `Currency`, a `Single` and an `Extended`),
`TestFramelessLocals…` (`PsFramelessThree`), `TestCallees…` (a `Double`
by reference; an `Integer` behind a record passed by value, which takes
a register; a `Boolean` behind an `Int64` a 32-bit caller pushes, which
takes none) and `Test.DPT.ClosureSelf.TestObjectOfBody…` (`Self` on
the first line of a method). What is still wrong there: §6.57.

**The stack trace.** [`TDebugger.GetStackTrace`](DPT.Debugger.pas), Win64:
every frame of the image is taken off with the unwind information, the
registers carried from frame to frame, so a routine without RBP is a
frame like any other. The first frame outside the image is the last
one listed (§6.57): under the program's main block that is the one
frame of the system that started it. Win32: the EBP chain, except for
the frame the thread is in. At a routine's first instruction see above;
in a routine
without a frame the return address is at ESP plus what the prologue
put on the stack — 4 bytes per leading push and the `add esp, -N` behind
them (`83 C4 <N>` or `81 C4 <N as 32 bits>`: `PsFramelessWide` begins
`53 81 C4 00 FF FF FF`) —, and where EBP is among the pushed registers,
the chain goes on from the saved value (`PsFramelessMany`). That rests
on ESP not moving between the prologue and the pause, which holds at
the start of a statement. Checked over the Win32 fixture image without
running it: the depth of the prologue is that of the epilogue (pops
and `add esp, N` in front of `ret`) for 1,803 routines without a frame
and differs for 51 — assembler routines, constructors, and routines
with data behind their code; 104 of the agreeing routines push EBP as a
plain register. Before, the caller of such a routine was missing from
the trace, or the trace ended there. Pinned by the `ExpectCaller` /
`ExpectCallers` checks of `Test.DPT.RefParams.TParamSlotTests`
(`TestFrameless…`, `TestFramelessLocals…`, `TestAtBegin…`,
`TestCallees…`: the caller, the program's main block behind it, and on
Win64 exactly one frame behind that).

#### A value parameter is as wide as its type

The place of a register parameter is as wide as a register; a `Byte`,
a `Word` or, in a 64-bit program, an `Integer` fills a part of it, and
the bytes beside the value are something else. `RsNarrow(AByte: Byte;
AWord: Word; var ACount: Integer): string` of DebugTarget.Results,
compiled with `{$O+}`:

| | Win32 | Win64 |
|---|---|---|
| `AByte` | `16 00 00 1C 06` — EBX | `26 00 00 20 DA` — slot −19 |
| `AWord` | `66 00 00 1E FC` — home slot −2 | `26 00 00 22 DC` — slot −18 |
| `ACount` | `66 00 00 02 F0` — home slot −8 | `26 00 00 02 E0` — slot −16 |
| `Result` | `16 00 00 08 08` — ESI | `26 00 00 08 C0` — slot −32 |

With the arguments 112 (`$70`) and 5268 (`$1494`) the eight bytes read
for `AByte` were `70 F8 FD 00 …` on Win32 — the rest of EBX, as the
caller left EAX — and `70 94 14 …` on Win64: `AWord` and the address in
`ACount`, the neighbouring slots. `evaluate AByte` showed 112 all the
same, because it reads one byte of them; the bytes of `get_locals` were
wrong. `GetLocals` therefore clears what stands behind a value
parameter whose type has one, two or four bytes
([`ClearBehindNarrowValue`](DPT.Debugger.pas), the size from
[`TRsmReader.TypeSizeOf`](DPT.Rsm.Reader.pas)), wherever it read the
bytes from. A parameter passed by reference is left as read: its place
holds an address. Other sizes are left as well — no address and no
value passed through one has one, two or four bytes in a 64-bit
program, and in a 32-bit one four bytes are the whole register.

Pinned by `Test.DPT.RefParams.TResultTests.TestRegisters…` (`AByte`,
`AWord` and the `Integer` `ASeed` of `RsOptimized` with all eight
bytes; `ACount`, by reference, with its value and, on Win64, its slot)
and `…TestOddSize…` (a `const` record of three bytes, whose place holds
an address in a 64-bit program: all of it is kept; the `Integer` behind
it with all eight bytes on Win32 too).

A **floating-point** parameter among the first four arrives in an XMM
register and is stored to its home with `movss` / `movsd`. `GetLocals`
reads the home slot the record names, like that of every other
parameter, from the anchor of the stack-passed parameters (`ARatio 62
00 00 3D 03 30` of `SrConstParams`: +24).

Pinned by `Test.DPT.Rsm.SubRecords.TestParamsBehindHiddenParameterLive32/64`
(the three routines above and an optimised string function),
`…TestDeclaredRegisterFollowsPosition64` (of the parameters in a
parameter register further on than their order, all but six have the
`RegParamIdx` of that register — they stand behind a hidden argument;
the six the routine moved there itself, as `Self` of
`TInstHashMap.FreeInstItem` in R8),
`…TestConstAndVarParamsLive32/64` (the `Double`),
`Test.DPT.RefParams.TResultTests.TestRegisters64` (`ASeed` and `Result`
of `RsOptimized` in slots of the routine, and that the reported offset
leads to the slot) and `…TestEveryLocalMatchesItsRecord64` (the offsets
of the whole file).

#### By-reference parameters (tag `$22`)

The tag says what the place holds that the record names: with `$22` the
address of the value, with `$21` the value. Everything else is as in
any parameter record — the form, the type (the declared type, not a
pointer to it) and the location, which is where the reference is: a
frame slot, a pushed argument, or a register.
[`HandleParamRecord`](DPT.Rsm.Scanner.pas) keeps the fact as
`TRsmLocal.ByReference`.

Records of the fixture unit DebugTarget.RefParams (Win32 unless stated;
type numbers of the build at the time of writing):

| Parameter | Tag and bytes behind the name | Reading |
|---|---|---|
| `var AText: string` | `$22`  `66 00 00 06 F8` | the slot at −4 holds the reference |
| `out AOut: string`, pushed by the caller | `$22`  `4D 02 00 00 06 10` | form `$126`, +8 (Win64: `CD 02 00 00 06 70`) |
| `var AAny` — no type | `$22`  `66 00 00 3E F8` | one type number of the unit for the three parameters without a type |
| `out AAnyOut` | `$22`  `CD 02 00 00 3E F0` | |
| `const AAnyConst` | `$22`  `62 00 00 3E E8` | not assignable |
| `const [Ref] ACount: Integer` | `$22`  `E2 00 00 84 04 00 00 02 F8` | form `$0E2`: four bytes in front of the type (§6.102) |
| `var AItems: array of Integer` | `$22`  `66 00 00 44 F8`, then `21 01 '.' 62 00 00 46 F0` | open array: the reference is to the first element, the hidden high index follows as a value parameter |
| `const AFixed: array of Integer` | `$22`  `62 00 00 48 E8`, then `21 01 '.' 22 00 00 4A 18` | the same, not assignable |
| `var AShort: ShortString` | `$22`  `66 00 00 40 E8`, then `21 01 '.' 22 00 00 42 20` | a hidden value parameter follows here too; on Win64 its record names no location (`02 00 00 44 00`) and it still takes an argument slot |
| `var ACount: Integer` of `RpOptimized` (`{$O+}`) | `$22`  `16 00 00 02 08` | the reference is in ESI (Win64: `06`, RBX) |
| `Self` of `TRpCounter.Advance`, the method of a record | `$22`  `66 00 00 36 F8` | reference to the record |
| `Self` of `TRpHost.Take`, the method of a class | `$21`  `66 00 00 3A F8` | the object |

Every `out` parameter has the tag: none of the parameters with the
form bit `$100` in DebugTarget.rsm has `$21` (the bit also stands on
the `$23` record of a `safecall` function, below). A parameter passed
by value or as `const` has the tag `$21` also where the caller passes
the address of the value: there the declaration settles what the place
holds ("Value and `const` parameters passed as an address" below).

**`Self`.** Whether the `Self` of a method is a reference follows from
the definition of its type (§4.21). It is the value — tag `$21` — for a
class (`$46`), a metaclass (`$47`, class methods), an interface (`$54`)
and a pointer (`$45`: `Self: Pointer` of `TEqualityComparer<T>` and of
`@ObjSetup`); it is a reference — tag `$22` — for every other type, the
ones a method of a record, of an old-style object or of a helper works
on a value of: record `$4D`, object `$4E`, the ordinal ranges `$41` /
`$44` / `$51` / `$56`, enumeration `$43`, float `$49`, set `$4A`,
ShortString `$4B`, dynamic array `$58`, UnicodeString `$5B`. Counted on
the Win32 files: 4,903 `Self` of a class and 850 of a record in
DebugTarget.rsm, 382,797 and 32,429 in TFW.rsm, none against the rule
in either file or in the Win64 ones. A generic instance (`$5A`) is a
class or a record, and its `Self` has the tag of either (818 of 19,496
in TFW by reference); the audit takes those as the record has them.

> **Consumer note — the debugger follows the reference.**
> [`TDebugger.ReadLocals`](DPT.Debugger.pas) reads the register or the
> slot as for any parameter and then, for a `ByReference` one, reads
> behind it ([`FollowReference`](DPT.Debugger.pas)):
> `TLocalVar.ValueAddress` is the address the reference names and
> `RawBytes` are the first 8 bytes of the value there — none when
> nothing can be read at it. `BpOffset` stays the place of the
> reference. `get_locals` marks such a parameter with
> `"by_reference": true`; its `hex` is the value.
> `GetLocalAddress` answers with `ValueAddress`, so everything
> `evaluate` reads through an address — a string, a wide value, a set
> wider than a slot, the fields of a record — reads the value. In a
> field chain a by-reference parameter is a variable in memory and not
> an instance pointer in a register: `APoint.RpX` is read at the
> record, `ABox.FRpWidth` (`var ABox: TRpBox`, a class) through the
> object reference stored there. TD32 types such a parameter as a
> pointer to its declared type; `TryTd32DottedWalk` starts at
> `ValueAddress` for it, and for a whole name TD32 offers no formatter
> (`Td32TerminalFormatterName`), so the type is taken from the RSM as
> without TD32. A reference that leads nowhere has no value: `evaluate`
> says that the reference is nil, or names the address nothing can be
> read at. At a routine's first instruction the prologue has not stored
> the reference yet; it is read from the register of its position
> there (§4.2 "Frames: where the offsets count from").
>
> A parameter without a type has nothing to read its value as:
> `evaluate AAny` gives the bytes in its hint, and `type=int` reads
> them. An open array is read as its first elements in the same way
> (arrays have no formatter, §6.99); its high index is the parameter
> `.` behind it.

Pinned by [Test.DPT.RefParams.pas](../Test/Test.DPT.RefParams.pas) on
`DebugTarget.RefParams`, each for Win32 and Win64 and the live ones
with and without TD32; the expected values follow from the argument of
`RefParamsProbe`:

* `TestRecords…` — which parameters of the fixture routines are by
  reference, the hidden ones and those of `RpValues` (by value, among
  them a pointer and an object) not; in the whole file no local that is
  by reference without being a parameter.
* `TestSimpleTypes…` — `var` parameters of eight scalar types, of
  strings and a character, of a record, an object, a pointer, a set of
  one byte and a wide one, `out` parameters; the by-value parameters of
  `RpValues` as the leakage guard.
* `TestOtherForms…` — no type, `const [Ref]`, open arrays, references
  in registers.
* `TestRoutineKinds…` — next to the hidden result of a string function,
  in a nested routine, in the method of a record (its fields with and
  without `Self`) and of a class.
* `TestReferenceToNowhere…` — a nil reference and one to an address
  that cannot be read.
* `Test.DPT.Rsm.SubRecords.TestEveryLocalMatchesItsRecord32/64` and
  `Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwEveryLocalMatchesItsRecord`
  — the tag of every record, and the rule for `Self`, on the whole
  files.
* `Test.DPT.MCP.Server.TestMcpGetLocalsByReference` — `by_reference`
  in the answer of `get_locals`.

#### Value and `const` parameters passed as an address (tag `$21`)

A parameter passed by value or as `const` has the tag `$21` (but for
`const [Ref]`, a `const` open array and a parameter without a type,
which have `$22`, above). For some types the caller passes the address
of the value all the same. What the place holds that the record names
— a frame slot, a pushed argument, a register — then depends on what
the routine does with that address, and nothing in the record marks
it. Two things the record does say settle it:

* whether the parameter is `const` — the form bit `ASSIGNABLE`
  (`$004`) is clear: `62` / `22` / `12` against the `66` / `26` / `16`
  of a parameter passed by value;
* kind and size of its type — the definition the type number leads to
  (§4.21).

**What the caller passes** is the same for both kinds of parameter:

| Type (definition) | The caller passes the address |
|---|---|
| record `$4D`, object `$4E`, set `$4A`, array `$4C` | of one of more than 4 bytes; on Win64 of one of 3 bytes too. The calling convention makes exceptions: "Eight bytes on Win64" and "Pushed whole" below |
| instance of a generic record (`$5A`) | as a record |
| `Variant` `$53` | always |
| short string `$4B` | always, whatever its length |
| method pointer `$48` | on Win64 (16 bytes) |
| open array (`$4C` with the index range `0..-1`) | always, with the high index behind it |
| `Extended`, `Double`, `Currency`, `Int64`, procedure pointer | never |
| class instance, dynamic array, interface, string — generic instances of them too | never (the value is a reference by itself) |

**What the routine does with it** decides what the record names:

| Parameter | The routine | The place of the record holds |
|---|---|---|
| `const` | works through the address | the address |
| `const` short string of a declared length below 255 | copies the string into its frame | the string (the copy) |
| by value | copies the value into its frame before the body | the value (the copy) |
| open array by value | copies the elements below its frame and stores the address of the copy | the address — of the caller's elements before the copy, of the copy after |

So in the body of a routine the place of a `const` parameter of the
first table holds an address, and that of a parameter passed by value
never does (the open array apart). At the first instruction nothing is
stored or copied yet, and the register a parameter of the first table
arrived in holds the address for both kinds.

Measured in sessions on the fixture units DebugTarget.RecordParams and
DebugTarget.StructParams, Win32 and Win64. Every routine there gets
values that follow from one argument, and a routine with by-value
parameters changes them before the breakpoint, so that a copy is told
from the caller's variable:

* **Sizes.** Records of 1, 2, 3, 4, 5, 6, 7, 8, 12, 16 and 24 bytes,
  sets of 1, 2, 4, 5, 8 and 32, arrays of 1, 2, 3, 4, 5, 8 and 16,
  objects of 2, 3, 4, 5 and 16. Up to 4 bytes the caller passes the
  value in a register or pushes it — but for a record, array or object
  of 3 bytes on Win64, which is passed as its address (a 32-bit caller
  passes it as it is).
* **Eight bytes on Win64.** Under `register` and `pascal` a record as
  wide as a register is passed as its address all the same, `const` and
  by value: every shape measured — two Integers, one Int64, one
  pointer, one Double, one string, an Int64 in a generic record — and
  the sets and arrays of 8 bytes as well. Under `cdecl`, `stdcall` and
  `safecall` a record and an array of 8 bytes are passed as they are,
  in the register or the slot of their position, `const` and by value:
  `EpStdEights` of DebugTarget.EntryParams has `ARec8 66 00 00 2E 20`
  and `AArr8 … 50`, the home slots +16 and +40, where `EpRegEights` has
  the copies `… F0` and `… D0`. A set of 8 bytes is passed as its
  address there too (`ASet8 … F0`), and so are arrays of 5 and 16
  bytes and records of 3, 5 and 24. `EpStdEights` is read live;
  `EpCdeclEights` and `EpSafecallEights` have the same records, and
  `EpPascalEights` those of `EpRegEights`. Records of 1, 2 and 4 bytes
  are values under `stdcall` as under `register` (`EpStdSmall`). The
  scalar types of 8 bytes are values.
* **Pushed whole.** With `cdecl`, `stdcall` and `safecall` a 32-bit
  caller pushes a by-value record itself (one of 5 bytes takes 8, one
  of 24 its 24 bytes) and a by-value `Variant` (16 bytes), and the
  record of the parameter names the pushed bytes — a positive offset,
  no copy. A set, an array, an object and a short string passed by
  value are passed as their address under these conventions as well
  and copied by the routine: `EpStdEights` has `ARec8 66 00 00 2E 10`
  (+8, pushed) beside `ASet8 … F0`, `AObj8 … E0` and `AArr8 … D0`. A
  `const` one is pushed as its address there too. `pascal` passes
  everything as `register` does, only without the registers: a
  by-value record and Variant as their address, copied by the routine
  (`AWide` and `AVar` of `EpPascal` have negative offsets). (Until
  DebugTarget.EntryParams was measured this paragraph named `pascal`
  with the three.) `Extended` (a slot of 12 bytes) and a method
  pointer (8) are pushed whole, `const` or not — the method pointer
  under `stdcall` as well (`AEvent` of `EpStdSmall` and
  `EpStdSmallConst`, with `ALast` 8 bytes above it), where a 64-bit
  caller passes its address as under `register`.
* **Short strings.** `const AShort7: string[7]` has `62 00 00 52 EC`:
  the form of a `const` parameter and the negative offset of the copy,
  so its place holds the string — measured for `string[1]`, `string[7]`
  and `string[200]`. `ShortString` and `string[255]`, 256 bytes, are
  not copied, and their place holds the address. The form is the same
  `62` for both; the size in the definition tells them apart.
* **Conventions.** `register` and `pascal` pass alike, but for the
  registers. `cdecl`, `stdcall` and `safecall` differ from them in the
  two points above — on Win64 too, where the registers and slots are
  those of the one convention of the platform. Everything else is the
  same under all five, and for a method, whose `Self` takes the first
  register. The convention of a routine is in its definition record
  (§4.1 "Code size and tail").
* **In a register.** With optimisation the routine may keep a `const`
  parameter in the register it arrived in (`12`, `RvConstOpt`); the
  register then holds the address.
* **Generic instances.** The type number of such a parameter leads to
  the `$5A` definition, which has a size but says nothing of the kind;
  the instance's own definition (`InstanceNumber`, §4.21) does. An
  instance of a generic class, a dynamic array of the kind `TArray<T>`
  and a generic interface have a `$5A` of 8 bytes on Win64 as a generic
  record of that size has, and they are no addresses of a value.
* **The whole file.** On Win32 the distance between two pushed
  parameters is the width of the slot. In DebugTarget.rsm, RTL
  included, each `const` record, set, array and object of more than 4
  bytes that has a pushed neighbour takes 4 bytes, whatever its size
  (`const IID: TGUID` of `QueryInterface`, `const AFormatSettings:
  TFormatSettings`) — 47 at the time of writing; each of the 60 `const`
  floating-point numbers, Int64 and procedural values takes the width
  of its type (`Extended` 12, a method pointer 8); and each by-value
  record with a pushed place takes its own width (6, among them a
  record of 40 bytes in two thread-pool routines of the Windows API).
* **An object of 8 bytes on Win64.** Under `register` and `pascal` the
  two sides of the compiler disagree: the caller passes the address, `const` and by
  value, while the routine reads the object itself from the register's
  home slot (read off the code of an earlier fixture routine: `lea rcx,
  [rbp+550h]` at the call; `mov eax, [rbp+50h]` for the first field
  and `add dword ptr [rbp+58h], 1000` to change the by-value one in
  the routine), and the record names that slot: `AObj8 66 00 00 3A 40`
  (+32) of `EpRegEights`, between the copies of the record and of the
  array.
  Such a routine computes with the address. `EpRegEights`,
  `EpRegEightsConst`, `EpRegObjects`, `EpPascalEights` and
  `EpPascalEightsConst` return a sum over their
  parameters, and the sum has the low four bytes of the address in it
  where the first field of the object belongs. Under `cdecl`, `stdcall`
  and `safecall` the caller passes the object itself, and the two
  sides agree (`EpStdEights`, `EpStdObjects`). The debugger shows the
  parameter as the routine reads it: the bytes in its place, not what
  is behind them. Objects of 3 and 5 bytes are passed as their address
  on Win64 under both kinds of convention, and so are the larger ones
  measured (12 bytes under `stdcall`, 16 under `register`); on Win32 an
  object of more than 4 bytes always is, also where a record is pushed
  whole.

> **Consumer note — the debugger follows the address.**
> [`TParamPassing.PassedAsAddress`](DPT.Debugger.ParamPassing.pas)
> applies the two tables to a parameter, with the exceptions the
> calling convention makes. Where its place holds the address,
> [`ReadLocals`](DPT.Debugger.pas) reads behind it as for a `$22`
> parameter ([`FollowReference`](DPT.Debugger.pas)):
> `TLocalVar.ByReference` is true, `ValueAddress` the address of the
> value, `RawBytes` its first 8 bytes, and `get_locals` says
> `"by_reference": true`. `TRsmLocal.ByReference` stays what the tag
> says. A thread paused at the first instruction of a routine has the
> address in the register for a by-value parameter too; it is followed
> there, and the caller's value is shown until the routine has made its
> copy. An address is read at its full width also where the type is
> narrower (`string[1]` has 2 bytes).
>
> For every variable read from memory — a local, a pushed parameter, a
> parameter in its slot, the copy of one — `ValueAddress` is the
> address of the value, and [`GetLocalAddress`](DPT.Debugger.pas)
> answers with it; a value in a register has none. So the fields of a
> record parameter are reached whether it is passed by value (at the
> slot or the copy) or as `const` (at the caller's record), and a set
> wider than 8 bytes is read at its address. In a field chain a
> parameter with an address is a variable in memory; only what a
> register holds is taken for an instance pointer
> ([`EvaluateVariable`](DPT.Debugger.Evaluate.pas)).

Pinned by [Test.DPT.RecordParams.pas](../Test/Test.DPT.RecordParams.pas),
each for Win32 and Win64 and the live ones with and without TD32; the
expected bytes follow from the arguments of `RecordParamsProbe` and
`StructParamsProbe`, and every parameter is checked three ways —
whether it is reported as by reference, its first bytes, and all its
bytes at `ValueAddress`:

* `TRecordParamTests.TestConst…`, `TestValue…` — records of the sizes
  above in registers, behind four Integers on the stack, in a method,
  and with optimisation; fields through `evaluate` (`AEight.RvI8b`,
  `ANest.RvInner.RvI8b`, a string field).
* `TestStackConventions…` — `stdcall`, `cdecl`, `pascal`, `safecall`.
* `TestShapes…` — the records of 8 bytes of other shapes, of 4 bytes
  with a Single and a string, of 6 and 7 bytes.
* `TStructParamTests.TestSetsAndArrays…`, `TestStringsAndScalars…`,
  `TestGenericRecords…`, `TestOthers…` — the other rows of the first
  table, an open array passed by value (on the `begin` of its routine
  and behind the copy), the scalar types and, in `SvConstRefs`, an
  instance of a generic class, a dynamic array, an interface and a
  string as the guard against following too much.
* `TRecordParamTests.TestAtBegin…`, `TStructParamTests.TestAtBegin…` —
  paused on the `begin` of a routine: `const` and by-value records,
  short strings of both kinds, a Variant, an array of 3 bytes and a
  method pointer on Win64 behind the register they arrived in, the
  ones behind the registers behind the slot the caller pushed; what
  arrives as a value as that value.
* `Test.DPT.EntryParams.TEntryParamTests.TestEightsUnder…`,
  `TestObjects…`, `TestStdcallAndCdecl…`, `TestPascalAndSafecall…`,
  `TestConstUnderStackConventions…` — what the calling convention
  changes: records, sets, objects and arrays of 8 bytes and arrays of
  4, 5 and 16, by value and `const`, under `stdcall` and `register`;
  objects of 3, 5 and 8 bytes; a record of 24 bytes, a set, an array,
  a short string, a Variant and an object under each of `stdcall`,
  `cdecl`, `pascal` and `safecall`. The routines with the 8-byte types
  and the objects return a sum over their parameters, and the test
  compares it with the sum of the values it read.
  `TestEightsUnderPascal…` has the list of the 8-byte types under
  `pascal`, `TestSmallUnderStdcall…` records of 1, 2 and 4 bytes and a
  method pointer under `stdcall`.
* `Test.DPT.EntryParams.TEntryParamTests.TestCopiesOfTheWholeFile32/64`
  — the rule against the records of a whole file. A routine compiled
  without optimisation leaves a parameter that arrives as its value in
  the slot the caller has for it (Win64: the home slot of its position;
  Win32: the pushed slot), and the record names that slot; where the
  address is passed and the value copied, the record names the copy.
  So the record of a value parameter names a slot of the caller unless
  `PassedAsAddress` says "address, copied" — checked in every routine
  for the records that name such a slot, and for the others in the
  routines of the fixture program's own units that keep no variable in
  a register (on Win32 under the conventions that pass nothing in a
  register): an optimised routine keeps a parameter where it likes
  (`AFormatSettings` of `InternalTextToCurrency`, `const`, at −96 on
  Win64).
  4,980 parameters with 122 copies in the Win64 file when
  written, 45 of them under `cdecl`, `stdcall` and `safecall`; 1,272
  with 52 and 36 in the Win32 file. An open array passed by value is
  left out: its place holds an address before and after, in a slot of
  the caller (`meths` of `_MakeExtInstance`) or among the locals
  (`AOpen` of `EpStdOpen`).
* `TStructParamTests.TestSlotWidthsOfTheWholeFile32` — the slot widths
  of the whole Win32 file.
* `Test.DPT.Sets.TSetTests.TestParameters…` — a set of 14 bytes passed
  by value and one of 32 bytes passed as `const`, shown by their
  elements; `Test.DPT.RefParams.TResultTests.TestOddSize…` — a `const`
  record of 3 bytes on both platforms.

#### Where a parameter is at the first instruction

On the `begin` of a routine — where a step into it ends — nothing is
stored or copied yet, and every parameter is where the caller put it:
in a register or in a slot above the return address. For a parameter
the routine leaves in its slot the record names that slot. For one the
routine copies — passed as its address, by value — the record names
the copy, and no record names the slot the address is in. It follows
from the parameters around it.

**Win32.** The pushed parameters lie one behind the other, the lowest
at +8 from the slot below the return address. Their order depends on
the calling convention (§4.1 "Code size and tail"):

| Convention | In registers | From +8 upwards | The pointer for a result (`$23`) |
|---|---|---|---|
| `register` | the first three that fit one (EAX, EDX, ECX) | the others, the last declared first | the last argument: in a register that is free, else at +8 |
| `pascal` | none | all, the last declared first | the last argument, at +8 |
| `cdecl`, `stdcall` | none | all, the first declared first | the first argument, at +8 |
| `safecall` | none | all, the first declared first | the last argument, above the last declared parameter |

The record of the result pointer is the last of the parameter records
under every convention; only its slot differs. A parameter takes what
is pushed for it, rounded up to 4 bytes: 4 for an address — a `$22`
parameter, the result pointer, every parameter the caller passes the
address of — and else the size of its type (`Int64` and `Double` 8,
`Extended` 12, a record pushed whole its size). The frame of the
routine around a nested one is pushed in front of all parameters, above
them, and shifts none.

Fixture DebugTarget.EntryParams, Win32; in brackets the parameters
whose record names a copy, with the slot the address was read in:

| Routine | Slots |
|---|---|
| `EpRegBehind(AOne, ATwo, AThree: Integer; AWide: TEpWide; ALast: Integer)` | `ALast` +8, [`AWide`] +12 |
| `EpRegBetween(AOne, ATwo, AThree; AFirst: Int64; AWide; ASet: TEpSet32; ALast: Double)` | `ALast` +8, [`ASet`] +16, [`AWide`] +20, `AFirst` +24 |
| `EpRegAlone(AOne, ATwo, AThree; AWide; AVar: Variant; AShort: string[7])` | [`AShort`] +8, [`AVar`] +12, [`AWide`] +16 |
| `EpRegResult(AOne, ATwo, AThree; AWide): TEpWide` | `Result` +8, [`AWide`] +12 |
| `EpRegWidths(AOne, ATwo, AThree; AWide; AExt: Extended)` | `AExt` +8, [`AWide`] +20 |
| nested `EpInner(AOne, ATwo, AThree; AWide; ALast)` | `ALast` +8, [`AWide`] +12, parent frame +16 |
| `EpStd(AFirst: Integer; AWide; ASet; AArr: TEpArr8; AShort; AVar; AObj: TEpObj; ALast: Integer); stdcall` — `EpCdecl` and `EpSafecall` alike | `AFirst` +8, `AWide` +12 (24 bytes), [`ASet`] +36, [`AArr`] +40, [`AShort`] +44, `AVar` +48 (16 bytes), [`AObj`] +64, `ALast` +68 |
| `EpPascal`, the same list | `ALast` +8, [`AObj`] +12, [`AVar`] +16, [`AShort`] +20, [`AArr`] +24, [`ASet`] +28, [`AWide`] +32, `AFirst` +36 |
| `EpStdWidths(AExt: Extended; AShort); stdcall` | `AExt` +8, [`AShort`] +20 |
| `EpStdOpen(AFirst; AOpen: array of Integer; ALast); stdcall` | `AFirst` +8, `AOpen` +12, its high index +16, `ALast` +20 |
| `EpStdResult(AShort; ALast: Integer): TEpWide; stdcall` — `EpCdeclResult` alike | `Result` +8, [`AShort`] +12, `ALast` +16 |
| `EpPascalResult`, the same list | `Result` +8, `ALast` +12, [`AShort`] +16 |
| `EpSafecallResult`, the same list | [`AShort`] +8, `ALast` +12, `Result` +16 |

A record without fields pushes nothing: under `stdcall` the parameters
behind it lie where they would without it (`EpEmptyStd(AEmpty: TEpEmpty;
AFirst, ASecond): Integer; stdcall` — `AFirst` +8, `ASecond` +12; the
record of `AEmpty`, `66 00 00 2C F8`, names −4, the slot the routine
has for its result). `Win32PushedWidth` is 0 for it.

**Win64.** Every argument has the slot of its position, +16 + 8 ·
position, whatever the convention, and the first four arrive in
registers. The position follows from the proc record and the order of
the parameter records ("Win64: the record names the argument slot").

> **Consumer note.**
> [`TParamPassing.TryGetEntrySlot`](DPT.Debugger.ParamPassing.pas)
> gives the slot of a parameter whose record does not name it. On
> Win32 it goes through the pushed parameters from the lowest slot
> upwards ([`Win32SlotOrder`](DPT.Debugger.ParamPassing.pas)) and adds
> the width of each ([`Win32PushedWidth`](DPT.Debugger.ParamPassing.pas)),
> from +8 alone: the slots other records name are not looked at, and
> the sum agrees with every one of them in the fixture file. Under
> `register` no parameter in a register stands below one whose slot is
> asked for — its address would fit a register, so the three were taken
> when it was reached, and every parameter behind it is pushed. On
> Win64 it is the slot of the position
> ([`Win64EntryPosition`](DPT.Debugger.ParamPassing.pas)), from position
> 4 on.
> [`TDebugger.ReadLocals`](DPT.Debugger.pas) asks it for a thread on
> the first instruction of a routine and reads the slot; where the
> slot holds an address the value behind it is shown, the caller's,
> until the routine has made its copy. Under `cdecl`, `stdcall`,
> `safecall` and `pascal` no parameter of a 32-bit routine is read from
> a register any more.
>
> Not reached: a 32-bit routine without an EBP frame (§6.57). The
> parameters of an imported routine, whose records name no place
> (§6.61), get their slots by the same rule; no test stops in one.

Pinned by `TEntryParamTests` in
[Test.DPT.EntryParams.pas](../Test/Test.DPT.EntryParams.pas), each for
Win32 and Win64 and the live ones with and without TD32; every value
follows from the argument of `EntryParamsProbe`:

* `TestRegisterConvention…`, `TestRegisterConventionOthers…` — the
  first six routines of the table on their `begin`.
* `TestStdcallAndCdecl…`, `TestPascalAndSafecall…`,
  `TestConstUnderStackConventions…`, `TestSingleParameter…`,
  `TestWidthsUnderStdcall…` — the routines of the other conventions on
  their `begin` and in the body, where the by-value parameters are the
  copies the routine changed.
* `TestResultPointer…`, `TestFirstBehindHiddenArguments…` — the result
  pointer under each convention, behind `Self`, and the parent frame.
* `TestPushedSlotsOfTheWholeFile32` — every routine of the Win32
  DebugTarget.rsm that builds a frame: going up from +8 in the order of
  `Win32SlotOrder`, each record that names a pushed slot names the one
  the widths below it add up to, with what is pushed for each parameter
  in between whose record names no pushed slot — 4 bytes for a copy,
  none for a record without fields. 1,437 such records when written
  (1,227 `register`, 148 `stdcall`, 23 `cdecl`, 20 `pascal`, 19
  `safecall`), 117 of them above a copy. `TryGetEntrySlot` counts the
  same way and from +8 alone, without looking at a slot a record
  names; the test holds that it works out no slot for a parameter
  whose record names one, nor for one that arrives in a register.
* `TestSlotsBehindTheRegistersOfTheWholeFile64` — a Win64 parameter
  behind a copy that is behind the registers sits one slot above the
  slot worked out for the copy.

#### The hidden result parameter (tag `$23`)

A function whose result does not come back in a register writes it
through a pointer its caller passes: a hidden parameter. Its record has
the tag `$23`, the name `Result`, the declared type of the result and,
as its location, the place of the pointer — as a `$22` record names the
place of a reference. It stands behind the declared parameters.
[`HandleParamRecord`](DPT.Rsm.Scanner.pas) reads it like them and sets
`ByReference`, so the consumer note of "By-reference parameters" holds
for it: `get_locals` has `Result` with `"by_reference": true` and the
bytes of the value, and `evaluate Result` and `evaluate Result.Field`
read the value. Until the tag was dispatched the bytes were walked
singly and such a function had no `Result` among its locals.

In the fixture unit DebugTarget.Results the result has the tag for the
types `string`, `AnsiString`, `ShortString`, `WideString`, a record of
12 bytes, a set of 14 bytes, a dynamic and a static array, an
interface, a `Variant` and a method pointer. An `Integer` result is a
local of the routine (`$20 Result`), and so is a record of 8 bytes in
the Win64 file, where it comes back in RAX; the Win32 file has `$23`
for that record.

Where the pointer is (bytes behind the name):

| Function | Win32 | Win64 |
|---|---|---|
| `RsText(ASeed): string` | `ASeed 66 00 00 02 F8`, `Result 66 00 00 08 F0` — behind the parameter: arrives in EDX, spilled to −8 | `ASeed 66 00 00 02 30`, `Result 66 00 00 08 20` — in front of it: slot +16, `ASeed` +24 |
| `RsThree(AFirst, ASecond, AThird): string` | `Result 26 00 00 08 10` — the three registers are taken, the caller pushed it (+8) | `Result … 20` (+16), the parameters +24 .. +40 |
| `TRsHost.Name: string` | `Self … F8`, `Result … F0` | `Self … 20`, `Result … 30`: behind `Self` |
| nested `Inner(AAdd): string` | `AAdd … F8`, `Result … F0`; the parent frame is pushed | `AAdd … 40`, `Result … 30`: behind the parent frame, which has +16 and no record |
| `RsOptimized(ASeed): string`, `{$O+}` | `ASeed 16 00 00 02 0A` (EDI), `Result 16 00 00 08 08` (ESI) | `ASeed 26 00 00 02 E8`, `Result 26 00 00 08 D0`: slots of the routine ("Win64: the record names the argument slot") |
| `RsLeaf(ASeed): TRsTriple`, `{$O+}`, calls nothing | `ASeed … 00` (EAX), `Result 16 00 00 24 02` (EDX): where they arrived | `ASeed … 04` (RDX), `Result 16 00 00 28 00` (RAX): moved there from RCX |
| `RsSafe(ASeed): Integer; safecall` | `ASeed 26 00 00 02 10`, `Result 4D 02 00 00 02 18` | `ASeed 66 00 00 02 20`, `Result CD 02 00 00 02 30` |

So the pointer follows the declared parameters on Win32 — its position
among the register parameters is the one the scanner counts — and
stands in front of them on Win64, behind `Self` and the parent frame of
a nested routine. The scanner does not need the position there: the
record names the argument slot, a slot of the routine or a register.
(The declared parameters behind it need it, where their own records
name a copy: "Win64: the record names the argument slot".)

That is the `register` convention. Under `cdecl` and `stdcall` the
pointer is the first argument on both platforms — `Result 26 00 00 22
10` (+8) of `EpStdResult` in DebugTarget.EntryParams, Win32, with the
declared parameters above it —, under `pascal` the last one pushed on
Win32 (+8 as well, the declared parameters above it in reverse) and
the first on Win64; `safecall` is the row of the table.

A **`safecall`** function hands its caller the code of an error, and
every result, an `Integer` too, goes through the hidden parameter. Its
record has the form bit `$100` of an `out` parameter (`$126` / `$166`),
and on Win64 the pointer is behind the declared parameters as well
(+24, `ASeed` +16). TFW.rsm has 771 such records in either file.

A function without a declared parameter has the result record as the
first of its scope (`RsNone`); it opens the scope for the closing `$63`
like any parameter record (`FScanSeenLocalSinceProc`).

**Where the records are.** The bytes `23 06 'Result'` occur 1,387 times
in DebugTarget.rsm (Win32; 1,311 in the Win64 file). 1,157 (1,092) are
locals of a routine. 208 (197) stand behind a repeated record of a
routine that is already known, whose sub-records the scanner discards
(§4.1 "Duplicate-name handling"), 20 behind a reference record that the
definition of the routine replaced later, and 2 between `$6A` and `$6B`
where no routine scope is open (§6.73). Every record with the tag that
the reader keeps is named `Result`. TFW.rsm has 99,529 result records
in the Win32 file and 98,468 in the Win64 file; there 2 and 1 byte runs
with the tag and another name follow the grammar by chance (§6.103).

At a function's first instruction the pointer is not in the place the
record names yet. `GetLocals` reads a register parameter from the
register of its position there (§4.2 "Frames: where the offsets count
from"). `Test.DPT.EntryParams.TEntryParamTests.TestResultPointer…` and
`TestFirstBehindHiddenArguments…` stop on the `begin` of functions
with a result pointer and read the declared parameters around it; what
is behind the pointer is not asserted there.

Pinned by `TResultTests` in
[Test.DPT.RefParams.pas](../Test/Test.DPT.RefParams.pas) on
`DebugTarget.Results`, each for Win32 and Win64 and the live ones with
and without TD32; the expected values follow from the argument of
`ResultsProbe`:

* `TestRecords…` — which functions of the fixture have a result record
  and which a local; over the whole file every record with the tag is a
  parameter by reference named `Result`.
* `TestTexts…` — the four string types. `TestStructs…` — a record with
  its fields, a wide set, a dynamic and a static array (their first
  elements in the hint; arrays have no formatter, §6.99).
* `TestPlaces…` — pushed by the caller, behind `Self`, in a method with
  parameters, in a nested function.
* `TestOddSize…` — behind a `const` record of three bytes.
* `TestOthers…` — a record of 8 bytes, a class method, an `Integer`
  result as the leakage guard (a local, not by reference), a `safecall`
  function.
* `TestRegisters…` — compiled with optimisation: in a callee-saved
  register, in a slot of the routine, in the scratch register of a
  function and of a method that call nothing, and behind a `Byte`, a
  `Word` and a `var` parameter.
* `Test.DPT.Rsm.SubRecords.TestEveryLocalMatchesItsRecord32/64` and
  `Test.DPT.Rsm.Taifun.TRsmTfwTests.TestTfwEveryLocalMatchesItsRecord`
  — the tag, the name and the `out` bit of every result record of the
  whole files.
* `Test.DPT.MCP.Server.TestMcpGetLocalsResult` — `Result` in the answer
  of `get_locals`, and `evaluate Result.RsB`.

#### A method without a body

An abstract method has a proc record with parameter records, an
address and a code size, but the compiler compiled no body for it.
What the record says, and what it leaves out:

* **The proc record says that there is no body**: bit `$20` of its
  attributes (§4.1). The code at its address is one jump, `E9 <rel32>`,
  to `@AbstractError` of the run-time library (code size 5, `0A`). No
  other routine of the file is that jump, and every routine that is
  has the bit: 40 in each DebugTarget.rsm when counted
  (`TStrings.Get`, `TEncoding.GetPreamble`, `TRttiInvokableType.Invoke`,
  the twelve of the fixture, …). The address of the stub stands in the
  run-time type information of the class, not in its virtual method
  table, which has `@AbstractError` itself: a virtual call does not
  come by the stub, `inherited AbstractMethod(...)` in an override
  does. The stub has no source line.
* **The parameter records are those of a declaration.** A parameter in
  a register names no place (`06 00 00 … 00`, `02 00 00 … 00`); one
  the caller passes on the stack names its slot, counted from the slot
  below the return address as in a compiled routine. Under `safecall`
  on Win32 no record names a place.
* **There is no `$23` record**, whatever the result is. The slots the
  records name are counted with the pointer all the same:

```
Win64   TRtBase.AbsFar(AOne, ATwo, AThree, AFour: Integer): string; virtual; abstract;
$21 Self    06 00 00 E6 00      no place
$21 AOne    06 00 00 06 00      no place
$21 ATwo    06 00 00 06 00      no place
$21 AThree  26 00 00 06 60      +48, the home slot of position 4
$21 AFour   26 00 00 06 70      +56, position 5

Win32   TRtBase.AbsStd(AOne, ATwo: Integer): string; virtual; stdcall; abstract;
$21 Self    26 00 00 E4 18      +12
$21 AOne    26 00 00 06 20      +16
$21 ATwo    26 00 00 06 28      +20     (the pointer is at +8)
```

So the argument list is `Self`, the pointer, then what is declared —
`AThree` is the fifth argument, not the fourth —, and whether there is
a pointer has to come from the result type of the proc record.

**Which results go through a pointer.**
[`TParamPassing.ReturnsThroughPointer`](DPT.Debugger.ParamPassing.pas)
says it from the definition of the result type (§4.21) and the calling
convention:

| Result | Through a pointer |
|---|---|
| none (the type `$40` a procedure names) | no |
| any, under `safecall` | yes — the register has the `HRESULT` |
| long strings `$52` `$55` `$5B`, ShortString `$4B`, Variant `$53`, interface and method reference `$54`, dynamic array `$58` | yes |
| procedural type `$48` | when it is wider than a pointer: a method pointer |
| record `$4D`, object `$4E`, static array `$4C`, set `$4A` | unless it is of 1, 2 or 4 bytes — on Win64 of 8 as well — and nothing in it is initialised, finalised or copied by a routine |
| `Real48` | on Win64, not on Win32 |
| instance of a generic type `$5A` | as the definition it stands for |
| everything else | no |

A set of five to eight bytes has a definition of eight bytes on Win64
and comes back in the register there. Under `stdcall`, `cdecl` and
`pascal` the table holds unchanged in the fixture (records of 3, 4 and
8 bytes, a record with a string, an `Int64`, a `Double`, a set of 8
bytes and a method pointer under each).

What "nothing in it is initialised, finalised or copied by a routine"
means is [`TRsmReader.TypeNeedsFinalization`](DPT.Rsm.Reader.pas): a
long string, a Variant, an interface, a dynamic array; a static array
of such a type; an old-style object with a field of one (a property
of such a type is no field: `TRtPropObj`); and a record whose
definition says so in its head — the flags of §4.21 "The head of a
record definition" (`TRsmRecordFlag.MANAGED`): a field of such a type,
or one of the operators `Initialize`, `Finalize` and `Assign`. A
record of four bytes with `class operator Assign` alone is returned
through a pointer; one with `class operator Equal` or a method is not.

That the rule is the compiler's shows on the routines that do have a
body: each has a `$23` record exactly when the rule says a pointer —
6,582 routines of the Win32 DebugTarget.rsm (767 of them with a
pointer) and 6,860 of the Win64 one (727) when counted, without an
exception.

> **Consumer note.**
> [`TParamPassing.Win64EntryPosition`](DPT.Debugger.ParamPassing.pas)
> counts the pointer of a method without a body
> ([`HasNoBody`](DPT.Debugger.ParamPassing.pas)) behind `Self` when
> neither the record asked for nor one in front of it names a home
> slot; under `safecall` the pointer is the last argument and moves
> nothing. Win32 needs no such step: under `register` the pointer is
> the last argument, and the pushed slots are in the records.
> [`TDebugger.FrameAnchors`](DPT.Debugger.pas) gives the slots of the
> caller at the first instruction of such a method — on Win32 the
> stub is taken as a routine with a frame, whose first instruction has
> the return address at ESP; on Win64 the image has no unwind
> information for the stub, and code without any has pushed nothing:
> RSP points to the return address ("Frames: where the offsets count
> from" — every compiled routine has an entry, and what has none and a
> proc record with parameters is a single jump).
> Before this the pushed parameters of such a method were not read on
> either platform, and on Win64 those behind the pointer were read one
> register early.
>
> No pause of DPT comes by itself to the stub: it has no line for a
> breakpoint, and a step into code without lines runs on to the return
> (`@AbstractError` raises). The tests stop there with a breakpoint on
> the address.

Pinned by `TReturnTypeTests` in
[Test.DPT.ReturnTypes.pas](../Test/Test.DPT.ReturnTypes.pas), each for
Win32 and Win64 (fixture unit DebugTarget.ReturnTypes: 108 functions
`RtRet…`, one for each kind of result, a procedure under `safecall`,
and `TRtBase` with twelve abstract methods its descendant reaches
through `inherited`):

* `TestAbstractWithStringResult…`, `…WithRegisterResult…`,
  `…WithRecordResult…`, `TestAbstractOfOtherKinds…` — live, with and
  without TD32: every parameter of the twelve methods at the stub —
  behind a string, a record of 16 bytes and a record with a string as
  result, with an `Integer`, no result and a record of 8 bytes, a
  class method, an open array with its high index, `safecall`,
  `stdcall` and `dynamic`, parameters in registers and pushed ones.
  Each value follows from the argument of `ReturnTypesProbe`.
* `TestPositionsOfAbstractMethods64` — the positions of all of them,
  written out.
* `TestRuleOfTheWholeFile…` — the rule against the `$23` records of
  every routine with a body.
* `TestReturnCells…` — the fixture functions by name: through a
  pointer on both platforms, in a register on both, and those that
  differ.
* `TestTypesToFinalise…`, `TestRecordFlags…` — what is finalised, and
  the flags of the fixture records.
* `TestAbstractBitOfTheWholeFile…` — the bit against the code of every
  routine of the image.
* `Test.DPT.EntryParams.TEntryParamTests.TestLayoutOfTheWholeFile64` —
  the home slots the methods without a body name behind a pointer that
  has no record.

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

[`TRsmScanner.HandleParamRecord`](DPT.Rsm.Scanner.pas) reads `$21`,
`$22` and `$23` alike and stores a `TRsmLocal` with the record's `Form`
and `TypeIdx`, and with `ByReference` for the tags `$22` and `$23`:

* stack-passed ("Stack-passed parameters" above) — `Kind =
  lkStackParam`, the offset in `BpOffset`;
* otherwise — `Kind = lkRegister`, `RegParamIdx` = its position among
  the routine's register parameters (on Win64: its argument slot); a
  register form adds the number in `CpuRegIndex`, a memory form its
  offset in `BpOffset` — the home slot the prologue spills it to or, on
  Win64 with a negative offset, a slot of the routine; a record without
  a location (imported and assembler routines) adds neither.

Behind the record it passes over an attribute record ("The attribute
record behind a record" above), as `HandleLocalRecord` does.

An open array takes two positions. Its hidden high index is a parameter
record of its own, named `.` (`AItems 62 00 00 59 03 F8`, then `21 01
'.' 62 00 00 5D 03 F0` in `SrSum`), so it takes its position like any
other record. A `var` parameter of the type `ShortString` has such a
record behind it as well ("By-reference parameters" above).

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

> **Consumer note — a register parameter is read from the home its
> record names.** Delphi receives `Self` and the leading scalar params
> in EAX/EDX/ECX (Win32) or RCX/RDX/R8/R9 (Win64), but a method *with a
> stack frame* immediately spills each to a frame home in the prologue
> and reloads it from there for every later access. So at any PC past
> the prologue the live register is **stale** — reading it yields
> whatever the body last computed (the original `evaluate Self.FAd` →
> wrong pointer on TFW's `TFormAd`). The record names the home (`Self 66
> 00 00 51 03 F8`: −4) and the scanner keeps it in `TRsmLocal.BpOffset`.
> `GetLocals` reads the parameter there on both platforms (§4.2 "Win32:
> the record names the slot", "Win64: the home slot is read from the
> record"). A record that names no place falls back to the register of
> the position. Pinned by
> `Test.DPT.MCP.Server.TestMcpEvaluateSelfFromSpillHomeAfterRegisterClobber`.
>
> **This covers value-typed register params too, not just `Self`.** A
> `const String` param (a pointer-sized reference in EDX/ECX) reads back
> correctly at a post-clobber PC because `GetLocals` sources its bytes from
> the home slot and `evaluate … (string)` dereferences that pointer (it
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
> following `mov ebp,esp` ⇒ EBP frame, anything else ⇒ no frame), and
> `GetLocals` / `GetLocalAddress` read frameless locals off **ESP** (the
> frame bottom = `Regs.Esp` at a statement-boundary PC) instead of EBP.
> Pinned by `Test.DPT.MCP.Server.TestMcpEvaluateFramelessProcLocalsDecoded`
> (the `DebugTarget.dpr` `TFramelessHost.Probe` fixture, built
> `{$STACKFRAMES OFF}{$O+}` with six live `Int64` locals so the overflow
> spills to `[esp+N]`).
>
> **A routine has a frame only when it sets EBP.** At first a routine
> counted as frameless only when an allocation (`sub esp` / `add esp,
> -N`) followed its pushes, and every other prologue as one with a
> frame. But a routine that needs a single slot makes room for it with
> a push: `PsFramelessOne(ASkip, ASeed: Integer)` of
> DebugTarget.ParamSlots begins `53 56 51 89 14 24` — `push ebx; push
> esi; push ecx; mov [esp], edx` — and its `ASeed` (`66 00 00 04 00`,
> offset 0) was read from the frame of the caller. Counted once over
> the Win32 fixture with the debugger attached: of 6,371 routines with
> code 2,313 set EBP; the earlier rule took some 5,850 for routines with
> a frame, and with it 121 locals and 311 stored parameters whose offsets
> count from ESP were read from EBP (`Result` of `AllocateLargeBlock`,
> `LBytesWritten` of `ShowMessage`, `Self` of
> `TExtended80Rec.GetBytes`). With the rule as it is, no local of a
> routine with a frame has an offset that is not negative (3,181
> locals), and the routines without one have 946 locals and 608 stored
> parameters at offset 0 and above; one local and three parameters
> have a negative offset there, all in routines whose name occurs
> twice (`WriteUTF8Str`, `WriteByte`, `ReadComponentRes` — the address
> taken for the count may be that of the namesake, §6.39). Pinned by
> `Test.DPT.RefParams.TParamSlotTests.TestFrameless…32`.
>
> **Register parameters in such a proc are moved into a callee-saved
> register, not a frame slot** (`mov esi,eax` = Self → ESI, `mov ebx,edx`
> = 2nd param → EBX), so the live inbound register is stale once the body
> reuses it. The record of the parameter names that register with a
> register form (`ASkip 16 00 00 04 08` of `PsFrameless`: ESI), and
> `GetLocals` reads it there (§4.2 "Register-declared parameters"). A
> scan of the prologue for the move, which did this before the form was
> read, was removed when no test needed it any more.
> Pinned by `Test.DPT.MCP.Server.TestMcpEvaluateFramelessRegParamFromCalleeSavedSpill`
> (`Self` → ESI, EAX clobbered before the BP).
>
> **Sub-4-byte register params are spilled to memory with a NARROW
> store** even in a normal EBP frame — `mov [ebp-NN],dl` = `88 55 NN`
> (byte), `66 89 55 NN` (word). The slot is the one the record names
> (−5 for a `Byte`), and what stands behind the value in the eight
> bytes read is cleared by the size of the type (§4.2 "A value
> parameter is as wide as its type"), so a
> `Byte`/`Word`/`Boolean`/`enum` param reads back clean (e.g. `199 =
> 0x000000C7`) instead of leaking the inbound register's stale high bytes
> (`0x00B9FDC7`). Pinned by
> `Test.DPT.MCP.Server.TestMcpEvaluateByteParamFromMemorySpill`.
>
> **Win64: the home slot is read from the record.** The home slot of a
> register parameter used to be searched in the code: a decoder of the
> prologue (`push rbp`, further pushes, `sub rsp,N`, `mov rbp,rsp`, then
> the run of `mov [rbp+disp],reg` stores) and, where it found nothing, a
> search of the routine's first 96 bytes for a store of the inbound
> register. Both are gone. The record names the slot (`ALevel 66 00 00
> 04 20`: +16), and `GetLocals` reads it from the anchor of the caller's
> slots, or — a negative offset — from that of the locals. Compared
> over every home-slot record of the Win64 fixture file, once, with the
> debugger attached: the search named the slot of the record for 3,168
> parameters, another slot for 27 and none for 605. The 27 and 570 of
> the 605 are in routines that do not set RBP, where the search had
> nothing to go by and the record names the slot the code stores to
> (`Right` of `TGUID.&op_Equality`, +24: the routine begins `mov
> [rsp+8], rcx; mov [rsp+$10], rdx`, and the slot below the return
> address is `[rsp-8]` there; `TargetIp` of `NotifyTerminate`, +16:
> `sub rsp, $28; mov [rsp+$30], rcx`). The other 35 are in routines with RBP; the
> ones looked at are floating-point parameters, stored with `movsd`.
> What the search had to be taught one case at a time holds by itself
> now: a parameter of 4 bytes or less is stored without REX.W (`89 4D
> 40`) and only its type says how much of the slot is the value (§4.2
> "A value parameter is as wide as its type"); a routine that creates an
> anonymous method clears its managed locals in front of the parameter
> stores (`48 C7 45 <disp> 00 00 00 00`). Pinned by
> `Test.DPT.Issue21.TestStepOverRecursiveCallStaysInActivation64`
> (`ALevel` / `ATopLevel` of `I21Depth`),
> `Test.DPT.Rsm.Closures.TestMethodAndGenericLive64` (`Self.FClBase` in
> `TClHost.ClMake`), `TestNestedLive64`, and
> `Test.DPT.RefParams.TParamSlotTests.TestFrameless64` (`PsFrameless`,
> `PsFramelessFive`: no RBP).
>
> **Win64 frame anchor: RBP + (N and not 15), not RBP + N.** The frame
> offsets of a Win64 routine are relative to the highest 16-byte
> boundary inside the `sub rsp,N` allocation, counted from the bottom of
> the frame — RBP in a routine that sets it, RSP in one that does not
> ("Frames: where the offsets count from"). With only `push rbp` in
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
> return address right above it. `GetStackTrace` once skipped only `push
> rbp`, found no `sub rsp` behind it, and continued from `[RBP]` —
> inside the locals. It takes the slot of the return address from the
> unwind information of the image now ("Frames: where the offsets count
> from"). The step-over stop test compares frame depths, so stepping in
> those routines was affected too. Pinned by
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
> explicit `type=` *auto*-types these String fields too: the type number
> of the field resolves to `UnicodeString` in the unit of the class
> (§4.14; `TRsmTestLibTests.TestCJwksValidatorFieldsAreTyped`).)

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
empty** `Members` list (consumers read `Members.Count`
unconditionally) and no parent, and every
`Kind = skClass` / `Kind = skRecord` consumer branch skips it — an
interface is neither formatted as `'object'` (§4.16 `ClassLookup`) nor
record-hopped into (the §6.36 mis-typing hazard cannot reach an
`skInterface`). This is a **static**-route win — it surfaces interfaces
by name + id to the no-process viewer (RsmDesk) and lets a class
*member* typed as an interface resolve its id to the interface name. It
did **not** fix the live `Lst: ILazyUniqueList<TObject>` case, whose
type number led to no interface id as it was read then (§4.24, "§6.36";
the number is the type index of the local's unit, §4.17). Pinned by
[Test.DPT.Rsm.Reader.TestInterfaceDiscoveredAsStruct32/64](../Test/Test.DPT.Rsm.Reader.pas)
(name → `skInterface`; non-nil empty members; leakage guards:
`TMixedRec` stays `skRecord`, `TDerived` stays `skClass`; and the id:
`FindClassIdxByRsmTypeId` leads back to the interface, or to a class or
record whose registry entry carries the same number). The number is not
unique in the file (§6.63), and the map keeps a class or record in
front of an interface: since DebugTarget.CharTypes exists, `TCtRecord`
has the number of `IDbgRecoverable` in the fixture's Win32 build, and
the id of the interface leads to that record there. In the Win64 build
it still leads back to the interface.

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
   this looser bridge captures them. Nothing reads it any more: the
   field linker that did is removed (§4.9), and an enum-typed field is
   resolved by its type number in its unit (§4.20).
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

One record per field of a class or record. It is the **typed** source
of member information: name, type number, offset and the struct the
field belongs to. (The other source, the field tables of §4.13 / §4.14,
gives names and offsets only.)

The record is a **member of the type definition** of the struct (§4.21
"Members"), and that is where it is read:
[`TRsmTypeDefWalker.ReadMembers`](DPT.Rsm.TypeDefs.pas) gives name, type
number and offset of every field of a definition, and
`TRsmReader.ListDeclaredFields` makes the member list of §4.14 from
them. The struct the field belongs to is the one the definition leads
to. Nothing searches the file for the tag `$2C` any more ("Removed"
below).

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

The walker of the type definitions reads the record as one member
among the others of a definition (`TRsmTypeDefWalker.Trailer` for the
items, §4.21 "The trailer of a member"). The counts above are those of
the reader that searched the whole file for the tag
(`TRsmFormatALinker.TryReadFieldRecord`, removed): it demanded one of
the three leads, a non-zero type number of at most four bytes, the
`$9C`, the same symbol number in every item and exactly one declaration
with bit 23.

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

#### Whose field, and of what type

**The owner** is the definition the record stands in. The `$01` item
names it once more, as a type number of the unit; that is the number
`TRsmTypeDefScanner.Validate` ties the definitions of a unit to their
type numbers with (§4.21 "Finding the run", `MemberOwner`).

**The type** — `TRsmReader.ListDeclaredFields` stores the unit of the
definition and the type number of the field (`SourceFileIdx`,
`UnitTypeIdx`, the latter in the encoding of a type index, §4.20). Every
per-unit lookup starts from these two:

1. [`TRsmReader.FieldRecordType`](DPT.Rsm.Reader.pas) follows the type
   number to the declaration (`ResolveTypeDefinition`, §4.20: own type,
   or through the unit's import list to the declaring unit) and asks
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
   * Anything else declared: no struct type. The file-wide registry is
     **not** asked — the same bytes mean another type in every unit.
2. `Member.Size` is the size of the type, from its definition (§4.14
   "The size of a field").
3. What kind of value the field holds — an integer of which width and
   sign, a Boolean, a character, a floating-point number of which
   format, a string of which kind — the evaluator reads from the
   definition of the type when it shows the value (§4.24, "§6.95").
   `Member.PrimitiveTypeId` is 0 for every field.

The struct of a type number is looked for by name inside the unit's
byte range ([`FindStructInRangeByUnitTypeName`](DPT.Rsm.Reader.pas): the
name as it stands; without a leading `.`, `{Unit}` or `@`; the part
behind the last dot outside `<…>` / `(…)` for a nested type). The
discoverer keeps one record per name for the whole file (§6.67); a class
is listed once per name and declaring unit (§4.11).

The unit System writes the registry name of an interface type that
begins with an underscore with an at-sign instead: type 326 of System is
`@CACHE_DESCRIPTOR` (and its aliases `CACHE_DESCRIPTOR`,
`TCacheDescriptor` with the same number), `_ShortStr` is `@ShortStr`.
The type information keeps the source name `_CACHE_DESCRIPTOR`, so
`FindStructInRangeByUnitTypeName` reads a leading `@` as `_` first.
Types of the implementation section (`_CopyRecordProcType`) and of other
units (`Winapi.Windows._LIST_ENTRY`) keep the underscore in the registry.

In a **class of captured variables** a field is told from another by
name **and** offset: it can have two fields of one name (§4.22
"Fields").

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

#### Removed: the pass over the field records, and three passes behind it

**The pass itself** (`TRsmFormatALinker.LinkFieldsFromFormatA`, removed
2026-12-23, former §6.95). Before the type definitions were read, the
field records were the only typed description of a field, and nothing
said which struct a record belongs to or where the records of a struct
begin. The pass searched the whole file for the tag `$2C`, read each
candidate (`TryReadFieldRecord`), and named its owner by asking the
reader for the unit the record stands in and the `$2A` entry with the
owner number (`TRsmReader.FieldRecordOwner`, with the answers resolved /
named but no struct / unnamed / unit unknown); for the last two it fell
back to the first two bytes of the owner as a file-wide registry id and
to an index that paired a unit's blocks of field records with its `$0E`
record sentinels in declaration order (`BuildBlockOwnerIndex`). It gave
a struct without members the members of its field records
(`AddMemberFromFieldRecord`), their sizes from the distances between
the offsets (`DeriveMemberSizes`), typed every member, and read a
"primitive type id" from three byte shapes that fit the records of the
fixture's main program: the low byte of a one-byte type number when the
declaration follows directly (`$04` string, `$0C` ShortString, `$1C`
AnsiString, `$1E` WideString — §6.33), and the two bytes of the `$17
$02` item's type number when the record is 14 or 15 bytes long up to
the decl flags (`$03FD` Integer, `$0401` UnicodeString, `$0425` Boolean,
`$0429` Currency, …).

Since the fields are listed from the definitions (§4.14) the member
list of the pass was provisional, and of all it wrote the final list
kept one value, that primitive type id. The evaluator read it for a
field whose type number led to no name; it now reads the definition of
the type instead (§4.24, "§6.95"). Removing the pass, compared member
for member — struct, member list and order, name, offset, size, type
index, struct, pointer target, registry id map:

| File | Members that differ | What differs |
|------|--------------------:|--------------|
| DebugTarget Win32 | 1,862 | the primitive type id, now 0 |
| DebugTarget Win64 | 1,660 | the same |
| TFW Win32 | 51,860 | the same |
| TFW Win64 | 43,315 | the same |

Nothing else changed in any of the four files. The pass took 2.7 s of a
load of TFW Win32 (1.5 s for the index of the owners, 1.2 s for the
records; P-core-pinned, whole load 20.1 s before and 17.3 to 18.5 s
after in three runs — the phase went from 3.0 s to 0.12 s, the other
phases vary by a few tenths from run to run).
What is left of `TRsmFormatALinker` is `ScanTypeRegistry` (§4.8), 0.13
to 0.17 s. Gone with the pass: the two callbacks into the reader
(`OnFieldOwner`, `OnFieldType`), the caches of `FieldRecordOwner`, and
the file-wide map from a pointer type's name to the record of the
`P<X> = ^T<X>` naming rule (`FAliasToTargetTypeIdx`), which the pass
read for a field whose declaring unit had no definitions — no unit of
the fixture, of TFW or of Test.Lib that registers a type is without
them.

**Three passes behind it** ran until 2026-12-23 as well. Each made
up for something the field records or the scan of a class's field table
(§4.14) did not give, and none changed a member once the fields
came from the definitions. Measured by switching each off and comparing
every member of every struct — name, offset, type index, struct, pointer
target, primitive id — on the fixture and on TFW, both platforms:

| Pass | What it did | Members that differ without it |
|------|-------------|--------------------------------|
| `PruneSpuriousMembers` | dropped from a class the members no field record confirmed; the scan of §4.14 collected entries of neighbours | none |
| `BindUnresolvedWideBlocksByMemberNameSet` (§6.33-C) | gave a block of field records whose owner no rule could name to the struct with exactly that set of member names | none. For `CJwksValidator` of Test.Lib, the class it was written for, the pass had stopped working earlier: since the owner number of a field record is read, the block has an owner and the pass did not see it. The primitive id `$04` it gave the three string fields was gone, and the test that pinned it was red at the commit before the pass was removed — unnoticed, because the Test.Lib tests are skipped on a machine without `Test.Lib.exe` next to the `.rsm`. The fields are typed by their type number, which is what the evaluator formats by (`TestCJwksValidatorFieldsAreTyped`) |
| `BindPointerAliasMembersByNameConvention` (§6.19) | a member without any type and named `F<X>` got the record `T<X>` as pointer target when a pointer type `P<X>` existed | one: `TValueHack.FTypeInfo` of TFW, a record no definition leads to (§6.67), loses a target that was a guess from its name |

The last one could also be wrong: `COdxColumnSettings.FTypeInfo` of TFW
is a `PTypeInfo` of `System.TypInfo`, whose `TTypeInfo` is not listed
(§6.67, one record per name), and got the `TTypeInfo` of `System` as
target from its name.

#### Pins

* `Test.DPT.Rsm.Reader.TestStringFieldsByTheirDefinition32` — the string
  fields of the fixture's main program (`FAnsi`, `FWide`, `FShort`,
  `FBackingStr`, `FInnerStr`) and an `Integer` field: each has the
  definition of its kind and the size of its type, and no primitive
  type id. (It replaces the pin of the byte shapes the id was read
  from.)
* `Test.DPT.Rsm.Taifun.TRsmTestLibTests.TestExpectedTenantIdFieldRecordShapePinned`
  — the bytes of one field record of Test.Lib.
* `Test.DPT.Rsm.UnitEnums.TestRecordFieldTables32/64` — `TUefBare` and
  `TUefBareClass` (declared with `$RTTI EXPLICIT FIELDS([])`) have their
  members at the offsets of `TUefBareTwin`, typed like any member;
  `TUefAfterBare`, which follows `TUefBare`, keeps exactly its own two
  (leakage guard). `_CACHE_DESCRIPTOR._Type` and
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
length-prefixed name with a `$07` type tag between:

**Win32 trailer**:
```
<NL>  <name>  04 00 00 00  07  <NL>  <name>  58 00 00 00  00 00 00 00  <PropCount: u16>  <UL>  <unit>
```

**Win64 trailer**:
```
<NL>  <name>  08 00 00 00 00 00 00 00  07  <NL>  <name>  C8 00 00 00 00 00 00 00  00 00 00 00 00 00 00 00  <PropCount: u16>  <UL>  <unit>
```

The duplicated length-prefixed name with the `$07` tag between is the
stable cross-platform marker. From the `$07` on, the bytes are the
**run-time type information of the class**, laid out as `System.TypInfo`
declares it and as the program carries it:

| bytes | field | in the file |
|---|---|---|
| `07` | `TTypeInfo.Kind` | `tkClass` |
| `<NL> <name>` | `TTypeInfo.Name` | the name the class gives itself: with the outer class for a class declared inside another (`TPaHolder.TPaNested`), with the qualified type arguments for an instance of a generic class (`TPaPair<System.Integer>`) |
| one pointer | `TTypeData.ClassType` | `$58` (Win32) / `$C8` (Win64) in every class |
| one pointer | `TTypeData.ParentInfo` | zero |
| 2 bytes | `TTypeData.PropCount` | 0, 2 and 3 were seen |
| `<UL> <unit>` | `TTypeData.UnitName` | the unit that declares the class |

The two pointers are filled in by the linker; what the file has in
their place was not looked at beyond these observations: the constant
of `ClassType` is the distance of the self pointer of a VMT from the
VMT (88 / 200, the number §4.24 uses), and the 4 or 8 bytes in front of
the `$07` hold the pointer size, as if they were the pointer to the
type information that stands in front of it. The discoverer takes the
pointer size from there and reads the unit name at its fixed distance
behind the second name
([`TRsmStructDiscoverer.ClassUnitName`](DPT.Rsm.StructDiscoverer.pas)).

#### A class is its name and its unit

`TRsmClassInfo.UnitName` is the unit of the type information, and name
and unit together are what makes a class one struct (former §6.91):

* **Two units can declare a class of one name** — a class that replaces
  one of another unit under its name, a helper class every unit
  declares for itself in its implementation section. Each is listed.
  Until 2026-12-22 the first of a name was the only one: the
  descendants of the second had no parent with fields, and the fields
  of the first were read from objects of the second.
* **Two generic classes of one name have instances of one name**
  (`TList<System.Integer>` of `System.Generics.Collections` and of
  `Spring.Collections.Lists`). The unit of the type information is the
  unit of the generic class, so the two are told apart, while the
  copies of one instance — every unit that uses an instance lists it
  again, with the same name and unit — stay one struct.
* **Bytes that only look like a trailer are no class.** A short name
  twice with a `$07` between occurs in tables of the program's data
  (`Ul` in the Win32 fixture; `LF`, `YB`, `aB`, `10` on TFW's Win32
  file). No unit name stands behind them; a class without one is not
  listed.
* The classes of captured variables are listed once per class, also
  where name and unit are the same (the overloads of a routine, §4.22).

Whether a class of a unit was already listed is remembered under one
string for name and unit ([`RsmClassOfUnitKey`](DPT.Rsm.Model.pas)).
The two parts are separated by the character `#1`. Until 2026-12-23 it
was `#0`, and the string keys of the collections are compared as
zero-terminated text: two keys with the same class name were the same
key whenever their hashes met in the table. The hash is seeded anew in
every process, so the second class of a name was left out in one load
and listed in the next — seen once in about ten loads of TFW
(`EOleSysError` of `mormot.core.os` behind the one of
`System.Win.ComObj`, on both platforms of the same run). Pinned by
`Test.DPT.Rsm.Model.TestClassOfUnitKeysStayApart`, which was red after
thirty units of one class name.

`ClassByName` (the index by name alone) gives the class that is listed
first, and for a class of captured variables the last.
[`TRsmReader.FindClassByName(AName, AUnitName)`](DPT.Rsm.Reader.pas)
gives the class of a unit, walking the structs of one name
(`FFirstSameNameClass`, `FNextSameNameClass`). A record and an
interface have no unit (§6.67).

Who asks by unit:

* **A type of a unit.** A plain class stands in the byte range of the
  unit that declares it, which is how
  [`ResolveStructInUnit`](DPT.Rsm.Reader.pas) finds it; nothing changed
  there but that the second class of a name now exists. The instances
  of two generic classes of one name can both stand in the range of the
  unit that uses them, registered as `{UnitA}Name<…>` and
  `{UnitB}Name<…>`:
  [`FindStructInRangeByUnitTypeName`](DPT.Rsm.Reader.pas) takes the
  class whose unit is the one in braces, and
  [`FindInstanceStruct`](DPT.Rsm.Reader.pas) (an instance listed in
  another unit, §4.21) looks the class up by bare name and that unit;
  a class of the bare name that another unit declares is not taken in
  its place (no fixture has an instance whose own class is missing, so
  no test reaches that refusal).
  The parents follow (§5.2): each of the two classes has the parent its
  own definition names.
* **The class of a running object.** The VMT of a class leads to the
  same type information in the program (slot `vmtTypeInfo`, four
  pointers in front of `vmtClassName`):
  [`TDebugger.ReadClassUnitFromVMT`](DPT.Debugger.pas) reads the unit
  name from it, and
  [`TVariableEvaluator.ClassIdxOfVMT`](DPT.Debugger.Evaluate.pas) takes
  the struct by the name of the class and that unit. The step from an
  object to a member uses it for the class of the object and for every
  ancestor the live VMT gives (`FindFieldViaVmtWalk`,
  `FindPropertyViaVmtWalk`). Where no unit name can be read the first
  class of the name is taken, as before; no test reaches that.

Counted on the files (Win32 / Win64): the fixture lists 4 names with
classes of several units (`TPaTwin`, `TPaPair<System.Integer>`,
`TMultiWaitEventImpl` of `System.SyncObjs` and `System.Classes`,
`ClSameName$ActRec`); TFW lists 36,974 / 36,992
classes, every one with a unit of the file, and 384 / 382 names with
classes of several units — about 320 plain classes
(`TWinControlAccess`, `TOpenControl` …), 60 instances of generic
classes and a few classes of captured variables, by the names of the
type informations in the Win32 file. The struct discovery got no
slower by it (`DiscoverAndParseAllStructs` about 8 s on TFW).

Pinned by [Test.DPT.Rsm.Parents.pas](../Test/Test.DPT.Rsm.Parents.pas)
on the fixture units `DebugTarget.Parents` and
`DebugTarget.Parents.Other`, for Win32 and Win64:

* `TestParentsMatchTheSource…` — every class the fixture sources
  declare has a struct with the unit of its source and the declared
  parent; a name two sources declare is two structs.
* `TestClassesOfOneName…` — the two `TPaTwin` and the two
  `TPaPair<System.Integer>`: unit, fields and parent of each, the
  descendants of each, no struct for a unit that declares none, the
  name alone gives the first; `TPaHolder.TPaNested`, a class declared
  inside another.
* `TestEveryClassHasItsUnit…` — for every struct: a class has a unit of
  the file, name and unit are listed once (classes of captured
  variables aside) and are found by `FindClassByName` with the unit; a
  record or an interface has no unit and is no class of any unit;
  `TMultiWaitEventImpl` is two structs.
* `TestClassesOfOneNameLive…` (with and without TD32) — in the methods
  of the descendants and behind the fields of `TPaUser` each object
  shows its own fields and those of its own ancestors, and the fields
  of the class of the other unit are declined; a local declared with
  the base class that holds the second `TPaTwin` shows `FPaSecond`.

[Test.DPT.Rsm.Taifun.pas `TestTfwClassesByNameAndUnit`](../Test/Test.DPT.Rsm.Taifun.pas)
asserts the same for every class of TFW, at least 300 names with
classes of several units, and the two `TList<System.Integer>` with
their parents (`TEnumerable<System.Integer>`,
`TAbstractArrayList<System.Integer>`).

Not covered: records of one name are still one struct (§6.67). The
properties of two classes of one name are told apart, because each
class has them from its own definition (§4.16;
`Test.DPT.Rsm.Properties.TestTwinsLive…`).

**For classes that declare methods**: the method records sit between
the first class-name and the trailer, pushing the trailer past the
tight `NameEnd + 4` / `NameEnd + 8` offsets. The discoverer falls back
to `FindClassTrailerWithin` which scans up to **16 KB** forward for the
trailer pattern ([DPT.Rsm.StructDiscoverer.pas `FindClassTrailerWithin`](DPT.Rsm.StructDiscoverer.pas),
a nested function of `Run`, which calls it). The method-block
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

The **two bytes immediately before** the class name's length byte were
read as the id of a parent of another unit (`ParentRawId`) until the
parents came from the definitions (§5.2). Nothing reads them now; what
they hold is open (§6.92).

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

### 4.14 The fields of a class, record or object — from the type definition

[`TRsmReader.ResolveDeclaredMembers`, `ListDeclaredFields`](DPT.Rsm.Reader.pas)
(phase `ResolveDeclaredMembers`) — the definition of a class, record or
old-style object (§4.21 "Members") has one `$2C` member for each field
the type declares, with name, type number and offset. The pass walks
every class, record and object definition of every unit once, takes the
struct the definition leads to (`FindStructByTypeNumber`; a type with
several names and the copies of a generic instance lead to one struct,
which is listed from the first definition that reaches it) and
**replaces** its member list by the named field members of the
definition. The same walk lists the properties (§4.16).

* **Order.** That of the definition, which is the order of the
  declaration. For a record with a variant part that is not the order
  of the offsets (`TVarData`: `VRecord` at 8 stands before `VLongs` at
  4).
* **Unnamed field members** are left out: the storage of a property
  that has no field of its own (§4.16).
* **Offset.** As declared; for a class from the start of the instance.
  Any offset is taken.
* **Inherited fields** are not in the definition of a descendant.
  `FindClassMember` walks the parents (`ParentOf`, §5.2), each listed
  from its own definition.
* **Size** of a member: the size of its type ("The size of a field"
  below).

#### Typing

`SourceFileIdx` is the unit of the definition and `UnitTypeIdx` the type
number of the field, in the encoding of a type index (§4.20).
[`FieldRecordType`](DPT.Rsm.Reader.pas) follows it to the declaration
(§4.9 "Whose field, and of what type"): a class or record gives
`TypeIdx`, a pointer type whose definition names a record gives
`PointerTargetTypeIdx`. `PrimitiveTypeId` stays 0: what kind of value a
field holds is read from the definition of its type (§4.24, "§6.95").

#### The size of a field (former §6.96)

`Member.Size` is the size of the field's type:
[`TRsmReader.TypeSizeOf`](DPT.Rsm.Reader.pas) follows the type number to
the definition (`FollowTypeNumber`, across units) and reads the size
from its head ([`TRsmScanner.TypeDefSizeOf`](DPT.Rsm.Scanner.pas),
`TRsmTypeDefWalker.ReadSize`). Every definition carries one — a built-in
type and a type that is only imported as well: in the fixture and in
TFW every field with a type number has a definition
(`RsmCompareFieldSizesWithDefinitions`).

Until 2026-12-23 the size was the distance to the next higher offset.
That is the size of the type only where nothing stands between two
fields:

| File | Fields | the last of a class | in front of padding | of a type without bytes |
|------|-------:|--------------------:|--------------------:|------------------------:|
| DebugTarget Win32 | 6,947 | 436 | 272 | 174 |
| DebugTarget Win64 | 7,153 | 436 | 409 | 3 |
| TFW Win32 | 219,763 | 22,136 | 2,576 | 237 |
| TFW Win64 | 219,680 | 22,139 | 3,509 | 21 |
| Test.Lib | 84,178 | 9,004 | 2,342 | 231 |

* **The last field of a class** had the size 0: a class has no size to
  measure the last distance against. Earlier versions of this document
  called that a design limit ("classes carry no instance-size slot
  anywhere in the RSM byte stream"). The size of the instance is not
  needed.
* **A field in front of padding** was as wide as field and padding
  together: `TFtHolder.FtFlagByte`, a `Byte` in front of a `Cardinal`,
  had 4 bytes. A record field the evaluator could not type was shown as
  an integer of that width (§4.24, "§6.88").
* **A type without bytes** is real: `TDWordFiller` of `Winapi.Messages`
  is an empty record in a 32-bit program (`TMessage.WParamFiller`), an
  open array (`array[0..-1]`) and `record end` have none.
* **Fields of a variant part** overlap; the distance to the next offset
  said nothing about them.

Compared member for member with the sizes of before, nothing but the
size differs, in 991 / 1,332 members of the fixture (Win32 / Win64) and
about 26,500 / 28,000 of TFW; in TFW Win32 23,633 members got a size
where they had 0 and 2,883 a smaller one.

A struct no definition leads to ("What no definition leads to") keeps
the sizes of its field table, which are distances.

What reads `Member.Size`:
[`TRsmReader.FindRecordBySizeAndMemberName`](DPT.Rsm.Reader.pas), which
looks for the record of a member whose type leads to no listed struct
(§4.24, "§6.41 – §6.44") — the size of a record type can exceed the
extent of its fields by the padding at its end, so the comparison still
tolerates up to 7 bytes; the evaluator, for the width of a narrow field
and the extent of a record; RsmDesk, which shows it.

The size is also what told the false starts of a unit's definitions
from the definitions themselves (§4.21 "The first definition"): a field
whose type was read from a false start was 404,224 bytes wide.

#### What no definition leads to

A struct keeps the members the discoverer gave it
(`Test.DPT.Rsm.Fields.RsmCompareFieldsWithDefinitions`, which also
checks that every other struct lists exactly the named fields of its
definition, with offset, type number and unit):

| File | structs listed from a definition | their fields | helpers | records listed a second time |
|------|----------------------------------|--------------|---------|------------------------------|
| DebugTarget Win32 | 1,847 | 6,910 | 25 | 0 |
| DebugTarget Win64 | 1,876 | 7,116 | 25 | 0 |
| TFW Win32 | 60,870 | 219,763 | 178 | 2 |
| TFW Win64 | 60,901 | 219,680 | 178 | 2 |
| Test.Lib | 24,517 | 84,178 | 126 | 2 |

* An **interface** is a struct without fields (§4.17).
* A **helper** (`class helper for`, `record helper for`) is found by
  its class trailer like a class. Its definition has the tag `$57` and
  no fields; it is listed without members.
* A **record listed a second time**: the field table of a record
  stands in the file under a name the unit it stands in knows as
  another struct. `TValueHack = type TValue` of Spring has the table of
  `TValue` under its own name while its type entry is an import that
  leads to `TValue`; `TOFNotifyEx` stands in `Vcl.Dialogs` again, where
  the name leads to the record of `Winapi.CommDlg`. Their members are
  those of the field table, typed by nothing (§6.67). (Until 2026-12-23
  the pass over the field records, §4.9, listed members for a struct
  that had none; no struct of the three files was left with those.)

Every class of the three files has a definition. On Test.Lib that
holds since the attributes of a member are read whatever their number
(§4.21 "Finding the run"): before, nine units had no definitions at
all, and 104 classes — their own and the instances of generic classes
they instantiate — kept the members of their field records.

#### What this replaced

Until 2026-12-23 the fields of a class were collected by a scan in
front of the class name (`ScanFieldsBackwardFromClassName`): over up to
64 KB, stopped at the class in front, every run of bytes of the shape
`<offset: u32, 1..65,535> <NL> <name> 02 00 <x> 00` was a field, up to
2,048 of them, and afterwards `PruneSpuriousMembers` dropped from a
class with at least one field record what no field record confirmed
(§4.9). The entries it looked for are real — the class's field table,
below — but nothing in the file says where the table of a class
starts, and a class without fields of its own has none. What that got
wrong, each case rebuilt in the fixture units `DebugTarget.Fields*`:

| Case | The scan | Fixture | TFW |
|------|----------|---------|-----|
| a field above offset 65,535 | not listed | `TFdBig.FFdBigTail`, `FFdBigLast` behind an array of 70,000 bytes | `CMemoryPool.FMaxBlockCount` |
| a class without fields of its own, first of its unit, behind the instance of a generic class | listed with the fields of that instance: nothing confirmed any member, so nothing was dropped | `EFdLast` listed `FFdBoxPad`, `FFdValue`, `FFdBoxTail` of `TFdBox<System.Integer>` | `ERegistryException` listed `FEquals`, `FGetHashCode` of a comparer |
| an instance of a generic class | every field twice | `TFdBox<System.string>`: six members for three fields; `TDelegatedEqualityComparer<System.Classes.TPersistentClass>` four for two | |
| a parent whose entries stand in front of the class before it | no fields, so none inherited | `TStringList.FUpdateCount`, a field of `TStrings` | the same |
| a helper | listed with a neighbour's entry | | `TUserAccessRestrictionHelper` listed `IsEmpty` |

Against the reader as it was, `Test.DPT.Rsm.Fields` was red in 8 of 8
tests on Win32 and 16 of 16 on Win64. Two of the cases were recorded
here as design limits ("the terminal field of a class", "inheritance
visibility for loosely-packed RTL hierarchies"): the first assumed the
size of a field can only come from the next entry of the table, the
second that a class's fields can only come from that table. Neither
holds: the size of a field is that of its type ("The size of a field"
above), and `TStringList.FUpdateCount` resolves
(`Test.DPT.Rsm.LocalsReader.DoTestNonComponentRtlInheritance`).

Removing the scan, with the fields already those of the definitions,
changed this, member for member over TFW Win32 (219,787 members; name,
offset, type index, struct, pointer target, primitive id):

* `TUserAccessRestrictionHelper.IsEmpty` is gone;
* 22 members have a primitive type id they did not have — fields above
  offset 65,535 (`CMemoryPool.FMaxBlockCount`,
  `CBindingBrowseList.FColMax`) and fields of instances that were
  listed twice: the field linker lists a member only for a struct that
  starts empty (§4.9);
* `TListBindSourceAdapter<System.TObject>.FList` is typed with its
  class where it had a pointer target;
* `COdxColumnSettings.FTypeInfo` lost the target the naming rule gave
  it (§4.9 "Removed");
* `CExtAccessRightDefinitionIterationVisitor` lost its one field, and
  got it back when the parentheses of a routine name were counted
  (§4.1): a phantom routine had cut its type entry out of its unit.

The load did not get slower. P-core-pinned, TFW Win32: 20.3 to 21.6 s
in all (before: 21 to 22.4), `DiscoverAndParseAllStructs` 6.7 to 7.4 s
(7.3 to 8.1), `LinkMemberTypeIdsFromFormatA` 3.0 s (3.3 to 3.6),
`ResolveDeclaredMembers` 1.0 s (0.5 to 0.6 when it listed the
properties alone). The phase `LinkMemberTypeIdsFromFormatA` is gone
since (§4.9 "Removed"); what is left of it, the scan of the type
registry, reports as `ScanTypeRegistry`.

#### The field table of a class (not read)

The entries the scan collected stand in front of the class trailer
(§4.11). They are described here because they are in the file; no
reader uses them.

**What the entries are**: the class's extended field table of the
run-time type information (`TVmtFieldExEntry`), pointers left zero:

```
<visibility: u8>  <type ref: ptr = 0>  <offset: u32>  <NL>  <field-name>  <attribute data>
```

`visibility` and `attribute data` are as in §4.13 (0 private, 1
protected, 2 public, 3 published; `02 00` without attributes).

The 4 bytes behind `<field-name>` of a field without attributes are
`$02 $00 <x> $00` — the attribute data `02 00` of this entry,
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

The last field of a class that declares methods is followed by other
bytes than the fields before it (`TDerived.FDerivedLabel` ends with
`02 00 00 00 01 00 BC 00 ...`), and the implicit `Self` of a method
stands near the class as `<00 00 00 00> 04 Self …`, which has the shape
of an entry at offset 0.
[Test.DPT.Rsm.Scanner.TestNonFPrefixClassFieldsDiscovered32/64](../Test/Test.DPT.Rsm.Scanner.pas)
keeps the three guards the scan needed, now against the fields from the
definition: `TNoFPrefixHost` lists its fields that have no `F` in
front, `TDerived` and `TClassFieldHost` list their last field, and no
class lists a `Self`.

> **The field block is preceded by an own-field count — which does not
> say where the block starts.** Immediately before the first (offset-4)
> **The field block IS preceded by an own-field COUNT — but it cannot
> tighten the `ScanWindow`.** Immediately before the first (offset-4)
> field record sits `<count:u16> 02 00 00 00 00`, where the `u16` is the
> number of the class's OWN fields. Verified across distinct counts:
> `TInner`=2, `TOuter`=3, `TClassFieldHost`=3, `TWithRec`=5,
> `TDeepDerived`=1, `TMyComp`=1 (pinned by
> [Test.DPT.Rsm.Scanner.TestClassFieldBlockOwnFieldCount32](../Test/Test.DPT.Rsm.Scanner.pas)).
> This is the length the 64 KB window of the scan stood in for — but it
> was **not usable as a bound of the scan**, because the intro's
> `02 00 00 00 00` is byte-identical to the inter-field separator: a
> non-terminal field ends `… 02 00 <flag=02> 00`, so the seven bytes
> before the *next* field's offset-DWORD read as `02 00 02 00 00 00 00`
> — i.e. a spurious "count = 2" followed by the same `02 00 00 00 00`.
> The genuine count is therefore only distinguishable **at field 1**, and
> field 1 cannot be located by pattern alone. So the count can
> *validate* a run whose start is known but cannot *find* it — one more
> reason the table is not read: the definition of the class (above)
> says the same without a search.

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
> `P<X> = ^T<X>` convention.** (History. The alias map and the passes
> of this note are removed — §4.9 "Removed"; a pointer field leads to
> its record by the definition of its pointer type, §4.21, whatever the
> type is called.) Two pins:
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
> 3. **`BindPointerAliasMembersByNameConvention` covered the
>    `$2C`-less case** (removed 2026-12-23, §4.9 "Removed": every field
>    has a type number from its definition). TFW's strict-private F-prefixed instance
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

#### Pins

[Test.DPT.Rsm.Fields.pas](../Test/Test.DPT.Rsm.Fields.pas), each for
Win32 and Win64, on the fixture units `DebugTarget.Fields`,
`DebugTarget.Fields.Other`, `DebugTarget.Fields.Next` and
`DebugTarget.Fields.Last`:

* `TestFieldsMatchTheSource` — the test reads the four fixture sources
  and expects for every class, record and object declared there exactly
  the declared fields, in the declared order, each with the name of its
  declared type: a variant record, an old-style object, a class nested
  in a class, a generic class with two parameters, a class declared
  with `$RTTI EXPLICIT FIELDS([])`, a class with a field behind 70,000
  bytes.
* `TestFieldsMatchTheDefinitions` — over the whole file: every struct a
  definition leads to lists the named fields of that definition, with
  offset, type number and unit, and nothing else; no struct with
  members is left without a definition.
* `TestGenericInstances` — `TFdBox<System.Integer>`,
  `TFdBox<System.string>` and `TFdPair<…>` list each field once, at the
  offsets of the instance.
* `TestClassesWithoutFields` — `TFdEmptyFirst`, `EFdPlain`,
  `TFdEmptyAfter` and `EFdLast` list nothing of their own (leakage
  guard: not the fields of the type in front), and `EFdLast` still has
  `FMessage` from `Exception`.
* `TestFieldsOfSelfLive`, `TestFieldsOfLocalsLive` (`RsmOnly` twins
  included) — the values in the running fixture, through `evaluate`, at
  the markers `shapes`, `quiet`, `box`, `next`, `locals` and `last`;
  the expected values follow from the arguments `DebugTarget.dpr`
  passes to the probes.

Elsewhere:
`Test.DPT.Td32.Reader.RsmFieldStructTypesAgreeWithTd32OnTheFixture`
compares the layout with the TD32 information of the same build (6,310
fields of 1,304 structs of a unique name: 6,281 at the same offset,
none at another, 29 that TD32 lists for the outer record of an
anonymous inner one);
`Test.DPT.Rsm.Taifun.TestTfwFieldsFromDefinitions` and
`TRsmTestLibTests.TestFieldsFromDefinitions` run the comparison with
the definitions over the two large files and pin the TFW cases of the
table above; the Test.Lib test adds a leakage guard
(`TComparer<System.AnsiChar>`, which declares no field, lists none —
the scan gave it seven of its neighbours) and
`TestCJwksValidatorFieldsAreTyped` the string fields of
`CJwksValidator`; `Test.DPT.Rsm.LocalsReader.DoTestNonComponentRtlInheritance`
pins `TStringList.FUpdateCount`.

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
(`BindPointerAliasMembersByNameConvention`) is removed as well; see
§4.9 "Removed".

### 4.16 `$31` — properties, from the type definitions

A property is a member of the definition of its type (§4.21
"Members"): the definition of a class, record, old-style object,
helper or interface has one `$31` member for each property the type
declares.
[`TRsmReader.ResolveDeclaredMembers`](DPT.Rsm.Reader.pas) (phase
`ResolveDeclaredMembers`; the same walk lists the fields, §4.14) reads
them for every class, record and object definition that leads to a
struct and stores them as `TRsmClassInfo.Properties`; nothing is
searched for and nothing is attached by position.

```
$31  <name>  <form: varint>  <flags: b>  <third: b>
     <T type>  <v>  <v index>  <v read>  <v write>  <v stored>  <v>  <v>  <v default>
     [ $9C <items> $FF ]
```

| Part | Content |
|---|---|
| *form* | bit `$20`: the default property of the type (`default;` behind a property with parameters) |
| *flags* | visibility as for every member (§4.21): `$00` private, `$04` protected, `$02` public, `$0A` published; bit `$20`: a class property |
| *type* | type number of the unit. 0 for a property declared again without a type (`property Name;`, to change its visibility) |
| second varint | 127 for a property that is not published |
| *index* | the index of `index N read GetX`; `$80000000` for none |
| *read*, *write*, *stored* | declaration numbers of the unit, 0 for a part the property does not have |
| *default* | `$80000000` for none; 0 for a string property |

`TPrHost.PrSecond` of the fixture (`property PrSecond: Integer index 1
read GetPrIndexed`, protected) has form 0, flags `$04` and the numbers
1 (Integer), 127, 1, 126, 0, 0, 0, 0, `$80000000`; 126 is the routine
of `GetPrIndexed`.

**A property with parameters** (`property Items[I: Integer]: T`) has a
signature as its type: a procedural definition (`$48`) without a
declaration of its own (`Symbol` 0) whose result (`RefNumber`) is the
type of the elements. That is `IsArray`, and `UnitTypeIdx` is the
element type. An event (`property OnClick: TNotifyEvent`) has a
procedural type too, but a declared one. Form bit `$20` is `IsDefault`
— `TPrHost.PrItems` (`default;`) has it, `TPrHost.PrNamed` with the
same parameters has not.

#### What the property reads

*read* is a declaration number of the unit that holds the definition.
[`ResolvePropertyRead`](DPT.Rsm.Reader.pas) finds the declaration, in
this order:

1. **A member of the same definition** (`FindPropertyTarget`):
   * a `$2C` field whose trailer symbol (item `$01`, §4.21) is the
     number — `prField`, with the offset of the field;
   * a `$2E` method whose *routine* is the number — `prStaticMethod`, a
     method that is called directly;
   * a `$2E` method whose trailer symbol is the number —
     `prVirtualMethod`, called through its *slot*. Only a virtual method
     (bit `$40` of *form*) is named that way; one that is called
     directly is always named by its routine;
   * a `$2D` class variable whose second varint is the number —
     `prClassVar`.

   The definition has **members without a name** for what a property
   reads that is not a member of the type itself, placed in front of the
   property:
   * a `$2C` with the final offset and the type for a field of a field
     (`read FPoint.Y`), an element of an array field (`read FArr[2]`)
     and a field of an ancestor **in another unit**;
   * a `$2E` with the slot and no routine for a virtual method of an
     ancestor in another unit that the class does not override. The
     slot is all it says:
     [`NameVirtualGetter`](DPT.Rsm.Reader.pas) follows the parents to
     the nearest definition that has a named virtual method in that
     slot and takes the name and the declaring class from there.
     `property AsString: string read ToString` is of this kind, with
     the slot of `TObject.ToString` (below).
2. **A member of an ancestor of the same unit.** The number is the one
   in the ancestor's definition: the symbol of its field, the routine
   of its method, the symbol of its virtual method. The chain of
   parents (`RefNumber`) is followed while it stays in the unit.
3. **A member of an ancestor that is an instance of a generic type of
   the same unit** (`TChild = class(TBase<Int64>)` with `property P:
   Integer read FOfBase`). The number is the one the member has in the
   definition of the **generic type** (``TBase`1``), not in that of
   the instance, which has numbers of its own.
   [`GenericTypeOf`](DPT.Rsm.Reader.pas) finds the generic type of an
   instance through the `$5A` definition that joins the two
   (`InstanceNumber`, `RefNumber`; §4.21 "Instances of generic types");
   [`MatchThroughGenericType`](DPT.Rsm.Reader.pas) looks the number up
   among the members of the generic type and takes the member at the
   same position of the instance's definition — the two list the same
   members in the same order, the instance with its own offsets, slots
   and routines. The position decides, not the name: a class can have
   two methods of one name (`TPrGenBase<T>.GetPrGbVirt` of the fixture).
   Tag and name at that position must agree, or the number stays
   unresolved. The generic type must be one of the unit whose number it
   is; a generic type of another unit has numbers of its own, and its
   method arrives as the import below.
4. **A routine of another unit.** A method of an ancestor in another
   unit that is called directly is imported: the import block of the
   unit has a `$67` record named `<Type>.<Method>` under the segment of
   the declaring unit, and *read* is the number of that record
   ([`TRsmScanner.ImportedDeclaration`](DPT.Rsm.Scanner.pas); the
   numbering of the import block is in §6.73). For a method of a
   generic type the record names the generic type
   (``TPrGenFar`1.GetPrFarCalc``), which is no struct:
   [`OwnerOfGenericMethod`](DPT.Rsm.Reader.pas) takes the instance of
   that generic type — by its name and its unit — among the ancestors
   of the class. A record of another tag at that number (a type or a
   unit) leaves the number unresolved.

A number that is none of these would be `prUnresolved`. It does not
occur: 0 of 960 / 964 properties of the fixture program (Win32 /
Win64) and 0 of 71,459 / 71,207 of TFW.

#### What the reader lists

[`TRsmClassProperty`](DPT.Rsm.Model.pas): `Name`; `Read`
(`prNone`, `prField`, `prStaticMethod`, `prVirtualMethod`,
`prClassVar`, `prUnresolved`); `FieldOffset`, and `UnderlyingField`
when the field is one the type itself declares; `GetterName`,
`GetterClass`, `GetterUnit` and, for a virtual method, `GetterSlot`;
the declared type as `UnitTypeIdx` in the numbering of
`SourceFileIdx`; `HasIndex` / `Index`, `IsArray`, `IsDefault`,
`IsClassProperty`.

* The struct of a definition is the one
  [`FindStructByTypeNumber`](DPT.Rsm.Reader.pas) gives, so a class is
  told from another class of its name by its unit (§4.11). An instance
  of a generic type has a definition in every unit that uses it; the
  first one is taken (on TFW the last one gives the same properties,
  and reading them all takes a quarter longer).
* `GetterClass` and `GetterUnit` name the type whose method the getter
  is ([`MethodOwnerOf`](DPT.Rsm.Reader.pas)), as the routine is named:
  the struct of the definition says the name, for a class also the
  unit. The unit's type table is no substitute for the name: a type
  has an entry for each of its names, and an alias declared in front
  of the class (`TPrHost = class; TPrHostAlias = TPrHost;`) comes
  first (§6.94). For a record, which says no unit, it is the unit of
  the definition — or, for an instance of a generic record, the unit
  its table name has in braces (`{Unit}TPrGenRecFar<System.Integer>`).
* A property declared again without a type is not listed for the type
  that declares it again; the ancestor has it.
* The properties of an ancestor are not copied to the descendant.
  [`FindOwnProperty`](DPT.Rsm.Reader.pas) asks one struct,
  [`FindClassProperty`](DPT.Rsm.Reader.pas) the struct and then its
  parents (`ParentOf`, §5.2).
* [`PropertyAsMember`](DPT.Rsm.Reader.pas) gives a property as a
  `TRsmClassMember` with the declared type — its type index with the
  unit, and the struct of a class or record type — so that a dotted
  name can go on behind it as behind a field. A pointer type is
  followed from the type index, as for a field.
* [`FindMethodProc`](DPT.Rsm.Reader.pas) finds the routine of a getter
  by the name of the type, the name of the method and the unit of the
  type: `Type.Method` in that unit, or `{Unit}Type.Method` for an
  instance of a generic type, whose routines stand in the unit that
  instantiates it. Another unit can have a routine of the same name
  (`TGestureEngine.GetPointCount` of Vcl.Touch.Gestures and of
  FMX.Gestures in TFW): only the routines of the named unit are looked
  through ([`ProcRangeOfUnit`](DPT.Rsm.Reader.pas) — the first and the
  last routine of each unit, taken in one pass; without it every
  getter of a generic instance went through all 544,000 routines of
  TFW, and listing the getters took minutes).
* The slot of a virtual method is a signed number: the code address
  stands at slot times pointer size from the start of the virtual
  method table. The virtual methods of `TObject` stand in front of
  that start (`ToString` −9 on Win32); a method that is not virtual
  carries −12 (Win32) / −15 (Win64) there.

Definitions that lead to no struct are those of generic types whose
arguments are type parameters (``TList`1``, `{Unit}TList<T>`): 83
definitions with 289 properties in the Win32 fixture program when they
were counted. Nothing is an object of such a type; the instances have
definitions of their own.

| | Properties | Structs | Field | Method | Virtual method | Class variable | No read part |
|---|---|---|---|---|---|---|---|
| Fixture Win32 | 960 | — | 339 | 506 | 95 | 19 | 1 |
| Fixture Win64 | 964 | — | 339 | 509 | 96 | 19 | 1 |
| TFW Win32 | 71,459 | 15,652 | 35,005 | 33,357 | 1,677 | 134 | 1,286 |
| TFW Win64 | 71,207 | 15,653 | 34,784 | 33,326 | 1,676 | 134 | 1,287 |

Every getter of the fixture program that is called directly has its
routine (506 / 509). On TFW 93 of 33,381 (Win32) and 93 of 33,350
(Win64) have none: the getters of `TInternetExplorer`,
`TInternetExplorerMedium`, `TShellNameSpace` and other classes of
System.Win.InternetExplorer (most of them), and of `TGestureManager`
and `TGestureEngine`. The phase takes about 0.4 s of the load of
TFW.

#### What this replaced

Until the definitions were read (§4.21), a pass of its own
(`TRsmPropertyLinker`, removed) searched the bytes of the file for
`$31 <name> 00 02 00`, took the byte behind as a "primitive type id",
skipped `FE 0F 00 00 00 80` and read two bytes as a "target id", which
it compared with two bytes of the `$2C` and `$2E` records it had
passed. Read as the member above, that pattern is form 0, flags `$02`
and third 0 — a **public** property that is not the default one —, a
type whose number takes one byte, the 127, no index, and a *read*
number of exactly two bytes. A protected or private property never
matched. A matched one went to the class whose field block the walk
had passed last, by a 16-bit id looked up in the whole file; in a
large program those ids collide. `TIsHost.IsHidden` of
`DebugTarget.ImplicitSelf` (protected) was not found at all (the
former §6.90). Where the id named a type without a struct, the pass
added an empty record struct of that name to attach the property to —
also for a type that is no record at all (the enums `TStatus` of the
fixture and `TZUGFeRDXMLObjectTyp` of TFW were listed as records that
way, §6.25). Those structs are gone with the pass.

> **Consumer note — how `evaluate` reads a property.** When a dotted
> segment (`Obj.Caption`) is neither an own field nor an inherited
> field on the runtime class chain, the class hop of
> [DPT.Debugger.Evaluate.pas `EvaluateVariable`](DPT.Debugger.Evaluate.pas)
> takes it as a property. Two sources, **the runtime type information
> first**:
>
> **1. Live runtime RTTI.** `TryResolveRttiProperty` reads the running
> instance's RTTI straight from the VMT: `[Obj] → VMT`, `[VMT −
> vmtTypeInfo] →` class `TTypeInfo`, then at each level of the
> `ParentInfo` ancestor chain walks **two** property tables for the
> name (`vmtTypeInfo = vmtClassName − 4·PtrSize` = −72 Win32 / −168
> Win64; see System.TypInfo):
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
>   (public/published).
>
> The matched `TPropInfo.GetProc` is decoded by its top
> byte/qword: `PROPSLOT_FIELD ($FF…)` → a **field offset** (read inline);
> `PROPSLOT_VIRTUAL ($FE…)` → a **VMT slot** (resolved against the live
> VMT) → call injection; otherwise a **static getter address** → call
> injection. The property type's RTTI kind (`tkUString`/`tkLString`/
> `tkWString` → managed string) drives the call's hidden-`@Result` ABI.
> The **type** of the value is not taken from there: when the
> definitions declare the property (source 2), the member has the
> declared type and is read by it, and a getter whose result the call
> does not read back is declined as there (§4.24 "§6.99 — numbers").
> Pinned by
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
> **2. The declared property.** A property that is in neither table —
> a `protected` or `private` one, and every property of a class
> compiled with `{$RTTI EXPLICIT PROPERTIES([])}` — is taken from the
> definitions: `FindPropertyViaVmtWalk` asks the struct of the running
> object's class (by name and unit, §4.11) and its parents, then the
> classes of the live VMT chain;
> [`TryReadDeclaredProperty`](DPT.Debugger.Evaluate.pas) reads it.
>
> * **A field** (`prField`): the value stands in the object at
>   `FieldOffset`. The property becomes a member with its declared type
>   (`PropertyAsMember`) and the walk goes on as for a field.
> * **A method called directly** (`prStaticMethod`): the routine is
>   found by `FindMethodProc` and called on the paused thread (below).
> * **A virtual method** (`prVirtualMethod`): the code address is read
>   from the virtual method table of the object at `GetterSlot`, so the
>   method of the object's own class runs, an override included.
> * The value of a getter stands in the scratch slot of the call; the
>   walk goes on from there — the slot is formatted at the end, or
>   holds the object the next segment is a member of
>   (`PrGetNext.PrPrivate`).
>
> A record and an old-style object have the same second source at the
> record hop (`LRec.PrRecCalc`), with the address of the record as
> `Self`. Where the first segment is a variable of a record type, the
> walk is primed by the declared type when the next segment is a field
> **or a property** of it (`DeclaresMember`).
>
> Declined, each with a hint that says why:
>
> * a property with parameters, a class property, a property without a
>   read part;
> * a getter that takes an index;
> * a getter whose result the call does not read back
>   ([`GetterResultOf`](DPT.Debugger.Evaluate.pas)): the call returns
>   the result register and, for a UnicodeString, the slot a hidden
>   result parameter points to. That covers an ordinal value no wider
>   than the register, a pointer, an object, a class reference and a
>   UnicodeString. A floating-point value, a 64-bit integer of a 32-bit
>   program, a record, an interface and every other kind of string come
>   back another way;
> * a getter whose routine is not in the file, or whose call does not
>   return.
>
> What is left is §6.93.
>
> **Without `Self`.** In a method, `PrPrivate` stands for
> `Self.PrPrivate`. `TryRewriteMemberOfSelf` (§4.24, "§6.89") takes a
> name as a member when a struct of the declared chain of the method's
> class has a field of that name, then when one of them declares a
> property of that name (`FindOwnProperty`), then by the runtime type
> information.
>
> **Call-injection mechanism (shared by both sources).** Because the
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
>
> **The order of the two signals.** The loop waits on one signal
> (`FContinueEvent`) for a continue, a step and a call request alike, and
> announces a pause (`FBreakpointHitEvent`, the `OnBreakpoint` /
> `OnStepped` / `OnException` callbacks) and the return of a call
> (`FCallReturnEvent`) by others. It clears the continue signal
> **before** it announces (`ClearContinueSignal`), at all six places:
> the pause on a breakpoint, the two pauses after a step, the pause on
> an exception — there in front of the handler, which may itself
> continue — and the return of a call. It used to clear the signal
> after the announcement, and whoever was told and asked for the next
> thing at once had that request wiped out: the target stayed frozen
> and the caller waited for a pause that could not come. Evaluating a
> property through a getter and continuing right after made that
> visible, as about one live test in a hundred that "did not pause";
> the MCP server sends `notifications/stopped` from the callback, so a
> client that answered it with a continue at once could lose it the
> same way. Pinned by `Test.DPT.PauseSignals`, which makes "at once"
> certain instead of lucky (one processor for the process, the highest
> priority for the test thread, so the debug loop only runs while the
> test waits): a continue after a breakpoint, a call after a call and a
> continue after a call, a step after a step, a continue after an
> exception; and by `Test.DPT.Debugger.TestIgnoredException…`, whose
> handler continues from inside the callback and now sees the second
> exception of the fixture — it had been green with a target frozen at
> the first.

#### Pins

[Test.DPT.Rsm.Properties.pas](../Test/Test.DPT.Rsm.Properties.pas),
each for Win32 and Win64, on the fixture units `DebugTarget.Properties`
and `DebugTarget.Properties.Other`. The private and protected
properties of the fixture are in no runtime type information.

* `TestPropertiesMatchTheSource` — the test reads the two fixture
  sources and compares every declared property with the one listed:
  kind of read part, field and offset, getter with its class, unit and
  routine, virtual or not, index, parameters, `default`, class
  property, declared type, and that a type lists no other property.
  The shapes: a field; a field of a field and an element of an array
  field; a getter, a virtual getter; a field, a getter and a virtual
  getter of the parent in the other unit and in the same unit; a
  virtual getter of the grandparent that a property of the parent reads
  too (`TPrGrand`); `ToString` of `TObject`; the members of a generic
  parent of the same unit (`TPrGenChild`, with two virtual getters of
  one name) and of a generic ancestor of the other unit two steps up
  (`TPrFarChild`); an event type; a pointer type; class properties; a
  record, an old-style object; a property declared again; a class with
  a second name declared in front of it (`TPrHostAlias`), which the
  getters must not be named after.
* `TestOffsetsOfAccessors` — the members without a name have the
  offsets of the fields they stand for.
* `TestGenericInstances` — each instance of a generic class has the
  property with the type argument as its type; the instance of a
  generic record of the other unit (`TPrGenRecFar<System.Integer>`) has
  a getter that names the record and the unit that declares it.
* `TestThroughTheParents` — `FindClassProperty` follows the parents;
  the two classes named `TPrTwin` have their own.
* `TestEveryPropertyResolves` — over every struct of the fixture
  program: no number stays unresolved, no property is listed twice,
  every getter that is called directly has its routine, and the
  definitions declare as many properties as are listed.
* `TestHostLive`, `TestTwinsLive`, `TestGenericLive`,
  `TestGenericParentLive` and their `RsmOnly` twins — the values in a
  paused program, with and without `Self`, through locals, behind
  another property; the override of a virtual getter and of `ToString`;
  the getter of one name in the two `TPrTwin`; a 64-bit getter (read on
  Win64, declined on Win32); a local declared with the second name of
  its class; the getter of the generic record; the declined kinds.

[Test.DPT.Rsm.Taifun.pas `TestTfwPropertiesFromDefinitions`](../Test/Test.DPT.Rsm.Taifun.pas)
asserts on TFW that no number stays unresolved, pins `TList.Count`
(field `FCount`), `TStrings.Count` (virtual `GetCount`),
`TStringList.Count` (found on `TStrings`), `TControl.Caption` (`GetText`
with its routine) and `TComponent.Components` (parameters), and that
under one in a hundred getters has no routine. The budget of the phase
is in `TestTfwLoadDiagnostic`.
`Test.DPT.Rsm.LocalsReader.TestClassPropertiesFieldAndGetterBacked32`,
`TestRecordProperties32` and `TestPropertyGetterNameRecovered32` are
the older pins on `TPropHost` / `TPropRec` of `DebugTarget.dpr`;
`Test.DPT.ImplicitSelf.TestMembersOfTheObject…` reads the protected
`IsHidden` with and without `Self`.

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
> whole-name local by the **definition of its type**
> ([DPT.Debugger.Evaluate.pas `FormatterForUnitType`](DPT.Debugger.Evaluate.pas),
> §4.24 "§6.95"; until then by the name of the type), clamps the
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
through `TRsmClassMember.SourceFileIdx` / `UnitTypeIdx`, which
`TRsmReader.ListDeclaredFields` sets from the field's member in the
definition of its struct (§4.9, §4.14).

> **Consumer note.** [DPT.Debugger.Evaluate.pas `AutoDetectFormatterName`](DPT.Debugger.Evaluate.pas)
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

#### The size a type of each tag has

The size of the head is the size of a value. For most tags only a few
sizes occur ([`TRsmTypeDef.HasSizeOfItsTag`](DPT.Rsm.TypeDefs.pas)):

| Tag | Size |
|---|---|
| `$45` pointer, `$46` class, `$47` metaclass, `$54` interface, `$57` helper, `$58` dynamic array, `$52` `$55` `$5B` AnsiString, WideString, UnicodeString | that of a pointer: 4 or 8 |
| `$41` Boolean range, `$43` enumeration, `$44` integer range | 1, 2 or 4 |
| `$56` integer range with 64-bit bounds | 8 or 4: the tag says how wide the bounds are written, the size what is stored |
| `$42` AnsiChar range, `$59` type parameter | 1 |
| `$51` WideChar range | 2 |
| `$49` floating point | 4, 6, 8 or 10 |
| `$4A` set | 1 to 32 |
| `$53` Variant | 16 (Win32), 24 (Win64) |
| `$4D` record, `$4E` object, `$4C` array, `$4B` ShortString, `$48` procedural type, `$40` untyped, the rest | whatever the type has: no size is ruled out |

Counted over every definition of the fixture and of TFW, both
platforms — 15,315 / 37,569 and 2,618,341 / 4,966,909 —, and of
Test.Lib (541,429), no definition has another size. The table is what tells a definition from bytes that
only follow its grammar ("The first definition" below), and nothing
else reads it.

The byte of a **floating-point type** (`TRsmTypeDef.FloatKind`) names
the format: 0 `Real48` (6 bytes), 1 `Single`, 2 `Double`, 3 `Extended`
(10 bytes), 4 `Comp`, 5 `Currency`. `Extended` of a 64-bit program is a
`Double`: format 2, size 8. With bit 7 set a second byte follows;
`83 02` stands on 493 definitions of 10 bytes without a name in TFW
Win32 — not decoded (§6.98).

The byte of a **set** (`TRsmTypeDef.FirstByte`) says which byte of the
set is its first. A set has one bit for each value of its element
type, eight to a byte, counted from the value 0 — and it stores only
some of those bytes. `set of 100..200` has the 14 bytes from byte 12,
the one of the values 96 to 103, to byte 25: its definition has the
byte `0C` and the size 14, and the lowest bit of its first byte is the
value 96. `set of 8..15` has `01` and one byte.

* A set **type declared in source** has the bytes from that of the
  lowest to that of the highest value of its element type, filled up
  to a size the processor has a register for: three bytes are stored
  in four (the set of an enumeration of 20 elements, and that of one
  with the values 2, 9 and 17), and in a 64-bit program five to seven
  in eight (`set of 0..39`: 5 bytes on Win32, 8 on Win64). Every set
  definition with a symbol is like that — 69 in the fixture, 818 / 817
  in TFW (Win32 / Win64), 681 in Test.Lib.
* A **set constant** has a set type of its own, without a symbol, that
  has only the bytes its elements need: `const SeStepPicks = [st09,
  st11, st13]`, of the enumeration of 20 elements, is one byte from
  byte 1, and its `T` is the enumeration. Nothing but the byte of the
  definition says where such a set starts. A set written in place
  (`X in [st16, st18]`) has no definition. 70 definitions of the
  fixture, 552 of TFW and 442 of Test.Lib have fewer bytes than their
  element type spans, none of them with a symbol; that each of them is
  the type of a constant was checked for the one above only. TFW and
  Test.Lib have three sets of three bytes each, likewise without a
  symbol.
* A definition can name **no element type** (`T` is 0): 32 bytes from
  byte 0, without a symbol — 1 in the fixture, 68 in TFW, 41 in
  Test.Lib.
* `set of 'a'..'z'` is no set of 26 elements but the whole `set of
  AnsiChar`: 32 bytes, the element type a `$42` range 0..255 (the
  literals are `Char`, and a set has no `Char` elements). With bounds
  that are `AnsiChar` constants it is the four bytes 12 to 15.

No set of the fixture, of TFW or of Test.Lib has a byte outside those
of its element type that the filling does not explain, and every
element type that is named leads to the definition of an ordinal type.
Pinned by `Test.DPT.Sets.TestDefinitions32/64` — the set types of
`DebugTarget.Sets`, the type of the constant, and every set of the
fixture — and counted for the corpora by
`Test.DPT.Rsm.Taifun.TestTfwTypeDefinitions` and
`TRsmTestLibTests.TestTypeDefinitions`
([`AuditTypeDefinitions`](../Test/Test.DPT.Rsm.TypeDefs.pas), the
`Sets…` counts).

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
| `$49` | floating point | `b` format ("The size a type of each tag has"), and a second `b` when the first has bit 7 |
| `$4A` | set | `b` first byte ("The size a type of each tag has"), `T` element type (0 for none) |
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

**The head of a record definition** (`$4D`: `v b b v v v v`). The
first of the four numbers behind the two bytes is a set of flags
(`TRsmTypeDef.RecordFlags`, `TRsmRecordFlag`):

| Bit | The record |
|---|---|
| `$10` | has a field the compiler finalises: a long string, an interface, a dynamic array, a static array of strings, a record that has such a field or the operators below |
| `$20` | declares `class operator Initialize` |
| `$40` | declares `class operator Finalize` |
| `$80` | declares `class operator Assign` |

Seen on the records of DebugTarget.ReturnTypes: `00` for one of plain
bytes, with `class operator Equal` or with a method, `20` (→ `$10`)
with a `string`, an `AnsiString`, a `WideString`, an interface, a
dynamic array, an `array[0..0] of string`, a record with a string or a
record with the two operators as a field, and for the instance of a
generic record with a string; `48` (→ `$24`) with `Initialize`, `80` (→ `$40`)
with `Finalize`, `C8` (→ `$64`) with both, `01 02` (→ `$80`) with
`Assign`. Bit `$04` came with `Initialize` each time and stands alone
in `TTimeSpan`; what it says is not known. The second number was
`$FC9` (`25 3F`) in every record looked at; the others are not
decoded. An old-style object (`$4E`) has no such flags — one with a
string field has 0 where a record has `$10` —, so for an object the
fields say it. Used for the question of "Which results go through a
pointer" (§4.2).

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

*flags* holds the visibility — `$00` private, `$04` protected, `$02`
public, `$0A` published, as seen on the members of the fixture — and
bit `$20` for a member of the class itself (a class property). The
reader uses the bit, not the visibility. *form* has bit `$40` for a
virtual method (`$60` for one that overrides) and, on a property, bit
`$20` for the default property.

| Tag | Member | Behind the lead |
|---|---|---|
| `$2C` | field | `T` type, `v` offset; a trailer always follows. The name may be empty: the accessor of a variant part, or what a property reads that is no field of the type itself — a field of a field, an element of an array field, a field of an ancestor in another unit —, with the final offset (§4.16). |
| `$2A` | nested type | `T` type |
| `$2D` | class variable | `T` type, `v` |
| `$32` | read like `$2D`; what it declares was not looked at | `T` type, `v` |
| `$2E` `$2F` `$30` | method, constructor, destructor | in a class, record or object: `sv` slot, `v` routine, `$01` when *routine* is not 0, `v`. In an interface: `v` slot, `sv` dispatch id (0 for none), `v`. *slot* is the index into the virtual method table, counted from its start: 0, 1, … for the virtual methods classes add, negative for those of `TObject` in front of it (`Destroy` −1, `ToString` −9 on Win32); a method that is not virtual has −12 (Win32) / −15 (Win64). *routine* is the declaration number of the routine, 0 for an abstract method and for a member without a name: a virtual method of an ancestor in another unit that a property reads, with the slot alone (§4.16). |
| `$31` | property | `T` type, `v`, `v` index, `v` read, `v` write, `v` stored, `v`, `v`, `v` default (§4.16). In a dispinterface, where *flags* has both bits of `$18`: `T` type, `v` access, `sv` dispatch id. |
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
arguments and per argument `$00`, `v` and a value. Neither count has a
bound: a method of a unit-test class carries one attribute per case
(`[TestCase('…', '…')]`), up to 155 on one method in Test.Lib. What is
left of the buffer is the only limit the reader sets
(`TRsmTypeDefWalker.Attribute`).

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

Three ways a run was lost, each with a pin:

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
* **A count taken for a chance hit.** The walk gave up at more than 16
  attributes on a member, and at more than 16 arguments of an
  attribute — two of the bounds that "fit the samples" (§6.77). Nine
  units of Test.Lib, all of them unit tests whose methods carry 17 to
  155 `[TestCase]` attributes, had no run at all, and with the runs
  went the definitions of 104 classes: those the units declare and the
  instances of generic classes they instantiate. Rebuilt in the fixture
  unit `DebugTarget.Attributes` (a method with twenty attributes, an
  attribute with twenty arguments); both bounds are gone.

#### The first definition

The end of the first definition of a run is certain: the second one
starts there. Its start is not. The walk that arrives at the run starts
at some byte in front of it, and the bytes in front of the run can
follow the grammar as well. Four cases, each found because the size of
a field came out wrong once it was read from the definition of its type
(§4.14 "The size of a field"):

| Case | Sample (the bar is where the walk took the definition to start) | Read from there | What it is |
|---|---|---|---|
| too early: the last bytes of the record in front read as the head | Business.UI.Db.Migration.Base, TFW Win32: <code>&#124; 55 03 A9 59 03 58 31 01 08 D9 07 55 02 5D 03 00</code> | a WideString of 404,224 bytes | a dynamic array of 4 bytes, five bytes on |
| too early, and both sizes are possible | Base.Db.Dict.FieldCheck, TFW Win64: <code>A9 01 &#124; 4D 4D A1 01 12 15 0E …</code> — the second byte of the number in front is `$4D`, the tag of a record | a record of 1,152 bytes | a record of 9 bytes, one byte on |
| too late: a walk from further in front arrives inside the first definition | Spring.Collections.Base, TFW Win32: <code>A9 55 17 4C 50 20 &#124; 49 06 00 02 59 17 0E</code> | a floating-point type of no bytes | an array of 16 bytes, three bytes back |
| one definition too many | a unit of constants in a 64-bit program: <code>… 'FinalizationEv' 28 00 10 &lt;number&gt; &lt;address&gt;</code>, the end of the `$27` record of the unit's unwind data — <code>&#124; 45 76</code> are the letters `Ev` | a pointer of 20 bytes, counted as the unit's first type: **every type number of the unit is off by one** | no definition |

[`TRsmTypeDefWalker.SettleStart`](DPT.Rsm.TypeDefs.pas) settles the
start. Every position from the start of the walk to the end of the
first definition that reads a definition ending at that same byte is a
candidate, and two things weigh for one:

* its size is one its tag can have ("The size a type of each tag
  has");
* it stands directly behind a complete `$A9 <number>` record
  (`EndsNumberRecord`) — the record a third of all units have in front
  of their definitions, below.

The candidate that outweighs all others is the start; without one the
position stays. A reading that then still has a size its tag cannot
have is no definition: `ScanRange` does not accept the walk with it as
the first definition and goes on to the next one (step 3 above).

**Why a numbering with one definition too many was accepted.** An
ordinal type that names its own number as its base fixes the numbering
(step 2). The first two definitions of such a unit are a subrange
`0..127` whose base is the definition behind it, and the 32-bit integer
type, which is its own base. Counted from the false definition the
subrange has the number its base names and passes for its own base.
That the numbering is wrong shows one definition later: the base of the
4-byte integer type is then a type of one byte.
`Test.DPT.Rsm.FieldTypes.RsmListOrdinalBaseMismatches` checks this over
a whole file — the base of an ordinal type is an ordinal type or an
enumeration, and at least as wide. Of 153,303 / 153,298 ordinal types
of TFW that name another definition of their unit as their base none
fails; before, one in each of 39 units of the Win64 file did. Rebuilt
in the fixture unit `DebugTarget.UnitConsts`.

What stands directly in front of the first definition, TFW:

| | Win32 | Win64 |
|---|---:|---:|
| `$9E $FE`, the "no routine" marker | 2,637 | 2 |
| `$A9 <number>` | 1,472 | 1,476 |
| the end of the unwind record, `28 00 10 <number> <address>` | — | 2,772 |
| a record that ends in `08` or `10`, a number, and `00` or `FF` | 267 | 99 |
| something else (`FF 6B`, `63`, …) | 79 | 102 |

**`$A9 <number: varint>`** — a list of these records follows the `$2A`
entries of the unit's type parameters, and their numbers continue the
numbers of those entries one by one (`2A 01 'T' 00 00 00 25 17  63  A9
29 17  A9 2D 17 …` are the numbers 1,481, 1,482, 1,483). They are type
numbers of the unit without a name. What the record says beyond the
number is not decoded (§6.97); the reader uses it only as the end of
what stands in front of the run.

The start moved in 22 units of TFW Win32, 18 of TFW Win64 and 4 of
Test.Lib; in 40 units of TFW Win64 a reading in front of the run was
not taken for the first definition (`TRsmTypeDefScanner.StartsMoved`,
`StartsRefused`). A false start whose size fits its tag and that has no
`$A9` record to be told by is not noticed (§6.77).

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
  a class once per name and declaring unit and a record once per name
  (§4.11), [`TRsmReader.FindStructByTypeNumber`](DPT.Rsm.Reader.pas)
  falls back to [`FindInstanceStruct`](DPT.Rsm.Reader.pas) (cached in
  `FInstanceStructByName`) when the struct is not in the unit's own byte
  range. A class is the one of the bare name whose unit is the unit in
  braces. For a record, whose type information names no unit, it strips
  the leading `{Unit}`, looks up the struct by name, and accepts it only
  when the unit in which that struct stands also registers an
  `IsInstance` entry with the **exact** `{Unit}Name<Arguments>` string —
  preventing a same-named generic type of another unit from being
  bound.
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
* [`TRsmScanner.TypeDefSizeOf`](DPT.Rsm.Scanner.pas) — the size alone,
  read from the head without the rest of the definition;
  [`TRsmReader.TypeSizeOf`](DPT.Rsm.Reader.pas) the same for a type
  index of any unit (§4.14 "The size of a field").
* [`TRsmScanner.ReadTypeDefMembers`, `TypeDefMemberName`](DPT.Rsm.Scanner.pas)
  — the members of a class, record, object, helper or interface
  definition as `TRsmTypeDefMember`: tag, name, form, flags, the symbol
  of the trailer, and by tag the type and offset of a field, the slot
  and routine of a method, the type and the index, read and write
  numbers of a property.
* [`TRsmReader.ResolveDeclaredMembers`](DPT.Rsm.Reader.pas) lists the
  fields (§4.14) and the properties (§4.16) of every class, record and
  old-style object from them.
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
* [`TRsmReader.DeclaredClassChain`](DPT.Rsm.Reader.pas) — the structs
  of a class, record or old-style object and of its ancestors, in that
  order, by the parent each definition names (`RefNumber`), followed
  across units. The evaluator asks it which members a name without
  `Self` can stand for (§4.24, "§6.89").
* [`TRsmReader.ResolveDeclaredParents`](DPT.Rsm.Reader.pas) sets the
  parent of every class and old-style object from the same source:
  `ParentName`, and [`ParentOf`](DPT.Rsm.Reader.pas), the parent as an
  index into `Classes` (§5.2). `FindClassMember` and
  `FindClassProperty` follow `ParentOf`.
* [`TRsmReader.TryGetEnumTypeDef`](DPT.Rsm.Reader.pas) resolves a
  **subrange of an enumeration** (`TUeSub = ueGreen..ueBlue`): its
  definition is a `$43` without a first element whose base type is the
  enumeration. The elements are the enumeration's, value range and
  storage size the subrange's own — `TTdmLevel = (tdmLow = 3, tdmMid =
  40, tdmHigh = 300)` takes two bytes, `TTdmLevelSub = tdmLow..tdmMid`
  one.
* [`TRsmReader.ListDeclaredFields`](DPT.Rsm.Reader.pas) sets
  `Member.PointerTargetTypeIdx` of a field from the definition of the
  field's pointer type and `Member.Size` from the definition of its
  type (§4.9 "Whose field, and of what type").
* [`TVariableEvaluator.FormatterForTypeDef`](DPT.Debugger.Evaluate.pas)
  picks the reading of a value — kind, width, sign — from the
  definition of its type (§4.24, "§6.95").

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
| TFW Win64 | 4,452 | 4,451 | 4,966,909 | 1,765 |
| Test.Lib | 1,639 | 1,638 | 541,429 | 830 |

The unit without a run is the program file, which declares no type.
Every run is confirmed by a definition that names its own number; none
is taken by the registered names alone. (The Win64 file had 39
definitions more until the end of an unwind record was no longer
counted as the first definition of 39 units, "The first definition".) No definition fails to read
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
`DebugTarget.TypeDefs.Other`, `DebugTarget.TypeDefs.Members` and
`DebugTarget.Attributes`:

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
* `TestAttributesInLargeNumbers` — `DebugTarget.Attributes` has its
  run: the classes with twenty attributes on a method and with an
  attribute of twenty arguments have their definitions, with members
  that name their own type, and the walk arrives at the code block.

[Test.DPT.Rsm.FieldTypes.pas](../Test/Test.DPT.Rsm.FieldTypes.pas),
each for Win32 and Win64 unless it reads no file, on the fixture units
`DebugTarget.FieldTypes`, `DebugTarget.FieldTypes.Other` and
`DebugTarget.UnitConsts`:

* `TestSizesATagCanHave` — the table of "The size a type of each tag
  has"; `TestEveryDefinitionHasASizeOfItsTag` — no definition of the
  fixture has another.
* `TestStartOfTheFirstDefinition` — `SettleStart` on the bytes of the
  four cases of "The first definition": the start five bytes on, the
  start three bytes back (and nothing in front of the given position is
  tried), the start behind the complete `$A9` number where both sizes
  fit, and the end of the unwind record, which stays and is reported as
  no definition (leakage guard).
* `TestTypesOfAUnitOfConstants` — `DebugTarget.UnitConsts`: the first
  definition is the subrange of one byte, its base the definition
  behind it, the 4-byte integer type that is its own base; every
  definition of the unit has a size of its tag. Red on Win64 before:
  the first definition was a pointer of 20 bytes.
* `TestBasesOfTheOrdinalTypes` — the base of every ordinal type of the
  file is an ordinal type or an enumeration and at least as wide.
* `TestDefinitionsOfTheFieldTypes` — tag, size, sign and floating-point
  format of the types of `TFtHolder`'s fields.
* `TestSizesOfTheFields`, `TestEveryFieldHasTheSizeOfItsType` — §4.14
  "The size of a field".
* `TestFieldsByTheirDefinition`, `TestUnitVariablesByTheirDefinition`,
  `TestLocalsByTheirDefinition` and their `RsmOnly` twins — §4.24,
  "§6.95".

[Test.DPT.Rsm.Taifun.pas `TestTfwFieldSizes`](../Test/Test.DPT.Rsm.Taifun.pas)
and `TRsmTestLibTests.TestFieldSizes` run the three whole-file checks
on the large corpora — the size of every field, a size of its tag for
every definition, the base of every ordinal type — and pin the TFW
cases: `CMigrationBase.FTasks`, `TTextEditor.FIMELayout`, the field
`pivot` of `TArray.TQuickSortPartitionHelper<…TDictFieldInfo>` (Win64)
and the first two definitions of `Tfw.Ah.Typ` and
`Base.Db.Field.Constants`.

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
for the phase. `TRsmTestLibTests.TestTypeDefinitions` asserts the same
for Test.Lib and names two of the nine units that had no run
(`Test.Base.Utils` with more than 2,000 definitions, the class
`TestLicense` of `Test.Base.License`).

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

Every field has a `$2C` field record (§4.9) in the definition of the
class, with the type number of the variable. The bytes between name and
type number are `04 00 00`, or `04 00 01 04` for an inline variable
(§4.21 "Members": *third* bit 0 with its `$04`). The members of such a
class are the fields of its definition, like those of any class
(§4.14). Before the field records were read with these leads the
classes had the members a scan in front of the class trailer collected,
without a type, and a class without captured variables those of the
class in front of it.

A field is told from another by name **and** offset,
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
  all of them (§4.21). The scanner's index by name points at the last
  of them; for every other class it keeps the first of a name (§4.11).
* **The n-th type of a name is the n-th struct of that name in the
  unit.** [`TRsmReader.ResolveStructInUnit`](DPT.Rsm.Reader.pas) takes
  the first struct of the name inside the unit's byte range; when the
  range holds more, [`SameNameTypeOrdinal`](DPT.Rsm.Reader.pas) counts
  the `$2A` entries of that exact name with a smaller type number in the
  unit, and the struct with that ordinal is taken. `$2A` entries and
  class trailers stand in the order of declaration. The structs of one
  name are chained in file order (`BuildSameNameClassChain`:
  `FFirstSameNameClass`, `FNextSameNameClass`), so the lookup starts at
  the first and walks to the one in range. `FindStructByTypeNumber`
  goes through it; the same rule separates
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
type ids of the whole file (`TLabeledEdit` …). For a while they were
kept out of both passes and had no parent. Both passes are gone: every
parent comes from the definition of the class (§5.2), and the
definition of such a class names `TInterfacedObject`. That is their
`ParentName` now — for all 89 of the fixture and 3,048 of the 3,049 of
TFW's Win32 file; one has no definition. No declared class has one of
them as its parent, because no definition names one.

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

#### `Self` in the body of an anonymous method

In the symbol file the body's `Self` is the instance of the class of
captured variables. The object of the method the anonymous method is
declared in is a captured variable called `Self`: a field of that
instance, or — in the body of an anonymous method inside an anonymous
method — of the instance of the enclosing body, which `___Parent` leads
to (`Self.___Parent.Self` in the inner body of `TCsHost.CsNested`). The
field exists only when the anonymous method uses the object:
`TCsHost.CsNoSelf$ActRec` has none.

In the source `Self` is the object, and
[`TVariableEvaluator.TryRewriteBodySelf`](DPT.Debugger.Evaluate.pas)
makes `evaluate` read it that way. It applies when the paused routine's
local `Self` is typed with a class of captured variables and holds an
instance of one, and it runs before `TryRewriteCapturedVariable`. (On
the first line of a body the parameter is not in its home yet; it is
read from the register it arrives in, §4.2 "Frames: where the offsets
count from", so the names are rewritten there as well.)

* `Self` alone becomes the chain to the captured object (`Self.Self`,
  `Self.___Parent.Self`), and `Self.X` the member `X` behind it — a
  field, a field of an ancestor, a property, as for any object;
* one case stays what the symbol file says: a field that the class of
  the body's instance declares itself and the class of the object does
  not have is read from the instance. That keeps `Self.LCsLocal`,
  `Self.___Parent` and the chain written out, `Self.Self.FClBase`,
  which was the only way to the object before;
* a name both classes have is the member of the object, as in the
  source. In `TCsHost.CsShadow` a captured local is called `FCsBase`
  like a field of the object: `FCsBase` alone reads the local,
  `Self.FCsBase` the field, in the method and in the body. Whether the
  object's class has the name is asked of the class the field `Self` is
  declared with (`DescribeUnitType`, then `FindClassMember`, which
  follows the ancestors by name);
* where no object was captured — the anonymous method does not use it,
  or it is declared in a routine that is no method — nothing is
  rewritten and `Self` stays the instance. A field behind it that the
  instance does not have is declined with a hint that says so, in place
  of the walk's "could not navigate".

`get_locals` is unchanged: in a body it lists the local `Self`, the
instance, and the captured `Self`, the object (below). A member of that
object written without `Self` is read as well (§4.24, "§6.89"). This
closes §6.85: before, `Self.FClBase` failed in a body and
`Self.Self.FClBase` had to be written.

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
  instance of the class, and the captured object, which is what
  `evaluate Self` reads there (above).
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

[Test.DPT.ClosureSelf.pas](../Test/Test.DPT.ClosureSelf.pas), on the
fixture unit `DebugTarget.ClosureSelf`, for Win32 and Win64, each with
and without TD32:

* `TestObjectOfBody…` — in a body `Self.X` reads a field, a field of a
  record field, a string, a field of the ancestor and a property of the
  object; `Self` alone is the object, the same one as `Self.Self`; a
  captured local is read alone and behind `Self`; the chain written out
  still reads. In the middle and the inner body of an anonymous method
  inside an anonymous method the object is reached as well, and the
  list of variables names where the captured `Self` stands (`Self`,
  `Self.___Parent`). On the first line of a body nothing is listed as
  captured, `Self.X` is declined and `Self` alone is the local as it
  is;
* `TestNoObjectAndNamesake…` — a body without a captured object: `Self`
  is the instance, its field is read behind it, the list has no
  captured `Self`, and a field of the object's class is declined with
  the hint; and a captured local named like a field of the object, in
  the method and in the body.

`TestMethodAndGenericLive32/64` of the unit above read `Self.FClBase`
and, in the body of a generic class's method, `Self.FClItem` beside the
chains written out.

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

### 4.24 Between the tables and the value: what the evaluator does (former §6.36 – §6.47, §6.88, §6.89, §6.95)

These points were tracked in §6 and are closed. None of them is an
undecoded shape: each is a step between what the readers deliver and
the value `evaluate` shows. The numbers are kept in the headings,
because code comments, commit messages and tests refer to them; a
reference to §6.36 … §6.47 elsewhere in this document means the
subsection here. The investigation logs of the entries — live
addresses, byte dumps of the Test.Lib and TFW builds of the time, the
leads in the order they were tried — are in the history of this file.

#### §6.36 — a reference-typed local shown as an unrelated record

On Test.Lib a local `Lst: ILazyUniqueList<TObject>` was shown as
`record TICONDIR`: the local's type number was looked up as a file-wide
id, where it is the id of that record. (The entry read the number as a
registry id cut down to one byte. It is the type index in the numbering
of the local's unit, §4.2 and §4.17; the lookup by that numbering came
later and has not been measured on that binary.) Two things were done:

* **A guard at the record fallback**
  ([DPT.Debugger.Evaluate.pas `Evaluate`](DPT.Debugger.Evaluate.pas),
  with [`TDebugger.TryGetRecordTerminalName`, `TryRecoverReferenceType`
  and `StrictObjectClassName`](DPT.Debugger.pas)). When a local
  resolves to a record whose first member is a scalar of one or two
  bytes at offset 0, and the live slot is a pointer to a readable
  pointer, the record is not believed: a record that begins with such a
  scalar cannot look like that. The reference is then named from the
  running program — an object by its class (`StrictObjectClassName`:
  the self-pointer of the VMT and a printable class name), an interface
  reference by the object that implements it, which is searched
  backwards from the slot on the pointer grid of the target (4 or 8
  bytes by the target, not by the debugger; the slot of an interface
  field can be unaligned). When neither is found the name is declined
  with a hint, never shown as the record. On Test.Lib `evaluate Lst`
  then answered
  `interface @ <p> (implemented by CLazyUniqueObjectList<System.TObject> @ <base>)`.
* **Interfaces are structs of the reader** (§4.8, `skInterface`),
  pinned by `Test.DPT.Rsm.Reader.TestInterfaceDiscoveredAsStruct32/64`.
  The file-wide id of an interface leads to it only where no class or
  record carries the same number (§4.8).

The guard names the class of the object, not the declared interface
type. A check of the slot alone, without the layout of the resolved
record, was tried and withdrawn: a record whose first field is a
reference has the same bytes as a reference. The fixture has no
collision of that kind; the guard was verified on Test.Lib.

The second half of the entry — the field chain of a record local of
another unit, `AdrLoc.Anschrift.Str` — is the record bridges of the
§4.14 consumer note and the offset decode of §4.4, pinned by
`TestMcpEvaluateCrossUnitRecordLocalDottedWalk`,
`TestCrossUnitRecordLocalOffsetAndLayout32`,
`TestMcpEvaluateComplexRecordAndTypedPointer` and
`TestComplexRecLayoutAndPointerLocalOffset32`.

#### §6.37 — properties

`evaluate Obj.Caption` reads a property: §4.16, consumer note. The
published and public properties are taken from the RTTI of the running
program, a getter is called in the paused program, and a property that
is in neither RTTI table is read as the definition of its type declares
it. Pinned by `TestMcpEvaluatePublishedPropertyViaLiveRtti`,
`TestMcpEvaluateGetterBackedPropertyViaCallInjection`,
`TestMcpEvaluateFieldBackedPropertyResolvesUnderlyingField`,
`TestPropertyGetterNameRecovered32` and
[Test.DPT.Rsm.Properties.pas](../Test/Test.DPT.Rsm.Properties.pas).

#### §6.39 — the routine of an address, when `.rsm` and `.map` disagree

[`TDebugger.MapCorrectedProcIdx`](DPT.Debugger.pas), used by
`GetLocals`, `GetCurrentProcedureName` and `GetLocalAddress`: when the
`.map` names another routine for the paused address than the `.rsm`,
the routine of the `.map` is taken, and so is its start, so that the
prologue is read at the right place. The `.map` name
`Unit.Class.Method` is matched to the `.rsm` name by dropping leading
segments. Where both agree nothing changes.

The entry was opened for a Test.Lib build on which only 73 of 69,262
routine addresses of the `.rsm` matched the `.map`, and it concluded
that the address is not in the file. Measured again on 2026-12-10, on a
build whose `.rsm` and `.map` come from one link, the address slot of
§4.1 equals the `.map` address for 101,181 of 101,947 `$A0 $00`
records, and the other 766 are records named after a unit. The first
measurement is best explained by an `.rsm` that did not belong to the
`.exe` and `.map` beside it; those files no longer exist. The fallback
stays: it is what makes a stale `.rsm` harmless. It needs the detailed
`.map` next to the executable.

#### §6.41 – §6.44 — the record of a field chain, by name

The walk first asks the declared type: the type index of the local in
the numbering of its unit (§4.17, consumer note "the first segment of a
field chain") and the type number of a field (§4.9, "Whose field, and
of what type"). What follows is reached only where that gives nothing — a
local whose type declaration cannot be located, a member that stayed
untyped. All of it is in
[DPT.Debugger.Evaluate.pas `Evaluate`](DPT.Debugger.Evaluate.pas):

* **§6.41, §6.42 — the first segment.** A record that the number of
  the local, or of the unit variable of the same name (§4.4), leads to
  as a file-wide id is dropped when it does not declare the field asked
  for. Then a local `X` is taken to be of the record `TX`
  (`KonsMis: PKonsMis` → `TKonsMis`) when that is a discovered record
  that declares the field, before the search for the one record with a
  field of that name (`FindRecordsByMemberName`).
* **§6.43, §6.44 — a record inside a record.** An untyped member is
  looked up by its size and the name of the next field
  (`FindRecordBySizeAndMemberName`). When several records fit, two
  names are tried in this order: `T<outer stem><member>`
  (`TComputer.OS` → `TComputerOS`) and `T<member>` (`TUser.RecHeader` →
  `TRecHeader`). A candidate counts only when it is a discovered record
  that fits the size of the member, with less than 8 bytes to spare —
  the padding at the end of the record —, and declares the next field.

These are name conventions; §6.78 lists them among what does not use
the type definitions yet, and whether a field of the test corpora still
reaches them has not been counted. Pinned by
`Test.DPT.Rsm.Taifun.TestComputerLocalRecordBridgePreconditions` (what
the reader delivers for `Computer` on TFW) and
`TestMcpEvaluateSharedHeaderRecordViaTMemberConvention` (a shared
header record beside a decoy of the same size).

#### §6.45 — the type of a field of another unit is in the field record

The entry claimed that the `.rsm` does not say which record a field of
a record type of another unit is, and that only TD32 does. It is
refuted: §4.9, "Typing the member". The number in the field record is
the type number of the field in the numbering of the record's unit, and
[`TRsmReader.FieldRecordType`](DPT.Rsm.Reader.pas) follows it to the
declaring unit. Measured against TD32 — every field that TD32 types
with a class or record whose name is unique in the file:

| File | compared | same struct | other struct | untyped | member not listed | struct not listed |
|------|----------|-------------|--------------|---------|-------------------|-------------------|
| DebugTarget Win32 (same build) | 415 | 414 | 0 | 0 | 0 | 1 |
| TFW (`.rsm` of June, `.tds` of October) | 11,097 | 10,059 | 1 | 5 | 147 | 885 |

The comparison matches instances of generic types too: TD32 names
`%Name__N$args%` with mangled arguments, the `.rsm` `Name<Unit.Arg,…>`,
and the test helper brings both to one form (`CompareFieldStructTypes`).
The one field of TFW with another struct is a difference between the
two builds: TD32 names a type the `.rsm` of June does not contain. The
struct the fixture comparison does not find is a difference of spelling
in the helper. 12,501 further fields of TFW were left out because the
name of the struct is not unique in TD32.

Pinned by
`Test.DPT.Td32.Reader.RsmFieldStructTypesAgreeWithTd32OnTheFixture`
(none other, none untyped), `Td32AndRsmResolveCrossUnitMemberTypeEdge`
and `Test.DPT.Rsm.Taifun.TestTfwFieldTypesAgreeWithTd32`
(`TComputer.OS` → `TComputerOS`, `TUser.RecHeader` → `TRecHeader` on the
`.rsm` alone; the whole-file comparison runs when a `TFW.tds` lies next
to the fixture files, which is not the case in the repository's test
data).

#### §6.46 — TD32 first, where the binary has it

When TD32 information is loaded,
[`TVariableEvaluator.TryTd32DottedWalk`](DPT.Debugger.Evaluate.pas)
runs before the walk over the `.rsm` tables, which stays as it is and
is the fallback.

* **Loading.** [`TExeDebugInfo.LoadTd32`](DPT.Debugger.DebugInfoCache.pas),
  on behalf of `TDebugger.LoadDebugInfoFromExe`: `<exe>.tds` when it exists, else
  TD32 information embedded in the executable. The reader is kept only
  when it has structs, and a file that cannot be read is no error.
  `Td32Reader = nil` means the session has the `.rsm` alone. The struct
  kinds of the TD32 reader are `tkClass` / `tkRecord`, so that a unit
  can use both readers.
* **Scope: chains of records.** The first segment is a local that is a
  record or a pointer to one (`Computer: PComputer`); its TD32 type
  comes from the procedure and frame records of the TD32 information
  itself (`TryGetTd32FrameLocalTypeIdx`). The offset of a member is
  added to the base, and a pointer to a record is followed
  ([`TTd32Reader.TryGetPointerTarget`](DPT.Td32.Reader.pas): the width
  of the attribute field of a pointer type differs between versions, so
  the first plausible type index in its record is taken, and the caller
  accepts it only when it is a struct). The walk declines as soon as a
  hop touches an instance of a class, as the first segment or as a
  field, and for an unknown member, a unit variable as the first
  segment and a nil pointer on the way. The `.rsm` walk, which has the
  logic for VMT offsets, registers, spill homes and ancestors, then
  runs. An early version that walked classes through TD32 broke nine
  MCP tests of the fixture.
* **Locals and frames** stay with the `.rsm`: `GetLocals`,
  `GetLocalAddress`, the routine of an address.
* **The terminal.** Without a type argument
  `Td32TerminalFormatterName` picks the formatter from the TD32 type: a
  class → `object`, `TGUID` → `guid`, another record → `record`, the
  CodeView scalars → `int` / `int64` / `single` / `double` /
  `extended` / `bool` / `char` / `ansichar`. For the integer and
  Boolean scalars the width and the sign come from the type and not
  from the gap to the next member. A string or array terminal has no
  formatter there: the name is then left to the `.rsm` walk, unless
  the caller names the type.
* **Two readers, no common interface.** The `.rsm` walk calls services
  that mean nothing for TD32 (the file-wide ids, the name conventions
  above, enum and property resolution), and the member records differ:
  an `.rsm` member has a size and, in a class, an offset that includes
  the VMT slot; a TD32 member has name, offset and type index.

The evidence of the entry was TFW with its `.tds` (357 MB, about 1 s to
load, 62,582 structs): `Computer.OS.Name` → `Windows 11`,
`Computer.OS.MajorVersion` without a type argument → `10`,
`Computer.RecHeader.Version` → `26050000`, each checked against
`read_memory`. In the repository the two readers are compared by the
tests named under §6.45, and the live tests of the fixture units run
with and without TD32 (`TDebugger.UseTd32`).

#### §6.47 — a `TGUID` local shown as an enum

On Test.Tfw a local `G: TGUID` was shown as `enum: <unknown> (16)`: its
type number, taken for a file-wide id, was the id of an enum. That
lookup no longer exists — an enum is chosen only by the tables of the
local's unit (§4.20), which say "no enum" for this local, and the
number is read as the varint it is (§4.2). The guard the entry first
added, which believed `enum` only when the value named a constant, went
with the lookup. What stays from the entry:

* the formatter `guid` ([`TDebugger.FormatGuid`](DPT.Debugger.pas)): it
  reads the 16 bytes at the address — the 8 bytes of a slot are too
  few — and writes `{4F9A2C10-1111-2222-3333-444455556666}`;
* a `TGUID` local is typed by itself: a record of 16 bytes whose type
  is called `TGUID` ("§6.95" below) and, with TD32, by
  `Td32TerminalFormatterName`.

Pinned by `Test.DPT.Rsm.LocalsReader.TestGuidLocalNotEnum32/64`,
`TestMcpEvaluateGuidLocalWithGuidType`,
`TestMcpEvaluateGuidLocalAutoDetectedViaTd32` and, without a type
argument and without TD32, by
`Test.DPT.Rsm.FieldTypes.TestLocalsByTheirDefinitionRsmOnly32/64` (a
local, and a field and a unit variable in its siblings).

#### §6.88 — character types

`evaluate` of a `Char` variable answered "could not be auto-typed": the
name of the declared type picked the formatter of a variable then, the
character types were not among the names, and no formatter for a
single character existed. Now:

* **Formatters.** `char`, also registered as `widechar`, reads two
  bytes and `ansichar` one
  ([`TDebugger.FormatChar`, `FormatAnsiChar`](DPT.Debugger.pas)).
  [`FormatCharCode`](DPT.Debugger.Types.pas) writes the value: the
  character in quotes with its code, `'A' (#65)`, an apostrophe doubled
  as in the source (`'''' (#39)`), and the code alone, `#9`, for what
  does not print — control characters, the surrogates, `$FFFE` and
  `$FFFF`, and every `AnsiChar` above 126, whose meaning depends on a
  code page the value does not carry.
* **By the type.** A WideChar range (`$51`: `Char`, `WideChar` and
  every type declared from them) → `char`, two bytes; an AnsiChar range
  (`$42`) → `ansichar`, one byte ("§6.95" below; first by the names
  `Char`, `WideChar`, `AnsiChar`). That types a local, a parameter, a
  unit variable and a field of a class or of a record.
* **By TD32.** `Td32TerminalFormatterName` maps the CodeView types
  `$71` (wide character: `Char`, `WideChar`) and `$61` (the "Pascal
  char": `AnsiChar`). The walk through TD32 keeps a terminal only when
  it can be formatted, so a character field of a record local is
  resolved there now.
* **What a record field showed before.** A record field that cannot be
  typed is shown as an integer as wide as the field. The width was the
  distance to the next field then: for the `AnsiChar` field of
  `TCtRecord` on Win64 two bytes, the character and the padding behind
  it — `32712 (0x7FC8)` for `#200`. It is the size of the field's type
  now (§4.14 "The size of a field").

Pinned by [Test.DPT.CharTypes.pas](../Test/Test.DPT.CharTypes.pas) on
the fixture unit `DebugTarget.CharTypes`: `TestFormatCharCode`;
`TestLocals…` (locals, parameters and unit variables, alone and as
fields of a record, with their neighbours, and the type arguments);
`TestFields…` (fields of a class and of a record in it), each for Win32
and Win64, with and without TD32; `TestTd32Types32/64` (the two type
numbers in the TD32 information of the fixture, and that the record
field is resolved by the walk through TD32).
`Test.DPT.InlineBlocks.TestLoopForms32/64` reads the `Char` variable of
a `for … in` loop through `evaluate`.

#### §6.89 — a member of the object written without `Self`

In a method the source lets a name be a member of the object: `FCount`
for `Self.FCount`. `evaluate` knew a name as a local, a captured
variable or a unit variable and answered "Unknown variable" for a
field; the member had to be written with `Self`. Now
[`TVariableEvaluator.TryRewriteMemberOfSelf`](DPT.Debugger.Evaluate.pas)
is asked for a name whose first identifier is no local, parameter or
captured variable of the paused routine, and before a unit variable is
looked for — the order of the source. Where the identifier is a member,
`Self.` is put in front and the name is evaluated like any name written
with `Self`, with the rewrites of §4.22 for the body of an anonymous
method and for a captured `Self`.

* **Which class decides.** The class the routine has its `Self`
  declared with: the class the method belongs to, not the class of the
  object the method runs for. A member only a descendant declares is no
  name in the source of the method either. In `TIsRoot.IsRootMethod`,
  called for a `TIsHost`, `GIsTwin` is the unit variable although the
  object has a field of that name, and `FIsBase` and the properties
  `IsBase` and `IsPub` are unknown; `Self.GIsTwin`, `Self.FIsBase`,
  `Self.IsBase` and `Self.IsPub` read the object as before. In the body
  of an anonymous method the class is the one the captured object is
  declared with ([`FindCapturedObject`](DPT.Debugger.Evaluate.pas): the
  field `Self` of the class of captured variables, or of an enclosing
  one).
* **The ancestors are those of the definitions.**
  [`TRsmReader.DeclaredClassChain`](DPT.Rsm.Reader.pas) follows the
  parent that the definition of a class or of an old-style object names
  (`RefNumber`, §4.21) from unit to unit and returns the discovered
  structs on the way: the type itself, its parent, the parent of that.
  A type that is no discovered struct is left out and the chain goes on
  behind it. (`ParentName` was no help when this was written: for
  `TIsComp = class(TComponent)` of the fixture the layout pass of the
  time had `TGiHolder` as parent in the Win32 file and `TStringList` in
  the Win64 file. It comes from the same definitions since, §5.2.) The
  chain is `TIsComp`, `TComponent`, `TPersistent`, `TObject`, and
  `FGiList` and `FCount` are no names in its method. The
  parent of `TIsGenChild = class(TIsGen<Integer>)` is the instance
  `TIsGen<System.Integer>`, which has a class definition of its own;
  the chain of a class declared inside another begins with
  `TIsOuter.TIsInner`. Only a type whose definition is a class, a
  record or an object has a chain: the struct of a type is looked up by
  the names of the type, and in the unit System of TFW's Win64 file a
  struct is called `INT16` like `SmallInt`, the `Self` of
  `TSmallIntHelper`.
* **Fields.** The name is a member when a struct of the chain declares
  a field of that name itself.
* **Properties.** Else it is one when a struct of the chain declares a
  property of that name ([`TRsmReader.FindOwnProperty`](DPT.Rsm.Reader.pas),
  §4.16) — the private and protected ones included, as in the source of
  the method. Else when the object has a property of the
  name in its runtime type information (§6.37 above) at the level of
  the deciding class or above:
  [`TDebugger.TryResolveRttiProperty`](DPT.Debugger.pas) takes the name
  of the chain's first struct as `AFromClass` and passes over the
  levels in front of it, in the table of the published and in that of
  the public properties. The runtime type information names a class as
  the struct is named, also an instance of a generic class
  (`TIsGen<System.Integer>`) and a class inside a class
  (`TIsOuter.TIsInner`). The unit in braces that the type list of a
  unit puts in front of an instance's name is not part of either.
* **What has no such names.** A routine without `Self`. A class method:
  its `Self` is declared with a metaclass. A method of a helper for a
  type that is no class and no record: its `Self` is the value. The
  body of an anonymous method that captured no object. A
  method of a record or of an old-style object has them: the fields,
  for an object also those of its parent.
* **Order.** A local, a parameter or a captured variable of the name
  comes first: in `TIsHost.IsMethod` the local `FIsRoot` is read and
  `Self.FIsRoot` is the field of the ancestor; in `TIsHost.IsMake` and
  in the body it creates, `FIsHidden` is the captured local and
  `Self.FIsHidden` the field. The member comes before a unit variable:
  `GIsTwin` in a method of `TIsHost` is the field, and the unit
  variable is written `DebugTarget.ImplicitSelf.GIsTwin`. A unit
  variable that no member is named like is read as before.

On TFW (Win32 / Win64) 440,292 / 444,400 routines have a `Self`.
412,281 / 416,364 of them have a chain, and its first struct is the
class the routine's name is qualified with for 403,412 / 406,632. The
other 8,869 / 9,732 begin with an ancestor, because the class itself is
no discovered struct, or are methods of a helper, whose `Self` is
declared with the type it helps. 28,011 / 28,036 have no chain: class
methods, and helpers for a type that is no struct.

**Found on the way: the self pointer of a Win64 VMT.**
[`TVariableEvaluator.TryReadParentVMT`](DPT.Debugger.Evaluate.pas) —
the ancestors of the running object, for a field `FindClassMember` does
not find through the parents of the struct — and
[`TDebugger.StrictObjectClassName`](DPT.Debugger.pas) (§6.36 above)
confirm a VMT by the pointer to itself it holds, and looked for that
pointer 176 bytes in front of the VMT of a Win64 target. The Win64
run-time library is built with `CPP_ABI_SUPPORT`, which moves every
slot in front of the methods three pointers further away (System.pas,
`CPP_ABI_ADJUST`): the self pointer is at −200, as the class name is at
−136 and the parent at −120, which the code had right. So neither
worked for a Win64 target. An inherited field of a class of another
unit was "could not navigate" — `Self.FTag` in a method of a
`TComponent` descendant, where `Self.Tag` was read through the runtime
type information — and an interface reference was not named by the
class that implements it. Both had tests for Win32 only.

Pinned by [Test.DPT.ImplicitSelf.pas](../Test/Test.DPT.ImplicitSelf.pas)
on the fixture unit `DebugTarget.ImplicitSelf`, for Win32 and Win64,
each with and without TD32:

* `TestMembersOfTheObject…` — in a method, in the method that creates
  an anonymous method (its `Self` is a captured parameter) and in the
  body: a field, a field of a record field, a string, an enumeration, a
  private field, a field of the ancestor, a public and a published
  property, a chain through an object field; the local and the captured
  local of the name of a field; the field of the name of a unit
  variable, and that variable by its qualified name; a name nothing
  has; the protected property, read with and without `Self`.
* `TestInheritedMembers…` — the method of the ancestor called for a
  descendant; methods of `TComponent` descendants with and without a
  field of their own (`FTag`, `FName`, `Tag`, `Name`), and the fields
  of the classes the layout pass makes the parent; the method of a
  class whose parent is an instance of a generic class; the chain of
  each.
* `TestGenericAndNestedClass…` — the method of a generic class itself
  and of a class inside a class: field, property and chain, and the
  field of the descendant declined.
* `TestRoutinesWithoutAnObject…` — a body that captured no object, a
  class method, a procedure.
* `TestSelfThatIsNoObject…` — the method of a record, of an old-style
  object that inherits from another, and of a helper for `SmallInt`.

`Test.DPT.ClosureSelf` reads `FCsRoot` without `Self` in a body and in
a method whose `Self` is captured — both were pinned as declined — and,
in the inner body of an anonymous method inside an anonymous method, a
field and a property; on the first line of a body the name is declined.
`Test.DPT.Rsm.Taifun.TestTfwDeclaredClassChainOfSelf` counts the chains
on TFW, asserts the shares above with a margin, and that the `Self` of
`TSmallIntHelper.ToBoolean` has none. The Win64 offset is pinned by the
64-bit runs of `TestInheritedMembers…` (`FTag`, `FName`, the field of
the generic parent) and by
`TestMcpEvaluateInterfaceLocalNamesImplementor64`.

#### §6.95 — how a value is read: the definition of its type

Until this entry the formatter of a value came from three places, none
of which knows the type: the **name** of the type, compared with a list
of built-in names (`Integer`, `Cardinal`, `string`, `TDateTime`, …);
for a field the **primitive type id** a pass over the whole file read
from three byte forms of its record (§4.9 "Removed"); and the fixed
table keyed by the type numbers of one program. A type of the program's
own — `TFtHandle = type Cardinal`, a subrange, `string[7]`, `LongBool`
— has none of the names, and a name says nothing certain: another unit
can declare a record `TDate` or a string type `AnsiString`.

Now the type index of the value — of a field (`Member.UnitTypeIdx`), a
parameter or local, a unit variable — is followed to the definition of
the type in the unit that declares it
([`TRsmReader.TryGetTypeDef`](DPT.Rsm.Reader.pas), §4.21), and
[`TVariableEvaluator.FormatterForTypeDef`](DPT.Debugger.Evaluate.pas)
reads the answer from it:

| Definition | Formatter | From the definition |
|---|---|---|
| `$41` Boolean range | `bool` | the width: `Boolean` 1, `WordBool` 2, `LongBool` 4. All bytes are read — `LongBool($00010000)` is `True`, and its low byte is 0 |
| `$42` AnsiChar range | `ansichar` | — |
| `$51` WideChar range | `char` | — |
| `$44`, `$56` integer range | `int`; `uint` for 4 bytes without a negative value; `int64` / `uint64` for 8 bytes | the width, and the sign: a lower bound below 0. A signed type of 1 or 2 bytes is sign-extended (`-100..100` is one byte); an unsigned one of 1 or 2 bytes reads the same either way and stays `int` ("§6.99 — numbers" below) |
| `$49` floating point | `single`, `double`, `extended`, `real48`, `currency`; `int64` for `Comp` | the format byte (§4.21). `Extended` of a 64-bit program has format 2 and is read as the `Double` it is |
| `$4A` set | `set` | the size, the first byte and the element type ("§6.99 — sets" below) |
| `$4B` ShortString | `shortstring` | — |
| `$52` / `$55` / `$5B` | `ansistring` / `widestring` / `string` | — |
| `$4D` record of 16 bytes named `TGUID` | `guid` | the one type still told by its name: a record definition has nothing but its size and its fields |

Everything else is typed as before: an enumeration by the enum tables
of the unit (§4.20), which are asked first; a class by the declaration
the index leads to; a record or pointer by the walk. The kinds without
a formatter — arrays, procedural types, metaclasses — stay untyped
(§6.99).

[`FormatterForUnitType`](DPT.Debugger.Evaluate.pas) wraps the two steps
and is the one place the four paths of `AutoDetectFormatterName` ask —
field, class-typed field, whole-name local, whole-name unit variable —
and the getter of a property (`GetterResultOf`). The width and the sign
it returns are applied where the bytes are read: a value read from a
slot of 8 bytes is cut to the width of its type.

**The name table is gone.** The list of built-in names
(`FormatterForImportedType`) stayed at first for a type index that
leads to no definition. With it switched off no test of the suite
failed, and counted over TFW it had nothing to decide
(`AuditTypeIndexConsumers`): the type index of each of the 17,283
unit-level variables leads to a definition, and of the 1,986,023 /
1,979,372 parameters and locals (Win32 / Win64) 7 / 14 do not — none of
which has a type name, because they are no variables of their routine
(§6.100). It was removed.

**The fixed table** `FPrimitiveTypeFormatters` is left for two kinds of
value (§6.58): the member the evaluator makes up for a property that
was resolved through the run-time type information and that the type
definitions do not declare ("§6.99 — numbers" below), and a whole-name
variable whose type index is not resolved in its unit.

Pinned by
[Test.DPT.Rsm.FieldTypes.pas](../Test/Test.DPT.Rsm.FieldTypes.pas) on
`DebugTarget.FieldTypes`, each for Win32 and Win64, with and without
TD32:

* `TestFieldsByTheirDefinition…` — every field of `TFtHolder` through
  `evaluate`, with and without `Self`: `TFtHandle`, `TFtCount`, the
  subranges `-100..100` and `1..12`, an anonymous `0..5`, the subrange
  of the other unit; `TFtFlag`, `LongBool($00010000)`,
  `WordBool($0100)`; `TFtName`, `TFtRaw`, `string[7]`, `string[3]`;
  `TFtRatio`, `Extended`, `Comp`, `Currency`, `Single`; `TFtLetter`; a
  `TGUID`; the fields of a record field and of one with a variant part.
  Leakage guards: `DebugTarget.FieldTypes.Other.AnsiString`, a
  `type string`, is read as the UTF-16 string it is; that unit's
  `TDate`, a record, is shown as a record and its field read;
  `TFtVariant`, a record of 16 bytes like a `TGUID`, stays a record.
* `TestUnitVariablesByTheirDefinition…`, `TestLocalsByTheirDefinition…`
  — the same types as unit variables and as locals, a `TGUID` among
  them. (Until these tests no test read a `TGUID` without a type
  argument and without TD32.)
* `TestDefinitionsOfTheFieldTypes32/64` — tag, size, sign and format
  byte of the definitions the fields lead to.

`Test.DPT.Rsm.Reader.TestStringFieldsByTheirDefinition32` replaces the
pin of the three byte forms. Every expected value follows from the
argument of the probe call in the fixture's source.
`Test.DPT.Rsm.TypeIndex.TestTypeIndexAudit32/64` and
`Test.DPT.Rsm.Taifun.TestTfwTypeIndexConsumers` assert that the type
index of every unit-level variable leads to a definition and that no
parameter or local without one has a type name.

#### §6.99 — numbers: unsigned integers, `Real48`, `Extended` by name

Three things the definition of a type says and the evaluator did not
use (the first part of the former §6.99; what is left of it stays
there).

**Unsigned integers of four and eight bytes.** The formatters `int`
and `int64` print a signed number, so a `Cardinal` above 2,147,483,647
and a `UInt64` above `High(Int64)` were shown negative. The lower bound
of the definition tells the two apart — it is not below 0 for
`Cardinal`, a `type Cardinal`, a subrange `0..3000000000`, `NativeUInt`
and `UInt64` — and
[`FormatterForTypeDef`](DPT.Debugger.Evaluate.pas) now picks by it:

| Size | Lower bound below 0 | Formatter |
|---|---|---|
| 1, 2 | yes | `int`, sign-extended |
| 1, 2 | no | `int`, in its width (unchanged: the value reads the same) |
| 4 | yes / no | `int` / `uint` |
| 8 | yes / no | `int64` / `uint64` |

`NativeUInt` follows its size: `uint` in a 32-bit program, `uint64` in a
64-bit one. `uint` and `uint64`
([`FormatUInt`, `FormatUInt64`](DPT.Debugger.pas)) print the unsigned
number and the same hexadecimal form as their signed twins, and clamp
to a narrower known width the same way (`type=uint64` on a `Cardinal`
field reads its four bytes).

With TD32 the CodeView type of the value decides, for a whole-name
local and for the walk through a record local
([`Td32TerminalFormatterName`](DPT.Debugger.Evaluate.pas)): `$22` /
`$75` → `uint`, `$23` / `$77` → `uint64`; the unsigned types of one and
two bytes stay `int`. Measured on the fixture: `type Cardinal` is
`$75` and `Word` `$73` on both platforms, `NativeUInt` is `$75` in the
Win32 and `$77` in the Win64 build; the subrange `0..3000000000` is a
type of its own above `$1000`, none of the primitives. Both sources
have to arrive at the same name: the width the definition gives is
applied only when the definition names the formatter that was picked.

A getter that returns such a value is called like one that returns an
`Integer` (`GetterResultOf`: `uint` comes back in the result register,
`uint64` in that of a 64-bit program only).

**`Real48`.** Six bytes: byte 0 is the exponent, biased by 129 — 0
means the number is zero whatever the other bytes hold —, the top bit
of byte 5 is the sign, and the 39 bits between them are the mantissa
behind an implied leading 1. [`Real48ToDouble`](DPT.Debugger.Types.pas)
builds the `Double` from them without arithmetic (every `Real48` is a
`Double` exactly); the formatter `real48` prints 11 significant digits.
The definition is a `$49` of 6 bytes with the format byte 0; in TD32
the type is `$44`, on both platforms. Before, a `Real48` field of a
class was declined, and one of a record was shown as the `int` its
first four bytes make (`138` for 815.75: the exponent byte `$8A`).

**`type=extended` asked for by name** read ten bytes in a 64-bit
program as well, where `Extended` is a `Double` — `-INF` for 815.125.
`extended` now reads what `Extended` is in the program: the 80-bit
format in a 32-bit one, a `Double` in a 64-bit one
([`FormatExtended`](DPT.Debugger.pas)). `extended80` reads the ten
bytes of the 80-bit format in either (a `TExtended80Rec`). Without a
type argument nothing changed: the definition says `double` for the
`Extended` of a 64-bit program, and TD32 says `$41` there (`$42` in the
Win32 build).

**A type argument that names no formatter** is answered with the list
of the formatters. For a dotted name the answer used to be the hint of
a name that cannot be navigated, which the walk seeds before it starts.

**A property resolved through the run-time type information** (§4.16,
consumer note) was the one place a `Cardinal` stayed signed. That
information says where the value is and whether it is a string; the
member the evaluator made up for the property had the primitive id of
an `Integer` whatever the type, and was read as four signed bytes: a
`Cardinal` negative, a `UInt64` as its low half, a `Byte` together with
the three bytes behind it (`29655` for 215 in the fixture). The type
definitions declare the property with its type (§4.16), and
[`RttiPropertyMember`](DPT.Debugger.Evaluate.pas) now gives the member
that type (`PropertyAsMember`), so the value is read like a field of
it. Only a property the definitions do not declare keeps the primitive
id and the fixed table. No fixture has one: with the table switched off
for such members no test of the suite fails (before the change 22
did), and a class of a unit compiled without debug information
(`{$D-}`, no line of it in the `.map`) has its definition with its
properties and their types all the same (`TNuPlain`).

A getter found that way was also called whatever it returns. A value
that does not come back in the result register — a `Double`, a record,
a 64-bit integer of a 32-bit program — left the register holding
something else, and that was shown (with the check switched off, the
fixture's `NuRatio`, -203.75, reads a denormal such as `2.5E-316`).
Such a getter is now declined with the hint of the declared path
(`UnsupportedGetterHint`), when the definitions declare the property.

Pinned by [Test.DPT.Numbers.pas](../Test/Test.DPT.Numbers.pas) on
`DebugTarget.Numbers`, each for Win32 and Win64; every expected value
follows from the argument of `NumbersProbe`, and every unsigned value
has its highest bit set:

* `TestReal48ToDouble` — the decoder against what the compiler of the
  test makes of twelve numbers, and against the bytes of 1 and -1
  written out.
* `TestDefinitions…` — size and lower bound of the definitions of
  `Integer`, `Cardinal`, `type Cardinal`, `0..3000000000`,
  `NativeUInt`, `NativeInt`, `UInt64`, `Int64`, `Word`, `Byte`, the
  format byte of `Real48`, and the declared properties of `TNuPlain`
  with the definitions of their types.
* `TestFields…`, `TestUnitVariables…`, `TestLocals…` (with and without
  TD32) — value and formatter of each, with and without `Self`, the
  fields of a record field and of a record local among them. Leakage
  guards: the signed integers beside the unsigned ones stay negative,
  a `Word` and a `Byte` with their highest bit set stay `int`,
  `Extended` is read by its definition, an array of bytes is declined.
  Properties: `NuCalc` (a getter that returns a `Cardinal`),
  `NuCalcHuge` (`UInt64`: read in the 64-bit program, declined in the
  32-bit one), `NuRatio` (`Double`: declined), three that read a
  field — the `Byte` one with another `Byte` directly behind the
  field —, and those of `TNuPlain`, the class without debug
  information.
* `TestTypeArguments…` — `int` on an unsigned value and `uint` on a
  signed one, in four and eight bytes; the width clamp of `uint` and
  `uint64`; `extended` on a field and on a unit variable, `extended80`
  on ten bytes the fixture fills by hand; `real48`; an unknown type
  name on a whole name and on a dotted one.
* `TestTd32Types…` — the CodeView types above, and the walk through
  TD32 for an unsigned and a `Real48` field of a record local.

`Test.DPT.Issue21.TestInlineVarsTypedByImportNameLive…` expects `uint`
for its `Cardinal` local, and `Test.DPT.Rsm.FieldTypes` reads its
`Real48` field instead of expecting it declined.

#### §6.99 — sets

A value of a set type is shown as it is written in source —
`[scRed, scBlue..scBlack]`, `[]` for the empty set — where it was
declined before ("could not be auto-typed"). `FormatterForTypeDef`
answers `set` for a `$4A` definition. `set` is no formatter of the
table: the bytes of a set say nothing without its type, so
[`TVariableEvaluator.TryFormatSet`](DPT.Debugger.Evaluate.pas) asks
[`TRsmReader.TryGetSetType`](DPT.Rsm.Reader.pas) for the declared type
of the value — that of the terminal field, of the unit-level variable
or of the local the whole name is — and writes the text from that:

* **The bytes.** As many as the definition says (§4.21): the first of
  the bytes read from the slot when the set fits in them — a set
  parameter in a register has no address —, and read at the address of
  the value otherwise.
* **Which element a bit is.** Bit *n* of the value is the element with
  the ordinal value *first byte* × 8 + *n* (§4.21). The one byte `$AE`
  of a `set of 8..15` is `[9..11, 13, 15]`.
* **How an element is written** goes by the definition of the element
  type. The definition of a set names that type by a type number of
  the unit that declares the *set*; `TryGetSetType` hands it out as a
  type index of that unit, and the name of an enumeration's element is
  asked for with it (`TryGetEnumElementName`, §4.20 — a subrange of an
  enumeration answers through its base). So a set type of another unit
  and a set declared here of another unit's enumeration both name
  their elements, and a `TSeColors` of another unit shows its own.
  Boolean: `False` / `True`. `$42`: the character as in source —
  `'a'`, `''''`, `#9` (`CharCodeLiteral`; only ASCII prints, as for
  `ansichar`). An integer range: the number. A value the type has no
  name for is written as its number: between the elements of an
  enumeration with given values (`[sgLow, 6, sgHigh]`), and for a bit
  no value of the type stands for (`[True, 2]` for a `set of Boolean`
  whose byte is `$06`).
* **Runs.** Three or more elements in a row are written `first..last`,
  two are listed ([`FormatSetElements`](DPT.Debugger.Types.pas)).

`type=set` is accepted for a value whose declared type is a set, and
declined for any other ("… is not of a set type …"): unlike the other
type names it cannot be put on arbitrary bytes. Another `type=` on a
set still reads the bytes as asked. The walk of a record chain through
TD32 (`TryTd32DottedWalk`) does not take a name that is asked for as
`set`, and offers no formatter for a set by itself
(`Td32TerminalFormatterName`), so such a name is formatted by the walk
through the definitions.

A set parameter is read where it is: one passed by value at the place
its record names (the routine's copy, when it is too wide for a
register), a `const` one too wide for a register behind the address
its place holds (§4.2 "Value and `const` parameters passed as an
address"), a
`var` or `out` one where its reference points (§4.2 "By-reference
parameters").

Not read:

* a **property whose getter returns a set** — declined with the hint
  of the getter (`GetterResultOf` has no `set`).

Pinned by [Test.DPT.Sets.pas](../Test/Test.DPT.Sets.pas) on
`DebugTarget.Sets` and `DebugTarget.Sets.Other`, each for Win32 and
Win64; which elements a set has follows from the argument of
`SetsProbe`, and some values are written out as well:

* `TestSetElementsText` — the text from bytes: single elements, pairs,
  runs, a run across two bytes, a first byte that is not that of the
  value 0, no bit, no byte.
* `TestDefinitions…` — size, first element and element type of 17 set
  types (§4.21).
* `TestFields…`, `TestUnitVariables…`, `TestLocals…` (with and without
  TD32) — sets of an enumeration, of a subrange of it, of a scoped
  one, of one with given values, of three and of five bytes of bits,
  of numbers and characters that do not start at 0, of 256 elements,
  of Boolean, of a type without a name, of another unit; the sets of a
  record field and of a record local; a property that reads a set
  field; `set` asked for by name on a field of a record local, which
  TD32 walks. Leakage guards: the other unit's `TSeColors`, the bytes
  around the sets, `int` on a set, `set` on a `Byte`.
* `TestParameters…` — a set passed in a register, a `var` one, and
  the two the convention passes by reference that are declined.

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

### 5.2 Class parent resolution (from the definitions)

The definition of a class names its parent: the `T` behind the first
three values of a `$46` class and of a `$4E` object definition (§4.21
"What each tag adds"), a type number of the declaring unit, which
`TRsmTypeDef.RefNumber` holds.
[`TRsmReader.ResolveDeclaredParents`](DPT.Rsm.Reader.pas) is the last
post-process pass (phase `DeriveClassParents`) and reads it for every
class and object definition of every unit:

1. The struct the definition defines is looked up
   (`FindStructByTypeNumber`); a definition without a discovered struct
   is passed over.
2. The parent's number is followed to the unit that declares the parent
   (`FollowTypeNumber`), and from that definition upwards the first
   discovered struct is taken (`ClassChainOfDefinition`): the parent
   itself, or the nearest ancestor above it where the parent is no
   discovered struct.
3. That struct is the parent: `TRsmReader.ParentOf` returns it as an
   index into `Classes`, and `TRsmClassInfo.ParentName` is its name.
   `FindClassMember` and `FindClassProperty` go from struct to struct
   through `ParentOf`, without looking a parent up by its name;
   `FindClassMember` also takes the struct to start from as an index.

The parent does not depend on the fields of the class: a class without
a field of its own has one (`TEmptyChild = class(TComponent)` of the
fixture program, which the layout could not place).

**In the evaluator.** A segment behind a record is looked up through the
same `FindClassMember`, so the field an old-style object inherits is
read behind the object and behind `Self` in its methods
(`LIsOld.IsOldBase`, `Self.IsOldBase`): the offset an inherited field
has in the parent holds for the descendant. The checks that ask whether
the declared record has the segment at all use the index as well
([DPT.Debugger.Evaluate.pas `EvaluateVariable`](DPT.Debugger.Evaluate.pas)).
A segment behind an object is looked up in the class of the running
object and, when the parents of that struct do not have it, in the
ancestors the live VMT gives (`FindFieldViaVmtWalk`,
`FindPropertyViaVmtWalk`). Each of those classes is taken by its name
and the unit its type information names (`ClassIdxOfVMT`, §4.11), so of
two classes of one name the right one answers. That walk is what reads
a field of an object whose class has no struct, and of one whose struct
has no parent.

An instance of a generic class has a definition in every unit that uses
it. All of them lead to the one struct that was discovered for the
instance, and they name the same parent: on TFW's Win32 file 16,854 of
the 56,033 class and object definitions lead to a struct an earlier one
had led to, and 2,863 to none (counted on 2026-12-18, when a class of a
name was still one struct for the whole file).

A struct gets no parent

* when no class or object definition leads to it. Those are `TObject`'s
  counterpart cases: the helpers, which are listed as classes without
  members and whose definition is a `$57`; a record;
* when the definitions that lead to it name different parents — the
  struct stands for more than one type then. That was the case for the
  classes of one name while they shared a struct (three on TFW,
  `TPaPair<System.Integer>` on the fixture); each has its own now
  (§4.11), and neither file has such a struct left. Old-style objects
  of one name still share a struct (§6.67);
* when its definition names none: `TObject`, and an old-style object
  without a parent.

On TFW's Win32 file 180 of the 33,925 declared classes have no parent,
on the Win64 file 179 of 33,943.

Nothing in the pass looks at a layout or at a name. A class of captured
variables has `TInterfacedObject`, as its definition says (§4.22
"Parents"), and an old-style object, which is listed as a record, has
the object it descends from.

**What this replaced.** Until 2026-12-18 three steps derived the
parent, on the assumption that the file does not say it:
`TRsmStructDiscoverer` read the two bytes in front of the class name as
the id of a parent of another unit (`ParentRawId`);
`TRsmClassParentDeriver` took, for a class whose own fields begin at an
offset, the last class in front of it whose fields end there, with a
tolerance of 16 bytes; `TRsmCrossUnitParentResolver` looked the raw id
up in the type ids of the whole file where the layout had found
nothing. Measured against the definitions before they were removed
(Win32 / Win64):

| | fixture | TFW |
|---|---|---|
| declared classes (without the classes of captured variables) | 653 / 666 | 33,444 / 33,464 |
| the three steps had the parent of the definition | 28 / 26 | 3,905 / 3,870 |
| they had another class | 58 / 57 | 18,231 / 16,757 |
| they had none where the definition has one | 540 / 557 | 11,127 / 12,657 |
| no definition | 26 / 25 | 180 / 179 |

Where they had another class, the samples show classes that only end at
the same offset: `TEncoding` had `INT16`, `Exception` had
`TParserAbstract`, `TRttiField` had `TRttiObject` in place of
`TRttiDataMember`, and in the fixture `TIsComp = class(TComponent)` had
`TGiHolder` (Win32) and `TStringList` (Win64). For the classes without
a definition they had a parent in six cases on TFW's Win32 file and one
on the Win64 file, a wrong one each time (`TFontWeightHelper` → a
generic enumerator). The consequence was visible in `evaluate`: behind
`Self` in a method of `TIsComp`, `Self.FGiList` answered `nil` and
`Self.FCount` answered `0` — fields the object does not have, read from
its memory at the offsets they have in the other class. The three steps
and `ParentRawId` are removed; `DPT.Rsm.ClassParentDeriver` and
`DPT.Rsm.CrossUnitParentResolver` no longer exist.

The pass takes about 0.4 s on TFW (Win32, 56,033 definitions), where
the two it replaced took 0.2 s; the phase keeps its name and its budget
in `Test.DPT.Rsm.Taifun`.

Pinned by [Test.DPT.Rsm.Parents.pas](../Test/Test.DPT.Rsm.Parents.pas)
on the fixture, for Win32 and Win64:

* `TestParentsMatchTheSource…` reads the fixture sources —
  `DebugTarget.dpr` and the `DebugTarget.*` units it uses — and compares
  every `Name = class(Parent)` and `Name = object(Parent)` with the
  file; a class without parentheses has `TObject`.
* `TestParentsByName…` — classes of the run-time library whose parent is
  declared in another unit (`TComponent` → `TPersistent`, `TStringList`
  → `TStrings`, `Exception` → `TObject`), a class whose parent is an
  instance of a generic class and that instance, a class inside a
  class, old-style objects, and every class of captured variables.
* `TestEveryParentIsAnAncestor…` — for every struct: the parent is of
  the same kind and no class of captured variables, `ParentOf` and
  `ParentName` agree, following the parents ends, and at least nine of
  ten classes have one.
* `TestMembersThroughTheParents…` — `FindClassMember` finds a field of
  `TComponent` from a descendant at the offset it has there, the field
  of the parent of an old-style object, and the field of a generic
  parent; it does not find `FGiList` or `FCount` from `TIsComp`.
* `TestPropertiesThroughTheParents…` — for every class whose parent has
  properties, each of them the class does not declare again is found
  from the class, with the parent as its owner.
* `TestClassesOfOneName…` and `TestClassesOfOneNameLive…` — the fixture
  units `DebugTarget.Parents` and `DebugTarget.Parents.Other`, which
  declare a class `TPaTwin` and a generic class `TPaPair<T>` each, with
  different parents and fields. Each class has its own struct and its
  own parent (§4.11); no field of the classes of the one unit is found
  from the descendant in the other; live, each object shows the fields
  of its own ancestors behind `Self` and without it.

`Test.DPT.ImplicitSelf.TestInheritedMembers…` expects `Self.FGiList`
and `Self.FCount` declined in the method of `TIsComp`, live, and
`TestSelfThatIsNoObject…` / `TestRoutinesWithoutAnObject…` read the
field an old-style object inherits, behind `Self` and behind a local.
[Test.DPT.Rsm.Taifun.pas `TestTfwParentsOfClasses`](../Test/Test.DPT.Rsm.Taifun.pas)
asserts the same invariants for every struct of TFW, pins classes of
the run-time library and the VCL by name and unit (`TForm` →
`TCustomForm` → `TScrollingWinControl`, `TMBCSEncoding` → `TEncoding`,
`TRttiField` → `TRttiDataMember` …), and that at least 95 of 100
declared classes have a parent and as many classes of captured
variables have `TInterfacedObject`. `TestTfwDeclaredClassChainOfSelf`
asserts that for a class with a chain `ParentName` is the struct the
chain has behind the class, never another one and never empty.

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

**The `skRecord` kind-oracle has not been examined.** Filter (a) is
`skClass`-only. Two examples were given for a record of the name being
an unsafe sign, and neither holds: `TThreadPriority` / `TUnicodeBreak`
are not in `FClasses` on TFW, and **`TZUGFeRDXMLObjectTyp`**, a genuine
131-element enum (`xmlNone`, `xmlC…`), was listed as `skRecord` only by
the former property pass (`TRsmPropertyLinker`, §4.16). That pass
added an empty record struct for a type name without a struct that it
attached properties to — an enum among them, `TStatus` of the fixture
as well — and it ran behind `FilterPhantomEnumDefs`, so the filter
never saw those records. They are gone with the pass; no struct has
the name of either enum now. Whether the records the discoverer does
list could prune `T<Upper>`-named phantoms is open.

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
(`zoNone`/`zoBilanz`/`zoGuV`) and the 131-element
`TZUGFeRDXMLObjectTyp`. Pinned by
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
  to supersede them. Whether a record of the name could prune them has
  not been examined (above). The multi-family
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
> the bogus record (§4.24). Its former static-route residual —
> interface support for the no-process RsmDesk viewer — is **also closed**:
> `ScanTypeRegistry` now admits `I<Upper>` `$2A` names and synthesizes
> discovered `skInterface` structs (new `TRsmStructKind` ordinal), pinned by
> `TestInterfaceDiscoveredAsStruct32/64` and written up in §4.8. (The live
> naming of the declared interface type is a limit documented in §4.24,
> not an open gap.) **§6.37** (getter-backed / published property
> evaluation) and **§6.39** (`.rsm` proc `SegmentOffset` drift, fixed
> consumer-side via the `.map` fallback) are also **closed**. The only
> still-OPEN tagged §6 entry is **§6.29** (per-statement line table) — and
> that is now a *confident negative* (four rounds: the Athens `-VR` linker
> appears not to emit the table at all; lines live only in the `.map`), with
> its residual closure items explicitly parked as cost/payoff-unfavourable.
> (That status line predates the later entries: §6.25, §6.49 – §6.53 and
> §6.56 – §6.67 are open as well. §6.48 — the width heuristics of the
> classic parameter / local forms — and §6.55 — register forms — are
> closed and removed; their content is in §4.2, §4.4 and §4.5. The
> closed entries §6.36, §6.37, §6.39 and §6.41 – §6.47 stood in this
> section until 2026-12-18; they are §4.24 now, as are §6.88 and §6.89,
> and §6.85 is the subsection on `Self` in §4.22. §6.91 — two classes
> of one name, one struct — is closed and stands in §4.11; §6.90 — a
> property outside the runtime type information — is closed and stands
> in §4.16; §6.71 — the fields of a class, found by a scan in front of
> its name — is closed and stands in §4.14; §6.95 — the field linker
> that ran for the primitive type id alone — is closed and stands in
> §4.9 and §4.24; §6.96 — the size of a field — is closed and stands in
> §4.14; §6.54 — the `$23` record of the hidden result parameter — is
> closed and stands in §4.2; §6.101 — a value or `const` parameter the
> caller passes the address of — is closed and stands in §4.2; §6.105 —
> a parameter whose address the caller pushed, at the first instruction
> of its routine — is closed and stands in §4.2 "Where a parameter is
> at the first instruction"; §6.106 — the position of a parameter of
> an optimised Win64 routine behind a hidden argument — is closed and
> stands in §4.2 "Win64: the record names the argument slot"; §6.107 —
> the argument list of a method without a body — is closed and stands
> in §4.2 "A method without a body"; §6.104 — names with a letter outside
> ASCII — is closed and stands in §2 "Names beyond ASCII".) The
> highest §6 number ever used is **§6.109**; the next
> gap discovered MUST be numbered **§6.110**. Numbers are never reused or recycled — commit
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
| plain absolute VA `O+$401000` | no neighbouring pair † | no neighbouring pair † |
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
and that is what the pin asserts now (64-byte window). The absolute VA
is a u32 needle of the same kind — `$004F2100` for a statement at
`$F1100`, two bytes between zeros, which occurred after another fixture
rebuild — and is checked the same way.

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

* the **signature tail** behind the code size (§4.1 — code alignment,
  attributes, result type, owner class, calling convention, optional
  `$B6` / `$9E` items). Attributes, result type and calling convention
  are read from it (`DecodeProcSignature`), and the alignment byte is
  measured; of the attributes one bit is decoded (abstract), the owner
  class is not kept, the items, the `$A5 …` of a generic method
  and the `$1A …` of two routines from an object file not at all;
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
software breakpoint — `$CC` written into the program's code at the return
address — would remove the limit, but is no way out here: on the
developer's machines antivirus software blocks such breakpoints
(reported 2026-12-18). The `$CC` of the call injection (§4.16) is
another case: it stands on a page the debugger allocates itself. The
debugger stays with the four debug registers.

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

### 6.57 Frames, stack parameters and parameter homes the frame logic does not reach (`GAP`)

[DPT.Debugger.pas `FrameAnchors`, `GetStackTrace`, `GetLocals`](DPT.Debugger.pas),
[DPT.Win64.Unwind.pas `TWin64UnwindTable.Unwind`](DPT.Win64.Unwind.pas)
— §4.2 "Frames: where the offsets count from" says what is covered.
Not covered:

* **Win32 routine without an EBP frame** that has stack-passed
  parameters: declined (no value), and the slot of a parameter whose
  record names a copy is not worked out there either
  (`TParamPassing.TryGetEntrySlot`). No compiled Pascal routine of that
  kind was found in the fixture units — every routine of
  DebugTarget.ParamSlots and DebugTarget.Issue21 with a pushed
  parameter has a frame, also under `{$STACKFRAMES OFF}
  {$OPTIMIZATION ON}` —, but the Win32 DebugTarget.rsm has 8 records
  of that kind in routines that do not set EBP (counted once, with the
  frame rule of the §4.2 consumer note "frameless (ESP-addressed)
  procedures"; which routines was not looked at). The slot of the
  return address of such a routine is known where the thread is paused
  in it (`TryGetWin32TopFrame`); what the offsets of these records count
  from is not.
* **Win32: a routine without a frame further down the stack.** Only the
  frame the thread is paused in is worked out from its prologue; below
  it the trace follows EBP, which such a routine does not set, so its
  caller is missing. `PsTouchSpan` of DebugTarget.ParamSlots is called
  by `PsFramelessNoParam`, which `ParamSlotsProbe` calls: the 32-bit
  trace names `PsFramelessNoParam` and then the program, the 64-bit one
  all three (`Test.DPT.RefParams.TParamSlotTests.TestCallees…` asserts
  the first caller on Win32 and both on Win64). ESP of that frame is
  known — the slot above the return address of the frame on top —, but
  not how much the routine had on the stack at the call: its prologue
  and what it pushed as arguments.
* **Inside a prologue behind its first instruction, and inside an
  epilogue.** Win32: between `push ebp` and `mov ebp, esp`, and between
  the pushes of a routine without a frame, the rules for the body are
  applied. Win64: the unwind information covers every step of the
  prologue for the stack trace and the anchors, but not the epilogue,
  which the system recognises by its instructions (§4.2 "Frames: where
  the offsets count from"; `RtlVirtualUnwind` is the reference to check
  a reader of epilogues against, as
  `Test.DPT.Win64.Unwind.TestAnEpilogueRightBehindThePrologue` does for
  its first instruction). On both platforms a
  parameter is taken as not stored yet only at the first instruction
  itself. A breakpoint and a step end at the start of a statement, so
  only a pause from outside (`pause`) gets a thread there.
* **Before the first instruction** every local in memory is shown as
  the body would have it, although it is not there yet: it shows what
  the stack holds. Not pinned. (A parameter passed by value that the
  routine copies into its frame is read behind the address the caller
  passed, in its register or in its pushed slot — §4.2 "Where a
  parameter is at the first instruction".)
* **Win64: frames outside the image.** The unwind information of the
  program is read, not that of the DLLs it has loaded, so the stack
  trace ends with the first frame outside the image: a thread paused
  inside a system call shows that one frame, and a routine the system
  calls back (a window procedure) nothing below the system's frame.
  Until now such a frame was followed as if `[RBP+8]` were its return
  address, which holds for no frame layout of this platform except a
  routine that pushes RBP and allocates nothing; what that showed was
  not looked at. Each DLL has an exception directory of its own in
  memory, which `TWin64UnwindTable` could read the same way — there
  with information of version 2 and continued information, which it
  declines today. An address inside the image that no entry covers
  ends the trace as well — the import thunks (`jmp [rip+…]`, `FF 25`),
  401 routines of the Win64 DebugTarget.rsm —, although the return
  address is at `[RSP]` there. No test pauses in either.

(Closed here: a Win64 routine that does not set RBP — its home slots,
stack-passed parameters and locals are read from the anchors the unwind
information gives, and it is a frame of the stack trace; the Win64
floating-point parameter is read from the home slot its record names,
and a hidden result pointer or parent frame no longer shifts the
positions of the declared parameters — §4.2 "Win64: the record names
the argument slot". The former §6.53, stack walk and parameters at a
routine's first instruction, is closed as well.)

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
* **Fields** use the index for every decision: enumeration, class or
  record (`Member.TypeIdx` / `PointerTargetTypeIdx`, set from the
  declaration the index leads to, §4.9), the size, and how a value of a
  built-in type is read (the definition of the type, §4.24 "§6.95"). A
  member of a struct no definition leads to has no `UnitTypeIdx` and
  nothing to go by (§6.67). The class hop of a field chain still goes
  by the live VMT alone; the declared class of the field is not
  compared with it.
* **The fixed table** `FPrimitiveTypeFormatters`, keyed by type numbers
  of the fixture's main program, is still asked in two cases: for the
  member the evaluator makes up for a property it resolved through the
  run-time type information when the type definitions do not declare
  that property, and for a whole-name local or unit variable whose
  type index is not resolved in its unit (`tioUnknown`). In TFW the
  second does not occur (above). The first is left since a declared
  property takes its type from its definition (§4.24 "§6.99 —
  numbers"), and no test needs it any more: a class of a unit compiled
  without debug information has its definition too. Whether a property
  with run-time type information can be without a declaration at all —
  a class of a run-time package, whose symbols are in another file,
  would be one — is not known; the fallback could go with that answer.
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

* **Win32: a pushed parameter with the stored form is counted as a
  register parameter.** `Int(const X: Extended)` has `X 62 00 00 20
  10`, `PsAddressed(AValue: Double; ASeed: Integer)` of
  DebugTarget.ParamSlots `AValue 66 00 00 06 10`: the caller pushes
  both, yet the records have bit `$040`, so the scanner stores them as
  register parameters (`lkRegister`, position 0) and every parameter
  behind is one position late. The value does not depend on it any
  more — `GetLocals` reads the slot the record names (§4.2 "Win32: the
  record names the slot"), and counts the position itself where it
  reads the register of the position, before a routine's first
  instruction (`Win32EntryRegisterPosition`) — but kind and position
  are wrong for whoever else uses them, and for a parameter behind it
  whose record names no place. A record without fields is counted the
  same way (`PsEmptyFirst`), on Win64 as well, where it takes no
  position: in a routine whose records name no home slot the
  parameters behind it have a `RegParamIdx` one too high, and
  `TParamPassing.Win64EntryPosition` counts again (§4.2 "Win64: the
  record names the argument slot"). Telling the pushed parameter from a stored one in
  the scanner needs the frame kind of the routine — the offset is +8
  and above with a frame, 0 and above without (`Left` / `Right` of
  `TGUID.&op_Inequality`: `62 00 00 6C 00`, `62 00 00 6C 08`) —, which
  the reader does not have, or the meaning of `$040` (§6.60).
* **A `const` record without fields** has a record with a place that
  is none: `AEmpty 62 00 00 52 00` of `UefTouch` in
  DebugTarget.UnitEnums.Fields — offset 0 in a routine with a frame,
  the saved EBP — and `AEmpty 62 00 00 0E F8` of `PsEmptyFirst`, the
  slot of the parameter behind it. `get_locals` shows the eight bytes
  there. (The 64-bit record of `PsEmptyFirst` names no place: `02 00
  00 0E 00`.)
* **Parameters without a location** (declarations of imported `stdcall`
  routines, assembler routines) are stored as register parameters and
  numbered by position, although the convention of an import puts them
  on the stack. The calling convention is read from the proc record now
  (§4.1 "Code size and tail"), and at the first instruction of such a
  routine `TParamPassing.TryGetEntrySlot` gives each parameter the
  slot the convention and the widths in front of it leave (§4.2 "Where
  a parameter is at the first instruction"); kind and position in the
  model are what they were. No test stops in such a routine, so
  neither that nor that the Win32 reading of the slot leaves these
  records alone in the body (the memory form is asked for) is pinned.
  An imported routine has no body in the image either, and its
  records name no place at all (`CloseHandle`: `Handle 06 00 00 … 00`;
  the fifth parameter of `ReadFile` as well, where an abstract method
  names the slot). The pointer for a result is counted for an abstract
  method only (§4.2 "A method without a body"): none of the 178 / 179
  imported routines with an address in the two fixture files returns
  through a pointer, so what the records of one that does look like is
  not measured, and nothing counts its pointer.
* **Registers without a mapping.** Win32 numbers 16 .. 21 occur and are
  not identified (the floating-point stack is the candidate); Win64 16
  and above are XMM registers, which `TRegisters` does not carry. A
  local or parameter kept there has no value, and neither has a Win64
  floating-point parameter before the routine's first instruction,
  where it is still in the XMM register of its position. Counted over
  the parameter records of the Win64 fixture file, once: 62 name such a
  register (16: 17 records, 17: 16, 18: 7, 19: 3, 22: 19).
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

### 6.67 One record per name for the whole file (`UNCERTAIN`)

[DPT.Rsm.StructDiscoverer.pas `Run`, `FindClassIdxByName`](DPT.Rsm.StructDiscoverer.pas),
[DPT.Rsm.Reader.pas `FindStructByTypeNumber`](DPT.Rsm.Reader.pas)
— the members of a struct are the fields of its type definition
(§4.14), each with its type number. What is still missing is on the
side of the structs: `FindClassIdxByName` in the discoverer keeps the
**first record of a name**. A class is listed once per name and
declaring unit (§4.11), a class of captured variables once per class
(§4.22); the type information of a record does not name its unit, so
the byte range the record stands in or the number of its type entry
would have to tell two of a name apart. Old-style objects are listed as
records and share this.

* A second record of a name in another unit is **not listed**
  (`_CACHE_DESCRIPTOR` of System and of Winapi.Windows;
  `TGiSameName<Byte>` of the two fixture units, two different generic
  records of one name). Its field records answer `fokNamedNoStruct` and
  are skipped, no definition is listed for it, and a field or variable
  of that type leads to no struct.
* The most frequent case in TFW: `TTypeInfo` is a record of `System`
  and of `System.TypInfo`. Only the first is listed, so `PTypeInfo` of
  `System.TypInfo`, the type of 2,641 members on Win32, has no target
  struct (of TFW's 17,504 members of a pointer type, 6,712 have one;
  most of the rest point to no struct at all — `Pointer`, `PWideChar`,
  `PInteger`).
* For an instance that is the same type in several units,
  `FindInstanceStruct` takes the one listed struct after checking the
  `{Unit}Name<Arguments>` entry of the unit it stands in (§4.21);
  `TestInstanceLeakageGuards32/64` pins that the other unit's type of
  the same name does not get it.
* **A record listed a second time** under a name its unit knows as
  another struct (`TValueHack`, `TOFNotifyEx` of TFW, §4.14 "What no
  definition leads to") is the reverse case: a struct that no
  definition leads to. It keeps the members of its field table, without
  types.

Where the typing of the members stands
(`Test.DPT.Rsm.UnitEnums.AuditMemberTyping`; structs with at least one
member):

| File | structs | members | with type index | typed with a struct | structs without any index (members) |
|------|---------|---------|-----------------|---------------------|-------------------------------------|
| DebugTarget Win32 | 1,501 | 6,910 | 6,910 | 1,012 | 0 |
| DebugTarget Win64 | 1,517 | 7,116 | 7,116 | 1,044 | 0 |
| TFW Win32 | 37,004 | 219,786 | 219,763 | 72,644 | 2 (23) |
| TFW Win64 | 37,014 | 219,703 | 219,680 | 73,327 | 2 (23) |

(Before the fields came from the definitions, 2026-12-22: TFW Win32
37,094 structs with 221,741 members, 218,374 of them with an index and
71,697 typed with a struct; 268 structs with 2,456 members had no
index, 154 of them instances of generic types that listed a
neighbour's fields. Earlier states — before the classes of captured
variables, before the registry entries of generic instances — are in
the history of this file.)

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

[DPT.Rsm.TypeDefs.pas `TRsmTypeDefWalker.Trailer`](DPT.Rsm.TypeDefs.pas)
— see §4.9 for the grammar. The record is read as a member of a type
definition, to its end; not decoded:

* the `$09` item: one varint, the same value for the fields of one
  struct or group of structs (`UefBareCount` of the fixture: 17);
* the constructor arguments of an attribute, which the walker reads
  past (§6.75); 52 of 353,719 TFW records have them;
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
  is absent behind the latter. Behind the record of a parameter or
  local the whole attribute record is passed over (§4.2 "The attribute
  record behind a record"); what its item `$17` says is not used, and
  an item `$13` (TFW, behind `_errno` of `Winapi.Dwmapi`) is not in the
  grammar. Seen and not read: items `$04`, `$20`; the same record in
  import blocks (§6.56) and behind `$25` constants (§6.65).
* A **nested routine** has the `$11` item too, behind its scope (`63 9C
  11 9D 32 35 32 FF` — a routine numbered 3239 inside 3213, which `$9E 35
  32` then announces as `InternalFloatToText`). The parent of a nested
  routine is therefore in the file; no consumer reads it (the debugger
  cannot show the locals of the enclosing routine).
* **`$6A` / `$6B`** bracket the declarations made inside a routine;
  they are not read (the items alone decide). The same pair brackets
  the arguments of a procedural type among the type definitions
  (§4.21 "Procedural types"). Parameter records stand between them
  outside any routine scope as well — `6A 21 04 'Self' 06 00 00 65 0A
  00 6A 6A 23 06 'Result' 06 00 00 5D 0A 00 6B 6B 6B`, twice in each
  DebugTarget.rsm — and are not read there; what declares them was not
  looked at.
* One constant of TFW stays without a routine: `providers` in
  `iexVirtualBitmaps` (1 of 824 on Win32, 1 of 874 on Win64), whose
  routine (`TIESlippyMap.Create`) has only address-less records (the
  linker removed it, the constant stayed). The three constants of
  operator routines now find their routine through `RsmReadRoutineName`
  (§4.1).

**The numbers of the import block** are known: every named record of
the import block takes the next number, the first one 2 — the segment
headers (`$64`, `$65`), the type imports (`$66`), `$6E` and the symbol
imports (`$67`); `$9F` and `$9C` take none
([`TRsmScanner.WalkImportBlock`](DPT.Rsm.Scanner.pas),
`ImportedDeclaration`). The `$35` records behind the block go on with
the count, then the unit's own declarations. That is what the *read*
number of a property means when it names a method of another unit
(§4.16); `TPrHost.PrInheritedCalc` of the fixture reads the record
`TPrBase.GetPrBaseCalc` that way. The count was checked against the
number that the definition of a unit's first own type carries: named
import records, then the `$35` records and the constants in front of
that type, lead to it.

Next step: count the unit's own declarations in the same way, so that
a proc record can be numbered without a `$9E` — the routine number of a
`$2E` member would then lead to the routine itself instead of to its
name (§6.93).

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

[DPT.Rsm.TypeDefs.pas `TRsmTypeDefScanner.ScanUnit`, `ScanRange`](DPT.Rsm.TypeDefs.pas),
[`TRsmTypeDefWalker.SettleStart`](DPT.Rsm.TypeDefs.pas)
— no record or count is known that says where the definitions of a
unit begin, so every definition tag behind a starting point is tried
(§4.21 "Finding the run"). It finds the run of every unit of TFW and
of Test.Lib that declares a type, each confirmed by a definition that
names its own number. What remains a guess:

* **the first definition** (§4.21 "The first definition"). The bytes in
  front of the run can read as its head, as a definition of their own,
  or lead a walk into its middle. Four such cases were found — in 22
  units of TFW Win32 and 58 of TFW Win64 the first definition started
  at another byte than it was read from, or the unit had one definition
  too many and every type number off by one — and all four only because
  a size came out that the tag cannot have, or because a `$A9` record
  stands in front. A false start with a size that fits, behind
  something else than a `$A9` record, is taken as it is. The sizes of
  the fields (`RsmCompareFieldSizesWithDefinitions`: no field reaches
  into the next one or beyond its record) and the bases of the ordinal
  types (`RsmListOrdinalBaseMismatches`) find none in the three
  corpora; neither check covers a first definition that is, say, a
  pointer type no field has;
* **"its own base" fixes a numbering that is wrong.** `Validate` takes
  an ordinal type whose base is its own number as proof. A subrange
  directly in front of its base type passes for that when the numbering
  is off by one. That the base of an ordinal type is an ordinal type at
  least as wide holds for all 153,303 such types of TFW and would
  refuse the wrong numbering; it is checked by the tests and not by
  `Validate`;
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
* the bounds on counts in the walker (`MaxGroupItems`,
  `MaxGenericArgs`, `MaxInterfaces`, `MaxPathItems`, `MaxTailItems`,
  `MaxTemplateRefs`, ...) and the 16 leading definitions that are tried
  as not belonging to the run are numbers that fit the samples. A
  bound that is too small costs the unit its whole run: the two on the
  attributes of a member did that to nine units of Test.Lib and are
  removed (§4.21 "Finding the run"). None of the others is reached in
  the three corpora — every unit has its run —, which says nothing
  about a fourth.

### 6.78 What does not use the type definitions yet (`unused`)

[DPT.Rsm.Reader.pas `PointerTargetOfTypeDef`, `TryGetEnumTypeDef`](DPT.Rsm.Reader.pas)
— eight consumers read the definitions: the target of a pointer type,
the subrange of an enumeration, the ancestors of the class of a method
(§4.24, "§6.89"), the parent of every class (§5.2), the fields
(§4.14) and properties (§4.16) of every class, record and object, the
size of a field (§4.14) and the reading of a value of a built-in type
(§4.24, "§6.95"). Everything else the run says is there and unused:

* **Enumerations.** `HandleEnumTypeDefRecord` still collects `$43`
  candidates from the byte stream and `TRsmUnitTypes.Seal` confirms
  them by the unit's constants (§4.20). The run gives the same records
  without a guess, with their numbers.
* **Parents of interfaces.** The parent of a class and of an old-style
  object is taken from its definition (§5.2). The definition of an
  interface names its parent as well; an interface struct has no
  `ParentName`, and nothing asks for one.
* **Kinds.** Array, dynamic array, metaclass, procedural type,
  interface: the evaluator has no formatter that asks for the element
  type or the index range of a variable's type (§6.99). A set is read
  by its definition (§4.24 "§6.99 — sets").
* **Old routes behind the new ones.** The `PX` → `TX` rule in
  `DescribeUnitType` remains for a type whose unit has no run (`DefTag`
  0); every unit of the fixture, of TFW and of Test.Lib that registers
  a type has one. (The file-wide alias map of the same rule went with
  the pass over the field records, §4.9.) The
  evaluator's first-hop recoveries by name (§6.41, §6.42) were not
  removed; whether an expression still reaches them was not counted.
  (`BindPointerAliasMembersByNameConvention` is removed, §4.9.)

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
(`$CC`) would lift the limit and are not available: antivirus software
blocks them on the developer's machines (§6.52), so within the four
registers the limit stands. Also seen on TFW Win32: one entry of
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

### 6.92 The two bytes in front of a class name (`UNCERTAIN`)

[DPT.Rsm.StructDiscoverer.pas `Run`](DPT.Rsm.StructDiscoverer.pas) —
the two bytes in front of the length byte of a class name were read as
a 16-bit type id of the parent, non-zero for a parent of another unit,
and looked up in the type ids of the whole file (§5.2 "What this
replaced"). No test pinned that reading, and the numbers there do not
support it: of the classes the three steps gave a parent, most got a
wrong one. The capture is removed. What the two bytes are — part of
the record the name stands in, or of the one in front of it — was not
looked at.

### 6.93 Declared properties: what is listed and not read, and what is not listed (`GAP`, `unused`)

[DPT.Rsm.Reader.pas `ResolveDeclaredMembers`, `FindMethodProc`](DPT.Rsm.Reader.pas),
[DPT.Debugger.Evaluate.pas `TryReadDeclaredProperty`, `GetterResultOf`](DPT.Debugger.Evaluate.pas)
— the properties come from the definitions (§4.16). What `evaluate`
does not do with them:

* **Properties with parameters and with an index.** `Obj.Items[3]` is
  no name the evaluator parses, and a getter is called with `Self`
  alone: a property with parameters, and one that passes an index to
  its getter (`index 1 read GetX`), are declined. The index is in
  `TRsmClassProperty.Index`; the call injection takes no second
  argument.
* **Class properties** are declined. One that reads a class variable
  (`prClassVar`) is found, and the `$2D` member of the definition
  carries a number for the variable; what that number leads to — a
  record with an address, like a unit variable — was not looked at.
* **Getter results the call does not read back**: a floating-point
  value, a 64-bit integer of a 32-bit program, a record, an interface,
  a variant, and the strings that are no UnicodeString.
* **Overloaded getters.** A getter that is called directly is found by
  its name (`FindMethodProc`); of two routines `Type.Method` of one
  unit the first is taken. The definition has the declaration number of
  the routine, which would tell them apart, but a routine has no number
  in `TRsmProc` (§6.73). For a virtual getter the slot decides, and
  `TPrGenBase<T>.GetPrGbVirt` of the fixture has two of one name.
* **Getters without a routine.** 93 of 33,381 on TFW Win32 (§4.16).
  For `TGestureEngine` of Vcl.Touch.Gestures the unit has no routine of
  the name (FMX.Gestures has one, which is not taken). Whether the
  others are absent or only not found by name was not looked at.
* **Interfaces and helpers.** Their definitions have `$31` members as
  well (61 and 19 in the fixture program when counted). They are not
  listed: an interface has a struct without properties, a helper has
  none, and `evaluate` reads no property through an interface
  reference.
* **Records of one name** are one struct (§6.67), so the properties of
  the first definition that leads to it are those of both.
* **Not decoded**: the second, seventh and eighth varint of the
  member, and what *stored* and *default* say beyond "none"; *write* is
  read and unused.

### 6.94 A type with several names: the first entry names it (`UNCERTAIN`)

[DPT.Rsm.UnitTypes.pas `FindType`](DPT.Rsm.UnitTypes.pas),
[DPT.Rsm.Reader.pas `ResolveUnitTypeIndex`](DPT.Rsm.Reader.pas)
— a unit's type table has one entry for each name of a type, all under
one number (`TAlias = TType`). `FindType` takes the first entry without
flags in the stream, and that is the name `ResolveUnitTypeIndex` and
`DescribeUnitType` report for the number. An alias declared behind the
type comes second. Declared in front of it, behind a forward
declaration, it comes first:

```pascal
TPrHost = class;
TPrHostAlias = TPrHost;
...
TPrHost = class(TPrBase) ... end;
```

The type of `TPrHost.PrNext: TPrHost` is then reported as
`TPrHostAlias` (fixture `DebugTarget.Properties`; in TFW
`COmd105Parser` and `Product` of Tfw.OpenMasterdata.Parser, number 20,
the entries with *form* `$80` and `$A8`). The struct is found all the
same — `FindStructByTypeNumber` asks every name of the number (the
reader of the field records, while it existed, asked the first name
alone for the owner of a record until the fixture had this shape: no
field of `TPrHost` got its type, and `FPrPoint: TPrPoint` was then
taken for a pointer because a type `PPrPoint` exists) — and the getters
of the
class are named after the struct (§4.16); only the reported name is
the alias. A member only carries the number, so which
of the names the source used is not in the file; which entry is the
declaration of the type itself would be: a class or record has a
struct of that name, and whether *form* tells an alias from the type
in every section of a unit was not looked at. Pinned as it is by
`Test.DPT.Rsm.Properties.TestPropertiesMatchTheSource…`, which accepts
every name of the number (`TypeIsNamed`); `TestOffsetsOfAccessors…`
and `Test.DPT.Td32.Reader.RsmFieldStructTypesAgreeWithTd32OnTheFixture`
pin the typed fields.

### 6.97 `$A9` and the other records in front of a unit's type definitions (`GAP`)

[DPT.Rsm.TypeDefs.pas `TRsmTypeDefWalker.EndsNumberRecord`](DPT.Rsm.TypeDefs.pas)
— `$A9 <number: varint>` stands in lists behind the `$2A` entries of a
unit's type parameters and directly in front of the type definitions of
a third of all units; the numbers continue the type numbers of the
entries in front (§4.21 "The first definition"). The reader uses the
record for one thing, to tell where the first definition starts. Not
known: what the record declares (a type number without a name is the
reading that fits), whether every type without a `$2A` entry has one,
and whether the list could give the number of the first definition, or
of all of them, instead of the count of the unit's imports.

The other things that stand in front of a run are read by no handler
either: a record that ends in `08` (Win32) or `10` (Win64), a number
and `00` or `FF` (267 / 99 units of TFW), `FF 6B`, and in a 64-bit
program the tail of the `$27` record of the unit's unwind data, `28 00
10 <number> <address>`. That number is a type number of the unit: in
TFW Win64 it is the unit's last one in 1,603 of the 2,820 units with
a `28 00 10` tail in front of their definitions and a lower one of the
unit in the others, never a higher one (fixture: 19 of 44). Which type it names is not known.

### 6.98 The second byte of a floating-point definition (`GAP`)

[DPT.Rsm.TypeDefs.pas `TRsmTypeDefWalker`](DPT.Rsm.TypeDefs.pas),
`TRsmTypeDef.FloatKind` — the byte behind the head of a `$49`
definition names the format (§4.21 "The size a type of each tag has").
With bit 7 set a second byte follows: `83 02` on 493 definitions of TFW
Win32, all 10 bytes wide and without a name. `$83` would be `Extended`
with a flag, the `02` is unknown; which declarations they belong to and
whether the other files have any was not looked at. The evaluator
compares the whole byte with the formats it knows, so a variable of
such a type gets no formatter.

### 6.99 Values the evaluator does not read by their type yet (`UNCERTAIN`)

[DPT.Debugger.Evaluate.pas `FormatterForTypeDef`, `FormatterForUnitType`](DPT.Debugger.Evaluate.pas)
— the definition of a type says more than the evaluator uses (§4.24,
"§6.95"). Unsigned integers, `Real48` and `Extended` asked for by name
are read by their type since (§4.24 "§6.99 — numbers"), and so are
sets ("§6.99 — sets"); left are:

* **Arrays, dynamic arrays, procedural types, metaclasses** have no
  formatter, although the definition names the element type and the
  index range (§6.78). An array field that starts with as many zero
  bytes as a pointer is wide is declined with the hint for a nil
  pointer ("holds 0 (nil pointer or zero-valued primitive)"), which it
  is not.
* **`TGUID` is known by its name.** A record definition carries
  nothing but its size and fields; the formatter `guid` is picked for a
  record of 16 bytes whose type is called `TGUID`.
* **The fixed table** of §6.58 is still asked for two kinds of value.
* **A getter the run-time type information found** is called without
  the checks of the declared path when the type definitions do not
  declare the property: whatever the result register holds is shown as
  an `int`.
* **A getter that returns a set** is not called (§4.24 "§6.99 —
  sets"). Whether a set comes back in the result register or through
  a hidden pointer was not looked at.

### 6.100 A variable without an address becomes a local of the routine in front of it (`UNCERTAIN`)

[DPT.Rsm.Scanner.pas `HandleLocalRecord`](DPT.Rsm.Scanner.pas) — the
scope of a routine without locals is not closed by its `$63`
(`FScanSeenLocalSinceProc`, §4.4), so the `$20` records behind it
arrive in `HandleLocalRecord`. One with a static address is published
as a unit-level variable and attached to no routine. One **without** an
address — a unit-level variable the linker removed, or the local of a
routine it removed (§4.4 "The list of variables with static storage") —
is added to the open routine as a local without a location
(`lkNoLocation`). The scope stays open across the end of the unit: in
the fixture `CoWaitForMultipleHandlesProc`, a variable of
System.SyncObjs with the type number of that unit's
`TCoWaitForMultipleHandlesProc`, is a local of the routine
`System.Diagnostics`, the last routine of the unit in front.

Found because the type number of such a local means nothing in the unit
of its routine: of 1,986,023 / 1,979,372 parameters and locals of TFW
(Win32 / Win64) the type index of 7 / 14 leads to no type definition
(`AuditTypeIndexConsumers`, `TTypeIndexKinds.NoDefinition`), all of them
under a routine named like a unit — `uecHttp / hSession`,
`CustomizerBtnU / CustomizerForm`, and some whose name is a single
character and whose type index is not a number of any unit (`iexDCIM /
A`, type index `$71634107`), which are no records at all. How many more
there are whose number happens to mean a type in the unit of the
routine is not counted. `get_locals` lists them without a value.

Not tried: closing the scope of a routine at the record of the next
unit, and at the first record that cannot belong to it. That a routine
without locals leaves its scope open is the rule this rests on (§4.4;
§6.50 on the trailer behind a routine); what closes it is the next proc
record alone.

### 6.102 The four bytes in a `const [Ref]` parameter record (`GAP`)

[DPT.Rsm.Scanner.pas `ReadSubRecord`](DPT.Rsm.Scanner.pas) skips the
four bytes that stand in front of the type when the form has bit
`$080`. On a unit-level variable they are its link token (§4.2
"Sub-record grammar"). A parameter declared `const [Ref]` has the bit
too — form `$0E2` — and four bytes that are no token: in `RpConstRef`
of DebugTarget.RefParams the three parameters have `84 04 00 00`, `98
04 00 00` and `AC 04 00 00`, 20 apart, the same in the Win32 and the
Win64 file, and an earlier build of the unit had each 20 lower. What
they count is not known; `[Ref]` is written as an attribute, and the
attributes of a unit are one candidate (§4.21 reads those of types,
not of parameters). Not looked at: parameters with other attributes,
and whether the bit occurs on parameters without one.

### 6.103 Bytes that are no record are read as a parameter or local (`UNCERTAIN`)

[DPT.Rsm.Scanner.pas `ReadNamedSubRecord`](DPT.Rsm.Scanner.pas) accepts
every byte run that follows the grammar of §4.2. In TFW a few runs do
that are not records of a variable: 6 locals of the Win32 file and 18
of the Win64 file have the form bit `$100` of an `out` parameter with
the tag `$20` or `$21`. All have a name of one character (`A`, `u`,
`5`, `Q`, …), forms `$382` .. `$3B4` — the bits `$100` and `$080` and
a bit `$200` that the table of §4.2 does not have — and belong to
routines that carry the name of a unit (`iexDCIM`, `iemio`,
`uecOpenWeather`, `Tfw.Gs.Typ`, `Tpm.Shared.TimeModel.Typ`). An example:
`21 01 'A' 05 07 00 00 08 4A FF 2E 07 41`. What the bytes belong to
was not examined; DebugTarget.rsm has no such local. They are counted
by `AuditSubRecords` (`OutNotByReference`) and printed by
`TestTfwEveryLocalMatchesItsRecord`, not asserted. A form with bit
`$200` could be rejected by the reader, once it is known that no
record has it.

Since the tag `$23` is read, two byte runs of the Win32 file and one of
the Win64 file are result records by the grammar and not named
`Result`: `]` in a routine named `Base.Word.Match` (`00 00 00 B0 04 02
00`) and `T` in `RSConstants`, both with the form 0. Counted
(`ResultsNamedOtherwise`) and printed like the others. In
DebugTarget.rsm every record with the tag is named `Result`, which the
fixture test asserts.

### 6.108 Proc records with an address and no signature block (`UNCERTAIN`)

[DPT.Rsm.Scanner.pas `DecodeProcSignature`](DPT.Rsm.Scanner.pas)
— the block of §4.1 "Code size and tail" is read from every proc
record that has an address slot. Two kinds of record have the slot,
the code size and the alignment byte and nothing of the rest:

```
$thunk_MessageBoxA   20 80 00  87 39 05 04  1A  02  9E FE  28 0B 'MessageBoxA' …
..                   20 00 00  87 0A 13 04  1A  02  28 02 '..' …
                     header    address      size align
```

* the thunk of a delayed import (`$thunk_<Name>`, five with an address
  in each DebugTarget.rsm): behind the alignment stands `$9E $FE` (the
  item of §6.73) and then the next record;
* twelve records named `..` in the Win32 file, 16 bytes apart behind
  the delay-load helper: the next record follows at once.

`DecodeProcSignature` takes the bytes that follow for attributes,
result type and owner. Nothing in the header tells these records from
the others (`20 80 00` is the header of every import, `20 00 00` that
of a plain routine), and `9E` is the first attribute byte of real
routines too (`TObject.ClassName`: `9E 3C 7E`). The records have no
parameter or variable record, so the debugger asks nothing of what was
read; a reader of `TRsmProc.Attributes` or `ResultTypeIdx` must not
trust them where `Locals` is empty.
`Test.DPT.ReturnTypes.TReturnTypeTests.TestRuleOfTheWholeFile32` counts
three such records whose bytes read as a result through a pointer, and
`TestAbstractBitOfTheWholeFile32` one whose bytes read as the abstract
bit (a `..` in front of a `$27` record), and both hold that there are
no more. To close it: find what says that a record ends behind the
alignment byte — the records come from object files (the delay-load
helper), as do the two `$1A …` routines of §6.50.

### 6.109 A source file whose name or path has a letter outside ASCII is not read (`GAP`)

[DPT.Rsm.Scanner.pas `HandleSourceFileIntroRecord`](DPT.Rsm.Scanner.pas)
reads the name of a `$70` record (§4.18) with an alphabet of its own
(`ReadSourceFileName`): the characters of an identifier and `\ / :
space ( ) -`. A byte from `$80` on ends the reading, and the record is
no source file. Then the unit does not exist for the reader, and its
records count as part of the unit in front of it — what a name above
the old length cap did (§4.18). Two cases would do that: a unit whose
file name has such a letter, and a program whose main file is listed
with its full path below a directory with one (`C:\Users\Jörg\…`).
Neither is in a sample: DebugTarget has no such file, and the `.map`
file of TFW names no source file with a byte from `$80` on. Not known:
whether the linker writes these names as UTF-8 like every other name
(§2 "Names beyond ASCII"). Next step: a fixture unit with such a file
name, then `RsmNameCharLen` in `ReadSourceFileName` and
`IdentifierFromBytes` for the string — and the same for the names of
the uses list (§6.80) and for the unit and file names of the `.map`
file (`M=` of the segment list, the "Line numbers for" lines), which
[DPT.MapFileParser.pas](DPT.MapFileParser.pas) reads in the code page
of the system; only the names of its public symbols are read as UTF-8.

The same holds for two names the debugger reads from the type
information of the running program with
[`ReadTargetShortString`](DPT.Debugger.pas): the name of a property
(`TryResolveRttiProperty`) and the name of the unit of a class. A
property with a letter outside ASCII is not found there; the fixture's
`TNaÄnderung.NaZusätzlich` is found all the same, through the
declarations, so no case is known in which it matters. On a large
program the type information is the more reliable source (§6.37,
§6.38), so a property such as `Grundfläche` of TFW may be the case;
that needs a session on TFW.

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
   `TRsmFormatALinker.Run` (the file-wide type registry — §4.8) →
   `ResolveDeclaredParents` (the parent of every class, from its
   definition — §5.2) →
   `ResolveDeclaredMembers` (the fields and the properties of every
   class, record and old-style object, from its definition, each field
   with the size of its type — §4.14, §4.16).
6. Reports each phase via `OnPhase: TProc<String>` when assigned.

Failure modes are **silent** by design:

* Missing `.rsm` sidecar → empty reader, no exception.
* Wrong magic → empty reader.
* Buffer too small (< 8 bytes) → empty reader.

The collections always come back in a usable state (initialised
mORMot `IList<T>` / `IKeyValue<K,V>`), so callers can treat `Count = 0`
uniformly without nil checks.

### Shared between debuggers

A debugger does not load a reader of its own.
[`TDebugger.LoadDebugInfoFromExe`](DPT.Debugger.pas) and
[`TDebugger.LoadMapFile`](DPT.Debugger.pas) ask
[`TDebugInfoCache`](DPT.Debugger.DebugInfoCache.pas) for the parse of
the files, and hold what it hands out for as long as they need it:

* `AcquireMap` — the parsed `.map` file.
* `AcquireExe` — the `TRsmReader` of the program together with its TD32
  reader. The routines that the `.rsm` leaves without an address get the
  one from the `.map` file here (`TExeDebugInfo.CompleteProcAddresses`),
  once, when the reader is loaded. That is a change to the reader, so
  the same program is a different parse for every `.map` file it was
  completed from, and for none: a debugger that loads no `.map` file
  never sees addresses another debugger had filled in. A `.map` file
  loaded after the debug information makes the debugger ask again.

A parse is named by its files with their sizes and times of last
change, so a file that was written again is a different one. For a
program these are the program itself, its `.rsm` and a `.tds` next to
it. Whoever asks while a parse is being loaded waits for it, so that
requests for the same files from several threads end in one parse.

What the cache keeps beyond the debugger that asked is set by
`TDebugInfoCache.Capacity`, and it is **0 unless a program sets it**:
every debugger then loads its own, as before. The reason is step 2
above. A kept reader keeps the `.rsm` mapped, and a mapped file cannot
be written: the linker ends with `F2039` on the next build. `DPT.exe`
builds the program it debugs, so it keeps nothing; a program that sets
a capacity has to call `TDebugInfoCache.Forget` for a program before it
is built or removed. The test program sets a capacity
([Test.DptDebugger.dpr](../Test/Test.DptDebugger.dpr)): it starts
hundreds of debuggers on the same two fixture programs.

Nothing in a loaded reader changes afterwards, with one exception: its
lookup tables are filled on first use. A shared reader is therefore no
more safe for use from several threads at once than a reader that a
single debugger owns.

The tests that only look something up use a reader of their own
sharing, outside the cache:
[`SharedRsmReader` / `SharedRsmScanner`](../Test/Test.DPT.SharedDebugInfo.pas)
hand out one reader, or one scanner before the reader's passes, per
fixture program. They are borrowed: a test must not free them or change
anything in them. A test about loading itself creates its own.

---

## 8. Quick reference — collections produced

| Field on `TRsmReader` / `TRsmScanner` | Source pass                       | Key                                     | Value                          |
|--------------------------------------|-----------------------------------|-----------------------------------------|--------------------------------|
| `Procs: IList<TRsmProc>`             | `HandleProcRecord`; `Locals` by `HandleParamRecord` / `HandleLocalRecord` | (index)       | `TRsmProc { Name, SegmentOffset, Size, Locals, CallingConvention, ResultTypeIdx, Attributes }`; a local is `TRsmLocal { Name, Kind, Form, BlockScoped, ByReference, TypeIdx, BpOffset, RegParamIdx, CpuRegIndex, StreamOffset }` |
| `Classes: IList<TRsmClassInfo>`      | `TRsmStructDiscoverer.Run`; `Members` and `Properties` by `TRsmReader.ResolveDeclaredMembers` | (index)                                 | `TRsmClassInfo { Name, UnitName, TypeIdx, Kind, Members, ParentName, Size, Properties }`; a member is `TRsmClassMember { Name, Offset, Size, TypeIdx, PointerTargetTypeIdx, PrimitiveTypeId, UnitTypeIdx, SourceFileIdx }`; a property (`ResolveDeclaredProperties`, §4.16) is `TRsmClassProperty { Name, Read, FieldOffset, UnderlyingField, GetterName, GetterClass, GetterUnit, GetterSlot, UnitTypeIdx, SourceFileIdx, HasIndex, Index, IsArray, IsDefault, IsClassProperty }` |
| `ProcByName`                         | `HandleProcRecord`                | lower(name) + lower(stripped `@`) + lower(stripped `{Unit}`) | `Procs` index                  |
| `ClassByName`                        | `TRsmStructDiscoverer.Run`        | lower(name)                             | `Classes` index — of the classes of one name the first, of classes of captured variables the last; by name and unit: `TRsmReader.FindClassByName(AName, AUnitName)` (§4.11) |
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
| `UnitTypes` — type definitions       | `TRsmTypeDefScanner.ScanUnit` (phase `ScanTypeDefinitions`, §4.21) | (source file, own type number) | position of the definition; read on demand into `TRsmTypeDef { Tag, Size, Symbol, OwnerNumber, RefNumber, IndexNumber, FirstElement, MinValue, MaxValue, CodePage, FloatKind, FirstByte, MemberOwner, InstanceNumber, ArgCount, Args, RecordFlags }` (`TRsmScanner.ReadTypeDef`) |
| `UnitUseSegments`                    | `HandleUnitUseIntroRecord` (§4.17)| (index)                                 | `TRsmUnitUseSegment { UnitName, StartOffset, SourceFileIdx, Refs }` |
| `SourceFiles`                        | `HandleSourceFileIntroRecord` (§4.17)| (index, deduped by unit name)        | `TRsmSourceFile { SourceFile, UnitName, StartOffset, LinkToken, ImportBlockOffset, TypeImportOffsets, TypeImportsComplete }` — the importing unit a segment's `SourceFileIdx` points at; the type-import offsets are the unit's type-index space (`CollectTypeImports`, §4.17 "Type index") |

---

## 9. File / unit map

| Concern                            | Unit                                    |
|------------------------------------|-----------------------------------------|
| Tag constants, records, model      | [DPT.Rsm.Model.pas](DPT.Rsm.Model.pas)  |
| Byte-level helpers                 | [DPT.Rsm.BufferIO.pas](DPT.Rsm.BufferIO.pas) |
| How two names of a Delphi program compare, and the bytes of a name as a string (used by the readers, the `.map` parser, the TD32 reader and the debugger) | [DPT.Identifiers.pas](DPT.Identifiers.pas) |
| Symbol-stream walker (single pass) | [DPT.Rsm.Scanner.pas](DPT.Rsm.Scanner.pas) |
| Enum state machine (file-wide)     | [DPT.Rsm.EnumDecoder.pas](DPT.Rsm.EnumDecoder.pas) |
| Types, constants and enums by unit | [DPT.Rsm.UnitTypes.pas](DPT.Rsm.UnitTypes.pas) |
| Type definitions of a unit (grammar, finding the run) | [DPT.Rsm.TypeDefs.pas](DPT.Rsm.TypeDefs.pas) |
| Class / record discovery (Format-B)| [DPT.Rsm.StructDiscoverer.pas](DPT.Rsm.StructDiscoverer.pas) |
| `$2A` type registry of the whole file (what is left of the Format-A linker) | [DPT.Rsm.FormatALinker.pas](DPT.Rsm.FormatALinker.pas) |
| Public facade, parents and properties of the classes | [DPT.Rsm.Reader.pas](DPT.Rsm.Reader.pas) |
| Frames of a Win64 image from its unwind information (not from the `.rsm`) | [DPT.Win64.Unwind.pas](DPT.Win64.Unwind.pas) |
| How the caller passes a parameter: as its address or not, and the register or slot it is in before the first instruction (consumer of the reader, used by the debugger) | [DPT.Debugger.ParamPassing.pas](DPT.Debugger.ParamPassing.pas) |
| The parsed debug information of a program as debuggers share it, and the cache that keeps it (consumer of the reader, used by the debugger) | [DPT.Debugger.DebugInfoCache.pas](DPT.Debugger.DebugInfoCache.pas) |
| What debuggers share, what the cache keeps and forgets, the reader completed from a .map file | [Test.DPT.DebugInfoCache.pas](../Test/Test.DPT.DebugInfoCache.pas) |
| One reader and one scanner per fixture program for the tests that only look something up | [Test.DPT.SharedDebugInfo.pas](../Test/Test.DPT.SharedDebugInfo.pas) |
| Scanner-only contract tests        | [Test.DPT.Rsm.Scanner.pas](../Test/Test.DPT.Rsm.Scanner.pas) |
| Reader facade contract tests       | [Test.DPT.Rsm.Reader.pas](../Test/Test.DPT.Rsm.Reader.pas) |
| Wider behavioural tests + perf     | [Test.DPT.Rsm.LocalsReader.pas](../Test/Test.DPT.Rsm.LocalsReader.pas) |
| Model smoke tests (tag constants)  | [Test.DPT.Rsm.Model.pas](../Test/Test.DPT.Rsm.Model.pas) |
| Enums by unit (fixture units `DebugTarget.UnitEnums*`) | [Test.DPT.Rsm.UnitEnums.pas](../Test/Test.DPT.Rsm.UnitEnums.pas) |
| Type definitions (fixture units `DebugTarget.TypeDefs*`, `DebugTarget.Attributes`) | [Test.DPT.Rsm.TypeDefs.pas](../Test/Test.DPT.Rsm.TypeDefs.pas) |
| Generic instances, instance routines and operators (fixture units `DebugTarget.GenericInstances*`) | [Test.DPT.Rsm.GenericInstances.pas](../Test/Test.DPT.Rsm.GenericInstances.pas) |
| Properties from the definitions (fixture units `DebugTarget.Properties*`) | [Test.DPT.Rsm.Properties.pas](../Test/Test.DPT.Rsm.Properties.pas) |
| The debug loop's pause and continue signals (same fixture units) | [Test.DPT.PauseSignals.pas](../Test/Test.DPT.PauseSignals.pas) |
| Fields from the definitions (fixture units `DebugTarget.Fields*`) | [Test.DPT.Rsm.Fields.pas](../Test/Test.DPT.Rsm.Fields.pas) |
| Unsigned integers, `Real48`, `Extended` by name, the type of a property with run-time type information (fixture units `DebugTarget.Numbers*`) | [Test.DPT.Numbers.pas](../Test/Test.DPT.Numbers.pas) |
| Sets: the bytes of a set type and a value shown by its elements (fixture units `DebugTarget.Sets*`) | [Test.DPT.Sets.pas](../Test/Test.DPT.Sets.pas) |
| Parameters passed by reference: the tag, and the value read behind the reference (fixture unit `DebugTarget.RefParams`); the hidden result parameter of a function (fixture unit `DebugTarget.Results`); the slot a parameter record names, routines without a frame pointer, parameters before a routine's first instruction and the callers in the stack trace (fixture unit `DebugTarget.ParamSlots`) | [Test.DPT.RefParams.pas](../Test/Test.DPT.RefParams.pas) |
| Value and `const` parameters the caller passes the address of: records, objects, sets, arrays, short strings, a Variant, method pointers, an open array, in the body of a routine and on its `begin` (fixture units `DebugTarget.RecordParams`, `DebugTarget.StructParams`) | [Test.DPT.RecordParams.pas](../Test/Test.DPT.RecordParams.pas) |
| The calling convention of a routine, and where each parameter is on the `begin` of a routine under each convention: pushed slots, the result pointer, the positions on Win64 (fixture unit `DebugTarget.EntryParams`) | [Test.DPT.EntryParams.pas](../Test/Test.DPT.EntryParams.pas) |
| What a function returns through a pointer, the flags of a record definition, and the parameters of an abstract method at its stub (fixture unit `DebugTarget.ReturnTypes`) | [Test.DPT.ReturnTypes.pas](../Test/Test.DPT.ReturnTypes.pas) |
| Names with letters outside ASCII: parameters, locals, routines, types, the `.map` file, TD32 and the names read from the running program (fixture unit `DebugTarget.NonAscii`) | [Test.DPT.NonAsciiNames.pas](../Test/Test.DPT.NonAsciiNames.pas) |
| The comparison of two names and the reading of a name's bytes | [Test.DPT.Identifiers.pas](../Test/Test.DPT.Identifiers.pas) |
| The unwind information of a Win64 image against the system's unwinder (the fixture image, the test program's own, and made-up ones) | [Test.DPT.Win64.Unwind.pas](../Test/Test.DPT.Win64.Unwind.pas) |
| Size and reading of a value from the definition of its type, the first definition of a unit (fixture units `DebugTarget.FieldTypes*`, `DebugTarget.UnitConsts`) | [Test.DPT.Rsm.FieldTypes.pas](../Test/Test.DPT.Rsm.FieldTypes.pas) |
