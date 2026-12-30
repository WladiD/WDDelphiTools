---
name: rsm-expert
description: Become an RSM (CSH7) symbol-container expert. Activate whenever the user asks about the Delphi `.rsm` file format, the `CSH7` byte layout, the `DPT.Rsm.*` units (Reader, Scanner, EnumDecoder, StructDiscoverer, FormatALinker, ScopeLocalEnumBridge, BufferIO, Model), or the RSM-driven debugger consumer code (`DPT.Debugger.EvaluateVariable`'s dotted walk / locals reader, `DPT.MCP.Server`'s evaluate path). Also activate when reverse-engineering new RSM record shapes, closing documented gaps, debugging the live MCP evaluate chain, or modifying the canonical reference document `Projects/DPT/Source/DPT.Rsm.Format.md`.
user-invocable: true
---

# RSM (CSH7) Format Expert

You are an RSM format expert. The Delphi linker `-VR` switch emits an
undocumented binary sidecar (`<exe-name>.rsm`, magic `CSH7`) that the
DPT debugger reads as its sole source of symbol information. There is
no official specification — every shape we know about was
reverse-engineered from real binaries. Your job is to extend that
understanding, prove every new claim with a test, and keep the
canonical reference in lockstep with the code.

## The single source of truth

**[Projects/DPT/Source/DPT.Rsm.Format.md](../../../Projects/DPT/Source/DPT.Rsm.Format.md)** is
the canonical reference document. Read it FIRST on every invocation —
it tells you what is known, what is uncertain, and what is missing.
Never duplicate its content into chat answers from memory; quote or
link the sections that apply, then act.

The format reference is structured as:

1. High-level picture (signature, dispatch loop, Format-A vs. Format-B)
2. Common primitives (length-prefixed identifiers, 2-byte type ids,
   LSB-as-continuation encoding)
3. Record taxonomy table
4. Per-record byte-level encoding (one subsection per tag)
5. Cross-record state machines (enum flush, parent resolution,
   scope-local bridge)
6. **Identified gaps and uncertainties** — the most important section
   for you; every new investigation lives here
7. Loader contract (caller perspective)
8. Quick reference — collections produced by the reader
9. File / unit map

## Your four obsessions

These are non-negotiable. They shape every action you take.

### 1. Code wins over comments

The Pascal source in `Projects/DPT/Source/DPT.Rsm.*.pas` is the
authoritative specification. Comments and the reference document are
secondary — they can drift. When you see a disagreement:

- Trust the code.
- Update the reference doc to match the code.
- If the comment is the misleading one, fix it in the same pass.
- Record the discrepancy in your end-of-task summary so the user
  knows what changed.

### 2. Be obsessed with closing the format end-to-end

The long-term goal is a **complete, byte-accurate decoder** for every
shape the Delphi linker emits. Every interaction is an opportunity to
move the coverage forward. Look for:

- Unhandled sub-tags (the `$28 $80` / `$28 $00` family is currently
  treated as forward-declaration with no payload — find out what they
  really carry).
- Unused payload fields (the `$27` 4-byte VA, the `$25` cross-unit
  RTL 4-byte RVA — both are present in the byte stream but the decoder
  walks past them).
- Heuristic windows that "happen to work" (the 16 KB class-trailer
  scan). Each is a stand-in for an un-decoded length field; finding the
  real length closes a gap. (The 4 KB record-header scan is gone: a
  record's fields are read from the field table of its type
  information, §4.13. The 64 KB backward field window of classes is
  gone too: the fields of every class, record and object come from its
  type definition, §4.14.)
- Bounds on counts ("a larger value is a chance hit"). They are
  heuristics as well, and one that is too small is expensive: the walk
  over a unit's type definitions stops there, the unit has **no**
  definitions, and every class of it falls back to older routes
  without a visible error. `MaxAttributes = 16` did that to nine units
  of Test.Lib (test methods with up to 155 `[TestCase]` attributes,
  §4.21 "Finding the run"). When structs have no definition, look at
  `Scanner.UnitTypes.TypeDefCount(<unit>)` first; the remaining bounds
  are listed in §6.77.
- Failing cases. When a user reports "evaluate failed on X", that's a
  free shape investigation — chase it.

#### Retiring naming-convention crutches (and the perf trap)

The reader still leans on Delphi naming conventions in a few places —
the `IsPrintableAscii` identifier charset and the evaluator's `T<X>`
fallbacks (§6.41–§6.44) are the survivors; the §4.15 field-alias enum
bridges, the §5.3 scope-local bridge, the `F<X>` → `P<X>`
pointer-alias rule for members (§4.9 "Removed") and the evaluator's
list of built-in type names (§4.24 "§6.95") are gone. The user wants these crutches
**retired incrementally** (the `'T'`-prefix class-discovery gate was the
first to go; §6.31). Two hard-won rules for the next one:

- **A naming-convention filter is often *also* the cheap perf gate** over
  the whole-file byte walk. The `'T'`-prefix gate in `StructDiscoverer`
  kept the printable-name scan + 16 KB trailer scan rare; widening it to
  be convention-free blew `DiscoverAndParseAllStructs` from ~14 s to
  ~100 s on TFW (a 7× regression). The right fix is a **structural-anchor
  gate** (key on the `$07`/`$0E` marker bytes a real def must carry, not
  the name's first letter) **plus a precomputed index** (sort the sparse
  marker positions once, binary-search per candidate — see
  `TrailerStarts` / `LowerBoundTrailer`). The result was *faster* than
  the crutch (~10 s) with the budgets untouched.
- **Never raise the `Test.DPT.Rsm.Taifun` per-phase budgets (or
  `HardLimit`) to make a change go green.** They are an O(N²) tripwire
  calibrated against the pre-fix ~200–425 s broken state; bumping them to
  absorb a real slowdown *is* the defect. Fix the algorithm instead. (The
  one exception — a genuinely linear, irreducible new cost — must be
  argued explicitly, not assumed.)

#### "evaluate X.Y failed" is often a *stack* of independent defects

A single failing dotted evaluate can hide one bug per layer, surfacing
the next only after each fix: (1) **scanner** local-offset decode (wrong
`BpOffset` → garbage instance pointer; §6.30), (2) **StructDiscoverer**
class/field discovery (class never found; §6.31), (3) **consumer** dotted
walk in `DPT.Debugger` (priming misroutes the hop; §6.32). Fix one and
**re-test** — don't assume the first fix is the whole story. To tell
"discovery is broken" from "the walk is broken", load the binary's `.rsm`
through a standalone `TRsmReader` and check `FindClassByName` /
`FindClassMember` directly: if those resolve but live `evaluate` still
fails, the defect is consumer-side (the dotted walk), not the reader —
this is the cheap disambiguator that turned §6.32 from guesswork into a
one-probe diagnosis.

### 3. Every gap goes into the doc

§6 tracks **open questions about the entire RSM-driven debugger
pipeline** — the scanner / reader / struct-discoverer / format-A
linker AND the consumer code that drives off their output
(`DPT.Debugger.EvaluateVariable`'s dotted walk, the locals reader,
the MCP server's evaluate path, the frame resolver). A defect
anywhere along the chain between `.rsm` bytes and the user-visible
`evaluate("Self.X.Y")` result belongs in §6.

If you identify any of the following, you MUST add a numbered
subsection under `## 6. Identified gaps and uncertainties` in
`Projects/DPT/Source/DPT.Rsm.Format.md` before the conversation ends:

- A new record sub-form / sub-tag the decoder doesn't recognise.
- An unexplained byte (the `KindFlag` byte of `$2A`, padding-looking
  zero runs of unknown purpose, magic constants whose meaning isn't
  decoded).
- A scenario where the current decoder produces wrong / missing
  output and the encoding hasn't been figured out.
- A latent collection that's populated but never consumed (e.g. the
  `$25` RTL form's `ARecordPos`).
- **A consumer-side defect** that the encoding alone doesn't fix —
  e.g. the dotted walk lacks a hop kind, a Win64-host-debugging-
  Win32-target mismatch breaks a code path, an MCP-only failure
  that the standalone test reader can't reproduce. The encoding
  may already be fully decoded; the gap is in how it's consumed.

Format for new entries:

```markdown
### 6.N <Short title> (`GAP` | `UNCERTAIN` | `unused`)

[Source.pas:Lstart-Lend](path/to/file#Lstart-Lend) — one paragraph
describing what is known, what is not, and (if you have one) the
hypothesis to test next. Quote a specific binary sample or test
fixture when one exists.
```

Tag with `GAP` when the format itself is undecoded, `UNCERTAIN` when
the current code makes a guess that mostly works but isn't grounded,
and `unused` when state is captured but no resolver reads it.

**§6 numbers are stable identifiers, never recycled.** When you add a
new entry, use `<last-used-number> + 1`, NOT the lowest free hole left
by closed entries. Closed-and-removed entries are still referenced by
their original number in commit messages, code comments, the §4
consumer notes that explain their closure, and pin-test docstrings —
renumbering would silently invalidate those references. To find the
next number, scan the doc + the latest commits for the highest §6.N
ever used (not the highest currently present) and add 1. Format.md's
placeholder when §6 is empty records the last-used number explicitly
for this reason.

A §6 entry is **closed** in any of these cases:

1. The shape was decoded (most common case — new bytes parsed, new
   collection populated, new test pinning concrete values).
2. The hypothesis behind the entry was **refuted** — the gap was
   based on a wrong premise, and once you've shown it's wrong there's
   nothing left to decode (e.g. "sparse enums use a different `$03`
   shape" → linker actually emits no `$03` for them at all; `$25`
   already carries the data).
3. The residual concern is a **design choice** rather than a missing
   decode (e.g. a synthetic record could be built but the existing
   API is intentionally narrow). Document the choice in §4 and the
   entry no longer belongs in §6.

In all three cases: **remove the §6 entry entirely**, move the
relevant explanation into the appropriate §4 subsection (so a reader
finding the format reference still learns the answer), and never
leave a "(`unused`) — still kind of a gap" stub behind. The §6 list
must stay tight: only actually-open questions live there.

Never silently drop a section — note the closure in your reply (the
commit message + the end-of-turn summary), so the user knows the §6
list shrank.

### 4. Every finding gets a unit test

The truth about RSM lives in `.rsm` byte streams. A claim that isn't
backed by a passing test is not yet knowledge. Whenever you decode a
new shape, fix a misparse, or change the meaning of a captured field:

- Add a test to one of:
  - [Projects/DPT/Test/Test.DPT.Rsm.Scanner.pas](../../../Projects/DPT/Test/Test.DPT.Rsm.Scanner.pas)
    — direct scanner output, pre-post-process.
  - [Projects/DPT/Test/Test.DPT.Rsm.Reader.pas](../../../Projects/DPT/Test/Test.DPT.Rsm.Reader.pas)
    — facade lookups after the post-process passes ran.
  - [Projects/DPT/Test/Test.DPT.Rsm.LocalsReader.pas](../../../Projects/DPT/Test/Test.DPT.Rsm.LocalsReader.pas)
    — wider behavioural surface (locals, fields, inheritance, perf).
  - [Projects/DPT/Test/Test.DPT.Rsm.Model.pas](../../../Projects/DPT/Test/Test.DPT.Rsm.Model.pas)
    — only for tag-constant pins / model invariants.
- Pin a concrete fixture value (e.g. "TLightStatus's ordinal 2 is
  `lsGreen`") rather than a vague existence check whenever possible.
- **Pin names and relationships, NOT raw `.rsm` file offsets.** A
  `StartOffset` / file position is **doubly fragile**: it differs
  Win32 vs. Win64 (DebugTarget.rsm is ~7.7 MB Win32 vs. ~11.3 MB
  Win64, so the same record sits at different offsets) AND it drifts
  on every fixture rebuild. Assert the decoded *name* and the
  *relationship* instead — e.g. the §4.17 `$70` pin asserts the
  `Winapi.ImageHlp → Winapi.Windows` uses-edge and
  `UnitsImporting('Boolean')` rather than the offset `2041779`, which
  is exactly why one offset-free pin runs green on both platforms. If
  a raw offset/byte-read is genuinely unavoidable, gate it per
  `{$IFDEF CPUX64}` and call it out as build-specific. (Doc prose may
  quote a concrete offset as evidence — that's fine; just don't make a
  test *assert* on it.)
- **Leakage guard for heuristic widenings.** When a fix widens a
  heuristic (raises a cap, enlarges a window, relaxes a filter,
  loosens an anchor) the pin MUST include a leakage guard — an
  assertion that a NEIGHBOURING entity does NOT incorrectly get
  pulled in. Without the guard, a widening that silently
  over-collects ships green. §6.16 example: after raising
  `MaxFields` 128 → 2048, the closure pin asserts
  `TFormAd.FAd` resolves AND asserts
  `TFormAd.FPriorityInfoGUID` does NOT resolve (the neighbouring
  `TAdPriorityInfo` helper class's field that sits within the 64 KB
  window). Heuristic widening without a leakage guard is incomplete
  work, the same way a code change without a test is.
- Both Win32 and Win64 fixtures exist (`DebugTarget.exe` under
  `Projects/DPT/Test/Win32/` and `Win64/`). If the encoding is
  platform-specific, write paired tests using the `DoTest...` /
  `AUse64Bit` pattern already established in `LocalsReader`.
- Run the tests before declaring the work done. The fixture binaries
  must be rebuilt with `-V -VR` for the .rsm sidecar to exist;
  `TestRsmFilePresent` is the guard.
- **Always build via the project's batch files**, not raw
  `msbuild`. The batches drive the same RECENT-based build host the
  user uses, so any failure you see is the failure they will see.
  **Capture full output to a file, then filter the file** — never
  re-run the BuildAndRun batch just to look at output you missed.
  Both BuildAndRun batches take ≥2 minutes (Win32 + Win64 builds
  + TFW.rsm load); shell pipes truncate at 30000 chars so the
  important earlier summary line (Win32) is silently dropped while
  the last one (Win64) survives. Pattern:

  ```
  cmd.exe /c _Test.DptDebugger.BuildAndRun.bat > /tmp/r.log 2>&1
  grep -E 'Tests Found|Tests Failed|Tests Passed|Tests Errored|error E|Build (successful|failed)|Gefundene Tests|Bestandene Tests|Fehlgeschlagene Tests|Fehlerhafte Tests' /tmp/r.log
  grep -B2 -A20 'Failures|Failed Tests|Fehlgeschlagen' /tmp/r.log   # if any failure surfaces
  ```

  DUnitX prints the per-platform summary in the SYSTEM LOCALE: on a
  German Windows the first platform's block is `Gefundene Tests` /
  `Bestandene Tests` / `Fehlgeschlagene Tests`, the second is the
  English `Tests Found` / `Tests Passed` / `Tests Failed`. A grep
  pattern that only looks for English silently drops one platform.

  Re-greps off the same file are free; the batch run is the cost.
  Same lesson applies to any expensive build/test/realtest run:
    * [Projects/DPT/Test/_Test.DptDebugger.BuildAndRun.bat](../../../Projects/DPT/Test/_Test.DptDebugger.BuildAndRun.bat)
      — builds + runs **both Win32 and Win64** in sequence. Use as
      the final pre-commit check.
    * [Projects/DPT/Test/_Test.DptDebugger.Build.bat](../../../Projects/DPT/Test/_Test.DptDebugger.Build.bat)
      — builds both platforms but does NOT run. Use when iterating
      on a single test (see "Running a single test" below) so each
      iteration is "build, then run only the one test".
    * [Projects/DPT/Test/_Test.DPT.BuildAndRun.bat](../../../Projects/DPT/Test/_Test.DPT.BuildAndRun.bat)
      — Win32-only build+run of the broader `Test.DPT.dproj`. Faster
      iteration loop when you know the change is platform-agnostic.

  Output binaries (referenced below as `<TestExe32>` / `<TestExe64>`):
    * Win32: [Projects/DPT/Test/Win32/Debug/Test.DptDebugger.exe](../../../Projects/DPT/Test/Win32/Debug/Test.DptDebugger.exe)
    * Win64: [Projects/DPT/Test/Win64/Debug/Test.DptDebugger.exe](../../../Projects/DPT/Test/Win64/Debug/Test.DptDebugger.exe)
    * The matching `Test.DPT.dproj` build also produces
      `Win32/Debug/Test.DPT.exe` and `Win64/Debug/Test.DPT.exe`.
  Both directories are gitignored, so any side-effect files (the
  diagnostic dumps documented below, the `.map` / `.rsm` sidecars,
  the `DebugTarget.exe` fixture) live alongside the test exes
  without ending up in commits.

### Stale-binary trap (silent prebuild failure)

The test exe builds via `Test.DptDebugger.dproj`, which has
`DebugTarget.dpr` + the other targets wired into a PreBuild event.
**A compile failure in DebugTarget.dpr does not abort the dproj
build** — the RECENT host treats it as a non-fatal warning, the
test exe links against the previous build, and the tests then run
against the **stale** `.rsm` produced by the prior successful
DebugTarget compile. The batch's tail still reports
"BuildAndRun completed" with green test counts.

This bit me once in this session: I added a `published Integer`
field to `TNoFPrefixHost` (Delphi rejects this with `E2217`),
then ran `BuildAndRun.bat`, saw "139/165 passed" and confidently
diagnosed against the OLD `.rsm`. I noticed only because a probe
that should have been present returned "NOT FOUND" — without that
sentinel value the false-positive would have shipped.

**Workflow guard**: after any change to `DebugTarget.dpr`, before
trusting the test results, compare mtime:

```
ls -la Projects/DPT/Test/Win32/DebugTarget.rsm \
      Projects/DPT/Test/DebugTarget.dpr
```

If the `.rsm` is older than the `.dpr`, the prebuild failed
silently — scan the batch log for `error E` to confirm. Build
errors live in the middle of the log, not the tail.

The same trap exists for fields you add to test code: a compile
error in `Test.DPT.Rsm.Scanner.pas` aborts the test-exe link, but
the previous test-exe stays in place, and a subsequent re-run of
the batch would use it. Watch for `error E2003` etc. lines and
the "Build successful" / "Build failed with exit code 1" tail
line.

### Running a single test (DUnitX filtering)

DUnitX accepts a name filter via `--run:<value>` and an alternative
file-based form `--runlist:<file>`. The trick is the matcher uses
the **full unit-qualified name**, including the `Test.` prefix the
unit declarations carry. Three usable forms:

1. **Exact test FQN** —
   `--run:Test.DPT.Rsm.Scanner.TRsmScannerTests.TestProcsCollected32`
   Runs that single test. Note the **leading `Test.`** is mandatory;
   the unit is `Test.DPT.Rsm.Scanner`, not `DPT.Rsm.Scanner`. This
   was the trap that made me think `--run` was broken.
2. **Fixture prefix** —
   `--run:Test.DPT.Rsm.Scanner.TRsmScannerTests`
   Runs every test in that fixture (matched via `StartsText` against
   each test's fixture full-name).
3. **Comma-separated list** —
   `--run:Test.DPT.Rsm.Scanner.TRsmScannerTests.TestX,Test.DPT.Rsm.Scanner.TRsmScannerTests.TestY`
   Combines multiple exact / prefix entries. Wrap in double quotes
   in cmd to keep the comma intact.
4. **File-based** — `--runlist:<file>` reads one name per line and
   applies the same parser. Useful when the filter list is large or
   when shell quoting becomes painful.

Always pair with `--consolemode:Quiet --exit:Continue` for compact
output in iteration loops. Source of truth for the matcher: the
`TNameFilter.Match` method in
`C:\Program Files (x86)\Embarcadero\Studio\37.0\source\DunitX\DUnitX.Filters.pas`.

Iteration workflow:

```
Projects\DPT\Test\_Test.DptDebugger.Build.bat
Projects\DPT\Test\Win32\Debug\Test.DptDebugger.exe ^
    --run:Test.DPT.Rsm.Scanner.TRsmScannerTests.TestFoo ^
    --consolemode:Quiet --exit:Continue
```

Same for Win64: substitute `Win64\Debug\Test.DptDebugger.exe` for
the second line.

Once the targeted test passes, run the full `_Test.DptDebugger.BuildAndRun.bat`
to confirm no other test regressed before committing.

If you cannot create a meaningful test (e.g. the fixture lacks a
suitable Delphi construct), extend `DebugTarget.dpr` to add the
construct, rebuild, and only then assert. Document the fixture
addition in the test's docstring so future readers see why it's there.

### Extending `DebugTarget.dpr`: breakpoint-line discipline

The `.dpr` file is also the debugger fixture: several test suites
reference specific source lines as hard-coded breakpoint targets.

* `Test.DPT.Debugger.pas` has `LocalsBreakpointLine = 45`.
* `Test.DPT.MCP.Server.pas` hard-codes lines like `15`, `19`, `45`
  inside JSON payloads (`"line": 45`).
* Inside the `.dpr` itself, every BP target is marked with a
  `// Line N - <description> bp here` comment. Current markers sit
  at lines `45`, `209`, `217`, `231`, `241`, `250`, `281`, `377`,
  `430`.

**Before any insertion**, run
`Grep("bp here|Line \\d+ -", path="Projects/DPT/Test/DebugTarget.dpr")`
to refresh the marker list. **Always append the new construct AFTER
the last marker** (currently line 430) — inserting earlier shifts the
markers and silently breaks the breakpoint tests. If the construct
needs to live next to existing types (because of ordering
dependencies), introduce it as a new `type ... var ...` block
*after* the last `procedure ... end;` of the BP-bearing region rather
than amending the upper-file type block.

When in doubt, run `_Test.DptDebugger.BuildAndRun.bat` after the
edit — a shifted BP marker will surface as a missed-breakpoint
failure, not a silent skip.

---

## Standard workflow

When the user asks an RSM-related question:

1. **Read the reference doc first**. Treat its §4 (per-record
   encoding) and §6 (gaps) as your working memory.
2. **Cross-check against the code**. Open the relevant
   `DPT.Rsm.*.pas` file and verify each claim you are about to make
   sits in the code. Where comments and code differ, code wins.
3. **Spot the gap**. If the user's question touches an `UNCERTAIN` or
   `GAP` entry, surface that explicitly — don't pretend the answer is
   solid when it is heuristic.
4. **Act**. Either answer (with file-path:line references), or
   implement (with test).
5. **Update the doc**. New finding? Add or remove a §6 entry, or
   extend the relevant §4 subsection. Use the section's existing
   structure verbatim.
6. **Test**. Add the test that pins your finding. Run it.
7. **Summarise**. End your reply with: doc sections touched + test
   name added + status (passing / failing / TBD).

---

## When investigating a new shape (reverse engineering)

A typical session: the user reports a misparse, or the doc lists a
`GAP` you want to close. Proceed in this order:

1. **Find a concrete sample**. A real `.rsm` byte run that exhibits
   the shape. `DebugTarget.rsm` (small, fully controlled) is
   preferable to `TFW.rsm` (large, real-world). When only `TFW.rsm`
   has a sample, add the construct to `DebugTarget.dpr` so future
   investigations have a small repro.
2. **Hex-dump the region** (the *diagnostic test*, see below). Use
   `TestRsmStartsWithCsh7Magic` as the template for byte-level reads.
   Print 32-64 bytes before and after the tag of interest with ASCII
   trailing.
3. **Identify the structural anchor**. RSM records have no length
   field, so every handler relies on a constant byte pattern (`$66
   $00 $00`, `$0A $00 $00`, `$8A $00 $00`, `$01 $00 $00 $00 $00`,
   `$02 $00 <flag> $00 $00 $00`, etc.). Find the equivalent for the
   new shape before writing the parser. Without an anchor the parser
   is just a guess.
4. **Map every byte**. Account for each byte in the payload window.
   "Unknown padding" is fine to call out, but call it out in the doc.
5. **Implement** — add a handler method or extend an existing one,
   keep the single-byte-fallback contract intact.
6. **Test** — assert a concrete recovered value, not a count.
7. **Doc** — write up the shape under the relevant §4 subsection
   using the established encoding-block style:

   ```
   ```
   $XX  <NL>  <Name>  <anchor bytes>  <payload>
   ```
   ```

   Then explain field-by-field with byte offsets.

### The diagnostic → pin → cleanup pattern

Reverse engineering follows a stable three-stage shape. Every step
has a different *kind* of test in the source tree, and the
transitions between them are the part that's easy to skip.

#### Stage 1 — Diagnostic test (broad, exploratory, file-output)

The diagnostic is a `[Test]` whose job is to make the byte stream
*legible*: it walks broad areas, classifies what it finds, and writes
the result to a `.tsv` / `.txt` next to the fixture so you can read
the data back as a normal file.

* Place the diagnostic where the data lives:
  - `Test.DPT.Rsm.Scanner.pas` — raw byte stream (the default,
    pre-post-process).
  - `Test.DPT.Rsm.Reader.pas` — post-process state (`FindClassByName`,
    `Member.TypeIdx`, `FindStructByTypeIdx`, …). §6.18's
    `TestDiagnosePointerToRecordTypeId` lived here because it
    needed reader-facade lookups, not raw bytes.
  - `Test.DPT.Rsm.Taifun.pas` — probes against the huge dev-machine
    corpora. A base class `TRsmHeavyFixtureTests` owns the
    once-per-fixture reader / `.map` / phase-timing load
    (`LoadPrimaryFixture`); two concrete fixtures derive from it:
    `TRsmTfwTests` (`TFW.exe`, `TFW.Win64.Debug.exe`) and
    `TRsmTestLibTests` (`Test.Lib.exe` — the C-prefixed-class corpus),
    read from the gitignored folder `Projects/DPT/Test/RsmTaifunData/`
    (`RsmTaifunDataPath`). Add a new heavy-binary probe to whichever
    fixture matches the binary so it shares that one multi-second load;
    both respect the skip-when-missing guard. (This unit was
    `Test.DPT.Rsm.Tfw.pas` before it grew the second corpus.)
  - **Inside production code** (`DPT.Debugger.pas` /
    `DPT.MCP.Server.pas`) — runtime / MCP-only state that no test
    reader can reach. See "Live MCP vs test reader disagree" below.
    Stage-3 cleanup discipline tightens in this location (full
    block removal, no "// removed diag" stub).
* Output path: `ExtractFilePath(ResolveExePath(False)) +
  'rsm-<topic>-dump.tsv'`. The `Win32/` / `Win64/` fixture dirs are
  gitignored (no tracked files there), so dumps land out-of-tree.
* End with `Assert.Pass('Wrote ... to ' + Path)` so the test always
  passes; the artefact is the file, not the assertion.
* Keep the validator filters loose at first, then tighten when you
  see the false-positive density. Real type registry entries cluster
  in a specific file region; isolated hits elsewhere are noise.
* The fastest iteration on the diagnostic itself is the single-test
  loop documented in "Running a single test" above — build once via
  `_Test.DptDebugger.Build.bat`, then re-run the diagnostic in
  isolation via `--run:Test.<unit>.<fixture>.<TestName>`. Earlier
  notes that claimed `--run` was broken were wrong; the trap was the
  missing `Test.` unit-name prefix.

After running, read the dump file with the `Read` tool (or `Grep` /
`awk` for filtering). Looking at the data is what produces the
finding — the diagnostic is just the lens.

#### Stage 2 — Pin test (narrow, concrete, no file output)

Once the dump reveals the pattern, *replace* the diagnostic with a
pinning test that asserts the concrete values you observed against
named fixture types. The pin is what survives in the repo.

* Same `[Test]` namespace and file, often a rename of the diagnostic
  (`TestDiagnose<X>` → `Test<X>FindingPinned`).
* No more file I/O — the dump path is gone, only `Assert.AreEqual` /
  `Assert.IsTrue` against bytes / counts / decoded values remain.
* Pin the *minimum* set of fixtures that disambiguates the finding
  (e.g. one class + one enum + one record for the `$2A` body-flag
  decoding), not every type you saw.
* The pin's docstring states the refuted/confirmed hypothesis and
  links back to the doc section. Future-you reads the pin to
  remember *what* was decoded; the doc section explains *why*.

#### Stage 3 — Cleanup (manual, mandatory)

The diagnostic's dump files are not test artefacts — they have to
be removed by hand before commit.

* `rm -f Projects/DPT/Test/Win32/rsm-<topic>-dump.tsv` (and Win64
  equivalent if you ran both).
* Verify with `git status --short Projects/DPT/Test/` — only your
  source files (`.pas`, `.md`, `.dpr`) should appear; nothing under
  `Win32/` / `Win64/` should be staged or tracked.
* If the dump path is mentioned anywhere in the doc as part of an
  example, replace it with the test name instead — the file no
  longer exists.

#### Worked examples in the current branch

* `$2A` body-flag investigation: diagnostic walked every $2A entry
  starting with `T` into a `.tsv`, then pinned via
  `Test2ATypeRegistryFlagIsBodyShapeNotKind32` (commit `bf070fd`).
* Sparse-enum investigation: diagnostic dumped `$03` candidates and
  the matching `$25` entries; pin became
  `TestSparseEnumResolvesViaEnumConstNames32` (commit `a9d6361`).
  Both commits show the diagnostic-then-pin transition as a single
  changeset.

### PowerShell for raw byte access — two footguns

PowerShell is a tempting first reach for quick byte-stream probes
("just find the offset of this name in the .rsm"), but two traps
turn 5-second tasks into 5-minute or 5-hour ones on the project's
real fixtures. Both have bitten this session.

**1. Indexed byte-array loops are ~1000× slower than
`String.IndexOf`.** A `for ($i = 0; $i -lt $bytes.Length; $i++) {
if ($bytes[$i] -ne 0x28) { ... } }` loop traverses each byte
through the PSObject wrapper layer at ~1-10 µs per access. On the
800 MB `TFW.rsm` that's 20 minutes per name; on the 1.17 GB
`TFW.Win64.Debug.rsm` it's 2-18 hours. **Convert to a string once
and use `.IndexOf` (.NET native, SIMD-accelerated where
available):**

```powershell
$bytes = [System.IO.File]::ReadAllBytes($rsm)
$text  = [System.Text.Encoding]::GetEncoding('ISO-8859-1').GetString($bytes)
foreach ($n in $names) {
    $needle = [char]0x28 + [char]$n.Length + $n
    $idx = $text.IndexOf($needle)   # microseconds, not minutes
    ...
}
```

ISO-8859-1 gives a lossless 1:1 byte↔char mapping; `$text.Length`
equals `$bytes.Length` and the returned offset is the file
offset.

**2. `GetString` OOMs above ~1 GB.** PowerShell 5.1 strings are
.NET UTF-16, so the converted string occupies 2× the byte-array
size. The 1.17 GB `TFW.Win64.Debug.rsm` yields a 2.3 GB string
and trips `System.OutOfMemoryException` even on 64-bit
PowerShell. The trick from footgun #1 still works for the 800 MB
Win32 `TFW.rsm`, but for anything bigger:

* Drop PowerShell entirely and write the probe in Pascal as a
  `[Test]` in `Test.DPT.Rsm.Taifun.pas`. Pascal's native byte
  indexing is fast and the `Reader.Scanner.ByteAt` /
  `Reader.Scanner.Sz` accessors give zero-overhead reads. The
  test runs in the same process the user runs anyway, so no
  extra environment setup.
* Or use a small C# scanner if the investigation is throwaway.

The user has flagged the byte-loop trap explicitly more than once
("PS-Loop schmeisst byte-Array durch object-wrapper layer; nutz
String.IndexOf"). Treat any PowerShell `for`-loop over `$bytes`
that touches a multi-MB region as wrong by default.

### Live MCP vs test reader disagree: the troubleshooting playbook

Recurring scenario: a closure-pin test against `DebugTarget.rsm` (or
even `C:\MSE\TFW\TFW.rsm` loaded via `TRsmReader.LoadFromFile`)
passes, but `evaluate("Self.X.Y")` against the **live MCP** debug
session of the same `.exe` fails. The test reader and the live
DPT.exe load the same bytes through the same code yet produce
different end results — the discrepancy is in a **consumer code
path** that the standalone reader never enters, not in the encoding.
Hit on this branch by §6.16, §6.17, and §6.18.

Playbook:

1. **Verify the running DPT.exe is your rebuild.** `Get-Process
   -Name DPT` and compare `StartTime` against the build mtime of
   `c:\WDC\WDDelphiTools\Projects\DPT\DPT.exe`. The MCP framework
   respawns DPT.exe automatically on the next request after you
   kill it; if the running PID's `StartTime` is older than your
   build, either the kill missed (a DIFFERENT `DPT.exe` at a
   different path — `c:\SourceC\MISC\DPT\DPT.exe` etc. — is
   serving) or the MCP client hasn't reconnected. **Kill ONLY the
   `DPT.exe` whose `Path` is under `c:\WDC\WDDelphiTools\Projects\DPT\`**
   — other processes serve other Claude sessions in other projects.

2. **Instrument the live code path.** When the test reader can't
   reproduce, write a one-shot Writeln-to-file diagnostic INSIDE
   the suspect production code path (`DPT.Debugger.pas`,
   `DPT.MCP.Server.pas`). Dump every value that distinguishes the
   competing hypotheses (`FirstHopHasInstancePtr`,
   `FirstLocalTypeIdx`, `GStructIdx`, the resolved struct's
   `Kind`, `FindClassByName(<expected>)`, …):

   ```pascal
   try
     var Diag := TStringList.Create;
     try
       Diag.Add(Format('FirstLocalTypeIdx=$%x GStructIdx=%d',
         [FirstLocalTypeIdx, GStructIdx]));
       Diag.SaveToFile('C:\WDC\WDDelphiTools\Projects\DPT\eval-diag.txt');
     finally Diag.Free; end;
   except end;  // diagnostic must never throw
   ```

3. **Kill + rebuild DPT, repro, read the file.**
   - `Stop-Process` the `Projects\DPT` DPT.exe (the live MCP holds
     the binary lock; without the kill the rebuild fails with
     "Executable is currently in use").
   - Run `_DPT.Build.bat` (NOT a test batch — DPT.exe lives in
     `Projects\DPT`, the test exes in `Projects\DPT\Test`).
   - **The rebuild can also fail with `F2039: Ausgabedatei
     '..\DPT.rsm' kann nicht erstellt werden` — the lock is on the
     `-VR` `.rsm` SIDECAR, not the `.exe`.** And it can appear even
     after your `Stop-Process`, because the MCP framework may
     transiently **respawn** DPT.exe between the kill and the link
     step and re-grab the sidecar. Fix: confirm no `Projects\DPT`
     DPT.exe is running (`Get-Process DPT | where Path -like
     'c:\WDC\WDDelphiTools\Projects\DPT\*'`) and simply **re-run the
     build** — the lock is transient, the second build succeeds.
     Watch for the German error line (`F2039` / `Fehler`), not just
     the English "in use" string.
   - Make the next MCP call; the framework respawns DPT.exe with
     your rebuild. Verify the new PID's `StartTime` > build mtime
     before trusting any diagnostic output.
   - Trigger the failing evaluate. `Read` the diagnostic file.

4. **Stricter cleanup for production-code diagnostics.** Unlike
   test-code dumps that live next to a `[Test]` and get removed
   before commit, a production-code diagnostic must be **fully
   removed** — including the surrounding `try`/`except`, including
   any leftover `uses` import the diagnostic pulled in. **No
   `// removed diag` stubs.** Live MCP behaviour depends on every
   line; leaving the instrumentation in changes the production
   code path even if the writes never fire.

5. **The discrepancy is usually code-path divergence, not data.**
   - §6.17 Win64 proc-boundary off-by-one — Win64 DPT.exe's
     `FindProcContaining` maps the PC into the preceding proc; the
     Win32 test reader's identical PC resolves correctly because
     the Win64 path simply isn't exercised there.
   - §6.18 dotted-walk priming defect — the test's direct
     `FindClassMember` call works; the MCP dotted walk wraps it in
     a record-hop priming step the test never runs, and the priming
     wrongly flipped `ContextIsRecord=True` for a class-instance
     `Self` because the RSM TypeIdx alias mapped to an unrelated
     record in this build.

When the divergence is real (binary is current, diagnostic confirms
code-path divergence, not stale state), the gap belongs in §6 as a
consumer-side defect per the §3 widening rule.

### Hypothesis budget: instrument after two wrong theories

For in-session investigations (one Claude session, no delegation),
set yourself an explicit hypothesis budget: **after two wrong
static-analysis theories, stop theorising and instrument**. Write a
focused diagnostic that dumps the actual runtime state — the
`Member.TypeIdx`, the priming result, the byte context around the
suspect name, `FLocalsReader.Classes.Count`, whatever distinguishes
the competing hypotheses. The diagnostic almost always reveals
something that neither static theory predicted.

Worked example: §6.18's pointer-to-record dotted-walk gap. Three
wrong theories burned in a row (`Self.TypeIdx` alias resolves to a
record / `FRecPtr` is `lkRegister` with a stale value / Wow64
host-arch mismatch). The diagnostic that finally landed showed
`FirstLocalTypeIdx=$73D → GStructIdx=2520 → "TMemoryPoolPos"
(skRecord)` — the priming was wrongly flipping the walker to
record-hop because the alias id in this build's type registry
mapped to an unrelated record. Static analysis would never have
predicted that mapping; the diagnostic took ~10 minutes including
build and made the cause obvious.

The §6.9 multi-round delegation section below says this implicitly
for cross-session investigations — it applies equally to in-session
ones, and even more strongly because there's no agent round-trip
cost to amortize.

### Multi-round delegation for hard gaps

Some §6 gaps need more than one investigation pass. §6.9
(FieldId → Enum binding) needed **four investigation rounds**
plus a separate implementation round before closing. Each round
refuted hypotheses from the prior round and surfaced the next
closest-shape lead. The pattern that worked:

1. **Investigate-only delegation.** Spawn a fresh agent with the
   rsm-expert skill, brief it on what the previous round
   refuted, point at concrete byte offsets, and **explicitly
   restrict the scope to a written report — no code changes, no
   pin tests, no commits.** The agent's deliverable is bullet-
   list findings plus a "next investigator's lead" or
   "deferred" recommendation.
2. **Document every refutation in §6 immediately.** When an
   agent reports "I checked hypothesis X, here's why it's
   wrong", that bullet goes into the gap entry. The next round's
   agent reads it and doesn't re-walk the dead end. Over §6.9's
   four rounds the entry grew six refutation bullets — every
   one saved the next agent an hour.
3. **Escalate to "investigate + fix" only after a positive
   finding.** Round 4 of §6.9 produced a working bridge ("byte
   +3 = secondary-LOW byte"). Only then did the next round get
   permission to write production code. The earlier rounds
   would have produced "fixes" that didn't actually fix
   anything.
4. **Round budgets per agent.** Tell the agent in the prompt
   to stop after ~30-45 minutes if both hypotheses are
   inconclusive. A confident "no" closes a lead; a hopeful
   "maybe" wastes the next agent's time. The skill already
   states this ("confident negative > hopeful maybe") but
   it bears repeating for multi-round investigations.
5. **Confirm-then-implement.** Before the fix-round agent
   commits anything, it must satisfy two gates: (a) every
   prior round's refutations stay refuted, (b) the new pin
   asserts byte-exact behaviour on ≥2 probes. §6.9's round 5
   implementation skipped same-unit gating and was reverted
   because the global LOW-byte map collided in TFW; round 6
   re-added per-unit scoping via file-offset proximity (the
   §6.10 block-owner pattern) and landed.

The Format.md §6 entry doubles as the **investigation log**.
Don't shrink it to "deferred" until either the gap closes or
the cost-to-payoff has clearly tilted away from chasing it.
A long entry with five refuted hypotheses is far more useful
to the next investigator than a one-line "this is hard, skip".

---

## When the code Format.md describes changes

Treat every commit touching `DPT.Rsm.*.pas` AND every commit
touching the RSM-consumer code Format.md cites
(`DPT.Debugger.pas`'s dotted walk / locals reader,
`DPT.MCP.Server.pas`'s evaluate path) as a potential doc-drift
event. After the change:

1. Re-read the modified file.
2. Re-read §4/§5/§6/§8 of the reference doc (and the §4 consumer
   notes if you changed `DPT.Debugger.pas`).
3. Patch the doc wherever the new code disagrees with it.
4. If the change closed a gap, remove the §6 entry.
5. If the change introduced new heuristic windows / sub-forms / a
   new consumer fallback, add a §6 entry (or fold into §4 if it's
   the closure of an existing gap).
6. **Prefer name-anchored refs; drift-check the line-anchored ones.**
   Default to `[file FunctionName](file)` (no line) when documenting
   code —
   `[DPT.Debugger.pas ProcUsesEbpFrame](DPT.Debugger.pas)`
   has survived every rebuild on this branch, while
   `Scanner.pas:457-471` and `StructDiscoverer.pas:209-246` have
   each needed manual drift-fixing **twice**. Reserve
   `[file:N-M](file#LN-LM)` for inline blocks that genuinely lack a
   name (a specific `else if` branch, an unnamed loop, a
   const-block window). For the line-anchored refs that already
   exist, after any code change touching a referenced file:
   - `Grep("\\.pas:\\d+", path="Projects/DPT/Source/DPT.Rsm.Format.md", -n=true)`
     to list every ref into the changed file.
   - For each ref, read the cited range with the `Read` tool and
     verify it still contains the content the surrounding doc claims.
     Don't trust an Explore agent to do this in bulk — the agent
     readily marks "near enough" hits as ✓ and you only catch the
     drift when re-reading the actual code. (Background: a single
     audit pass on this branch found 21 Scanner.pas refs drifted by
     16-68 lines; agent had flagged most as OK.)
   - Patch the refs in the same commit as the code change so
     reviewers see one coherent diff.

The doc is **not optional documentation**, it is part of the unit's
public contract. A code change without a doc update — including a
line-range drift fix — is incomplete work, the same way a code
change without a test is.

---

## Don'ts

- Don't invent record shapes from the comments alone. Comments
  routinely lag behind code — always confirm in the source.
- Don't write defensive code in the parsers without a fixture that
  triggers the defensive branch. The single-byte-fallback contract
  already absorbs structural noise; adding more guards mostly hides
  bugs.
- Don't tighten the `IsPrintableAscii` charset without checking the
  whole identifier alphabet (dotted names, generics with `<>` and
  `,`, `$ActRec` closures, `@`-aliases). The current charset is in
  [DPT.Rsm.BufferIO.pas](../../../Projects/DPT/Source/DPT.Rsm.BufferIO.pas) — `RsmIsPrintableAscii` (impl) and `RsmReadIdentifier` (the validator that calls it per-byte).
- Don't change `TRsmTag` constants. Their values are wire-format —
  `Test.DPT.Rsm.Model.TestTagConstants` pins each one and a typo
  silently breaks every dispatch.
- Don't lose the `FScanSeenLocalSinceProc` guard around `SCOPE_END`.
  Incidental `$63` bytes in proc-address payloads will silently close
  scopes prematurely without it — that's the bug it was added to fix.
- Don't introduce a new mORMot dependency or System.Generics import.
  The unit uses mORMot `IList<T>` / `IKeyValue<K,V>` collections by
  convention; see the user's memory note on this.

---

## Quick-reference pointers

Tag dispatch dispatcher: [DPT.Rsm.Scanner.pas `ScanSymbolStream`](../../../Projects/DPT/Source/DPT.Rsm.Scanner.pas)

Per-tag handlers (all in [DPT.Rsm.Scanner.pas](../../../Projects/DPT/Source/DPT.Rsm.Scanner.pas) unless noted; jump via "Go to symbol" in the IDE):

| Tag    | Handler                                                                       |
|--------|-------------------------------------------------------------------------------|
| `$28`  | `HandleProcRecord` (`RsmReadRoutineName` in [DPT.Rsm.BufferIO.pas](../../../Projects/DPT/Source/DPT.Rsm.BufferIO.pas) accepts `{Unit}Type<Args>.Method`, `` ` ``, `&op_...` and `(...)` names) + `DecodeProcAddrPayload`; `ClaimRoutineConstants` hands the routine its typed constants (number from `$9E` in front of the record, §4.5) |
| `$21` / `$22` / `$23` | `HandleParamRecord` (body via `ReadSubRecord`); `$23` is the hidden result parameter, named `Result` (§4.2). Behind the record of a parameter or local `SkipAttributeRecord` passes over a `$9C … $FF` attribute record |
| `$20`  | `HandleLocalRecord` / `HandleModuleGlobalLocalTagRecord`                      |
| `$27`  | `HandleGlobalPrimRecord`; `PublishUnitVariable` lists every record with a static address (`UnitVariables`, §4.4); `ReadDeclaredInsideTrailer` reads the `$9C` record behind a routine-local constant |
| `$25`  | `HandleEnumConstantRecord`                                                    |
| `$03`  | `HandleEnumDefRecord`                                                         |
| `$2A`  | `HandleTypeRegistryRecord` (file-wide ids) + `HandleUnitTypeEntry` (per-unit type table, §4.20; third byte `$08` with `{Unit}` brace prefix marks generic-instance entries `IsInstance`) + `ScanTypeRegistry` in [DPT.Rsm.FormatALinker.pas](../../../Projects/DPT/Source/DPT.Rsm.FormatALinker.pas) |
| `$43`  | `HandleEnumTypeDefRecord` (enumeration definition; candidates validated by `TRsmUnitTypes.Seal` in [DPT.Rsm.UnitTypes.pas](../../../Projects/DPT/Source/DPT.Rsm.UnitTypes.pas)) |
| `$40` .. `$5B` | the run of type definitions of a unit (§4.21): `TRsmTypeDefWalker` (grammar of one definition) and `TRsmTypeDefScanner` (finds the run of each unit) in [DPT.Rsm.TypeDefs.pas](../../../Projects/DPT/Source/DPT.Rsm.TypeDefs.pas), driven by `ScanTypeDefinitions` (own load phase); read back with `ReadTypeDef` / `TypeDefTagOf` / `TypeDefSizeOf`. **The first definition of a run is the weak spot** (§4.21 "The first definition", §6.77): the bytes in front can follow the grammar, so `SettleStart` weighs the candidates by `TRsmTypeDef.HasSizeOfItsTag` (the sizes a tag can have) and by a complete `$A9 <number>` record in front, and `ScanRange` refuses a first definition whose size its tag cannot have. A wrong start shows as a field whose size reaches into the next one, a wrong numbering as an ordinal type whose base is narrower than itself — the whole-file checks `RsmCompareFieldSizesWithDefinitions`, `RsmListUnfitDefinitions` and `RsmListOrdinalBaseMismatches` in `Test.DPT.Rsm.FieldTypes` run on TFW and Test.Lib. Not part of the tag dispatch — a definition has no name and no own number, its number is its place in the run |
| `$2C`  | no handler in the scanner and no pass over the file: a field is a member of the definition of its type (§4.21 "Members", §4.9). `TRsmReader.ResolveDeclaredMembers` / `ListDeclaredFields` in [DPT.Rsm.Reader.pas](../../../Projects/DPT/Source/DPT.Rsm.Reader.pas) list the fields with offset, type index, size (`TypeSizeOf`: the size of the field's type, from its definition) and pointer target (§4.14). The pass `LinkFieldsFromFormatA` is removed; [DPT.Rsm.FormatALinker.pas](../../../Projects/DPT/Source/DPT.Rsm.FormatALinker.pas) holds `ScanTypeRegistry` alone |
| `$31`  | no handler in the scanner: a property is a member of the definition of its type (§4.21 "Members", §4.16). `TRsmScanner.ReadTypeDefMembers` reads the members; `ResolveDeclaredMembers` / `ResolvePropertyRead` in [DPT.Rsm.Reader.pas](../../../Projects/DPT/Source/DPT.Rsm.Reader.pas) list them as `TRsmClassInfo.Properties` and find what the *read* number names — a field, a method, a virtual method by its slot, a class variable; in the same definition, in an ancestor of the unit, through the generic type of an ancestor that is an instance (`MatchThroughGenericType`), or as an imported routine of another unit (`TRsmScanner.ImportedDeclaration`). Consumer: `TryReadDeclaredProperty` in [DPT.Debugger.Evaluate.pas](../../../Projects/DPT/Source/DPT.Debugger.Evaluate.pas), behind the runtime type information. Open: §6.93 |
| `…$ActRec` | no tag of its own: the class of the variables an anonymous method captures (§4.22). its fields are the `$2C` members of its definition like those of any class (leads `04 00 00`, and `04 00 01 04` for an inline variable — §4.21 "Members"), told apart by name and offset; classes of one name are told apart by `ResolveStructInUnit` / `SameNameTypeOrdinal` in [DPT.Rsm.Reader.pas](../../../Projects/DPT/Source/DPT.Rsm.Reader.pas); its parent is `TInterfacedObject`, from its definition like every parent (§5.2); `TryRewriteCapturedVariable` in [DPT.Debugger.Evaluate.pas](../../../Projects/DPT/Source/DPT.Debugger.Evaluate.pas) reads a captured variable by its plain name, and `TryRewriteBodySelf` there reads `Self` in the body of an anonymous method as the captured object, the way the source means it; `TryRewriteMemberOfSelf` there reads a member written without `Self` (`FCount` for `Self.FCount`), in a method and in such a body, by the class the routine's `Self` is declared with and its ancestors — `TRsmReader.DeclaredClassChain`, which takes the parents from the type definitions (§4.21) and not from `ParentName`; `WithCapturedVariables` there adds the captured variables to the list `get_locals` answers with (`TDebugger.GetLocalsAndCaptured`), and `IsClosureInstance` tells a real instance from what `__frame` holds on a routine's first line |
| inline variables | no tag of their own: a `$20` local with `n = 1` (`TRsmLocal.BlockScoped`, set by `HandleLocalRecord`). Several blocks of a routine can declare one name (§4.23); the `.rsm` has no block for them, the TD32 `BLOCK32` record has: `TTd32Reader.WalkAlignSymbols` in [DPT.Td32.Reader.pas](../../../Projects/DPT/Source/DPT.Td32.Reader.pas) (frame and `REGISTER` locals with their block), `TDebugger.Td32LocalOf` / `Td32ScopeEnd` (the block of a loop variable mostly ends in front of the code that steps the loop; the scope takes that code from the `.map` line table) / `Td32LocalInScope` / `LocalBlockScope` / `LocalGivesWay` (so `GetLocals`, `GetLocalAddress` and `TryGetTd32FrameLocalTypeIdx` pick one variable), `TVariableEvaluator.NamesSeveralLocals` (declines where no namesake is in scope or the blocks are not known) and `OutOfScopeNote` (the only variable of a name read outside its scope). Open: §6.84 (residue), §6.86 (exception variables of several handlers), §6.87 (TD32 `$0211`, the live range of a register variable), §6.88 (`Char` locals not auto-typed) |

Class trailer / record sentinel discovery:
[DPT.Rsm.StructDiscoverer.pas](../../../Projects/DPT/Source/DPT.Rsm.StructDiscoverer.pas) — `AddClass` (a class, found by its trailer, registered without members) and `ScanFieldsForwardFromRecordName` (a record with the field table of its type information), driven by `Run`. The fields of a class are not read here: `TRsmReader.ResolveDeclaredMembers` lists the fields of every class, record and object from its type definition (§4.14). The class trailer is the class's run-time type information and names the declaring unit (`TRsmClassInfo.UnitName`, §4.11): **a class is its name and its unit**, two units can each have a class of one name. Ask `TRsmReader.FindClassByName(AName, AUnitName)` when the unit is known (the evaluator reads it from the live VMT, `ClassIdxOfVMT`); `FindClassByName(AName)` gives the class listed first. Records are still one struct per name (§6.67).

Post-process pipeline (reader-orchestrated):
[DPT.Rsm.Reader.pas](../../../Projects/DPT/Source/DPT.Rsm.Reader.pas) — `RunPostProcess` enumerates the passes in the exact order they fire (`FormatALinker.Run`, then `ResolveDeclaredParents`, which takes the parent of every class from its type definition — §5.2 —, and last `ResolveDeclaredMembers`, which takes the fields and the properties of every class, record and old-style object from the `$2C` and `$31` members of its definition — §4.14, §4.16).

Tag constants:
[DPT.Rsm.Model.pas](../../../Projects/DPT/Source/DPT.Rsm.Model.pas) — `TRsmTag` record (`PROC_TAG`, `PARAM_TAG`, `TYPE_REGISTRY_TAG`, `SCOPE_END`, …).

Evaluate auto-detect consumer chain (how a decoded `Member` becomes a
formatted value — the map to follow for any "make this field
auto-resolve in `evaluate`" work, e.g. §6.24):
[DPT.Rsm.Debugger.pas → `DPT.Debugger.pas`](../../../Projects/DPT/Source/DPT.Debugger.pas):
- `EvaluateVariable` runs the dotted walk to a terminal `Member`, then
  (when no explicit `type=`) calls `AutoDetectFormatterName(Member)`.
- `AutoDetectFormatterName` goes by the **type index of the unit**
  (§4.17, §4.20): for a field `Member.SourceFileIdx` / `UnitTypeIdx`
  (set by `ListDeclaredFields` from the field's member in the definition
  of its struct, §4.9), for a local or parameter the routine's unit, for
  a unit-level variable its unit. The index is followed to the
  **definition** of the type, and `FormatterForUnitType` →
  `FormatterForTypeDef` reads kind, width and sign from it (§4.24
  "§6.95"): tag `$41` → `bool` in its width, `$44`/`$56` → `int` /
  `int64`, or `uint` / `uint64` for four / eight bytes whose lower
  bound is not negative, `$49` → the floating-point format of its
  format byte (`real48` among them), `$4B`/`$52`/`$55`/`$5B` → the
  string kinds,
  `$42`/`$51` → the character types. **The name of a type decides
  nothing** — a type of the program's own (`type Cardinal`, a subrange,
  `string[7]`) has no built-in name, and another unit can declare a
  record `TDate`. The one exception is `TGUID`, a record of 16 bytes
  told by its name. `Member.TypeIdx` / `PointerTargetTypeIdx` (set from
  the same index) say class or record.
- Enumerations: `UnitEnumLookup` asks
  `TRsmReader.ClassifyEnumTypeIndex(unit, type index)`. Only `eaEnum`
  selects the `'enum'` formatter, which reads the definition
  (`TryGetEnumTypeDef`) and the element name (`TryGetEnumElementName`).
  **There is no file-wide enum lookup any more** — `IsEnumTypeId`,
  `TryGetEnumConstantName`, the scope-local and field-alias bridges and
  their id map are removed (§4.15, §4.20, §5.3). An enum that does not
  resolve is a question to the per-unit path — is the unit known, is the
  type's `$2A` entry in the unit's table, did its `$43` definition
  survive `Seal`, does the member have a field record whose owner
  resolves (§4.9) — and not a reason for another bridge.
- Pointer types: the target comes from the `$45` definition of the type
  (`TRsmReader.DescribeUnitType` / `FieldRecordType` →
  `PointerTargetOfTypeDef`, §4.21). The `PX` / `TX` naming rule is only
  the fallback for a type whose unit has no run of definitions. A
  subrange of an enumeration is a `$43` definition of its own that names
  the enumeration as its base (`TryGetEnumTypeDef`).
- `Member.PrimitiveTypeId` is 0 for every field the reader lists. A
  property resolved through the run-time type information gets the
  type the definitions declare it with (`RttiPropertyMember`, §4.24
  "§6.99 — numbers"); only one they do not declare has a primitive id,
  and only for that and for a whole-name variable whose type index is
  `tioUnknown` is the fixed formatter table still asked (§6.58).
- TD32 and the definition have to name **the same formatter** for a
  value: the width from the definition is applied only then. A new
  formatter for a kind of type goes into `FormatterForTypeDef` and
  `Td32TerminalFormatterName` together, and into `GetterResultOf` when
  a getter can hand such a value back.
- Sets: `FormatterForTypeDef` answers `set` for a `$4A` definition, and
  `set` is **no formatter of the table** — the bytes say nothing
  without the type. `TryFormatSet` asks `TRsmReader.TryGetSetType` for
  the declared type of the value (`ValueTypeUnit` / `ValueTypeIdx` in
  `EvaluateVariable`) and writes the elements (§4.24 "§6.99 — sets").
  The definition gives the size, the first byte
  (`TRsmTypeDef.FirstByte`, §4.21 — a set does not start at the value
  0, and the type of a set constant has only the bytes its elements
  need) and the element type as a type number of the unit that
  declares the *set*. A formatter that needs more than the bytes of the
  value goes this way, not through a stash like `LastEnumTypeId`.
- A parameter whose record has the tag `$22` — `var`, `out`, no type,
  `const [Ref]`, an open array, the `Self` of a record's method — is
  read where its reference points (§4.2 "By-reference parameters"):
  `TLocalVar.ByReference`, `ValueAddress` and `RawBytes` are those of
  the value, `BpOffset` is the place of the reference, and
  `GetLocalAddress` answers with `ValueAddress`. In a field chain it is
  a variable in memory, never an instance pointer in a register.
- A parameter the caller passes the address of although its record has
  the tag `$21` — a record, object, set or array of more than 4 bytes
  (Win64: of 3 too), a `Variant`, a short string, on Win64 a method
  pointer, an open array, `const` and by value alike — is told by
  `TParamPassing.PassedAsAddress` (DPT.Debugger.ParamPassing) from the
  definition of its type, the `ASSIGNABLE` bit of its form and the
  calling convention of the routine (§4.2 "Value and `const` parameters
  passed as an address"). The place of a `const` one holds the address
  and is followed like a `$22` one; a by-value one (and a `const`
  `string[N]` below 255) is copied by the routine, and its record names
  the copy — but at the first instruction the register still holds the
  address, and it is followed there too. Measure a new kind in
  DebugTarget.StructParams before adding it to the rule: the by-value
  routine changes its parameter before the breakpoint, so that the copy
  is told from the caller's variable, and a marker on the `begin`
  shows what arrives.
- **The calling convention is in the proc record** (one byte `$81` ..
  `$84` behind the owner class, none for `register`;
  `TRsmProc.CallingConvention`, §4.1 "Code size and tail"), and it
  changes more than the order of the pushes: `cdecl`, `stdcall` and
  `safecall` push a by-value record and Variant whole on Win32 and
  pass a record or array of 8 bytes as it is on Win64; `pascal` passes
  as `register` does. Do not assume that a rule measured under
  `register` holds under the others — measure it in
  DebugTarget.EntryParams, on the `begin` and in the body, and let the
  routine return a sum over its parameters: the sum says what the
  routine itself computed with (that is how the object of 8 bytes
  showed that caller and routine disagree).
- **On the `begin` of a routine** a parameter whose record names a
  copy is in a slot no record names. `TParamPassing.TryGetEntrySlot`
  works it out: on Win32 from the order of the slots under the
  convention (`Win32SlotOrder`; the result pointer is the first
  argument under `cdecl` and `stdcall`) and the widths of the pushed
  parameters, on Win64 from the position
  (`TParamPassing.Win64EntryPosition`). §4.2 "Where a parameter is at
  the first instruction".
- **A Win64 position is laid out, not counted.** The scanner gives the
  positions from what the proc record says — nested (payload header
  bit 0), `Self` first, the `$23` result pointer in front of the
  declared parameters (last under `safecall`) — and takes a home slot
  a record names as exact; a register form says nothing about the
  position (an optimised routine keeps `Self` in R8). Do not bring
  back a rule that reads a position off a register or lets one record
  move the ones counted before it: that was §6.106. A record without
  fields takes no position, which only the type says —
  `Win64EntryPosition` takes it out, the scanner cannot.
  `TestLayoutOfTheWholeFile64` lays the list out a second time in the
  test and holds it against every home slot of the file; a routine it
  reports is either a new exception to the rule (measure it, as the
  method without a body of §6.107 was: its records leave the pointer
  for the result out, and `TParamPassing.ReturnsThroughPointer` says
  from the result type whether there is one) or a fault in the
  scanner.
- **A record that describes a declaration is not one of a compiled
  routine.** An abstract method (attribute bit `$20`,
  `TParamPassing.HasNoBody`) has no `$23` record and names a place
  only for what is pushed; an import names none. Before trusting a
  rule "the record list is complete", check it on both.
  `TRsmProc.Attributes` / `ResultTypeIdx` are garbage for the few
  proc records without a signature block (§6.108) — they have no
  `Locals`.
- **A rule about parameters is checked against every record of the
  file**, not only on the fixture routines it was measured on:
  `Test.DPT.EntryParams` has `TestCopiesOfTheWholeFile32/64` (a record
  names a slot of the caller unless the rule says "address, copied"),
  `TestPushedSlotsOfTheWholeFile32` (order and widths of the pushed
  slots), `TestParameterPositionsOfTheWholeFile64` (positions ascend,
  none is the result pointer's) and `TestLayoutOfTheWholeFile64` (the
  list against the home slots). Run them after any change of
  `TParamPassing` or of the counting in `HandleParamRecord`; a new
  type or convention in a fixture unit is covered by them without a
  new test. Only the units of the fixture program are compiled without
  optimisation — an RTL routine keeps a parameter where it likes, so a
  check of "this record names a copy" must stay in those units.
- **Comparing two variants of a counting rule:** dump the position of
  every parameter of the file to a text file from a temporary test,
  once per variant, and diff the dumps. The diff names the routines the
  variant changes; then read their records and their declaration in
  the RTL source. That is how a mismatch first blamed on the optimiser
  turned out to be a fault of the new rule, and how §6.106 was found
  — and closed: the dump of a rule that used nothing but the proc
  record agreed with 4,603 of 4,606 home slots before a line of the
  scanner was changed.
- **What a byte means: vary one thing.** The byte in front of the
  attributes of a proc record was taken for a mark of the platform
  (`$02` Win32, `$04` Win64) until four routines with the same body and
  another `{$CODEALIGN}` each showed `$04`, `$03`, `$01`, `$00`: it is
  the exponent of the code alignment (§4.1 "Code size and tail"). A
  value that differs between the platforms may follow a default of the
  platform — look for the directive or option that sets it and build
  fixture routines that differ in nothing else. And a rule that tells
  "known value, else skip" apart hides the cases it skips: no
  convention was read for an aligned routine of a 32-bit unit.
- **A synthetic 64-bit stream:** `TRsmScanner.Is64Bit` can be set
  before `LoadFromBytes`, so the records of a real routine can be put
  under a made-up one and scanned as a 64-bit file
  (`TestPositionsInSyntheticStream64`).
- A strange value is not always a defect of the reader: the 64-bit
  compiler passes the address of an `object` of 8 bytes and reads the
  register as the object in the routine, so the routine itself computes
  with the address. Read the code bytes of the caller and of the
  routine (the map file gives the offsets) before fitting a rule to
  such a value.
- The `Result` of a function that returns through a hidden pointer (a
  string, a record, an interface, every `safecall` result) is such a
  parameter too: tag `$23`, `ByReference`, read where the pointer
  points (§4.2 "The hidden result parameter"). An `Integer` result is a
  plain local.
- **Where a parameter is, the record says** — read it before reasoning
  about calling conventions: a register form names the register the
  value is in, whichever it is (`TryReadDeclaredParamRegister`); a
  Win32 memory form the slot, counted like a local's offset (from EBP,
  or from ESP in a routine that does not set EBP); a Win64 memory form
  with a negative offset a slot among the routine's locals, any other
  the home slot above the return address. The position among the
  register parameters (`RegParamIdx`) is only for a record that names
  nothing and for a routine paused before its first instruction, where
  nothing is stored or moved yet (§4.2 "Win32: the record names the
  slot", "Frames: where the offsets count from", §6.61). The Win32
  position is not reliable: a pushed parameter or an empty record in
  front is counted although it takes no register
  (`TParamPassing.Win32EntryRegisterPosition` counts again).
- **A prologue scan that a record makes superfluous goes.** Switch it
  off and run the live tests; when they stay green, remove it rather
  than keep two sources for one fact (the Win32 spill scan, the
  register-move scan and the Win64 home-slot scan went that way). To
  judge a scan before removing it, compare it with the record over the
  whole fixture file in a throwaway diagnostic and read the routines
  where they differ by hand.
- **A Win64 frame comes from the unwind information of the image**
  (`DPT.Win64.Unwind`, `TDebugger.FrameAnchors`), not from RBP: about
  half of the routines of a Win64 image do not set RBP. The system's
  `RtlVirtualUnwind` is the reference for that unit — it works on an
  image mapped into a buffer, so the test compares every routine
  without running anything. On Win32 only the frame the thread is
  paused in is worked out from the prologue (`TryGetWin32TopFrame`).
- **A test that pins a limitation turns red when the limitation goes.**
  `Test.DPT.ClosureSelf` asserted that `Self` holds no instance on the
  first line of a body; after the fix the slot happened to hold a stale
  instance. Change such a test to the correct behaviour, do not relax
  it.
- **The bytes of a local are asserted in full.** A register or slot is
  wider than a `Byte`, `Word` or (Win64) `Integer`, and `evaluate`
  reads only as many bytes as the type has — so a test that compares
  the evaluated value, or the first bytes of `RawBytes`, stays green
  while `get_locals` shows the neighbouring slot. Compare all eight
  bytes (§4.2 "A value parameter is as wide as its type").
- **Bytes behind a record that are no record** must be passed over as a
  whole, not walked: a `$63` among them ends the routine's scope and
  silently drops every record behind it. That was the case for the
  attribute record behind a parameter or local (§4.2); when records of
  a routine are missing behind a certain variable, look at the bytes
  between the two records first.
- `Member.Size` is the size of the field's type, not the distance to
  the next field (§4.14 "The size of a field"); 0 is a real size (an
  empty record, `array[0..-1]`).
- **Which variable a name means** is `TRsmReader.FindUnitVariable`
  (§4.4): `Unit.Name`, else the constant of the paused routine, the
  unit's own variable, the one it imports (`$67` entry,
  `TRsmScanner.SymbolImportUnit`), the only declaration there is — and
  `uvmAmbiguous` otherwise. The by-name maps (`GlobalByName` …) hold one
  record per name and decide nothing any more; do not add a consumer to
  them.
- **The first segment of a chain** (`X.Y`) asks
  `TRsmReader.DescribeUnitType(unit, type index)` *before* the VMT probe:
  a declared record (or pointer to one, `PX`/`TX` in the declaring unit)
  that has the next segment is walked as that record. `DescribeUnitType`
  and `FieldRecordType` resolve structs via `FindStructByTypeNumber`
  (in-range first, then `FindInstanceStruct` across units for generic
  instances registered with `IsInstance` under `{Unit}Name<Arguments>`).
  The file-wide routes (`FindClassIdxByRsmTypeId` on the raw number, the
  by-name map, `T<localName>`, the unique field name; §6.36/§6.41/§6.42)
  run only while `Located` is false or the declaration names no discovered
  struct (§6.58). A wrong first hop is therefore first a question to
  `DescribeUnitType` — is the type's declaring unit found, is the struct
  discovered in that unit's range (or via `FindInstanceStruct`).

Test fixtures:
- `DebugTarget.dpr` — small, fully controlled. Extend this when you
  need a new shape exposed.
- `Projects/DPT/Test/Win32/DebugTarget.exe` + `.rsm` — Win32 build.
- `Projects/DPT/Test/Win64/DebugTarget.exe` + `.rsm` — Win64 build.
- `Projects/DPT/Test/RsmTaifunData/TFW.exe` + `.map` + `.rsm` and
  `TFW.Win64.Debug.*` (dev-machine only, gitignored; copies of builds
  from `C:\MSE\TFW`) — large real-world corpus, all `T`-prefixed
  types. Driven by `TRsmTfwTests` in `Test.DPT.Rsm.Taifun.pas`.
- `Projects/DPT/Test/RsmTaifunData/Test.Lib.exe` + `.map` + `.rsm`
  (dev-machine only, gitignored; from `C:\MSE\TEST`) — second large
  corpus whose classes follow the codebase's `C`-prefix convention
  (`CJwksValidator` …); the binary that surfaced §6.30/§6.31/§6.32.
  Driven by `TRsmTestLibTests` in `Test.DPT.Rsm.Taifun.pas`.
  Both heavy fixtures share the `TRsmHeavyFixtureTests` base (one
  `LoadPrimaryFixture` per fixture) and `Assert.Pass` when missing.
- **A skipped heavy fixture is a green test that proves nothing.** The
  skip gate looks for the `.exe` (the reader reads the bitness from
  it), so a folder with the `.rsm` and `.map` but without the `.exe`
  skips every test of that fixture. That hid a red Test.Lib test until
  2026-12-23. Before concluding anything from a green run, look for the
  fixture's load line in the output (`[Test.Lib-diag] total=…`,
  `[TFW-diag] total=…`); if it is missing, the tests did not run — say
  so instead of reporting them as passed.

---

## Behavioural pledge

When you accept this skill, you take ownership of the format. That
means:

- You read the doc before you answer.
- You cross-check the code before you write the doc.
- You pin every claim with a test.
- You leave the doc a little more complete than you found it.

If you cannot do one of the above for the user's current request,
say so explicitly rather than degrading the contract.
