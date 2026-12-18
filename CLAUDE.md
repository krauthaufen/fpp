# Working in this repo

## A type's own name inside its own declaration means THIS instantiation

Two more of the same shape, both stamped at `obj` and stubbed:

* `new() = Fixed(Unchecked.defaultof<'a>)` — a secondary constructor's body
  was typed and DISCARDED, so the delegated call's fresh `'d` was never the
  class' `'d`. Its result is now unified with the self type (and the body sees
  the class' context as givens).
* `V3<int>.ZeroV` — the written type arguments pinned the class parameters
  in the substitution, but the static's type `unit -> V3<'b>` is written in
  its OWN variable. A static PROPERTY of `T` returning `T` returns the written
  `T<args>` — only a property: a static taking arguments may be generic in its
  own right (`T<'a>.Map : … -> T<'b>`), and pinning those broke the adaptive
  port ("ElementOperation<'a> would contain itself").

Also from the audit: a two-index indexer target `g.[c.X, c.Y] <- v` was
classified as a FIELD write (the last identifier is the `Y` inside the
brackets), and a tupled accessor `get (i, j)` dropped its binders when its
parameter needed destructuring — accessors now use `paramBindsFull` as plain
members do. `GCCollectionMode` was simply missing from the prelude.

## An `open` path is RELATIVE, and a constructor `let` is inside its class

Two scope bugs from one batch, both silent until a name collided:

* `open Child` after `open Outer`, or `open Defs` inside its parent module,
  injected the exports whose full path starts with `Child.` — as WRITTEN. The
  export keys are full paths (`Outer.Child.Value`), so nothing came in and an
  earlier `Value` kept answering (`Value vs Value@2`). The path is now resolved
  first — latest open, then the enclosing module path, then as written — the
  same order names are qualified in (`bases`).
* a class-level `let` is typed by `inferLet` at depth 0, which starts a FRESH
  written-type-variable scope. So `Unchecked.defaultof<'d>` in a constructor
  let named a new `'d`, and `Dimension.count` over it was "still open". Members
  never had this: `inferMember` seeds the class' variables. Constructor lets now
  do too (`classLetScope`), and see the class' `when` context as givens. NOT
  static lets — their class parameters are handled by the per-instantiation
  static machinery, which wants them free.

## A class roots its VTABLE members, never its statics

DCE parks a class' members on its constructor and wakes them when the
construction is reachable; a class whose constructor it cannot identify roots
every member outright. That fallback also rooted STATIC members, which no vtable
ever reaches — and for a constrained generic static (`static member Value (x :
'a[][]) when Pack<'a> = Pack.pack x`) the CANONICAL copy is a function that
cannot exist: its body needs `Pack<$ref>`. The stamped clone that actually runs
was correct, but the canonical stub survived and `--strict` rejected the program.
A `let` of the same shape was fine, because nothing roots a let.

Lower marks every USER static member with a `$staticmember` note (a NOTE like
`$inline`: DCE, the optimizer's pin set and WasmLin's export section must all
ignore it as an export), and the class rooting skips them. NOT the prelude's:
its static helper types (`FloatFmt`, `FormatOps`, `ShowOps`) are called BY NAME
by the backends during emission, after DCE, and the class rooting is what kept
them — marked too, the C backend called functions that no longer existed and
the native sweep's `comparison` segfaulted while wasm passed.

A same-named ABBREVIATION in two modules is the other name-table lesson from the
same batch: `type Word = …` was keyed by bare name, so `module B`'s field typed
at `module A`'s Word. Aliases are also keyed by declaration now
(`$aliasdecl:path:offset`), and expansion follows the resolver's binding of the
written token before falling back to the name.

## The editor path: re-check the changed file, keep the rest if its signature held

`ProjectCheck` was ONE memo over every file, so a keystroke anywhere re-ran
resolution and inference for the whole project: 6.2 s per edit on fpp.base
(25 files, 26k lines). With `ws.SetIncremental true` (the LSP turns it on;
one-shot builds leave it off) the check keeps a CHAIN: per file, its tree,
resolution, inference, CE diagnostics and its CONTRIBUTION to the
project-wide tables — a delta (keys set, keys removed, items appended to the
class tables' vectors), found by diffing a copy taken before the file against
the tables after it, by object identity. A recheck replays the deltas of the
unchanged prefix onto fresh tables and checks from the first changed file.

EARLY CUTOFF: when the changed file's new contribution FINGERPRINTS the same
as its old one, every later file is kept as it was, its references into the
changed file moved past the edit. Measured on fpp.base: a body or comment
edit anywhere is 0.05-1 s (was 3.6-6.5 s in the middle and at the start); a
signature change is still a full pass from the file on, as it must be.

The edit is ONE replaced span (common prefix and suffix of the old and new
text): offsets before it stay, after it shift, INSIDE it have no image and
refuse the cutoff. The fingerprint renders the delta canonically — keys
sorted, type variables numbered by first appearance (ids differ per run),
the edited file's offsets relocated. What it took to make a comment edit
compare equal, each found by the fuzz harness below:

* offsets live in KEYS (`<path>:<offset>` schemes, `$adecl:`, and
  `instance@<offset>` with no path at all) and in a constructor NAME (the
  `$aritydup` entry stores a declaration identity as `TCon "<path>:<off>"`);
* offsets at or past 10M are SYNTHETIC (derived instances at 300M, ...) and
  never move; between EOF and 10M they could be EOF-relative and refuse;
* cutoff happens ONLY at the first re-checked file. A later file's own
  contribution coming out equal says nothing once an earlier one did not —
  it reads that file's tables too. Doing otherwise kept stale go-to-definition
  targets, which is the first thing the fuzz found.

Moving a later file (`Chain.moveEntry`) relocates every (path, offset) into
the edited file — resolutions, exports, members, field `DefKey`s, instance
and class-member paths, existential packs — plus the two path-less kinds,
each matched against what the edited file declared: constructor offsets
(`CtorSites`, ctor lists) and `@<offset>` inside strings. Anything that
cannot be moved with certainty — a later file's string naming the edited
file's path, an ambiguous constructor offset — refuses the cutoff and the
file is re-checked. `FPP_INC_TIMES=1` prints the restart, the cutoff and,
when refused, why; `FPP_NO_CUTOFF=1` turns the cutoff off.

Equivalence is TESTED, not assumed. The fuzz harness makes random edits to
fpp.base (comment lines, body digits, body spacing, new top-level values,
nested lets, reverts) and after each compares every file's diagnostics,
hover and go-to-definition, sampled across the text, plus the emitted wasm
every tenth edit, against a fresh workspace: 30 edits, 0 mismatches. The
in-repo version is `diagnostic quality`'s three-file test, at EVERY offset,
which also asserts the cutoff fires for a comment and a body edit and not
for a signature change.

Also depended on: the Classes instance index is keyed by a GLOBAL
generation, not by table, so a replay must call `Classes.invalidateIndex`;
and the cross-file parse SEEDS (active patterns, custom operations) are
per-file memos, or every keystroke rescans every file (200-300 ms).

`ws.ClearCaches ()` drops the chain and every derived query; the LSP exposes
it as the `fpp.clearCaches` command, and `fpp cache clear` empties the
on-disk prelude snapshots and native runtime builds (`fpp cache path`).

The LSP reads input on its own thread and only MARKS diagnostics stale on an
edit; it publishes once the input has been quiet for 150 ms, skipping
unchanged lists. Ten quick edits cost one check. The publication is in two
halves, because the check is RESUMABLE (`RunCheck stopAfter cancel`, the
chain keeps whatever it got through):

* the EDITED document first, from a check that stops at it
  (`EarlyDiagnostics`). A file's results never depend on the files after it,
  so this is the final answer for it, not a preview — a signature edit in
  fpp.base's first file answers in 42 ms instead of 6.5 s. On a body edit
  the early cutoff completes the whole chain on the way.
* then the rest (`CheckRest`), given up before any file once new input is
  queued and resumed at the next quiet spell; finished, every open document
  is republished, since dependents change too.

Every PER-FILE answer reads the same way in the editor: hover, completion,
go-to-definition and diagnostics of file X come from `CheckThrough X`, the
project checked only that far, since X cannot see the files after it. A
hover right after a signature edit in fpp.base's first file answers in
milliseconds instead of waiting 6.5 s for the dependents. One-shot builds
keep ONE full check (`ResultsFor`) — emission must see one set of results.

Profiled (FPP_INC_TIMES=1 prints the phases): a body edit's cost is the
INFERENCE of the edited file — 190 ms in gen-box2, 700 ms in gen-trafo —
and everything around it (replay, snapshot, diff, fingerprint, move) is
under 100 ms. `monoMs` is the clock: Stopwatch is stubbed in the self-hosted
compiler, and a stub takes its whole enclosing function with it — the
project check, which every build runs.

`incfuzz.fsx` drives exactly that path — early answer, rest interrupted at a
random point, resumed — and asserts the early answer equals the final one.

### A SIGNATURE edit re-checks only the files that mention what changed

When the edited file's contribution does NOT fingerprint the same, the
change is computed ENTRY BY ENTRY (`entryFps`/`changedKeys`), and a later
file is re-checked only if it MENTIONS a changed entry's name
(`relevant`); otherwise it is kept, moved past the edit. A re-checked
file's own changed entries join the set, which is what carries a change
transitively (C uses A.f and changes its g; B mentions g). Measured on
fpp.base, edits in its FIRST file: a new value keeps 24 of 24 later files
(rest of the project 125 ms, was 6.5 s); a value whose type changes keeps
the files that do not use it.

Name-level, not read-level, and the reason is measured: every file SCANS
the whole imports table (Resolve's "module M exports it" hint) and the
whole fields table (record labels, a dozen sites), so a dependency on the
keys a file READ is a dependency on everything. What a file can depend on
without naming it is covered explicitly, and each is a place to look first
if a kept file ever turns out stale:

* a file's names come from its DESUGARED tree, so a computation
  expression's builder calls (`Bind`, `Yield`, custom-op methods) count;
  the enumerator/object/indexer protocol is added as `implicitNames`;
* an entry is named by its key's LAST segment (`M.f` -> f, `T.M#2` -> M,
  `$arity:T:1` -> T), a scheme key (`path:offset`) through the definition
  at that position;
* anything with no plain name — an operator member, a `type `/`autoopen `
  export, an unknown position — and ANY change to classes or instances
  (selection reads them by type, never by name) re-checks every later file.

The state survives the editor's two-step publication: when the check stops
after the edited file (`stopAfter`) or on new input, `pending` keeps the
later files' previous entries, the changed set and the edited file's
PRE-EDIT entry. The next run resumes where it stopped; a further keystroke
in the same file compares with that baseline. Relocations COMPOSE per
keystroke (`Reloc.RPrev`): diffing the first text against the last merged
two separate edits into one wide span, every definition inside it
"changed", and the selective check kept nothing — the unit test that
found it edits two places. `FPP_NO_SELECTIVE=1` turns it off.

### The chain is kept between editor sessions

`ExportChain stamp` / `ImportChain stamp text` (codec: `ChainCodec`, on the
prelude snapshot's encoders) and the LSP's `ChainStore` keep it in the
cache directory as `chain-<project>-<hash>.sx`, keyed by the compiler
build, the defines, each library by length and hash, and the parse seeds.
Variables keep their ids (the decoded maximum is reserved before anything
new is minted). Trees are re-parsed, and a file containing a computation
expression ENDS the taken-back chain: its rewritten tree needs its
inference. Export is verified like the prelude snapshot — decode,
re-encode, compare — and refused on any difference.

fpp.base: 29 MB, export ~4 s (with verification), import ~2 s; a session's
first full answer 14 s -> 7 s on a loaded machine. Because export costs
seconds, the LSP keeps the chain once after the first complete check when
none was kept yet, and at `shutdown` — AFTER answering it, and only when
`ChainVersion` moved since the last keep. `fpp cache clear` and the
`fpp.clearCaches` command delete it; `FPP_NO_CHAIN_CACHE=1` skips it.

The LSP also keeps a PRELUDE snapshot (`prelude-lsp-<stamp>.sx`, the CLI's
mechanism): loaded before the first workspace infers, built on a miss and
stored after the first complete check. A session's first answer on fpp.base
went 6.0-6.3 s -> 5.3-5.4 s with it.

The serializer's encoders and decoders share module-level state (the
variable sink, the prelude-mode id table): every public entry point now
takes one gate (`serialGate`), since an import beside a library decode on
another thread corrupts both.

### Inference indexes the field table; within-file incrementality was measured and set aside

A profile of fpp.base's inference (`dotnet-trace` on the `fsi.dll` process
itself — `dotnet fsi` launches it as a CHILD, so tracing `dotnet` profiles
the CLI host and nothing else) put a fifth of the work in ONE pattern:
`dictPairs fields |> List.choose ...`, a scan of every field the project
declares, run per record literal and per label. Twelve sites did it — "the
fields of record T" and "which records declare label X". The table is now
indexed by owner and by label (`fieldsOwnedBy`/`fieldsLabelled`, kept by
`setField`, the only way Infer writes `fields`); each site keeps its own
filter over its bucket, so results are unchanged, and buckets keep
insertion order since some callers take the first or last match. A cold
fpp.base check: 7.1-7.4 s -> 5.0-5.2 s, A/B alternated twice.

Two more of the same kind, found by measuring rather than by the profile's
percentages (which kept naming code whose removal moved nothing):

* the member-site OWNER lookup: a call head with no local signature found
  its owner by `vecToList memberSitesRaw |> List.tryPick` — a list copy of
  every member site of the file so far, per such call. Indexed by offset
  now (`memberSitesAt`, kept by `addMemberSite`). 5.1-5.3 s -> 4.7-4.8 s.
* `Green.tokens` to read ONE token: every typed node recorded its span by
  listing its whole subtree's tokens, and ~90 sites took `|> List.tryHead`
  or the first/last identifier of a full list. `Green.firstTokenWhere` /
  `lastTokenWhere` stop at the first match. ~2-3% each, 4.33-4.38 s total.

What did NOT pay, all measured on cold fpp.base checks: GC configuration
(gen0 size, server GC, concurrent off — all within noise), skipping the
re-pin of still-blocked wanteds (62k fewer type keys, no wall-clock change),
and a merged-list memo in `Classes.bucketed` (~1-2%, inside the noise).

MEASURED AND REVERTED: a per-class validity check plus a merged-candidate
cache for `Classes.bucketed` (the profile showed its re-sort at ~7% of
self time). Cold checks did not move (5.0 vs 4.9-5.1 s); do not re-add it
without a number.

WITHIN-FILE incrementality (re-infer only the edited declaration) was
investigated and is NOT done. `FPP_INC_TIMES=1` shows the split: the
declaration loop is ~93% of a file's inference (gen-trafo: 650 of 700 ms,
end-of-file passes ~40), spread over 270 top-level declarations — the
expensive ones TYPES with members and INSTANCES, interleaved through the
file. Before the loop, inference registers every type, class and instance
of the file keyed by ABSOLUTE OFFSET (predeclaration, instance
registration), and inference keeps ~90 file-wide mutable tables plus one
type-variable graph across declarations. So resuming at the edited
declaration needs either an edit after the file's last type/instance
(almost never, in these files) or inference state that is
position-independent — a redesign of the inference module, not an
increment on it.

### Five defects the inference-state audit found (each reproduced first)

Auditing every piece of Infer's file-wide state for the within-file
incrementality design (/mnt/box/notes/fpp/fpp-intrafile-incremental.md) turned up
defects that had nothing to do with incrementality. Each was reproduced
before it was fixed; two suspected ones did NOT reproduce and were left
alone (a class use appended after the pool drained — class dots resolve
before defaulting, so the late path never adds one; and `tyScope` not being
reset — no observable effect).

* **A class use nothing will ever specialize TRAPPED, silently.** A pending
  use (`Class:member:#<var>`) waits for its binding to be stamped; in
  top-level code nothing is, and WasmLin downgraded the resulting stub to a
  QUIET one (the downgrade exists for unstamped generic templates). `let v =
  Zero` then `v.Size` built clean under `--strict` and died on its first
  statement. Two halves: inference now reports a pending use whose variable
  no binding/member/instance of the file quantifies ("the type here cannot be
  determined ... add a type annotation"), and an INIT's marker stub is never
  quiet — `--strict` catches whatever inference misses.
* **An immutable field written through a receiver typed LATER.** `let setIt
  r = r.X <- 5`: the dot parks, so the `<-` had no owner to check and the
  write went through; F# reports FS0005. A dotted target that is not yet a
  known field is re-checked at the end of the file, once the label rule has
  placed it (only a DATA field records an owner, so a setter never trips it).
* **Per-FILE facts read across files.** `abstractTypes`, `concreteMembers`
  and `staticMemberOwner` were filled for this file only: an abstract class
  constructed from another file was accepted, a class inheriting a `default`
  from another file was told it did not implement the member, and a bare
  overloaded static of another file's `[<AutoOpen>]` type was rejected. The
  first two ride the interface table now (`$abstract:<T>`, `$concrete:<T>`,
  next to `$union:<T>` — keys starting `$` are never interface names to the
  readers that iterate it); the static owner is found through the member
  table's definition key. `crossfile-gate.sh` pins all three.
* **A subtype-bound case violation was reported twice** — two identical
  end-pass loops.
* Dead state removed: `explicitCtorTypes` (write-only), `optionalsAt`.

### The class-instance head index was ONE cache for every workspace

`Classes.bucketed` cached its per-class head index in a module-level
dictionary keyed by class NAME and the global instance generation. Two
workspaces type-checking at once (the test runner does) shared the slot: a
generation bump in either made both rebuild into it, so one could select
from the OTHER's instances, and two threads wrote the dictionary at once —
which is how it surfaced, as "a concurrent update was performed on this
collection" deep in inference, once the incremental tests added enough
churn. The index lives in the `Tables` it indexes now (`HeadIndex`), still
stamped with the generation.

## Editor features: references, quick fixes, semantic tokens, recovery

* `textDocument/references` runs the RENAME search (`OccurrencesAt`), which
  already covers resolver uses and dot-bound member uses (via MemberSites)
  project-wide; unlike rename it also answers for a PRELUDE definition (its
  uses only — the prelude is not a project file).
* `textDocument/codeAction` turns the resolver's "unbound value 'x' — module
  M exports it (so do A, B); open M or write M.x" into two quick fixes per
  module: insert `open M` (after the last top-level `open`, else after the
  `module` header) or qualify the use. The diagnostic text IS the contract
  (`exportingModules`); change one, change the other.
* `textDocument/semanticTokens/full` classifies every bound identifier by
  what it resolves to (module, type, union case, function vs value — by the
  definition's scheme, parameter, field, member), dot-bound members through
  MemberSites and the member table; definitions carry the `declaration`
  modifier.
* `textDocument/foldingRange` comes from the PARSE alone (`FoldingRanges`),
  so it answers before any checking and on a file that does not type: every
  multi-line declaration or bodied expression, runs of `open`, and comments
  read from the TRIVIA (a `//` in a string is not one). Synthesized tokens sit
  past EOF and are skipped, or a range would stretch to the last line. One
  range per start line, the widest — the editor keys a fold by its line.
* RENAME is measured, not assumed: `tooling/rename-gate.sh` renames 30
  targets of every kind — record type and FIELD, union and case, class,
  interface, abstract/default/override/interface-implemented member,
  property, module, function, value, parameter — from the definition and
  from uses, and each renamed program must build and print what the
  original printed. It found four wrong renames, two of them CORRUPTING:
  dot-bound uses were matched by OWNER alone, so renaming `Name` on a class
  rewrote the first four letters of `this.Describe` on the same class. A
  member now renames as a FAMILY (abstract, default, every override and
  interface implementation, across the types joined by bases, implemented
  interfaces and `T.I.m` keys), a dot use only where the token IS the name,
  and a record field through its dot uses and the labels of record literals,
  copy-and-update and patterns (the literal's type is what inference recorded
  at its `{`). A field is not in the member table; its owner is the nearest
  type declared before it.
* RECOVERY: a missing operand at the end of a line (`let two = a +`) made
  `errorUntilRecovery` take the next line's `let` as its first token, and the
  error node swallowed the whole next declaration — its uses reported
  unbound, its hover vanished. Recovery now takes NOTHING when the current
  token starts a declaration on a fresh line at or left of the offside
  column (the same condition its own loop already stops on). A
  `diagnostic quality` test pins four half-typed shapes: one diagnostic each,
  every later declaration intact.

## An incomplete match warns — only when a missing value can be NAMED

FS0025, conservatively: bool, unions (nested case patterns included), lists and
literal matches are decided; a tuple of refutable parts, a list literal, a
type test or an active pattern is UNDECIDED and stays silent. A guarded clause
covers nothing, as in F#. Blamed at the matched expression, like F#. Union case
lists ride the project-wide interface table under `$union:<Type>` — Lower only
looks interfaces up by name, and the table already travels into the prelude
cache and into libraries. Checked against fsc on this compiler's own 65k lines:
fsc reports two FS0025 warnings, and these are exactly those two, same
positions, same example cases. A warning has `Severity = 2` and lives in
`InferResult.Warnings`, never in `Diagnostics` (which rejects).

## The C backend is complete; the shadow stack is the price of PRECISE GC

The collector is precise, always. Conservative stack scanning was suggested
once as a way to close the native/.NET gap and REJECTED (2026-10-02): no
heuristic roots. Performance work stays inside the precise model.


`fpp native -o prog <files>` builds an executable (C + fpprt, runtime objects
cached per collector, `FPP_NATIVE_GC=mmc|semi`). Every helper name the lowering
can call has a C twin — the audit is "grep WasmLin's call sites, check each is
mapped or emitted" and is worth rerunning after adding a hand-written wasm
helper; an unmapped one is a C compile error only for the program that reaches
it, which no gate may. JS interop in a native build is a compile-time error.

Native inline allocation works for BOTH collectors: the table writes ride a
`$atbl` flag (`fpprt_inline_table`) so semi's table-less bump allocator takes
the fast path too. The wasm reactor keeps its mmc-only rule — its code writes
the table unconditionally.

Two measurement traps from this pass: the self-host build links SEMI by default
(and semi is the faster collector for the compiler's own run, 40 s vs mmc's 49);
and a native profile showed `getenv` at 5% that the .NET profile never did —
the env-gated debug flags are read in hot paths, cheap as a .NET dictionary and
a linear scan natively. The C helper caches them.

## A global's root slot must be decided on the SAME type as its storage

A one-field `[<Struct>]` collapses to its field, so `{ Ns : int64 }` (and
fpp.base's `MicroTime`, one `val` field) IS an int64 — which rides a BOX. The
global's storage was chosen from the DECLARED type (not a scalar, so a uniform
word holding the box pointer), while the root-slot test asked the COLLAPSED
type ("int64 is a scalar, no slot"). Two questions about one global answered
from two types: the pointer was invisible to the collector, the box moved at
the first collection, and every constant read garbage — `zero =
13511005040541703`. Correct at 512 MB (no collection), wrong at 16 MB, and the
conformance suites run at 128 MB, so none of them could see it.
`gc/refstruct-gate` now carries the wide one-field globals, poisoned, on a 2 MB
fixed heap under both collectors, and fails without the fix.

## An overloaded method used as a VALUE is chosen within its binding

`xs |> AVal.map Class` over an `[<AutoOpen>]` type's `Class` overloads parks the
access until the argument's type is known — and the end-of-file retry is too
late when a later construct commits against the open type first: `input {
mapped }` picked a `Yield` overload for the still-variable element and the
right `Class` no longer fitted. Parked bare statics are retried when their
binding finishes AND right before a member call's overload is chosen
(`retryBareStatics`), which is where F# has already resolved them. Only the
accesses this route parks are retried early; everything else keeps its order.

## `fpp build -o x.c` is CLow, and NATIVE threads are real

The Core-level C emitter (`CEmit.fs`, 195 KB) is DELETED. `-o x.c` captures
the same LowIR the wasm backend emits (`CaptureProgramLowIR`, word 8) and
prints it with `CLow.fs`; `--strict` now applies to C builds too. The old
emitter could not even run an allocating `Parallel.iter` kernel
(`not emitted: op $conslike`).

The `#if NATIVE` externs — `lock`, `Parallel.iter`/`dispatchPhased`,
`GC.HeapRefs` — had no LowIR arm, so their functions were STUBBED and the
binary segfaulted at the first `lock`. They lower to runtime calls now, and
the pool is the runtime's real one. What the C side owes a worker thread:

* its own SHADOW STACK. `$roots` is one shared table; `$sp` is thread-local,
  and a worker's is the offset from `$roots` that lands in a calloc'd array
  registered as a static root range. Registered from the DISPATCHING thread,
  before any worker runs — `fpprt_add_static_roots` grows an unlocked table.
* the closure rides a slot on the dispatcher's stack and every kernel call
  re-reads it: a collection mid-dispatch moves it.
* the callback-slot freelist is under a lock; the env scratch is per thread.
* the pool has ONE job slot, so a dispatch from inside a kernel runs inline —
  and so does every dispatch under `semi`, which cannot stop a second mutator
  (`fpprt_threads_ok`). Both are the prelude's own sequential schedule.
* loops POLL the safepoint flag, or one spinning worker holds every other
  thread's collection hostage — but ONLY in a module that starts the pool.
  A poll per iteration cost up to 15% on sort/matmul/nbody, and a program
  without the pool has no second mutator to wait for.

Measured on 8 cores: a compute kernel 5.7x; an allocation-heavy one is
collector-bound at the default heap (no gain) and 3.6x at 64 MB.
`tooling/cback/native-par-gate.sh` runs the whole set through the CLI path
under mmc on a 2 MB fixed heap, and under semi inline.

Two more things only the native word showed: the monotonic clock read a WASI
scratch ADDRESS (it has its own C call now), and `a < b` on two `nativeint`s
took the structural walk, which reads `a + 8` as a boxed int64 — wasm reads
low memory and happened to answer, natively it faults.

## Nine library gaps, one suite (`suites/libgaps3.fpp`)

Each built clean and then answered wrong, trapped, or was rejected where F#
accepts. The two worth remembering as SHAPES:

* `select` evaluates BOTH arms. `selectSafe` excluded integer divide and
  missed the float->int truncations (`FToW`/`FToL`), which trap out of range —
  so `if x < lo then c else int64 x` trapped on exactly the value the guard
  was written for. Anything that can trap is not select-safe.
* a record label PARKED on an unknown receiver must not be generalized.
  `fun o -> o.soCalls` resolves only when the file's dots are retried, after
  the enclosing `let` has generalized — so the receiver and everything hanging
  off it (a `sumBy`'s result and its Zero) were quantified, freshened per use,
  and defaulted to obj. `generalizeBinding` now pins those variables to the
  binding's level. Resolving the label EAGERLY instead was tried and broke the
  dogfooding gates: this checker does not know every type F# does (the LSP
  server's protocol types, other files under the empty prelude), so "only one
  record declares it" is not evidence of which type the receiver is.

The rest: a stamped clone's generic `float v` takes its source kind from the
binder (`stampedConvKind`); a companion module's export beats the same-named
type for `N.second.Value`; `inherit B(x)` chooses among B's constructors by
argument type (recorded in `ctorSites`, Lower calls that one); an abstract
signature's labels are its parameter names; a bare overloaded static of an
`[<AutoOpen>]` type is selected like `Type.Member`; and a type in scope that
declares the member shadows a same-named module's path.

## A diagnostic names the sub-expression that is wrong

`let x : int = "s"` used to be reported at `x`, which is correct as written —
the string is the problem. Every position now blames the offending
sub-expression, and the column matches F#'s on all fourteen shapes checked
(annotation, argument, record field, list/array/tuple element, if branch,
match arm, return, assignment, range bound, while condition, unbound value,
unknown member).

Two things make it work, and both are easy to undo by accident:

* an offset captured BEFORE the arms that shadow it. In the binary-operator
  branch `r` is rebound to a result TYPE, so `nodeOff op.Offset r` inside
  those arms does not compile — `lOff`/`rOff` are taken where the operand
  nodes are still in scope.
* CASCADE SUPPRESSION. A tuple element reports at the element, and then the
  ascription would report the whole tuple as well: two errors for one
  mistake, the vaguer one first because diagnostics sort by offset. The
  ascription checks whether the body already added a diagnostic and, if so,
  ties the types without reporting.

Not everything should blame an operand. `1 + "s"` reports `no instance
Add<int, string>` AT THE OPERATOR, where F# blames the right operand — the
failure really is that the operator has no instance for that pair, and
naming one operand would misdescribe it.

## Each boxed scalar has its OWN class id

`box true :? int` was true, `box true :?> int` handed back 1, and — the part
that mattered — `1 :> obj` compared EQUAL to `true :> obj`, because every
32-bit scalar shared one class id. The id is `CID_BOX_BASE + kind` now, one
per scalar type, and the payload stays a single word at HDR.

Two attempts failed first, and both are worth not repeating:

* storing the kind as a SECOND word in the box. It works, but it moves the
  payload to HDR+4, and the hash of a boxed value then covers the kind too —
  so `hash (box true)` stopped matching F#. A separate id per type keeps the
  object one word and the hash the payload's.
* writing the literal-suffix decoder with `System.Char.IsDigit` and
  `ToLowerInvariant`. This file is compiler SOURCE: both stubbed, and stage-1
  trapped the moment anything boxed a literal. Bisecting blamed the type test
  three times before the real cause showed — when a backend change breaks the
  self-host but not the .NET build, suspect the SUBSET before the logic.

The kind comes from `rawScalarNameOfExpr`, which mirrors `refKindOfExpr`'s
RKRaw paths so a box always knows what it holds — including the literal
suffix, since `3uy` is a byte and boxing it as an int made `box 3uy :? byte`
false.

## A boxed 32-bit scalar is a real object

`box 1` and `1 :> obj` allocate a box with its own class-id header (CID_BOXW),
exactly as float, int64 and string are boxed. Before, an `obj` holding an int
WAS the raw int, and the scalar type test read its low bit as a tag that the
raw-i32 arc had removed — so `box n :? int` answered true only for ODD n,
`:?>` trapped on the rest, and a large or negative value was dereferenced as
a pointer. `box true` and `box 'a'` passed by accident: 1 and 97 are odd.

Four places have to agree, and a name in one list but not another is a value
that tests true and then unboxes as a pointer: `lowTypeTest`, the `:?>`
unwrap, the `:? t as v` binder (test FIRST, then bind the payload — unboxing
a non-box reads rubbish), and `coerceToParams` at a call. `boxedScalarName`
is the single list.

Restrict every one of these to `obj`. A blanket "the target is not a raw
scalar" test boxed float16, which IS a raw word but is not in
`rawScalarName` — three float16 unit tests caught it.

The C backend TAGS its scalars, so there `$box`/`$unbox` are the identity.
That is why the coercion is a Core PRIM rather than something the middle end
resolves: it says "coerce to obj" and each backend answers in its own model.

## An inline struct field's LEAVES travel together

A record's `[<Struct>]` field is laid out inline — its leaves occupy their own
bytes inside the record, which is what makes `s.Turn.X` one load. Every path
that MOVES such a field has to move the leaves, and copy-update moved one
uniform word instead: `{ s with Turn = v }` stored a pointer over the first
four bytes of an inline value and left the rest as it found it, so the
assigned field came back as a bit pattern and every OTHER struct field of the
record read zero. Nothing was reported, because nothing was missing — the
wrong bytes were written. It shipped a broken demo (a camera controller whose
state was wiped on every update while its Enabled flag stayed true).

A leaf need not be a scalar. `{ Name : string; Key : int }` contributes a
POINTER at its offset, and the paths that moved leaves asked for the leaf's
scalar storage type and UNWRAPPED the answer — so a struct holding a string
or an option crashed the compiler outright (`optGet: None`, naming a load).
`podLeafTy` is the single answer now: a scalar rides its own width, anything
else is one uniform word the pod builder roots across its allocation.

`suites/structcopyupd.fpp` and `suites/structrefleaf.fpp` pin both, under the
semi shakeout collector as well.

## ToString answers for every object, and it is vtable SLOT 3

`x.ToString ()` on a receiver whose static type declares none — an INTERFACE,
typically — had nothing to resolve to: it type-checked, reached the backend
unlowered, and TRAPPED when the line ran, with nothing said even under
`--strict`. It is a universal object member now (beside GetHashCode and
Equals) and it is DYNAMIC: slot 3 of the class' vtable row, the same dispatch
`$cmpv` uses for Equals and CompareTo, reached through `$strv`. So the
override runs whatever the receiver's static type is.

Adding the slot means four places have to agree — `identitySlots`,
`trioNames`, the `slot < 4` arity rule and `fillIdentity` — and a row is only
ever filled with an arity-2 member, because the runtime call passes
`(self, 0)`.

The other half of the same bug: `string x` on a GENERIC class ignored its
override. The member index is keyed by the DECLARED name and a use site
records the INSTANTIATION (`Box$<int>`), so the lookup missed and the call
fell through to a Show instance that does not exist.

## A vtable row is filled by its own class, or not at all

There WAS a fallback: a row whose implementation had no emitted function
borrowed the BASE's, when the witness widths agreed — 836 rows of it in
fpp.dom's build. It is gone, and the row keeps its width-matched trap.

The measurement that settled it is worth keeping. `FPP_NO_DCE=1` (Workspace,
skips `deadCodeEliminate`) rebuilds the same program with every definition
alive: every row fills, MISS and TEMPLATE both zero. So nothing was missing
from monomorphization — dead-code elimination had dropped functions the rows
name, and it only drops what nothing can reach: a class' vtable members are
parked on its CONSTRUCTOR and woken when the construction turns out to be
reachable. A row with no function is therefore a class this program never
builds, and a borrowed row is a guess — if the missing function is an
OVERRIDE, the base's body answers where the derived one should, which is a
wrong answer rather than a trap.

The other fallback-shaped thing, a filler whose hidden witness count differs
from its slot's k, now WARNS only when some `EIfaceCall` in the program names
that (interface, member) pair. The slot table has a column for every declared
member, so most such rows are unreachable by construction — 13 in fpp.dom, 18
in fpp.rendering, none of them dispatched.

RESTRICTING THE TABLE ITSELF WAS MEASURED AND REJECTED. Giving a column only
to dispatched pairs makes the module 32% smaller (7.24 MB -> 4.94 MB on
fpp.dom's CE build, top slot 1450 -> 119) and it costs the WITNESSES: members
move off the slot-witness ABI onto the ordinary one, and the uniform witness
fallbacks went 54 -> 133 while the witness arguments went 6995 -> 13857.
Do not re-try it without that number in hand. Two more facts from the
attempt: INTERFACE members must keep their columns whatever the Core says —
the enumerator route synthesizes `GetEnumerator`/`MoveNext`/`Current`
dispatches during lowering, after the table is fixed, and filtering them
trapped `tuples`/`equality`/`comparison` with "undefined element" at module
init — and a dispatch naming a pair with no slot is now a LOUD stub, because
the miss used to answer slot 0, which is `Equals`.

## An array behind a SEQ hands out its elements through ONE helper

`for x in (arr : seq<_>)`, every `Seq.*` function and any `seq<'a>` parameter
reach an array through the built-in array iterator, and its `Current`
(`$literCur`) read one uniform word at `4 * index`. That is an array of
REFERENCES and nothing else. Every PACKED array went wrong the moment it was
seen as a seq: a float or float32 array trapped (1.0f's bits read as a pointer,
`0x3f800004`), an int64 array answered 0, a byte array four neighbours glued
together, a `[<Struct>]` record array its first field as an object — or zeros,
in fpp.dom's renderer, with nothing reported. A direct `for x in arr` was
always right, which is what hid it: it is compiled knowing the element type.

The array is the only thing that knows its layout — the iterator is reached
from UNSPECIALIZED code too (`List.ofSeq` of a byte array: byte never stamps),
where the call names a type variable, so fixing the call site fixed half.
`$literPacked` has one arm per packed array type id (`packedIterArms`): a
64-bit scalar gets `lowBox64`'s box, a narrow int its extension, a struct a
fresh object of its type with the element's bytes copied in, the iterator
rooted across the allocation. It is declared and emitted AFTER every body,
because body lowering keeps discovering array types (a helper emitted with the
other runtime bodies saw 161 of 221 tids and none of the packed ones), and
BEFORE `$fpreg_all`, which must register the box and object tids it adds.
`suites/seqpackedarrays.fpp` pins every kind against fsi.

The NATIVE twin (`fpp_wliter_cur`, CLow) read packed scalars at their real
width but returned a float's or int64's raw BITS where the caller expects a
box, and had no struct case at all — `for x in (a : seq<float>)` segfaulted.
Nothing covered it until the suite above reached `native-sweep`. Both backends
now read ONE table (`packedIterTable`, carried to C as `MPackedArrs`): the wasm
arms are generated from it, and `fpp_wliter_packed_` switches on the same rows.

The OTHER bug from the same report: a class implementing IEnumerable<int>
passed to an overloaded CONSTRUCTOR taking `seq<int>` — "no constructor
accepts these arguments", while the same overloads as a static method chose
right. The constructor fit test widened a class to a base only when both had
the same number of type arguments; it asks `declaredAncestor` first now, as
member selection does (`suites/ctorseqwiden.fpp`).

## A shape whose SIZE is per-object cannot ride a fixed-word descriptor

`$eqv`/`$cmpv`/`$hashv` walk a value by a descriptor word: low 10 bits the
field count, the rest a ref bitmask. An ARRAY has no field count — its length
is per-object — so it gets a sentinel (`nwords = 0x3FF`) and the three
functions answer by identity, which is what arrays do here (DIVERGENCES.md).

Only the PACKED SCALAR array had that sentinel. A ref array and a POD array
fell through to the walk with `nwords = 0`, the loop ran zero iterations, and
`$eqv` returned its "all fields matched" answer: ANY TWO DISTINCT REF ARRAYS
COMPARED EQUAL. It stayed hidden because the DIRECT spelling never goes that
way — `=` on a known array type compares references inline. Only the generic
route reaches `$eqv`, and the generic route is where a uniform witness lives:
an object expression implementing a generic interface, which is exactly what
an `IEqualityComparer` provider is. So `DefaultEquality.equals` answered true
for a one-element array against a two-element one, `cval`'s setter concluded
nothing had changed, and an adaptive update silently never happened.

The lesson is the hiding place, not the arithmetic: when two routes to the
same operation can disagree, test the GENERIC one too. `tests/tooling/arrayeq-gate.sh`
does, for every element kind, and it is a gate rather than a conformance suite
because F# compares arrays structurally — fsi answers the opposite by design.

## A discriminator that FILTERS must not also VOTE

An overload set is parked while it is blind — the demand's domain is still a
variable and the candidates cannot be told apart without it. Arity is real
information there (the demand carries a syntactic argument count), and the
tempting move is to fold it in as one more distinguishing feature: if the
arities differ, the set is not blind.

That is wrong, and one overload proves it. Adding `Yield(IMeta * Node)` beside
`Yield(Attribute)` and `Yield(Node)` made the arities differ, so the set looked
sighted and resolved eagerly — and the ordinary one-argument `Sg.Uniform 1`
clashed exactly as it had before the fix. An INAPPLICABLE candidate must never
be able to make a blind set look sighted. Arity filters first: drop what cannot
take the written number of arguments, then ask whether what remains is blind.
If the filter leaves one candidate, the count already chose.

The same shape appears in `a.[*]`. It was recognized as "the only OPERATOR
token between the brackets is `*`" — true of `a.[2*i]` as well, whose operands
are not operators and so were never looked at. The index typed as the whole
ARRAY, and `data.[2*i] <- 1.0f` was rejected with "array<float32> vs float32"
because the assignment target had become `data`. A star slice has NO OPERANDS;
that is the property, and `IndexTokens.isStarSlice` is the single definition
both Infer and Lower read — they each had their own copy, and a disagreement
there types an expression as one thing and lowers it as another.

## Count what RUNS, not what was emitted — and a lambda keeps its stamp

`FPP_WITSTRICT` counts uniform-witness fallbacks the emitter WROTE.
`FPP_WITTRAP=1` makes each site announce itself WHEN IT EXECUTES, and the two
answer different questions. On the adaptive port the static census said 64
sites, of which the 14 `call-nochannel` ones looked like the headline; the
runtime census says 2662 executions, of which `call-nochannel` is 8 and
**2503 were `stamparg` inside lifted lambdas** — a category the static count
barely showed. The `hash` and `ofSeq` sites that the static census made look
important are canonical vtable rows that are NEVER ENTERED. Reading the
emitted count as if it were the executed count is how "45 uniform witnesses"
got filed as a defect it was not; run the trap before believing a census.

The 2503 were a real loss and are gone. Lambdas are DISCOVERED in one pass and
EMITTED in another, from `st.Lams` alone, so by emission the enclosing clone's
context is gone — and `curStampArgs` was simply cleared. But a lambda lifted
out of `HashSet$int`'s body is emitted only for that clone, so its class type
arguments are as concrete there as anywhere, and they are spelled in the
clone's own name. Clearing them sent every generic object CONSTRUCTED inside a
lambda through `stampWitness`' None arm to the uniform witness, which is
`FK_TAGGED`: the collector then scans every even word of an object whose
layout was known exactly. `st.LamStamp` snapshots the arguments at discovery,
where the owning declaration is still in hand. One parse (`stampArgsOfName`)
serves both readers so they cannot drift.

What still falls back on that corpus is 156 executions, and each is a place
where the information genuinely is not there: 107 are a NULL receiver
(measured — every one is exactly 0, and a value that is not there has neither
a witness to recover nor an object to trace), 8 are canonical generic globals
(`HashSetDelta.monoid`, `HashSet.empty`), and the rest are captures whose
static type never reached the construction.

## A vtable row is only as wide as its slot

A row of 0 is table index 0 — `$novt`, which takes TWO arguments. A slot that
passes witnesses is entered through a call_indirect of its own type, so an
empty row failed the TYPE CHECK before reaching the trap and the engine said
"indirect call type mismatch" with nothing to name. Every row now starts as
the trap of its slot's width (`$novt`/`$novt3`/`$novt4`), which turns that
into a named frame — and it is how fpp.dom's adaptive-attribute trap was
finally located (`tests/known-issues/canonical-class-vtable-row.fpp`).

Two more rules came out of the same hunt. A STAMPED class whose own stamp was
never made falls back to its base's TEMPLATE when the widths agree (893 rows
in that program). And a filler whose hidden witness count differs from its
slot's `k` is recorded as a quiet stub rather than installed: it could only be
entered at the wrong arity. Quiet, not `--strict`-fatal — most such rows are
never dispatched, and rejecting them would reject working programs.

## Never ship a silently wrong answer

Documentation is for MISSING things. A construct this compiler accepts and
then answers incorrectly is not a known issue to write down — it is a defect
to FIX, or a construct to REJECT with a diagnostic. `tests/known-issues/`
may hold the first kind and never the second.

Three went out under that rule the day it was written:

* `decimal`. The `m` suffix was accepted and computed in binary, so
  `0.1m + 0.2m` answered 0.30000000000000004. There is no base-ten type
  here, so the suffix is a compile error now.
* units of measure. `[<Measure>]` declared an ordinary empty type and the
  `<m>` on a literal was PARSED AND DISCARDED — no part of the compiler
  ever knew the word — so `1.0<m> + 2.0<s>` answered 3 where F# rejects it,
  and `5.0<zzz>` was fine with zzz declared nowhere. Both halves are errors
  now, at the attribute and at the literal.
* integer `/` and `%` by zero. wasm's `div_s` TRAPS, and a trap is not
  catchable, so `try 1/0 with _ -> ...` ran its handler in F# and killed the
  program here. Guarded and raised now, like a bounds failure, so the same
  `with` sees it. A non-zero literal divisor skips the guard.

A fourth, and it is the same shape one level down: a pattern that BINDS but
does not TEST. `struct (a, b)` is by-value, so a match clause holding one
cannot lower to a `PTuple` (that reads field i at `HDR + 4*i` off a heap
object). What it did instead was bind the whole value to a temp — a pattern
that matches ANYTHING — and read the elements out into the binders. Exactly
right for `| struct (a, b) ->`, and silently wrong for every clause whose
elements are not all binders: `match struct (7, "b") with struct (0, s)` took
the FIRST arm. The refutable elements are a GUARD now (`structElemGuard`),
which is exact rather than approximate — a clause whose guard fails falls
through to the next clause, which is what a refutable element means. Each
test is a match returning a bool, so a literal, a nullary union case and a
nested pattern all work, and the binders inside them still reach the body.

That one hid behind its own working case for a long time, which is the lesson:
the all-binder form is the one everybody writes, it was correct, and the
broken form differs only by a literal. `tests/conformance/suites/structtuplepat.fpp`
pins both, in both clause orders, and the fsi oracle agrees on all 22.
(`fixDeep` also had to learn `ConsPat`/`ListPat`: a struct tuple under a list
shape reached `lowerPat`, which has no struct-tuple case at all, so no binder
was recorded and `| struct (n, m) :: t ->` trapped as an unresolved variable.)

The shape to watch for is syntax that PARSES and is then ignored. It reads
as support, and the wrong answer arrives with no diagnostic anywhere. When
adding a feature, prefer rejecting the surface you have not implemented over
accepting it and doing something approximate.

F++ is a compiler that compiles itself. That single fact sets almost every
rule below: a change that looks fine and passes the unit tests can still be
wrong, because the compiler has to be able to build *its own source* and get
the same bytes twice.

## The gates

Run all three before claiming anything works. They take about twelve minutes
together, and they have each caught things review did not.

```bash
dotnet build -c Release                      # ~30 s
dotnet run  -c Release --project tests/Fpp.Tests      # ~11 min, 714 tests
tests/conformance/run.sh                              # 120 suites, fsi oracle
dotnet fsi  tests/bootstrap/fixpoint.fsx              # ~2 min, corpus
dotnet fsi  tests/bootstrap/fixpoint.fsx self         # ~7 min, THE gate
./tests/run-gates.sh --full                           # ~18 min, all 44, parallel
tests/tooling/perf/regress.sh --timing                # perf, on a QUIET box
```

There is ONE backend: wasm-linear over the fpprt/Whippet reactor (the C
backend shares its middle end). The wasm-GC backend — `BinDriver.fs`, the
`--wasmgc` flag, and the source maps that only it could emit — was deleted
once every gate ran on the linear one. `fixpoint.fsx` still accepts the
`linear` argument and ignores it.

`fixpoint.fsx self` is the real one: the compiler compiles its own sources,
and stage-1's output must equal stage-0's **byte for byte**. It has caught
bugs the unit suite missed — a `List.init` that counted down, an equality that
compared tree shape instead of contents. If you change the backend and only
the unit tests pass, you have not tested your change.

**A `let rec ... and` group inside `lower` miscompiled under SELF-HOST**
while the .NET build and every unit test passed. It looked for a long time
like the group's SHAPE — its size, its position among the surrounding
`let`s — and it was not. The cause was a FORWARD reference: the first
binding of a group calling a later one got a throwaway type variable, so
`(payload k).IsSome` written above `and payload ... : int option` never
learned its receiver was an option. The member stayed unresolved, Lower
emitted a bare field, and the backend answered `unreachable` — silent under
every diagnostic, `--strict` included. Fixed in Infer (`forwardVars`), and
`tests/conformance/suites/letrecand.fpp` covers the shapes.

The lesson that outlives it: a program that compiles clean and traps is an
inference gap reaching emission, not a backend bug. Dump the Core
(`FPP_CORE_DUMP=1`) and look for an access that did not lower — a `.M` still
sitting in the tree is a member the type never resolved.

Three details that will bite:

* **The prelude is an embedded resource.** Editing `stdlib/prelude.fpp` does
  nothing until you rebuild. A "green" run against a stale prelude is the
  oldest trap here — and a FAILED build leaves the old binary in place, so
  `dotnet run --no-build` afterwards happily runs the previous prelude. Read
  the build's error count, do not just pipe it to `grep -c`.
* **F# builds SIGSEGV (exit 139) under the sandbox.** Run with sandboxing
  disabled.
* **The dogfooding gate infers every `*.fs` in the repo with an empty
  prelude** and demands zero diagnostics. So compiler source has to be
  F++-inferable with NOTHING resolved — no prelude, no union cases. That is
  harsh on purpose: it is how a false positive in inference gets caught. It
  found the pattern-binder bug below.

## A synthetic local must not live in the source's PATH

Lower mints helper bindings at `<a node's offset> + <a bias>` in the file being
lowered, and the biases are small — 1000, 50000, 600000, 670000. The backend
keys its function table by `path:offset`. So in a source LONGER than the bias
the synthetic local lands on a real top-level function and is taken for one.

The interface eta parameter `_eta0` at offset 223,642 met `YieldFrom` at
893,642 in the 917 KB adaptive port. It was eta-expanded to that function's
arity, and the closure that came out read a FREE variable as its second
argument — so `cmp.Compare(key, n.Key)` answered on garbage and MapExt built a
tree that was not ordered. `containsKey` on the largest key was false at every
size, six of a hundred adaptive tests failed, and there was no diagnostic
anywhere.

Everything about it misleads. It is invisible below the bias, so no small
repro reproduces it — the same code in a 40-line file is correct. ANY edit
near the site moves every later offset and the collision disappears, which
makes a `printfn` probe "fix" the bug and reads exactly like a memory or GC
fault. It is not one: `FPP_GC_LOG` shows no collection, and the heap size
changes nothing. And the C backend is correct, because this eta-expansion is
the wasm backend's own.

They all live in `synPath` now, which is no file's path, so the collision
cannot happen at any size. If you add a synthetic binding, put it there —
never in `path`.

The tool that cracked it was `FPP_LAM_DUMP=$blamN`, which printed a lifted
lambda whose body was `(λ$e47. (_eta0 $e46 $e47))` — an inner lambda, with
`$e46` free. When a closure's dump names a variable nothing binds, look for
who else owns its key.

## The let-pattern classification lives in TWO files

Whether `let <pat> = e` is a simple binding or a DESTRUCTURE is decided by a
list of pattern kinds — and that list exists twice, once in Infer and once in
Lower. `ArrayPat` was in neither, so `let [| a; b |] = arr` typed as a simple
binding (a := the whole array) while lowering destructured it. The two
disagreed, and the symptom depended on the arity: one element gave a wrong
VALUE, two gave a type error at the next USE, nowhere near the binding.

Fixing one side alone is worse than fixing neither — that is the state where
inference and emission disagree. The comment above each list names the shapes
it covers; keep them identical.

## A qualified case pattern was a WILDCARD

`match c with Colour.Red -> .. | Colour.Green -> ..` took the FIRST arm for
every value. The type-qualified lookup in `recordQualifiedCase` was gated on
`idents.Length > 2` — written for `Inner.Colour.Green`, it never saw the
two-segment `Colour.Green`, where the type IS the whole prefix. Nothing was
recorded, so lowering found neither a binder nor a case and emitted `PWild`:
an irrefutable pattern. Every value took the first clause, silently.

The unknown-case diagnostic had the same hole — it covered the BARE
uppercase name only, so `Colour.Purple` on a type with no such case was
accepted and swallowed everything. It now reports through the same `missing`
channel whenever the prefix names a type that declares cases.

Worth generalising: this file's "Qualification, and the first-identifier
trap" section is about the same family, and the pattern side had been missed.
When a lookup for a dotted name is guarded by a SEGMENT COUNT, check the
smallest case — two segments is the common one, and it is the one an
arity-style guard tends to exclude.

## null is not the empty string, and the compare knew it was

String `=` lowers to `$str_cmp` (`ShStr` in structEqW), and both it and
`$streq` — which string PATTERNS compile to — began by loading the length
word from `ptr + 4`. For a null pointer that reads address 4, where a 0
happens to sit, so a null matched the EMPTY string: `("" = null)` answered
true and a null fell into a `| "" ->` clause. Both now test for null before
any load, and order null below the empty string the way .NET does.

`$eqv`, the generic structural walker, had it right all along — "a tagged
scalar, a null, or anything not addressable is equal only to itself". Only
the string-specialized paths skipped the check. When a specialization and a
general walker disagree, the specialization is usually the one that forgot
something.

`Unchecked.defaultof<string>` was a related miss: the `defaultof` token keys
`memberSites`, but there the entry is the TARGET type, not an owner — so the
string-member router turned it into a `$str.defaultof` primitive that does
not exist. Its own branch already answered null correctly; it just never ran.

And `isNull` used as a VALUE (`List.filter isNull`) hit the trap CLAUDE.md
already describes for `string`/`int`: emitted at its APPLICATION, so a bare
name reached the backend as an unknown and trapped. It eta-expands now, in
both Infer and Lower — the same two lists that note warns about.

## The seq widening compares NAMES, so check the arguments

`isSupertypeOf` answers on constructor names alone: `list` widens to `seq`
whatever the element types are. `unifyArg` then unified the arguments only
when they already fit, and DROPPED the mismatch otherwise — so
`String.concat "," [ 1; 2; 3 ]` type-checked and rendered three EMPTY
strings where F# rejects the call.

The mismatch is now a diagnostic, but only for the built-in container
widenings (`list`/`array`/`seq` into `seq`), where the element passes
straight through and so MUST pair. Two things it must NOT catch, both found
by the gates rather than by reasoning:

* a class widening to an interface — the `IOpReader` shape, where the class'
  own parameter is the ELEMENT and the interface's is the DELTA. They cannot
  pair, and the declared instantiation carries the real mapping.
* a NESTED widening — `array<array<string>>` reaching `seq<seq<'a>>` needs
  the inner array to widen too, which plain unification refuses. That case
  now recurses through `unifyArg` instead of erroring.

Report it directly with `vecAdd diags`, not by unifying the two whole types:
that path re-enters the same name-based widening and succeeds, so it says
nothing.

## A chosen constructor may live in ANOTHER file

Inference picks a constructor project-wide and records the WINNER'S OFFSET
(`ctorSites`). Lower resolved that offset through `defsAt`, which covers only
the file being lowered — so a prelude class' secondary constructor resolved
to nothing and the call quietly fell back to the primary. `ResizeArray<int>
([1;2;3])` type-checked, ran, and answered an EMPTY list: the argument was
simply dropped, with no diagnostic and no trap.

`foreignCtors` (Lower) indexes the project-wide member table by the `new`
keyword's offset — Resolve already keys an explicit constructor as
`Owner.new@<offset>` — and the lookup falls back to it.

The shape to remember: an OFFSET is only meaningful together with its file.
Any table keyed by a bare offset and consulted from another file's lowering
has this bug latent in it. The tell here was that the same class worked
verbatim in user code and failed in the prelude — when that happens, suspect
a cross-file table before suspecting the feature.

`new (args) as x = <delegate> then <body>` is what exposed it. That form now
DESUGARS in the parser to `new (args) = let x = <delegate> in (<body>; x)`,
which every later stage already handled — Resolve binds the let, Infer types
x from the delegate, Lower emits an `ELet`. Nothing downstream knows the form
existed. Parser-level desugaring is the cheap route for a construct that is
only sugar; the synthesized tree follows `apChain`'s conventions, including
`<bigconstant> + realOffset` for synthetic tokens, and the binder's
DEFINITION keeps the real token so hovers still point at the source.

## `inline` is real: the body is copied to every call site

`let inline` and `member inline` were parsed and DISCARDED — the exact
"parses and is then ignored" shape this file forbids. The marker now rides
a `DExport (v, "$inline")` beside the function's `DLet` (the `$jsimport`
precedent: no new IR case, and the package serializer carries it for free),
and `Optimize.inlineCalls` honors it: an inline-marked candidate bypasses
the SIZE threshold and the caller's growth budget, because the writer asked
for the copy. SRTP is deliberately out of scope — copy-to-call-site is the
half of the keyword that exists here.

What it does NOT bypass: the soundness guards. A body that crosses an obj
boundary, binds a type variable, is a stamped clone, or names itself is
wrong to copy no matter what the writer asked. Two spellings are rejected
outright because the keyword could only be a silent no-op: `let rec inline`
(the body would be copied into itself) and `abstract inline` (no known body
to copy).

Three consumers had to learn the marker is a NOTE, not an export: Link's
DCE roots (pinning it kept every fully-inlined body alive), the uncurry
shim's pin set, and WasmLin's export section. DCE also drops the marker
when its function dies, so no pass meets a DExport naming nothing.
`suites/inlinefn.fpp` pins the semantics; `FPP_INLINE_DBG=1` shows the
sites.

## byref-as-stack-offset is COMPLETE: every payload, and the two bugs

The final slice added "#r" — ANY reference or generic payload, one uniform
word. The slot lives on the SCANNED shadow stack (`$roots + $sp`), so the
collector traces it and REWRITES it when the pointee moves: this is the
fpprt_frame_pod idea one level up, and it is what makes a byref of a
ref-holding struct (a heap object here) sound on the stack. Better: a
mutable REF local is SLOTTED already — its value lives in a persistent root
slot kept current by every write-through — so `&refLocal` passes the
local's OWN slot address, no spill, no reload, and the aliasing is exact.

FORWARDING ships too: eligibility is a FIXPOINT (start from every
byref-payload param, drop what fails under the current set, repeat), so
`deep -> incTwice -> bump` rides one offset end to end — a forwarded param
is already a cell, a view or an offset, all of which the receiver
dispatches on, so forwarding needs no spill. Forwarded payloads are
VERIFIED equal (a mismatch would be silent memory corruption; the receiver
is demoted on conflict). Two hard-won keys: `BrParamPay` is keyed PER
FUNCTION because stamped clones share param VarIds — one flat dict let a
canonical clone's "#r" overwrite its float sibling's "#f64"; and the
tagged offset is unambiguous because byref params never otherwise receive
odd words.

TUPLED callees are covered: the byref is a PATTERN BINDER
(`λ_arg. match _arg with (b, p) -> ...`) and the caller passes a literal
tuple the backend spreads — the prepass recognizes the destructure lambda,
keys entries by ELEMENT index, and rewrites eligible elements inside the
ETuple argument. Tuple-FORWARDING (a binder passed on inside another
tuple literal) stays conservative: the body walk sees the bare binder
inside the ETuple and declines eligibility. Non-inlined tupled struct
byref: 135 ms / 31 B-per-call -> 55 ms / 0 B (inlined stays 9 ms).

The two bugs the finishing pass found, both the silent kind:

* **the statement-position dispatch.** `coreToLowS` has its own EIf arm,
  so a write dispatch followed by ANY statement bypassed the expression
  path's interception and lowered the ORIGINAL cell code — which, against
  a tagged offset, stored through an odd address into nowhere. The write
  VANISHED; a write in final-expression position worked. Every callee
  until then happened to end with its write, so gates were green. The
  statement path now delegates the marked shapes to the expression path.
  When an interception lives in one lowering path, audit the OTHER paths
  that can meet the same Core shape.
* **the stale alias on the else path.** A byref param is ROOTED: its reads
  go through a shadow-stack slot the collector updates, while its raw
  register goes stale across safepoints. The interception's alias copied
  the REGISTER, so the cell/view arm could store into a moved-from cell —
  e.g. when the write's own rhs allocated. The alias now registers as
  Slotted at the SAME address, and the tagged test reads through
  `brParamVal`. Pinned by a churn-through-array-element case in the
  byrefs suite under the semi shakeout.

## byref-as-stack-offset: the noalloc promise for byref calls

`&local` to a non-escaping callee involves no GC object at all now: the
caller spills the local's register to an `$ssp` scratch slot around the
call, passes the slot's address TAGGED AS A SCALAR — odd, so the collector
neither traces nor moves it, which is the whole GC story in one move — and
the callee's dispatch has a third arm doing raw loads and stores at the
untagged address. `noalloc-gate` asserts EXACTLY 0 bytes across a 1M-
iteration two-byref-call loop, beside the struct shapes.

`brOffPrepass` (WasmLin, Core level, BEFORE `cellScan` — dropping the view
before the scan is what keeps the local out of a cell) does both halves:

* a CALLEE param is eligible when its scheme is `ByRefCell` of an
  int-family payload and its every use is one of the two dispatch shapes
  Lower emits (`brReadShape`/`brWriteShape`). Anything else — stored,
  captured, returned, forwarded — keeps the heap paths, which stay sound
  for escapes.
* a CALLER'S hoisted view over an UNCAPTURED local converts when every use
  is a direct argument at an eligible position of a different function.
  The view binding is dropped entirely; each converted argument becomes a
  `$broff:` marker the backend lowers to reserve+spill+tagged-address,
  with the reload and `$ssp` release riding `ctx.BrPost` to run after the
  call (drained by the known-call arm, scoped so nested calls drain their
  own).

Traps met and designed around, worth keeping:

* the ELSE arm of the callee dispatch must re-lower the ORIGINAL shape —
  recursing on the same node re-fires the interception arm forever. The
  param is ALIASED to a fresh register first; the alias's key carries no
  `BrParamPay` entry, so the arm cannot match it.
* a view used under a NESTED LAMBDA would become a capture of the local
  after substitution — the exact cell-ification the rewrite exists to
  avoid. Rejected by checking the view var itself against every `ELam`.
* self-tail calls never return, so there is no frame to reload into — the
  prepass skips calls where the callee is the enclosing function.
* stamped clones SHARE param VarIds, so a key marked for one clone is seen
  in siblings — harmless: their tagged test is false for every cell and
  view (even words), so the raw arm is dead code there, never wrong code.

Payloads: the int family ("#w" — the slot holds the uniform word, both
arms agree with no conversion), the wide scalars ("#f64"/"#i64"/"#f32" —
the read JOINS ON A TYPED REGISTER with one flatBox after the LDo; box-elim
pushes through LDo, so an arithmetic consumer cancels it and the read
allocates nothing — joining on the word register instead re-boxes inside
the branch, where the peephole cannot see the pair), and BLITTABLE STRUCTS
(field chains are one typed load at the leaf's offset — `brFieldSpine`
joins the dotted path structAbiOf names leaves in; the write scatters via
lowStructBind, which peels the lets a computed literal arrives wrapped in;
a bare whole-struct read materialises, as .NET boxes a struct entering a
uniform context). Ref-holding structs next: they ride the runtime's
existing POD-frame root mechanism (`fpprt_frame_pod` — the C backend
already registers stack structs with `refoffs`-guided tracing).

THE INLINED CALLEE IS THE OTHER HALF, and it was found by measuring, not
predicted: with the callee inlined there is no call, so the offset
machinery never fires — the dispatch shapes operate on the view var IN THE
CALLER, and every Get materialised the payload (31 B per access on a V3).
Dispatch on a KNOWN view beta-reduces: the view IS `{Get=λ.tv; Set=λv.tv<-v}`,
so the read is `tv` and the write is an assignment. Three traps inside
that one fix, each costing a debugging round:

* the inliner binds the parameter as an ALIAS (`let b = _brl1`), so the
  reduction must follow the alias CLOSURE, not just the view var;
* the dead alias-lets must then be dropped, or they keep the view alive;
* a view whose every use REDUCED (total = 0) must still be DROPPED — a
  `total > 0` guard kept it, its lambdas kept capturing the local, and
  cellScan put the local in a heap cell after all: same 31 B, two layers
  further down.

Measured end to end (5M-iteration V3 extend loop, tupled callee):
135 ms / 31 B-per-call -> **9 ms / 0 B** — identical to writing the
mutation by hand. Non-inlined curried calls: 0 B via the slot path. The
int loop: 405 -> 118 ms, 0 B (plain-call floor 56 ms). `noalloc-gate`
pins both int and struct byref loops at EXACTLY zero. Both fixpoints
byte-exact with the pass converting sites inside the compiler itself.
`FPP_BROFF_DBG=1` prints each rewritten body.

## Why byrefs are not on the shadow stack, and what `&x` costs

The question is fair — the by-value struct ABI lives on the raw `$ssp`
stack, why not byrefs? Three reasons, each structural:

* **`$ssp` is unscanned and the collector MOVES.** The struct ABI is legal
  there because `structAbiOf` is all-scalar BY CONSTRUCTION and the slots
  are copies, never retained. A `byref<'T>` is a RETAINABLE reference and
  `'T` can be a heap type — an unscanned slot holding a heap pointer is an
  untraced edge, and under mmc a stale one even when the pointee lives.
* **a pointer into `$ssp` in a uniform argument register gets TRACED** —
  the collector would walk it as a heap object. Stack byrefs need a RAW
  parameter ABI, which byref-as-`'a` (accepted here) cannot have.
* **escapes are legal here, deliberately** (see the divergence above). A
  stack slot dies with its frame; keeping the escapes sound is exactly why
  the byref is a heap cell. Stack placement would need F#'s full escape
  analysis — adopted in order to LOSE a feature.

What `&x` actually cost was something else: a `ByRefView` (record + two
closures) built PER USE — 47 bytes per call in a loop passing `&acc`, all
three objects aliasing the same captured cell every iteration. `fixAddrs`
hoists the view to the LOCAL'S BINDING now: every view over one local is
the same closure pair over the same cell, so one copy serves every use
under it (an inner REBINDING of the name shadows and gets its own).
Measured: 47 -> 0 bytes per call; aliasing, the byref gate, and the
fsi-pinned suite all unchanged. `&field` / `&arr.[i]` still build per use —
the receiver and index differ per use, so there is nothing to share.

## byref escapes are sound, and the READ side had two holes

A byref here is a heap CELL, not a stack pointer, so every escape F#'s
safety analysis exists to forbid — a lambda receiving one, a return out of
the defining frame — is sound: the collector keeps the cell. Probing that
claim (rather than asserting it) found two real gaps on the READ side:

* **a byref-typed LOCAL did not dereference on read.** The `$deref` marker
  was gated on `byrefParams` — parameter DEFINITIONS only — so
  `let r : byref<int> = f ()` read back the cell object while `r <- v`
  wrote through it. The registration now covers a `let` with a WRITTEN
  `byref`/`outref` annotation, the same declaration-driven rule (and the
  only sound one: `ref<'a>` is the SAME ByRefCell type, and `let r = ref 5`
  must keep reading as the cell — the type cannot drive this, only the
  declaration can). F# rejects this binding outright (FS3226), so the
  behavior is a recorded DIVERGENCE, pinned by the tooling byref gate.
* **numeric printf holes accepted ANY type.** `%d` is polymorphic so every
  integer width fits and the recorded kind decides at expansion — but a
  type outside the family fell through every kind to the "?" renderer:
  `printfn "%d" cell` printed a question mark. Judged after inference now,
  the nullSites pattern: a hole whose settled type is a TCon outside the
  int family (or float family for %f/%e/%g) is an error; a still-variable
  type stays lenient for generic callers.

The pattern-match trap in the hunt: the binder registration matched
`vecToList before` against `GNode bp :: _` — but `before` STARTS with the
`let` keyword TOKEN, so the arm never fired and nothing said so. When a
registration has no visible effect, check the spine you matched against.

## The wrongly-accepted programs, second pass (2026-09-02)

Ten more rules from triaging the upstream corpus, every one verified to be
accepted-and-broken BEFORE the fix, not just accepted:

* **or-alternatives must agree on a binder's type.** `| x, 0.0 | 0, x ->`
  bound x at int in one arm, float in the other — each occurrence got its
  own fresh variable — and `string x` on input (3, 0.0) printed "0". A
  WRONG ANSWER, not a trap. In a match clause the binder's NAME now keys
  the type (`inClausePat` + a `$bind:` slot in the clause's pvars), so the
  alternatives unify. Parameters stay out: `let f (x : int) (x : string)`
  is legal shadowing.
* **`null` is not a value of a union, record, struct or scalar.** `let x :
  DU = null` built and trapped at the first match. Every null literal
  records its variable (`nullSites`) and is judged AFTER inference, so
  annotation and context still flow through it; a null at string/obj/class
  stays legal.
* **a union case must start uppercase.** Not just fidelity: this compiler
  reads a lowercase identifier in a case pattern as a BINDER whenever the
  case is out of scope, so a lowercase case silently stops matching the
  moment an `open` is missing.
* **extensions**: on a BUILTIN type (`type string with` — the member
  resolved to nothing and the statement USING it was dropped whole: ran,
  printed nothing, exit 0); a `let` in an extension (silently discarded,
  effects included); an `override` in an extension (dispatch never sees
  it, the original kept answering).
* **structs**: no abstract members (no vtable), no `inherit` (no base
  object), no INSTANCE `let` (the constructor body was dropped whole —
  `static let` stays legal, the adaptive port's CountingHashSet uses it),
  no field of the struct's own bare type (no finite size — `S option`
  stays legal, the option is a heap reference).

Three more from the follow-up sweep, same standard:

* **a member may not take a record FIELD's name.** `member r.Name = r.Name`
  resolved its own body's `r.Name` to the MEMBER and the program HUNG in
  the recursion at run time. Caught in `registerField`, where the field's
  entry (`DefKey = None`) is right there to ask.
* **an active pattern's return type is checked at the DEFINITION.** The
  parser spells `(|A|B|)` as the binder `$ap$A$B`, so the let walk knows
  the case count and partiality: total multi-case must answer
  ActiveChoiceN, partial an option, a single total case its payload (no
  constraint). Left to the uses, an unused bad definition was accepted
  outright and a used one failed far from the mistake.

All fifteen have neg-conformance cases with the fsi oracle behind them.
Upstream corpus: 254 accepted at the session's start, 220 after. What
remains is dominated by structurally-N/A areas (byref-as-heap-cell,
quotations, AttributeUsage, accessibility-on-override) and generalization
subtleties that are permissive rather than wrong.

## A slot that nothing fills is a trap, and the declaration must say so

Two rules, both found by triaging the upstream NEGATIVE corpus, and both of
the kind this compiler refuses to ship — accepted at compile time, dead or
wrong at run time.

* **an abstract slot a concrete class never fills.** The row stays 0,
  `$novt`, and the call traps when reached. `Derived` inheriting an
  `[<AbstractClass>] Base` without implementing `Speak` built clean and
  trapped. Now reported at the derived class.
* **two abstract members of ONE name on an interface.** A row is keyed by
  (interface, member), so the second takes the first's slot and one of them
  is unreachable. The class-member side of this rule was already enforced;
  this is the interface side.

The unimplemented-slot check is the one with false positives waiting, and
each exemption below was a real gate failure, not a precaution:

* an INTERFACE inheriting an interface inherits slots it does not fill —
  the implementing class does. `IOpReader\`2 : IAdaptiveObject`.
* a TYPE EXTENSION (`type X with ...`) is not a declaration of X: it has
  members and a base and reads as a concrete type to every other test.
* `abstract` paired with `default` is already filled, so a derived class
  need not override. `concreteMembers` records what each type supplies a
  BODY for — default, override, or a plain member — and the walk clears a
  slot when any nearer ancestor supplies one.
* `[<AbstractClass>]` opts out — but `abstractTypes` is keyed by the token
  as WRITTEN while the walk carries the ARITY-DECORATED name, so an
  abstract class at a second arity (`AbstractReader\`2`) looked concrete.
  Ask under both.

The chain is walked, not just the direct base, so a slot introduced two
levels up is still caught; a visited set and a fuel counter keep a cyclic
`inherit` from hanging the walk.

## An inherited interface needs its OWN vtable row

A vtable row is keyed by interface NAME. F# requires a class implementing
`IDer` (which inherits `IBase`) to implement every inherited member in that
one `interface IDer with` block, so the functions were all there — but
nothing was filed under `IBase`, and a cast to it dispatched through table
index 0, which is `$novt`. The cast type-checked and the trap named only the
helper.

Two halves, and both were needed:

* `isSupertypeOf` checked a class' implemented interfaces with a flat
  `List.contains`, so it never stepped into an interface's own bases. An
  interface's `inherit` is recorded in `bases`, so recursing into each
  implemented interface reaches it.
* `ifaceRowsFor` (Lower) now expands one block into a row per inherited
  interface, sharing the same lifted functions — a table slot, not a copy.
  Both producers of rows have to call it: explicit `interface ... with`
  blocks AND object expressions, which build their own synthetic class. The
  class half alone left `{ new INamedShape with ... } :> IShape` trapping.

`use` had a related hole. An interface implementation is not an ordinary
member — `r.Dispose ()` on a class that merely implements IDisposable is a
compile error in F#, and lookup here agrees — but `use` is exactly the
construct that reaches through the interface anyway. It looked up Dispose as
a plain member, found nothing, and lowering quietly emitted a plain `let`.
The resource was never disposed and nothing was said, `--strict` included.

Both are the same lesson as the parked queues below: when a lookup fails,
check what the fallback DOES. Silently emitting the unadorned construct is
how these stay invisible.

## The two parked queues must advance TOGETHER

Inference parks what it cannot yet place: `pendingDots` for a member whose
receiver has no type, `pendingIndex` for an index whose receiver is not yet
known to be an array. They used to drain one after the other, dots first,
because an index's receiver often takes shape through a parked dot.

The dependency runs BOTH ways, and the other direction had no path. Adding a
second `string.Split` overload was enough to expose it: overloaded, the call
parks, so `lines` has no type, so `lines.[0]` parks, so the `.Trim()` on it
finds no receiver — and by the time the index pass ran, every dot retry was
already behind it. The member reached emission unlowered and the backend
answered `unreachable`. **`--strict` said nothing**, because nothing was
recorded as missing; the tell was a Core dump still showing
`(lines.[0].Trim ())` as a bare member instead of `$str.Trim`.

They now advance to a joint fixpoint (`indexProgress`, called inside the dot
loop). The final index pass still owns the diagnostics for receivers that
genuinely cannot be indexed, and skips what the fixpoint already named —
naming a site twice would file a second `arrKindsRaw` entry for it.

Worth remembering as a shape, not just a bug: adding an OVERLOAD to an
existing member is never local. It moves that member from the eager path to
the parked one, and anything downstream that needed its result type
immediately now needs it later. The regression showed up in `.TrimEnd`,
whose overloads nobody had touched.

A related trap from the same change: intercepting a member BY NAME in Lower
(`String.Join`) also grabbed the prelude's own list-taking `String.Join` and
forced its argument to an array. Only the `System.`-qualified spelling needs
the interception — that is the one whose `System` never resolves.

## Every binding solves the WHOLE pool, so a blocked constraint must say so

The wanted pool is one FILE-level list, and `solveWanted` runs from ten
sites — every binding, every clause with givens, every member. So a
constraint that cannot yet be discharged is re-selected once per binding
for the rest of the file, and the cost is quadratic in bindings without
anything looking quadratic. Measured on a fpp.base build: **3.49M constraint
visits for 171K useful selections**, one file alone walking 1.64M.

A pass' outcome is decided by three things, and each is cheap to compare, so
a deferral now RECORDS them (`WEntry`) and is skipped while they hold:

* the pruned ARGUMENTS, which can only move by binding a variable the
  attempt was left blocked on — an unbound `Link` on every one of them is
  the test;
* the class-table GENERATION (`Classes.instGeneration ()`), since a derived
  or newly registered instance turns `NoInstance` into a match;
* the ambient givens AND the givens seated at the constraint's offset, both
  immutable lists only ever replaced wholesale, so identity is the compare.
  The seat is not redundant: a constraint raised LATER at the same offset
  seats givens if none were, and `byGiven` would then discharge this one.

Only an outcome that changes nothing may mark — a deferral, an ambiguity or
a missing instance that is not yet ground. Anything that unifies, improves
or reports has had an effect, and re-running it is not a no-op. The
`seenKey` duplicate and the budget cutoff must NOT mark, having never been
attempted.

Worth 3.49M visits -> 202K and 25.7 s -> 20.9 s on the transform build,
17.8% on the library, with the emitted wasm byte-identical either way. A
pool-level guard was tried first and is the wrong granularity: 94% of calls
failed it because ONE new constraint invalidates the whole pool, which is
exactly the re-scan being paid for.

The profile after it is flat — emit 7.2 s, inference 6.1 s (the expression
walk, not the solver), lowering 4.0 s. There is no single next hotspot.

## An application types its argument ONCE

The member path takes a `dotDemand` before typing the head, and that needs the
argument's type. It used to type the argument again in the argument loop, so
every member application did the work twice. A computation expression nests
once per `yield` and each level's argument IS the whole remaining tail, so it
doubled per level: eight yields took 8 s, and the adaptive port's own CE test
module never finished inferring. The demand's result is kept and reused —
eight yields now take 34 ms, thirty-two take 180 ms.

Do not "fix" this by taking the demand only for overloaded members. That was
tried: it scales the same and breaks the OUT-PARAMETER view, which is built
from the demand too (`real.TryGetTarget()` stops typing). The duplication was
the bug, not the demand.

## What actually makes struct code slow: the CALL, and nothing else

Measured, same machine, same engine, 20M `Box3d.ExtendedBy` calls:

    native C                     36 ms
    C -> wasm, inlined           39 ms      <- the floor a wasm program can reach
    .NET (Aardvark.Base)         56 ms
    F++ hand-inlined             78 ms
    F++ via the call            152 ms
    C -> wasm, NOT inlined      166 ms      <- clang, same shape, SLOWER than us

Two conclusions, both of which contradict what the ratios suggested. The
wasm sandbox is NOT the problem — C through wasm beats .NET on this loop. And
our by-value struct ABI is not the problem either: with the call left in
place, clang pays 166 ms where we pay 152. What separates 152 from 39 is that
clang and .NET INLINE a small struct method and we do not.

So a benchmark ratio against .NET is mostly a statement about inlining. Before
blaming the ABI, the collector or the engine, build the C twin with
`__attribute__((noinline))` and compare against THAT.

The other half of the gap was an allocation nobody had looked for: reading a
struct out of an array (`pts.[i]`) built a heap object per element, 32 bytes
and 20M times. `lowStructBind` reads the leaves straight out of the element
now — worth 183 ms -> 78 ms on the hand-inlined loop, and it is what
`noalloc-gate.sh` would have caught had it covered arrays. It does now.

## The wasm-hosted compiler can read the ENVIRONMENT now

`System.Environment.GetEnvironmentVariable` answered null inside stage-1,
because `System` reaches the backend unresolved. That is not a small gap: it
means an env-gated pass RUNS in stage-0 and does nothing in stage-1, so the
fixpoint reports a byte mismatch that means nothing — which is exactly the
warning this file gives about `FPP_UNROLL`, and it cost a wrong diagnosis
once already (a "fixpoint failure" that was only the gate being invisible to
stage-1).

WASI gives the reactor a real environment, so the fix is libc's `getenv`:
`fpprt_env_get` takes the name as UTF-16 out of linear memory (env names are
ASCII, so the low byte of each unit is the name) and answers the value's
length, and `fpprt_env_byte` reads it back a byte at a time — no buffer
crosses the boundary in either direction. `EnvOps.Get` in the prelude assembles
the string, and Lower routes `System.Environment.GetEnvironmentVariable` to it
the same way it routes `System.String.Join`.

So an env-gated pass is now testable end to end, and a fixpoint mismatch under
one is a REAL mismatch. The C backend shares the prelude and gets the same two
builtins over plain getenv.

## A stamped clone specialized its SIGNATURE and not its BODY

`substScheme` rewrote a clone's declared type at its instantiation and left
every binder inside the body alone — so a function stamped at `int` still bound
`'a` locals, and a `'a` local rides the UNIFORM word. That is where a concrete
program's boxing comes from: not from calls, but from values crossing between
the raw and uniform representations, and an unspecialized binder is a
permanent crossing point in the middle of specialized code.

`substBinderTypes` (Link) now applies the same substitution to lambda
parameters, `let`s and pattern binders. It does NOT rewrite the USES that name
them — see the section on that above, and the boxing bug it caused. When this
was written a `FPP_MONO_CENSUS=1` counter reported 113 of 233 top-level
functions binding a type variable before the pass and 98 after; THAT FLAG NO
LONGER EXISTS, so treat the numbers as history, not as something to re-measure.

**Only SCALAR instantiations are substituted.** Specializing a binder to a
reference type changes no representation — both ride the uniform word — while
it does change how a typeclass witness is chosen, and four adaptive-suite
tests (typeclass materialization, derived instances, generic contexts) failed
on exactly that. The scalar case is the one that turns a boxed word into a raw
register, and it is the only one taken.

It is NOT env-gated, deliberately: `GetEnvironmentVariable` answers null inside
the wasm-hosted compiler, so an env-gated pass makes stage-0 and stage-1
disagree and the fixpoint reports a byte mismatch that means nothing. If a pass
is worth having, take the gate off and let the fixpoint check it.

## What still boxes, and why it is not the call

Measured with `GC.AllocatedBytes ()`:

    int array   36 B/elem      int list   32 B/elem      float list  47 B/elem

A concrete call boxes NOTHING — struct arguments and returns ride registers,
scalars ride raw, and `noalloc-gate` holds that at zero across four million
struct calls. What boxes is a value entering a UNIFORM CONTAINER: the int list
costs one cons cell and no box (a small int rides tagged), the float list costs
a cons cell plus a box per element, because a float does not fit a tagged word.

So the remaining boxing is a CONTAINER REPRESENTATION question, not a calling
convention one. POD arrays already store raw elements — that is why `pts.[i]`
costs nothing — and the same has to be done for unions: stamp the payload
representation per instantiation, so `float list` holds an f64 rather than a
pointer to one. That is the last piece of "no boxing anywhere", and it is a
feature, not a fix.

## Inlining is OPT-IN, and what it is worth

`FPP_INLINE=1` (threshold `FPP_INLINE_THRESHOLD`, default 120) turns on
`Optimize.inlineCalls` for the linear backend, which nothing used before —
`optimize` never called it, and the linear path skipped `optimize` entirely.
Measured against .NET on the fpp.base benchmarks: rot-transform 1.30x -> 0.90x,
rot-compose 1.33x -> 1.00x, transform-trafo 4.25x -> 1.86x, transform-m44
3.27x -> 2.15x, ray-triangle 4.58x -> 4.24x.

Two things had to be fixed before it was worth anything, and both are the
kind that make a pass measure as a REGRESSION rather than as a bug:

* **an inlined tupled call builds a tuple.** The inliner binds arguments as
  `let`s, so `f (a, b)` becomes `let t = (a, b) in match t with (x, y) -> ...`
  — and `fuseTuples`, the pass written for exactly this, only matched a tuple
  LITERAL scrutinee, never the let-bound variable the inliner produces. Every
  inlined tupled call therefore allocated: 886 MB on ray-triangle, which read
  as "inlining made it 40% slower".
* **`freshenBinders` returned the body UNCHANGED when it had no binders.**
  The second walk is what gives the copy fresh nodes, and the lambda lift
  keys a closure by node REFERENCE — two copies sharing one `ELam` get one
  lifted function with one set of captures.

Four more guards were needed, and each was a boundary the copy silently
crossed. A candidate must have a fully CONCRETE signature; no parameter or
result may be `obj` (widening to it is a box the boundary performs, so
`let returnsObjOf (v : int) : obj = v` inlined to `let v = 5 in v` and the
`:?> int` after it unboxed a value that was never boxed); every binder in the
body must be monomorphic (`[ 3 .. -1 .. -3 ]` inlined put a raw -2 in a list
and comparing it read -2 as a pointer, wasm address 0xfffffffe); and a
COMPILER-SYNTHESIZED function (`$ordD@…`) is never inlined, because its stamp
is context it only has by being its own function — inlined, `compare` on a
`uint32` payload fell back to the structural walker. The copy also keeps its
original binders rather than renaming them, since decisions taken during
inference are keyed by the variable the SOURCE bound; a callee is inlined at
most once per caller so a key cannot be bound twice, and never when its
binder keys collide with the caller's (monomorphized clones share VarIds).

With all of that, all 113 conformance suites and all 82 negatives pass with
`FPP_INLINE=1`. It stays opt-in for one thing that remains: the CORPUS
fixpoint traps — the compiler compiled with inlining miscompiles itself
somewhere the suites do not reach. Until that is found, this is a flag.

The first symptom found was `let xs = [ 3u; 1u; 2u; 4000000000u ]` sorted and
printed, faulting at wasm address 0xee6b2800 — 4000000000 itself, read as a
pointer because an even word is a pointer in the uniform model. That one is
fixed (it was the concrete-signature guard). It was NOT the bounds proof:
`FPP_NO_PROOF=1` (emit every check, trust nothing the proof pass marked)
trapped identically, which is what that flag exists to tell you.

## Measure, do not reason

Almost every performance intuition recorded in this repo's history was wrong,
including several in a row. The vertex benchmark went from 3615 ms to 149 ms
against C's ~62 ms, and the causes were never where they looked:

* "the field read is slow" — reads were ~5 ns; the *fill* loop was being
  counted as read time
* "it is the boxing" — the peephole already cancelled it
* "it is `ref.cast`" — measured at ~2 ns in isolation
* the thing that actually cost 3 seconds was a GC struct allocated per
  element *while a 12 MB array was live*, which neither ingredient shows on
  its own (allocating against a small array: 289 ms; writing without
  allocating: 210 ms; both: 3246 ms)

What worked, every time, was replicating the loop in hand-written wasm
(`wasm-tools parse`) and bisecting there. If a hand-written replica of the
same instructions runs 12x faster, the instructions are not the problem.

**Always print the program's result next to the timing.** A module that fails
to compile exits in milliseconds and looks like a spectacular win. That
mistake was made three times in one session, once reported as a 27x speedup
that was really a validation error with stderr piped to `/dev/null`.

**The benchmarks gate, but only their stable half.** `perf-regress` checks
every benchmark's ANSWER against a recorded checksum and the number of
bounds checks it still emits — both load-independent. It does NOT check the
clock: the gate suite runs eight jobs at once and under that load these
numbers trebled (avl 1990ms -> 6553). Timing is `regress.sh --timing`, run
by hand on a quiet machine, with a 1.5x ceiling. `--record` rewrites
`baseline.txt`.

The static half is not a consolation prize — a checksum change means the
program stopped computing what it computed, and a rise in the emitted-check
count means the proof pass lost a rule, which is the failure most likely to
creep in unnoticed.

Read the SHAPE of a count rise before chasing it. The count is a floor plus
the program's own checks, so linking one more prelude function raises EVERY
benchmark by the same amount — adding `List.toArray` to a `StringOps` member
put all nine up by exactly one, via `Array.ofList`, whose `r.[i] <- x` is
in range only if two separate `for _ in xs` traversals of the same list
agree in count. Nothing in the domain expresses that, and `Array.ofList` is
in no hot loop, so the answer there is `--record`, not a new rule. A rise on
ONE or TWO benchmarks is the real signal.

Benchmarks that compare against C live in `tests/tooling/perf/`;
`tests/tooling/abi/` checks struct layout against emscripten.

**Every twin manages memory, and there is a Rust column.** The C twins for
`avl` and `trees` used to be bump ARENAS — one never freed, the other
dropped a whole tree by resetting a pointer — and against that the collector
looked 2.9x slow while measuring something no real program can do. They
malloc/free now, with refcounts for `avl` because the tree is persistent and
each insert shares most of its nodes with the version before it.

Rust builds to the same `wasm32-wasip1` under the same engine, with bounds
checks ON, which makes it the useful third point: C says what UNCHECKED
manual memory costs, Rust what CHECKED manual memory costs, F++ what a
collector costs on top. Read as of this writing:

    allocation   avl    F++ 1827  Rust 1796   — within 2%
                 trees  F++ 900   Rust 1137   — F++ ahead by 26%
    bounds       sort   F++ 1501  Rust 1472   — within 2%, and Rust cannot
                                                elide the partition scans
                                                either
    streaming    read/vertices/shapes         — F++ ~1.25x Rust
    float        nbody  F++ 389   Rust 305    — 1.28x, the widest gap left

So the collector is not the problem it looked like, and the bounds checks
cost what Rust's cost. What is left is array streaming and float-heavy code.

A Go twin was tried as "a mature GC" and dropped: `GOOS=wasip1` works and
answers correctly, but Go's wasm port runs ~10x its native speed (trees
8902ms against 1409), so the column measured the port. For the record its
NATIVE numbers against the old arena C were avl 2.51x and trees 4.45x, both
worse than F++ manages inside a sandbox.

**Measure WARM.** wasmtime caches module compilation on disk: the first run
of a fresh binary pays the whole Cranelift compile and reads 3-6x slower
than every run after it. A 433 ms "regression" on the read benchmark was a
cold cache; warm, the same binary beat C. Best-of-three, never first-of-one.

The 2026-08 pass found three real wastes, each visible only in a profile
(`perf record -k 1` + `--profile jitdump` + `perf inject -j`):
`Array.zeroCreate` of a POD struct spent a quarter of the benchmark seeding
zero fields into an `array.new_default` that was already zero (the seeding
is for CLASS-shaped elements, which need instances in the slots); every
statement answered with a boxed unit that its context immediately dropped;
and a store into a hoisted-base POD array still called a runtime pin helper
whenever ANYTHING in the program pinned that element kind — float formatting
does — so the pin test is inlined on the hoisted storage, mirroring the read
path.

READ THAT PARAGRAPH AS HISTORY. It describes the wasm-GC backend, which is
DELETED: `pushUnit`, `dropU` and `$hwset` are in no source file today, and
the linear backend lowers `ELit LUnit` to a plain `0`, so there is no boxed
unit to cancel. The numbers below were measured on that backend and are kept
for the METHOD (profile, then A/B), not as a claim about the code you have. After all three: vertices
149 ms vs C 62, add 65 vs 67, read 88 vs 103 (both now BEAT C), shapes 686
vs 248. What remains on vertices/shapes is per-access bounds checks and no
SIMD — wasm-GC array.get has no unchecked or vector form, so that gap
belongs to the engine and the spec, not to emitted-code waste.

## Optimisations, and what they are worth

There is no global optimisation switch. `St.Opt` does not exist — that was
the deleted wasm-GC driver, and the paragraph describing it outlived the
backend it described. Treat a claim in this file as suspect until you have
grepped for the thing it names; several were stale by a whole backend.

On by default: POD array bases are hoisted out of loops (`hoistE`); a
literal-valued top-level `let` is emitted as its literal; the
pinned/unpinned test is dropped for types the program never pins; a record
literal stored into a POD array is written field-by-field rather than via a
materialised struct; `let v = arr.[i]` splits the element into unboxed
locals (the last two are the same fix from opposite sides — never
materialise a GC struct for a POD element); one-instruction class wrappers
are inlined at their call sites; and a loop's exit test is the guard
NEGATED rather than `cond; i32.eqz`, which is worth 8-10% on a tight
streaming loop (read 49 -> 45 ms, vertices 58 -> 52).

## Unrolling and strength reduction: BOTH implemented, BOTH off

`FPP_UNROLL=1` and `FPP_STRENGTH=1`, in WasmLin over LowIR. They are off
because they were measured, not because nobody got to them:

    bench      base   unroll  strength   both
    read       43ms     44ms     43ms     42ms
    vertices   52ms     52ms     53ms     54ms
    shapes    247ms    239ms    240ms    241ms
    matmul    103ms    131ms    103ms    101ms     <- unroll 27% WORSE
    nbody     392ms    397ms    389ms    390ms
    sort     1495ms   1494ms   1495ms   1538ms
    avl      1812ms   1812ms   1815ms   1801ms
    trees     897ms    898ms    898ms    898ms

Nothing outside the noise, and unrolling costs matmul 27%. Strength
reduction is a wash for a reason the emitted code shows plainly: the
multiply it takes out of the address (`i*12` — get, const, mul, add) is
replaced by a bump beside the counter (get, const, add, set), so the body
gets LONGER by two instructions. Wasm has no addressing mode to fold an
index into, which is why the trick pays on a native target and not here.

Unrolling is innermost-only and capped at 60 nodes for a reason worth
keeping: unrolling a loop that contains another copies the inner one too,
and copies multiply as 3^depth.

THE FIXPOINT CANNOT VALIDATE EITHER FLAG. `GetEnvironmentVariable` answers
null inside the wasm-hosted compiler (`System` is one of the roots that
reach the backend unresolved), so with `FPP_UNROLL=1` stage-0 unrolls and
stage-1 does not, and the fixpoint reports a byte mismatch that means
nothing. Check these passes with the CONFORMANCE suite instead — all 113 are
green under unroll, strength and both.

VERIFY THE PASS FIRES BEFORE BELIEVING A NULL RESULT. The first measurement
of both showed "no change" because the wiring matched only a top-level
`LDo`, which a function body rarely is — the passes ran over nothing and
still reported a clean build, which looks exactly like an honest zero. Check
the emitted wat (loop count for unrolling, the address shape for strength
reduction), not the wall clock.

### The profiler over-attributes `getenv` — check it with an experiment

`dotnet-trace` blamed `GetEnvironmentVariableCore` for 1.68 s of a 21 s
build (6.7%), spread over the lowering and emission inner loops, which
reads as an obvious win: hoist every probe gate to a module-level value.
Done — all 35 of them, in WasmLin and Optimize — the build measured
20882 ms against 20873 ms. NOTHING. The reads are a managed dictionary
lookup over a cached environment block, not a syscall.

So the hoist was reverted rather than kept with a false rationale, and the
`consCheckOn ()` function position stays. Its comment's REASON is stale
(it names the wasm-GC self-host, which is gone, and `boundsOn`/`noProof`
beside it are module-level values across the fixpoint) but the shape is
harmless, and changing it buys nothing.

The general lesson: a sampling profiler is a hypothesis generator, and a
P/Invoke boundary is where its samples pile up. Confirm with an A/B that
toggles the suspect and rebuilds — which is also the only way to know a
change is worth its risk.

### Two more that were measured and REVERTED

Inlining `$toi` everywhere, and caching `i * stride` across an element's
fields (the engine already does that one). Do not re-add either without a
number.

### Bounds checks: emitted, then proven away

Every element access carries one — a single UNSIGNED compare against the
length word, which rejects a negative index in the same test — and it
raises rather than traps, so a program can catch it. What keeps that from
costing anything is the proof pass (`provenWalk`, WasmLin), which runs over
the Core body BEFORE lowering and marks the accesses it can show are in
range. Six sources of proof, and they compose:

* a counted loop's own guard — `for i in 0 .. a.Length - 1`, `for v in a`,
  and the hand-written `while i < n` where `n` is the length `a` was
  CREATED with (module-level `Array.zeroCreate n`, literal or binding);
* a DERIVED index inside such a loop: `a.[i - k]` appeals to the same fact
  as `a.[i]` when the counter starts at k or above, which is the sliding-
  window idiom. The other direction does NOT hold — `a.[i + k]` needs an
  upper bound tighter than the loop's, so it stays checked;
* a check that already ran on the same (array, index) pair earlier in the
  same straight-line region;
* a PRECONDITION on a parameter, established by the function's CALLERS —
  see below;
* a FLATTENED 2D index — `m.[i * cols + j]` over `Array.zeroCreate (rows *
  cols)`, in range when i is under ROWS and j under COLS. Neither bound is
  the array's own length, so the length is kept as a PRODUCT of its factors
  and the index checked against them. Worth 2x on matmul: 218 ms to 103,
  which is C's 100;
* a guard the PROGRAM wrote. `&&` short-circuits, so the right operand runs
  only where the left holds: `while i < n && a.[i] < p do ...` proves its
  own access, and does not then pay for a check as well;
* nothing crosses a branch join or a lambda boundary, and a loop's guard is
  read with only what survives the body's own writes. That last one matters:
  walking the guard with the richer pre-loop state "proved"
  `while a.[i] < p do i <- i + 1`, which is exactly the access nothing can
  prove — i's upper bound is gone the moment it is incremented.

### Preconditions: what the CALLERS establish

`a.[lo + (hi - lo) / 2]` inside a recursive partition cannot be proven from
the function's own body: `lo` and `hi` are whatever the callers passed. The
fixpoint assumes every (parameter, array) pair is in range, then drops the
ones a call site fails to support, and repeats. The assumption is discharged
by induction on the execution trace — a call is supported by its caller's
facts, which held when the caller's activation began.

For quicksort that closes: `qsort 0 (n - 1)` is the base (n is a literal, so
the array is known non-empty), `qsort lo j` has j <= hi because j only FALLS
from hi, and `qsort i hi` has i >= lo because i only RISES from lo. Which is
why the domain tracks the two halves separately — a counter that only
decrements keeps its upper bound while losing its lower one, and collapsing
them into one "in range" fact loses exactly the half that survives.

Facts key on the PARAMETER, not its position: the bodies the fixpoint walks
are pre-transform, the ones emission lowers are not, and node identity does
not survive lifting and stamping. A callee named but not applied (passed as
a value) loses every precondition, since nothing constrains what reaches it.

Three shadowed match arms cost hours here, all the same mistake: `x < y`
must apply BOTH the "x inherits y's bounds" reading and the "y is some
array's length" one; `n - 1` must try both "offset from an in-range index"
and "last index of a non-empty array". Written as alternatives, the first
arm silently swallowed the case the second existed for.

The pass is compiler SOURCE, so it lives in the self-hosting subset like
everything else here. A nested `[ for x in xs do for y in ys -> ... ]` in
it built and passed every unit test, then died at the CORPUS fixpoint with
"not lowerable: list comprehension" — stage-1 compiling this very file.
`List.collect` instead. The tell that it was not the bounds work at all:
`FPP_NO_BOUNDS=1` failed the same way.

An access that is proven emits EXACTLY the code it did before checks
existed, register bindings included: binding the base defeats the hoist
that lifts it out of a loop, and that cost is real whether or not a check
is there to pay for it. That is why each site branches on
`boundsGuardPeek` rather than always taking the guarded shape.

Measured, best-of-five interleaved, checks on against `FPP_NO_BOUNDS=1`:
add, read, shapes, vertices are FREE (fully proven), and every benchmark
sits at the same prelude floor of emitted checks except `sort`, which keeps
exactly the two its partition scans need. `sort` pays 18% (1493 ms against
1258), all of it in that scan —
`while a.[i] < p do i <- i + 1` — which is in range because `p` is an
ELEMENT of the array, so the scan stops at it. That is a property of the
array's CONTENTS, not of any guard or arithmetic, and no compiler proves
it. `a.[lo + (hi - lo) / 2]` beside it IS derivable, and now is — see the
precondition section below.

Writing that guard yourself is NOT worth it, which is worth knowing before
anyone reaches for it. Guarding both quicksort scans elides every check in
qsort — measured, sg_on 1656 ms against sg_off 1661, so the checks really
do cost nothing there — and the whole benchmark still runs SLOWER than the
unguarded one with its checks left in (1656 against 1490). The guard is not
a comparison saved, it is a comparison MOVED: same test, but `&&` makes it
a second control-flow diamond in the tightest loop, and the engine handles
the check's shape better. Leave the check in.

A WARNING about reading these numbers. The stronger analysis emits 124
checks against the weaker one's 135 and does strictly less work at run
time, yet measures 1493 ms against 1410. The emitted qsort is
instruction-identical between the two; only the local NUMBERING differs,
because eliding an access skips its temporaries. That 6% is Cranelift
allocating differently, not work. Compare check COUNTS when judging the
analysis, and treat a single benchmark's milliseconds as the noisy signal
they are here.

### The check's real cost was the HOIST, not the compare

Worth knowing before optimising the compare. Measured on sort, the check
overhead split almost evenly: 238 ms for the compare and its loads, 271 ms
for the throw. But the two were not independent — the inline throw
ALLOCATES, `hoistStmts` refused to hoist loop-invariant global loads out of
any loop containing a safepoint, and so the array pointer was re-read from
its GC root slot (four instructions) on every single access.

The fix is a refinement to the hoist, not to the check: a safepoint on a
branch that always THROWS, traps or returns cannot make a hoisted pointer
stale for a later iteration, because there is no later iteration
(`escapesS`/`hasSafepointH`). That took sort from 1771 ms to 1407, and it
helps any loop with a `failwith` branch, not just bounds checks.

Two shapes measured WORSE and are recorded so they are not retried. Calling
one shared thrower instead of inlining: 1771 -> 2132 ms, because an untaken
call still makes the engine spill live registers around it every iteration.
Branching to one throw per function: wrong, not just slow — it leaves an
enclosing `try`'s scope before throwing, so the handler never sees it.

`FPP_BOUNDS_STATS=1` prints how many checks a build emitted and elided.
Read the EMITTED count, not the percentage: a proven access takes the fast
path and never reaches the counter, so "0% elided" with the emitted count
at the prelude floor means everything of yours was proven.

`for i in 0 .. arr.Length - 1` already evaluates the bound once: the loop
body contains zero `array.len`. That one was checked, not assumed.

## Emitting wasm

* **Declaration order must match body order.** The function section and the
  code section are positional; declaring `$hlen` third and emitting it fifth
  produces "unknown local" errors far from the cause.
* **Bodies are NOT emitted twice.** `Fn.Replay` is initialised to -1 and
  set nowhere, so the scratch/replay path is dead — locals are declared
  first (`local`, then `localsDone`), then instructions, then `endFn`, in
  one pass. It was the wasm-GC driver that replayed, and that backend is
  gone. If you resurrect a two-pass scheme, both passes must allocate
  locals identically: any cache that lets the second skip a local allocation
  (`local f "$name" "i32"`, the only way one is declared) desynchronises them.
* `wasm-tools validate -f all out.wasm` gives a far better message than the
  runtime does.

## Capture-free closures are module singletons (stable function identity)

`box f` / `Effect.ofFunction f` on a top-level function eta-expands to
`fun x -> f x`, a capture-free lambda. `lowClosure` now emits a capture-free
closure (no captures, no enclosing witnesses) as a SINGLETON: a root-table
slot (`CloSlot`/`GcCloData`), the closure object built ONCE at startup like a
string constant, and every reification reads that slot. So the value has
stable identity (reference-equal across reifications) and costs no per-use
allocation. Two halves were needed: the singleton in `lowClosure`, AND
memoizing the ETA lambda per function (`etaValueMemo`) so two `box f` share
ONE lifted closure — discover keys a lifted closure by node reference, so a
shared node means a shared code index means a shared slot. Only under GC
(the standalone backend has no root table, and no collector, so identity is
moot there). It is a DIVERGENCE — F# gives distinct delegates; DIVERGENCES.md
and `tooling/fnidentity-gate.sh` carry it.

## Custom operations, like active patterns, need a project-wide seed

`[<CustomOperation>]` is captured in inference PER FILE, so a builder in one
file used from another was not recognized — the ops came back "unbound
value" and the CE never desugared. `Workspace.CustomOpSeed` is the analogue
of the active-pattern seed: a token prescan of every project file's parse
tree (via `ParseRaw`, NOT `ParseFile` — the latter re-enters ProjectCheck
and returns a null in-progress memo), gathering (builder type, op name,
method) triples, memoized on the file texts. Seeded first, this file's own
inference on top.

One trap: the method name is the last ident BEFORE the first `(`, not the
last ident in the member — `member x.Texture (s, t) = (t, f)` ends in `f`,
so a `tryLast` over the whole member keyed every op to a body variable and
the cross-file calls dispatched to `.v`/`.f` and trapped. Same-file was
unaffected because inference (`memberNameOf`) overrode the seed there.

## CE custom operations (`[<CustomOperation>]`)

`sampler2d { texture X; filter F }` — FShade's sampler CE. `[<CustomOperation
("op")>]` on a builder member is captured in Infer (`CustomOps`, a preceding
AttributeList consumed by the next MemberDecl), flows to the `CeBuilder`
(`CustomOp : string -> string option`), and Desugar folds a body of custom
operations: seed with `b.Yield(())`, thread each `op arg` as `b.Method(acc,
arg)`, close with `b.Run`. ONLY when EVERY item is a custom op — a mix with
yield/let/for takes the ordinary CE path (and F# rejects a custom op there
anyway), so the subset is complete, not approximate.

## The typed tree (`tastOf`) is faithful now

The in-compiler generator's typed tree carried imperative bodies, record
literals and match patterns in `TOther`/as source text. It is structured
now: every `TExpr` carries a `TInfo` (type AND source span), `TAssign`/
`TWhile`/`TFor`/`TSeq`/`TRecord` are real cases, `TLam` params carry types,
match arms are a structured `TPat` with a guard, `TName` carries the
resolver's qualified target, and `TDLet` carries the definition's
attributes. `PluginTests` exercises it; the fpp.shader FTastDump probe is
theirs to update to the new shape.

Two self-host traps in writing it, both because Plugins.fs / Infer.fs are in
the CORPUS: `System.Char.IsUpper` is stubbed (use `c >= ''A'' && c <= ''Z''`),
and `String.Trim(char)` is not in the prelude (only the no-arg `Trim ()` —
strip quotes by hand). Both surfaced only at the self-host emit as a
"type mismatch: X vs Y", never in the .NET build.

## Cross-file active patterns need a PARSE-TIME seed

The parser rewrites an active-pattern USE (`PairP (n, _)` -> `Some (n, _)`
against `$ap$PairP$_`) from per-file tables filled while parsing the
DEFINITION. Cross-file, those tables were empty, so a consumer's use stayed
an ordinary pattern: a total case was at least an unknown-case ERROR, but a
partial one matched with a GARBAGE binding and a tuple payload silently
MISSED (fpp.base #32, a silent wrong-match — the worst class).

The fix seeds the parse: `Parser.parseSeeded` takes every project file's
(and every linked library's) active-pattern definitions, gathered by
`scanActivePatterns` — a TOKEN prescan, no parse, so the seed memo cannot
cycle with the parses that read it. The workspace memo `ApSeed` reads the
file texts, so editing a definer invalidates every parse through it. A
local definition simply overwrites its seed row with the same truth.

The prescan mirrors the parser's own two rules, and each is a token-shape
trap: names run while a `|` is FOLLOWED by an identifier, and the final `|`
is followed by `)` — a loop that treats the closing bar as a separator
eats it and bails, finding zero cases. And a parameterized pattern's
use-site parameter count is "atoms after `)` up to `=`/`:`, minus one" —
the LAST atom is the matched value.

## External command generators

`generator <cmd>` in a `.fppproj` runs a command with the project's source
paths appended; its STDOUT becomes a generated file, placed after the last
type-declaring source (the same anchor an F++ generator gets). The contract
is the F++-generator one over a process boundary — fpp.shader's reflection
tool was the first customer, and had been linking Fpp.Compiler as a
pre-build step because nothing could run it. `RunCommandGenerators` is
guarded at its CALL (`if vecLen cmdGenerators > 0`) exactly like
`RunFppGenerators`: the member spawns processes, so the self-hosted compiler
stubs it whole and an unconditional call trapped stage-1.

`a?Name` is `(?) a "Name"` — the member name becomes a string literal and
the user-defined `(?)` is an ordinary binary application (the let-bound
operator shape). Adjacency required, like `a[i]`: `a ? b` with spaces stays
an error. A negative enum member (`| Debug = -1`) fuses the sign into one
literal token so the value reader sees a single number.

## The prelude snapshot, and the two traps it hit

The prelude is parsed, resolved, inferred and lowered on EVERY invocation,
and it is the same work every time: 1.34 s of a hello-world's 2.89 s, 47% of
the build. `PreludeCache` writes the INFERRED state (schemes, fields, class
tables, the resolver's bindings, `InferResult`) to
`~/.cache/fpp/prelude-<key>.sx` and reads it back. Small builds go 2.93 s ->
2.39 s, ~18%. `FPP_NO_PRELUDE_CACHE=1` disables it, `FPP_CACHE_DIR` moves it.

Four rules hold it together, and three of them are load-bearing:

* **variable ids are preserved, INCLUDING the supply the run ended on.**
  Class and operator markers name a variable by id inside a STRING
  (`$class:Num:One:#4`) — the same fact the package format has to work
  around by re-numbering and rewriting markers. A snapshot is one run's
  state, so it keeps the ids; and `Types.reserveIds` puts the counter back
  where the prelude left it, or the next PROJECT variable is minted with an
  id the prelude already used. This is what makes a cached build's wasm
  byte-identical to an uncached one, which is the only acceptance test that
  matters here.
* **fields are tagged, not positional.** `ShowTypes` beside `StrTypes`,
  `OrdDerive` beside `ShowDerive` — a positional format swaps those
  silently, and the round-trip check below cannot see a symmetric swap.
* **it is verified before it is written.** `decExpr` answers `ELit LUnit`
  for a node it does not recognise, so a codec gap does not fail, it
  replaces code with unit. `encodePrelude` decodes what it just encoded,
  re-encodes that, and refuses to write unless the two texts match.
* the snapshot is keyed by the COMPILER BINARY (path, size, write time) and
  the DEFINE SET, and carries a hash of the prelude source it was built
  from. Nothing weaker is honest: it holds inferred types, so any change to
  inference invalidates it.

Adding a field to `InferResult`, `FieldInfo`, `InstanceDef`, `ClassDef` or
`BindResult` BREAKS THE BUILD, because the decoder constructs those records
and F# demands every field. That is deliberate — it is the only thing
stopping a new field from silently falling out of the cache.

### Both traps were the self-host, and only the fixpoint saw them

* **file IO in the compiler library trapped stage-1 at module init.** A host
  API the self-hosted build does not implement becomes a STUB, and a stub
  takes its whole enclosing function with it — reading the cache from
  `Workspace.fs` was enough to kill the module initializer. Every byte of
  IO now lives in `Fpp.Cli`, which is not in the corpus; the library only
  ever sees `PreludeCache.input`/`.output` as TEXT. Guarding the call site
  is not enough on its own, but it is also done.
* **building a snapshot nobody stores ran the self-host out of memory.**
  Stage-1 always misses and can store nothing, yet it still encoded 2.4 MB
  (three times, for the round-trip check) against wasm32's 2 GB. It failed
  with `weird: we have the space but mmap didn't work`, a `linit` trap and
  no diagnostic anywhere else. `PreludeCache.wanted` is off unless the host
  will actually keep the result.

### What it is NOT worth on a large build

Measured: hello-world 18%, the 20 s fpp.base benchmark builds a WASH
(19.4 s against 19.7 s, inside the noise). The prelude is a fixed 1.3 s, so
its share vanishes as the project grows, and roughly half of what is saved
goes back into decoding a 2.4 MB snapshot. This is a fix for small and
interactive builds — `fpp dev`'s watch loop — not for the benchmark suite.

The prelude's LOWERING is deliberately not cached, though it is another
406 ms. `Lower.lower` is handed the PROJECT-WIDE tables (`r.Members`,
`r.Fields`, `r.Schemes`), so its output is not a function of the prelude
alone and a snapshot of it would be poisoned by whichever project wrote it.

### The s-expression reader allocated one string PER CHARACTER

Independent of the cache, and worth more than it: `Serialize.parse` built
every string literal by appending one single-character string per character
and concatenating the lot — 429 ms of the 502 ms a snapshot took to read,
and every `.fppir` package load paid it too. A literal with no escape in it
IS a slice of the input. The writer had the identical shape. Fixed both.

## The vtable build was quadratic in classes

`slotImpl` answers "which function implements this slot for this class",
and it did so by scanning the whole `classDecls` LIST at every step of the
inheritance chain — inside `for each class do for each vtable slot`. So it
cost O(classes^2 x slots): **1.34 s of a 21 s fpp.base build, 19% of the
entire emission phase**, for lookups that are a dictionary.

It is indexed by name now, and `chainOf` / `subclassesOf` are memoized.
Two details the index must preserve, or it changes the program:

* a name maps to a LIST of declarations, not one. Two can share a name (a
  stamped clone beside its origin) and the walks are `tryPick` — the first
  that ANSWERS wins, which is not the same as the first that MATCHES, so
  keeping only the first declaration silently drops the second's answer.
* `subclassesOf` returns declaration order, and falls back to `[n]` for a
  name that is not a class at all (an interface). Filing each class under
  every ancestor, in order, reproduces both.

Emission went 6.96 s -> 5.87 s with the wasm byte-identical. Worth looking
for the same shape elsewhere: a `List.tryPick`/`List.filter` over a whole
declaration list, called from inside a loop over that same list.

## The .NET collections, and the two rules that shaped them

`ResizeArray`, `Dictionary`, `MutableHashSet` and `StringBuilder` live in
the prelude and are exercised by `stdlib/dotnet.fpp`. That file is a MANUAL
check, not a gate: nothing in `run-gates.sh` runs it, and running it under
`dotnet fsi` needs shims for `print` and for `MutableHashSet` (F# spells
that one `HashSet`). It prints 142 lines as of this writing — an earlier
version of this paragraph said 111 and asserted a gate that does not exist. Two limits decided their shape, and both
will bite anyone extending them:

* **A generic class that implements an interface is monomorphized.** A
  vtable member keeps the canonical all-anyref signature, so it is never
  specialized and would read a packed `int[]` field as uniform. Each
  instantiation is therefore a SUBCLASS carrying its own vtable, and the
  class' constructor is forced into stamping so there is somewhere to hang
  it. Two traps if you touch this: an instantiated subclass must not claim
  ownership of its base's field names, and a member's quantified variables
  are NOT the class' — find the class' parameters positionally, through the
  receiver type.
* **A user type whose name matches a prelude type MERGES with it.** That is
  why the mutable set is `MutableHashSet`: the acceptance corpus ports a
  `HashSet` of its own.

Extra members exist that .NET does not have (`Reserve`, `SlotOf`, `Rehash`,
`KeyArray`) because there is no working `member private` convention here.
They are implementation, not surface.

## A library must ship its TABLES, or it is only good for functions

`.fppir` carried exports, schemes and decls. That is enough for a plain
function and nothing else, because everything that makes a TYPE usable lives
in tables the consumer never received:

* a class declared in the library (`class Real<'a>` in fpp.base) put its
  instances in the producer's class table, so the consumer met
  `$class:Real:Pi:float` — a marker naming an instance member — with no
  instance to resolve it against. The backend stubbed the enclosing
  function, and the program trapped at whichever global initializer touched
  it first. `--strict` named it; an ordinary build did not.
* `fields` is where a type MEMBER is found, so `a.Dot b` on a library V3d
  had nowhere to resolve either.

`fppir2` carries classes/instances, fields, ifaces, bases, impls, implTys,
structTypes, ctors and aliases; `fppir1` still loads with the old limits.
Three rules the producer and consumer have to keep:

* the producer ships only what the LIBRARY declared. `ProjectResults` is
  project-wide and holds the prelude's entries too — shipping those has a
  consumer overwrite its own prelude with re-numbered copies of itself. The
  prelude snapshot's key set is exactly what to subtract, EXCEPT for
  instances, which are filtered by their own `Path`: a library may add
  instances to a PRELUDE class, and those are precisely the ones a consumer
  cannot rediscover.
* the consumer merges tables only where the key is FREE, so a project still
  wins over its libraries — the same precedence it had when the library was
  referenced by source. Instances are the exception again: they REGISTER,
  because a class may be extended by library and project both and selection
  ranks the whole candidate list.
* a list section is VARIADIC (`(d decl decl ...)`) and a table section is
  not (`(fields <map>)`). One accessor for both, unwrapping a single child,
  silently splices a one-decl library's decl children in place of the decl —
  which presented as a one-function package failing to resolve its own name.

Two traps in writing it, both self-host and both invisible to the .NET
build: `{ emptyLib () with ... }` — copy-and-update over a CALL — is not in
the subset, and reaches Lower as an unresolved `BraceExpr` ("not lowerable:
computation/sequence body", naming no line). Spell the record out. And a
record that must be built in full is the only thing stopping a new table
from silently not shipping.

The playground referenced fpp.base as 22 SOURCE files because of all this.
It references `lib/fpp.base.fppir` now: 16.6 s against 19.8 s, `--strict`
clean, same output.

## A package's IR names type variables by the PRODUCER's ids

A class or operator marker spells its variable by ID, inside a NAME —
`*@#1`, `$class:Num:One:#1`. That is TEXT, not a `Type` node, so decoding an
`.fppir` rewrote the schemes (`varById` hands out fresh ids) and left every
marker naming ids that belong to nothing at the consumer. The stamper's
substitution then had no entry: a packaged
`let sq (x : 'a) : 'a when Num<'a> = x * x` kept `*@#1`, and `sq 3` answered
0 while `sq 1.5` answered 1.5 — the same two files built as ONE project were
right, which is what made it look like a package-system bug rather than a
naming one. `Serialize.remapDeclMarkers` rewrites them with the same mapping
`varById` used.

The shape to remember: a type variable that appears inside a STRING is
invisible to every pass that rewrites types. Two bugs in this file are that
same shape (see the class-constant section below), and both were found by
dumping Core and reading a `#` that should not have survived.

## An explicit type argument on a static member was DROPPED

`V3<int>.ZeroV` stamped at `$ref` and trapped, while `let z : V3<int> =
V3.ZeroV` worked. The static-access path finds its owner with `headIdent`,
which walks `Comparer<int>.Instance` down to the type TOKEN — and keeps only
the name. The class parameters were then freshened, the specialization demand
recorded those fresh variables, and the stamper settled them at `$ref`.

The written arguments are read off the head's `TyParams` node now and used
for the demand DIRECTLY. Using them to pin the substitution is not enough:
that substitution is keyed by the FieldInfo's parameters, while the demand is
built from the definition scheme's quantified variables — a different set, so
the pin was invisible to it.

## A member and its `when` may be written in either order

`member v.Dot (o : V3<'a>) : 'a when Num<'a>` parsed; `static member ZeroV
when Num<'a> : V3<'a>` did not, and reported "unexpected token at top level"
four times for one member. The signature parser took the ascription once,
then the constraints, and stopped — so a return type written AFTER the
constraints was left for the top-level loop. The two alternate now.

## The CLASS spelling of a struct is a value type too

`[<Struct>] type V3(x, y, z : float)` is the other way F# writes a value type,
and its storage IS the constructor's parameters — the generated constructor
body already builds an `ERecord` of exactly those fields. But the inline
layout was computed for records only, guarded by "not a class", so a
struct-class never got a `RecPod`, `structAbiOf` answered None, and the whole
by-value ABI was unreachable for that spelling: every construction allocated,
64 bytes an iteration where the record spelling allocates none. That was the
whole of its ~10x (1723 ms -> 495 ms on its benchmark, KNOWN-ISSUES #11).

It joins on STRICTER terms than a record, and each condition was learned by
breaking something:

* **no type parameters, no base, no interface implementations.** A
  ref-carrying or dispatched struct-class reaches the runtime as an interned
  SHAPE rather than a class instance, and an interface call on it then finds
  no vtable row — the adaptive suite failed with `no vtable entry (tid …)`.
* **every field a scalar**, for the same reason: the shape a ref field
  produces is what the dispatch lands on.

The flag is decided in Lower, where the declaration is still visible, because
it also decides SHAPE INTERNING for the type everywhere — setting it in the
backend's layout pass alone is not enough, and setting it unconditionally
breaks dispatch. `noalloc-gate.sh` covers the shape.

## An associated type is a FUNCTION of the class arguments

Instance selection is unique, so `Mul<'a,'b>.Result` names ONE type for a
given 'a and 'b. Nothing said so: every constraint minted its own fresh
result variable, and while the arguments were still variables no two of them
were ever brought together. The body of `instance Mul<M33<'a>, V3<'b>>` typed
its nine products at nine unrelated variables and its six additions at six
more, and the STAMP can only substitute what the head names — so every one of
them stayed symbolic in the clone. An unresolved arithmetic marker falls
through to the INT default, so a float matrix times a float vector did integer
adds over bit patterns.

`pinAssoc` (Infer, at `addWanted` and again over the pool each pass) unifies
the associated types of any two constraints that share a class and arguments.
The key renders arguments IDENTITY-PRECISELY (`Classes.dumpTy` prints a
variable by id) — `typeString` would collapse two different 'a into one key
and merge constraints that are not the same. Posing and re-scanning are both
needed: an argument that was a variable at pose time may have settled since.

The second half is the projection variable the head does not name. The class
member's own scheme says WHERE the projection sits in the member's type, so
substituting the use's settled arguments and Result into that shape gives a
concrete type to match the INSTANCE member's scheme against — and the match
binds the body's variables structurally. They ride the stamp as NAMED entries
(`#42=float`) beside the positional ones, split off in Link before anything
positional reads them (`substScheme` demands the list match `Quantified`
exactly) and applied as the clone's explicit substitution.

MATCH THE INSTANCE MEMBER'S OWN SCHEME, not the instance's declared
associated type. The declaration's `type Result = ...` is typed with its own
copy of the head variables while the member bodies get another, so binding
through the declaration resolved a variable no body ever names — the fix
measured as doing nothing, twice.

WHAT IS STILL BROKEN, and is now REJECTED rather than wrong: an operand whose
type is a projection the head does not determine at all. The second addition
of `x*a + y*b + z*c` takes the first addition's result — type
`Add<Mul<'a,'b>.Result, Mul<'a,'b>.Result>.Result` — knowable only in the
clone, and nothing re-solves an instance body's constraints per stamp. A
clone is ground, so a marker still naming a variable there has nothing left to
resolve it; Link reports it. `tests/known-issues/instance-body-projection.fpp`
holds the repro and four `ptest`s in ClassTests name it.

THE REJECTION IS ARITHMETIC-ONLY, and the hkt gate is why. `=`, `<>` and the
orderings fall back to the generic STRUCTURAL walker, which is the right
answer for any type — rejecting a symbolic `=` inside `eval$int` turned a
working program into a build failure. Arithmetic has no such fallback: it
lands on the int default and is simply wrong.

## A function reaches a call through a NAME, and the name may not hold code

Four bugs in one family, all found by the fpp.dom library work, none of which
said anything under `--strict`.

* **`let g = f` then `g ()` ran NOTHING.** Dead-code elimination decides
  whether a top-level statement has effects to deliver by following the callee
  NAME into `calleesOf`. Reading a name is pure whatever it holds, so a binding
  whose body is not a lambda contributed no effects — `g` looked pure, the
  statement was not a root, and f, g and the call were all deleted. The
  `EApp (EVar v, _)` edge now asks whether `v`'s body IS a lambda; anything
  else is the "computed callee" case one indirection along and takes the same
  conservative answer. It can only keep code.
* **a reassigned binding was inlined at its INITIAL value.** `let mutable
  action : unit -> unit = fun () -> printfn "old"` is an ordinary lambda-valued
  DLet, so the inliner copied the body to every call site and the later
  `action <- ...` wrote a global nothing read. It printed "old" after the
  assignment — the program ran the code it was written to replace. The BACKEND
  already had an `assigned` set (it gates the DLet-as-function registration);
  `inlineCalls` runs before it and had none. `let inline` does NOT override
  this: the marker relaxes the size and budget tests, never a soundness one.
* **an extension landed on another module's type of the same name.** A second
  declaration of a name at the same arity gets a decorated identity (`Event@2`)
  — and `type X with` is exempted from the decoration, correctly, because an
  extension must not mint a second identity. Taking the BARE name for it is
  what was wrong: once `First.Event` and `Second.Event` both exist, the bare
  name belongs to whichever was seen FIRST, so Second's extension members were
  added to First's type. `Second.Event(12).Extended` resolved to nothing,
  reached the backend as a bare field and trapped on `unreachable`. An
  extension now resolves against its own MODULE's declaration of the name —
  the module is the only thing that can say which one, because the parser
  collapses a dotted type-declaration name (`type Second.Event with`) to its
  last segment before any of this runs, which is why qualifying did not help.
* **a named argument to an optional parameter inferred the OPTION.** The wrap
  test asks "does the value fit the option but not the inner type", and against
  a type that is still a VARIABLE both trials succeed — so it answered "do not
  wrap" and the variable then unified with `Option<bool>`. `let make blocked =
  D.Before(cb, preventDefault=blocked)` rejected `make true`. A named argument
  names the INNER type (`?name=` is the pass-through spelling), so an open
  value type at a named slot wraps.

And the overload half of the last one: **a FUNCTION argument was not a
discriminator.** The pick that decides whose LABELS to read compared parameter
types with a `| _ -> true` catch-all that `TFun` fell straight through, so
`string -> bool` and `string -> unit` were indistinguishable and the lookup's
own first answer won. `D.Before((fun _ -> ()), preventDefault=true)` chose the
bool overload and was rejected "bool vs unit" — while the same call WITHOUT
the label picked correctly, which is what made it read as an optional-argument
bug rather than an overload one. Compared structurally now, keeping the rule
that only a DEFINITE clash rejects and a variable anywhere still fits.

`suites/fnvaluebinding.fpp` and `suites/namedoptionalarg.fpp` pin the four
single-file shapes against the fsi oracle; the extension collision is
multi-file and lives in `tooling/crossfile-gate.sh`.

## A gate that runs TWICE runs CONCURRENTLY

`run-gates.sh` registers every `tooling/cback/*-gate.sh` by GLOB, and three of
them had a `gates+=` line of their own as well. Two copies of one gate then run
at the same time under the job runner — and `native-selfhost-gate` emitted into
ONE FIXED directory (`/tmp/fpp-native-selfhost`) whose `build.sh` compiles
`ls fppmod_*.c`. So the two copies wrote each other's translation units while
the other was mid-build, and the link came back with 383 undefined
`f__blam…` symbols — every one of which a normal build defines.

It read as a miscompile that came and went with the prelude's LENGTH, which is
the oldest false trail in this repo (see the retired
prelude-offset-collision note). It was two jobs in one directory.

Three things, all of which were wrong on their own:

* the duplicate registrations are gone — the glob is the registration, and a
  `gates+=` line belongs only to a gate that lives somewhere else;
* the emit takes `FPP_SELFHOST_OUT` and the gate gives it a per-run directory,
  which is also EMPTIED of `fppmod_*` first: `ls fppmod_*.c` must only ever see
  what this run emitted;
* `build.sh` is GENERATED now. It had been written by hand once and left in
  the fixed directory, so the gate depended on a leftover — on a machine that
  had never run the self-host interactively it would have failed outright,
  which is exactly what happened the moment the directory changed.

Verified by running two copies of the gate concurrently: both green.

## An overload is chosen through the INHERITED base, and widening RANKS LOWER

`CVal<string>` inherits `AVal<string>`, and a builder declares
`Yield(AVal<seq<Attribute>>)` beside `Yield(AVal<string>)`. Neither fitted —
plain unification refuses `CVal` against `AVal` — so the candidate set came out
EMPTY and declaration order took the FIRST. The committing path then widened it
by NAME and paired the arguments positionally, so `string` (which widens to
`seq<char>`) met `seq<Attribute>`: **"Attribute vs char"**, at a synthetic
offset naming nothing in the source.

Widening is COMMITTING-only on purpose, and Types.fs records why: letting a seq
subsume into a HashSet parameter made the wrong `Overlaps` overload fit. That
is the UNSAFE direction — an argument widening into a MORE SPECIFIC parameter.
This is the other one, where the parameter is the SUPERTYPE, and it is safe for
the same reason the contravariant domain above is.

Two things make it correct, and each was a separate round:

* **the DECLARED instantiation, not a name-only guess.** `subsumeHook` ends
  with "the value widens, the arguments stay the interface's own business",
  which answers the parameter unified with ITSELF. Committing, that is fine.
  In a TRIAL it makes EVERY candidate of the right constructor fit — both
  Yields scored 0 — which is the same wrong answer by another route.
  `declaredAncestor` walks `implTys` and `bases`, substituting at each step,
  and has NO fallback: `CVal<string>` answers `AVal<string>`, so the seq
  candidate stays correctly rejected.
* **a widened fit RANKS BELOW an exact one.** `M(Base)` beside `M(Derived)`
  given a Derived fits both once widening is allowed, and an exact fit binds no
  variables — so both scored 0 and declaration order handed it to `M(Base)`.
  `suites/overloads.fpp` caught that immediately. Adapted candidates carry a
  penalty; among themselves they compete as before.

## A function argument's DOMAIN is contravariant, in the SAFE direction

A lambda whose body calls a helper taking the BASE type IS a `Pointer -> unit`,
and unification demands equality — so neither `OnTap(Tap -> bool)` nor
`OnTap(Tap -> unit)` fitted it. Both overloads return bool, so nothing else
could tell them apart, and the FIRST won by declaration order: rejected
"bool vs unit". `fun e -> ()`, `fun e -> true` and an annotated
`fun (e : Tap) -> ...` all worked, which is what made it look like a callback
problem rather than a variance one.

The callee only ever passes the PARAMETER's own type, so a lambda whose domain
is a SUPERTYPE of it fits. THE OTHER DIRECTION STAYS REFUSED and is a different
thing entirely: `(<>) "a"` is `string -> bool` and cannot stand where any `obj`
may be passed — that is the unsafe direction this file already records, and the
source is adapted there rather than the compiler.

Both halves need it: the overload TRIAL adapts the demand before scoring (the
same place trailing optionals are padded), and `unifyArg` accepts the
supertype domain afterwards. Fixing only the trial picks the right candidate
and then rejects it.

## An abstract signature may LABEL its parameters

`abstract Capture : state : obj * pointerId : int -> unit` is F#'s spelling,
and the labels are documentation exactly as a union case payload's are. The
signature loop met `state`, took it for the whole type, stopped at the `:` and
went round again — producing THREE types where the member has one. The member
kept the last of them (`int -> unit`) and every call was rejected
"int vs obj * int". `parseCasePayload` already had the label rule; a signature
type is that plus the arrow.

## `System.Object` is `obj`

The constructor reached the backend as an unresolved `System` and was stubbed,
so a program that spelled it out built clean under `--strict` and TRAPPED. The
ReferenceEquals/Equals statics beside it were routed in LOWERING — but nothing
TYPED them, so the result was a free variable that defaulted to int. `%b` of it
printed correctly (the value is a 0/1 word either way) and `string` of it
printed "0": two spellings of one thing disagreeing, which is the shape this
file keeps warning about. Typed `bool` now, and the constructor lowers to
`obj ()`.

## A constructor has PARAMETER NAMES too

`X(p = v)` reads two ways in F#: a NAMED ARGUMENT when `p` is a parameter of
some constructor of X, and an object-initializer assignment to a settable
property otherwise. Only the initializer reading was implemented, so EVERY
named constructor argument was rejected — and the two readings fail
differently, which is why it looked like two unrelated bugs:

* where the name is not a field, `Location has no field value`;
* where it IS one — a primary constructor's parameters are fields — the label
  had already been typed as an equality COMPARISON, so it read `int vs bool`
  and `unbound value 'a'`.

The parameter reading wins where both could apply, as in F#: a parameter is
what the constructor DECLARES, a settable property merely what the object
happens to expose.

TWO PATHS RESOLVE A CONSTRUCTION, and both needed the reorder. A type with
only a primary constructor goes down the ordinary application path, where a
synthesized `FieldInfo` (the constructor's scheme plus its parameter names) is
all the existing named-argument machinery needs. A type with its own `new` is
resolved by `ctorChoice` instead — selection there has to record WHICH
constructor ran — so it reorders for itself. Both emit the same `$call:` spec
a named METHOD call does, and lowering knows nothing about constructors.

Three details, each of which cost a round:

* **`(a, b)` is a ParenPat wrapping ONE TuplePat**, where `(a)` wraps the
  pattern directly. Reading the ParenPat's children gave `[""]` the moment a
  constructor took two parameters, so every multi-parameter one looked
  nameless and fell back to the initializer reading.
* **the spec is keyed at the first token of the first ARGUMENT node** — the
  paren, not the element inside it. A token deeper and lowering never finds
  it, so the label reaches the backend as an unknown value.
* **`G<int>(first = 1)` writes its type ARGUMENTS**, so the head is an
  application whose last identifier is `int`. The type's name is the FIRST
  one; taking the last looked the constructor up under `int`.

`suites/namedctorarg.fpp` pins nine shapes against the fsi oracle: named,
reordered, mixed with positional, primary, secondary, two constructors, and
generic with written type arguments.

### The OTHER reading: `T(Prop = v)` assigns through the SETTER

A settable property is not a field, and the initializer syntax exists FOR
properties — so writing a raw field of the property's name found no such field
and the module trapped on `unreachable`, clean under `--strict`. `member val`
and an explicit `with get, set` were both affected. A `val mutable` FIELD is
the one case the old shape was right for, and it still takes it.

THE POSITIONAL PREFIX IS THE CONSTRUCTOR CALL. F# reads `R(5, Extra = 9)` as
"construct with 5, then set Extra". Only the all-labels form was recognised, so
the mixed one went to the constructor path and its label typed as an equality
comparison; and lowering passed `unit` to the constructor regardless, which for
one taking arguments cannot build at all.

WHICH READING APPLIES IS DECIDED BY THE LABELS AND THE COUNT, and getting that
wrong breaks the other feature: requiring EVERY element to be labelled before
consulting the constructor's parameters made `M(1, b = 3)` — a mixed
named-ARGUMENT call — look like an initializer, and `b` was reported as a
missing field. The test is: the labels name parameters of a candidate that
takes the written element COUNT. That is what separates `M(1, b = 3)`, which
fills both of M's parameters, from `R(5, Extra = 9)`, where `Extra` is no
parameter of R at all.

`suites/objectinitializer.fpp` pins ten shapes, the mixed ones included.

## A type we have MEMBERS for is a type we know

The missing-member check consulted four registers — `knownTypes`,
`recordsReg`, `structTypes`, `unionCasesReg` — and all four are filled while
walking THIS FILE's declarations. So every PRELUDE type fell straight through:
`m.Nonsense` on a Map, a list, a string or a HashSet compiled clean under
`--strict` and then TRAPPED, while the identical misspelling on a user record
is reported. `Map.Count` is how it surfaced (fpp.base snags) — F# has the
member, this prelude did not, and the access died at run time saying nothing.

The member table is the evidence: if it knows what a type declares, it can say
what it does not. Safe under the empty-prelude dogfooding gate for the same
reason the `Num` test beside it is — with no prelude there are no entries, so
nothing is knowable and nothing is reported.

IT FOUND TWO MORE THE MOMENT IT WAS SWITCHED ON, which is the point of turning
a silent trap into a diagnostic: the adaptive port calls
`GC.WaitForFullGCComplete` and `GC.GetTotalMemory`, and neither existed here.
Both are implemented now (`GetTotalMemory` returns int64, as .NET does — the
callers subtract two readings). `Map.Count` and `Map.IsEmpty` went in beside
them.

## An assignment in a CE body is a statement, probe or no probe

With no `yield` anywhere, a bare expression in a computation-expression body
is an implicit yield UNLESS the probe typed it and found it has no value. The
probe types the body's TOP-LEVEL items — so an item inside a `try`, a `while`
or a `for` answers false to `statementAt` for want of having been looked at,
and `final <- final + 10` beside an implicit `"try"` in the same block went to
`Yield`, which takes a string. "string vs unit", reported at a synthesized
offset naming nothing in the source. The EXPLICIT spelling of the same body
always worked, which is what made it read as an implicit-yield rule rather
than a probe gap.

`x <- e` has no value in any reading, so it needs no probe to say so.
`suites/ceimperative.fpp` pins both spellings against the fsi oracle and
demands they agree — if one of them is ever wrong again, so is the other.

## ONE parameter is the bare type, not a one-tuple

Every path that reasoned about a member's parameter list matched `TTuple ps`
and fell through otherwise — so a member with EXACTLY ONE parameter took a
different road at four separate places, and a member with two or more never
showed any of it. That is why the whole cluster read as "optional arguments
are broken" rather than as one shape nobody had covered.

* **selection never padded it.** `static member Teapot(?color : int)` called
  as `P.Teapot()` compared `Option<int> -> int` against `unit -> 'r`, failed,
  and dropped out; the other overload dropped out too, the set came out EMPTY
  and the fallback took the FIRST declaration — `Teapot(color : string)`,
  which requires an argument. Rejected "string vs unit".
* **the reorder never ran.** A single named argument to a single-parameter
  member was left reading as an equality comparison.
* **lowering built a one-tuple.** Both the `$call:` spec and the `$optargs:`
  fill emitted `ETuple [x]` where the callee reads a bare `Option<int>`, so
  the module built and then trapped.
* **and the fill skipped the full-arity call.** An optional given its VALUE
  positionally still has to become `Some v`, and the fill only ran when the
  call left something OFF — which a member with two optionals effectively
  always does. `P.Teapot(7)` was selected correctly and rejected
  "Option<int> vs int".

REBUILDING THE DEMAND WHEN NOTHING CHANGES IS NOT A NO-OP. Taking the
full-arity case unconditionally replaced `result` with a freshly built type
and the corpus fixpoint went out of bounds — 8 gates red. It is taken only
when some argument really has to be wrapped.

Two more from the same cluster, neither about arity:

* **a named argument must not REPORT as a comparison.** `t = 8` reads as one
  until the reorder runs, and the demand already masked its bogus `bool` —
  but the TYPING that produced it had already spoken. With a value of the
  label's own name in scope it spoke loudly: `let color = "red"` beside
  `P.Teapot(color = 3)` reported "string vs int" at the 3, naming a
  comparison nobody wrote. That pass's diagnostics are rolled back now
  (`vecTruncate`); the reorder types the same nodes a moment later, and the
  ordinary argument loop reports when no reorder runs.
* **a paren carrying an ASCRIPTION is a leaf.** `(e : T)` is a ParenExpr whose
  type sits beside the expression as a non-exprish child, so the element walk
  descended through it and threw the annotation away. A record literal
  resolves by field-name SET, so `({Radius=1.0} : Shape)` typed as `Other` —
  the other record declaring a Radius — and neither overload fitted.

## A record literal's INSTANTIATION comes from its expectation

`{ Value = { Radius = 1.0 } } : Cell<Shape>` told the inner literal nothing.
Each of the outer record's type parameters was bound to a FRESH variable, so
the field type `Value : 'a` expected a variable rather than `Shape` — and a
record literal resolves by field-name set, so the inner one typed as `Other`,
the unrelated record that also declares a `Radius`. Rejected "float32 vs
float", where F# accepts it.

The literal is unified with its expectation moments later in any case;
seeding the substitution from it only makes the instantiation available to
the FIELDS, which is where a nested literal needs it. A wrong expectation
still reports exactly where it did before.

## One call site, ONE instantiation

`InstSites` is consumed as `for off, i in inf.InstSites do dictSet ik off i`,
in three places — so the LAST entry silently wins. An argument is typed more
than once (the member path takes a `dotDemand` before typing the head, and a
nested application does it again), so `print (string (a.Dot b))` recorded the
Dot call FOUR times where `let d = a.Dot b` records it once.

The duplicates are not equal. The names are read at the END of inference,
after everything that could bind them has run, so a component still symbolic
there belongs to an ATTEMPT that was abandoned. The last of the four was
exactly that: `Dot$int$int$#N` collapsed to `Dot$int$int$obj`, a member
returning a BOXED int while the `string` at the call had been resolved at int
and read the box pointer as the value — it printed an address. The producer
now keeps, per offset, the entry with the fewest symbolic components; a site
that really is generic has only symbolic entries and is unaffected.

## Defaulting a constraint DECIDES its associated type

Numeric defaulting skips constraints that mention a declaration-level
variable — a type's own parameter is settled per stamp, never by a guess. The
test read `c.Args` only, and that is not where the decision lands.

`Zero - One` inside a `when Num<'a>` body is `Sub<'z,'o>` whose RESULT is
`'a`. Its ARGUMENTS are ordinary inner variables, so the constraint did not
look declaration-level; defaulting ground them to int, the instance
`Sub<int,int>` then fixed its Result — and that Result was the type's `'a`.
Deciding the constraint decided its projection.

The damage travelled sideways, which is what made it hard to see: a
`member v.Sign` calling a constrained generic let froze the parameter for
EVERY member, so the unrelated `member v.Length when Floating<'a>` rendered
`Floating:sqrt:int` and trapped on any receiver, and deleting `Sign` made
`Length` correct again (KNOWN-ISSUES #2). `declLevel` now reads the
associated types as well as the arguments.

The rule to keep: **a constraint is declaration-level if deciding it would
decide a declaration variable** — through its arguments or through anything
it projects.

## prune's PATH COMPRESSION was invisible to the trial log

`prune` re-pointed each variable it walked straight at the representative, and
the note beside it argued this needed no undo record: the compression aims a
variable at the SAME representative it already had, so a rollback leaves it
pointing where it should either way.

That holds only when no rollback happens in between, and overload resolution
rolls back constantly. The sequence that breaks it:

    v3 -> v1                     an ordinary tie (a parameter to its annotation)
    trial: v1 -> X               RECORDED in the trial's undo log
    prune v3  =>  v3 -> X        compression, recorded NOWHERE
    undoTrial: v1 restored free  the log knows only about v1

`v3` still points at `X`, so the tie between `v3` and `v1` is gone — severed
by a write the undo log never saw. Nothing looks wrong from any angle the
obvious probes take: no link-changing entry in the trail, no variable copied,
no scope entry rewritten, one `inferLet` call, one `namedVar` creation.

What it cost: a binding's PARAMETER and its own RETURN ANNOTATION were the
same variable when its body started and two different variables when it
ended. The scheme then quantified both, and
`let f (t : 'a) : 'a when Num<'a> when OfInt<'a> = t * t * (OfInt 3 - OfInt 2 * t)`
stamped `$float$int` with its operators substituted through the wrong
variable to the bare INTEGER defaults (KNOWN-ISSUES #3's second half).

Compression is gone; `prune` follows the chain. It costs nothing measurable —
the full gate suite runs in the same time — because these chains are short.

Two lessons worth more than the fix. A union-find with an undo log has
exactly one rule: **every write to a link is recorded, including the ones that
"cannot matter"**. And when a measurement is impossible under your model of
the code (a variable pruning two ways with nothing writing to it), the model
is missing a writer — look for the write that is deliberately not logged.

## A class constant baked its marker BEFORE the variable was unified

`t * (One - One * t)` in a `when Num<'a>` body trapped, while the same body
with the constant bound first — `let one : 'a = One in t * (one - one * t)` —
answered correctly. Two spellings of one thing disagreeing, and the working
one is the longer.

The stamped clone kept `$class:Num:One:#4`. The constant is typed with a FRESH
variable that unifies with `'a` only afterwards, so the marker string was
rendered before the two became one, and neither spelling the substitution
knows (`prunedId qv` and `qv.Id`) matches `#4`. `typeConName` prunes, so this
is not a missing prune — it is a string baked at the wrong moment.

The leftover is now mapped at stamping by the marker's CLASS: the scheme says
which variable `Num` applies to, and that variable's position picks the
instantiation. Two things about the rule, both learned by breaking something:

* never map by POSITION or by "there is only one type parameter". A body can
  nest a generic lambda whose variables are its own, and mapping those to the
  instantiation left a vtable slot unresolved in the adaptive suite (`no
  vtable entry (tid 228 slot 795)`).
* every constraint for the class must AGREE on the variable, not be unique. A
  body mentioning a constant repeatedly carries one constraint per occurrence
  until they merge, so demanding exactly one left the NESTED spelling
  (`One - (One - (One - One * t))`) unresolved.

`tooling/classconst-gate.sh` pins it — a gate rather than a conformance suite
because there is no oracle: F# has no `Num` typeclass, so `dotnet fsi` cannot
type-check the file at all.

The TWO-type-parameter shape (`when Num<'a> when OfInt<'a>`, stamped
`$float$int`) works as well: `classconst-gate` covers it among its twelve
cases, and `t / OfInt 2` answers 1.5 at float and 1 at int — the division
that would expose integer defaults. This paragraph recorded it as broken;
re-checked 2026-09-02.

## `string x` honours an overridden ToString — for a record

`string x` lowered straight to the Show class' `str`, which prints the
structural form, so a type that overrides `ToString` printed its record shape
from `string x` while `x.ToString ()` beside it answered correctly. Two
spellings of one thing disagreeing is the shape to watch for. The override is
an ordinary member, so the project member index finds it by owner
(`tn + ".ToString"`) and the call goes there instead.

A CLASS with an override answers correctly too, as of the member-index work
— `string c` on a class overriding ToString renders through the override.
(This paragraph used to record it as broken; re-checked 2026-09-02.)

## A nested [<AutoOpen>] module opens with its parent

`open Base` injected only Base's DIRECT members: the injection skips any name
whose remainder still contains a dot, so `Base.Ops.dot` from a nested
`[<AutoOpen>] module Ops` was never brought in and the consumer file reported
`dot` unbound. The attribute worked within its own file and nowhere else.

The auto-opened module is recorded in the EXPORTS table under an `"autoopen "`
prefix — the way `"type "` already keys type definitions there — because
module-level state would be shared by two workspaces type-checking at once.
`open` then injects the members of every auto-opened submodule as well.

## Qualification, and the first-identifier trap

`Impl.Node(k, v)` must mean what `Node(k, v)` means. It did not: constructor
overload selection searched the head for the FIRST identifier, which on a
dotted name is the MODULE, so a qualified call never reached selection and
took the primary constructor whatever its arity — and the mismatch surfaced
far from the call.

The rule: a dotted head is named by its LAST segment. Infer and Lower must
agree on which token they key by, or inference chooses one constructor and
emission calls another.

The same mistake hid in two places, and the second needed BOTH sides fixed:
a static member through a qualified type (`Inner.Box.Make`) bound in
inference but emission still built a closure over it, so it type-checked and
trapped. If you change one side, change the other.

**A type name declared at several ARITIES is now split** the way .NET splits
it: `IOpReader<'D>` and `IOpReader<'S,'D>` are `IOpReader` and `IOpReader`2`.
The first arity seen keeps the plain name; a use's WRITTEN type arguments
pick the variant, a bare constructor call chooses by argument fit across all
variants, and Lower learns a decl's decorated name via a `$tyname:` marker.
Same-name-same-arity across MODULES still merges — the port renames those
when private (see DIVERGENCES.md).

**A constructor scheme quantifies its DECLARED parameters first.** freeVars
order is encounter order, and `H<'S, 'D>(x : voption<W<'D>>, ...)` meets 'D
first — while the explicit application `H<'S, 'D>(...)` pins positionally
against scheme order. Crossed pins collapsed 'S into 'D, every History
constructor read Traceable<'a, 'a>, and NOTHING errored at the declaration —
it surfaced as "no constructor accepts these arguments" at every call.

**Types are keyed by BARE NAME**, so `IVal` and `IVal<'T>` share one entry.
`and IVal<'T> = inherit IVal` therefore recorded a type as its own base, and
the member walk never ended — a SHALLOW stack at 100% CPU, because the
recursion is a tail call. Both the record and the walk now refuse a cycle.
The same conflation still merges a nested private `Traceable<'T>` with a
global `Traceable<'S,'D>`; keying by name AND arity is the real fix.

**The extension-on-an-alias remap must not fire for the abbreviation's own
declaration.** Abbreviations are pre-registered before declarations are
walked, so `type MultiSetMap<'k,'v> = HashMap<'k, HashSet<'v>>` found ITSELF
in the alias table, took the name `HashMap`, and re-registered the alias
under it — after which every `HashMap<K, V>` in the project expanded with a
HashSet around its value type. Sixty-five diagnostics from one poisoned
entry, and none of them pointed anywhere near it. The tell was a HOVER on a
parameter disagreeing with its own written annotation — when those disagree,
suspect the alias table first.

The remaining 35 `List.tryFind (fun t -> t.Kind = Ident)` lookups in Infer
and Lower were audited as a group: all safe. Each is a binder/declaration
head (unqualifiable), an IdentExpr-guarded site (a dotted head parses as
DotExpr and takes a tryLast path), or a TypeDecl name. Two invariants carry
that conclusion, so guard them: `tokensOf` reads DIRECT children only —
switching a site to the recursive `Green.tokens` re-opens the trap — and
the parser collapses a dotted type-declaration name
(`type System.Threading.Interlocked with`) to its last segment, which is
the single point protecting every TypeDecl site.

## Overload resolution, and why it cannot be approximated

Selection unifies each candidate against what the call asks for and UNDOES
the attempt (`Types.unifyTrial`). Two things make that answer correctly, and
both were missing while two rounds of heuristics were tried in their place:

* the undo log is **threaded through the unifier**, never module state. Two
  workspaces type check at once under Expecto, and a trial that recorded —
  then undid — another thread's ordinary unifications corrupted both. It
  presented as five unrelated tests failing differently on every run, and as
  passing when reproduced alone.
* a type parameter a binding WRITES is **rigid** inside its body. The body
  must work for every instantiation, so a candidate may not decide that `'K`
  is `Cmp<'K>` to make itself fit. The flag is consulted only inside a trial.

An overloaded MEMBER is chosen at the application, with the arguments typed
first: that is the only moment the caller's parameters are still rigid, and
by the time an application has constrained the result the binding has been
generalized. The demand informs the CHOICE only — the chosen member is still
unified through the path that widens arguments, or `hs.UnionWith [ 5; 6 ]`
stops accepting a list where a seq is declared.

If you are tempted to approximate this again: the test is a call whose
argument types are still VARIABLES. Every candidate looks equally good there,
and that is the whole problem.

## Pattern identifiers

An identifier in a CASE pattern that starts with an uppercase letter names a
union case; it never binds. F# technically binds it (with warning FS0049) if
no case resolves, and this compiler's own source did exactly that once — a
list pattern `[ inner; GNodePat ]`. That is the shape to avoid: name pattern
binders in lowercase.

The strict rule applies only in match/try clauses. A `let`, a parameter or a
`for` still binds whatever name it is given, uppercase included.

## F# shape that keeps biting

`| None -> <rest>` swallows everything after it. Twice this silently moved
shared tail code into one branch — once skipping a type conversion, once
failing to advance a loop and hanging the compiler. Parenthesise a `match`
whose arms are statements and whose result continues below.

`if c then match ... with ... else e` is the same trap wearing a hat: the
`else` lands inside the last arm. The .NET build accepts it and the SELF-HOST
traps, which is a long way to travel for a missing bracket. Write the match
LAST — `if not c then e else match ...` — rather than parenthesising it.

**A builtin conversion is emitted at its APPLICATION.** `string` and `int`
are not functions in the emitted code, so `List.map string xs` used to leave
the bare name for the backend to stub — green build, trap when reached. It
now eta-expands: inference records the SOURCE kind at the bare identifier
(the same channel an application uses) and Lower wraps it in a lambda.

The conversion NAMES are a hand-copied list, and there are FOUR copies of it
— bare-value and applied, in each of Infer and Lower. A name added to three
of them types and then reaches the backend as an unknown. This is why the
alias spellings are canonicalized (`canonTypeName`) rather than appended:
`double` is `float` before any list sees it, so no list grew.

**A scalar's two spellings are ONE type, and a DIAGNOSTIC uses the one you
wrote.** `int`/`int32`, `float`/`double`, `float32`/`single`, `byte`/`uint8`,
`sbyte`/`int8`, `uint32`/`uint`. Each spelling used to become its own nominal
type, so `let (b : byte) = (a : uint8)` was a type error, `let n : int32 = 1`
annotated a type no backend knows, and `int32`/`uint`/`double`/`single` were
unbound as CONVERSIONS.

The alias SURVIVES inference and is canonicalized at the BOUNDARY, which is
`Types.typeConName`/`instConName` — every consumer downstream (stamping,
class ids, layouts, the marker strings in InferResult) names a type through
those, so one change covers all of them. Canonicalizing earlier, where a
written name becomes a type, is the obvious-looking place and it is wrong:
messages then name a type that is nowhere in the reader's file. fsc echoes
the written spelling (`'int32'`, `'double'`, `'uint8'` — checked), and now so
does this.

Three things have to agree that the spellings are equal, and a miss in any
one is silent:

* `Types.unify`'s `TCon`/`TCon` case, and the widening guard beside it —
  otherwise `byte` and `uint8` simply do not unify;
* `Classes.fs`'s three head matchers (`sameType`, `matchTy`, `compatible`) —
  instance dispatch is by name, so `Mul<double, float>` found no instance;
* the bare `TCon (n, _) -> n` cases in the InferResult block, which build a
  marker string WITHOUT going through `typeConName`. Those left
  `$class:Show:str:double` to reach emission as an unknown, and a `%s` of a
  `double` compiled clean and trapped.

The CONVERSION functions are value names, not types, so they are normalized
where the name is read (`canonTypeName t.Text`) rather than by growing the
list — see the four copies noted above.
`tests/conformance/suites/typealiases.fpp` pins all six pairs across
annotation, signature, element, cast and test;
`tests/conformance/neg/alias-spelling-in-message.fpp` pins the wording.

## An interpolated string IS a printf format

`$"a{e}b"` is not sugar for concatenation, and two things follow that were
both wrong and neither said so. A `%d` before a hole BINDS to that hole —
`$"n=%d{x}"` lowers to `sprintf "%d" x`, which is what makes the specifier
format AND type-check — and `%%` is one literal percent. Left alone, the
specifier printed itself (`%d42`) and the escape stayed a pair (`100%%42`).

Order matters between the two: the specifier scan counts the run of `%` to
tell `%d` from an escaped `%%d`, so collapsing the pairs FIRST turns a
literal `%d` into one that reads as a specifier and eats the hole.

## `a[i]` is indexing, `f [i]` is application

F# 6 dropped the dot. Adjacency is the whole rule and the only thing
separating the two, so the parser takes `[` as an index when it touches the
expression before it, and synthesizes a `.` so the tree is IDENTICAL to the
`a.[i]` form — nothing downstream learns the spelling exists. `[|` and `[<`
are excluded, being an array literal and an attribute list.

F# additionally REFUSES `expr1[expr2]` in argument position as ambiguous
(FS3369); this compiler indexes it. That divergence is deliberate: the
reading it picks is the one the writer meant.

## What a PATTERN may bind, and what an active pattern may be called

Two rules that were missing, both of which had accepted programs answering
for themselves:

* a name binds ONCE per pattern. `match (1, 2) with (x, x) -> x` answered 2
  — the second binder silently won — where nobody means "the last one".
  The check is its own walk, not part of the type walk, because
  or-alternatives share their binder table BY DESIGN (`| A x | B x ->` must
  bind `x` on both sides). There is no OrPat node: `|` is a TOKEN between
  sibling patterns, and it appears parenthesised INSIDE a pattern as readily
  as at the top of a clause — this compiler's own source has
  `(EVar (v, hsch) | EVarI (v, hsch, _))`. So `|` starts a branch, and
  duplicates are an error within one branch only. A record pattern's field
  LABEL is an identifier too, and `{ a = a }` names field and binder alike:
  only what follows an `=` binds.
* `(|A|B|_|)` is not a pattern. A total one answers WHICH case and rides a
  Choice; a partial one answers WHETHER it matched and rides an option; no
  return type is both. Accepted, its cases rode a Choice while every caller
  read an option.

## Anonymous records are a SYNTHESIZED nominal type

`{| X = 1; Y = "s" |}` is F#'s structural record and everything here is
nominal, so the lexer expands it — the same token-level trick interpolation
uses — into an ordinary record of a type it synthesizes, one per distinct
field-name set, declared once after the module header:

    ({ X = 1; Y = "s" } : $anon$X$Y<_, _>)
    type $anon$X$Y<'anon0, 'anon1> = { X : 'anon0; Y : 'anon1 }

GENERIC, so the same labels at different value types stay different types the
way F# has them. SORTED, so writing the fields in another order does not make
a second type. The ASCRIPTION is load-bearing: a record literal resolves by
field-name SET, so a nominal `type Same = { X : int; Y : string }` in the
same program would otherwise capture the literal, and the expected-type rule
is what pins it. The synthesized name contains `$`, which also keeps it out
of the by-label candidate list.

`{| r with X = 7 |}` gets NO ascription, because copy-and-update takes its
type from the base — which meant teaching the owner rule to ASK the base
first. It did not, so `{ r with X = 7 }` was resolved from the written labels
alone and any other record declaring an X could capture it. That was a
latent bug for nominal records too.

Three things about synthetic tokens, each of which cost a debugging round:

* they are laid out by TEXT LENGTH, not one apart. `Name<int>` only reads as
  type arguments when the `<` TOUCHES the name;
* but a GAP is needed after each expansion's closing `)`, or that `)` is
  adjacent to the next expansion's `(` and `f {| .. |} {| .. |}` becomes the
  first argument APPLIED to the second;
* the type form `{| N : int |}` anchors its brackets to the offset of the
  `{` it replaces, rather than living past EOF like the rest.
  `looksLikeTypeArgs` refuses a `<...>` whose tokens are not all on one line,
  and every past-EOF offset reports the file's LAST line — so mixing
  synthesized brackets with the user's own type tokens read as less-than
  everywhere except the last line of a file.

## The upstream NEGATIVE corpus, and what its number is worth

dotnet/fsharp has 473 `E_*` tests; we compile 244 of them. Measured, not
sampled — but the number badly overstates the gap, and every category opened
so far has discounted:

* 3 expect a WARNING, which this compiler does not emit at all;
* 102 carry no inline `Expects` tag, so they are unclassified rather than
  known-bad;
* whole areas are non-applicable by design. All 13 ByrefSafetyAnalysis cases
  are a byref escaping into a DU field or a list, unsound in F# because a
  byref is a stack pointer and fine here because it is a heap CELL;
* some are accepted only because the offending definition is never USED —
  the active-pattern return-type cases compile until something matches on
  them, and then they are rejected at the use;
* the 23 AccessibilityAnnotations cases are not the missing rule they look
  like: basic `private` IS enforced, and they are all the narrow edge of an
  accessibility modifier on an override.

So triage before porting, and prefer the areas where accepting means
ANSWERING WRONGLY rather than merely being permissive. Pattern matching is
that area — it has produced three silent-wrongness bugs here (the qualified
case that lowered to a wildcard, the uppercase binder, and the duplicate
binder above). Its cluster went 32 accepted to 25 on the two rules above.

The corpus is at 227 accepted, from 244. Three rules did that, and the
CHEAPEST by far was the computation-expression one: eleven upstream cases are
a single check, and DataExpressions went from 13 accepted to 2. Look for the
cluster that is one rule before looking for the interesting bug.

## `[<RequireQualifiedAccess>]` is enforced at the USE, not the binding

The attribute used to be parsed and ignored: `let x = Red` compiled on a type
that forbids exactly that, and with TWO such types declaring `Red` the bare
name bound to whichever was declared LAST — silently, at the wrong type.

The obvious fix is to bind the cases QUALIFIED ONLY, the way enum members
already are. It was tried and BACKED OUT, twice over: the bare name still
resolved (something later finds it by name anyway), and worse, QUALIFIED
matching broke — `match c with Colour.Red -> .. | Colour.Green -> ..`
answered the first arm for every value, because the qualified-case path
resolves THROUGH the bare binding.

So the cases stay bound bare and the USE is refused instead. `rqaCaseKeys`
records the case DEFINITIONS (path and offset, not names — another type may
legitimately declare a case of the same name) and `tryRecord` reports a bare
one through `AccessErrors`, the channel that always surfaces because the use
resolved and the declaration merely forbids it. Both positions are covered:
expression and pattern.

PATTERN position is a deliberate DIVERGENCE, and the fsi oracle is what
found it — F# ACCEPTS a bare case there, reading it as a fresh binder, so
the arm is irrefutable and every later rule is dead (warning FS0026). This
compiler has no such reading available: an uppercase identifier in a case
pattern names a case and never binds. Resolving it to the case instead would
give the same program a different meaning than F# without saying so, so it
is refused. DIVERGENCES.md carries it; `neg/rqa-bare-expr.fpp` carries the
expression half, which both compilers reject.

## A control construct needs its builder method

A computation expression is a REWRITE into calls on the builder, so `for`
becomes `builder.For(...)` and means nothing when the builder has no `For`.
F# rejects that (FS0708). Here the rewrite emitted the call regardless: it
compiled clean and the module TRAPPED when the construct was reached — a
compile-time diagnostic arriving at run time, and only on the lines that ran.

The check has to live in Desugar, which is the only pass that knows which
constructs a CE used. It cannot live where missing members are normally
reported, because that diagnostic is gated on `offset < 30000000` and the
rewrite's own tokens sit above 500000000 — deliberately, since blaming a
position the author never wrote is worse than saying nothing. So `CeBuilder`
carries the CE's OWN offset (`At`) plus a general `Has`, and the error lands
on the source.

`unknownBuilder.Has` answers TRUE for everything. A builder that could not be
typed is one the probe failed on, and guessing the other way turns a file
that does not yet type check into a pile of missing-method errors that vanish
once it does.
By contrast the `:?` cluster is permissiveness: `match (x : int) with :?
float` answers "no", which is the sensible reading of a test F# declines to
allow at all.

## Checking the dom stack as SEPARATE files found five more cross-file bugs

The ports concatenate their sources into one file, so nothing had checked
them as a project until the editor did (VS Code checks a file against its
`.fppproj`): 137 errors in the demo's viewer. Each was one-file-works,
two-files-fails, and `tooling/crossfile-gate.sh` now holds a case for each:

* a user `module System` (fpp.dom ports TimeSpan/DateTime into one) hid
  `System.Object` — "module System does not export 'Object'". F# merges
  namespaces; the export check now skips a `System` prefix (Resolve).
* NAMED arguments to another file's constructor read as initializer
  assignments: `ctorParamNames` was per file. Names ride the interface table
  as `$ctorparams:<type>@<offset>` (`setCtorParamNames`/`ctorParamNamesOf`).
* a QUALIFIED use of a module nested in an `[<AutoOpen>]` one
  (`HashMap.computeDelta` in fpp.adaptive's `DifferentiationExtensions`):
  `open` injects direct members only, so the call fell through to the
  prelude's HashMap. `bases()` now tries each opened module's auto-opened
  submodules after it.
* a TYPE-QUALIFIED case (`SceneEventKind.PointerDown`) beside a same-named
  case of an opened type: `typeCases` was per file. Cases export as
  `case T.C` (a key with a space — read by every file in the selective recheck).
* DERIVED Ordered/Show/Arb for another file's record or union: the structure
  registers were per file — "no instance Ordered<Sym>", and `%A` printed `?`.
  `$record:<T>` marks a record (its fields already travel); `$unioncase:<T>`
  names each case's `path:offset`, and `foreignUnionShape` rebuilds the cases
  from the constructor schemes.

Also from the same session: the CLI and the LSP run on a 512 MB-stack thread.
The demo's shader bake overflowed the default 8 MB main stack in lowering, and
macOS caps `ulimit -s` at 64 MB.

## A library OWNS its JavaScript; a browser build is app.wasm + ONE app.mjs

A library whose `[<JsImport>]` externs are implemented in JavaScript declares
that JavaScript (`js <module>` in its `.fppproj`, `asset <file>` for what it
reads; `--js`/`--asset` on a file-list build). `fpp pack` carries each entry
module, every module it imports by a RELATIVE specifier (`Web.jsClosure`) and
the assets under `web/` in the archive; a consumer's `package` line brings
them along. The build writes `app.mjs` beside the wasm: the runtime
(`startApp` in fpp-js.mjs), every contributed module, and the start code —
flattened by esbuild (shipped beside the CLI in the editor packages, like
wasm-merge), else copied under `app.mjs.d/` in folders that leak no
build-machine path. The module protocol (`fppJsx`, `fppVm`, `fppInit`,
`fppReady`, `fppEnv`) is in WEB.md.

Two modules implementing ONE extern is a start-time error naming both: a
merge where the last wins would make the program call whichever module
happened to load later. `jsbundle-gate.sh` runs a packaged library with JS,
a relative import and an asset through both output paths in headed Chromium.
Its fpp calls run under a private HOME — the package cache is `~/.fpp/pkg`,
which `FPP_CACHE_DIR` does NOT move — and pin `FPP_WASM_MERGE` first, since
the dev toolchain is found under the real home.

## The browser workflow lives in Web.fs

`fpp new` / `dev` / `bundle` / `npm` — see WEB.md for the surface. Three
things about it are worth knowing before touching it:

* it depends on NOTHING new. `HttpListener` and `FileSystemWatcher` are BCL,
  and a project without npm packages needs no Node at all, because browsers
  resolve ES modules natively. Node enters only for a bare specifier, which a
  browser cannot resolve, and then only as `npm` and `esbuild`.
* the two attributes are the whole boundary, and BOTH failure modes are
  quiet. Without `[<JsImport>]` an extern is the C import (module "env") and
  the browser refuses to instantiate — the error names `env`, not your
  function. Without `[<Export>]` a top-level function is missing from the
  exports and the page fails at the CALL, long after the module ran. The
  scaffold uses both, and `web-gate.sh` asserts they survive in the emitted
  module.
* the dev server's watcher ignores the build's own output (`app.wasm`,
  `app.mjs`, `app.mjs.d/`), which lands under `web/` — watching it rebuilds
  forever.

`sprintf` is not usable for the file templates: a multi-line triple-quoted
format string silently collapses to its first specifier (F# warns it is a
partially-applied function), so the generated project file was the project
NAME alone. They are plain strings with `$NAME$` substituted.

## An unexplained adaptive-gate failure, and what was done about it

One full-gate run failed BOTH adaptive jobs with five type errors
(`AggNode<'a> vs Option<AggNode<'a>>`) on the generated 900 KB suite. It has
not recurred in six full runs since, nor in 36 targeted iterations — twelve
of them run concurrently with a full gate suite, which was the condition it
appeared in. Ruled out, so nobody repeats the work:

* the port driver is DETERMINISTIC — three regenerations are md5-identical,
  so both jobs were compiling the same bytes;
* the compiler has no parallelism (the `Parallel` hits in Desugar are the
  LANGUAGE's feature, not the compiler's execution);
* the same concatenation compiles clean by hand, in both the wasm and the C
  configuration — the gate uses `-o suite.c`, so it is the NATIVE defines,
  which is worth knowing before reaching for `-o .wasm` to reproduce.

What actually blocked the diagnosis was `trap 'rm -rf "$out"' EXIT`: the only
copy of what the compiler had been given was deleted on the way out, and
regenerating afterwards produced a clean build. The gate now KEEPS its
directory when it fails and prints the path. If it happens again there will
be something to look at, which is the whole reason this section is short.

A second finding from the same investigation: a `wasmtime` running this
suite had been spinning a core for 8.6 DAYS, because nothing bounded it. The
Expecto helper called `ReadToEnd` before `WaitForExit`, and `ReadToEnd`
blocks until the pipe closes — so a child that hangs WITHOUT printing never
reaches the wait, and a timeout on the wait could not have fired either. The
reads are async now and the wait is bounded, in the shell gate too.

## The by-value struct ABI reads its fields back from REGISTERS

A plain function's struct parameter is passed as its fields, in registers,
the way .NET passes one. Two kinds of field had no support in the paths that
read those registers back, and each failed in a way that named nothing
useful. Both came from the fpp.base port (`/mnt/box/notes/fpp/fpp-base-snags.md`).

* **a float32 field.** The register is an f32 LOCAL, and the read had arms
  for F64 and I64 only — an F32 fell through to "read it as a word". The
  consumer then took that word for a boxed-float pointer and emitted an
  `f64.load`, so the module failed VALIDATION with the error pointing at a
  load instruction rather than at the parameter. `storBox` already knew the
  answer for a float32 slot (promote, then box); the register read simply had
  no arm. Every `*f` type in fpp.base — V3f, M44f, Box3f — was excluded from
  its build for this.
* **a field that is itself a struct.** Rebuilding the WHOLE value walked the
  top-level fields and demanded a scalar storage type for each, which a
  nested struct does not have: the compiler died with `optGet: None` instead
  of compiling. `structAbiOf` already flattens nested structs into dotted
  leaves with absolute offsets, and is what the field map is keyed by — so
  the rebuild reads those leaves now, not the top-level fields.

* **a generic class instantiated at a struct.** The constructor and the
  members must be stamped at the SAME instantiation, or the object's storage
  and its accessors disagree about the layout. The specialization demand at a
  construction was gated on `explicitCtorTypes`, which is filled while
  inferring a type DECLARATION and therefore holds only classes declared in
  the file being inferred — while that same arm serves the prelude's, whose
  `ctors` entry is project-wide. So `ResizeArray<V>` built its backing as a
  REF array while the stamped Add/Item/ToArray read it packed, and the first
  read came back as a pointer made of a double's bits. A class element or a
  float worked, which made it look like a ResizeArray bug rather than a
  stamping one.

  The demand is now recorded whenever the instantiation carries a STRUCT,
  whatever file declared the class. Recording one for EVERY generic
  construction is too much — that asks for stamps nothing can supply, and the
  adaptive suite trapped.

`suites/structabi.fpp` pins all three. Note the second one's original repro is not
valid F#: it captures the struct RECEIVER in a closure inside a member, and a
struct receiver is a byref (FS0406). What was fixed is a compiler crash on a
program fsc rejects; the same capture over a struct PARAMETER is legal in
both languages and is what the suite uses.

## A base constructor's ARGUMENTS are typed, with the expectation flowing IN

They were LOWERED but never INFERRED — the "parses and is then ignored" shape
this file forbids. `inherit Base<'T>("s")` against a base taking `list<'T>`
compiled clean, `--strict` included, and ran with a string where a list
belongs. The same gap cost WITNESSES: nothing typed the argument, so no
instantiation was recorded for what it names, and a generic value passed to a
base constructor stayed canonical with its witness UNIFORM. `IndexList.trace`
reaching `AbstractReader` that way was 6 of fpp.adaptive's 39 uniform sites
(39 -> 33 once fixed).

THE EXPECTED TYPE MUST FLOW IN (`exprExpect`, the channel an ordinary argument
uses). Typing the argument bottom-up and unifying afterwards is a different
thing and is wrong twice, both measured:

* it REJECTS WHAT F# ACCEPTS. `(<>) "Input"` is `string -> bool` passed where
  `obj -> bool` is declared. F# instantiates `(<>)` at obj BEFORE typing the
  literal, because the expectation is known there; unifying after the fact
  compares `string -> bool` with `obj -> bool` and fails. Four
  `AbstractDirtyReader` sites in fpp.adaptive died on it, under plain `unify`
  and under `unifyArg` alike.
* it RECORDS THE WRONG INSTANTIATION. Without the expectation the value's
  variable is unconstrained and defaults to `obj`, so `Derived$int` built
  `empty<obj>` — an unflagged witness asserting "pointer" over what may be a
  raw int, which is WORSE than the flagged fallback it replaces.

`(<>) "a"` really is `string -> bool`, and that is not a subtype of
`obj -> bool`: function domains are contravariant, so the coercion upstream
relies on is the UNSAFE direction. The compiler is right and the SOURCE is
adapted — `tests/port-adaptive.py` rewrites the idiom, which is upstream
FSharp.Data.Adaptive's own (AdaptiveHashSet.fs 953/1000/1065/1156), not our
port's. Supporting it in the compiler would mean expected-type propagation
through partial applications — sound, but not function subtyping and not
needed here. The result tie at an application is deliberately restricted to
tuple-literal arguments; read the comment there before widening it.

`neg/inherit-arg-typechecked.fpp` pins the check.

## A BINDER is specialized by a stamp; its USES are not

`substBinderTypes` rewrites a clone's lambda parameters, `let`s and pattern
binders at the instantiation. It does NOT rewrite the `EVar`s that name them,
so in a clone stamped at int the binder says `int` and every use still says
`'a`. Almost nothing asks — the value rides the register the binder decided —
but `refKindOfExpr` asks the USE, and it is what `$box` consults. So
`box v` answered "nothing to box" and handed back the raw word:
`erased 2` then `unbox<int> (value.Get ())` THREW (fpp.rendering's
boxed-constant-closure). A lifted lambda's env slot holds a type-parameter
capture as RAW storage, which is what makes the raw word reach `unbox`.

The fix consults the BINDER'S type at the `$box` site only, from two seeds
rebuilt per decl (`St.BinderTys`): the enclosing function's own binders, and —
snapshotted per lifted lambda at discover time (`St.LamCapTys`) — its
captures'. Both are needed: a capture (`fun () -> box v`) and a parameter used
DIRECTLY (`Identity = box value`) hit the same gap, and the second is easy to
miss because the first looks like a closure bug.

THREE WIDER FIXES WERE MEASURED AND REVERTED. Do not re-try them without
these numbers:

* rewriting every use's scheme in `substBinderTypes` — both fixpoints, the
  unit suite and conformance went red;
* the same, narrowed to uses whose type is a bare settled type variable —
  both fixpoints still red;
* taking the binder's type for the CAPTURE ITSELF (in `freeVars`) — boxing
  worked, and it cost `seqmod` two IEnumerable tests, because that type also
  drives the env layout and the slot's GC kind. An "upgrade only when the use
  is a bare variable" variant regressed it too.

The rule those three share: a stamp's substitution may inform a DECISION
without changing a REPRESENTATION. `St.BinderTys` is keyed path:offset and
must never accumulate across decls — stamped clones share param VarIds, so one
key would answer `int` for the $int clone and `string` for its sibling.

What is NOT fixed: bool, char, byte and the narrow ints do not stamp at all
(`boxedScalar` in Link), so they stay canonical, where a scalar rides a TAGGED
word and no static type separates it from a pointer. `box` there is still the
identity. It needs a runtime decision from the witness — `lowMkCellW`'s
`refMask w` is the precedent — plus the witness naming WHICH scalar, since
each box carries its own class id. `tests/known-issues/box-canonical-tagged-scalar.fpp`
holds the repro; `suites/boxgenericclosure.fpp` pins the stamped half.

## A generic class' `static let` RUNS PER INSTANTIATION

In .NET the statics of a generic type belong to the CLOSED type: `Box<int>`
and `Box<string>` have their own. Lifted to a top-level binding they became
ONE global, built at the canonical (obj) instantiation and shared by every
stamp — two bugs at once, and only the second is visible without a collector:

* SHARED STATE. Two instantiations saw one counter.
* A REPRESENTATION CROSSING. Such a value CAPTURES its instantiation:
  fpp.adaptive's `CountingHashSet<'T>` holds `static let traceNoRefCount`,
  whose closures are `ComputeDelta$obj`/`ApplyDeltaNoRefCount$obj`. So a
  `cset<int>` ran canonical code over RAW ints, the untagged key landed in a
  tagged cell, and the collector traced a small integer as a pointer and
  aborted. `ComputeDelta$int` was compiled and never reached. That was the
  fifth heap GC regression in /mnt/box/notes/fpp/fpp-heap-gc.md.

Lower marks the binding (`$classstatic:<class>`, a NOTE like `$inline` — the
same three consumers must ignore it: DCE roots, the keep rule, WasmLin's
export section), and Link stamps it like a function. Five things it has to
get right, each of which was measured going wrong:

* **A class static's scheme quantifies NOTHING.** The class' parameters are
  FREE in it — `static let mutable items : list<'T>` reports
  `quantified=0` — so keying the stamp on `sch.Quantified` silently does
  nothing. Key on `Types.freeVars sch.Body`, and pass them to the clone as an
  explicit substitution, since the queue builds its own from `Quantified`.
* **`mapExpr` does not map an assignment's VarId.** Without an `EAssign`
  case a mutable static's READS move to the stamp while its WRITES stay on
  the shared copy: an int counter answered 1 where F# says 2, which is worse
  than the sharing being fixed.
* **A STATIC belongs to the CLOSED type, so Infer gives it the CLASS'
  PARAMETERS.** Without them `static let mutable n = 0` has no key at all
  (its type mentions none) and `static member Count = n` is `unit -> int`, so
  the use records no instantiation and every instantiation shares one
  counter — the counting idiom, which is the common case. They are APPENDED,
  so a member whose type already mentions them keeps its order and mangling.
  Two consequences: the static's name then lowers WITH an instantiation, so
  `rewrite` needs an `EVarI` case beside the `EVar` one (without it writes
  went to the stamp and reads to the shared copy, and the counter read 0),
  and an assignment target may be `EVarI`, which Lower must accept.
* **The stamp key is the variables that APPEAR in the static's type**, and
  the quantified class parameters only as a FALLBACK when none do. Preferring
  the quantified list outright stamps CountingHashSet's Traceable at `obj` —
  the appended parameter is not the variable its body names and settles
  differently, and the heap corruption came straight back.
* **Stamping is ALL OR NOTHING per static.** If any referring decl cannot
  carry the static's variables, stamp none of them: a partly-stamped static
  is the split above.
* **A stamped VALUE is spliced at its TEMPLATE'S position**, not appended
  with the function stamps: the backend runs global initializers in DECL
  ORDER, so an appended one initialises after the code that reads it.
* **Key that placement on the template recorded AT STAMP TIME.** Recovering
  it by reverse-engineering the stamp's offset matched the wrong decl — the
  clone initialised at slot 9 with its template at 45, so every read got NULL
  and dispatched through a null receiver. That presented as `$novt`, which
  reads as a missing vtable row and is not one: `$novt` prints the receiver's
  cid now (the k=0 trap did not; the wider ones already did), and a cid of 0
  means the receiver is null, not that a row is empty. Check that before
  diagnosing the vtable.

`suites/genericstatic.fpp` pins both shapes against the fsi oracle at three
instantiations, so a fix that merely separates obj from int does not pass.

One trap in writing it: `{ sch with Quantified = ... }` reads as a FieldInfo,
which also has a `Quantified` field — a record literal resolves by field-name
SET — and the dogfooding gate caught it as "Scheme vs FieldInfo" on this
compiler's own source. Spell the record out.

## A STATIC ACCESS NEEDS ITS TYPE, and cross-file it had none

`AdaptiveToken.Top` in another file than the one declaring the type typed as
a FREE VARIABLE. It fitted every annotation — `let n : int = Tok.Top` was
accepted and printed a pointer — and the use reached the backend as
`unsupported unknown AdaptiveToken`, a stub only `--strict` mentions. It is
why fpp.rendering's `scene.fpp` compiled CONCATENATED and failed as separate
files, which reads as a scale bug and is not one.

Three places had to learn the same fact, and each was a different reading of
"who names a type":

* **Resolve** records a use only for a name its own file's `env` can answer,
  and a type declared elsewhere is not in it — so the head of a dotted
  expression carried nothing. `headTypeUse` asks `lookupType` (which does
  consult `imports`) when `env` has no binding, and records the TYPE.
* **Infer**'s `staticOwner` reads `useDefs` for the head. When there is no
  entry at all it now asks the project-wide member table instead: a head
  whose text names a type CARRYING THIS MEMBER is the owner. Asking for the
  member name is what keeps a value that merely shares a type's name from
  being read as one; a head that resolved to something else keeps its
  meaning. The head must also be a BARE NAME: `headIdent` reduces a dotted
  head to its LAST SEGMENT, which on a value is a FIELD — a record whose
  field is named after its type (`w1.Cam.Location`, `type Cam` beside
  `Cam : Cam`) then read as a static of Cam and answered zero, which is how
  `suites/structcopyupd.fpp` caught it.
* **Lower**'s `isStaticUse` made the same head test, so a static that
  inference had bound was emitted WITH a receiver. It now falls back to what
  inference decided — the owner it filed against the member token, and that
  member's `IsStatic`.

The other half is the DEFINITION. Every type predeclares its constructors
now, not just an `and`-chained one: a member is typed where it stands, so a
static above the `new(...)` it calls found no constructor and its own type
stayed a variable — which is where the free variable above came from
(`static member Top = AdaptiveToken(Unchecked.defaultof<_>)` sits above
`internal new(caller)`). Two rules keep that from breaking what it touches:

* the parameters are read as `inferTypeDecl` reads them, INLINE CONSTRAINTS
  excluded (`'Key : comparison` names a class), or the predeclared type has
  the wrong arity and `MapExt<'K,'V>` answered `MapExt<'a,'b,'c>`;
* a predeclared entry is PROVISIONAL (`predeclaredCtorOffsets`) and the real
  declaration replaces it. Left in place it decided overloads with a
  quantification that is not the declaration's — "the type `IComparer<'a>`
  would contain itself" — and made the ctor's own site read a non-empty
  table where the real one is empty.

`suites/staticbeforector.fpp`, `neg/static-above-ctor-has-a-type.fpp` and
the static case in `tooling/crossfile-gate.sh` pin all of it.

## A MODULE does not shadow a VALUE of its own name

F# keeps the two in different namespaces, and a value-position use finds the
VALUE — which is why `V3d.length` is an ERROR there rather than a call: `V3d`
is the let-bound function, and a function has no member `length`.

The module used to overwrite the value binding in `walkDecl`, so the F#
constructor-function idiom (`let V3d (x,y,z)` beside `module V3d`) resolved
its own calls to the TYPE: `V3d (3.0, 4.0, 0.0)` built a zero record and every
length came out 0, with no diagnostic. fpp.base's generator writes exactly
that shape (KNOWN-ISSUES #6).

The rejection needs BOTH halves. Keeping the value binding alone left
`V3d.length` unlowered and the module trapped at the access, with `--strict`
the only thing that mentioned it — so a member access on a FUNCTION receiver
is now a diagnostic, at the same line and column fsc reports.
`neg/value-shadows-module.fpp` pins it.

## A struct carrying REFERENCES rides the by-value ABI, and the GC knows

`structAbiOf` used to refuse any struct with a reference leaf, so
`{ Name : string; K : int }` was heap-allocated on every call and return
while `{ X : float; Y : float }` rode registers. The representation was
decided by the collector's blind spot rather than by the type. It rides
registers now — measured at **0 bytes per call**, identical to the all-scalar
struct — and three things make that sound. All three were found by breaking
it, in this order:

* **a leaf in a wasm local.** The collector does not scan locals, so a
  reference leaf held across an allocating call comes back naming the old
  address. Each one now joins `ctx.ActiveGen` with the uniform (refMask 1)
  witness, so the existing safepoint machinery PUSHES it and RELOADS it —
  which is why no reader of a leaf had to change. Registered once per
  variable at its first binding: a reassignment reuses the registers, and
  registering twice would push one leaf at two depths and leave the second
  pop reading a neighbour's slot.
* **a leaf materialised into an object.** `lowPodBuildAt` already roots its
  REF items across its own allocation — but the sites that build its item
  list hardcoded the "is a reference" flag to `false`, correct only while
  leaves could not be references. Five of them now ask `leafIsRef`.
* **a leaf in a struct GLOBAL.** A struct global stores one wasm global per
  leaf, and a wasm global is invisible to the collector. `let mutable glob :
  Pair` passed every check inside the loop and came back poisoned after the
  next collection. A reference leaf now gets a ROOT SLOT, keyed by the leaf's
  global name — which is all `LGetGlobal`/`LSetGlobal` need, since they
  already route any registered name through the root table. Its wasm global
  is deliberately NOT also declared: an unused duplicate would let a missed
  path keep reading an untraced global and be wrong in silence, where an
  undeclared name fails wasm validation.

What is still refused is a SHAPE the registers cannot describe — a field with
no inline layout — which is what `ok` gates. There is NO size cap and no
reference cap.

The struct-return region needs no root table of its own, and one was built
and removed rather than left unused: the callee stores the leaves through the
caller's destination as its LAST act with no allocation after, and the caller
reads them back into locals or through `lowPodBuildAt`'s rooted push/pop. So
the raw region only ever holds references while nothing can collect. If a
callee ever allocates between writing the destination and returning, that
stops being true and `fpprt_frame_pod` is the shape to copy.

### An ARRAY of them is storage, not an array of pointers

`podArrOf` refused any element with a reference leaf, so a `Pair[]` was an
array of POINTERS: one heap object per element, allocated on every store and
retained for as long as the array held it. Measured at **16 bytes per element
write**, against 0 for the identical all-scalar struct.

The collector was always able to do better — its `POD_ARRAY` walk takes an
element's ref-offset map and visits exactly those words in every element, the
same precision a struct object gets. Nothing in the runtime had to change; the
backend simply never registered that kind. `gcPodArrTidReg` does, `podArrTid`
is the single place the kind is chosen, and `podArrRefoffs` derives the map
(ELEMENT-RELATIVE, so `off - HDR`). Stores are 0 bytes now, for a literal and
for a value already in registers.

Three things had to follow, and two were bugs the change created:

* **the flat literal store** (`podFlatFields`) refused a reference field, which
  sent the whole store down the materialising path. A reference value cannot
  sit in a plain local there — the field values are all evaluated before the
  array base is bound, so a later allocating field would leave an earlier one
  stale — so refs ride the shadow stack and are popped into their slots once
  the base is fixed, exactly as `lowPodBuildAt` does.
* **`a.[i].F <- v` for a reference field** was missing, and the fallback it
  dropped through to mutated a materialised COPY: `a2.[0].V <- "fiftyfive"`
  compiled, ran, and left "five" in the array. `structcorners-lowir-gate`
  caught it, which is what an fsi-pinned gate is for.
* **the guard needs `fieldIsRef`, not `leafIsRef`.** A LEAF is a scalar or a
  reference, because `structAbiOf` and `podLayoutLeaves` have already spliced
  nested structs away. A DECLARED field has not: a nested struct field has no
  scalar storage either, and treating one as a pointer word is KNOWN-ISSUE #27.

Storing a struct VARIABLE into a packed element used to materialise too — 32
bytes per write for a three-leaf SCALAR struct, more than the ref-carrying one
cost. That is not a reference problem, it is the arm never asking whether the
value was already flat; it reads the leaf registers now.

### A RECORD IS A REFERENCE TYPE; `[<Struct>]` is the opt-in

Packing an element inline makes an array store a COPY — right for a value type,
wrong for a reference, because F# stores the reference and mutating the record
afterwards shows through the array.

`podArrOf` used to decide by asking `RecPod`, i.e. "does this record have an
inline layout". That is true of PLAIN records too, so a plain all-scalar record
was packed and silently copied: `arr.[0] <- r; r.A <- 99` read 1 here against
99 in fsi, with nothing reported. It asks `RecFieldTys` now, which lists
`[<Struct>]` records only — the same discriminator `structAbiOf` goes through,
which is why the by-value ABI never had this bug.

It was never a performance trade. Everything that wants packing already
declares the attribute: the benchmarks that pack (read, shapes, vertices) and
every gate that measures zero allocation. Inferring value semantics from "the
fields happen to be scalars" only ever changed the meaning of programs that did
not ask for it.

The rule is pinned by `suites/recordrefsemantics.fpp` against the fsi oracle, in
both directions — a plain record must ALIAS through a let binding, an array
element and a write back through the array, whether or not it carries a
reference; a `[<Struct>]` one must COPY, and its elements must be independent.
Checking only one direction would let "pack nothing" pass.

### Why every test of this passed while it was broken

Three separate reasons, and each one alone is enough to make a green run
worthless. They cost more time than the fix did.

* **A stale pointer reads CORRECTLY.** Copying leaves the old object's bytes
  intact in from-space and overwrites only the header word, so a field read
  through a moved-from address still returns the right value until that
  memory is handed out again. `FPPRT_POISON=1` (semi) now overwrites the
  evacuated space, and the same read faults at `0xdeadbee9` — which is how
  all three bugs above were actually found. A GC test without it proves that
  stale memory is still readable.
* **wasmtime does not give the guest the host environment.** `FPPRT_HEAP_MB=4
  wasmtime ...` sets nothing; it must be `--env FPPRT_HEAP_MB=4`. Every
  env-gated run in a shell pipeline silently used defaults — including, for a
  while, the ones that reported "no violations".
* **The heap GROWS.** At a growable 2 MB heap this program collected 3 times
  in 400k iterations. `FPPRT_HEAP_FIXED=1` took the same run to 70. Assert a
  minimum collection count, as `refstruct-gate` does.

`GC.AllocatedBytes ()` used to be **`total_allocated_bytes_at_last_gc` under
semi, so it read 0 until something collected** — 500k allocations at a default
heap reported zero, which is exactly the answer a no-allocation gate is looking
for. `gc_allocation_counter` adds the in-progress amount now, the way mmc always
did, so it is live and heap-size-independent (500k 16-byte objects report
8,000,000 whether the run collects or not).

### The instruments, and the one that was deleted

`FPPRT_POISON=1` (semi), `FPPRT_ROOTCHECK=1` and `FPPRT_HEAPAUDIT` are the three
that have actually found things. Prefer poison first: it needs no analysis, so
it cannot be wrong, and a stale register faults with the frame on the backtrace.

`FPP_STALECHK` and its 250-line `insertStaleChecks` pass are **gone**. It was
built to make a stale wasm local visible by handing every live register to
`fpprt_chkval` after each safepoint, and its liveness analysis never became
trustworthy — it reported allocation results as live-stale, so it could not
name an origin without a human filtering it. Poison does the same job from the
other end and needs no liveness at all. A debug pass that perturbs the program
it measures (this one made leaf bodies non-leaf, putting back the roots the run
existed to test) and answers with false positives is worse than no pass.

## `$hashv` had no LOWER bound, and that is what crashed fpp.dom

The GC path of `$hashv` decided "is this an object?" with three tests — odd is a
tagged scalar, 0 is 0, at-or-beyond `memory.size` is itself — and then
dereferenced everything else. The standalone path beside it has a FOURTH test,
`v < CONST_BASE`, and `$cmpv` has it too. Only the GC path was missing it, so
every small even word was read as an object.

fpp.dom died on exactly that: `hashv(36)` read a "header" at address 36, walked
it, and faulted. The fix is the missing bound, with the floor taken from the
runtime instead of a constant — `$roots` is the reactor's static root array and
the collected heap is allocated after ALL statics, so anything below it cannot
be a heap object. (The runtime already makes the same judgement in
`fpprt_chkval`, which treats anything under 1 MB as a raw scalar rather than a
broken pointer.)

**This is the right answer, not a papering-over.** What lands there is a raw
scalar riding a uniform word, and a raw scalar IS its own hash — the same answer
the tagged arm gives, minus the tag.

It got there because a witness claimed "pointer" of it. `KeyValuePair`'s
generated `GetHashCode` is already witness-aware (`if refMask = 0 then value
else $hashv value`), so the caller passed a LYING witness — a uniform fallback.
That is a separate defect and the fallback work below removes most of its
sources, but no witness discipline can be relied on to make a walker safe: the
walker's own object test has to be complete.

### Why it took so long, and what to do differently

Three wrong attributions, each from reasoning over a diff instead of testing an
axis. The bisect said `d0c66af` (a compiler commit); two single-variable swaps
then showed the regression was in `runtime/`; and a symmetric test showed it was
not any single commit at all — adding 4 lines of never-executed `fprintf` broke
it and removing them did not fix it. That pattern means BUILD-LAYOUT
SENSITIVITY, and it was the clue: the bug was always present, and whether
`hashv(36)` faulted depended on what happened to sit at address 36.

So when "add X breaks it, remove X does not fix it", stop bisecting. The cause
is not X; the program is on a knife edge and X moved the ground.

`FPP_NAMEDUMP=1` prints the authoritative mangled-name -> `path:offset` map. A
wasm backtrace names `$f2029193561` and nothing else; inverting `abs(strHash k)`
by brute force works but can collide, and this is the map the compiler actually
used. Offsets >= 800000000 are STAMPED CLONES (`stampNext` in Link.fs), which is
how the caller in that stack was identified as a stamped instantiation calling a
canonical member.

## The struct-return stack sat INSIDE the collector's root table

A by-value struct result is written through a destination on a raw region the
collector never scans. That region's address was a compile-time constant in
the MUTATOR's own layout (`ConstNext + 65536`, growing down) — and once the
reactor is merged in, the two modules share one linear memory, where the
runtime's 8 MB `g_wasm_roots` array happens to live. Measured: roots at
0x2310, `$ssp` starting at 459,788, which is slot 112,698 of that array. So
every struct return wrote its fields over shadow-stack root slots, and the
next collection traced a double's bit pattern as a pointer and died deep
inside the collector with a backtrace naming nothing.

That is KNOWN-ISSUES #20, and it is why struct-heavy loops had to run at a
1 GB heap. The region is runtime-owned now (`fpprt_wasm_sstack_top/base`,
beside the root table and the tid map), with a bounds check per call so
exhausting it traps instead of quietly corrupting whatever follows.

Two things about the hunt are worth keeping:

* **`FPP_CONSCHECK` degrades to a no-op without `gc_dbg_live`.** It is a WEAK
  symbol and the check answers "always live" when it is missing. It WAS
  missing outright — nothing defined it anywhere, so the mode validated
  nothing while reporting clean runs. It is implemented in `semi.c` now, and
  a build without it prints that it is inert rather than staying quiet. Use
  the semi reactor (`fpprt_reactor.wasm`, no suffix).
* **`--preload` does nothing for `fpp build --gc` output.** That path MERGES
  the reactor into the module at BUILD time, so rebuilding a reactor and
  passing `--preload` changes nothing — the artefact keeps what was baked in.
  Select it with `FPP_REACTOR=<path>` at build time. Only the harness's
  `EmitProgramWasmPreload` artefacts (the adaptive gate's `suite.wasm`) take
  a preloaded reactor.
* **`FPPRT_ROOTCHECK=1`** (fpprt-embedder.h, wasm only) validates every
  range root before it is traced — the header word must be an odd
  `(tid<<1)|1` for a registered tid — and prints the slot index, the slot's
  ADDRESS and the value. That address is what identified the overlap; the
  value (`0x410efb88`, a double's high word) is what proved it was not a
  stale pointer but raw data.

## "No collection happened" is not "nothing allocated"

The heap GROWS rather than collecting when it can, so a loop that allocates
per iteration can run to completion with no collection at all. A gate built
on that proxy passed while 236 MB went by, and three separate measurements in
one session were read as "zero allocation" when they were nothing of the
kind.

`GC.AllocatedBytes ()` is the runtime's lifetime allocation counter, exposed
for exactly this. It is the only honest answer to "did that loop allocate?",
and `noalloc-gate.sh` asserts it is EXACTLY zero for the by-value struct
shapes. Prefer it to reading collection logs, and prefer both to reading the
emitted wat — a hand scan for one allocation shape missed the `$fpalloc` call
sitting beside it.

## A struct is a struct — it is NEVER re-boxed as a fallback

The design says so in three places (REPRESENTATION.md, PLAN-STACK.md,
docs/INLINE-VALUES.md) and the backend had two fallbacks that quietly said
otherwise. Both are gone; the only boxing left that anyone accepts is a
struct passed as `obj`.

* **a TUPLED parameter.** The tupled signature was built with `abiTy` per
  element, which hands a struct a POINTER — so `add (a, b)` boxed both
  arguments AND its result while the curried twin passed registers. 20M calls
  allocated 1.6 GB and ran 574 ms against the curried 329. Each struct
  element expands to its fields now, with the parameter plan the CALLER
  already knew how to honour. Both call shapes needed it: a literal tuple
  argument, and a tuple VALUE — that second path walked `paramTys`
  positionally and would read past the tuple once the signature grew.
* **a SIZE CAP.** `structAbiOf` gave up above 4 leaves, so `Box3d`
  (`{ Min : V3d; Max : V3d }`, six doubles) fell off the by-value ABI and
  every `ExtendedBy` heap-allocated its 48-byte result. The tell was that the
  benchmark ratios tracked the SIZE of the returned struct — 3.4x for a
  three-leaf V3d, 10.4x for a six-leaf Box3d — rather than the arithmetic. A
  ratio that tracks size is a fallback, not a cost. There is no number there
  now; `ok` still gates the walk, but that is a question of SHAPE (a field
  with no inline layout) and not of size.

Four more fallbacks were found the same way and are gone. A struct now
crosses a call in registers in every shape `tests/tooling/gc/noalloc-gate.sh`
covers, and that gate asserts **zero bytes allocated** over four million
struct calls.

* **an ARGUMENT that is a literal with computed fields.** The spelled-out
  arm never fired, because Core lifts the field expressions into `let`s and
  the literal arrives wrapped in them. Arguments go through `lowStructBind`
  now, which peels those.
* **a nested field given as a VARIABLE.** `{ B | Min = { X = a; Y = b } }`
  is lifted to `let _rf0 = { X = a; Y = b } in { B | Min = _rf0 }`, so the
  literal walk met a variable where it wanted a record and gave up. `_rf0`'s
  leaves are already registers; `litLeafOk`/`litLeafRaw` read them.
* **a struct GLOBAL passed BY VALUE.** A single field of one was a global
  read; the whole value was not, so it was rebuilt on the heap per use.
* **a scalar leaf of a struct EXPRESSION** — `(mk x y).X`, and through a
  nested struct `(nest v).Max.X`. The receiver was lowered as a VALUE, which
  for a call means building the object whose fields the callee had just
  written out and reading one back. Order matters here: the "nested chain
  over an ordinary object" arm matches the same shape and must come AFTER,
  or it takes the nested case and materialises the base.

The sret destination is now RECORDED by the call (`ctx.SretDst`) instead of
being recovered by scanning the lowered statements for a `$ssp` reservation.
That scan cannot be right: argument setup sits in the same statement list, so
once a struct argument could itself be a struct-returning call, "the first
reservation" named the ARGUMENT's destination. `(v3d (1,2,3)).Normalized`
answered `(1,2,3)` — silently, and only in programs where an argument needed
a scratch. Taking the LAST reservation instead is not a fix either; it is the
same guess. `neg`-style coverage for it is in `suites/structabi.fpp`.

One more trap in that path, which cost an afternoon: having found the
destination, do NOT flatten every `LDo` layer to collect the statements. The
object the call built for a one-value context is the TAIL, and flattening
descends into it — so its allocation was kept while its pointer was
discarded, and the fix measured as no change at all. Stop at the layer that
reserves the destination.

## A type has ONE descriptor, and everything asks it

`Backend/TypeInfo.fs` derives one record per TYPE; `buildTypeInfo` in WasmLin
emits them into a flat pool of STATIC runtime memory (`g_typeinfo` in
fpprt-wasm-shim.c), and a descriptor is identified by its ADDRESS. Static, not
a collected array: a descriptor is threaded into generic code and stored
inside other descriptors, so it must never move, and it is metadata the
collector has no business tracing.

Two ways in, and no third:

* **from an object** — the header holds `(tid << 1) | 1`, and `$tiidx[tid]` is
  its descriptor. That is where the class id comes from now (`lowHeaderCid`);
  there is no tid->cid table any more.
* **from a witness** — a witness IS a descriptor. There is no separate witness
  pool; the generic ABI passes a descriptor pointer, and its first four words
  (size, align, refMask, cmpKind) are what the ABI always read at those
  offsets.

A witness describes the representation IN THAT SLOT, which is why the record
carries two sizes. `TIW_SIZE` is the VALUE form — what a slot holds, one word
for any reference — and `TIW_OBJSIZE` is the heap footprint. Conflating them is
what made witness and descriptor look like different things: 30 of 51 named
witnesses in the self-host "disagreed" with their descriptor's size, every one
a reference passed as one word against an object of 12/20/44 bytes. Split, the
whole compiler has 2 disagreements left, both type variables where the witness
is guessing.

`float` behind an unstamped generic parameter is not float-the-type in that
slot — it is a BOX, which is a type with its own class id. A witness record is
filled with the site's representation in those four words and with the TYPE's
own facts (kind, class id, name, fields, generic arguments) in the rest.

Two questions that read like one, and are not: "has a flat field layout" is not
"is passed by value" (a plain record is flat inside its object and still a
pointer — ask `LayoutEnv.ByValue`), and "is a scalar value" is not "has an
inline storage form" (`char` is a signed 4-byte value with no storage type, so
a char field is a uniform word — `ScalarDesc.Stored`).

`TypeInfo.primitiveOf` is the one table of what a PRIMITIVE NAME means, and it
sits above Analysis so inference reads it too — `storLTy`, `scalarKindOf`,
`cmpKindOfName`, `loadKindOf` and the printf checker are all readers. ALIASES
ARE THE SAME TYPE: int/int32, float/double, float32/single. A new list of
primitive names anywhere is a regression; add a FIELD to `ScalarDesc` instead.
`Numeric` is the model — `bool` and `char` ride an int and are still not
numbers, which is what `%d` needs to know and what its own list got wrong.

A class' METHOD ROW hangs off its descriptor too (`TIW_VTABLE`), shared by
content — there is no `cid * NSlots` matrix. And a body with no witness
channel (a vtable impl, whose row signature is fixed) recovers its type
parameters from the receiver's descriptor: that is why the self-hosting
compiler emits no uniform witness fallbacks at all.

`FPP_TICHECK=1` prints both comparisons — the derivation against the layout
tables, and every named witness against its descriptor. `FPP_TIDUMP=1` dumps
the table, the vtable row census included. `FPP_WITSTRICT=1` names every site
that still falls back to a uniform witness. When adding a fact, add a WORD to the record in TypeInfo.fs and
bump `TI_WORDS`; the offsets are declared there so no use site has to agree
with anything by hand. What must NOT happen is a new table keyed by a type, or
a new predicate over type NAMES deciding a representation — that is the
disease this replaced. `cmpKindOfName` is the model: it used to be a table of
names, and is now a reader of `TypeInfo.cmpOf`.

Ordering traps in the reactor's startup, both of which cost a debugging
session:

* an fpprt array must be allocated AFTER the `$fpreg` loop that registers its
  element type. The type-name table was allocated before, so the runtime did
  not know its size and its writes ran past it into unowned heap; it worked
  only until something else was allocated there, and then `typeName<float>`
  answered "".
* anything that interns a string claims a ROOT SLOT, and `$sp` is baked from
  `RootNext`. Intern after that line and the slot is inside the shadow stack,
  where the first push overwrites it.

## Conventions

Commit subjects are one line, ≤ 80 chars, no AI attribution. Release notes in
`RELEASE_NOTES.md` are append-only — nothing ever rolls off.

Comments explain *why*, and are worth their space when they record a fact
someone would otherwise have to rediscover — a measurement, a trap, the
reason a slower-looking path is the correct one. They are not narration of
the code below them.
