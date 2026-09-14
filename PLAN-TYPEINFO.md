# TypeInfo — collapse the three type identities into one

GOAL, in the words that set it: **every place, anywhere, shall be able to know
what its generic args are at runtime — not by threading the needed properties
there separately, but by a real pointer to global type info holding these
things.** Specialized code may inline and devirtualize off it and must still be
able to tell. One source, extendable later WITHOUT NEW PLUMBING. Dropping the
info where provably unused is a later optimisation that will probably never
matter.

## The root problem: nothing IS a type at runtime

Three independent identities, none of which is the type:

| identity | interned by | carries |
|---|---|---|
| `tid` (shape) | structural PATTERN — `s:cid:n:raw:rrs`, shared by unrelated types | size, GC kind, refoffs |
| `cid` (class) | declaration | dispatch, type tests; tied to tid only by the `$t2c` side table |
| witness | its own 5-tuple (size, align, refMask, cmpKind, tid) | passed explicitly into generic code |

plus side tables: `TidDesc` (field descriptors — POD shapes ONLY), `TypeIds`
(name -> id), `RecPod`/`RecFieldTypes` (compile-time layout), `$t2c`, and seven
hand-written predicates over type NAMES (`rawScalarName`, `rawReprName`,
`boxedScalarName`, `scalarKindOf`, `cmpKindOfName`, `shapeOfType`/`CmpShape`,
`boxedScalar` in Link).

Because a shape is per-PATTERN, no per-TYPE fact can live on it. Everything
that needs one therefore grows its own table or its own predicate, and they
drift. Measured, all in one session:

* structural `=` and `hash` ignore a `[<Struct>]` field beside a `float` field:
  the walker takes a descriptor when one exists and a heuristic when not — and
  descriptors exist only for POD shapes (26 in a 12-line program, none for the
  failing record). HashSet/HashMap collapse distinct values.
* 33 witness arguments go out UNIFORM ("a traceable pointer, compare kind 5")
  because nothing carried the real answer to those sites.
* `box true` returned a raw word: the box kind comes from the value's STATIC
  kind, and bool did not stamp.
* a generic class' `static let` was shared across instantiations, handing RAW
  ints to obj-stamped closures — canonical code meeting raw values, which the
  witness doc had assumed impossible.

## The design

ONE descriptor per TYPE — not per shape, not per pattern — emitted once,
globally, and identified BY ITS POINTER:

```
TypeInfo:
  size, align
  kind              scalar | struct | ref | union | closure | array | ...
  scalarKind        box class id contribution (0 = not a scalar)
  cmpKind           ordering class
  cid               class id (dispatch, type tests)
  name              interned; %A, typeName, diagnostics
  nfields, fields*  (offset, TypeInfo*) per field   <- GC, equality, hash, compare
  nargs,   args*    TypeInfo* per generic argument  <- "know your generic args"
  ncases,  cases*   per-case field tables for a union (cases share one cid)
```

`fields*` pointing at TypeInfo (rather than a kind byte) is what makes the
structure recursive and removes the need for every walker to have its own kind
encoding. `args*` is what makes the stated goal reachable: a `Map<int,V3d>`
descriptor names its key and value descriptors, so a body holding one can
answer for its generic arguments with nothing threaded to it.

THE POINTER IS THE IDENTITY. `tid`, `cid` and the witness all become views of
it:

* allocation takes a `TypeInfo*`, not a tid;
* the collector reads `fields*` for tracing — no separate refoffs pool;
* a type test compares `cid` read from the descriptor;
* a generic parameter receives the `TypeInfo*` — that IS the witness, and
  `refMask`/`cmpKind` are fields of it rather than a parallel record.

Two rules hold it together:

1. **Single-source derivation.** One function builds a TypeInfo from a type's
   layout. The seven predicates become readers of it or disappear.
2. **Mandatory, never best-effort.** Every generic context gets one per type
   parameter. A site that cannot supply one is a BUG, not a fallback — the
   uniform witness is exactly the best-effort that has now bitten twice.

## Stage order: IDENTITY FIRST (corrected 2026-09-13)

The first draft put the walkers before the identity, and that is wrong —
measured. The derivation already produces the RIGHT field list for the record
that `=` gets wrong: `{ Ff : float; Pf : V3 }` derives as
`[4:float 16:float 24:float 32:float]`, 36 bytes, the struct's three leaves
spliced in. The information is correct and available. What is missing is that
THE OBJECT DOES NOT POINT AT ITS TYPE'S DESCRIPTOR: `tid` is interned per
shape-PATTERN (`s:cid:n:raw:rrs`), so the walker looks up by an identity that
is not the type. The failing record even HAS a per-type class id (130) and a
pod layout (36 bytes) — neither reaches the object.

So no walker can be fixed before allocation carries the type. Identity moves
ahead of the consumers, and the old stages 3/4 follow it.

A LIMIT OF THE STAGE-1 CROSS-CHECK, worth stating: it compares the derivation
against `RecPod`/`ClassId`/the pod descriptor — tables it derives FROM. It
proves the derivation is faithful to the declared layout; it does NOT prove
the allocator uses that layout. The two-layout split above is exactly what it
cannot see.

## Stages, each ending green (self-host byte-exact + all gates)

1. **Define TypeInfo and derive it.** The derivation function plus the global
   table. Nothing consumes it yet; the existing tid/witness/cid tables are
   generated FROM it, so output is byte-identical.
2. **DONE.** A witness IS a descriptor — of the representation in that slot.
   Deleted the witness pool and the type-name table. See below for the two
   facts that had to be separated first.
3. **DONE.** An object resolves to its TYPE: header -> tid -> descriptor.
   Deleted the tid->class-id table (the class id is a field of the descriptor)
   and moved the descriptors into static runtime memory, where an address is
   stable and the collector need not trace them.
4. **DONE.** Equality, hash and compare read the TYPE's `fields*` — the
   per-tid field table (`TidDesc`) is deleted, and the slot's load kind comes
   from the FIELD'S OWN descriptor, so the structure is recursive and no walker
   carries its own encoding of what a type is. Measured first: all 222 shapes
   the walkers used already reach the type table, so there was no coverage gap
   to close.

   Guarded on a new `Inline` fact, and that guard is load-bearing: a uniform
   object's fields are one TAGGED WORD each, so its field TYPES describe values
   and not slots — reading a `float` field at its own width would read a
   pointer as a double. Those fall to the word walk, exactly as they did when
   they had no descriptor. `Inline` is also the second fact the plan said the
   descriptor would need before the six `isInline` predicates can migrate.
5. **HALF DONE.** The collector's REF MAP is now derived from the same field
   list the comparers walk — the second splice is deleted. That was the part
   that mattered: the collector and the comparers disagreeing about what an
   object contains is the shape of every heap-GC regression this arc began
   with, and they were two independent derivations.

   Verified equal on all 40 pod shapes of the self-hosting compiler BEFORE the
   switch — and that comparison is what found the bug that made them differ
   (below).

   Still open: the refoffs POOL and the FK_TAGGED/FK_STRUCT split live in the
   shared runtime, and moving the tracer onto descriptors means the tracer
   reads the descriptor pool. Contained now that the C backend is dead, but it
   is a runtime change, not a compile-time one.
6. **Mandatory descriptors.** Delete the uniform fallback; fix every site it
   was hiding, the union family included — a union's cases share a cid, so its
   descriptor carries `cases*` rather than the object carrying slots.

   FIRST PAYOFF OF "KNOW YOUR GENERIC ARGS" (2026-09-14). All NINE uniform
   fallbacks left in the self-hosting compiler were one shape: a vtable impl
   calling a generic function. A vtable row's signature is fixed, so the body
   carries no witness channel and had nothing to forward — but the RECEIVER is
   right there as the first argument, its type is `Map<'a,'b>`, and the
   witness wanted is its own type argument. Its descriptor records those, and
   a descriptor IS a witness, so the answer is a load: no new plumbing at the
   site, which is what the goal asked for. 126 of the self-host's runtime
   types record at least one generic argument.

   The compile-time COUNT is still nine, because the descriptor may record no
   arguments (an unstamped canonical instance) and the uniform witness stays
   as the runtime else-branch.

   WHAT IS ACTUALLY LEFT, measured on the adaptive port — 41 fallbacks of
   12,310 witness arguments, in five kinds:

   | kind | n | what it is |
   |---|---|---|
   | `argdesc-noargs` | 13 | the runtime else-branch above: the type records no arguments. LEGITIMATE — a canonical instance really does hold uniform words. |
   | `call-nochannel:*` | 12 | a witness-less body calling a generic function where the variable is NOT a type argument of any argument's type (`empty` takes none at all). The answer is on `self`. |
   | `stamparg` | 4 | a stamped clone's own argument. |
   | `slot-unnamed` / `slot-freevar` | 5 | the slot-witness ABI, where the row names fewer types than the member needs. |
   | `call-unnamed:min/max` | 2 | a call whose instantiation was never recorded. |

   DONE, AND NOT THE DELETION IT LOOKED LIKE. A Canon generic class' method
   already reads its class-param witnesses off `self`, from a WITNESS AREA
   stored in every instance and located through the `WitOff` table. The
   obvious move was to delete that and read the descriptor instead — and it
   would have LOST information. The area records what was passed AT
   CONSTRUCTION, and for a canonical instance that says more than the type
   name can: the canonical type is one shape for every instantiation, so its
   descriptor names no arguments while the instance's area names the real
   ones.

   So the descriptor is an ADDITIONAL source, for the classes that never got
   an area — whose methods therefore had no witness channel at all. Result:
   the self-hosting compiler now emits **zero** uniform fallbacks (was 9), and
   the adaptive port 27 (was 41), with `argdesc-noargs` down from 13 to 4.

   Where the descriptor records no arguments the answer is the UNKNOWN witness
   rather than the uniform one — conservative, and strictly safer: the uniform
   witness claims "this word is a pointer" of something that may be a raw
   scalar, which is the shape of the heap-GC regressions this arc began with.

   The 27 that remain are `stamparg` (4), `slot-unnamed`/`slot-freevar` (5),
   `call-unnamed` (2), `argdesc-noargs` (4), and twelve `call-nochannel` where
   the wanted variable is not a class parameter of the receiver either.
7. **Boxing and stamping read it.** `box`/`unbox`/type tests take the box class
   id from the descriptor; `classify`'s stamp decision reads `kind`.
   DONE for the predicates. `cmpKindOfName`, `descKindOf`, `rawScalarName`,
   `boxedScalarName`, `shapeOfType` and Link's `boxedScalar` are all readers of
   `TypeInfo.primitiveOf` now, each verified against the table it replaced —
   identically, except `boxedScalarName` for the one name `int32`, which IS
   `int` and which the old list had never been told about.

   THE SEVEN PREDICATES THE PLAN OPENED WITH ARE GONE as deciders.

   AND THE BOX CARRIES ITS TYPE, which was the complaint that opened this
   whole arc. Two defects, both measured against `dotnet fsi`:

   * `box (byte 7) :? byte` was FALSE, and so was `:? int` — the value was not
     boxed at all. A builtin conversion arrives as `byte#i 7`, whose head is an
     unknown rather than a scheme-carrying variable, so nothing classified its
     result kind and `box` concluded there was nothing to box. The raw word
     then travelled as an `obj`.
   * `string (box true)` answered `"?"`. Both runtime renderers had no arm for
     any box class — the same information loss one layer on. They now render
     by box kind: True/False, the character, the digits.

   STAGE 7 IS CLOSED: the box class id comes from `primitiveOf`'s `BoxKind`
   (`scalarKindOf` is two lines now), and the stamping decision — Link's
   `boxedScalar` — reads the same table.
8. **Later, optional:** drop descriptors provably unused.

## The target model (settled 2026-09-13)

* **A class carries a pointer to its TypeInfo, and the TypeInfo carries the
  vtable.** Not a class id that indexes a matrix: the descriptor is the type,
  and dispatch is a load through it. `vtRows` (`cid * NSlots + slot`) becomes
  a per-descriptor method table.
* **A struct does NOT carry the pointer** — it is its bytes, inline, and
  nothing else. Where a struct's type is needed, it comes from CONTEXT: the
  static type in specialised code, or a descriptor passed alongside for a
  generic parameter. This is why specialisation matters to the design rather
  than only to performance — it is what keeps the plumbing rare.
* **A union is inheritance.** Each case becomes a type inheriting the union's
  base, with its own descriptor and its own field table; the Tag stays (a
  match is a tag test, not a chain of type tests), and a nullary case is a
  singleton rather than an allocation. This removes the last thing an object
  had to carry that was not its type: today the cases share one cid and the
  per-case field tables hang off the side.
* **Threading is the exception, not the rule.** Concrete code knows its types
  statically; specialised generic code knows them after monomorphisation. What
  is genuinely left is GADTs and existentials, generic values behind a function
  boundary, and reflection-shaped queries — few enough to pass a descriptor
  explicitly and honest about which those are.

### The header, and the scan contract

The object header is `(tid * 2) + 1`. That low bit is a TAG, not padding: the
collector's scanners read odd as "not a pointer, skip". A real descriptor
ADDRESS is even, so writing one into the header would make every header look
traceable. Changing that is contained — it is one contract, in the scanners —
but it is a change, and it belongs to whichever stage rewrites the header
rather than being discovered by a collector crash afterwards.

Stage 3 below therefore did NOT rewrite the header. It put the indirection in
first — header -> tid -> descriptor — which buys the whole identity without
touching the scan contract, and leaves the header rewrite as a later,
separable step whose only benefit is one load.

## What stage 3 actually did

`buildTypeInfo` emits ONE descriptor per TYPE into a flat array, plus a
`tid -> descriptor` index. A descriptor "pointer" is the WORD INDEX of its
first word, not an address — the data lives in a collected array, so an
address would go stale the moment it moved, and indexes are what the existing
field-descriptor table already uses for the same reason.

The record's first five words deliberately mirror today's 20-byte value
witness (size, align, refMask, cmpKind, tid), so stage 2 — a witness pointer
BECOMING a descriptor pointer — is a rename at the runtime's existing reads
rather than a migration.

The first consumer is the CLASS ID: `lowHeaderCid` and the six inline
`$t2c` lookups now read `cid` out of the descriptor. That is deliberately the
most-exercised path in the system — every dispatch, every type test, every
union match in every gate — so the evidence that the identity is TOTAL and
CORRECT is the whole test suite, not a new test. It costs one load more than
the dedicated table did; if that ever measures, the answer is a fixed static
home for the descriptor data, not a second table.

Two traps it walked into, both worth keeping:

* index 0 must be a whole ZERO RECORD, not a single zero word. With one word,
  an unmapped shape reading `cid` at index 0 would have read word 7 of the
  first real descriptor — answering with another type's class id.
* the descriptor arrays are fpprt arrays, so they must be emitted AFTER the
  `$fpreg` type registrations; and their type NAMES must be interned BEFORE
  `$sp` is baked from `RootNext`, or the name slots land inside the shadow
  stack and the first push overwrites them.

## A witness IS a TypeInfo — and what it took to see that (2026-09-14)

The plan's "a generic parameter receives the `TypeInfo*` — that IS the witness"
was a MISSION STATEMENT, not an observation, and the first attempt at stage 2
did not reach it: it kept the witness's own record and only made its last word
point at a descriptor. The reason looked solid. A `FPP_TICHECK` pass comparing
every named witness against its type's descriptor found **30 of 51 disagree**
on the self-hosting compiler, every one the same way — witness size 4,
descriptor size 12, 20, 44.

That was not two incompatible records. It was ONE FIELD CARRYING TWO FACTS:

* the **value form** — what a SLOT of this type holds. A reference is one word
  however large the object is.
* the **object form** — the heap footprint.

Word 0 held the object form, so every reference "disagreed" with itself. Split
them (`ValSize`/`ValAlign` beside `Size`/`Align`) and the disagreements fall to
**2 on the whole compiler**, both type VARIABLES where the witness is guessing
"probably a pointer" — the uniform fallback of stage 6, not a structural
mismatch.

Two more measurements settled the rest:

* across the whole compiler there are **five distinct witness shapes, all one
  machine word** — a reference, a raw scalar, or the unknown fallback. Nothing
  a witness says is beyond a descriptor's reach.
* the apparent counter-example, `float` with witness `(4,4,ref,float)` against
  descriptor `(8,8,raw,float)`, is not float-the-type in that slot. It is a
  BOX — a type of its own, with its own class id, which `:?` already tests
  against. Same for a by-value struct passed generically.

So a witness is a descriptor OF THE REPRESENTATION IN THAT SLOT, and the
separate pool is gone: `g_witnesses` is deleted from the runtime, and each
distinct witness now reserves a record in the type pool whose first four words
are the site's representation and whose every other word — kind, class id,
name, fields, generic arguments, object size — is copied from the type's own
descriptor. A generic body reading its parameter's witness is reading a full
type.

One confusion of mine fell out of the same check, and it is worth keeping:
**"has a flat field layout" is not "is passed by value".** A plain record's
fields are laid out flat inside its object and the value is still a pointer.
Deriving by-valueness from the pod layout made every such record claim a
44-byte value form; the derivation now asks the compiler's own
`layInlineFields`, through a `ByValue` member on the layout environment.

## The vtable hangs off the type (2026-09-14)

`vtRows[cid * NSlots + slot]` is gone under GC. A class' method row is now a
word in its descriptor, which is the target model's "a class carries a pointer
to its TypeInfo and the TypeInfo carries the vtable" — and it takes a load out
of every dispatch, because the matrix had to be indexed by a class id that
itself came out of the descriptor.

Measured on the self-hosting compiler: 442 classes x 350 slots = 154,700 words
of collected heap, holding **1,134 nonzero entries** and **90 distinct rows**.
Rows are therefore shared by content, and a type with no row points at a zero
one so a dispatch on it still reads 0.

THE POOL CANNOT BE A FIXED ARRAY, and finding that out cost a gate: sized at
524,288 words — twelve times what the self-host needs — the adaptive port
asked for 1,121,120. Method rows are dense, one word per dispatch slot, and
the slot count grows with the program's interface methods, so no constant is
right. The mutator knows the exact size at compile time and the runtime
allocates it. (The loud compile error is what turned a silent stomp into a
five-minute diagnosis; it was written for exactly this.)

A dense row per class is still the wrong shape long-term — 1.1M words is 4.4MB
for the adaptive port, the same as the matrix it replaced. Compacting slots
per class is a separate optimisation, not a correctness matter.

## The splice asked the wrong question (2026-09-14)

Deriving a type's leaves, a field was spliced inline whenever its type HAD A
FLAT LAYOUT. A plain record has one and is still held by POINTER, so a holder
grew the pointee's offsets at its own: `LowCtx` derived 95 leaf offsets
including all 63 of `St`'s. The comparer then read fields that are not in the
object.

It had been live since the descriptor's first consumer and no gate saw it,
because the two things that would disagree were computed twice and only one of
them was wrong. The ref-map cross-check — written to justify DELETING the
second derivation — printed it immediately: 5 of 40 shapes disagreed.

What decides is whether the field is held BY VALUE, which is the same
distinction that made 30 witnesses look wrong. Repro in the `structfieldeq`
suite: without the fix it fails 2 of 14.

## Two questions that look like one (measured 2026-09-13)

"Is this type laid out inline?" is asked in six places through
`layInlineFields`, and the descriptor was expected to absorb them. It cannot,
yet: `layInlineFields` answers the STRUCTURAL question (does it have an inline
field list), while `podOf`/`podSynth` answer the POD question (are its leaves
scalar enough to lay flat) and REFUSE a tuple whose elements are all
references. Measured on the adaptive port: 181 types asked, **87 disagree**,
every one a `StructTuple` with ref or opaque elements.

So the descriptor must carry BOTH before those sites can move: `Kind = KStruct`
for inline-shaped, and a separate fact for pod-ness. Migrating them on the
assumption that one predicate implies the other would have been a silent
representation change in six places.

A related trap, and a sharper one than it first looked: `RecPod` is populated
LAZILY (`podSynth` synthesizes a struct tuple's layout on first ask), so
reading the table directly answers "not synthesized yet" as "not inline".
The obvious fix — route the descriptor through the `podOf` accessor — is
WORSE, and was reverted: `podSynth` MUTATES, writing the synthesized layout
into RecPod, so deriving a descriptor would CREATE layout entries as a side
effect, in an order depending on which types a pass asks about first. It broke
the self-host fixpoint (stage-0 and stage-1 differing before the first
function) while changing no answer at all — the 87 StructTuple disagreements
stayed 87, because podSynth refuses exactly those types.

What the descriptor needs is a PURE view of the layout: either the lazy
synthesis runs to completion BEFORE any descriptor is derived, or the
derivation computes the layout itself from declared fields rather than reading
a cache. That choice belongs with the keystone stage, since the same purity
question governs tracing and allocation reading the descriptor.

## Where the seven predicates went

| predicate | now |
|---|---|
| `cmpKindOfName` | reads `TypeInfo.cmpOf` |
| `descKindOf` | reads `TypeInfo.loadKindOf` |
| `rawScalarName` | reads `primitiveOf` (not float, at most a word) |
| `boxedScalarName` | reads `primitiveOf` (box kind 1..8) |
| `shapeOfType`/`CmpShape` | scalar arms read `primitiveOf` |
| `boxedScalar` (Link) | reads `primitiveOf` (8 bytes, or a stored float) |
| `rawReprName` | already a reader of a computed set, plus `rawScalarName` |

## The invariant to defend afterwards

No hand-written predicate over type NAMES may decide a representation, and no
pass may intern a second table keyed by a type. If something needs to know what
a type contains, it asks the descriptor. A new entry in a list like
`rawScalarName`, or a new `Dict<string, …>` beside `TypeIds`, is a regression
of this plan.

## THE ARC, FINISHED (2026-09-14)

### What it deleted

| gone | was |
|---|---|
| `$t2c` (tid -> class id) | a table for one question; the class id is a descriptor field |
| the type-NAME table | a table for one question; `typeName` reads the descriptor |
| the value-witness pool (`g_witnesses` included) | a parallel record; a witness IS a descriptor |
| `TidDesc` + its two arrays | a second field table; the walkers read the type's own |
| the `cid * NSlots` vtable matrix | 8 MB of collected heap on the adaptive port, for 830 distinct rows |
| all seven name predicates | each is now a reader of `TypeInfo.primitiveOf` or of a fact derived from it |
| the collector's own ref-map splice | the map is derived from the same field list the comparers walk |

One source, 450 lines, answering: value form, object form, fields, generic
arguments, class id, name, vtable, load kind, inline-ness, compare kind, box
kind, scalar facts.

### What it found

Ten defects, none of them the one the arc set out to fix, every one measured
against `dotnet fsi` or the C backend before the fix and re-measured after:
structural `=` ignoring a struct field; the splice that inlined a POINTER
field; the type-name table living in unowned heap; a generic class' `static
let` shared across instantiations; five by-value struct bugs (generic binding,
nested field write, ref-field copy, module-level copy, slot aliasing); and the
box that did not carry its type.

### What is deliberately NOT done, with the evidence

* **Stage 5's second half is not the simplification it looked like.** The
  `FK_TAGGED`/`FK_STRUCT` split is not duplication: TAGGED means "scan by tag
  at runtime", which is what an object gets when a witness could not be
  resolved, and the alternative — a precise map built from a defaulted
  witness — is exactly the bug that made int-valued maps trap at scale.
  Deleting the split would delete a precision fallback, not a copy. What WAS
  duplication (the ref map derived twice) is gone.

* **The refoffs pool could move into the descriptor**, saving 256 KB of static
  memory and one indirection. It is shared C read by both backends, so it is
  gated on the C backend's retirement, and it is a memory win rather than a
  simplification: fpprt's per-type row and the descriptor would still both
  exist.

* **`$tiidx` is a real index, not patchwork.** It exists because fpprt's type
  table is dense in `tid` while descriptors are sparse word offsets in a pool.
  Collapsing them would mean making tids descriptor offsets, which the dense
  table cannot take.

* **Vtable rows are stored dense and deduped.** Measured on the adaptive port:
  1608 classes x 1271 slots = 2,043,768 words as a matrix; 830 distinct rows
  = 1,054,930 words shared by content, which is what ships. Trimming each row
  to its last filled slot saves nothing — the extents sum to 96% of the
  matrix. Going further means a sparse row and a slower dispatch: an
  optimisation with a trade-off, to be decided on its own merits.
