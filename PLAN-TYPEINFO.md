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
2. **DONE (corrected).** The witness POINTS AT a descriptor instead of
   carrying a type-name id — it does not become one; see the section below for
   why, and what it cost to find out. Deleted the type-name table.
3. **DONE.** An object resolves to its TYPE: header -> tid -> descriptor.
   Deleted the tid->class-id table (the class id is a field of the descriptor)
   and moved the descriptors into static runtime memory, where an address is
   stable and the collector need not trace them.
4. **Equality, hash and compare read `fields*`.** Deletes the walker's
   heuristic and `CmpShape`. Acceptance: the struct-field matrix, and a
   HashSet of distinct values keeping them distinct.
5. **Tracing reads `fields*`.** Deletes the refoffs pool and the FK_TAGGED /
   FK_STRUCT split. Acceptance: the five heap GC repros, semi shakeout.
6. **Mandatory descriptors.** Delete the uniform fallback; fix every site it
   was hiding, the union family included — a union's cases share a cid, so its
   descriptor carries `cases*` rather than the object carrying slots.
7. **Boxing and stamping read it.** `box`/`unbox`/type tests take the box class
   id from the descriptor; `classify`'s stamp decision reads `kind`.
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

## Stage 2 was wrong, and the cross-check proved it (2026-09-14)

The plan said: "a witness pointer becomes a TypeInfo pointer (its first words
keep today's offsets so the runtime read at +8 is untouched)". That is a
rename only if the two agree. They do not.

A `FPP_TICHECK` pass now compares every NAMED witness against the descriptor
derived for the same type. On the self-hosting compiler, **30 of 51 disagree**,
and every one the same way: the witness says size 4, the descriptor says 12,
20, 24, 44. On a smaller program the same check named `float`: witness
`(4,4,ref,float)`, descriptor `(8,8,raw,float)`.

Because they answer different questions:

* the **witness** describes THE SLOT — how wide this value is where it is
  being passed, and whether that word is traceable. A reference is one word; a
  float behind an unstamped generic parameter is a BOX, also one word.
* the **descriptor** describes THE TYPE — the object's own size and layout.

They coincide only for an unboxed scalar. Folding them together would have
been a silent representation change at every generic call — precisely the
class of bug this plan exists to remove.

So stage 2 became: **the witness's last word stops being a type-NAME id and
becomes a POINTER TO THE DESCRIPTOR.** The witness keeps its four slot words,
which are genuinely site facts, and gains everything a type knows — fields,
class id, and its own generic arguments. That is the stated goal ("every place
can know what its generic args are at runtime") reached without threading
anything new to a single site.

It also deleted the type-NAME table outright: `typeName` was its only reader,
and it now reads the name slot out of the descriptor. A witness with no type
points at the reserved zero record, whose name is "obj" — the same answer
type-id 0 used to give, through the same mechanism as every other type.

The check found three honest bugs on the way, all of which would have become
real the moment a walker trusted the descriptor:

* `bool` derived cmpKind 1 (unsigned) against the compiler's own table's 0.
  `cmpKindOfName` is now a READER of `TypeInfo.cmpOf` rather than a second
  table of names — verified to reproduce the old answers for every name it
  listed, including the two that look like oversights and were deliberately
  preserved (a 4-byte float and an enum both compare structurally).
* `char` derived as OPAQUE, because it has no inline storage type. It is a
  signed 4-byte value, which the witness beside it always knew.
* `string`, `obj` and arrays derived as OPAQUE with the conservative
  "unknown" ref-mask, making the descriptor the LESS informed of the two.
  Anything not declared and not a scalar is now a reference — one traceable
  word — unless its name names a type VARIABLE.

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

## The invariant to defend afterwards

No hand-written predicate over type NAMES may decide a representation, and no
pass may intern a second table keyed by a type. If something needs to know what
a type contains, it asks the descriptor. A new entry in a list like
`rawScalarName`, or a new `Dict<string, …>` beside `TypeIds`, is a regression
of this plan.
