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

## Stages, each ending green (self-host byte-exact + all gates)

1. **Define TypeInfo and derive it.** The derivation function plus the global
   table. Nothing consumes it yet; the existing tid/witness/cid tables are
   generated FROM it, so output is byte-identical.
2. **Collapse the witness into it.** A witness pointer becomes a TypeInfo
   pointer (its first words keep today's offsets so the runtime read at +8 is
   untouched). Deletes the witness pool.
3. **Equality, hash and compare read `fields*`.** Deletes the walker's
   heuristic and `CmpShape`. Acceptance: the struct-field matrix, and a
   HashSet of distinct values keeping them distinct.
4. **Tracing reads `fields*`.** Deletes the refoffs pool and the FK_TAGGED /
   FK_STRUCT split. Acceptance: the five heap GC repros, semi shakeout.
5. **Allocation takes a TypeInfo\*.** Deletes tid interning by pattern.
6. **Mandatory descriptors.** Delete the uniform fallback; fix every site it
   was hiding, the union family included — a union's cases share a cid, so its
   descriptor carries `cases*` rather than the object carrying slots.
7. **Boxing and stamping read it.** `box`/`unbox`/type tests take the box class
   id from the descriptor; `classify`'s stamp decision reads `kind`.
8. **Later, optional:** drop descriptors provably unused.

## The invariant to defend afterwards

No hand-written predicate over type NAMES may decide a representation, and no
pass may intern a second table keyed by a type. If something needs to know what
a type contains, it asks the descriptor. A new entry in a list like
`rawScalarName`, or a new `Dict<string, …>` beside `TypeIds`, is a regression
of this plan.
