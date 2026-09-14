# A precise collector: no scanning pass over raw memory

GOAL, in the words that set it: **a precise GC with no scanning pass over raw
memory.** A root list representing what the call stack currently holds is
expected and fine — that is what a shadow stack IS. Everything else the
collector touches it should touch because a TYPE told it to, not because it
walked words and guessed which ones looked like pointers.

The scan stays, as an ASSERTION: a debug mode that validates what precise
tracing claims. It is much better at that job than at being the mechanism.

## Why this, and why now

Every heap-GC regression in this project's history has the same shape: a word
that is not a pointer gets followed, or a word that is a pointer does not.
Conservative scanning is what makes both possible — it turns a compiler bug
into a collector crash somewhere else entirely, hours away from its cause.

It is now fixable because of the TypeInfo arc: every type has a descriptor,
every descriptor knows its fields, and a witness IS a descriptor. What was
missing was never the information — it was that no single thing held it.

## Where the scanning actually is (measured 2026-09-14)

The collector is built `GC_PRECISE_ROOTS=1`, and `GC_CONSERVATIVE_ROOTS` /
`GC_CONSERVATIVE_TRACE` are both 0. Whippet is not the conservative part. Ours
is:

1. **`FK_TAGGED` object tracing.** The embedder walks an object's payload word
   by word and follows the EVEN ones (odd = a tagged scalar). That is the scan.
   A shape gets it when the compiler could not say which slots hold pointers.
2. **The root range.** `fpprt_add_static_roots(g_wasm_roots, n)` registers the
   root table and the shadow stack above it as a range of `fpprt_ref`. Every
   slot is taken to be a pointer — which is precise BY CONSTRUCTION, because
   only pointers are ever pushed. That is the root list the goal allows, and
   `FPP_SPUSHCHK=1` is what keeps it honest.

So the target is (1), and the measurement that matters is how many
CONSTRUCTION SITES still produce a scanned object:

| cause | self-host | adaptive |
|---|---|---|
| not-concrete (the site had no ref-kinds) | 65 (was 311) | 4236 |
| runtime-unknown guard (emitted; fires only if a witness is unknown) | 56 | 3083 |
| unresolved generic | 1 | 5 |
| more than 6 generic slots | 0 | 0 |

`FPP_SCANWHY=1` names every site: shape, arity, per-slot kinds, function. In
the self-host what remains is 61 cons cells with a generic head and no witness,
plus 5 tuples/options.

## THE BUG THIS EXISTS TO KILL, caught in the act (2026-09-14)

Reproducible in one command, and it is the shape every heap-GC regression
here has had:

```
wasmtime run -W gc=y,exceptions=y --env FPPRT_HEAP_MB=64 \
    --env FPPRT_ROOTCHECK=1 adapt.wasm
BADFIELD tid=cell kind=tagged slot=1 of=2 val=0x00000064 hdr=0x00000000
```

`0x64` is 100 — a RAW int sitting in a SCANNED cell. The collector is about to
follow it as a pointer. With `FPP_CELLDBG=1` the tid names its builder
(`cellW@$f321131820`) and `FPP_FNMAP` resolves that to
`type Node<'Key,'Value>(...)` — `let mutable key = key`, a captured mutable in
a generic class whose cell shape is picked from the witness for `'Key`. At
runtime that witness said "pointer" for a raw int.

THE DIAGNOSIS, chased to the boundary:

* the cell is created in the CANONICAL `Node` constructor, witness-kinded and
  SCANNED — correct, because canonical slots hold uniform words;
* a STAMPED CLONE (`$g1319282514`, whose offset is in the 800M stamp zone)
  assigns a statically RAW value into that same cell (`FPP_CELLCHK=1` names
  it).

Both halves are locally right. Canonical code stores tagged-or-pointer;
stamped code stores raw; the OBJECT IS SHARED between them, and a cell's shape
can only satisfy one of the two. Tagging at the write would break the stamped
code's reads. The fix is that a stamped clone must not share a cell whose
shape was decided by canonical code — which is the same sentence as "an int
should never ride unspecialised generic code", seen from the other end.

Three fixes were tried against it and MEASURED not to be it, which is worth
recording so they are not tried again: stamping every scalar (not it), turning
int-stamping off (not it), and reconciling the layout-based witness ref-mask
with the name-based one (a real inconsistency — `layByName` calls an enum a
pointer — but `WITRAWMASK` counts ZERO occurrences in the corpus, so it is
theoretical and was left as a counter rather than an unproven change to the GC
ABI).

TWO THINGS MADE IT INVISIBLE:

* **the adaptive gate ran at a 256 MB heap, where the suite never collected.**
  Measured, by making `FPP_GC_LOG=1` print every collection rather than every
  sixteenth: 256 MB gives ZERO. That gate runs the SEMI shakeout — the
  collector that moves every object on every collection — so it was the best
  GC test in the suite and it was running none.

  FIXED: it runs at 128 MB, which collects once and passes, and it now FAILS
  if the run collected nothing at all. A gate that does not collect has not
  tested the collector, and should say so rather than pass quietly.

  The boundary is where the bug lives: under semi it traps below 96 MB. That
  is a defect to fix, not a number to tune away.
* nothing checks a cell's kind against what is stored in it. `FPP_CELLCHK=1`
  now reports that at COMPILE time, where the function is still named; it
  found one real mismatch immediately (an anonymous-typed `let mutable`,
  fixed), which was a different instance of the same disease.

## The stages

Each ends green: all gates, both fixpoints byte-exact, and the `semi` shakeout
(which moves every object on every collection) as the real judge.

1. **Drive the self-host's scanned sites to zero.**
   * the 61 cons cells: a generic head with no witness in scope. This is "get
     the witnesses right", not a design question — the descriptor the arc built
     is already the answer where one is reachable.
   * the tuples and options: the same, at a different shape.
2. **Drive the adaptive port's to zero.** 4236 not-concrete sites is a bigger
   number of the same two kinds; expect it to be a handful of causes, not 4236
   distinct problems. Census first, always.
3. **Delete the runtime-unknown guard** once no witness can be unknown. Until
   then it is correct and cheap: it picks the safe shape at runtime and costs
   one test.
4. **Make `FK_TAGGED` an error, not a fallback.** When no site produces one,
   the mutator should refuse to intern a tagged shape rather than quietly
   emitting one — the same rule as the uniform witness. A program that cannot
   describe an object is a compiler bug, and it should say so at compile time.
5. **The scan becomes the assertion.** `FPPRT_ROOTCHECK=1` already validates
   every word before following it and aborts naming the holder's tid. With
   nothing depending on scanning, that becomes a pure verification mode: trace
   precisely, then walk conservatively and assert the two agree.
6. **Stack structs holding references** are the one genuinely alien case — a
   by-value struct in a frame, holding a pointer, that no object owns.
   `fpprt_frame_pod` already registers these per frame; the `semi` shakeout
   exists to kill missed registrations. Audit that every such struct is
   registered, and make a missed one a compile-time error rather than a
   collection-time crash.

## Debug affordances to add

* **A magic word before every descriptor.** `p[-1] = 0xFEED0000 | kind`, so a
  debugger (or a check) can validate any claimed descriptor pointer without
  disturbing the record's layout — word 0 must stay `size`, because the first
  four words ARE the value witness the generic ABI reads.
* `FPP_SCANWHY=1` (exists) names every scanned construction site.
* `FPPRT_ROOTCHECK=1` (exists) validates each followed word, naming the tid.

## The invariant to defend afterwards

No object may be traced by walking its payload. If the collector reaches an
object, its type tells it what it contains. A shape the compiler cannot
describe is a compile-time error, not a conservative fallback — because a
fallback is exactly what turns a compiler bug into a collector crash somewhere
else entirely.
