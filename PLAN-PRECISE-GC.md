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

## THE CHAIN, TRACED END TO END (2026-09-14)

Caught at the WRITE, at a 512 MB heap where nothing collects — so this is the
bug itself and not a collection artefact. `FPP_CONSCHECK=stores` on a reactor
built from `semi`, `FPP_STAMP_DUMP=1` to turn 800M offsets back into names:

    EvaluateAlways_527190$$ref
      -> Instance_569512$$ref$obj
        -> MapExt$Index$ElementOperation$<$ref>
          -> applyDeltaSingleEff$Index$ElementOperation$<$ref>$$ref$...
            -> binary            (CANONICAL, MapExt)
              -> Inner ctor      (CANONICAL)
                -> Node ctor     (CANONICAL, suite.fpp:201493)
                   cell created with a witness that says REF, value = RAW 4

`$ref` IS THE LIE, AND IT IS NOT A UNIFORM NAME. Link stamps a
layout-dependent generic whose type argument is still symbolic as
`MapExt<Index,$ref>` — the comment there reads "nothing observes this layout,
uniform is the right answer". But uniform means TAGGED-OR-POINTER, and `$ref`
means POINTER: the clone decides every slot on that basis, takes no witness
parameters (a stamp has none to take), and so has nothing to ask when the
value turns out to be a raw int.

WHERE IT COMES FROM, named: `FPP_CLSWHY=1` reports 17 `sym-to-ref` stamps and
a larger `layout-sym-to-ref` set, of which `MapExt <#K,#V>` (14 sites) and
`IndexList <#T>` (8) are the ones on this path. Their OWNERS are
`IndexList<'T>`'s own members — Set, Add, Prepend, Map, Take, Slice. So
`IndexList<'T>`'s CANONICAL body (shared, generic in 'T, witness-taking)
demands `MapExt<Index,'T>` as a STAMP at `$ref`, and that stamp asserts 'T is
a pointer while the very same canonical body is entered with 'T = int.

That is "an int riding unspecialised generic code", seen from the inside: the
int never rides the uniform path — it rides a path that was specialised for
the WRONG representation.

TWO FIXES WERE TRIED AND REMOVED, because neither changed the failure and an
unproven change to a representation boundary is how this class of bug arrives:

* treat `$ref` like `obj` in `coerceToParams`/`coerceToResult`, boxing a raw
  scalar that crosses into a parameter whose stamp asserts a pointer;
* judge a CANONICAL callee's type-variable parameter by the name the call
  gives that variable (`$ref`/`obj` in `EVarI.inst`), since there the claim
  travels in the witness rather than in the parameter type.

Both are real unsoundnesses in principle. Neither is where this scalar
crosses — by the time the value reaches those calls it is already TYPED
`$ref`, so `refKindOfExpr` calls it a reference and there is nothing to box.
The crossing happens further out, through a closure (`blam920`), where there
is no scheme to coerce against.

SO THE FIX IS ONE OF TWO DESIGNS, and both are real work:

1. **Specialise through.** `IndexList<'T>`'s members must reach `MapExt` at
   the instantiation their CALLER has, not at `$ref`. This is the user's rule
   — "generic code calling generic code should specialize just the same as
   top level does" — and it is the one that costs no boxing.
2. **RULED OUT BY MEASUREMENT.** Give the layout-dependent generic a
   canonical, witness-driven form, so
   `MapExt<Index,'T>` inside a generic body stays Canon and decides its slots
   from the witness (as `lowMkCellW` already does) instead of from a name.
   Tried, behind a flag, and it FAILS: the adaptive suite then traps in
   `novt` at every heap size. A layout-dependent generic class is monomorphized
   precisely BECAUSE its vtable row is per-instantiation (CLAUDE.md, ".NET
   collections": "each instantiation is therefore a SUBCLASS carrying its own
   vtable"), so a canonical form has no row to dispatch through. Design 1 is
   the one to build.

THE NEXT LEAD, not yet run down. Both the stamped clones (concrete) and the
canonical template body (symbolic, `$ref`) exist, and the canonical one is
REACHED. The chain enters it through lambdas, and a generic class implementing
an interface is supposed to dispatch to its per-instantiation SUBCLASS. So the
question to answer next is why an `IndexList<int>` receiver reaches the
canonical row at all — either the subclass for that instantiation is not
built, or its row is not filled, and dispatch falls back to the shared one.
That is a concrete defect with a named symptom, not a design question.

Boxing is the fallback the user allows ONLY where neither is possible, and it
has to happen where the value is still known to be a scalar.

## FIXED SO FAR, AND MEASURED (2026-09-15)

Adaptive suite under the SEMI shakeout, without `FPPRT_ROOTCHECK` (so these are
real crashes, not suspicions), before and after, same source, same reactor:

    MB       56   64   72   80   96   112  128
    before   ok    X    X    X    X   ok   ok
    after    ok    X    X    X   ok   ok   ok

ONE SIZE FLIPPED, and **there is no monotone "floor" here** — 56 MB passes
while 64-80 fail — because whether a run dies depends on when a collection
lands relative to the bad root, not on how much heap there is. The commit
message for this work says "GC floor 112MB to 96MB"; that reads as far more
than happened, and this table is the correction. The gate moved from 128 to
96 MB to hold the one size that was won; 96 passes 3/3.

`layout-sym-to-ref` — a layout-dependent generic demanded at a symbolic type
argument and settled at `$ref` — went from **113 sites to 0**. Three causes,
all the same shape: something that IS cloned per instantiation was not
recognised as a template, so its symbolic demands were settled once, at `$ref`.

1. **A member of a generic class quantifies nothing.** The class' parameters
   are FREE in a member's scheme, never quantified, so `isTemplate`'s
   `sch.Quantified` test called `MapExt<'Key,'Value>`'s own members monomorphic
   — and the self-reference inside them (`empty`, `FromSeq`, the `new`s) was
   settled at `MapExt<$ref,$ref>`. Ask for free variables too.
2. **The owner need not be layout-dependent.** `empty`/`FromSeq` merely MENTION
   MapExt; the layout dependence belongs to what they demand. What decides the
   question is whether THIS decl is cloned per instantiation.
3. **A class static and its sibling member name the same class parameter with
   DIFFERENT variable ids.** Their schemes are freshened independently, so
   `IndexList_Traceable<'T>`'s `static let trace` has 'T as #130758 while its
   own `static member Instance = trace` has it as #130763. The all-or-nothing
   stampability rule compares ids, read that as "this referrer cannot follow
   the stamp", and refused to stamp — leaving ONE shared `trace` built at the
   canonical instantiation, holding `applyDelta$$ref`. `IndexList<int>` then
   ran it. `matchVars`/`findVarMatch` recover the correspondence structurally
   (the static's type occurs inside the member's), and `stampClassStatic`
   translates through it.

TWO MORE WERE TRIED AND REVERTED, having changed nothing measurable:

* stamping a generic class' members onto the per-instantiation subclass when
  they quantify nothing (same free-variable idea as (1), applied to
  `stampMember`). The remaining case does not reach the member through a
  vtable at all — a CLOSURE captured the canonical body — so the subclass has
  nothing to do with it;
* keeping the layout-dependent demand Canon instead of stamping at `$ref` —
  `novt` at every heap size, see above.

## RAW SCALARS IN ROOT SLOTS, found with FPP_SPUSHCHK (2026-09-15)

The shadow stack holds POINTERS ONLY, so a raw scalar pushed onto it is the
defect in its purest form: the collector traces a small integer as a pointer.
`FPP_SPUSHCHK` catches it AT THE PUSH, where the storing function is still in
the backtrace. Three real sites, each fixed, each verified by the check that
found it — the trap MOVES ON rather than merely going quiet:

* **an interface call returning a scalar.** `refKindOfExpr` had NO `EIfaceCall`
  case at all, so every dispatch answered RKGen — and an RKGen with no witness
  in scope is ROOTED. `e.Level` on `IAdaptiveObject`, a property returning
  `int`, put a small integer in a root slot. A dispatch signature is by ARITY,
  all words, so a slot declared `int` really does hand back a raw i32 and the
  caller has to know that. `ifaceResultKind` reads it off the IMPLEMENTATIONS'
  schemes, an interface declaration carrying names and arities only.
  - an impl whose own scheme never resolved (`member x.Level with get() =
    input.Level`, typed `'a`) is an ABSENCE of information, not a
    disagreement: an interface member has exactly ONE declared result type.
    Counting it as a conflict is what kept `Level` — four impls saying `int`,
    one saying `'a` — out of the table. Two impls naming DIFFERENT concrete
    kinds is a real conflict and still one.
  - only the RKRaw claim is recorded. Answering RKRef where the code answers
    RKGen today would change rooting on paths this has no evidence about.
* **`evalRooted` rooted its first operand unconditionally**, so `compare l r`
  on ints pushed one. A raw value cannot go stale across the second operand's
  evaluation either, so skipping the push is both correct and cheaper.
* **`evalRooted` asked the wrong ref-kind function.** `refKindOfExpr` (st-free)
  has no `EField` case and answers RKGen for EVERY field read; `refKindOfExprC`
  reads the field's declared type. So reading `currentLevel`, an `int` field of
  a Transaction, was rooted.

`FPP_SPUSHCHK=sites` numbers every push site and prints the number and the
offending value before trapping — the bare form named only the function, which
for a body with thirty pushes is not enough to say WHICH value. The out-of-line
`$spush` helper's seven call sites had NO check at all and trapped inside
`$spush`, a frame that names neither; they go through `spushCheckedAt` now.

WHAT IS STILL BROKEN, and it is a DIFFERENT mechanism from the `$ref` stamps:
canonical `HashSetEnumerator<'K>.MoveNext` writes `x.Value <-` (field offset
20) with a raw 2, reached from `InputChangedObject$int$int$int$int` through a
LAMBDA. So a closure built over a canonical generic member carries scalar data
into a body whose slots were decided as references. The witness at the failing
cell reads refMask=1 — it says POINTER — so it is a wrong witness rather than a
missing one, and the fix is again upstream, at whoever chose it.

## FIXED: A LIFTED LAMBDA NOW BINDS ITS OWN SPELLING OF ITS WITNESSES

The adaptive suite under the SEMI shakeout, measured without
`FPPRT_ROOTCHECK`, before this arc and after:

    MB       32   40   48   56   64   72   80   96   112  128
    before    X    -    X   ok    X    X    X   ok   ok   ok
    after     X   ok   ok   ok    X   ok   ok   ok   ok   ok

Four of the five failing sizes are fixed (40 was out-of-heap before, and now
runs). 32 and 64 remain, and they are ONE construction — see below.

THE CAUSE. A closure encodes its enclosing function's witnesses into trailing
env slots (`LamWits`), keyed by the ENCLOSING function's variable ids. The
lambda's body names the same parameters under ITS OWN ids — `fun v -> Set v`
has `v : tv126120` while the witness its own closure carries is keyed 126114 —
so every lookup missed, the `Set` fell to the tag-scanning shape, and the raw
int in its payload was traced as a pointer. That is the object the collector
actually died on (`s:91:2:1`, ElementOperation).

Two halves were needed, and neither works alone:

* a lambda now binds its own free type variables to the encoded witnesses,
  pairing IN ORDER and only when the counts agree;
* `slotWitness` looks a variable up under BOTH spellings (`tv.Id` and
  `prunedId tv`). Tried once BEFORE lambdas had witnesses at all, where it was
  a no-op because there was nothing to find; it is not a no-op now.

And three wider pairings were tried and REVERTED, each measured:

    tail rule (this file's slot-witness convention)  80 MB -> out of heap
    include captures' vars, sorted by id            24 fixed, 80 -> out of heap
    only the FORCED case (one var, one witness)     80 MB -> a WRONG ANSWER

The last is the important one: a witness that names the wrong type is worse
than no witness, because it turns "scan conservatively" into a confident wrong
shape. There is no better in wrong.

WHAT IS LEFT, exactly. `$blam2880` — the inner half of a curried pair,
`λ_. λv. ValueSome (Set v)`, which is the port's `let inline apply _ o n` in
`IndexList.applyDelta`. It has ONE type variable where its enclosing scope
encoded TWO, so no pairing is forced and none is taken. Its variable is its
own representative (`pruned125888`), genuinely unrelated to either witness:
the lambda is let-bound and GENERALISED, so the closure is created once with
no instantiation at all. `FPP_INLINE=1` does not rescue it — the inliner's
guards decline it.

So the remaining case needs a generic closure to carry a witness for its OWN
type variables, supplied where it is CALLED rather than where it is created.
That is an extension of the closure ABI, not another pairing rule, and no
pairing rule can substitute for it — which the three reverts above demonstrate.

## EVERY PER-FUNCTION CENSUS IN THIS FILE WAS WRONG FOR LAMBDAS (2026-09-15)

`curFnDbg` is set in `emitFuncLow` and NOWHERE ELSE, and a lifted lambda is
emitted by `emitLambdaLow`, which never touched it. So every lambda's findings
were charged to whatever function happened to be emitted last. That is why one
name kept dominating every census: `$g54302977` appeared to hold 13751 push
sites and 87 scanned `ElementOperation` constructions, and it is
`instance_777078$obj`, whose body is a single constructor call
(`EmptyList<'T>() :> alist<_>`).

Fixed — `emitLambdaLow` names itself — and the picture changes: the scanned
`ElementOperation` constructions are spread across many `$blam` lambdas, two
apiece. Several turns of this investigation were aimed at the wrong function
because of it.

WHAT A LIFTED LAMBDA ACTUALLY LACKS. `emitLambdaLow` says it plainly:

    A LIFTED LAMBDA has no witness channel ... everything crossing the closure
    ABI is a tagged scalar or a pointer, so the uniform witness is the answer.

The same false premise as the `obj` collapse, and false for the same reason:
the raw-i32 arc removed tagged scalars. There IS a channel — `LamWits` encodes
the enclosing function's witnesses into trailing env slots — but it "only
fires when the enclosing is generic (non-empty Witness)", and a STAMPED clone
has no witnesses because its types are concrete. So a lambda lifted out of
stamped code knows nothing, and the union case it builds falls to the
tag-scanning shape.

THE REMAINING OBSTACLE, measured. `slot:hasW:EVar = 160 sites` is the largest
category of unresolved slots: the slot IS a variable and a witness IS in
scope. Looking the witness up under BOTH spellings (`tv.Id` and
`prunedId tv`) was tried and is a NO-OP — the variable already is its own
representative. `hasW` only ever meant "some witness is in scope", never one
for THIS variable. These are the leftover free variables of a stamped clone:
its body carries twenty where its scheme quantifies two, and the stamp
substitutes only the two.

## THE CRASH IS A CELL AND A UNION CASE, NOT THE ROOTS (2026-09-15)

Checked instead of assumed, and it moves the target again. The 32595 raw
shadow-stack pushes are NOT what kills the run. At the sizes that fail, the
collector reports:

    64 MB  BADFIELD tid=3240  cellW@$f54094503        (a cell, raw 0x24)
    72 MB  BADFIELD tid=77    s:91:2:1 = ElementOperation
    80 MB  BADFIELD tid=77    s:91:2:1 = ElementOperation

`ElementOperation<'T>` is `Set of 'T | Remove`. Its object is interned at the
UNRESOLVED shape — two slots, one leading raw tag, no ref pattern — so
FK_TAGGED scans the payload word, and at `'T = int` that payload is a raw int.
The construction passes kinds; the payload is RKGen with no witness in scope,
which is what selects the tagged shape.

AND IT IS NOT A SEMI-ONLY PROBLEM. CLAUDE.md says the uniform-word forms are
traced conservatively under mmc — validated and pinned — which would make the
tagged shape safe there. Measured, mmc fails too, at different sizes:

    semi  48 X   56 ok  64 X   72 X   80 X   96 ok
    mmc   48 X   56 ok  64 ok  72 ok  80 X   96 ok

So the conservative path does not rescue it either, and the tagged shape
carrying a raw scalar is a defect under both collectors.

TWO SOUNDNESS FIXES LANDED while chasing this, neither of which moves the
crash and both of which are right:

* `lowObjR`'s `isRefSlot` answered TRUE for every slot whenever the shape was
  not fully concrete — one RKGen slot among ten made the other nine
  "references" — so a statically RAW slot was pushed onto the pointer-only
  shadow stack. RKGen still roots (its rawness is a runtime fact and rooting
  is the safe half of that guess); RKRaw is not a guess at all.
* an ARRAY LITERAL passed no element kinds, so `lowObjR` fell to the same
  "everything is a reference" and rooted every element of an `int[]`.

## THE `obj` COLLAPSE IS NOT THE CAUSE (2026-09-15)

Correcting the section below, which named it as the cause and the last route.
It is neither. Measured.

`resolveInstsFromBinders` was built and it WORKS: run before the rewrite can
collapse a marker, resolving a nested call's instantiation against the clone's
already-specialised BINDERS (the uses keep their old schemes, the binders do
not), it resolved **10673** instantiations. And it changed nothing:

    raw pushes 32595, 187 sites, 9395 activegen — identical, before and after
    clone collapses 2036 -> 2032

So the instantiations it can resolve are not the ones that collapse, and the
collapses that remain are not what produces the lying witnesses. Reverted.

WHERE THE PUSHES ACTUALLY ARE. Mapping the heaviest sites back to functions:

    4953  $g54302977  load+0/obj-ref
    4953  $g54302977  load+12/obj-ref
    4952  $g54302977  load+0/obj-ref
    1376  $g54302977  reg47/obj-ref
    1376  $g54302977  reg47/obj-ref
     917  $g54302977  load+0/obj-ref

ONE function carries ~18500 of the 32595 — 57% — and it does so through
`obj-ref`, the STATIC family, not `activegen`. It holds 13751 distinct push
sites, so it is a very large initializer rather than an ordinary global (118
module globals were dumped and none is it). `obj-ref` is `lowObjR` pushing an
object slot the compiler's own STATIC kind called a reference while the value
is a raw scalar — a type-level misclassification upstream, not a witness.

That reorders the work. The `activegen`/witness family is ~9395 pushes; the
`obj-ref`/static family is larger and is a different bug. Anyone continuing
should start by naming `$g54302977` and asking why `refKindOfExprC` calls
those slots references, because it is more than half the problem and it is a
STATIC question with a static answer — no runtime witness needed.

## WHY THE `obj` COLLAPSE CANNOT BE REPAIRED AFTER THE FACT (2026-09-15)

Four mechanical routes were built and measured. All four are no-ops, and the
reason they are is the finding.

The collapse census: 2036 inside CLONES, 825 for a variable the owner does not
quantify. Take the biggest single case, `rebalanceUnsafe$int$int` — a clone
ALREADY stamped at int,int. Its nested calls carry `#107275,#107277` while the
clone's substitution is keyed `#107211,#107212`, so every one collapses.

    STAMPVARS rebalanceUnsafe$int$int
      quant=[107211,107212]
      bodyfree=[106842,106843,106729,106730,107211,107212,106861,106862,
                107275,107277,106716,106717,106849,106850,107343,107344,
                107599,107600,107632,107633]

TWENTY free type variables in a body whose scheme quantifies TWO. The extras
belong to the CALLEES: inference recorded each nested call at the callee's own
generic variables, so the marker pins nothing. This is not an id that needs
pruning — `typeConName` prunes before it renders, so `#107275` is already a
representative, and it is a DIFFERENT variable from `#107211`.

What was tried, and why each fails:

* **match the callee's declared parameter types against the ARGUMENTS' types.**
  No-op: an argument's type is a USE, and a stamp specialises binders without
  rewriting the uses that name them (that rewrite was tried and reverted years
  ago; the note is in CLAUDE.md).
* **re-spell the marker with `prunedId` of the callee's quantified variable.**
  Made it WORSE — 2036 collapses to 10797 — because those variables are not
  linked to the caller's either.
* **resolve through the clone's BINDERS, after `substBinderTypes`**, which is
  the one place the concrete types exist. No-op.
* **box a raw argument at a slot the call itself names `obj`.** Correct, and a
  no-op: the arguments are RKGen at every one of those sites.

So the instantiation cannot be recovered downstream, because nothing
downstream ever knew it. It has to be recorded correctly where it is created:
inference must pin a nested call's instantiation to the CALLER's type
variables rather than to the callee's own. Until it does, Link has nothing to
substitute, `obj` is the only name it can give, and `obj` means pointer.

That is the fix, and it is in Infer, not in Link or the backend. Everything in
this file below is the evidence that no other layer can stand in for it.

## WHAT THE 187 SITES ARE, EXACTLY (2026-09-15)

The `activegen` family — ~110 of the 187 sites, 9395 of the raw pushes — is
ONE cause, and it is now named:

    activegen raw pushes by witness refMask: {1: 9395}
    typeid 4 = obj                           9395

Every one carries the `obj` witness. **Not one carries the UNKNOWN sentinel.**
That matters because the two need opposite work, and it settles which: these
are not missing witnesses, they are values labelled `obj`.

And `obj` is not lying — `obj` IS a pointer, which is what `box` guarantees.
The lie happened earlier: a raw scalar was handed to a slot the program calls
`obj`. Link collapses a type variable it cannot resolve to `obj` ("Nothing
stamped such a slot, so nothing put a raw scalar in it: it holds an ordinary
uniform word, and `obj` names that honestly") — and that comment's premise is
false 9395 times per run.

BOXING AT THOSE SLOTS IS A NO-OP, which is the finding that closes the easy
routes. Boxing a raw argument where the call's own instantiation says `obj` is
correct, and changes NOTHING: 32595 raw pushes and 187 sites before and after,
because the arguments are RKGen at every one of those call sites. The value is
not statically a scalar THERE; it became one further upstream, in code that is
generic all the way down.

So: no static rule at a call site can see these, and the runtime witness that
could is the thing that is wrong. Three routes are now closed by measurement
rather than by argument —
  * boxing at the interface boundary (fixes the crash, breaks 34 container
    tests, cannot be confined);
  * boxing at `obj`-named slots (correct, no-op);
  * not rooting what the witness calls raw (right, and the witness says
    pointer).
The only route left is to stop producing the `obj` collapse — to forward a
real witness for a variable the owner does not quantify, which means the owner
must quantify it. That is a monomorphization/signature change, and it is the
last one standing.

## HOW MUCH OF THIS IS THERE: 187 SITES (2026-09-15)

The number that should have been measured first. `FPP_SPUSHCHK=count` reports
every raw scalar pushed onto the pointer-only shadow stack and KEEPS GOING
instead of trapping on the first, so one run sizes the problem:

    32595 raw pushes, 187 distinct sites

Grouped by the lowering path that emitted them (`gcPushAt` labels):

    ~110  activegen   rooting an active generic — witness-guarded, so the
                      WITNESS is wrong or absent at each of these
     ~48  obj-ref     an object slot the STATIC kind called a reference,
                      holding a raw scalar at runtime
     ~20  agg-ref / agg-gen
      ~8  ret
      ~5  cellW

So there are two families, not one. The `activegen` family is a witness
problem — the mechanism exists and the witness lies or is missing. The
`obj-ref` family is not: there the compiler's STATIC type says reference while
the value is a raw int, which means a scalar reached a reference-typed
location without a box somewhere upstream. Neither is a bug to find; both are
the same representational split, reached from opposite ends.

That is the honest scope. Fixing sites one at a time works — the object-
expression witness below did move its site — and there are 187 of them.

## AN OBJECT EXPRESSION'S WITNESS AREA, SIZED AND FILLED (2026-09-15)

Fixed, and it moved its site. The area is read by the MEMBERS and filled by
the CONSTRUCTION, and `ObjWit` held one list of variable ids for both — which
only works when the two scopes agree on them. They agree for a CAPTURED
variable, whose scheme is shared; they do not for a non-capturing object
expression, whose members' schemes are freshened (`Equals` names `'a` #1421
where the enclosing `Instance` names it #1419).

Three parts, none of which works alone:

* **the slot count is the implemented type's WRITTEN ARITY.** Sizing it from
  the members fails: they disagree (`perMember=[1,2]` — a sibling carries its
  own result or constraint variable), so "the count they agree on" rejects the
  very case this exists for. `IEqualityComparer<'a>` says 1, and says it in
  the enclosing scope.
* **a member binds its OWN ids to those slots**, not the recorded ones, since
  each member's scheme carries its own freshened copy.
* **the construction fills them POSITIONALLY** when the recorded id does not
  resolve — which is the normal case, the ids being the members'. Without it
  the fill fell back to a witness asserting POINTER, which is the lie that let
  the collector chase a raw int.

Measured: `OBJFILL obj@33481 slot=0 found=true vars=[1421] ctxwits=[1419]`,
where it read `found=false` before, and the `FPP_SPUSHCHK` trap moved off
`DefaultEqualityComparer`'s `Equals` onto an unrelated chain. It does NOT move
the crash set — 186 sites remain — and it costs memory: the suite now needs
more than 56 MB, which used to pass.

## BOXING FIXES IT AND CANNOT BE CONFINED TO THE BOUNDARY (2026-09-15, final)

Second attempt, and the conclusion is now measured rather than inferred. Both
attempts are reverted; the numbers below are the reason.

    boxing (static args only):        every heap size RUNS, 34 tests FAIL
    boxing (+ generic args, runtime): every heap size RUNS, 34 tests FAIL
    member stamping only:             64/72/80 crash, 100 tests pass
    neither (baseline):               64/72/80 crash, 100 tests pass

The second attempt was total AT THE BOUNDARY — 868 sites, generic arguments
boxed at runtime off the witness with the box shape carried in a new
`TIW_BOXTID` descriptor word, and only ONE site left without a witness. It
failed identically to the partial one, on the same 34 tests.

That identity is the finding. The boundary is NOT the interface call. A
container compares and orders the values it STORED — raw, put there by stamped
code — against the ones converted at the call: `compare` is not defined on
`obj` at all, so the canonical member's `compare a b` reaches `$cmpv` on two
boxes while the container's own paths reach it on raw words. Converting at
every call site cannot fix that, because the stored values were never
converted.

So boxing is a change to the whole uniform model, not a conversion at a call.
And the GC defect does not require it: what the collector needs is for the SLOT
not to be scanned, which is a WITNESS question, not a value question. The
witness thread is the one to pull.

WHY THE WITNESS THREAD IS STUCK, precisely. An object expression's witness area
is filled by the CONSTRUCTION and read by its MEMBERS, and `ObjWit` holds ONE
list of variable ids for both — which only works when the two scopes agree on
those ids. They agree for a CAPTURED variable, whose scheme is shared. They do
not agree for a non-capturing object expression: the members' schemes are
freshened, so `Equals` names `'a` as #1421 while the enclosing `Instance` names
it #1419. Recording the member-side ids makes the members' lookup work and the
construction's fail (measured: `found=false`, falling back to a witness that
claims POINTER); recording the enclosing-side ids does the reverse.

The fix is therefore one of:
  * `ObjWit` records PAIRS — the member-side id to bind in the member, the
    enclosing-side id to read at the construction — which needs Lower to
    compute the correspondence, and the only anchor written in the enclosing
    scope is the interface type node (Lower has no type-node-to-`Type`
    conversion today); or
  * an object expression's members do not freshen the enclosing type
    parameters at all, which is arguably what they mean — they are not generic
    in `'a`, they are fixed by the scope they close over. That is an Infer
    change to generalization.

The second is the smaller statement and the larger blast radius. Neither is a
patch, and attempting either without the conversion above is what produced the
last two reverts.

## THE FIX IS BOXING, AND IT CANNOT BE PARTIAL (2026-09-15)

This is the answer to "what actually fixes it", established by running it.

`$hashv` settles the representation question. Under GC an odd word hashes to
ITSELF rather than being untagged — the raw-i32 arc removed tagging, so there
is no tagged form in this backend and a uniform slot holds a POINTER. A raw
scalar therefore cannot cross into a uniform position at all; it has to be
BOXED into a real object, which is exactly the fallback the brief allows when
specialisation is impossible.

IMPLEMENTED, AND IT WORKS ON THE DEFECT. Boxing statically-raw arguments at
interface slot positions whose declared type is a type variable (69 sites at
`IEqualityComparer|Equals`, 20 at `IComparer|Compare`) made the adaptive suite
**stop crashing at every heap size** — 56/64/72/80/96/112/128 all ran to
completion. The GC defect this whole plan is about was gone.

AND IT BROKE 34 TESTS, so it is reverted. Every failure is a set lookup missing
("contains 1", "after remove: expected 3 got 4"), because the boxing is
PARTIAL: an argument that is statically raw gets boxed, while a sibling
argument read out of a generic container is RKGen and does not, so
`$eqv (box 2) 2` compares a box against a raw word and answers false. A crash
traded for a silently wrong answer is not a trade this repo makes.

    boxing only:            every heap size RUNS, 34 tests FAIL
    member stamping only:   64/72/80 still crash, 100 tests pass
    neither (baseline):     64/72/80 crash, 100 tests pass

So the conversion has to be TOTAL. Every scalar entering a uniform position
must be boxed — including the ones arriving through generic containers, which
needs a RUNTIME witness test rather than a static kind, and a matching unboxing
on the way back out. That is a representation change across the uniform
boundary, not a local patch, and it is now the known shape of the fix rather
than a guess.

## A MEMBER OF A GENERIC CLASS IS STAMPED FROM ITS RECEIVER (2026-09-15)

Kept, because it is the documented invariant and it is measurably safe — but it
does NOT fix the crash on its own, and the measurement above says so plainly.

`ChangeableValue$int` was stamped while `set_Value` stayed canonical: the
constructor built an object with a RAW field and a canonical member read it as
a uniform word. CLAUDE.md already forbids exactly that — "the constructor and
the members must be stamped at the SAME instantiation, or the object's storage
and its accessors disagree about the layout".

It was not stamped because the USE carries no usable instantiation. The member
DOES quantify its class parameter (`ChangeableValue<'a> -> 'a -> unit`,
quantified 1), but nothing at the call site names it. The RECEIVER does, so the
member's declared receiver type is matched against the actual one and the
instantiation read off that; the instantiation is keyed on `Quantified` so
`substScheme` specialises the signature, with the remaining free variables
riding the explicit substitution beside it, as a class static's stamp does.
`set_Value_544262$int` exists now.

A FIRST ATTEMPT GUARDED ON `List.isEmpty msch.Quantified` and never fired —
these members quantify their class parameter rather than nothing, unlike the
statics and object-expression members above. Four different shapes of "a member
of a generic type and its parameters" have now needed four different tests;
none of them is `Quantified` alone.

## THE OBJECT-EXPRESSION WITNESS FIX WAS WRONG, AND IS REVERTED (2026-09-15)

Recording the members' type variables (below) MADE THINGS MORE DANGEROUS, not
less, and the commit that added it is undone. Keeping the reasoning because
the motivation is still right and the next attempt needs to start past it.

The ids do not match. A member scheme's variables are FRESHENED COPIES, so the
members name `'a` as #1421/#1422/#1424 while the enclosing scope's witness is
keyed #1419:

    OBJFILL obj@33481 slot=0 found=false vars=[1421,1422,1424] ctxwits=[1419]

The construction therefore cannot resolve them and falls back to
`witnessPtrRMK ... 1 ...` — a witness asserting POINTER. That fallback is sound
for a CAPTURED variable, which rides a uniform slot and so is tagged-or-pointer
and never raw; it is a LIE for one of these, whose value may be a raw int. And
a lying pointer-witness is strictly worse than no witness: it lets a generic
aggregate build a PRECISE scan map that INCLUDES the raw slot, which the
collector then chases, where having no witness yields the conservative tagged
shape instead. It also bought no change in the crash set.

To do it properly the object expression must record the ENCLOSING scope's
variable ids. The interface type node is written in that scope and is the right
anchor; Lower has no type-node-to-`Type` conversion today, and building one is
what the next attempt needs.

WHAT SURVIVES from the attempt: `evalRooted` asks the witness before rooting a
GENERIC operand (`lowGenericCons`'s refMask test). It does NOT cover the site
that motivated it — `slotWitness` still answers None there — and it is kept
only because it can only ever SKIP a push the witness calls raw, asserting
nothing where no witness exists. That asymmetry is the whole reason one half
was kept and the other reverted.

## AN OBJECT EXPRESSION'S TYPE PARAMETERS CAME FROM ITS CAPTURES (2026-09-15)

`objTyVars` (Lower) walked the CAPTURED values' types and nothing else. An
object expression that captures nothing therefore recorded NO type parameters,
got no witness area, and its members had no channel for the enclosing `'a`.

The prelude's `DefaultEqualityComparer<'a>.Instance` is exactly that shape: it
captures nothing and closes over `'a` purely through the interface it
implements and its members' signatures. Measured:

    OBJREC obj@33481 ps=[]                     before
    OBJREC obj@33481 ps=[#1421,#1422,#1424]    after

and the member's witness keys went `-1` (the padding id, which nothing can look
up) to `1421,1422,1424`, which includes the variable its parameter actually
has. Across the adaptive port, object-expression records carrying type
parameters went 56 -> 68.

That made the witness available, and only then was it worth testing: a generic
operand in `evalRooted` is now pushed **only when its witness says pointer**,
the same refMask test `lowGenericCons` uses to pick a scan map. Written once
before this and reverted, because without the Lower fix `slotWitness` answered
None precisely where it mattered and the guard was a branch that bought
nothing. Order matters: make the witness reachable, then consult it.

IT DID NOT MOVE THE CRASH SET. 64/72/80 MB still fail, 56/96/112/128 still
pass. What it did do is verified and not cosmetic — `FPP_SPUSHCHK`'s trap moved
off that site onto the next one, which is the only honest evidence a rooting
fix can offer.

## THE DISPATCH CONTRACT, MEASURED (2026-09-15)

The question was whether a vtable slot can be reached by a RAW-SPECIALISED
implementation — in which case one row would expect raw and another tagged for
the same slot, and the caller could not tell, because it does not know the
receiver's instantiation. `FPP_VTRAW=1` counts rows filled by a member stamped
at a raw scalar:

    VTRAW 0 rows filled by a raw-stamped member

**Zero.** Every row is canonical, so the CALLEE side of the contract holds:
a slot parameter declared as a type variable takes a uniform word, and one
declared a concrete scalar takes a raw i32. That settles the design question —
the fix belongs at the caller or at the witness, not in the vtable ABI.

TAGGING AT THE CALL IS NOT THE ANSWER, and this is worth recording before
anyone reaches for it. The canonical member already handles RAW ints correctly
for both equality and hashing — a four-line probe of exactly that shape answers
correctly today — so tagging arguments at the boundary would make `hash` on the
canonical path disagree with `hash` on the stamped path for the same value, and
hash tables would silently miss. The harm from a raw scalar here is confined to
the COLLECTOR treating it as a pointer.

Which leaves the witness. Consulting it in `evalRooted` (the test
`lowGenericCons` already uses) was implemented and REVERTED, because at the
site that needs it `slotWitness` answers None:

    EVALROOTED-TV $f2029193434 ty=tv1421 keys=-1

The slot's witness is bound to the PADDING id `-1`, not to the member's `'a`.
`methodQuant` filters the receiver's type parameters out of a member's own
witnesses on purpose — the receiver is supposed to supply them, off its
descriptor — and for `DefaultEqualityComparer<'a>`'s object-expression `Equals`
that supply never arrives. So the next concrete step is to bind a slot witness
to the member's FREE class parameters rather than to ids nothing can look up,
which is the SAME root cause as the three monomorphization fixes above: **a
member of a generic type quantifies nothing.** That sentence has now been the
answer four times.

THE ORIGINAL FRAMING OF THIS SECTION, kept because the conclusion changed: `DefaultEqualityComparer<'a>.Instance` is an object expression
implementing `IEqualityComparer<'a>`, and `member _.Equals (a, b) = a = b` is
reached at `'a = int` with RAW ints. A vtable slot takes uniform words by
contract — an odd tagged scalar or an even pointer — so either the caller
converts at the boundary or the slot's implementations are never
raw-specialised. Today neither holds, and the caller cannot choose: it does not
know which instantiation's row the receiver carries. That is a change to the
vtable ABI rather than another local fix, which is why it is written down here
instead of attempted.

## THE INSTRUMENTATION WAS LYING, ALL OF IT (2026-09-14)

Four separate probes reported clean runs while the bug sat in front of them.
Each is fixed; the pattern is worth more than any one of them — **a checking
mode that cannot fail is read as evidence, and is worse than no check.**

* **`FPP_CONSCHECK` was INERT.** `fpprt_dbg_live` calls `gc_dbg_live`, a WEAK
  symbol, and degrades to "always live" when it is missing. It was missing:
  NOTHING defined it, in semi.c or anywhere. CLAUDE.md states it "exists only
  in semi.c" — that was stale, by an unknown number of vendored-GC updates.
  Three clean runs of the adaptive suite "proved" no cell was ever handed a
  raw scalar; they proved the check was dead code. Implemented in semi.c, and
  a missing one now says so on stderr rather than answering "fine".
* **`--preload` is IGNORED by `fpp build --gc`,** which MERGES the reactor at
  build time. So every reactor rebuild had no effect on those artefacts, and
  the checks ran against whatever was baked in — the mmc reactor, where
  `gc_dbg_live` does not exist either. Use `FPP_REACTOR=<semi>` at BUILD time.
  The harness's `EmitProgramWasmPreload` path is the one `--preload` serves.
* **`FPPRT_ROOTCHECK` fired on correct code.** A copying collector stores the
  forwarding address IN THE HEADER WORD, so a perfectly good edge to an
  already-forwarded object reads an EVEN header. The check called that a bad
  field and aborted: it fingered `Index`, a one-field class whose one field is
  a genuine reference, and sent a diagnosis after a compiler bug that was not
  there. `fpprt_plausible_ref_` follows one hop of forwarding now.
* **The store and read checks fired on correct raw scalars.** They validated
  EVERY store and every register read, so a stamped clone's raw int — even,
  not a live object, entirely correct — tripped them. A four-line program that
  does nothing wrong aborted (site 1829), and because the trap is on first hit
  no real finding downstream could ever run. The store check asks
  `fpprt_slot_is_ref` now — the collector's OWN table, which is the only claim
  worth testing — and the read check, which has no destination to ask about,
  is split onto `FPP_CONSCHECK=1` while `FPP_CONSCHECK=stores` keeps the
  sound half.

New affordances: `FPP_TID_DUMP=1` also dumps cid -> class name (a runtime tid
otherwise resolves to a shape key like `s:151:1:0:r` and stops there);
`FPP_STAMP_DUMP=1` maps an 800M offset back to its mangled instantiation;
`FPP_CLSWHY=1` names every place a scalar is demoted onto a pointer-asserting
name; `FPPRT_ROOTCHECK=2` reports and continues instead of aborting on the
first; `FPPRT_LIVEPROBE=1` checks the checker.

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

## The moving-collector floor: 2026-09-15

Measured on the adaptive port, semi (the moving shakeout), no `FPPRT_ROOTCHECK`,
one merged build per reactor (`FPP_REACTOR=` at BUILD time — `--preload` is
silently ignored by `fpp build --gc`):

```
MB      16  20  24  28  32  36  40  44  48  56  64  72  80  96 112 128
before   -   X   -   -   X   -  ok   -  ok  ok   X  ok  ok  ok  ok  ok
after   ok  ok  ok  ok  ok  ok   X  ok  ok  ok  ok  ok   X  ok  ok  ok
collections at that size:
         9   9   8   8   7   6   5   5   5   4   3   3   3   2   2   1
```

The mmc collector — the PRODUCT one, non-moving — is green at every size
measured, with zero `BADFIELD`s. So what is left is staleness (a live pointer
not rooted, or a field not traced), never a wrong shape.

The gate moved from 96 MB to 24 MB: eight collections where it used to get two.

### What was wrong

1. **A nested `let`'s written type variable minted a fresh one.** `inferLet`
   built a new named-tyvar scope for every binding and only published it as
   `tyScope` at the top level, so an inner annotation naming the enclosing
   binding's variable got a BRAND NEW one — and generalized over it.
   `let f (v : 'T) = let idT (a : 'T) = a in idT "x"` type-checked. This is
   also where the closure-witness mismatch came from: `let inline apply
   (d : Op<'T>) = …` inside a member of a class generic in 'T came out generic
   in a fresh variable, so the lifted lambda's type variables had no relation
   to the witnesses its closure carried. FIXED: a nested let seeds its scope
   from the enclosing binding's.
2. **`$cmpv` validated only `$a`.** The "is this a managed object" guard
   checked `$a`'s tid against the shape table and then used BOTH headers as
   table indices — a real key compared against a raw scalar faulted out of
   bounds in the class-id arm. FIXED: both sides, or order directly as words.
3. **A null witness read as RAW.** `load(w + 8)` on a null `w` reads address 8,
   which holds 0, which is the encoding for "raw" — so a missing witness left a
   live pointer unrooted. FIXED at every consumer (`slotGenRaw`, `rootActiveGen`,
   `lowObjR`'s `refMaskOf`) and at the producer: a closure never encodes a null
   witness, it encodes the UNKNOWN one.
4. **A lambda's witness-slot map was overwritten by a second creation site.**
   The body is emitted once and reads fixed env slots; two creators with
   different `ctx.Witness` contents left it reading whichever wrote last. 14
   lambdas disagreed in the adaptive port, two of them four witnesses against
   two. FIXED: keep only what every creator agrees on (bodies are emitted after
   every enclosing body, so the intersection is complete).
5. **A witness read out of an object was never validated.** The per-instance
   witness area is found through a table indexed by the receiver's CLASS ID, so
   an object whose cid has an entry but whose layout does not match read an
   ORDINARY FIELD as a witness; an odd int field minus one is a wild pointer
   (0x78400000 in the port, faulting inside MapExt). FIXED: a witness must be
   tagged and must land inside the descriptor pool, else UNKNOWN. This is what
   made 20 MB pass.

### What the two remaining sizes are, and what they are NOT

Measured with the probes below, on the 80 MB failure:

* the trapping value is stale ALREADY at `$blam5628`'s entry, so the closure
  machinery is not the culprit;
* `$blam5628`'s own witnesses are correct (`refmask=1` for the operation type)
  and its argument IS rooted;
* the caller's (`applyDeltaSingletonStateEff`, stamped at
  `Index/int/ElementOperation<int>`) parameters are all clean at ENTRY, and all
  four of its witnesses are right — `Index` cid 151 refMask 1, `int` refMask 0,
  both operation types refMask 1.

So the value goes stale INSIDE the stamped caller, between the field read and
the call, with every witness correct. That is where the next round starts.

`$blam4850` — the port's `let inline apply` in `MapExt.ApplyDeltaAndGetEffective`
— traps on `match n with Remove | Set v`. `FPP_MATCHDBG=1` names the value:
`NOT-AN-OBJECT`, header a forwarding word. `FPP_ARGCHK=<$blamN>` shows it is
ALREADY stale one frame up, at `$blam5628`'s entry, so the closure machinery is
not the culprit — the stamped `applyDeltaSingletonStateEff` hands it over stale.

Ruled out by measurement, so they are not retried:

* **`stripLeafRoots`** — disabled wholesale, all three sizes still failed.
* **the precise generic-aggregate shape** — forced to the conservative tagged
  form for every generic aggregate, both sizes still failed.
* **Whippet's large-object quarantine** (`hash_map_remove` on an absent key) —
  instrumented, never reached.
* **a wrong shape** — mmc is green everywhere with zero `BADFIELD`s.
* **a live pointer in a slot the collector was told to skip** — `FPPRT_ROOTCHECK=3`
  (new) checks every word of an `FK_STRUCT` that is NOT on its refoffs map and
  reports one that points at a valid object header. ZERO hits across the whole
  suite. This was the strongest remaining theory and it is dead.
* **an unrooted argument of a curried closure application** — `FPP_APPWIT=1`
  (new) reports every generic argument `lowApply` can find no witness for;
  none of them are the MapExt applyDelta sites. Rooting them unconditionally
  instead (which is what `rootParams` and `rootArgGen` do for a witnessless
  generic) was tried and is WRONG here: it chases raw scalars and broke 32 MB.
* **a misclassified argument** — `FPP_APPWIT=2` dumps every curried-call
  argument's RefKind; every `RAW` one is a genuinely raw stamp
  (`Value_201773$Index$int` and friends).

So: every root the collector can see is correct, every shape is correct, and
the value still arrives forwarded. What is left is a reference held in a wasm
local or on the operand stack across a safepoint — the one thing none of these
checks can observe. Finding it wants a COMPILE-TIME verifier (for every
reference-typed value live across a safepoint, is it in a root slot?) rather
than another runtime probe; `readAfterSafepoint` in WasmLin.fs is the analysis
that pass would be built on, and it is currently dead code.

### Tooling added for this hunt

* `FPP_MATCHDBG=1` — every match fallthrough names its scrutinee before
  trapping: NULL, a raw scalar, an unregistered header, or a real object with
  an unmapped class id. `unreachable` reports all four identically.
* `FPP_ARGCHK=1|<$blamN>` — a lifted lambda checks its argument and env at
  entry, QUIETLY unless already broken, so the first line on a call chain names
  the earliest frame that held the stale pointer.
* `FPP_WITARG=<$blamN>` — every witness that lambda holds, with refMask, type
  id and class id. NOTE the ordering trap it cost: `LDo (stmts, e)` runs stmts
  first, so the wrapper applied LAST runs FIRST — spliced the wrong way round,
  the probe ran before the witness loads and reported every witness as NULL,
  which reads exactly like a real missing-witness bug and sent two rounds of
  work at a phantom.
* `FPP_FNCHK=<$fN>` — the same for a top-level function: its reference
  parameters checked at entry, and every witness it holds printed with refMask,
  type id and class id. SECOND ordering trap, same shape as the first: this has
  to go in the preamble `bodyLow0` wraps, because the later `wrapPre` rebinding
  only reaches the struct-return path — a probe put there compiled, emitted its
  site list, and simply never ran, which reads as "that function is never
  called".
* `FPPRT_ROOTCHECK=2` now continues through a bad STRUCT field as it already
  did for a tagged one, and prints the holder's first two payload words — which
  is a closure's code-table index, the only handle back to the lambda.

## The stale-reference hunt: 2026-09-16

Still 40 MB and 80 MB. What follows is what the round actually established,
including two corrections to what the section above claims.

### Correction: the untraced-slot audit had never run

`FPPRT_ROOTCHECK=3` was added, and `fpprt_rootcheck_()` parsed only `'1'` and
`'2'` — so mode 3 read as OFF. The audit compiled, emitted nothing, and
reported zero findings, which was recorded above as "ZERO hits ... this theory
is dead". A mode that silently does nothing reports zero findings; that is not
a measurement.

It has its OWN flag now (`FPPRT_UNTRACED=1`, kept apart from the aborting edge
checks, which folding it into ROOTCHECK also switched on and which changed the
failure before the audit could speak), it covers the FK_TAGGED raw-metadata
prefix as well as the FK_STRUCT off-map slots, and it has now genuinely run:
still zero. The conclusion survives; the earlier evidence for it did not exist.

### Correction: the probes were changing the program

Every debug probe is an `LCallVoidS`, and `hasSafepointS` counted any of those
as a safepoint. A leaf body that gained one check stopped being a leaf,
`stripLeafRoots` stopped firing, and the roots it removes came back — so
turning a probe on changed the rooting of the code under test. That is why
instrumented runs sometimes PASSED where the same build failed. `isDbgProbe`
now excludes them: they call the runtime but never allocate in the collected
heap.

### The detector the previous section asked for

`FPP_STALECHK=<fn>|<a,b,c>|*` inserts, after every statement that can reach a
safepoint, a check of every register that is still LIVE — and `FPP_LOADCHK=1`
checks every load's result immediately, which needs no liveness at all. Both
report only the definite signature: a word whose header is an even address that
itself holds a live object, i.e. a reference to something that MOVED.

It took three tries to stop lying, and each wrong version produced a confident
first finding:

* **no liveness** — every DEAD register holding a forwarded pointer reported
  (the closure temp of every closure built before a call), and the "origin" it
  named was an innocent construction;
* **last-read liveness, no re-definition** — a register RELOADED from its root
  slot at the top of each match arm reported, because the reload was invisible.
  That is the shape of every correctly-rooted value in this backend: it flagged
  the rooting machinery working;
* **no arithmetic filter** — `hash % store.Length` is a large even word that can
  land on a forwarded object by coincidence, and a hash code in a hash-table
  `Add` was the whole-program run's first finding twice over. Registers used in
  mul/div/rem/shift/xor are numbers; the marking propagates across copies,
  because the arithmetic is usually done on a copy.

### What it found, and the naming trap it cost

`applyDeltaSingletonStateEff` is stamped several times, and the stamps' hashes
are ADJACENT (`$f54092490`, `$f54092491`), because their synthetic offsets are.
Which stamp is on the backtrace DIFFERS BETWEEN BUILDS. Two rounds of work went
into instrumenting `$f54092491` — the sibling — and the "contradiction" it
produced (the caller's call site clean, the callee's entry stale, in the same
run) was entirely that. ALWAYS take the frame name from the SAME build you are
instrumenting.

With the right stamp, `FPP_APPCHK` shows BOTH arguments of `mapping delta.Key
delta.Value` already forwarded at the instant the call site loads them from
their root slots — while no register in that function is ever live-stale. Two
accessor results stale together is one stale receiver.

And the collector's side is now printed rather than assumed: `FPPRT_UNTRACED=1`
also dumps the root ranges. The mutator's shadow stack IS one range of
2 097 152 slots, traced precisely and in full, every collection. Quadrupling it
changes nothing, so it is not overflowing either.

### Where this leaves it

* 50 load sites across the program hand back a forwarded pointer; the earliest
  in execution order are in `$f1769277129` (SetLeaf's neighbourhood) and
  `$f54208772`.
* Nothing the collector can see is wrong: roots clean, shapes clean, off-map
  slots clean, ranges complete.
* So a field read yields a stale value while its receiver comes out of a root
  slot — which should be impossible, and is the next thing to pin down. The
  tools to do it are now in the tree and, as of this round, do not lie.

### Correction, again: the untraced audit's CONDITION was wrong too

Getting the flag parsed was not enough. The audit reported an off-map slot only
when its value pointed at a LIVE object — which skips exactly the slot that
matters. A pointer the collector never updates points at something that has
already MOVED, so at trace time its header is an even forwarding address, and
every one of those was `continue`d past. Two rounds of "zero findings" came
from a check that could not report the thing it was written to find.

With the forwarded case added it reports two hits in the whole suite, both
`tid=1635 <i64>` at offset 4: the low half of a boxed 64-bit integer, correctly
untraced and large enough to look like an address. So the conclusion is
unchanged — no live pointer sits in a skipped slot — but this is the first time
that sentence is backed by a check that could have said otherwise.

### Where the stale reference first enters the heap

`FPP_LOADCHK=1` and `FPP_STORECHK=1` (both require `FPP_STALECHK`) check a
field read and a field write against `fpprt_slot_is_ref` — the collector's OWN
scan map — so they report only a slot the collector believes it traces that
nevertheless holds a forwarded pointer. That combination cannot be coincidence,
which is what makes them usable over a whole program where checking the word
alone drowns in raw scalars.

In execution order the FIRST stale pointer written into the heap is in
`$blam7178`, the `traverse` closure of `MapExt.neighbours`:

```
| c > 0 -> let res = traverse node.Right           // recurses, allocates
           left <- binary node.Left node.Key node.Value left
           res
```

and the value is `node.Key`, stored at offset 8 of the two-word argument tuple
built for `IComparer.Compare(key, node.Key)`. Reading the lowered form, `node`
is in a root slot and is reloaded from it for every field read, and the tuple's
fields are pushed before the allocation and popped back after — so the rooting
around it is right, and the staleness is in the value the accessor returns.

That is where the next round starts: a field read through a CURRENT receiver
returning a moved pointer, with the receiver's shape saying that slot is traced
and the audit agreeing. One of those three claims is false and all three are now
checkable.

### The receiver check, and the false positive it ends on

`fpprt_chkfield` now checks the RECEIVER first: a field that comes back moved
has two explanations that want opposite work — the slot was not traced, or the
object being read is itself a stale copy whose fields are simply its old
contents — and reporting only the field cannot tell them apart.

It reports "store into an object that is ITSELF forwarded", which would be a
lost write and a serious bug. It survives binding the store's base to a temp
(the first version re-evaluated the base expression, and the receiver of a
field store is routinely `$spop()` — so the probe popped the shadow stack a
second time and reported findings that were its own doing).

It is still a false positive, and this one is structural: **a store base is not
always an object start.** An array element store is `st[arr + 4*i + ARRHDR]`,
whose base is an INTERIOR pointer, and reading its "header" reads a neighbouring
element. The reported holders sit 0x170 apart from their "forwarded" targets —
far too close for a semispace flip, which is the tell.

That is the fourth distinct false-positive class this tooling has produced
(dead registers, reloaded registers, raw scalars, interior pointers), and each
cost a full cycle to identify. The lesson for the next round is that
whole-program stale-reference search at the LowIR level needs the field's
STATIC kind plumbed through from the emitter, not reconstructed at runtime from
the value — `refKindOfExprC` knows it at the point the check is emitted, and
passing it as a constant would kill all four classes at once.

## Precise checks, and the narrowing they bought: 2026-09-16 (later)

The fix for the noise was the one the previous section named: **let the emitter
pass the kind, instead of reconstructing it at runtime from the value.** Four
checks now do that, and they are the first ones in this hunt with no known
false-positive mode:

* `FPP_OBJCHK=1` — every STATICALLY-reference slot of a freshly built object,
  on both the concrete and the per-mask generic path, checked before AND after
  the allocation. The kind is known where the check is emitted, so there is no
  scalar to mistake for a pointer, no interior pointer (the VALUE is checked,
  never a base), and no liveness question.
* `FPP_FLDCHK=1` — field reads, split by the field's DECLARED type: a concrete
  reference takes the value check, a generic one (`'K`) takes a check that also
  reports whether the collector believes that slot is traced.
* `FPP_CELLCHK2=1` — cell reads, cell writes and RAW cell creation. A mutable
  field is a cell, and a cell built RAW registers with no ref offsets, so its
  payload is never traced; if such a cell ever held a pointer it would be
  invisible to every other check, because the cell POINTER is a properly traced
  field.
* `FPPRT_POSTROOT=1` — after the world restarts, with survivors at final
  addresses, no root may still name a moved object. This is the one question
  `FPPRT_ROOTCHECK` structurally cannot answer: it validates roots at the START
  of a collection, where a pointer to a not-yet-copied object looks perfectly
  good.

### What they rule out, now properly

* **Roots ARE updated.** `FPPRT_POSTROOT` reports nothing, ever.
* **Heap fields are clean.** Neither concrete nor generic field reads ever
  return a forwarded pointer.
* **Cells are clean.** No raw cell is created holding a pointer, none is written
  one, and the one read that looked stale resolves to `SetNode.store` — keyed
  back to its creator by naming the RAW cell's tid after the creating function,
  which only the tagged path used to do. `store` is `(data <<< 1) ||| uint32 k`,
  a genuine `uint32`; a hash-derived word landing on a forwarded object is the
  fifth false-positive class and the narrowest yet.

### The one finding left, and how far it is narrowed

`FPP_OBJCHK` reports exactly one live site, and the PRE/POST pair places it:

* in `$f1016621881` — `binary<Index, ElementOperation<int>>`, MapExt's node
  constructor — slots 0 and 3 of a six-slot tuple are **already forwarded
  BEFORE the allocation**, so the push/pop around it is not at fault;
* that function's PARAMETERS are clean at entry (`FPP_FNCHK`), and both its
  witnesses are right (`refmask=1`, `Index` cid 151 and `ElementOperation`);
* its caller `$blam7178` — the `traverse` closure, `let res = traverse
  node.Right` then `left <- binary node.Left node.Key node.Value left` — reads
  those values through accessors that are themselves instrumented and clean.

So the values are clean when read, clean when passed, clean on arrival, and
forwarded by the time the tuple is filled a few statements later. The gap is
inside `binary`, between entry and the tuple build, which is where the next
round should put `FPP_STALECHK` now that it has liveness.

### The shadow-stack balance check, and a sharp open question

Following the narrowing above into `binary`, the liveness-aware register check
names `key` and `value` — the two ActiveGen-rooted generic parameters — as live
and stale after one safepoint. Those are rooted CONDITIONALLY on their witness
refMask, pushed before each safepoint node and reloaded after, LIFO. Both
witnesses are right (`refmask=1`). So the pair is emitted correctly and the
value still comes back moved, which points at the shadow-stack POSITION rather
than the value: if a push/pop pair is ever unbalanced, every later pop reads a
shifted slot and hands back an older value.

`FPP_CONSCHECK` already checks exactly that, and it FIRES — on
`Seq.append`'s `MoveNext` (prelude line 3599), with a POSITIVE delta: a leaked
push.

Two things had to be fixed before that reading meant anything:

* **The check reported only a site, and a second print never ran.**
  `$str_of_int` allocates, and allocating on a corrupted shadow stack trips the
  collector — the reporter died of the condition it was reporting. The sign is
  now folded into the one print that works: `site*2` is a leaked push,
  `site*2+1` an over-pop. The sign matters more than the magnitude: a leaked
  push retains garbage and creeps the stack, but an OVER-pop goes below the
  CALLER's pushes, so the caller's rooted values are overwritten by whatever is
  pushed next — which reads exactly like a rooted value going stale.
* **`dumpLowE` printed every `LPrim` as `p(...)`**, so `$sp + 4` and `$sp - 4`
  were the same text. That makes a shadow-stack dump unreadable for the only
  question ever asked of it, and it cost several rounds of reading balance out
  of ambiguous notation. Ops are named now (`p:+`, `p:-`, `p:<u`, …).

With the ops visible the body reads:

```
$sp += 4 ; $sp += 4        two rootParams pushes
$sp += 4 ; $sp += 4        two object operands pushed across the alloc
<alloc>
$sp -= 4 ; $sp -= 4        popped back into the object
$sp -= 8                   rootParams pop
```

which is **balanced** — and the check still fires. That is the sharp question
to answer next, because only three things can explain it and they are all
consequential: `$sp` is modified by something outside this body (nothing in the
collector touches a mutator global, so this would be a real surprise); or the
allocation's slow path re-enters mutator code (`$gcdrain` runs cleanup
closures, but only from `GC.Collect`); or the balance check itself is wrong,
in which case its earlier firing proves nothing and this lead evaporates.

Settling that is one experiment, not a search: save `$sp` immediately either
side of the `$fpalloc` call alone and compare.

### The experiment, and what it settles

`FPP_ALLOCSP=1` brackets the `$fpalloc` call alone, saving `$sp` either side.
Across the whole suite it never fires, and the run reaches the SAME original
failure (`$blam4850`'s `ElementOperation` match). So:

* **the allocation never moves `$sp`** — the collector does not re-enter mutator
  code on the allocation path, and `$gcdrain` really is reachable only from
  `GC.Collect`;
* **the main failure is not a shadow-stack imbalance** — it reproduces
  unchanged with the bracket in place.

That leaves the balance check firing on a body that reads balanced, with the
one call in it exonerated. It is NOT self-perturbation either: exempting
`$eprints` from the safepoint predicate (so a printing body can still be a leaf)
changes nothing, and that exemption was reverted — `$eprints` is reachable from
ordinary user code, and letting `stripLeafRoots` treat a printing body as a leaf
is not worth a debug nicety.

So the balance lead is UNRESOLVED and parked, not disproved: either the check
has a flaw none of the above exposes, or `$sp` moves by a route not yet
considered. It is a side quest — the failure under investigation is not it.

## The fix: the shadow stack's depth must not depend on data

A generic value was rooted by moving `$sp` ONLY when its witness said "not
raw". So the shadow stack's DEPTH was a function of a runtime value — read once
at the push and again at the pop, out of a register that has to survive
everything in between. Any disagreement desynchronises the stack, and from then
on every pop in the frame returns a NEIGHBOUR's slot: an older pointer. That is
precisely what "a rooted value came back moved" looks like, and it is why every
check came back clean — roots WERE updated, fields WERE clean, shapes WERE
right. The value was correct; the address it was read from was not.

It never needed to be conditional. The slot is reserved unconditionally and a
raw value is stored as 0 — a null slot is skipped by the scanner, so a raw
scalar is still never chased. `$sp` is now a function of control flow alone, so
push and pop cannot disagree. Branchless: `reg & (raw - 1)`.

Four sites had the pattern: `rootActiveGen`, the `gcSlotPush`/`gcSlotPop` pair,
the curried-call argument pops in `lowRootedArgsK`, and the generic object
builder in `lowObjR`.

```
MB      16  20  24  28  32  36  40  44  48  56  64  72  80  96 112 128
before  ok   X  ok  ok  ok  ok   X  ok  ok  ok  ok  ok   X  ok  ok  ok
after   ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok   X  ok  ok  ok
```

THE LESSON, because it cost three sessions: this was reachable from evidence
held the whole time. Every implicated value — `key`, `value`, the lambda
argument — was rooted by that one mechanism, and it was the only place in the
backend where `$sp` depends on data. The search kept building sharper
instruments to find a WRONG VALUE instead of questioning the ADDRESSING.

## What 80 MB is now

A single point: 76, 78, 82, 84 and 88 all pass. It is no longer a silent trap —
`gc_extern_space_visit` says what it was handed:

```
EXTERNVISIT ref=0x03177268 hdr=0x032fa468
SEMIDBG from=[0x03280000,+0x027c0000) to=[0x00a70000,+0x027c0000) hp=0x00b06268
```

The edge points into TOSPACE. `semi_space_contains` only tests FROMSPACE — its
comment states the assumption outright ("as each live object is traced exactly
once, its refs are to fromspace and not tospace") and the matching assert is
compiled out under NDEBUG — so a tospace pointer falls through to the extern
space, which this embedder does not have, and crashes. That is how a stale
reference reports itself under semi, and the pointer is one the PREVIOUS
collection failed to update.

`FPP_OBJCHK` (before AND after the allocation, on both build paths) places the
first one in execution order in `changeWithNeighbours`, and the cell probe
narrows it further: three shapes read stale, two of which are genuine raw cells
(`SetNode.store`, a `uint32`, and `Lcg.state`, an `int` — both large even words
that land on a forwarded object by coincidence), and one that is not:
`cellW@…` — `Node<'Key,'Value>`'s mutable-field cell — read with `traced=1`.
A slot the collector DOES scan, holding a moved pointer, means the cell object
itself was not traced: a stale pointer to the CELL, one level above where every
audit has been looking.

### 80 MB: what is established, and where the tooling still lies

The cell probe now reports the HOLDER as well as the payload, and that splits
the two explanations a `traced=1` stale slot has:

* `CHKHOLDER` — the cell object itself forwarded (a stale pointer to the cell);
* silence — the cell is intact and simply was never copied.

It is silent. So the cells read stale are **dead fromspace objects that the
collector never traced**, reached through a pointer it never saw: the whole
subtree below them is intact-but-dead, which is why nothing in it ever reports
"forwarded". The readers are `Key_201675$$ref$Index` and
`Value_201773$$ref$Index` — MapExt's node accessors.

Two further analysis defects were fixed along the way, both of which had been
producing the whole-program run's "first finding":

* **the two liveness passes walked different trees.** Pass one (`rdE`) recurses
  into every operand; pass two (`goE`) recursed only into `LDo`. An `LDo`
  nested in a call argument advanced one counter and not the other, so the
  positions drifted and everything downstream compared numbers from different
  scales. Pass two now mirrors pass one operand for operand.
* **only arithmetic OPERANDS were marked as numbers, not RESULTS.**
  `(data <<< 1) ||| uint32 k` marked `data`; the register holding the result
  stayed a candidate reference, and a hash-derived word large enough to land on
  a forwarded object was reported twice as the earliest finding.
  Mul/Div/Rem/Shl/Shr/Xor/Or results are now numbers too — Add/Sub/And are NOT,
  because those are genuine pointer arithmetic here (field offsets, block
  metadata masking).

Even so the whole-program register check still reports allocation results as
live-stale (`$f54208772` r10 is the object its own `$fpalloc` just returned),
so its position bookkeeping is still not sound enough to name an origin. That
is the next thing to fix before it can be trusted — not another probe.

What IS solid for 80 MB: it is a single point (76/78/82/84/88 pass), the
failure is a stale edge into tospace reported through `visit_external_object`,
the subtree it reaches was never copied, and it is NOT the shadow-stack
imbalance, the loop hoist, the allocation path, a wrong witness, an untraced
slot, or heap resizing — each ruled out by measurement above.

### 80 MB: the bisection

Feature bisection, each one line in the emitter, each measured at 80/40/24 MB:

| switch | what it removes | 80 MB |
|---|---|---|
| `FPP_NOCLEANUP` | `GC.OnCleanup` entirely (no `$cbreg`, no `$fpwatch`) | **passes** |
| `FPP_NODRAIN` | `$gcdrain` — cleanups never run | fails |
| `FPP_NOCBREG` | only `$cbreg` — the closure is not parked in a root slot | **passes** |

So the crash needs the cleanup CLOSURES TO BE ALIVE. It is not the drain, and
`$cbreg` is not structurally wrong: `FPP_ROOTLAYOUT=1` prints the table layout —
cb slots occupy [107, 262251) of 2097152 registered, `$sp` starts at 265750, so
the region is inside the scanned range with room to spare. What `$cbreg`
changes is the LIVE SET: each parked closure keeps an `IndexNode` alive across
collections. Removing it removes thousands of live objects, and at this one
size that is the difference.

Also ruled out this round, each by measurement:

* **shadow-stack overflow** — re-tested with a 4x larger root array after the
  `$sp` fix; unchanged.
* **the by-value struct ABI** — the struct-RETURN region (`$ssp`) is the one
  piece of memory the collector never scans, and `fpprt_frame_push` (the
  mechanism for registering a stack struct's reference fields) is imported and
  NEVER CALLED, so a by-value struct holding a pointer is invisible while in
  flight. That is a real hole and worth closing on its own merits — but
  refusing the ABI entirely (`structAbiOf` -> None) does not change the 80 MB
  failure, so it is not the cause here.
* **the IndexNode constructor** — its parameter is checked at entry and is
  never stale; the stale value arrives from further up.

What remains is a latent fault whose manifestation depends on live-set size and
collection timing, which is exactly the shape of a single-point failure. The
sharpest remaining lead is still the whole-program register check, and the
honest blocker is that its position bookkeeping is not yet sound enough to name
an origin — it reports allocation results as live-stale. Fixing THAT is the
next step, not another bisection.

## The second fix: a cell allocation is a safepoint nothing wrapped

With the shadow-stack fix in, 80 MB was the last size still trapping, and a
FULL-HEAP AUDIT settled where to look. `FPPRT_HEAPAUDIT=1` walks every live
object in tospace after the world restarts and checks every slot the collector
claims to trace against the region just evacuated. It reports its COVERAGE, not
just its findings — 13136 objects over 507368 of 507368 bytes, then 20306 over
577984 of 577984 — and finds **zero missed edges**. The collector loses nothing.
So the stale pointer had to be written by the MUTATOR after a collection, out of
something the collector cannot see: a register.

And there it was, in the lowered `Node<'Key,'Value>`:

```
s16 = do{ push g8; push g10; s14 = g12; pop -> g10; pop -> g8 }g14   <- ActiveGen wrap
s15 = <alloc cell>                                                    <- NOT wrapped
st[g15+4] = g16
```

`let mutable x = e` ALLOCATES A CELL, and that allocation is synthesised by the
BINDING — neither the `ELet` node nor its right-hand side is one of the forms
`isSafepointNode` knows, so `rootActiveGen` never saw it. Every conditionally
rooted generic value live across it kept its pre-collection address.
`Node<'Key,'Value>` has three `let mutable` fields: three such allocations in a
row, so the first collects and the second is then built with a stale payload —
which is exactly the `tid=1669 <cell> off=4 FORWARDED` the store check reported.

The fix wraps the ALLOCATION, not the enclosing `ELet`: a wrap around the let
reloads only after its BODY, and the body is where the stale register is read.
`ELam` and `ECast` were added to `isSafepointNode` in the same pass — a lambda
allocates its closure, a cast to a boxed representation allocates the box, and
neither was listed.

```
MB   16  20  24  28  32  36  40  44  48  56  64  72  76  80  84  88  96 112 128 256
     ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok  ok
```

Every size from 16 MB to 256 MB passes. The gate moves to 16 MB, which collects
nine times.

## The struct hole, plugged

A by-value struct's fields ride wasm locals and its RESULT is written through a
destination on `$ssp` — a region the collector never scans — and
`fpprt_frame_push`, the mechanism for registering a stack struct's reference
slots, is imported and NEVER CALLED. A reference in there would be invisible for
as long as the struct is in flight.

It cannot happen today: `structAbiOf`'s walk sets `ok <- false` on any leaf
without an inline primitive form, and `podArrOf` separately demands
`firstRefWord = size/4`. But both are EMERGENT, and a future widening of the
layout rules would open the hole silently — with the symptom being a stale
reference while every root, shape and field audit reads clean, which is the
failure this document spent four sessions on.

So the invariant is now stated where the decision is made: `structAbiOf` refuses
the by-value ABI for a type with a reference leaf and records a warning saying
why. And `refstruct-gate` pins the property that actually matters — a struct
carrying references survives collection, by value, nested, in a mutable global
and in an array, at 4/8/16 MB, failing if a run did not collect.
