# The C backend: LowIR → C

**Status 2026-09-28: DONE.** `fpp build -o x.c` emits through `CLow.fs` and
the Core-level `CEmit.fs` is deleted. The NATIVE externs (monitors, the worker
pool, `GC.HeapRefs`) run for real — per-thread shadow stacks, loop safepoint
polls in pool-using modules — see CLAUDE.md. Gates: `native-gate`,
`native-sweep`, `native-selfhost-gate`, `native-par-gate`, and every
`cback/run.sh` parity program.

**Status 2026-09-22: being rewritten.** The previous C backend lowered Core
itself, in parallel with the wasm backend. This plan replaces it with an
emitter over the SHARED LowIR. The old design's notes are preserved in git
history; what follows is the plan of record.

## Why this rewrite

`emitC` took `Decl list` — post-Link Core — and re-derived everything
`WasmLin` derives. Two independent lowerings of one language, which is why
they drifted: on the 24k-line adaptive port the C backend emits **520**
`fpp_not_emitted` traps, in five families (`typeof` 83, field lookups such as
`.equals`/`.Format`/`.GetEnumerator` 149, type tests on list and array 142,
`NotSupportedException` 60, free-variable cases 34). Every one of those is a
construct LowIR already lowers correctly for wasm. Closing them in CEmit means
writing each feature a SECOND time, and then keeping the two in step forever.

The wasm-linear backend *is* the LowIR path — `--lowir` is a retained alias
for the same route. So after this rewrite the shape is:

    Core --(one lowering)--> LowIR --+--> wasm bytes   (EmitBin)
                                     +--> C text       (this backend)

One lowering, two emitters. Emitters are mechanical; the semantics live
upstream and are shared. A divergence between the two outputs is then an
emitter bug, not an argument about what the language means.

## The old blocker is stale

`PLAN-LOWIR.md` item 3 warned that LowIR could not yet carry CEmit's richer
value model — POD struct copy semantics, cells for captured mutables, packed
arrays, pinning — and that a naive LowIR→C would give a struct record
REFERENCE semantics where C copies, "wrong, not just slow".

That was true when written. It is not true now. Each item on that list is
carried through LowIR today and gated:

| blocker | gate |
|---|---|
| generic structs | `gstruct-lowir-gate` |
| mutable structs | `mstruct-lowir-gate` |
| struct corners, by-value ABI | `structcorners-lowir-gate` |
| packed POD arrays | `podarr-lowir-gate` |
| pinning | `pinnable-lowir-gate` |
| byref | `byref-lowir-gate` |
| captured-mutable cells | `lowir-cell-gate` |
| C interop, struct layout, extern calls | `interop-lowir-gate` |

and copy-versus-alias semantics specifically by
`conformance/suites/recordrefsemantics.fpp` (a plain record ALIASES, a
`[<Struct>]` one COPIES). So the remaining work is transliteration plus the
module-level scaffolding below — not a value-model project.

## The seam: capture LFunc

`LFunc` exists in `Core/LowIR.fs` and is currently unused. `emitFuncLow`
already computes exactly its contents: it builds a `LowCtx`, lowers the body
with `coreToLowE ctx body`, and holds the parameter registers, the register
types (`ctx.RegTys`) and the ABI plan (`sig_`, `structPlan`, `byrefPlan`,
`retStruct`). The C backend does not re-lower anything: a capture hook records
the `LFunc` at that point, and the C emitter consumes the recorded list.

This is the whole point — the wasm backend stays the producer of record, so
the C backend cannot drift from it by construction.

## What the emitter owes beyond function bodies

Bodies are the easy half. A module also needs:

1. **Globals** — `LGetGlobal`/`LSetGlobal` become C globals. Those holding
   references join the static root range (below).
2. **Constants and strings** — the interned constant pool becomes C data.
3. **A function table** — `LCallIdx` and `LCallIndirect` need an array of
   function pointers plus one C signature per arity, since C has no
   `call_indirect`.
4. **Type registration** — tids, ref-offset maps and the descriptor pool.
   These call the SAME runtime entry points the wasm startup calls
   (`fpprt_register_type_s`), so this is data emission, not new mechanism.
5. **The shadow stack** — see the decision below.
6. **An entry point** — `main` running the module inits in order.

## Decision: the FLAT shadow stack, not `fpprt_frame`

The old C backend rooted per frame (`FPPRT_FRAME`, `fpprt_frame_pod`). The
wasm path roots on one flat array — `$roots` with a byte index `$sp` — and
LowIR's rooting is already expressed that way: `gcPushAt`/`gcPopInto` lower to
stores into `$roots`.

Native `fpprt` already supports this directly: `fpprt_add_static_roots(base,
n)` registers a static range the collector reads and updates, which is exactly
what the wasm shim does for `$roots`. So the generated C declares one static
`fpprt_ref` array plus an `$sp` index, registers it once at startup, and LowIR
is emitted unchanged.

Taking this rather than the frame scheme means the rooting semantics of the C
backend are IDENTICAL to the ones the wasm gates already prove — including the
enum-representation and witness work landed this month, which is all expressed
in terms of that shadow stack. The frame scheme would re-open every one of
those questions on a second code path.

## The mapping

| LowIR | C |
|---|---|
| `W` | `uintptr_t` (the tagged value / pointer word) |
| `I64` / `F64` / `F32` | `int64_t` / `double` / `float` |
| `LReg` | a C local, dense index plus type — no allocation needed |
| `LOp` | the matching C operator; each op already names its operand type, so no inference |
| `LDo` / `LIf` / `LWhile` | statement block / `if` / `while` |
| `LBlock` + `LBreakIf`/`LBreak` | a label after the block, `goto` to it (LowIR's own comment specifies this) |
| `LTrap` | `fpp_trap()` |
| `LThrow` / `LTryStmt` | the runtime's exception routines (as the old backend already did) |
| `LTailCall` | a plain call; C compilers turn self-tail-calls into loops, and correctness does not depend on it |

`LDo` is the one shape needing care: it is an expression with statements
inside, so it emits as a statement sequence assigning a temporary, which means
the emitter must be statement-oriented with an expression-result register —
the same structure `emitLowE` already has.

## The runtime surface, measured

A real program (a recursive `fact` plus `printfn`) calls **29** runtime
helpers by name; everything else it calls is a user or prelude function, which
the capture already carries as an `LFunc`. So the helper surface is small and
enumerable, not open-ended.

LowIR names them the way the wasm module does (`$str_cat`); the C runtime
already implements them under its own names (`fpp_str_concat`), because
`runtime/fpprt-lang.h` is the language support layer the previous C backend
used and it OUTLIVES that backend — 149 functions, including strings, boxes,
closures, arrays and the structural trio. So most of this is a rename.

Mapped so far: `$cmpv $eqv $hashv $prints $eprints $str_cat $str_cmp
$str_of_int $str_of_char $lappend $fpalloc $fpallocn $fpcollect $fpallocated`.

Still unmapped, and they fall into three groups:

* **shadow stack** — `$spush`, `$spop`, `$rootswipe`. Not renames: with the
  flat root array these are inline slot operations (`roots[sp++] = v`), which
  is the point of taking that design.
* **string methods** — `$str_find`, `$strsub`, `$str_split_char`,
  `$str_trim_start_chars`, `$str_trim_end_chars`. The layer has a dispatcher
  (`fpp_str_method`) plus direct entries; these need checking one by one
  rather than guessing.
* **runtime services** — `$cbreg`, `$fpwatch`, `$gcdrain`, `$fpenvget`,
  `$isBuiltinSeq`, `$literNew`, `$literCur`, `$literNext` (the list iterator).

An unmapped name is emitted as `fpp_UNMAPPED_<name>`, an undefined symbol: the
LINK fails and names the helper. Deliberate — guessing a plausible `fpp_` name
would link against whatever matched and be wrong at runtime, which is the
failure mode this backend exists to remove.

## Where the module emitter stands

`CLow.emitModule` produces one translation unit for a real program. On
`m1-fib` that is 211 functions, 5 globals, 163 string constants, 216 type
registrations, a 115-entry code table — about 25000 lines and 1 MB of C. gcc
takes it from 1003 errors to **30**, and what remains is a CLOSED list rather
than an open-ended one.

Four structural gaps were found by compiling, not by reading:

* **Globals are definition SITES** ("(builtin):36402"), not identifiers. They
  need real mangling, with a hash when sanitising could collide.
* **A block name NESTS inside itself** in a lowered match, so one C label per
  name is both a duplicate-label error and a `goto` out of the wrong block.
  Labels are per block INSTANCE, tracked on a scope stack.
* **Lifted lambdas do not go through `emitFuncLow`.** Capturing only there
  left every closure body missing while the code table still referenced it.
* **Initialisers are named twice**: the module declares `$linitN`, and
  `emitFuncLow` is told the GLOBAL's name. They line up only positionally, so
  the capture records the name the body was actually emitted under.

## The remaining 29, by kind

Not all "runtime helpers" are runtime: several are emitted by the WASM backend
itself, so the C backend owes its own version rather than a rename.

* **Hand-emitted by the wasm backend** — `$rcmp101..103`, `$reqv101..103`,
  `$rhash101..103` (the per-arity structural trio), `$novt`/`$novt4` (the
  vtable trap rows), `$tidscans`, `$rootswipe`. These are C functions this
  emitter must write, the way it already writes `$spush`/`$spop`.
* **String methods** — `$str_find`, `$strsub`, `$str_split_char`,
  `$str_trim_start_chars`, `$str_trim_end_chars`. The layer has
  `fpp_str_method` plus direct entries; each needs checking, not guessing.
* **List iterator** — `$literNew`, `$literCur`, `$literNext`.
* **Runtime services** — `$cbreg`, `$clseq`, `$clshash`, `$fpenvget`,
  `$fpenvbyte`, `$fpwatch`, `$gcdrain`, `$isBuiltinSeq`.

One emitter bug is also open: a `LBreak` to a label that is not an enclosing
`LBlock` (the try/done shape) falls back to an undefined label instead of
being diagnosed.

## DECIDED: the word is a TARGET PROPERTY (2026-09-23)

Real pointers on every platform, `nativeint` 4 bytes or 8 as the target says —
the way every other native compiler does it. So option 2 below: `HDR`, the
slot stride and the tag scaling stop being constants and become properties of
the target being lowered for.

Design consequences worth stating before the work:

* **wasm stays at 4.** wasm32 pointers ARE 32-bit, so the wasm backend always
  lowers at word 4. Only the C backend asks for 8, and only on a 64-bit host.
  (If wasm64 ever matters, it is the same switch.)
* **The capture therefore runs its OWN lowering** at the native word, rather
  than reusing the bytes the wasm emission produced. This does not give up the
  "one lowering" property that motivated this backend — it is the same CODE,
  run twice with different target settings. What must never happen is two
  lowerings that can DISAGREE, and a parameter cannot disagree with itself.
* **The safety net is the fixpoint.** At word 4 the output must stay BYTE
  IDENTICAL. That turns a 350-site refactor from a leap into a checked one:
  if `fixpoint-linself` still reproduces stage-0, the parameterisation is
  behaviour-preserving by construction.

The scope, measured: `HDR` 242 uses and `ARRHDR` 31 — already named, so they
change in one place each. The real work is **110 raw `4 *` sites**, and they
are NOT all the word: some are genuinely 4-byte (an `int32` field, an `f32`
slot, a UTF-16 pair). Each has to be read and classified; turning a real 4
into a word would be a silent layout bug of exactly the kind this project
keeps finding the hard way. Four `ShlW 2` slot scalings go the same way.

## DONE: a native 64-bit executable, output identical to wasm

`tests/tooling/cback/m1-fib.fpp` compiled through LowIR -> C, built with gcc
against fpprt, is an **ELF 64-bit x86-64 executable** whose stdout is byte
identical to the wasm oracle:

    0 1 1 2 3 5 8 13 21 34 55 89 144 233 377 610 987 1597 2584 4181 6765 fib ok

Real 8-byte pointers, not a 32-bit build. `nativeint` is 8 here and 4 on
wasm32, which is the point.

What the word refactor touched, all verified byte-exact at word 4 after every
batch (the fixpoint is what makes a ~160-site change safe rather than brave):
field offsets, the descriptor pool and its tid table, root-table slots, the
shadow stack's own stepping, reference-array strides, object sizes and the
ref-mask word indices, and `layRefWord`. `nativeint` and `unativeint` moved
out of the `int32` group — they are pointer-sized by definition, and grouping
them with `int32` is exactly what pinned them at 4.

Three things outside the compiler needed widening too:

* `fpprt_inline_hp_addr` and `fpprt_inline_limit_addr` returned `uint32_t`.
  On wasm32 that is the same as a pointer, which is why it went unnoticed; on
  a 64-bit target the address TRUNCATED and generated code dereferenced the
  low half.
* `$str_of_int`/`$str_of_char` take a RAW machine value, not a tagged one.
  Routing them to `fpp_to_string` made it read the raw `2` as a pointer.
* A string constant's payload starts two WORDS in — 16 bytes at word 8, not
  the 8 a 32-bit layout sees.

### Two more emitter-side jobs the IR does not show

Both were invisible from the LowIR alone, because the WASM EMITTER does them
and the tree says nothing about either. Any second emitter owes them too:

* **An initialiser's result has to be STORED.** `emitFuncLow` computes the
  value; a callback outside the body stores it into the global. A backend
  reading only the body computes it and drops it — which is why a record
  global was read but never assigned, and every program that built one
  faulted on a null.
* **A reference global lives in the TRACED ROOT TABLE**, not in a plain module
  slot, so a collection can find and update it. `LGetGlobal` names it the same
  way either way and the wasm emitter redirects at emission. C now mirrors
  both (`MInitStore`, `MGlobalSlots`).

Also: inline allocation is optional (`inlineAlloc`) and OFF for C. It bumps
the collector's pointer and writes its mark-byte metadata directly — 4 MiB
block, 16-byte granule, metadata at block base plus offset >> 4 — which is a
replication of Whippet's internals: true of the wasm reactor it was written
against, an assumption against a natively built collector. `fpprt_alloc` is
correct by construction; re-enable the fast path only once the native layout
is verified.

### FIXED: `W` was two things — a pointer word AND a 4-byte int

`storLTy "int"` answered `(W, 4)`: machine type `W`, width four. On wasm32 a
value word and an `int` are both `i32`, so ONE type served both and nothing
ever had to tell them apart. At word 8 that overload writes eight bytes into a
four-byte field and clobbers its neighbour — `{X:int;Y:int}` laid out at
offsets 8 and 12 read back `0x4_0000_0007` for `3 + 4`, the two halves in one
word.

LowIR has `I32` now: `W` is the POINTER word, `I32` is an integer that is four
bytes on every target. The wasm emitter treats `I32` exactly as it treated `W`
(same instructions, unchanged bytes — the fixpoint confirms); C maps it to
`uint32_t`. A record with scalar fields now round-trips natively.

This is the same shape as every other finding in this arc, and worth stating
as the general lesson: **wasm32 makes two different things look identical**,
so a 64-bit target is what actually type-checks the value model.

### FIXED: a captured parameter kept its real type

`wReg i` stamps every register `W`. That is harmless for the wasm emitter,
which reads parameter types from the locals table, and silently wrong for a
capture: a `float` parameter came out `uintptr_t` in C, so the exact-float
printer was handed an integer and walked off its own bignum. Parameters now
take their types from `RegTys`, and the float printer receives 3.5.

### DONE: the three gate programs run natively, identical to wasm

`tests/tooling/cback/native-gate.sh` compiles `m1-fib`, `m2-data` and
`m3-classes` through LowIR -> C, builds them with gcc against fpprt, and
demands byte-identical stdout against the wasm oracle. All three pass, and it
is registered in `run-gates.sh`. The gate also asserts the binary really is
64-bit: run at word 4 it would prove nothing.

That gate is worth its minutes for one reason. **wasm32 makes different things
look identical**, and every bug below is a place where it did:

| what wasm32 conflates | what broke |
|---|---|
| a value word and a reference field | `PTRW` was a hardcoded 4, so a reference field took four bytes and the NEXT field started inside it — storing that field wrecked the pointer's high half |
| a value word and a union tag | the tag is stored and read as one `W` and was LAID OUT as an `int`, so Item1 overlapped it |
| a value word and an array's length | array payloads start at `HDR + 4`; that is `ARRHDR` only when the word is four |
| a value word and a descriptor slot | the descriptor pool was emitted as `uint32_t` slots — and a slot may hold an ADDRESS |
| a value word and a table index | `LCallIndirect` is a CLOSURE call (env + a code index), not a call through a function pointer |
| `unsigned int` and `uintptr_t` | `0u - 330u` is computed at 32 bits, so `dp < 0 - 330` was TRUE for dp = 1 and every float parse answered zero |
| a witness word offset | refMask is descriptor WORD 2, written as the literal 8 |
| a vtable slot stride | a row is a run of pool WORDS, indexed `4 * slot` |

### What a second emitter owes that the IR does not show

This is the running list, and it grew: every item is something the WASM
EMITTER does from context the tree says nothing about.

* **An initialiser's result has to be STORED** (`MInitStore`).
* **A reference global lives in the TRACED ROOT TABLE** (`MGlobalSlots`).
* **A global has a TYPE** — its initialiser's result type. Declared
  `uintptr_t`, a `float` binding CONVERTS on the way in instead of holding the
  value.
* **A register's type is the one its OCCURRENCES carry**, not the one the
  allocation table recorded: `freshTmp` files every temporary as `W` and the
  wide-value sites spell the same id `fReg`/`lReg` at the use. Harmless for
  wasm, which declares locals from those occurrences; silently wrong for a
  second emitter, where a double flowed through a `uintptr_t` local.
* **Capture-free closures are module SINGLETONS** (`MCloData`) — startup data
  like the string constants. A body only reads the slot, so a backend that
  builds none reads a null and calls through it.
* **The startup INT ARRAYS** (`MIntArrays`) — the tid -> shape-info table the
  structural trio walks, the cid-equivalence table, and the per-cid witness
  offsets. All three are fpprt int arrays parked in root slots. Note they are
  FOUR-BYTE elements: the word is the pointer width, not the element width,
  and reading them by the word runs off the end into the next object.
* **The structural trio is EMITTED, not a runtime routine.** `$eqv`/`$cmpv`/
  `$hashv` are hand-written wasm, and the runtime's `fpp_eqv` beside them is
  NOT a substitute — it belongs to the old C backend, whose scalars are TAGGED
  and whose tables nothing here fills. Routed there, a record compared unequal
  to itself and nothing was reported. `CLow.emitTrio` writes C versions against
  the same tables, plus `$atoi`/`$atol`, which are also hand-emitted and take a
  string POINTER to a RAW machine value.

Two details inside the trio that cost a debugging round each:

* **A row that is the walker itself is not a row.** The wasm backend installs
  per-record `$reqv<cid>`/`$rcmp<cid>`/`$rhash<cid>` specialisations as a FAST
  path; this emitter has only the general descriptor walk, which is the same
  answer — the wasm battery passes with the specialisations switched off, and
  that is what says so. Left dispatched, the row calls straight back into the
  walker and the first record comparison recurses until the stack ends.
* **"Is this word an object?" has no cheap native answer.** On wasm the bound
  is linear memory. Natively the collector owns the only authoritative one, and
  `gc_heap_contains` is the wrong question under semi: it is the TRACING
  predicate (from-space only), so during mutation it answers no for every live
  object. `fpprt_maybe_object` asks `gc_dbg_live`, which checks both regions
  plus the large-object space, and falls back to `gc_heap_contains` for
  collectors with no such split.

### The helper surface, closed

Every `$`-named helper the conformance corpus reaches now has a C answer, and
`fpp_UNMAPPED_` appears in none of the 120 suites' emitted code. Three groups,
and the reason each had to be WRITTEN rather than mapped is the same:

* **the structural trio** (`$eqv`/`$cmpv`/`$hashv`, plus the per-record
  specialisations) — the runtime's `fpp_eqv` belongs to the old C backend,
  whose scalars are TAGGED and whose tables nothing here fills;
* **the string layer** (`$str_cat`, `$streq`, `$str_find`, `$strsub`,
  `$str_trim`, `$str_replace`, `$str_split_char`, `$str_upper`/`lower`,
  `$str_chars`, `$str_pad`, the two `$str_trim_*_chars`, `$str_insert`,
  `$str_remove2`, `$str_of_int`/`_of_char`, `$atoi`/`$atol`, `$ltoa_s`,
  `$ultoa_s`, `$ftoa_s`) — every string object carries the COMPILER's string
  tid, not the runtime's reserved `FPP_TID_STR`, so a string built by a
  runtime routine is a different SHAPE and the walkers stop recognising it;
* **the lists and iterators** (`$lappend`, `$literNew`/`Cur`/`Next`,
  `$isBuiltinSeq`) — a cons cell's tid is chosen per ELEMENT KIND, so append
  rebuilds with the source cell's own tid rather than a uniform one.

Three traps inside that work, each a different shape of the same lesson:

* **seq-ness is a CLASS ID question.** There is no list TID to compare
  against — a raw-headed list carries a tid whose refoffs exclude the head —
  so `$isBuiltinSeq` asks the descriptor for the cid. Comparing the three tids
  the module happens to name missed every concrete one, and a `String.concat`
  over a list fell through to a vtable row that does not exist.
* **the empty list is NULL, and wasm can dereference it.** `$literNew` reads a
  header at address 0, gets a cid of 0, and builds a list iterator over
  nothing — the right answer by accident. Natively the same read faults.
* **a zero in a descriptor POINTER slot means ABSENT**, not "the descriptor at
  pool index 0": `runOf` answers 0 for an empty field run. Writing those slots
  as addresses broke every program.

### DONE: 119 of the 120 conformance suites run natively

`tests/tooling/cback/native-sweep.sh` runs the native gate over every suite in
ONE pass — one compiler start-up emits all the C, then the oracle/cc/run/diff
leg goes 8-way parallel. The old shape cost ~30 s per suite in start-up alone,
an hour for the corpus; this is a debugging loop rather than an overnight job,
and it is what found everything below. Each failure prints its first diff line,
so the output is a work list.

The one that still fails is `forexpression`, and it fails on **wasm** — see the
open list.

### What word 8 found, in one table

Every entry is a place where wasm32 makes two different things look identical,
and the native target is what told them apart.

| conflated | what broke |
|---|---|
| `int` and the word | no integer operation wrapped: `Int32.MaxValue + 1` answered 2147483648, `1 <<< 31` came out positive |
| a shift count and its width | `i32.shl` takes the count MOD 32 and C's shift is undefined past the width, so `1 <<< 32` was 0 rather than 1 |
| a signed and an unsigned 4-byte slot | an `I32` read as `uint32_t` handed a negative `int` back as 2147483648 |
| a reinterpret and nothing at all | int-to-uint32 before `Radix` is free on wasm32, so it was written as nothing and `%x` of -1 grew a digit |
| a char array and an int array | a char is a uniform WORD, so `ToCharArray` handed back two chars per element |
| the value stack and a return value | a struct global's initialiser leaves its LEAVES on the wasm stack; LowIR has no multi-value return |
| a code index and a function pointer | `LCallIndirect` is a CLOSURE call — env plus an index — not a call through a pointer |
| wrapping and undefined behaviour | signed overflow is UB in C and gcc folds on it: `Int64.MinValue = Int64.MinValue` was FALSE with both sides printing correctly |
| a catch block's fall-through and a return | an exception no `with` clause matched was SWALLOWED |
| `obj ()` and the unit value | it lowered to a call THROUGH unit, so any two `obj ()` were reference-EQUAL |

`WrapI32S`/`WrapI32U` and `ShlI32`/`ShrSI32`/`ShrUI32` are how the integer half
is expressed: they emit NOTHING on wasm32, where an `int` already rides an i32,
which is what let the whole value model change without moving a byte of the
wasm module. The corpus fixpoint is the proof, and it stayed byte-exact through
every one of these.

### A GC bug the native target exposed, and its fix

`FK_TAGGED` is the conservative shape for an object some of whose slots the
compiler could not classify. It is not conservative: its only exclusion is a
raw PREFIX, so it also scans the slots that ARE known to hold a raw scalar —
and in this model an `int` is an UNTAGGED word, which "skip the odd ones" does
not protect.

`Seq.init 100000 f`'s enumerator is exactly that shape (`[n : int; f : int ->
'a]`, the stamped clone unable to classify `f`), and the collector chased the
count 100000 as a pointer. It reproduces on WASM:

    wasmtime … --env FPPRT_HEAP_MB=4 --env FPPRT_ROOTCHECK=2 seqmod.wasm
    BADFIELD tid=246 kind=tagged slot=1 of=4 val=0x000186a0
    EXTERNVISIT ref=0x000186a0 hdr=0x00000000

`FK_TAGGED_MAP` (runtime kind 6) is the tagged walk restricted to a MAP of
slots: the unresolved ones keep the tag test, the known-raw ones are simply not
in the map. It cannot regress — it strictly removes edges that were chased.
Both `lowObjR` fallback paths use it. Rebuild the reactors
(`tests/tooling/gc/build-reactor.sh`) after touching the embedder, or a program
built against the old one dies with `EMBCRASH unknown kind=6`.

### The diagnostics that found these

Each of these exists because the bug it found was otherwise unattributable, and
each answers a question the others cannot:

* `FPP_CIDDUMP=1` — the class-id table, for reading a shape key (`s:136:3:…`)
  back to the type that built it.
* `FPP_KINDDBG=1` — the ref-kind each field slot was classified as, per
  construction, with the value expression behind it. A `g` here is what sends
  an object to the conservative shape.
* `FPP_CONSDBG=1` — the same for a cons cell's head, which is where a raw
  scalar in a scanned slot keeps turning up.

### A comprehension's cons cell, and the second GC bug

A comprehension's reverse loop — and `yield!`'s splice — conses from a
SYNTHESIZED binder, which carries no type. So `refKindOfElemC` fell to its
RKRef catch-all and the cons cell declared a raw int head a REFERENCE. Two
lines, and it failed on WASM too:

    let a = [| for i in 0 .. 1000 -> [| for j in 0 .. i -> j |] |]
    printfn "%d" a.Length

    BADFIELD tid=169 kind=struct refslot=0 off=4 val=0x00000002

NEITHER EXISTING PATH WAS SOUND. Declaring the head a ref chases a raw int,
and the runtime-shape cons decides by the head's TAG, which in the raw-int
model cannot tell an even integer from a pointer. The answer is to take the
shape from the SOURCE CELL rather than from the binder's type: `$conslike`
(Lower, three sites) reads the tid out of the cell it is copying from and
allocates the new cell with it, so the head's kind is whatever the list
already had. `FPP_CONSDBG=1` prints each cons head's classification, which is
what named the binder (`var:_ch:?`) in the first place.

### THE SELF-HOST WORKS

The native binary compiles the compiler's own 31 sources and its answer is
byte-identical to stage-0's: 21,739,580 bytes, `cmp` clean, 2m51s across 33
translation units. `tests/tooling/cback/native-selfhost-gate.sh` is that
check as a gate (default corpus ~3 min; `self` runs the full leg).

What had blocked it for a long time was neither a missing feature nor a
miscompile — **the C shadow stack was too SHALLOW**. It was sized
`MRootSlots + 262144` against the reactor's `FPPRT_WASM_NROOTS = 2097152`, a
quarter of it, and this language RECURSES: the compiler's own lexer goes
~24,000 frames deep over the prelude, each pushing several roots. `$sp` ran
off the end, the pushes wrote into whatever followed the array, and the
matching pops read that back — so the failure was a WRONG VALUE out of a
neighbouring object, not a crash at the overflow. The garbage word
`0x65007500640020` decodes as `" due"` in UTF-16: a string constant stored
after the root array. `max 2097152 (md.MRootSlots + 262144)` is the fix.

Three wrong diagnoses were taken and abandoned on the way, all worth not
repeating: "a string comparison was handed something that is not a string"
(`fpp_wstr_cmp` was merely the innermost frame), "stack overflow" (the
big-stack thread is genuinely needed, but the depth was identical at 8 MB,
unlimited and 8 GB), and "a null descriptor" (the zero-descriptor hardening
is valid and changed nothing here). Each was a plausible reading of the
backtrace; none was tested against a toggle before being believed.

### The runtime-facing paths 120 green suites cannot see

The conformance sweep is all pure computation. Nothing in it registers a
cleanup, takes a weak reference or pins — and those are exactly the paths
where the C emitter TALKS TO THE RUNTIME rather than emitting arithmetic, so
a gap there survives a completely green sweep. Running the GC tooling
programs natively found one immediately: `$fppin`/`$fppunpin` were unmapped,
and the emitted C called `fpp_UNMAPPED_$fppin…` — a link error for any
program using `fixed`, and nothing else.

`native-gc-gate.sh` is that check. Cleanup, weak and enumref run under semi;
pin runs under **mmc**, because pinning is per-object and semi refuses it
outright (`fpprt: this collector cannot pin`) rather than silently not
pinning. `NATIVE_GC=mmc` on `native-gate.sh` selects it — and it must build
at **-O2**: mmc's tracer is `always_inline` through an indirect callee, which
gcc can only resolve with optimization on, so -O1 fails the BUILD with
"inlining failed in call to always_inline" and reads as a source error.

All four match the wasm oracle line for line.

### How fast the native compiler is, measured

The compiler's own 30 sources plus the drive file — 64,793 lines, 3.5 MB —
compiled by each of the three things that can compile them. Quiet box
(i7-9700E), best of two, and all three outputs are BYTE-IDENTICAL
(21,832,009 bytes of wasm for the two F++ legs), which is what makes the
comparison mean anything.

| compiler | host | time |
|---|---|---|
| F++ stage-0 | .NET | **24.4 s** |
| fsc (the F# compiler, same sources to IL) | .NET | **33.7 s** (Fsc task; ~35 s wall) |
| F++ native, cc `-O2` | native ELF | **39.5 s** |
| F++ native, cc `-O0` | native ELF | 144 s |

So the native compiler is **1.17x fsc** and **1.62x the same compiler running
on .NET**. The gap to .NET is the interesting number — it is the cost of this
backend's output, not of the language: the same F++ code is 1.4x FASTER than
fsc when .NET runs it.

QUOTE THE `-O2` NUMBER. `build.sh` defaults to `-O0` and that is the right
default FOR THE GATE — `-O2` on 114 MB of generated C takes 400 s to compile
against 62 s, which is six minutes added to a gate to save a hundred seconds
in it. But a compiler built that way runs 3.6x slow, and reading 144 s as
"the native compiler's speed" is wrong by a factor of nearly four.

### Closed (2026-10-02)

* **A global named two ways** — `MGlobals` reports the IR's own `$g<hash>`
  names now; the dead site-named declarations are gone.
* **The target word is a mutable global** — safe as it stands: every emission
  path (wasm and the capture) runs under `WasmLinGate.gate`, so two targets
  cannot interleave in one process.
* **Inline allocation natively.** The bump-pointer fast path is word-agnostic;
  each thread binds its own `$ahp`/`$alim`, and the allocation-table writes are
  guarded by `$atbl` (`fpprt_inline_table`), so BOTH collectors take it — semi
  is a table-less bump allocator that hands out zeroed memory. avl 2269 → 2016
  ms (mmc), trees 1252 → 1111 (semi); a parallel allocating kernel went from
  slower-than-one-core to 1.9x on 8.
* **The helper layer is complete.** Every runtime/helper name the lowering can
  call is mapped or emitted (audited against WasmLin's call sites): `$atof`,
  `$ftoa6`, `$memsize`, `$memcopy` and raw `Memory.alloc` gained C twins; the
  wasm debug instruments are native no-ops; JS interop is a compile-time error
  ("not available in a native build"), not a C compile failure. The dead
  `FPP_TODO` stubs are deleted.
* **`fpprt_tid_scans` divided by 4** (wasm's word) for tagged objects — fixed,
  and cached per tid as a 64-word scan mask (it ran per list element).
* **`fpp native -o prog <files>`** builds the executable: emit, compile and link
  against fpprt (runtime located from the checkout or `FPP_RUNTIME`, objects
  cached per collector in `~/.cache/fpp`). `FPP_NATIVE_GC=mmc|semi`.

### Measured 2026-10-02 (compiler compiling itself, i7-9700E, best of two)

| compiler | time |
|---|---|
| F++ on .NET, cold (JIT included) | 24.3 s |
| F++ on .NET, warm | 18.7 s |
| F++ native, gcc -O2, semi (before today) | 41.6 s |
| F++ native, gcc -O2, semi (inline alloc, cached witness masks, inlined scan check) | **40.1 s** |
| F++ native, gcc -O2, mmc | 49.2 s |

All outputs byte-identical (21,712,260 bytes). Two things moved it, both from
profiles: the per-element `refMask` reload in generic code (now one register
per function, seeded in the preamble — also 1% smaller wasm) and the scan
check's call. Inline allocation moved `fpprt_alloc` from 3.7% to 0.1% of the
profile, but that time reappears in the callers: the compiler is not
allocation-bound.

**What is left is structural**, and not a finishing item: every pointer local
in the generated C lives on an EXPLICIT shadow stack (push, reload, pop through
memory), because the LowIR is shared with wasm, where nothing else can find a
root. .NET keeps those in registers with stack maps. Closing the remaining
~1.65x means conservative stack scanning (Whippet supports it for mmc) or
stack maps for the native target — a redesign of how the native target roots,
with the LowIR's push/pop becoming optional per target.

### The collector is part of every native measurement

The self-host build defaults to **semi** (`GC=semi ./build.sh`), the copying
shakeout collector — and for the compiler's own run it is the FASTER one:
41.6 s against mmc's 49.2 s on the same sources (mmc pays in tracing and hole
search). For the allocation benchmarks it is mixed (trees: semi 1111, mmc 946;
avl: semi 1763, mmc 2016). `fpp native` defaults to mmc because only mmc has
threads and per-object pinning; a single-threaded batch program may want semi.
