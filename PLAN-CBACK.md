# The C backend: LowIR → C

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

## THE WORD IS 32 BITS — the finding that shapes native support

The module compiles clean (0 errors, ~27800 lines), links against fpprt on
x86-64, and runs into the first initialiser. It faults there, and the reason
is not a missing helper:

    r10 = *(uintptr_t *)((char *)(g_ahp) + 0);        /* faults        */
    ... (r7) + (((r8) + 1u) * 4u) ...                 /* 4-byte stride */

LowIR as captured is lowered for a **32-bit word**: `HDR` is 4, slots are
4 bytes, offsets are `4 * i`, and the arithmetic is i32 — all inherited from
wasm32, where that is exactly right. Compiling it with a 64-bit `uintptr_t`
breaks every offset, and `fpprt_inline_hp_addr` returns `uint32_t`, so a
64-bit heap address is truncated before the generated code ever reads it.

Confirmed, not inferred: the same file compiles clean with `-m32`.

So native has three options, and this decides the shape of the work:

1. **Build 32-bit** (`-m32`, runtime included). Matches the model exactly and
   needs no compiler change, but confines native to 32-bit targets — a poor
   fit for the goal of linking ordinary C libraries, which are 64-bit.
2. **Parameterise the word** in the lowering: `HDR`, the slot stride and the
   tag shift become properties of the target rather than constants. This is
   the real fix, it is bounded (they are constants in `WasmLin`, not a
   pervasive assumption), and it would serve wasm64 as well.
3. Keep C output 32-bit-only and treat it as a wasm sibling — which gives up
   the reason for having it.

(2) is the one worth doing, and it should be settled BEFORE the remaining
helper work: a 64-bit word changes the offsets those helpers compute.

## Validation, in order

Each step is a gate that already exists, so the backend is checked from the
first function:

1. **`tests/tooling/cback/run.sh`** — the differential harness: compile a
   program through both backends, run both, diff stdout. Today it compares two
   independent lowerings, which is why it has been hard to keep green; after
   this it compares one lowering through two emitters, which is a far sharper
   test.
2. **The ten existing cback gates** — m1-fib, m2-data, m3-classes, exceptions,
   interfaces, strings, type tests, cells, standalone, plus the struct and ABI
   set listed above.
3. **`interop.fpp` with `interop-native.c`** — the C ABI contract, checked
   from both sides at runtime by an independently written C file. This is the
   acceptance test that matters most for the mix-and-match goal, and it must
   not be weakened.
4. **The adaptive port** — where the old backend emitted 520 traps. The target
   is zero, because the constructs behind them are lowered upstream.
5. **The self-host fixpoint through C** — compile the compiler with the C
   backend and check that binary reproduces stage-0 byte for byte. Same
   acceptance test the wasm path already passes.

## Migration order

Build the new emitter ALONGSIDE the old one, move the gates over, delete the
old one once they are green. Not the reverse: deleting first leaves the new
emitter with no oracle on exactly the path where the C ABI has to be right,
and the ten gates plus `interop-native.c` are the valuable part of the current
backend — far more so than its 4000 lines.

## Open questions

* **Compile time of the generated C.** Nobody has measured cc on output at
  scale; the adaptive port emits roughly 15 MB. If that is slow, the escape
  hatch is a library backend (libtcc, MIR) for debug builds fed by the same
  emitter — not a redesign.
* **C-callable exports.** Consuming C is gated; EXPORTING F++ as a C library
  (non-static functions plus generated headers) is what makes "write wrappers,
  ship libraries" symmetric. It is nearly free once the emitter models
  declarations, and should be designed in rather than bolted on.
* **C holding GC references.** Today's interop contract is blittable structs
  and pinned arrays — deliberately the safe subset, since the collector moves.
  A C library that STORES a reference across a collection needs pinned handles
  or a handle table. Decide this before wrappers assume the loose version.
