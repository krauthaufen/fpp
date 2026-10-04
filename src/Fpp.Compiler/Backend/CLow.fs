/// LowIR -> C. PLAN-CBACK.md.
///
/// The SECOND emitter over the shared LowIR, beside the direct wasm one. It
/// does not lower anything: `Workspace.CaptureProgramLowIR` hands it the very
/// tree the gated wasm backend emits, so the two cannot disagree about what
/// the language means. A divergence between their outputs is an emitter bug.
///
/// It replaced the old `CEmit` (deleted), which consumed post-Link Core and re-derived
/// every lowering decision itself — a second lowering of the language, and the
/// reason it accumulated 520 `fpp_not_emitted` traps on the adaptive port
/// while the wasm path compiled the same programs.
///
/// Statement-oriented on purpose. LowIR's `LDo` is an EXPRESSION carrying
/// statements, which C has no equivalent for, so every expression emits into a
/// destination: `emitInto dst e` appends statements and leaves the value in
/// `dst`. Pure operand trees still come out as one C expression through
/// `simple`, so the output stays readable and cc's own parse stays cheap.
module Fpp.Backend.CLow

open Fpp.Prelude
open Fpp.Core.LowIR

/// The C spelling of a machine type. `W` is the tagged value word: a pointer
/// or a shifted scalar, so it must be the pointer-width UNSIGNED integer —
/// `uintptr_t`, never `int`. Signedness is carried by the OPERATION (LowIR
/// names it: `DivSW` vs `DivUW`), which is exactly what lets one C type serve.
let cTy (t : LTy) : string =
    match t with
    | W -> "uintptr_t"
    | I64 -> "int64_t"
    | F64 -> "double"
    | F32 -> "float"
    // narrow types NAME A LOAD OR STORE WIDTH, never a local. Unsigned, so a
    // byte read is zero-extended into the value word — the sign-extending
    // reads LowIR wants are spelled as an explicit operation, not implied by
    // the access width.
    | I8 -> "uint8_t"
    | I16 -> "uint16_t"
    // four bytes on every target — an `int` field, never a pointer. SIGNED, so
    // a load sign-extends into the value word: read as `uint32_t`, a negative
    // `int` came back out of an array as 2147483648.
    | I32 -> "int32_t"
    | U32 -> "uint32_t"

/// the signed view of the value word, for the signed word operations
let private sTy = "intptr_t"

let private regName (r : LReg) : string = "r" + string r.Id

/// The names this module actually EMITS. `cname` consults it first: a `$`
/// name that was captured is a function of ours (`$linit0` is an initialiser,
/// not a runtime helper), and only a name we did not emit can be a runtime
/// import. Guessing from the prefix instead mistook the initialisers for
/// helpers and emitted calls to symbols nothing defines.
let mutable private emittedNames : Dict<string, bool> = dictNew ()
/// globals that live in the traced root table. The wasm emitter redirects
/// them at emission, so the IR still says `LGetGlobal`; do the same here or a
/// reference global reads a C slot nothing ever wrote.
let mutable private globalSlots : Dict<string, int> = dictNew ()
/// globals whose machine type is NOT the value word — a `float` module binding
/// is a `double` slot, and reading one through a `(uintptr_t)` cast converts
/// the value instead of carrying it
let mutable private globalTys : Dict<string, LTy> = dictNew ()


/// A C IDENTIFIER from an F++ name. Function names are already mangled
/// (`$f1234`), but a GLOBAL is its definition site — "(builtin):36402",
/// "t.fpp:192" — which is not an identifier in any C dialect. Sanitising
/// alone can collide (`a.fpp:1` and `a_fpp:1` both become `a_fpp_1`), so a
/// name that needed changing carries a hash of the ORIGINAL. Names that were
/// already identifiers are left exactly as they are, so the output stays
/// readable and diffable.
let private cident (s : string) : string =
    let mutable clean = true
    let mutable out = ""
    for ch in s do
        if (ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z')
           || (ch >= '0' && ch <= '9') || ch = '_' then out <- out + string ch
        else
            clean <- false
            out <- out + "_"
    if clean then out else out + "_" + string (abs (strHash s))

/// the C lvalue a global name denotes
let private globalRef (g : string) : string =
    match dictTryFind globalSlots g with
    | Some slot -> "FPP_ROOTS[" + string slot + "]"
    | None -> "g_" + cident g

/// A binary operator's C form, or None when the op needs a call or a cast.
/// Each LowIR op names its operand type, so there is no inference here — the
/// only decision is whether the operands need a signed or unsigned view.
let private binOp (op : LOp) : (string * string) option =
    // (C operator, operand cast: "" = none)
    match op with
    | AddW -> Some ("+", "") | SubW -> Some ("-", "") | MulW -> Some ("*", "")
    | AndW -> Some ("&", "") | OrW -> Some ("|", "")  | XorW -> Some ("^", "")
    | ShlW -> Some ("<<", "")
    // the count is taken MOD 32, as wasm's i32 shifts do; the operand is the
    // low 32 bits. `1 <<< 32` is `1 <<< 0` and answers 1.
    | ShlI32 -> Some ("fpp_shl32", "call") | ShrSI32 -> Some ("fpp_shrs32", "call")
    | ShrUI32 -> Some ("fpp_shru32", "call")
    | DivUW -> Some ("/", "") | RemUW -> Some ("%", "") | ShrUW -> Some (">>", "")
    | DivSW -> Some ("/", sTy) | RemSW -> Some ("%", sTy) | ShrSW -> Some (">>", sTy)
    | EqW -> Some ("==", "") | NeW -> Some ("!=", "")
    | LtUW -> Some ("<", "") | GtUW -> Some (">", "")
    | LeUW -> Some ("<=", "") | GeUW -> Some (">=", "")
    | LtSW -> Some ("<", sTy) | GtSW -> Some (">", sTy)
    | LeSW -> Some ("<=", sTy) | GeSW -> Some (">=", sTy)
    // WRAPPING ARITHMETIC IS UNSIGNED. Signed overflow is undefined in C and
    // gcc acts on it: `0L - Int64.MinValue` computed as int64_t let the
    // compiler fold a later comparison against the same literal to FALSE,
    // while the value itself printed correctly. wasm's i64.sub simply wraps,
    // so the unsigned form is what reproduces it.
    | AddL -> Some ("+", "uint64_t") | SubL -> Some ("-", "uint64_t")
    | MulL -> Some ("*", "uint64_t")
    | AndL -> Some ("&", "") | OrL -> Some ("|", "")  | XorL -> Some ("^", "")
    // a 64-bit shift takes its count MOD 64, as wasm's i64 shifts do — and in
    // C a shift by 64 is undefined, so `1L <<< 64` answered anything at all
    | ShlL -> Some ("fpp_shl64", "call")
    // EXPLICITLY SIGNED. The wrapping ops above produce a `uint64_t`-typed C
    // expression, and C's usual conversions then make a signed `/` or `%` over
    // one of them UNSIGNED: `-7L % 2L` answered 1, while the same computation
    // through a bound variable answered -1.
    | DivSL -> Some ("/", "int64_t") | RemSL -> Some ("%", "int64_t")
    | ShrSL -> Some ("fpp_shrs64", "call")
    | DivUL -> Some ("/", "uint64_t") | RemUL -> Some ("%", "uint64_t")
    | ShrUL -> Some ("fpp_shru64", "call")
    | EqL -> Some ("==", "") | NeL -> Some ("!=", "")
    | LtSL -> Some ("<", "int64_t") | GtSL -> Some (">", "int64_t")
    | LeSL -> Some ("<=", "int64_t") | GeSL -> Some (">=", "int64_t")
    | LtUL -> Some ("<", "uint64_t") | GtUL -> Some (">", "uint64_t")
    | LeUL -> Some ("<=", "uint64_t") | GeUL -> Some (">=", "uint64_t")
    | AddF -> Some ("+", "") | SubF -> Some ("-", "")
    | MulF -> Some ("*", "") | DivF -> Some ("/", "")
    | EqF -> Some ("==", "") | NeF -> Some ("!=", "")
    | LtF -> Some ("<", "") | GtF -> Some (">", "")
    | LeF -> Some ("<=", "") | GeF -> Some (">=", "")
    | AddS -> Some ("+", "float") | SubS -> Some ("-", "float")
    | MulS -> Some ("*", "float") | DivS -> Some ("/", "float")
    | EqS -> Some ("==", "float") | NeS -> Some ("!=", "float")
    | LtS -> Some ("<", "float") | GtS -> Some (">", "float")
    | LeS -> Some ("<=", "float") | GeS -> Some (">=", "float")
    | _ -> None

/// the unary and conversion ops, as a C prefix and suffix around the operand
let private unOp (op : LOp) : (string * string) option =
    match op with
    | NegF -> Some ("-(", ")")
    | NegS -> Some ("-(float)(", ")")
    | AbsF -> Some ("fpp_fabs(", ")")
    | AbsS -> Some ("fpp_fabsf(", ")")
    | SqrtF -> Some ("fpp_sqrt(", ")")
    | SqrtS -> Some ("fpp_sqrtf(", ")")
    | TruncF -> Some ("fpp_trunc(", ")")
    // conversions: a cast says it all, and LowIR already picked the signedness
    | WToL -> Some ("(int64_t)(" + sTy + ")(", ")")
    | WUToL -> Some ("(int64_t)(uintptr_t)(", ")")
    | LToW -> Some ("(uintptr_t)(", ")")
    | WToF -> Some ("(double)(" + sTy + ")(", ")")
    | WUToF -> Some ("(double)(uintptr_t)(", ")")
    | FToW -> Some ("(uintptr_t)(" + sTy + ")(", ")")
    | LToF -> Some ("(double)(", ")")
    | LUToF -> Some ("(double)(uint64_t)(", ")")
    | FToL -> Some ("(int64_t)(", ")")
    | PromF -> Some ("(double)(", ")")
    | DemF -> Some ("(float)(", ")")
    // reinterpretations: memcpy-shaped helpers in the runtime header, never a
    // pointer cast — type-punning through a cast is undefined and gcc at -O2
    // is entitled to assume it never happens
    | Bits2F -> Some ("fpp_bits2f(", ")")
    | F2Bits -> Some ("fpp_f2bits(", ")")
    | Bits2D -> Some ("fpp_bits2d(", ")")
    | D2Bits -> Some ("fpp_d2bits(", ")")
    // an `int` is 32 bits: take the low half back into the value word, signed
    // or unsigned as the kind says. See LowIR's note — this is where wasm32's
    // free wrapping has to be paid for explicitly.
    | WrapI32S -> Some ("(uintptr_t)(intptr_t)(int32_t)(", ")")
    | WrapI32U -> Some ("(uintptr_t)(uint32_t)(", ")")
    | _ -> None

/// Is this expression a pure operand tree — no `LDo`, so it can be emitted as
/// one C expression rather than a statement sequence? Calls count: C evaluates
/// them in an expression, and LowIR has already ordered anything whose
/// evaluation order matters into explicit statements.
let rec private simple (e : LExpr) : bool =
    match e with
    | LConstW _ | LConstL _ | LConstF _ | LGet _ | LGetGlobal _ -> true
    | LLoad (_, a, _) -> simple a
    | LAlloc a -> simple a
    | LPrim (_, xs) | LCall (_, xs) | LTailCall (_, xs) -> List.forall simple xs
    | LCallIndirect (_, f, xs) | LCallIdx (_, f, xs) -> simple f && List.forall simple xs
    | LDo _ -> false

/// Only a program that starts the worker pool ever has a second mutator, and
/// only then can a loop that never allocates hold a collection hostage. A
/// poll per iteration costs up to 15% on a tight loop (sort, matmul, nbody),
/// so a single-threaded program does not pay it. Set per module.
let mutable private pollLoops = false

type CBuf =
    { Out : Vec<string>
      mutable Indent : int
      /// a dense counter for the temporaries `LDo` regions need
      mutable Tmp : int
      /// LowIR block name -> the C label currently standing for it, innermost
      /// first. The same block name NESTS inside itself in a lowered match, so
      /// one C label per name would be a duplicate-label error and, worse, the
      /// inner `goto` would leave the wrong block.
      mutable Labels : (string * string) list
      mutable LabelSeq : int }

let private line (b : CBuf) (s : string) : unit =
    let mutable pad = ""
    for _ in 1 .. b.Indent do pad <- pad + "    "
    vecAdd b.Out (pad + s)

/// A float literal, emitted as its BIT PATTERN rather than as decimal.
///
/// Exactness here is not negotiable — a constant that changes in the last bit
/// changes the program — and decimal formatting makes it a question about
/// round-tripping, locale and cc's own parsing. The bits are the value, so
/// this asks none of them: NaN and the infinities need no special spelling
/// either (writing `inf` is not even valid C), and the compiler stays inside
/// the self-hosting subset, which has no two-argument `ToString`.
let private floatLit (v : float) : string =
    "fpp_bits2d(" + string (System.BitConverter.DoubleToInt64Bits v) + "LL)"

/// An integer literal as the unsigned value word. Written unsigned with the
/// `u` suffix so no value is ever a negative constant being converted — the
/// tag bit makes the top bit meaningful and a signed literal would sign-extend.
let private wordLit (v : int) : string =
    // POINTER-WIDTH, always. A bare `330u` is an `unsigned int`, so C computes
    // `0u - 330u` at THIRTY-TWO bits and the answer is 4294966966 — positive
    // once widened, which made `dp < 0 - 330` true for dp = 1 and sent every
    // float parse down the underflow arm. Identical to the wasm32 answer, and
    // wrong at word 8.
    "W_(" + string v + ")"

/// The target's pointer width, set once by `emitModule` from `MWord`. A
/// closure's code index sits one word past its header, so the emitter needs
/// the same number the lowering used.
let mutable private cword = 4

let rec private expr (b : CBuf) (e : LExpr) : string =
    match e with
    | LConstW v -> wordLit v
    | LConstL v -> string v + "LL"
    | LConstF v -> floatLit v
    | LGet r -> regName r
    | LGetGlobal g ->
        (match dictTryFind globalTys g with
         | Some t when t <> W -> globalRef g
         | _ -> "(uintptr_t)" + globalRef g)
    | LLoad (t, a, off) ->
        // a load is a typed read at a byte offset: cast the base to the right
        // pointer once, index in BYTES. The address is always a value word.
        "(*(" + cTy t + " *)((char *)(" + expr b a + ") + " + string off + "))"
    | LAlloc n -> "fpp_alloc_raw(" + expr b n + ")"
    | LPrim (SelV, [ t; f; c ]) ->
        "((" + expr b c + ") ? (" + expr b t + ") : (" + expr b f + "))"
    | LPrim (op, [ x ]) ->
        (match unOp op with
         | Some (pre, post) -> pre + expr b x + post
         | None -> "fpp_unsupported_op(" + expr b x + ")")
    | LPrim (op, [ x; y ]) ->
        (match binOp op with
         | Some (f, "call") -> f + "(" + expr b x + ", " + expr b y + ")"
         | Some (c, "") -> "((" + expr b x + ") " + c + " (" + expr b y + "))"
         | Some (c, cast) ->
             "((" + cast + ")(" + expr b x + ") " + c + " (" + cast + ")(" + expr b y + "))"
         | None -> "fpp_unsupported_op2(" + expr b x + ", " + expr b y + ")")
    | LPrim (_, xs) -> "fpp_unsupported_opn(" + String.concat ", " (List.map (expr b) xs) + ")"
    | LCall (f, xs) -> cname f + "(" + String.concat ", " (List.map (expr b) xs) + ")"
    | LTailCall (f, xs) ->
        // a plain call. C compilers turn a self tail call into a loop at -O2,
        // and correctness never depended on the transfer — only stack depth.
        cname f + "(" + String.concat ", " (List.map (expr b) xs) + ")"
    | LCallIndirect (_, f, xs) ->
        // A CLOSURE CALL, not a call through a function pointer. `f` is the
        // closure OBJECT: it is passed as the first (env) argument, and the
        // code index is the word at `f + HDR + word` — an index into the code
        // table, which is why this goes through FPP_FNTAB exactly as LCallIdx
        // does. Casting `f` itself to a function pointer (what this used to
        // do) called the heap object as if it were code, and dropped the env.
        //
        // `f` is a pure LGet by construction (Core->LowIR binds the closure to
        // a register first), so emitting it twice is side-effect free — the
        // same property the wasm emitter relies on.
        let fe = expr b f
        let idx = "(*(uintptr_t *)((char *)(" + fe + ") + " + string (cword + cword) + "))"
        "((" + fnPtrTy (List.replicate (1 + List.length xs) W) + ")FPP_FNTAB[" + idx + "])("
        + String.concat ", " (fe :: List.map (expr b) xs) + ")"
    | LCallIdx (n, i, xs) ->
        "((" + fnPtrTy (List.replicate n W) + ")FPP_FNTAB[" + expr b i + "])("
        + String.concat ", " (List.map (expr b) xs) + ")"
    | LDo (ss, v) ->
        // an expression with statements inside: run them, then take the value.
        // Only reachable from `emitInto`; a bare `expr` on an LDo would drop
        // the statements, so this is a hard error rather than a silent miss.
        for s in ss do stmt b s
        expr b v

/// THE RUNTIME NAME MAP. LowIR names the helpers the way the wasm module does
/// (`$str_cat`); the C runtime already implements them under its own names
/// (`fpp_str_concat`), because `runtime/fpprt-lang.h` is the language support
/// layer the previous C backend used and it outlives that backend. So most of
/// this is a RENAME, not new runtime code — 149 functions are already there.
///
/// A name with no entry is emitted as `fpp_UNMAPPED_<name>`, which is an
/// undefined symbol: the link fails and names the helper. That is deliberate.
/// The alternative — guessing a plausible `fpp_` name — would link against
/// whatever happened to match and be wrong at runtime, which is exactly the
/// failure mode this backend exists to stop.
and private runtimeName (f : string) : string option =
    match f with
    // the EMITTED trio, not the runtime's. See `emitTrio`.
    | "$cmpv" -> Some "fpp_wcmpv"
    | "$eqv" -> Some "fpp_weqv"
    | "$hashv" -> Some "fpp_whashv"
    | "$prints" -> Some "fpp_prints"
    | "$printraw" -> Some "fpp_wprintraw"
    | "$readfile" -> Some "fpp_wreadfile"
    | "$fexists" -> Some "fpp_wfexists"
    | "$eprints" -> Some "fpp_eprints"
    // the EMITTED string layer: every string carries the COMPILER's string
    // tid, which the runtime's own routines do not use. See `emitTrio`.
    | "$str_cat" -> Some "fpp_wstr_cat"
    | "$str_cmp" -> Some "fpp_wstr_cmp"
    | "$streq" -> Some "fpp_wstreq"
    | "$str_starts" -> Some "fpp_wstr_starts"
    | "$str_ends" -> Some "fpp_wstr_ends"
    | "$str_last_find" -> Some "fpp_wstr_last_find"
    | "$str_find_char" -> Some "fpp_wstr_find_char"
    | "$str_last_find_char" -> Some "fpp_wstr_last_find_char"
    | "$str_trim" -> Some "fpp_wstr_trim"
    | "$str_upper" -> Some "fpp_wstr_upper"
    | "$str_lower" -> Some "fpp_wstr_lower"
    | "$str_chars" -> Some "fpp_wstr_chars"
    | "$str_pad" -> Some "fpp_wstr_pad"
    | "$str_insert" -> Some "fpp_wstr_insert"
    | "$str_remove2" -> Some "fpp_wstr_remove2"
    | "$str_replace" -> Some "fpp_wstr_replace"
    | "$ltoa_s" -> Some "fpp_wltoa_signed"
    | "$ultoa_s" -> Some "fpp_wltoa_unsigned"
    | "$ftoa_s" -> Some "fpp_wftoa_s"
    // these take a RAW machine value, not a tagged one: `$str_of_int` is
    // declared i32->i32 in the module and is handed the untagged integer.
    // Routing it to `fpp_to_string`, which expects a tagged V, made it read
    // the raw 2 as a POINTER and dereference address 2.
    | "$str_of_int" -> Some "fpp_wstr_of_int"
    | "$str_of_char" -> Some "fpp_wstr_of_char"
    // a STRING POINTER in, a RAW machine value out — see `emitTrio`
    | "$atoi" -> Some "fpp_atoi_"
    | "$atol" -> Some "fpp_atol_"
    // hand-written wasm helpers with no LowIR body: each needs its C twin, or
    // the call is `fpp_UNMAPPED_…` — a compile error, only for a program that
    // reaches it (no conformance suite did)
    | "$atof" -> Some "fpp_atof_"
    | "$ftoa6" -> Some "fpp_ftoa6_"
    | "$memsize" -> Some "fpp_memsize_"
    | "$memcopy" -> Some "fpp_memcopy_"
    // the wasm DEBUG instruments (FPP_CONSCHECK, FPP_MATCHDBG, …) have no
    // native runtime behind them: answer "live / not a ref" and do nothing
    | "$fpdbglive" -> Some "fpp_dbg_live1_"
    | "$fpslotref" -> Some "fpp_dbg_zero2_"
    | "$fpdbgval" | "$fpdbgwit" | "$fpchkval" | "$fpchkrawcell" -> Some "fpp_dbg_zero2_"
    | "$fpchkgenfield" -> Some "fpp_dbg_zero4_"
    | "$lappend" -> Some "fpp_wlappend"
    | "$fpalloc" -> Some "fpprt_alloc"
    | "$fpallocn" -> Some "fpprt_alloc_array"
    | "$fpcollect" -> Some "fpprt_collect"
    | "$fpallocated" -> Some "fpprt_allocated_bytes"
    // the shadow stack: defined in the emitted prologue, since with a flat
    // root array these are slot operations rather than runtime calls
    | "$spush" -> Some "fpp_spush"
    | "$spop" -> Some "fpp_spop"
    | "$showv" -> Some "fpp_wshowv"
    | "$strv" -> Some "fpp_wstrv"
    | "$novt" -> Some "fpp_novt"
    | "$novt3" -> Some "fpp_novt3"
    | "$h2f" -> Some "fpp_wh2f"
    | "$f2h" -> Some "fpp_wf2h"
    | "$f2h64" -> Some "fpp_wf2h64"
    | "$novt4" -> Some "fpp_novt4"
    | "$clseq" -> Some "fpp_clseq"
    | "$clshash" -> Some "fpp_clshash"
    | "$rootswipe" -> Some "fpp_rootswipe"
    | "$tidscans" -> Some "fpprt_tid_scans"
    | "$literNew" -> Some "fpp_wliter_new"
    | "$literCur" -> Some "fpp_wliter_cur"
    | "$literNext" -> Some "fpp_wliter_next"
    | "$isBuiltinSeq" -> Some "fpp_wisbuiltinseq"
    | "$cbreg" -> Some "fpp_cbreg"
    | "$fpwatch" -> Some "fpprt_watch"
    // PINNING. `fixed` over an array or a string hands its address to foreign
    // code, so the object must not move while the pointer is out; both are
    // runtime services declared in fpprt.h under these names. Left unmapped
    // they emitted an implicit declaration of `fpp_UNMAPPED_$fppin…`, which
    // is a LINK error rather than a wrong answer — but only for a program
    // that pins, which no conformance suite does.
    | "$fppin" -> Some "fpprt_pin"
    // the NATIVE externs — monitors, heap-edge count, the pool — wrap runtime
    // services whose C types are not the uniform word (see the thread layer)
    | "$fpmonenter" -> Some "fpp_clow_monenter_"
    | "$fpmonexit" -> Some "fpp_clow_monexit_"
    | "$fpmontry" -> Some "fpp_clow_montry_"
    | "$fpmonis" -> Some "fpp_clow_monis_"
    | "$fpheaprefs" -> Some "fpp_clow_heaprefs_"
    | "$fppfor" -> Some "fpp_pfor_"
    | "$fppphased" -> Some "fpp_pphased_"
    | "$fpmonons" -> Some "fpp_clow_monons_"
    | "$fppunpin" -> Some "fpprt_unpin"
    // weak references and the ephemeron table are runtime services under their
    // own names — a rename, not new code
    | "$fpweaknew" -> Some "fpprt_weak_new"
    | "$fpweakget" -> Some "fpprt_weak_get"
    | "$fpephnew" -> Some "fpprt_eph_new"
    | "$fpephkey" -> Some "fpprt_eph_key"
    | "$fpephval" -> Some "fpprt_eph_value"
    | "$fpdrain1" -> Some "fpprt_drain1"
    | "$gcdrain" -> Some "fpp_gcdrain"
    | "$fpenvget" -> Some "fpp_fpenvget"
    | "$fpenvbyte" -> Some "fpp_fpenvbyte"
    | "$str_find" -> Some "fpp_wstr_find"
    | "$strsub" -> Some "fpp_ssub_"
    | "$str_split_char" -> Some "fpp_wstr_split_char"
    | "$str_trim_start_chars" -> Some "fpp_wstr_trim_start_chars"
    | "$str_trim_end_chars" -> Some "fpp_wstr_trim_end_chars"
    // `$rcmp<cid>`/`$reqv<cid>`/`$rhash<cid>` are per-record SPECIALISATIONS
    // the wasm backend generates. The runtime's generic structural trio reads
    // the SAME type descriptors, so one generic implementation answers for
    // every cid — a specialisation is an optimisation here, not a semantic.
    // `$rhash` occupies a two-argument vtable row, hence the wrapper.
    | _ when f.StartsWith "$rcmp" -> Some "fpp_wcmpv"
    | _ when f.StartsWith "$reqv" -> Some "fpp_weqv"
    | _ when f.StartsWith "$rhash" -> Some "fpp_wrhash_"
    | _ -> None

/// The C name of a called function: a user function keeps its mangled
/// identity, a runtime helper goes through the map above.
and private cname (f : string) : string =
    // a USER function is `$f`/`$g` followed by a DIGIT (the mangled hash), or
    // `$blam<n>` for a lifted lambda. Testing the prefix alone captured
    // `$fpalloc` and `$fpcollect` as user functions and emitted calls to
    // symbols that do not exist.
    if (dictTryFind emittedNames f).IsSome then "f_" + cident f
    else
    // A MANGLED name is `$f`/`$g` followed by ALL DIGITS. Testing only the
    // FIRST character claimed `$f2h64` — a half-precision runtime helper whose
    // name happens to continue with a digit — as a user function, and emitted
    // a call to a symbol nothing defines.
    let isMangled (pfx : string) =
        f.StartsWith pfx && f.Length > pfx.Length
        && (let mutable ok = true
            for i in pfx.Length .. f.Length - 1 do
                if f.[i] < '0' || f.[i] > '9' then ok <- false
            ok)
    if f.StartsWith "$" && not (isMangled "$f") && not (isMangled "$g")
       && not (f.StartsWith "$blam") then
        match runtimeName f with
        | Some n -> n
        | None -> "fpp_UNMAPPED_" + cident f
    else "f_" + cident f

and private fnPtrTy (tys : LTy list) : string =
    "uintptr_t (*)(" + (if List.isEmpty tys then "void"
                        else String.concat ", " (List.map cTy tys)) + ")"

/// Emit `e` so its value ends up in `dst`. This is the shape that makes `LDo`
/// work: statements run, then one assignment.
and private emitInto (b : CBuf) (dst : string) (e : LExpr) : unit =
    match e with
    | LDo (ss, v) ->
        for s in ss do stmt b s
        emitInto b dst v
    | _ -> line b (dst + " = " + expr b e + ";")

and private stmt (b : CBuf) (s : LStmt) : unit =
    match s with
    | LSet (r, e) -> emitInto b (regName r) e
    | LSetGlobal (g, e) -> emitInto b (globalRef g) e
    | LStore (t, a, off, v) ->
        line b ("*(" + cTy t + " *)((char *)(" + expr b a + ") + " + string off + ") = "
                + expr b v + ";")
    | LSetMany (rs, e) ->
        // a multi-value call: the struct-return convention hands the fields
        // back through the runtime's scratch slots, in order
        line b ("fpp_multi_call(" + expr b e + ");")
        rs |> List.iteri (fun i r -> line b (regName r + " = fpp_multi_get(" + string i + ");"))
    | LEval e -> line b ("(void)(" + expr b e + ");")
    | LCallVoidS (f, xs) ->
        line b (cname f + "(" + String.concat ", " (List.map (expr b) xs) + ");")
    | LMemFill (d, v, n) ->
        line b ("memset((void *)(" + expr b d + "), (int)(" + expr b v + "), (size_t)("
                + expr b n + "));")
    | LIf (c, t, f) ->
        line b ("if (" + expr b c + ") {")
        b.Indent <- b.Indent + 1
        for x in t do stmt b x
        b.Indent <- b.Indent - 1
        if List.isEmpty f then line b "}"
        else
            line b "} else {"
            b.Indent <- b.Indent + 1
            for x in f do stmt b x
            b.Indent <- b.Indent - 1
            line b "}"
    | LWhile (c, body) ->
        // the CONDITION may itself carry statements, so it is re-evaluated
        // inside the loop rather than in the `while` header
        line b "for (;;) {"
        b.Indent <- b.Indent + 1
        // A SAFEPOINT PER ITERATION. Collection is stop-the-world across every
        // attached thread, and a thread is only stopped where it POLLS — an
        // allocation polls, a loop that never allocates does not. Without this
        // one worker spinning in `for i in 0 .. n do acc <- acc + i` held every
        // other thread's collection hostage until the loop ended. Single-
        // threaded it is a load and a never-taken branch. The flag POINTER is
        // read once per function (`fpp_spf_`): re-reading the thread-local
        // every iteration cost 15% on sort, matmul and nbody.
        if pollLoops then line b "FPPRT_POLL_AT(fpp_spf_);"
        line b ("if (!(" + expr b c + ")) break;")
        for x in body do stmt b x
        b.Indent <- b.Indent - 1
        line b "}"
    | LBlock (lbl, body) ->
        // LowIR's own note specifies this: wasm emits block/br, C emits a
        // label after the block and a goto to it
        b.LabelSeq <- b.LabelSeq + 1
        let cl = labelOf lbl + "_" + string b.LabelSeq
        b.Labels <- (lbl, cl) :: b.Labels
        for x in body do stmt b x
        b.Labels <- List.tail b.Labels
        line b (cl + ": ;")
    | LBreakIf (lbl, c) -> line b ("if (" + expr b c + ") goto " + curLabel b lbl + ";")
    | LBreak lbl -> line b ("goto " + curLabel b lbl + ";")
    | LTrap -> line b "fpp_trap();"
    | LReturn e -> line b ("return " + expr b e + ";")
    | LThrow e -> line b ("fpp_raise(" + expr b e + ");")
    | LTryStmt (body, res, exn, handler) ->
        // the runtime's handler protocol, verbatim: `setjmp` may only appear
        // as (nearly) the whole controlling expression, so the generated code
        // writes the `if (!setjmp(H.jb))` itself — the header says so.
        b.LabelSeq <- b.LabelSeq + 1
        let h = "H" + string b.LabelSeq
        line b "{"
        b.Indent <- b.Indent + 1
        line b ("struct fpp_handler " + h + ";")
        line b ("fpp_handler_push_(&" + h + ", \"try\");")
        let dn = "L_tdone_" + string b.LabelSeq
        b.Labels <- ("$tdone", dn) :: b.Labels
        line b ("if (!setjmp(" + h + ".jb)) {")
        b.Indent <- b.Indent + 1
        emitInto b (regName res) body
        line b "fpp_try_pop();"
        b.Indent <- b.Indent - 1
        line b "} else {"
        b.Indent <- b.Indent + 1
        line b (regName exn + " = fpp_exn_;")
        for x in handler do stmt b x
        // FALLING OFF THE END OF A HANDLER IS A RE-THROW, not a return. LowIR
        // says so ("assign the result and break to the done label, or fall
        // through to a re-throw") and wasm gets it from the shape of
        // try/catch; in C the construct owes it explicitly, and without it an
        // exception no clause matched was SWALLOWED and the try answered with
        // an unset register.
        line b ("fpp_raise(" + regName exn + ");")
        b.Indent <- b.Indent - 1
        line b "}"
        // the handler breaks HERE on success ("assign the result and break to
        // the done label", per LowIR) — wasm gets this target from the shape
        // of try/catch, so in C the construct has to emit it
        b.Labels <- List.tail b.Labels
        line b (dn + ": ;")
        b.Indent <- b.Indent - 1
        line b "}"

and private labelOf (lbl : string) : string = "L_" + cident lbl

/// the innermost C label standing for a LowIR block name
and private curLabel (b : CBuf) (lbl : string) : string =
    match b.Labels |> List.tryPick (fun (n, c) -> if n = lbl then Some c else None) with
    | Some c -> c
    | None -> labelOf lbl

/// Does any statement or expression under `st` satisfy `ps`/`pe`?
let rec stmtAny (ps : LStmt -> bool) (pe : LExpr -> bool) (st : LStmt) : bool =
    ps st ||
    (match st with
     | LIf (c, t, g) -> exprAny ps pe c || List.exists (stmtAny ps pe) t || List.exists (stmtAny ps pe) g
     | LWhile (c, bd) -> exprAny ps pe c || List.exists (stmtAny ps pe) bd
     | LBlock (_, bd) -> List.exists (stmtAny ps pe) bd
     | LTryStmt (bd, _, _, h) -> exprAny ps pe bd || List.exists (stmtAny ps pe) h
     | LSet (_, e) | LSetMany (_, e) | LSetGlobal (_, e) | LEval e
     | LBreakIf (_, e) | LThrow e | LReturn e -> exprAny ps pe e
     | LStore (_, a, _, v) -> exprAny ps pe a || exprAny ps pe v
     | LCallVoidS (_, xs) -> List.exists (exprAny ps pe) xs
     | LMemFill (a, v, n) -> exprAny ps pe a || exprAny ps pe v || exprAny ps pe n
     | _ -> false)
and exprAny (ps : LStmt -> bool) (pe : LExpr -> bool) (e : LExpr) : bool =
    pe e ||
    (match e with
     | LDo (ss, v) -> List.exists (stmtAny ps pe) ss || exprAny ps pe v
     | LLoad (_, a, _) | LAlloc a -> exprAny ps pe a
     | LPrim (_, xs) | LCall (_, xs) | LTailCall (_, xs) -> List.exists (exprAny ps pe) xs
     | LCallIndirect (_, g, xs) | LCallIdx (_, g, xs) -> exprAny ps pe g || List.exists (exprAny ps pe) xs
     | _ -> false)

let private isLoop (st : LStmt) : bool = match st with LWhile _ -> true | _ -> false

let private jsCallS (st : LStmt) : bool =
    match st with
    | LCallVoidS (n, _) -> n.StartsWith "$jsi"
    | _ -> false

let private jsCallE (e : LExpr) : bool =
    match e with
    | LCall (n, _) -> n.StartsWith "$jsi"
    | _ -> false

/// Does the module call into JS interop anywhere? A native build cannot.
let usesJsInterop (md : LModule) : bool =
    md.MFuncs |> List.exists (fun f -> List.exists (stmtAny jsCallS jsCallE) f.LBody)

let private usesPool (st : LStmt) : bool =
    match st with
    | LCallVoidS (n, _) -> n = "$fppfor" || n = "$fppphased"
    | _ -> false

/// One function, as C. Registers are declared up front from their types —
/// LowIR's `LReg` is already a dense typed index, so there is no allocation
/// to do here (the wasm backend needs one, C does not).
let emitFunc (f : LFunc) : string list =
    let b = { Out = vecNew (); Indent = 0; Tmp = 0; Labels = []; LabelSeq = 0 }
    // A REGISTER'S TYPE IS THE ONE ITS OCCURRENCES CARRY, not the one the
    // allocation table recorded. `freshTmp` files every temporary as `W` and
    // the wide-value sites then spell the same id `fReg`/`lReg` at the use —
    // harmless for wasm, which declares locals from those occurrences, and
    // silently wrong here: a double flowed through a `uintptr_t` local, so a
    // parsed float came back as a converted integer and `float "3"` answered
    // infinity. Scan the body and take the non-`W` type where one appears.
    let rtys = dictNew<int, LTy> ()
    f.LRegs |> List.iteri (fun i t -> dictSet rtys i t)
    let see (r : LReg) = if r.RTy <> W then dictSet rtys r.Id r.RTy
    let rec re (e : LExpr) : unit =
        match e with
        | LGet r -> see r
        | LLoad (_, a, _) | LAlloc a -> re a
        | LPrim (_, xs) | LCall (_, xs) | LTailCall (_, xs) -> List.iter re xs
        | LCallIndirect (_, g, xs) | LCallIdx (_, g, xs) -> re g; List.iter re xs
        | LDo (ss, v) -> List.iter rs ss; re v
        | _ -> ()
    and rs (st : LStmt) : unit =
        match st with
        | LSet (r, e) -> see r; re e
        | LSetMany (rs2, e) -> List.iter see rs2; re e
        | LStore (_, a, _, v) -> re a; re v
        | LSetGlobal (_, e) | LEval e | LBreakIf (_, e) | LThrow e | LReturn e -> re e
        | LCallVoidS (_, xs) -> List.iter re xs
        | LMemFill (a, v, n) -> re a; re v; re n
        | LIf (c, t, g) -> re c; List.iter rs t; List.iter rs g
        | LWhile (c, bd) -> re c; List.iter rs bd
        | LBlock (_, bd) -> List.iter rs bd
        | LTryStmt (bd, r, er, h) -> see r; see er; re bd; List.iter rs h
        | _ -> ()
    for s in f.LBody do rs s
    for r in f.LParams do dictSet rtys r.Id r.RTy
    let tyOf (i : int) : LTy = match dictTryFind rtys i with Some t -> t | None -> W
    let ps =
        f.LParams
        |> List.map (fun r -> cTy r.RTy + " " + regName r)
    line b (cTy f.LResult + " " + cname f.LName + "("
            + (if List.isEmpty ps then "void" else String.concat ", " ps) + ") {")
    b.Indent <- 1
    let nparams = List.length f.LParams
    f.LRegs |> List.iteri (fun i _ ->
        if i >= nparams then
            let t = tyOf i
            line b (cTy t + " " + regName { Id = i; RTy = t } + " = 0;"))
    if pollLoops && List.exists (stmtAny isLoop (fun _ -> false)) f.LBody then line b "int *fpp_spf_ = fpprt_sp_flag_;"
    for s in f.LBody do stmt b s
    b.Indent <- 0
    line b "}"
    vecToList b.Out


/// The whole module as one C translation unit.
///
/// The shape mirrors the wasm startup exactly, because the runtime is the
/// same: register every type, build the string constants as real heap objects
/// (a collected heap has no data segment to point into), then run the module
/// initialisers in order.
/// The C structural trio, written against the SAME runtime tables the wasm
/// helpers walk. Emitted rather than kept in the runtime header because every
/// constant in it — the word, the tids, the root slots, the descriptor word
/// indices — is a property of the module being compiled.
let private emitTrio (b : CBuf) (md : LModule) : unit =
    let w = md.MWord
    let g (n : string) = "g_" + cident n
    let L (s : string) = line b s
    L ("#define FPPW " + string w)
    L ("#define FPP_STRTID " + string md.MStrTid)
    L "static int64_t fpp_shl64(int64_t a, int64_t n){ return (int64_t)((uint64_t)a << (n & 63)); }"
    L "static int64_t fpp_shrs64(int64_t a, int64_t n){ return a >> (n & 63); }"
    L "static int64_t fpp_shru64(int64_t a, int64_t n){ return (int64_t)((uint64_t)a >> (n & 63)); }"
    L "static uintptr_t fpp_shl32(uintptr_t a, uintptr_t n){ return (uintptr_t)(int32_t)((uint32_t)a << (n & 31)); }"
    L "static uintptr_t fpp_shrs32(uintptr_t a, uintptr_t n){ return (uintptr_t)(intptr_t)((int32_t)a >> (n & 31)); }"
    L "static uintptr_t fpp_shru32(uintptr_t a, uintptr_t n){ return (uintptr_t)((uint32_t)a >> (n & 31)); }"
    L "static double fpp_ldf_(uintptr_t, uintptr_t, int);"
    L "static int64_t fpp_ldl_(uintptr_t, uintptr_t);"
    L ("#define FPP_FLTTID " + string md.MFloatTid)
    L ("#define FPP_I64TID " + string md.MInt64Tid)
    L ("#define FPP_CMPSLOT " + string md.MCmpTblSlot)
    L ("#define FPP_CIDEQSLOT " + string md.MCidEqSlot)
    L ("#define FPP_FIRSTUSER " + string md.MFirstUserCid)
    L ("#define FPP_TIW_CID " + string md.MTiCid)
    L ("#define FPP_TIW_VTABLE " + string md.MTiVtable)
    L ("#define FPP_TIW_INLINE " + string md.MTiInline)
    L ("#define FPP_TIW_NFIELDS " + string md.MTiNFields)
    L ("#define FPP_TIW_FIELDS " + string md.MTiFields)
    L ("#define FPP_TIW_LOADKIND " + string md.MTiLoadKind)
    L "static uintptr_t fpp_ld_(uintptr_t p, uintptr_t off){ return *(uintptr_t *)(p + off); }"
    // THE TABLES ARE INT ARRAYS: four-byte elements after a two-word header.
    // The word is the POINTER width, not the element width, and reading these
    // by the word ran off the end of the array into the next object.
    // `$atoi`/`$atol` are hand-emitted by the wasm backend too, and they take a
    // STRING POINTER and answer a RAW machine value — not the runtime's
    // `fpp_to_int`, which takes a tagged V and answers a tagged one.
    L "static uintptr_t fpp_atoi_(uintptr_t s){"
    L "    uintptr_t n, i = 0; intptr_t acc = 0; int neg = 0; uint16_t c;"
    L "    if (!s) return 0;"
    L "    n = fpp_ld_(s, FPPW);"
    L "    if (n > 0) { memcpy(&c, (void *)(s + 2*FPPW), 2); if (c == 45) { neg = 1; i = 1; } }"
    L "    for (; i < n; i++) { memcpy(&c, (void *)(s + 2*FPPW + 2*i), 2); acc = acc * 10 + (intptr_t)c - 48; }"
    L "    return (uintptr_t)(neg ? -acc : acc); }"
    L "static int64_t fpp_atol_(uintptr_t s){"
    L "    uintptr_t n, i = 0; int64_t acc = 0; int neg = 0; uint16_t c;"
    L "    if (!s) return 0;"
    L "    n = fpp_ld_(s, FPPW);"
    L "    if (n > 0) { memcpy(&c, (void *)(s + 2*FPPW), 2); if (c == 45) { neg = 1; i = 1; } }"
    L "    for (; i < n; i++) { memcpy(&c, (void *)(s + 2*FPPW + 2*i), 2); acc = acc * 10 + (int64_t)c - 48; }"
    L "    return neg ? -acc : acc; }"
    L ("#define FPP_STRTID " + string md.MStrTid)
    L ("#define FPP_INTTID " + string md.MIntTid)
    L ("#define FPP_CHARARRTID " + string md.MCharArrTid)
    L ("#define FPP_ARRTID " + string md.MArrTid)
    L "extern double floor(double);"
    L "static double fpp_floor(double x){ return floor(x); }"
    L "/* ---- STRINGS. Every string object carries the COMPILER's string tid, not"
    L " * the runtime's reserved FPP_TID_STR: the compiler registers its own shapes,"
    L " * so a string built with the runtime's constant is a different shape and the"
    L " * structural walkers stop recognising it. That is why these are emitted here"
    L " * rather than mapped onto fpprt-lang's own string routines."
    L " *"
    L " * Every allocation is a safepoint and the collector MOVES, so a source string"
    L " * held across one rides the shadow stack. */"
    L "static uintptr_t fpp_slen_(uintptr_t s){ return s ? fpp_ld_(s, FPPW) : 0; }"
    L "static uint16_t *fpp_sun_(uintptr_t s){ return (uint16_t *)(s + 2*FPPW); }"
    L "static uintptr_t fpp_snew_(uintptr_t n){ return (uintptr_t)fpprt_alloc_array(FPP_STRTID, n); }"
    L "static uintptr_t fpp_ssub_(uintptr_t s, uintptr_t start, uintptr_t len){"
    L "    uintptr_t r;"
    L "    fpp_spush(s); r = fpp_snew_(len); s = fpp_spop();"
    L "    memcpy(fpp_sun_(r), fpp_sun_(s) + start, len * 2);"
    L "    return r; }"
    L "static uintptr_t fpp_wstr_cat(uintptr_t a, uintptr_t b){"
    L "    uintptr_t la = fpp_slen_(a), lb = fpp_slen_(b), r;"
    L "    fpp_spush(a); fpp_spush(b); r = fpp_snew_(la + lb);"
    L "    b = fpp_spop(); a = fpp_spop();"
    L "    memcpy(fpp_sun_(r), fpp_sun_(a), la * 2);"
    L "    memcpy(fpp_sun_(r) + la, fpp_sun_(b), lb * 2);"
    L "    return r; }"
    L "/* null is not the empty string, and it orders BELOW it (.NET) */"
    L "static intptr_t fpp_wstr_cmp(uintptr_t a, uintptr_t b){"
    L "    uintptr_t la, lb, n, i;"
    L "    if (a == b) return 0;"
    L "    if (!a) return -1;"
    L "    if (!b) return 1;"
    L "    la = fpp_slen_(a); lb = fpp_slen_(b); n = la < lb ? la : lb;"
    L "    for (i = 0; i < n; i++)"
    L "        if (fpp_sun_(a)[i] != fpp_sun_(b)[i]) return fpp_sun_(a)[i] < fpp_sun_(b)[i] ? -1 : 1;"
    L "    return la < lb ? -1 : la > lb ? 1 : 0; }"
    L "static uintptr_t fpp_wstreq(uintptr_t a, uintptr_t b){ return fpp_wstr_cmp(a, b) == 0; }"
    L "static uintptr_t fpp_wstr_starts(uintptr_t s, uintptr_t p){"
    L "    uintptr_t lp = fpp_slen_(p);"
    L "    if (lp > fpp_slen_(s)) return 0;"
    L "    return memcmp(fpp_sun_(s), fpp_sun_(p), lp * 2) == 0; }"
    L "static uintptr_t fpp_wstr_ends(uintptr_t s, uintptr_t p){"
    L "    uintptr_t ls = fpp_slen_(s), lp = fpp_slen_(p);"
    L "    if (lp > ls) return 0;"
    L "    return memcmp(fpp_sun_(s) + ls - lp, fpp_sun_(p), lp * 2) == 0; }"
    L "static intptr_t fpp_wstr_find(uintptr_t s, uintptr_t sub, uintptr_t start){"
    L "    uintptr_t ls = fpp_slen_(s), lb = fpp_slen_(sub), i;"
    L "    if (lb > ls) return -1;"
    L "    for (i = start; i + lb <= ls; i++)"
    L "        if (memcmp(fpp_sun_(s) + i, fpp_sun_(sub), lb * 2) == 0) return (intptr_t)i;"
    L "    return -1; }"
    L "static intptr_t fpp_wstr_last_find(uintptr_t s, uintptr_t sub){"
    L "    uintptr_t ls = fpp_slen_(s), lb = fpp_slen_(sub); intptr_t i;"
    L "    if (lb > ls) return -1;"
    L "    for (i = (intptr_t)(ls - lb); i >= 0; i--)"
    L "        if (memcmp(fpp_sun_(s) + i, fpp_sun_(sub), lb * 2) == 0) return i;"
    L "    return -1; }"
    L "static intptr_t fpp_wstr_find_char(uintptr_t s, uintptr_t c){"
    L "    uintptr_t n = fpp_slen_(s), i;"
    L "    for (i = 0; i < n; i++) if (fpp_sun_(s)[i] == (uint16_t)c) return (intptr_t)i;"
    L "    return -1; }"
    L "static intptr_t fpp_wstr_last_find_char(uintptr_t s, uintptr_t c){"
    L "    intptr_t i;"
    L "    for (i = (intptr_t)fpp_slen_(s) - 1; i >= 0; i--)"
    L "        if (fpp_sun_(s)[i] == (uint16_t)c) return i;"
    L "    return -1; }"
    L "static int fpp_ws_(uint16_t u){ return u == 0x20 || u == 0x09 || u == 0x0A || u == 0x0D; }"
    L "static uintptr_t fpp_wstr_trim(uintptr_t s){"
    L "    uintptr_t n = fpp_slen_(s), i = 0, j = n;"
    L "    while (i < n && fpp_ws_(fpp_sun_(s)[i])) i++;"
    L "    while (j > i && fpp_ws_(fpp_sun_(s)[j - 1])) j--;"
    L "    return fpp_ssub_(s, i, j - i); }"
    L "static uintptr_t fpp_wstr_upper(uintptr_t s){"
    L "    uintptr_t n = fpp_slen_(s), i, r;"
    L "    fpp_spush(s); r = fpp_snew_(n); s = fpp_spop();"
    L "    for (i = 0; i < n; i++) { uint16_t u = fpp_sun_(s)[i];"
    L "        fpp_sun_(r)[i] = (u >= 'a' && u <= 'z') ? (uint16_t)(u - 32) : u; }"
    L "    return r; }"
    L "static uintptr_t fpp_wstr_lower(uintptr_t s){"
    L "    uintptr_t n = fpp_slen_(s), i, r;"
    L "    fpp_spush(s); r = fpp_snew_(n); s = fpp_spop();"
    L "    for (i = 0; i < n; i++) { uint16_t u = fpp_sun_(s)[i];"
    L "        fpp_sun_(r)[i] = (u >= 'A' && u <= 'Z') ? (uint16_t)(u + 32) : u; }"
    L "    return r; }"
    L "/* a char[] holds RAW chars: `char` is a raw scalar everywhere else, and the"
    L " * scalar element tid also keeps the collector off them */"
    L "static uintptr_t fpp_wstr_chars(uintptr_t s){"
    L "    uintptr_t n = fpp_slen_(s), i, r;"
    L "    fpp_spush(s); r = (uintptr_t)fpprt_alloc_array(FPP_CHARARRTID, n); s = fpp_spop();"
    L "    for (i = 0; i < n; i++)"
    L "        ((uintptr_t *)(r + 2*FPPW))[i] = fpp_sun_(s)[i];"
    L "    return r; }"
    L "static uintptr_t fpp_wstr_pad(uintptr_t s, uintptr_t w, uintptr_t pc, uintptr_t right){"
    L "    uintptr_t n = fpp_slen_(s), out = n > w ? n : w, pad = out - n, i, r;"
    L "    fpp_spush(s); r = fpp_snew_(out); s = fpp_spop();"
    L "    for (i = 0; i < out; i++) {"
    L "        uintptr_t src = right ? i : i - pad;"
    L "        int content = right ? (i < n) : (i >= pad);"
    L "        fpp_sun_(r)[i] = content ? fpp_sun_(s)[src] : (uint16_t)pc; }"
    L "    return r; }"
    L "static uintptr_t fpp_wstr_insert(uintptr_t s, uintptr_t at, uintptr_t t){"
    L "    uintptr_t n = fpp_slen_(s), m = fpp_slen_(t), r;"
    L "    fpp_spush(s); fpp_spush(t); r = fpp_snew_(n + m); t = fpp_spop(); s = fpp_spop();"
    L "    memcpy(fpp_sun_(r), fpp_sun_(s), at * 2);"
    L "    memcpy(fpp_sun_(r) + at, fpp_sun_(t), m * 2);"
    L "    memcpy(fpp_sun_(r) + at + m, fpp_sun_(s) + at, (n - at) * 2);"
    L "    return r; }"
    L "static uintptr_t fpp_wstr_remove2(uintptr_t s, uintptr_t start, uintptr_t cnt){"
    L "    uintptr_t n = fpp_slen_(s), r;"
    L "    fpp_spush(s); r = fpp_snew_(n - cnt); s = fpp_spop();"
    L "    memcpy(fpp_sun_(r), fpp_sun_(s), start * 2);"
    L "    memcpy(fpp_sun_(r) + start, fpp_sun_(s) + start + cnt, (n - start - cnt) * 2);"
    L "    return r; }"
    L "static uintptr_t fpp_wstr_replace(uintptr_t s, uintptr_t a, uintptr_t b){"
    L "    uintptr_t la = fpp_slen_(a), lb = fpp_slen_(b), ls = fpp_slen_(s);"
    L "    uintptr_t cnt = 0, i = 0, w = 0, r;"
    L "    if (la == 0) return s;"
    L "    while (i + la <= ls) {"
    L "        if (memcmp(fpp_sun_(s) + i, fpp_sun_(a), la * 2) == 0) { cnt++; i += la; }"
    L "        else i++; }"
    L "    if (cnt == 0) return s;"
    L "    fpp_spush(s); fpp_spush(a); fpp_spush(b);"
    L "    r = fpp_snew_(ls + cnt * lb - cnt * la);"
    L "    b = fpp_spop(); a = fpp_spop(); s = fpp_spop();"
    L "    i = 0;"
    L "    while (i < ls) {"
    L "        if (i + la <= ls && memcmp(fpp_sun_(s) + i, fpp_sun_(a), la * 2) == 0) {"
    L "            memcpy(fpp_sun_(r) + w, fpp_sun_(b), lb * 2); w += lb; i += la; }"
    L "        else fpp_sun_(r)[w++] = fpp_sun_(s)[i++]; }"
    L "    return r; }"
    L "/* the separator set is a TAGGED char (odd) or a raw char array */"
    L "static int fpp_inset_(uintptr_t cs, uint16_t c){"
    L "    uintptr_t n, j;"
    L "    if (cs & 1) return (uintptr_t)(((intptr_t)cs) >> 1) == (uintptr_t)c;"
    L "    n = fpp_ld_(cs, FPPW);"
    L "    for (j = 0; j < n; j++) if (((uintptr_t *)(cs + 2*FPPW))[j] == (uintptr_t)c) return 1;"
    L "    return 0; }"
    L "static uintptr_t fpp_wstr_trim_start_chars(uintptr_t s, uintptr_t cs){"
    L "    uintptr_t n = fpp_slen_(s), a = 0;"
    L "    while (a < n && fpp_inset_(cs, fpp_sun_(s)[a])) a++;"
    L "    return fpp_ssub_(s, a, n - a); }"
    L "static uintptr_t fpp_wstr_trim_end_chars(uintptr_t s, uintptr_t cs){"
    L "    uintptr_t n = fpp_slen_(s), b = n;"
    L "    while (b > 0 && fpp_inset_(cs, fpp_sun_(s)[b - 1])) b--;"
    L "    return fpp_ssub_(s, 0, b); }"
    L "static uintptr_t fpp_wstr_split_char(uintptr_t s, uintptr_t c){"
    L "    uintptr_t n = fpp_slen_(s), parts = 1, i, start = 0, k = 0, r;"
    L "    for (i = 0; i < n; i++) if (fpp_sun_(s)[i] == (uint16_t)c) parts++;"
    L "    fpp_spush(s); r = (uintptr_t)fpprt_alloc_array(FPP_ARRTID, parts); s = fpp_spop();"
    L "    fpp_spush(r);"
    L "    for (i = 0; i <= n; i++) {"
    L "        if (i == n || fpp_sun_(s)[i] == (uint16_t)c) {"
    L "            uintptr_t sub;"
    L "            fpp_spush(s); sub = fpp_ssub_(s, start, i - start); s = fpp_spop();"
    L "            ((uintptr_t *)(fpp_ld_(g_roots + g_sp - FPPW, 0) + 2*FPPW))[k++] = sub;"
    L "            start = i + 1; } }"
    L "    r = fpp_spop();"
    L "    return r; }"
    L "/* the wide boxes and the generic float rendering — `%A` / `string x` at a hole"
    L " * whose type is not known statically. Mirrors the wasm helpers exactly: the"
    L " * digits, the `E+<e>` above 1e18, `Nan`, and U+221E for an infinity. */"
    L "static uintptr_t fpp_wstr_of_units(const uint16_t *u, uintptr_t n){"
    L "    uintptr_t r = fpp_snew_(n);"
    L "    memcpy(fpp_sun_(r), u, n * 2);"
    L "    return r; }"
    L "static uintptr_t fpp_wltoa_s(uintptr_t x, int sign){"
    L "    uint16_t buf[24]; int w = 0; uint64_t t;"
    L "    int64_t v = fpp_ldl_(x, FPPW);"
    L "    if (sign && v < 0) { buf[w++] = '-'; t = (uint64_t)(-v); } else t = (uint64_t)v;"
    L "    { uint16_t d[24]; int k = 0;"
    L "      do { d[k++] = (uint16_t)('0' + (int)(t % 10)); t /= 10; } while (t);"
    L "      while (k) buf[w++] = d[--k]; }"
    L "    return fpp_wstr_of_units(buf, (uintptr_t)w); }"
    L "static uintptr_t fpp_wftoa_s(uintptr_t x){"
    L "    uint16_t buf[64]; int w = 0, e = 0, k;"
    L "    double v = fpp_ldf_(x, FPPW, 3), ip, frac;"
    L "    if (v != v) { buf[w++] = 'N'; buf[w++] = 'a'; buf[w++] = 'N';"
    L "                  return fpp_wstr_of_units(buf, (uintptr_t)w); }"
    L "    if (v < 0.0) { buf[w++] = '-'; v = -v; }"
    L "    if (v == fpp_bits2d(9218868437227405312LL)) { buf[w++] = 0x221E;"
    L "                  return fpp_wstr_of_units(buf, (uintptr_t)w); }"
    L "    if (v >= 1e18) { while (!(v < 10.0)) { v = v / 10.0; e++; } }"
    L "    ip = fpp_floor(v);"
    L "    { uint64_t t = (uint64_t)(int64_t)ip; uint16_t d[24]; int j = 0;"
    L "      do { d[j++] = (uint16_t)('0' + (int)(t % 10)); t /= 10; } while (t);"
    L "      while (j) buf[w++] = d[--j]; }"
    L "    frac = v - ip;"
    L "    if (frac > 0.0) {"
    L "        buf[w++] = '.';"
    L "        for (k = 0; k < 15; k++) {"
    L "            int d;"
    L "            frac = frac * 10.0;"
    L "            d = (int)fpp_floor(frac);"
    L "            buf[w++] = (uint16_t)('0' + d);"
    L "            frac = frac - fpp_floor(frac);"
    L "            if (frac == 0.0) break; } }"
    L "    if (e != 0) {"
    L "        uint32_t t = (uint32_t)e; uint16_t d[12]; int j = 0;"
    L "        buf[w++] = 'E'; buf[w++] = '+';"
    L "        do { d[j++] = (uint16_t)('0' + (int)(t % 10)); t /= 10; } while (t);"
    L "        while (j) buf[w++] = d[--j]; }"
    L "    return fpp_wstr_of_units(buf, (uintptr_t)w); }"
    // THE HOST SURFACE the self-host driver needs. A string IS its bytes here:
    // `$printraw` writes each UTF-16 unit's low byte (the Latin-1 inverse) and
    // `$readfile` widens each byte back to a unit, so a file round-trips
    // through a string without an encoding in the middle.
    L "static void fpp_wprintraw(uintptr_t s){"
    L "    uintptr_t n = fpp_slen_(s), i;"
    L "    for (i = 0; i < n; i++) fputc((int)(fpp_sun_(s)[i] & 0xFF), stdout); }"
    L "static void fpp_wpathbuf_(uintptr_t s, char *buf, size_t cap){"
    L "    uintptr_t n = fpp_slen_(s), i;"
    L "    if (n >= cap) n = cap - 1;"
    L "    for (i = 0; i < n; i++) buf[i] = (char)(fpp_sun_(s)[i] & 0xFF);"
    L "    buf[n] = 0; }"
    // <stdio.h> is already in the prologue — declaring these again clashes
    L "static uintptr_t fpp_wreadfile(uintptr_t path){"
    L "    char buf[4096]; FILE *f; long sz; uintptr_t r, i; unsigned char *raw;"
    L "    if (!path) return 0;"
    L "    fpp_wpathbuf_(path, buf, sizeof buf);"
    L "    f = fopen(buf, \"rb\");"
    L "    if (!f) return 0;"
    L "    fseek(f, 0, SEEK_END); sz = ftell(f); fseek(f, 0, SEEK_SET);"
    L "    if (sz < 0) { fclose(f); return 0; }"
    L "    r = fpp_snew_((uintptr_t)sz);"
    L "    raw = (unsigned char *)fpp_sun_(r);"
    L "    if (sz && fread(raw, 1, (size_t)sz, f) != (size_t)sz) { fclose(f); return 0; }"
    L "    fclose(f);"
    L "    /* widen back to front: unit i's two bytes never land on a byte still to be read */"
    L "    for (i = (uintptr_t)sz; i > 0; i--) fpp_sun_(r)[i - 1] = raw[i - 1];"
    L "    return r; }"
    L "static uintptr_t fpp_wfexists(uintptr_t path){"
    L "    char buf[4096]; FILE *f;"
    L "    if (!path) return 0;"
    L "    fpp_wpathbuf_(path, buf, sizeof buf);"
    L "    f = fopen(buf, \"rb\");"
    L "    if (!f) return 0;"
    L "    fclose(f); return 1; }"
    // HALF PRECISION, transcribed from the binary emitter's runtime core so the
    // two answer the same bits: `$h2f` is exact, `$f2h64` rounds to nearest
    // with ties to even (the magic-constant trick in the subnormal range).
    L "static float fpp_wh2f(uintptr_t h){"
    L "    uint32_t e = (uint32_t)((h >> 10) & 0x1F), man = (uint32_t)(h & 0x3FF);"
    L "    uint32_t sgn = (uint32_t)((h >> 15) & 1);"
    L "    if (e == 0) { float s = sgn ? -1.0f : 1.0f;"
    L "                  return s * ((float)man * fpp_bits2f(0x33800000u)); }"
    L "    if (e == 0x1F) return fpp_bits2f((sgn << 31) | 0x7f800000u | (man << 13));"
    L "    return fpp_bits2f((sgn << 31) | ((e + 112u) << 23) | (man << 13)); }"
    L "static uintptr_t fpp_wf2h64(double v){"
    L "    uint64_t u = (uint64_t)fpp_d2bits(v), mag = u & 0x7fffffffffffffffULL;"
    L "    uint32_t sign = (uint32_t)((u >> 48) & 0x8000u), o;"
    L "    if (mag >= 0x40f0000000000000ULL)"
    L "        o = (mag > 0x7ff0000000000000ULL) ? 0x7e00u : 0x7c00u;"
    L "    else if (mag < 0x3f10000000000000ULL) {"
    L "        double d = fpp_bits2d((int64_t)mag) + fpp_bits2d(0x41B0000000000000LL);"
    L "        o = (uint32_t)((uint64_t)fpp_d2bits(d) - 0x41b0000000000000ULL);"
    L "    } else {"
    L "        uint64_t m2 = mag + 0x1ffffffffffULL + ((mag >> 42) & 1ULL);"
    L "        o = (uint32_t)((m2 >> 42) - 1032192ULL); }"
    L "    return sign | o; }"
    L "static uintptr_t fpp_wf2h(float v){ return fpp_wf2h64((double)v); }"
    L "static uintptr_t fpp_wltoa_signed(uintptr_t x){ return fpp_wltoa_s(x, 1); }"
    L "static uintptr_t fpp_wltoa_unsigned(uintptr_t x){ return fpp_wltoa_s(x, 0); }"
    // `$str_of_int` / `$str_of_char` take a RAW machine value and must build
    // the COMPILER's string shape, which `fpp_str_c` does not
    L "static uintptr_t fpp_wstr_of_int(uintptr_t n){"
    L "    uint16_t buf[24]; int w = 0; uintptr_t t; intptr_t v = (intptr_t)n;"
    L "    if (v < 0) { buf[w++] = 45; t = (uintptr_t)(-v); } else t = (uintptr_t)v;"
    L "    { uint16_t d[24]; int k = 0;"
    L "      do { d[k++] = (uint16_t)(48 + (int)(t % 10)); t /= 10; } while (t);"
    L "      while (k) buf[w++] = d[--k]; }"
    L "    return fpp_wstr_of_units(buf, (uintptr_t)w); }"
    L "static uintptr_t fpp_wstr_of_char(uintptr_t c){ uint16_t u = (uint16_t)c; return fpp_wstr_of_units(&u, 1); }"
    // a float parsed from a STRING (UTF-16 units, the length at one word)
    L "static double fpp_atof_(uintptr_t s){"
    L "    char buf[128]; uintptr_t n, i; uint16_t c;"
    L "    if (!s) return 0.0;"
    L "    n = fpp_ld_(s, FPPW); if (n > sizeof buf - 1) n = sizeof buf - 1;"
    L "    for (i = 0; i < n; i++) { memcpy(&c, (void *)(s + 2*FPPW + 2*i), 2); buf[i] = (char)(c < 128 ? c : '?'); }"
    L "    buf[n] = 0; return strtod(buf, 0); }"
    // `%f`'s six-digit fallback, when the prelude's exact formatter is absent
    L "static uintptr_t fpp_ftoa6_(uintptr_t x){"
    L "    char b[352]; uint16_t u[352]; int k, i;"
    L "    k = snprintf(b, sizeof b, \"%.6f\", fpp_ldf_(x, FPPW, 3)); if (k > 351) k = 351;"
    L "    for (i = 0; i < k; i++) u[i] = (uint16_t)(unsigned char)b[i];"
    L "    return fpp_wstr_of_units(u, (uintptr_t)k); }"
    // the Mem module natively: no linear memory to measure, so the whole
    // address range is in bounds; a copy is a memmove
    L "static uintptr_t fpp_memsize_(void){ return (uintptr_t)0x7fffffff; }"
    // `Memory.alloc`: raw memory the collector never sees — wasm bumps an
    // arena in linear memory, natively it is zeroed C heap, never freed (the
    // arena is not either)
    L "static uintptr_t fpp_alloc_raw(uintptr_t n){ void *p = calloc(1, (size_t)(intptr_t)n ? (size_t)(intptr_t)n : 1); if (!p) abort(); return (uintptr_t)p; }"
    L "static uintptr_t fpp_dbg_live1_(uintptr_t a){ (void)a; return 1; }"
    L "static uintptr_t fpp_dbg_zero2_(uintptr_t a, uintptr_t b){ (void)a; (void)b; return 0; }"
    L "static uintptr_t fpp_dbg_zero4_(uintptr_t a, uintptr_t b, uintptr_t c, uintptr_t d){ (void)a; (void)b; (void)c; (void)d; return 0; }"
    L "static uintptr_t fpp_memcopy_(uintptr_t d, uintptr_t s, uintptr_t n){ memmove((void *)d, (const void *)s, (size_t)(intptr_t)n); return 0; }"
    L "static uintptr_t fpp_cidof_(uintptr_t);"
    L "static uintptr_t fpp_info_(uintptr_t);"
    L "static uintptr_t fpp_vtslot_(uintptr_t, int);"
    L "static uintptr_t fpp_vcall2_(uintptr_t, uintptr_t, uintptr_t);"
    L "static uintptr_t fpp_realrow_(uintptr_t);"
    // the freelist head and bump pointer are ordinary module globals, and a
    // global's C name is its MANGLED one — spell the alias rather than the
    // name, the way `g_roots`/`g_sp` already are
    L ("#define g_cbfree g_" + cident "$cbfree")
    L ("#define g_cbnext g_" + cident "$cbnext")
    L ("#define FPP_CB_BASE " + string md.MCbBase)
    L ("#define FPP_CB_SLOTS " + string md.MCbSlots)
    // THE CALLBACK SLOTS. A closure handed to the host — `jsCallback`, or a
    // cleanup watch — is parked in the root table so a collection finds and
    // UPDATES it; the host holds the slot's ADDRESS, which is why the tag the
    // runtime carries had to become pointer-wide. A freed slot goes on a
    // freelist, marked by an odd link so nothing mistakes it for a closure.
    // The slots are shared by every thread, so the freelist is under a lock.
    L "static uintptr_t fpp_cbreg(uintptr_t clo){"
    L "    uintptr_t p = 0;"
    L "    pthread_mutex_lock(&fpp_cb_mu_);"
    L "    if (g_cbfree) { p = g_cbfree; g_cbfree = fpp_ld_(p, 0) & ~(uintptr_t)1; }"
    L "    if (!p) {"
    L "        if (g_cbnext >= FPP_CB_SLOTS) { fputs(\"fpp: out of callback slots\\n\", stderr); abort(); }"
    L "        p = g_roots + (uintptr_t)FPP_CB_BASE*FPPW + g_cbnext*FPPW;"
    L "        g_cbnext++; }"
    L "    *(uintptr_t *)p = clo;"
    L "    pthread_mutex_unlock(&fpp_cb_mu_);"
    L "    return p; }"
    // pop dead cleanup tags and invoke each parked closure once. The slot is
    // recycled BEFORE the call: the closure already rides a local, and a
    // cleanup that registers new cleanups may reuse the slot.
    L "static void fpp_gcdrain(void){"
    L "    for (;;) {"
    L "        uintptr_t t = fpprt_drain1(1), clo;"
    L "        if (!t) break;"
    L "        pthread_mutex_lock(&fpp_cb_mu_);"
    L "        clo = fpp_ld_(t, 0);"
    L "        *(uintptr_t *)t = g_cbfree | 1;"
    L "        g_cbfree = t;"
    L "        pthread_mutex_unlock(&fpp_cb_mu_);"
    L "        fpp_vcall2_(fpp_ld_(clo, 2*FPPW), clo, 0); } }"
    L ("#define FPP_ARRITERTID " + string md.MArrIterTid)
    // THE BUILT-IN SEQ TEST IS BY CLASS ID. A cons cell's tid is chosen per
    // ELEMENT KIND at construction — a raw-headed list carries a tid whose
    // refoffs exclude the head — so there is no one list tid to compare
    // against, and comparing the three the module names missed every
    // concrete one. Every cons tid maps to CID_LIST, which is the question.
    L "static int fpp_islist_(uintptr_t v){ return v && fpp_cidof_(fpp_ld_(v, 0)) == 2u; }"
    L ("#define FPP_ITERTID " + string md.MIterTid)
    L "static int fpp_obj_(uintptr_t);"
    L "/* ---- LISTS AND THE BUILT-IN ITERATORS ------------------------------------"
    L " * A cons cell is [tag][head][tail] and its TID is per-element-kind: a list of"
    L " * raw scalars carries refoffs that EXCLUDE the head. So append rebuilds with"
    L " * the SOURCE cell's own tid, never a uniform one — under the tag-scanning tid"
    L " * the collector would chase a raw head as a pointer."
    L " *"
    L " * The head is never pushed for the same reason: it may be a raw even int. The"
    L " * source CELL is pushed instead and the head re-read from it afterwards, so a"
    L " * moving collection updates it either way. */"
    L "static uintptr_t fpp_wlappend(uintptr_t a, uintptr_t b){"
    L "    uintptr_t rec, cell, h;"
    L "    if (!a) return b;"
    L "    fpp_spush(a);"
    L "    rec = fpp_wlappend(fpp_ld_(a, 2*FPPW), b);"
    L "    a = fpp_spop();"
    L "    fpp_spush(a); fpp_spush(rec);"
    L "    cell = (uintptr_t)fpprt_alloc((uint32_t)(fpp_ld_(a, 0) >> 1));"
    L "    rec = fpp_spop(); a = fpp_spop();"
    L "    h = fpp_ld_(a, FPPW);"
    L "    *(uintptr_t *)(cell + FPPW) = h;"
    L "    *(uintptr_t *)(cell + 2*FPPW) = rec;"
    L "    return cell; }"
    L "/* 0 = not an array shape, otherwise the ELEMENT STRIDE in bytes. A ref array"
    L " * strides by the word; a packed one by its own element size. */"
    L "static uintptr_t fpp_arrstride_(uintptr_t o){"
    L "    uint32_t tid = (uint32_t)(fpp_ld_(o, 0) >> 1);"
    L "    struct fpprt_type_intern *t;"
    L "    if (tid >= fpprt_ntypes_) return 0;"
    L "    t = &fpprt_types_[tid];"
    L "    if (t->kind == 1) return FPPW;"
    L "    if (t->kind == 2 || t->kind == 4) return t->size;"
    L "    return 0; }"
    L "static uintptr_t fpp_wliter_new(uintptr_t src){"
    L "    uintptr_t it;"
    // THE EMPTY LIST IS NULL, and `$isBuiltinSeq` answers true for it, so this
    // is reached with 0. wasm reads a header at address 0 and gets a cid of 0
    // — a list iterator over nothing, which is the right answer by accident;
    // natively the same read faults.
    L "    if (!src) { it = (uintptr_t)fpprt_alloc(FPP_ITERTID);"
    L "               *(uintptr_t *)(it + FPPW) = 0; *(uintptr_t *)(it + 2*FPPW) = 0; return it; }"
    // the STRING test is by tid (exact), the ARRAY test by SHAPE. Asking the
    // class id for the array case missed the char array `ToCharArray` builds —
    // its own tid, with no cid of its own — and a string then walked as a list
    // of cons cells, reading its first element as a tail.
    L "    if ((fpp_ld_(src, 0) >> 1) == FPP_STRTID) src = fpp_wstr_chars(src);"
    L "    if (fpp_arrstride_(src)) {"
    L "        fpp_spush(src); it = (uintptr_t)fpprt_alloc(FPP_ARRITERTID); src = fpp_spop();"
    L "        *(uintptr_t *)(it + FPPW) = src;"
    L "        *(uintptr_t *)(it + 2*FPPW) = (uintptr_t)-1;"
    L "    } else {"
    L "        fpp_spush(src); it = (uintptr_t)fpprt_alloc(FPP_ITERTID); src = fpp_spop();"
    L "        *(uintptr_t *)(it + FPPW) = src;"
    L "        *(uintptr_t *)(it + 2*FPPW) = 0; }"
    L "    return it; }"
    L "static int fpp_isarriter_(uintptr_t it){ return (fpp_ld_(it, 0) >> 1) == FPP_ARRITERTID; }"
    L "static uintptr_t fpp_wliter_next(uintptr_t it){"
    L "    uintptr_t rem;"
    L "    if (fpp_isarriter_(it)) {"
    L "        uintptr_t idx = fpp_ld_(it, 2*FPPW) + 1;"
    L "        *(uintptr_t *)(it + 2*FPPW) = idx;"
    L "        return (intptr_t)idx < (intptr_t)fpp_ld_(fpp_ld_(it, FPPW), FPPW); }"
    L "    rem = fpp_ld_(it, FPPW);"
    L "    if (!rem) return 0;"
    L "    /* current is the CONS CELL, not its head: a concrete list's head is an"
    L "     * unboxed scalar and a scanned slot would chase it */"
    L "    *(uintptr_t *)(it + 2*FPPW) = rem;"
    L "    *(uintptr_t *)(it + FPPW) = fpp_ld_(rem, 2*FPPW);"
    L "    return 1; }"
    // THE ELEMENT'S SIGNEDNESS COMES FROM ITS SHAPE INFO. A four-byte slot read
    // as `uint32_t` hands a negative `int` back as 2147483648 — free on wasm32,
    // where the element IS the word and there is no extension to choose. The
    // scalar CODE the info word already carries is exactly the element kind
    // (4 = int, 5 = uint32, 6/7 = int16/uint16, 8/9 = byte/sbyte).
    // the PACKED array types the wasm backend registered (`MPackedArrs`, its
    // `packedIterTable`): a float/float32/int64 element is BOXED in the uniform
    // word, as the wasm side's `$literPacked` does, and a `[<Struct>]` element
    // is copied into an object of its type. Returning the raw bits handed a
    // caller expecting a box a double's bits as a pointer (`for x in (a : seq<float>)`
    // segfaulted). The narrow ints are left to the width logic below.
    L "static uintptr_t fpp_wliter_packed_(uintptr_t it, int *hit){"
    L "    uintptr_t arr = fpp_ld_(it, FPPW), idx = fpp_ld_(it, 2*FPPW), b;"
    L "    *hit = 1;"
    L "    switch ((uint32_t)(fpp_ld_(arr, 0) >> 1)) {"
    for tid, code, stride, a, n in md.MPackedArrs do
        let at = "(void *)(arr + 2*FPPW + " + string stride + "*idx)"
        if code = 1 then
            L ("    case " + string tid + ": { double d; memcpy(&d, " + at + ", 8); b = (uintptr_t)fpprt_alloc(" + string a + "); memcpy((void *)(b + FPPW), &d, 8); return b; }")
        elif code = 2 then
            L ("    case " + string tid + ": { float x; double d; memcpy(&x, " + at + ", 4); d = x; b = (uintptr_t)fpprt_alloc(" + string a + "); memcpy((void *)(b + FPPW), &d, 8); return b; }")
        elif code = 3 then
            L ("    case " + string tid + ": { int64_t v; memcpy(&v, " + at + ", 8); b = (uintptr_t)fpprt_alloc(" + string a + "); memcpy((void *)(b + FPPW), &v, 8); return b; }")
        elif code = 8 then
            L ("    case " + string tid + ": fpp_spush(it); b = (uintptr_t)fpprt_alloc(" + string a + "); it = fpp_spop();")
            L ("        arr = fpp_ld_(it, FPPW); memcpy((void *)(b + FPPW), " + at + ", " + string n + "); return b;")
    L "    default: *hit = 0; return 0; } }"
    L "static uintptr_t fpp_wliter_cur(uintptr_t it){"
    L "    if (fpp_isarriter_(it)) {"
    L "        { int hit; uintptr_t r = fpp_wliter_packed_(it, &hit); if (hit) return r; }"
    L "        uintptr_t arr = fpp_ld_(it, FPPW), idx = fpp_ld_(it, 2*FPPW);"
    L "        uintptr_t st = fpp_arrstride_(arr), a = arr + 2*FPPW + st * idx;"
    L "        int code = (int)(fpp_info_((uint32_t)(fpp_ld_(arr, 0) >> 1)) >> 10);"
    L "        if (st == FPPW && code != 5) return fpp_ld_(a, 0);"
    L "        if (st == 8) { int64_t v; memcpy(&v, (void *)a, 8); return (uintptr_t)v; }"
    L "        if (st == 2) { if (code == 6) { int16_t v; memcpy(&v, (void *)a, 2); return (uintptr_t)(intptr_t)v; }"
    L "                       { uint16_t v; memcpy(&v, (void *)a, 2); return v; } }"
    L "        if (st == 1) { if (code == 9) return (uintptr_t)(intptr_t)*(int8_t *)a; return *(uint8_t *)a; }"
    L "        if (code == 5) { uint32_t v; memcpy(&v, (void *)a, 4); return v; }"
    L "        { int32_t v; memcpy(&v, (void *)a, 4); return (uintptr_t)(intptr_t)v; } }"
    L "    return fpp_ld_(fpp_ld_(it, 2*FPPW), FPPW); }"
    L "static uintptr_t fpp_wisbuiltinseq(uintptr_t v){"
    L "    uintptr_t c;"
    L "    if (!v) return 1;"
    L "    if (!fpp_obj_(v)) return 0;"
    L "    c = fpp_cidof_(fpp_ld_(v, 0));"
    L "    return c == 2u || c == 1u || c == 6u; }"
    // A BOXED SCALAR RENDERS AS THE TYPE IT CARRIES — that is the point of
    // each scalar having its own box class. Answering "?" for all of them is
    // the same information loss one layer on.
    L "static uintptr_t fpp_boxstr_(uintptr_t v, uint32_t tid){"
    L "    switch (tid) {"
    for (k, tid) in md.MBoxwTids do
        if k = 2 then
            L ("    case " + string tid + "u: { static const uint16_t T[] = {84,114,117,101};"
               + " static const uint16_t F[] = {70,97,108,115,101};"
               + " return fpp_ld_(v, FPPW) ? fpp_wstr_of_units(T, 4) : fpp_wstr_of_units(F, 5); }")
        elif k = 3 then
            L ("    case " + string tid + "u: return fpp_wstr_of_char(fpp_ld_(v, FPPW));")
        else
            L ("    case " + string tid + "u: return fpp_wstr_of_int(fpp_ld_(v, FPPW));")
    L "    default: return 0; } }"
    // `$strv` / `$showv`: `string x` / `%A` where the operand type is NOT
    // statically known. Same dispatch; a string renders as ITSELF for `string`
    // and QUOTED for `%A`, which is the whole difference.
    L "static uintptr_t fpp_wstrv_(uintptr_t v, int quote){"
    L "    uint32_t tid; uintptr_t r;"
    L "    if (!fpp_obj_(v)) return fpp_wstr_of_int(v);"
    L "    tid = (uint32_t)(fpp_ld_(v, 0) >> 1);"
    L "    if (tid == FPP_FLTTID) return fpp_wftoa_s(v);"
    L "    if (tid == FPP_I64TID) return fpp_wltoa_signed(v);"
    L "    if (tid == FPP_STRTID) {"
    L "        if (!quote) return v;"
    L "        { uint16_t q = 34; uintptr_t qs;"
    L "          fpp_spush(v); qs = fpp_wstr_of_units(&q, 1); v = fpp_spop();"
    L "          fpp_spush(qs); r = fpp_wstr_cat(qs, v); qs = fpp_spop();"
    L "          return fpp_wstr_cat(r, qs); } }"
    L "    r = fpp_boxstr_(v, tid);"
    L "    if (r) return r;"
    L "    { uintptr_t row = fpp_realrow_(fpp_vtslot_(fpp_ld_(v, 0), 3));"
    L "      if (row && (intptr_t)fpp_cidof_(fpp_ld_(v, 0)) >= FPP_FIRSTUSER)"
    L "          return fpp_vcall2_(row, v, 0); }"
    L "    { uint16_t q = 63; return fpp_wstr_of_units(&q, 1); } }"
    L "static uintptr_t fpp_wstrv(uintptr_t v){ return fpp_wstrv_(v, 0); }"
    L "static uintptr_t fpp_wshowv(uintptr_t v){ return fpp_wstrv_(v, 1); }"
    L "static uint32_t fpp_tbl4_(uintptr_t t, uintptr_t i){ uint32_t v; memcpy(&v, (void *)(t + 2*FPPW + 4*i), 4); return v; }"
    L "static uintptr_t fpp_cmptbl_(void){ return (uintptr_t)FPP_ROOTS[FPP_CMPSLOT]; }"
    L "static uintptr_t fpp_ntids_(void){ uintptr_t t = fpp_cmptbl_(); return t ? fpprt_array_len((fpprt_ref)t) : 0; }"
    L "static uintptr_t fpp_info_(uintptr_t tid){ uintptr_t t = fpp_cmptbl_();"
    L "    return (t && tid < fpprt_array_len((fpprt_ref)t)) ? fpp_tbl4_(t, tid) : 0; }"
    // a stamped subclass compares as its base; 0 in the table means no override
    L "static uintptr_t fpp_caneq_(uintptr_t cid){"
    L "    uintptr_t t = (uintptr_t)FPP_ROOTS[FPP_CIDEQSLOT];"
    L "    if (!t || cid >= fpprt_array_len((fpprt_ref)t)) return cid;"
    L "    { uint32_t c = fpp_tbl4_(t, cid); return c ? c : cid; } }"
    // IS THIS WORD AN OBJECT? On wasm the bound is linear memory; natively the
    // collector owns the only authoritative answer, and a raw scalar riding a
    // uniform word must never be dereferenced.
    L "static int fpp_obj_(uintptr_t v){"
    L "    uintptr_t h;"
    L "    if (!v || (v & 1) || !fpprt_maybe_object(v)) return 0;"
    L "    h = fpp_ld_(v, 0);"
    L "    return (h & 1) && (h >> 1) < fpp_ntids_(); }"
    L ("static uintptr_t fpp_desc_(uintptr_t tid){ uintptr_t ix = " + g "$tiidx" + "; return ix ? fpp_ld_(ix, FPPW*tid) : 0; }")
    L "static uintptr_t fpp_cidof_(uintptr_t hdr){ uintptr_t d = fpp_desc_(hdr >> 1); return d ? fpp_ld_(d, FPPW*FPP_TIW_CID) : 0; }"
    L "static uintptr_t fpp_vtslot_(uintptr_t hdr, int slot){"
    L "    uintptr_t d = fpp_desc_(hdr >> 1), row;"
    L "    if (!d) return 0;"
    L "    row = fpp_ld_(d, FPPW*FPP_TIW_VTABLE);"
    L "    return row ? fpp_ld_(row, FPPW*slot) : 0; }"
    if md.MVtSlots > 0 && not (List.isEmpty md.MFnTable) then
        L "static uintptr_t fpp_vcall2_(uintptr_t idx, uintptr_t a, uintptr_t b){"
        L "    return ((uintptr_t (*)(uintptr_t, uintptr_t))FPP_FNTAB[idx])(a, b); }"
        // A ROW THAT IS THE WALKER ITSELF IS NOT A ROW. The wasm backend
        // installs per-record `$reqv<cid>`/`$rcmp<cid>`/`$rhash<cid>`
        // specialisations as a FAST path; this emitter has only the general
        // descriptor walk, which is the same answer (the wasm battery passes
        // with the specialisations switched off — that is what says so). Left
        // dispatched, the row calls straight back into the walker and the
        // first record comparison recurses until the stack ends.
        //
        // Tested by CODE-TABLE INDEX rather than by comparing the entry
        // against the walker's own address: the helpers are `static` and the
        // module may be split across translation units, where each unit has
        // its own copy and no two addresses agree.
        let synth =
            md.MFnTable
            |> List.mapi (fun i n -> i, n)
            |> List.filter (fun (_, n) ->
                n.StartsWith "$reqv" || n.StartsWith "$rcmp" || n.StartsWith "$rhash")
            |> List.map fst
        L ("static int fpp_synthrow_(uintptr_t i){ switch (i) { "
           + (synth |> List.map (fun i -> "case " + string i + ": ") |> String.concat "")
           + "return 1; default: return 0; } }")
        L ("static uintptr_t fpp_realrow_(uintptr_t idx){"
           + " return (idx && idx < " + string (List.length md.MFnTable)
           + " && !fpp_synthrow_(idx)) ? idx : 0; }")
    else
        L "static uintptr_t fpp_vcall2_(uintptr_t idx, uintptr_t a, uintptr_t b){ (void)idx;(void)a;(void)b; return 0; }"
        L "static uintptr_t fpp_realrow_(uintptr_t idx){ (void)idx; return 0; }"
    L "static double fpp_ldf_(uintptr_t p, uintptr_t off, int k){"
    L "    if (k == 6) { float f; memcpy(&f, (void *)(p + off), 4); return (double)f; }"
    L "    { double d; memcpy(&d, (void *)(p + off), 8); return d; } }"
    L "static int64_t fpp_ldl_(uintptr_t p, uintptr_t off){ int64_t v; memcpy(&v, (void *)(p + off), 8); return v; }"
    // a 4-byte int slot, at its own width and signedness — NOT a value word
    L "static intptr_t fpp_ldw_(uintptr_t p, uintptr_t off, int k){"
    L "    switch (k) {"
    L "    case 7: { int16_t v; memcpy(&v, (void *)(p + off), 2); return v; }"
    L "    case 8: { uint16_t v; memcpy(&v, (void *)(p + off), 2); return v; }"
    L "    case 9: { int8_t v; memcpy(&v, (void *)(p + off), 1); return v; }"
    L "    case 10: { uint8_t v; memcpy(&v, (void *)(p + off), 1); return v; }"
    L "    case 2: { uint32_t v; memcpy(&v, (void *)(p + off), 4); return (intptr_t)v; }"
    L "    default: { int32_t v; memcpy(&v, (void *)(p + off), 4); return v; } } }"
    L "static int32_t fpp_fold64_(int64_t v){ return (int32_t)v ^ (int32_t)((uint64_t)v >> 32); }"
    // the total float order: NaN equal to itself and below every number, with
    // $unord raised so an ORDERING operator over the structure answers false
    L "static intptr_t fpp_cmpf_(double x, double y){"
    L "    intptr_t r = (x > y) - (x < y);"
    L "    if (r == 0 && !(x == y)) {"
    L ("        " + g "$unord" + " = 1;")
    L "        if (x != x) r = (y != y) ? 0 : -1; else r = 1; }"
    L "    return r; }"
    // THE DESCRIPTOR WALK. A type with an inline layout describes itself field
    // by field, at each field's own width — walking those as value words would
    // read a double's bit pattern as a pointer. Answers 1 when it applied.
    L "static int fpp_descwalk_(int mode, uintptr_t a, uintptr_t bb, uintptr_t tid, intptr_t *out){"
    L "    uintptr_t dp = fpp_desc_(tid), dd; intptr_t dn, di, h = 0;"
    L "    if (!dp || !fpp_ld_(dp, FPPW*FPP_TIW_INLINE)) return 0;"
    L "    dn = (intptr_t)fpp_ld_(dp, FPPW*FPP_TIW_NFIELDS);"
    L "    if (dn <= 0) return 0;"
    L "    dd = fpp_ld_(dp, FPPW*FPP_TIW_FIELDS);"
    L "    for (di = 0; di < dn; di++) {"
    L "        uintptr_t doff = fpp_ld_(dd, 2*FPPW*(uintptr_t)di);"
    L "        uintptr_t dix = fpp_ld_(dd, 2*FPPW*(uintptr_t)di + FPPW);"
    L "        int dk = dix ? (int)fpp_ld_(dix, FPPW*FPP_TIW_LOADKIND) : 0;"
    L "        intptr_t r;"
    L "        if (dk == 0) {"
    L "            r = (mode == 2) ? fpp_whashv(fpp_ld_(a, doff))"
    L "              : (mode == 1) ? fpp_weqv(fpp_ld_(a, doff), fpp_ld_(bb, doff))"
    L "                            : fpp_wcmpv(fpp_ld_(a, doff), fpp_ld_(bb, doff));"
    L "        } else if (dk == 3 || dk == 6) {"
    L "            double x = fpp_ldf_(a, doff, dk);"
    L "            if (mode == 2) r = (x == 0.0) ? 0 : fpp_fold64_(fpp_d2bits(x));"
    L "            else { double y = fpp_ldf_(bb, doff, dk);"
    L "                   r = (mode == 1) ? (x == y) : fpp_cmpf_(x, y); }"
    L "        } else if (dk == 4 || dk == 5) {"
    L "            int64_t x = fpp_ldl_(a, doff);"
    L "            if (mode == 2) r = fpp_fold64_(x);"
    L "            else { int64_t y = fpp_ldl_(bb, doff);"
    L "                   r = (mode == 1) ? (x == y)"
    L "                     : (dk == 5 ? (((uint64_t)x > (uint64_t)y) - ((uint64_t)x < (uint64_t)y))"
    L "                                : ((x > y) - (x < y))); }"
    L "        } else {"
    L "            intptr_t x = fpp_ldw_(a, doff, dk);"
    L "            if (mode == 2) r = x;"
    L "            else { intptr_t y = fpp_ldw_(bb, doff, dk);"
    L "                   r = (mode == 1) ? (x == y)"
    L "                     : ((dk == 2 || dk == 8 || dk == 10)"
    L "                        ? (((uintptr_t)x > (uintptr_t)y) - ((uintptr_t)x < (uintptr_t)y))"
    L "                        : ((x > y) - (x < y))); } }"
    L "        if (mode == 0) { if (r) { *out = r; return 1; } }"
    L "        else if (mode == 1) { if (!r) { *out = 0; return 1; } }"
    L "        else h = h * 31 + r; }"
    L "    *out = (mode == 0) ? 0 : (mode == 1) ? 1 : h;"
    L "    return 1; }"
    // $cmpv — the TOTAL order. Raw scalars order as signed words, strings by
    // content, floats by the total order, arrays and identity-declaring
    // classes by their own rule, everything else word by word.
    L "static intptr_t fpp_wcmpv(uintptr_t a, uintptr_t b){"
    L "    uintptr_t ca, cb, tid, info; intptr_t tot, st, wi, r;"
    L "    intptr_t sa = (intptr_t)a, sb = (intptr_t)b;"
    L "    if (a == b) { if (fpp_obj_(a) && fpp_ld_(a, 0) == (((uintptr_t)FPP_FLTTID << 1) | 1)) {"
    L "            double x = fpp_ldf_(a, FPPW, 3); return fpp_cmpf_(x, x); } return 0; }"
    L "    if ((a & 1) && (b & 1)) return (sa > sb) - (sa < sb);"
    L "    if (!a) { if (b & 1) return (sa > sb) - (sa < sb); return -1; }"
    L "    if (!b) { if (a & 1) return (sa > sb) - (sa < sb); return 1; }"
    L "    if (a & 1) { if (fpp_obj_(b)) return -1; return (sa > sb) - (sa < sb); }"
    L "    if (b & 1) { if (fpp_obj_(a)) return 1; return (sa > sb) - (sa < sb); }"
    L "    if (!fpp_obj_(a) || !fpp_obj_(b)) return (sa > sb) - (sa < sb);"
    L "    ca = fpp_ld_(a, 0); cb = fpp_ld_(b, 0);"
    if md.MVtSlots > 0 then
        L "    if (ca == cb && (intptr_t)fpp_cidof_(ca) >= FPP_FIRSTUSER) {"
        L "        uintptr_t x = fpp_realrow_(fpp_vtslot_(ca, 2));"
        L "        if (x) return (intptr_t)fpp_vcall2_(x, a, b);"
        L "        x = fpp_realrow_(fpp_vtslot_(ca, 0));"
        L "        if (x) { if (fpp_vcall2_(x, a, b)) return 0;"
        L "                 return (a > b) - (a < b); } }"
    L "    if (ca == (((uintptr_t)FPP_STRTID << 1) | 1) && cb == ca) return (intptr_t)fpp_str_cmp(a, b);"
    L "    if (ca == (((uintptr_t)FPP_FLTTID << 1) | 1) && cb == ca)"
    L "        return fpp_cmpf_(fpp_ldf_(a, FPPW, 3), fpp_ldf_(b, FPPW, 3));"
    L "    if (ca == (((uintptr_t)FPP_I64TID << 1) | 1) && cb == ca) {"
    L "        int64_t x = fpp_ldl_(a, FPPW), y = fpp_ldl_(b, FPPW); return (x > y) - (x < y); }"
    L "    if (ca != cb) {"
    L "        uintptr_t x = fpp_caneq_(fpp_cidof_(ca)), y = fpp_caneq_(fpp_cidof_(cb));"
    L "        if (x != y) return ((intptr_t)x > (intptr_t)y) - ((intptr_t)x < (intptr_t)y); }"
    L "    tid = ca >> 1; info = fpp_info_(tid);"
    L "    if ((info & 0x3FF) == 0x3FF) return (a > b) - (a < b);"
    L "    if (fpp_descwalk_(0, a, b, tid, &r)) return r;"
    L "    tot = (intptr_t)(info & 0x3FF); st = (intptr_t)(info >> 10);"
    L "    for (wi = 1; wi < tot; wi++) {"
    L "        uintptr_t x = fpp_ld_(a, FPPW*(uintptr_t)wi), y = fpp_ld_(b, FPPW*(uintptr_t)wi);"
    L "        if ((st >> wi) & 1) r = fpp_wcmpv(x, y);"
    L "        else r = ((intptr_t)x > (intptr_t)y) - ((intptr_t)x < (intptr_t)y);"
    L "        if (r) return r; }"
    L "    return 0; }"
    // $eqv — equality is NOT `$cmpv = 0`: floats are IEEE here, so a NaN is
    // unequal to itself and `[nan] = [nan]` is false
    L "static intptr_t fpp_weqv(uintptr_t a, uintptr_t b){"
    L "    uintptr_t ca, cb, tid, info; intptr_t tot, st, wi, r;"
    L "    if (a == b) { if (fpp_obj_(a) && fpp_ld_(a, 0) == (((uintptr_t)FPP_FLTTID << 1) | 1)) {"
    L "            double x = fpp_ldf_(a, FPPW, 3); return x == x; } return 1; }"
    L "    if (!fpp_obj_(a) || !fpp_obj_(b)) return 0;"
    L "    ca = fpp_ld_(a, 0); cb = fpp_ld_(b, 0);"
    if md.MVtSlots > 0 then
        L "    if (ca == cb && (intptr_t)fpp_cidof_(ca) >= FPP_FIRSTUSER) {"
        L "        uintptr_t x = fpp_realrow_(fpp_vtslot_(ca, 0));"
        L "        if (x) return (intptr_t)fpp_vcall2_(x, a, b); }"
    L "    if (ca == (((uintptr_t)FPP_STRTID << 1) | 1) && cb == ca) return fpp_str_cmp(a, b) == 0;"
    L "    if (ca == (((uintptr_t)FPP_FLTTID << 1) | 1) && cb == ca)"
    L "        return fpp_ldf_(a, FPPW, 3) == fpp_ldf_(b, FPPW, 3);"
    L "    if (ca == (((uintptr_t)FPP_I64TID << 1) | 1) && cb == ca)"
    L "        return fpp_ldl_(a, FPPW) == fpp_ldl_(b, FPPW);"
    L "    if (ca != cb && fpp_caneq_(fpp_cidof_(ca)) != fpp_caneq_(fpp_cidof_(cb))) return 0;"
    L "    tid = ca >> 1; info = fpp_info_(tid);"
    L "    if ((info & 0x3FF) == 0x3FF) return 0;"
    L "    if (fpp_descwalk_(1, a, b, tid, &r)) return r;"
    L "    tot = (intptr_t)(info & 0x3FF); st = (intptr_t)(info >> 10);"
    L "    for (wi = 1; wi < tot; wi++) {"
    L "        uintptr_t x = fpp_ld_(a, FPPW*(uintptr_t)wi), y = fpp_ld_(b, FPPW*(uintptr_t)wi);"
    L "        if ((st >> wi) & 1) { if (!fpp_weqv(x, y)) return 0; }"
    L "        else if (x != y) return 0; }"
    L "    return 1; }"
    // $hashv — only CONSISTENCY matters (equal values hash equal), and it must
    // agree with the witnessed raw fast path: a raw scalar IS its own hash
    L "static intptr_t fpp_whashv(uintptr_t v){"
    L "    uintptr_t cid, tid, info; intptr_t h, tot, st, wi, r;"
    L "    if (!v) return 0;"
    L "    if (!fpp_obj_(v)) return (intptr_t)v;"
    L "    cid = fpp_ld_(v, 0);"
    if md.MVtSlots > 0 then
        L "    { uintptr_t x = fpp_realrow_(fpp_vtslot_(cid, 1));"
        L "      if (x) return (intptr_t)fpp_vcall2_(x, v, 0); }"
    L "    if (cid == (((uintptr_t)FPP_STRTID << 1) | 1)) {"
    L "        uintptr_t n = fpp_ld_(v, FPPW); uintptr_t i;"
    L "        int32_t hh = (int32_t)n ^ (int32_t)-2128831035;"
    L "        for (i = 0; i < 4 && i < n; i++) {"
    L "            uint16_t u0, u1;"
    L "            memcpy(&u0, (void *)(v + 2*FPPW + 2*i), 2);"
    L "            memcpy(&u1, (void *)(v + 2*FPPW + 2*(n - 1 - i)), 2);"
    L "            hh = (int32_t)((uint32_t)(hh ^ u0) * 16777619u);"
    L "            hh = (int32_t)((uint32_t)(hh ^ u1) * 16777619u); }"
    L "        return hh; }"
    L "    if (cid == (((uintptr_t)FPP_FLTTID << 1) | 1)) return fpp_fold64_(fpp_d2bits(fpp_ldf_(v, FPPW, 3)));"
    L "    if (cid == (((uintptr_t)FPP_I64TID << 1) | 1)) return fpp_fold64_(fpp_ldl_(v, FPPW));"
    L "    tid = cid >> 1; info = fpp_info_(tid);"
    L "    if ((info & 0x3FF) == 0x3FF) return (intptr_t)fpp_ld_(v, FPPW);"
    L "    if (fpp_descwalk_(2, v, v, tid, &r)) return r;"
    L "    tot = (intptr_t)(info & 0x3FF); st = (intptr_t)(info >> 10); h = 0;"
    L "    for (wi = 1; wi < tot; wi++) {"
    L "        uintptr_t x = fpp_ld_(v, FPPW*(uintptr_t)wi);"
    L "        h = h * 31 + (((st >> wi) & 1) ? fpp_whashv(x) : (intptr_t)x); }"
    L "    return h; }"
    // `$rhash` rides a two-argument vtable row; the extra word is ignored
    L "static uintptr_t fpp_wrhash_(uintptr_t a, uintptr_t b){ (void)b; return (uintptr_t)fpp_whashv(a); }"
    L ""

/// The module as FOUR pieces: a HEADER every unit includes (macros, extern
/// declarations, the static helper layer, the function prototypes), the
/// DEFINITIONS of the shared state, the STARTUP (type registration, the
/// constants, `main`), and the function BODIES.
///
/// One 113 MB translation unit is what the compiler compiling ITSELF comes
/// to, and a single unit is both slow and un-parallelisable — so the pieces
/// are kept apart here and `emitModule` simply concatenates them.
let emitModuleParts (md : LModule) : string list * string list * string list * (LFunc * string list) list =
    pollLoops <- md.MFuncs |> List.exists (fun f -> List.exists (stmtAny usesPool (fun _ -> false)) f.LBody)
    cword <- md.MWord
    globalTys <- dictNew ()
    emittedNames <- dictNew ()
    for f in md.MFuncs do dictSet emittedNames f.LName true
    globalSlots <- dictNew ()
    for (g, sl) in md.MGlobalSlots do dictSet globalSlots g sl
    let b = { Out = vecNew (); Indent = 0; Tmp = 0; Labels = []; LabelSeq = 0 }
    let d = { Out = vecNew (); Indent = 0; Tmp = 0; Labels = []; LabelSeq = 0 }
    line b "/* generated by F++ — LowIR -> C. PLAN-CBACK.md */"
    line b "#include <stdint.h>"
    line b "#include <string.h>"
    line b "#include \"fpprt.h\""
    line b "#include \"fpprt-lang.h\""
    line b "#include <pthread.h>"
    line b "#include <time.h>"
    line b ""
    // THE SHADOW STACK. One flat array registered once, exactly as the wasm
    // shim does — `$roots` is its ADDRESS and `$sp` a BYTE offset into it, so
    // the lowered code needs no adjustment at all. See PLAN-CBACK.md for why
    // this rather than fpprt's per-frame scheme.
    // THE SHADOW STACK HAS TO BE AS DEEP AS THE WASM ONE. The reactor gives it
    // FPPRT_WASM_NROOTS = 2097152 slots; 262144 above the fixed ones is a
    // quarter of that, and this language RECURSES — the compiler's own lexer
    // goes ~24000 frames deep over the prelude, each pushing several roots. A
    // push past the end writes into whatever follows the array and the matching
    // pop reads it back, which is a value out of the next object rather than a
    // crash at the overflow.
    let slots = max 2097152 (md.MRootSlots + 262144)
    // every value-word constant goes through this — see `wordLit`
    line b "#define W_(x) ((uintptr_t)(x))"
    line b ("#define FPP_ROOT_SLOTS_FIXED " + string md.MRootSlots)
    line b ("#define FPP_ROOT_SLOTS " + string slots)
    // SHARED STATE goes in the header as `extern` and is DEFINED once, in the
    // first unit. Everything else here is `static`, so a split module simply
    // gives each translation unit its own copy — which is why the synthetic-row
    // test above is an index test rather than a comparison of addresses.
    // THE SHADOW STACK IS PER THREAD; THE ROOT TABLE IS NOT. `$roots` is one
    // shared base — globals, constants, closure singletons and callback slots
    // all live at FIXED offsets from it, and any thread reads them the same way.
    // `$sp` is a byte offset FROM `$roots` to the top of the CALLING thread's own
    // stack: on the main thread that is inside FPP_ROOTS as it always was, and
    // on a pool worker it reaches into that worker's own registered array (the
    // offset wraps, which unsigned arithmetic makes exact). So `$roots + $sp` —
    // the only way lowered code ever addresses the stack — lands on the right
    // array without a single generated function changing.
    line b "extern fpprt_ref FPP_ROOTS[FPP_ROOT_SLOTS];"
    line b "extern uintptr_t g_roots;"
    line b "extern _Thread_local uintptr_t g_sp;"
    line b "extern _Thread_local uintptr_t fpp_stk_end_;"
    line b "extern _Thread_local int fpp_tready_;"
    line b "extern fpprt_ref **fpp_wstk_;"
    line b "extern int fpp_wstk_n_;"
    line b "extern int fpp_wstk_next_;"
    line b "extern pthread_mutex_t fpp_cb_mu_;"
    line d "fpprt_ref FPP_ROOTS[FPP_ROOT_SLOTS];"
    line d "uintptr_t g_roots;"
    line d "_Thread_local uintptr_t g_sp;"
    // where THIS thread's stack ends — rootswipe clears up to it
    line d "_Thread_local uintptr_t fpp_stk_end_;"
    line d "_Thread_local int fpp_tready_;"
    line d "fpprt_ref **fpp_wstk_;"
    line d "int fpp_wstk_n_;"
    line d "int fpp_wstk_next_;"
    line d "pthread_mutex_t fpp_cb_mu_ = PTHREAD_MUTEX_INITIALIZER;"
    line b ""
    // the shadow-stack helpers, which are the one group that is NOT a rename:
    // with a flat array they are two slot operations. `spop` clears the slot
    // so a later collection cannot scan a stale reference out of it.
    line b "static void fpp_spush(uintptr_t v) {"
    line b "    *(uintptr_t *)(g_roots + g_sp) = v; g_sp += sizeof(uintptr_t);"
    line b "}"
    // bit reinterpretation through memcpy, never a pointer cast: type-punning
    // through a cast is undefined and gcc at -O2 may assume it never happens
    line b "static double fpp_bits2d(int64_t b){ double d; memcpy(&d,&b,8); return d; }"
    line b "static int64_t fpp_d2bits(double d){ int64_t b; memcpy(&b,&d,8); return b; }"
    line b "static float fpp_bits2f(uint32_t b){ float f; memcpy(&f,&b,4); return f; }"
    line b "static uint32_t fpp_f2bits(float f){ uint32_t b; memcpy(&b,&f,4); return b; }"
    line b "static double fpp_fabs(double x){ return x < 0 ? -x : x; }"
    line b "static float fpp_fabsf(float x){ return x < 0 ? -x : x; }"
    line b "extern double sqrt(double); extern double trunc(double); extern float sqrtf(float);"
    line b "static double fpp_sqrt(double x){ return sqrt(x); }"
    line b "static float fpp_sqrtf(float x){ return sqrtf(x); }"
    line b "static double fpp_trunc(double x){ return trunc(x); }"
    line b "extern void abort(void);"
    line b "static void fpp_trap(void){ abort(); }"
    // ---- the helpers the WASM BACKEND hand-emits ------------------------
    //
    // Not every "$name" is a runtime import: several are functions the wasm
    // emitter writes into its own module, so this emitter owes its own C
    // versions rather than a rename. Same category as spush/spop above.
    //
    // A vtable trap row. Slot 0 of a class with no override points here, and
    // reaching it means a dispatch found no implementation.
    line b "static uintptr_t fpp_novt(uintptr_t a, uintptr_t b){ (void)a;(void)b; abort(); }"
    line b "static uintptr_t fpp_novt3(uintptr_t a, uintptr_t b, uintptr_t c){ (void)a;(void)b;(void)c; abort(); }"
    line b "static uintptr_t fpp_novt4(uintptr_t a, uintptr_t b, uintptr_t c, uintptr_t d){ (void)a;(void)b;(void)c;(void)d; abort(); }"
    // the DEFAULT identity members: a class that declares neither gets
    // reference equality and an identity hash. The address is not stable
    // under a moving collector, so the hash comes from the runtime's side
    // table, exactly as the wasm version calls $fpidh.
    line b "static uintptr_t fpp_clseq(uintptr_t a, uintptr_t b){ return a == b; }"
    line b "static uintptr_t fpp_clshash(uintptr_t a, uintptr_t b){ (void)b; return (uintptr_t)fpprt_idhash((fpprt_ref)a); }"
    // clear the shadow stack ABOVE the live region, so a later collection
    // cannot scan a stale reference left by a deeper call
    line b "static void fpp_rootswipe(void){"
    line b "    memset((void *)(g_roots + g_sp), 0, fpp_stk_end_ - (g_roots + g_sp));"
    line b "}"
    // ---- services this emitter does not implement yet --------------------
    //
    // They must LINK (C resolves every referenced symbol, and the prelude
    // references these whether or not a given program calls them), but a
    // wrong implementation would be worse than none: each aborts NAMING
    // itself, so an unimplemented path is loud at the moment it is taken
    // rather than silently plausible.
    line b "#include <stdio.h>"
    line b "#include <stdlib.h>"
    line b "extern uintptr_t fpprt_inline_hp_addr(void); extern uintptr_t fpprt_inline_limit_addr(void);"
    
    // environment: the native answer is getenv, byte at a time like the shim
    line b "static uintptr_t fpp_rhash_(uintptr_t a, uintptr_t b){ (void)b; return (uintptr_t)fpp_hashv(a); }"
    // `fpprt_tid_scans` lives in the WASM shim, so the native build has no
    // copy. Same question, same answer, off the same interned table: does the
    // collector scan byte offset `off` of an object of type `tid`?
    line b "struct fpprt_type_intern { uint32_t size; uint32_t kind; uint32_t nrefs; const uint32_t *refoffs; const char *name; };"
    line b "extern struct fpprt_type_intern *fpprt_types_; extern uint32_t fpprt_ntypes_;"
    // The answer is a pure function of (tid, off) once the types are
    // registered, and generic list code asks it PER ELEMENT (3.8% of the
    // native compiler's own run). So each tid's answer for the first 64 words
    // is cached as a bitmask, filled on first use. A TAGGED object's payload
    // index counts WORDS — `off / 4` was wasm's word and halved it here.
    line b "static uint32_t fpprt_tid_scans_slow_(uint32_t tid, uint32_t off){"
    line b "    struct fpprt_type_intern *t = &fpprt_types_[tid];"
    line b "    if (t->kind == 0) { uint32_t i; for (i = 0; i < t->nrefs; i++) if (t->refoffs[i] == off) return 1; return 0; }"
    line b "    if (t->kind == 5) return (off / (uint32_t)sizeof(uintptr_t)) >= t->nrefs;"
    line b "    if (t->kind == 1) return off >= 2 * (uint32_t)sizeof(uintptr_t);"
    line b "    return 0;"
    line b "}"
    line b "extern uint64_t *fpp_scanmask_; extern uint32_t fpp_scanmask_n_;"
    line d "uint64_t *fpp_scanmask_; uint32_t fpp_scanmask_n_;"
    line b "static uint32_t fpprt_tid_scans_fill_(uint32_t tid, uint32_t off) __attribute__((noinline));"
    line b "static uint32_t fpprt_tid_scans_fill_(uint32_t tid, uint32_t off){"
    line b "    uint32_t w; uint64_t m = (uint64_t)1 << 63;"
    line b "    for (w = 0; w < 63; w++) if (fpprt_tid_scans_slow_(tid, w * (uint32_t)sizeof(uintptr_t))) m |= (uint64_t)1 << w;"
    line b "    __atomic_store_n(&fpp_scanmask_[tid], m, __ATOMIC_RELAXED);"
    line b "    return (uint32_t)((m >> (off / sizeof(uintptr_t))) & 1); }"
    // the per-element fast path, INLINED at each call: as an out-of-line call
    // it was 2.3% of a self-compile, nearly all of it call overhead
    line b "static inline __attribute__((always_inline)) uint32_t fpprt_tid_scans(uint32_t tid, uint32_t off){"
    line b "    if (tid >= fpprt_ntypes_) return 1;"
    line b "    if (off % sizeof(uintptr_t) || off / sizeof(uintptr_t) >= 63) return fpprt_tid_scans_slow_(tid, off);"
    line b "    if (__builtin_expect(tid >= __atomic_load_n(&fpp_scanmask_n_, __ATOMIC_ACQUIRE), 0)) return fpprt_tid_scans_slow_(tid, off);"
    line b "    { uint64_t m = __atomic_load_n(&fpp_scanmask_[tid], __ATOMIC_RELAXED);"
    line b "      if (__builtin_expect(!m, 0)) return fpprt_tid_scans_fill_(tid, off);"
    line b "      return (uint32_t)((m >> (off / sizeof(uintptr_t))) & 1); }"
    line b "}"
    line b "static uintptr_t fpp_str_of_int(uintptr_t n){ char b[24]; int k = snprintf(b, sizeof b, \"%lld\", (long long)(intptr_t)n); return (uintptr_t)fpp_str_c(b, (size_t)k); }"
    line b "static uintptr_t fpp_str_of_char(uintptr_t c){ char b[8]; int k = snprintf(b, sizeof b, \"%c\", (int)c); return (uintptr_t)fpp_str_c(b, (size_t)k); }"
    line b "extern char *getenv(const char *);"
    line b "extern _Thread_local char fpp_envbuf_[256]; extern _Thread_local const char *fpp_envval_;"
    line d "_Thread_local char fpp_envbuf_[256]; _Thread_local const char *fpp_envval_;"
    // THE ENVIRONMENT DOES NOT CHANGE UNDER A RUNNING PROGRAM, and getenv is a
    // linear scan of it. The compiler's own debug flags are read inside hot
    // lowering paths: natively that was 5% of a self-compile (on .NET the
    // same reads are a cached dictionary and cost nothing measurable). So
    // each name's answer is remembered — a small table, by content.
    line b "struct fpp_envc_ { char name[64]; const char *val; int used; };"
    line b "extern struct fpp_envc_ fpp_envcache_[256]; extern pthread_mutex_t fpp_envmu_;"
    line d "struct fpp_envc_ fpp_envcache_[256]; pthread_mutex_t fpp_envmu_ = PTHREAD_MUTEX_INITIALIZER;"
    line b "static const char *fpp_getenv_cached_(const char *nm, size_t n){"
    line b "    uint32_t h = 2166136261u; size_t i; const char *v;"
    line b "    if (n >= 63) return getenv(nm);"
    line b "    for (i = 0; i < n; i++) h = (h ^ (unsigned char)nm[i]) * 16777619u;"
    line b "    pthread_mutex_lock(&fpp_envmu_);"
    line b "    for (i = 0; i < 256; i++) {"
    line b "        struct fpp_envc_ *e = &fpp_envcache_[(h + i) & 255];"
    line b "        if (!e->used) { e->used = 1; memcpy(e->name, nm, n + 1); e->val = getenv(nm); v = e->val;"
    line b "                        pthread_mutex_unlock(&fpp_envmu_); return v; }"
    line b "        if (strcmp(e->name, nm) == 0) { v = e->val; pthread_mutex_unlock(&fpp_envmu_); return v; } }"
    line b "    pthread_mutex_unlock(&fpp_envmu_);"
    line b "    return getenv(nm); }"
    line b "static uintptr_t fpp_fpenvget(uintptr_t p, uintptr_t n){"
    line b "    uintptr_t i; const uint16_t *src = (const uint16_t *)p;"
    line b "    if (n >= sizeof fpp_envbuf_) return (uintptr_t)-1;"
    line b "    for (i = 0; i < n; i++) fpp_envbuf_[i] = (char)(src[i] & 0xFF);"
    line b "    fpp_envbuf_[n] = 0; fpp_envval_ = fpp_getenv_cached_(fpp_envbuf_, (size_t)n);"
    line b "    if (!fpp_envval_) return (uintptr_t)-1;"
    line b "    return (uintptr_t)strlen(fpp_envval_);"
    line b "}"
    line b "static uintptr_t fpp_fpenvbyte(uintptr_t i){ return fpp_envval_ ? (uintptr_t)(unsigned char)fpp_envval_[i] : 0; }"
    line b "static uintptr_t fpp_spop(void) {"
    line b "    g_sp -= sizeof(uintptr_t);"
    line b "    uintptr_t *a = (uintptr_t *)(g_roots + g_sp);"
    line b "    uintptr_t r = *a; *a = 0; return r;"
    line b "}"
    line b ""
    // EVERY global the lowered code names, not just the user-level ones.
    // `MGlobals` holds the module's own bindings; the backend also uses
    // internal globals the wasm module declares separately ($roots, $sp, the
    // descriptor pool, the allocation cache). Walking the IR finds both, and
    // cannot fall behind a new one.
    let globals = dictNew<string, bool> ()
    for g in md.MGlobals do dictSet globals g true
    // AN INITIALISER'S TARGET IS A GLOBAL TOO, under the IR's `$g<hash>` name
    // like everything in `MGlobals`; one missing from both is an undeclared
    // identifier and the module does not compile.
    for (nm, st2) in md.MInitStore do
        dictSet globals nm true
        // a struct global's LEAVES are globals too, and one the program only
        // ever writes is named by no expression the IR walk can see
        match st2 with
        | MSLeaves ls -> for (g2, sl, _, _) in ls do (if sl.IsNone then dictSet globals g2 true)
        | MSSlot _ -> ()
    // the backend's OWN globals. Walking the IR finds the ones lowered code
    // names, but these are set up by the startup and read by hand-written
    // helpers, so nothing in the captured tree mentions them.
    for g in [ "$sbuf"; "$ti"; "$tiidx"; "$tiend"; "$ahp"; "$alim"; "$atbl"; "$unord"
               "$cbfree"; "$cbnext" ] do
        dictSet globals g true
    let rec ge (e : LExpr) : unit =
        match e with
        | LGetGlobal g -> dictSet globals g true
        | LLoad (_, a, _) | LAlloc a -> ge a
        | LPrim (_, xs) | LCall (_, xs) | LTailCall (_, xs) -> List.iter ge xs
        | LCallIndirect (_, f, xs) | LCallIdx (_, f, xs) -> ge f; List.iter ge xs
        | LDo (ss, v) -> List.iter gs ss; ge v
        | _ -> ()
    and gs (st : LStmt) : unit =
        match st with
        | LSetGlobal (g, e) -> dictSet globals g true; ge e
        | LStore (_, a, _, v) -> ge a; ge v
        | LSet (_, e) | LSetMany (_, e) | LEval e | LBreakIf (_, e) | LThrow e | LReturn e -> ge e
        | LCallVoidS (_, xs) -> List.iter ge xs
        | LMemFill (a, v, n) -> ge a; ge v; ge n
        | LIf (c, t, f) -> ge c; List.iter gs t; List.iter gs f
        | LWhile (c, bd) -> ge c; List.iter gs bd
        | LBlock (_, bd) -> List.iter gs bd
        | LTryStmt (bd, _, _, h) -> ge bd; List.iter gs h
        | _ -> ()
    for f in md.MFuncs do List.iter gs f.LBody
    // `$roots` and `$sp` are the shadow stack declared above, under their own
    // names so the helpers can use them; the rest start zeroed and are set at
    // startup where they mean something.
    // A GLOBAL HAS A TYPE. Its initialiser's RESULT type is that type — a
    // `float` module binding is a `double` slot, and declaring it `uintptr_t`
    // CONVERTS the value on the way in instead of holding it, which is how a
    // parsed float came back as an integer.
    let gTy = globalTys
    let initRes = dictNew<string, LTy> ()
    for f in md.MFuncs do dictSet initRes f.LName f.LResult
    for (nm, store) in md.MInitStore do
        match store with
        | MSSlot None -> (match dictTryFind initRes nm with
                          | Some t when t <> W -> dictSet gTy nm t
                          | _ -> ())
        | MSSlot (Some _) -> ()
        // a struct global's leaves carry their own widths
        | MSLeaves ls -> for (g2, sl, _, t) in ls do (if sl.IsNone && t <> W then dictSet gTy g2 t)
    for g, _ in dictPairs globals do
        if g <> "$roots" && g <> "$sp" && (dictTryFind globalSlots g).IsNone then
            let t = match dictTryFind gTy g with Some t -> t | None -> W
            // the allocation cache is PER THREAD: each mutator bumps its own
            // pointer, and a worker reading the main thread's would race it
            let tls = if g = "$ahp" || g = "$alim" then "_Thread_local " else ""
            line b ("extern " + tls + cTy t + " g_" + cident g + ";")
            line d (tls + cTy t + " g_" + cident g + ";")
    line b ("#define g_" + cident "$roots" + " g_roots")
    line b ("#define g_" + cident "$sp" + " g_sp")
    line b ""
    // forward declarations: C needs every callee visible before its use, and
    // the module is mutually recursive
    for f in md.MFuncs do
        let ps = f.LParams |> List.map (fun r -> cTy r.RTy)
        line b (cTy f.LResult + " " + cname f.LName + "("
                + (if List.isEmpty ps then "void" else String.concat ", " ps) + ");")
    // The trio's PROTOTYPES go here rather than with its bodies: a vtable row
    // names `$reqv101` and friends, so the code table below refers to them.
    line b "static intptr_t fpp_wcmpv(uintptr_t, uintptr_t);"
    line b "static intptr_t fpp_weqv(uintptr_t, uintptr_t);"
    line b "static intptr_t fpp_whashv(uintptr_t);"
    line b "static uintptr_t fpp_wrhash_(uintptr_t, uintptr_t);"
    line b ""
    // the closure code table — what `LCallIdx` indexes
    if not (List.isEmpty md.MFnTable) then
        line b ("extern void *FPP_FNTAB[" + string (List.length md.MFnTable) + "];")
        line b ""
        line d ("void *FPP_FNTAB[" + string (List.length md.MFnTable) + "] = {")
        d.Indent <- 1
        for n in md.MFnTable do line d ("(void *)" + cname n + ",")
        d.Indent <- 0
        line d "};"
        line d ""
    // THE NATIVE EXTERNS: monitors, the heap-edge count, and the worker pool.
    // The runtime owns all three; what this layer owes is the MUTATOR side of
    // a thread. `$roots` is one shared table (globals, constants, callback
    // slots), so a worker cannot push onto it — each gets a stack of its own,
    // registered as a static root range, and its `$sp` is the OFFSET from
    // `$roots` that lands there (unsigned wraparound makes the arithmetic
    // exact whichever side of the table the calloc landed). The stacks are
    // registered from the DISPATCHING thread, once, before any worker runs:
    // `fpprt_add_static_roots` grows an unlocked table.
    //
    // The pool is not reentrant — it has one job slot — so a dispatch made
    // from inside a kernel runs its range inline on the calling thread, and
    // so does every dispatch under a collector that cannot stop a second
    // mutator (semi). That is still the same program: the prelude's own
    // sequential schedule.
    line b "static uintptr_t fpp_clow_monenter_(uintptr_t o){ fpp_monitor_enter((V)o); return 0; }"
    line b "static uintptr_t fpp_clow_monexit_(uintptr_t o){ fpp_monitor_exit((V)o); return 0; }"
    line b "static uintptr_t fpp_clow_montry_(uintptr_t o){ return (uintptr_t)(fpp_monitor_try_enter((V)o) != 0); }"
    line b "static uintptr_t fpp_clow_monis_(uintptr_t o){ return (uintptr_t)(fpp_monitor_is_entered((V)o) != 0); }"
    line b "static uintptr_t fpp_clow_heaprefs_(uintptr_t o){ return (uintptr_t)fpprt_heap_refs_upto2((fpprt_ref)o); }"
    line b "static uintptr_t fpp_clow_monons_(void){ struct timespec ts; clock_gettime(CLOCK_MONOTONIC, &ts);"
    line b "    return (uintptr_t)((uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec); }"
    line b "#define FPP_WSTK_SLOTS 262144"
    line b "extern int fpp_inpar_;"
    line d "int fpp_inpar_;"
    line b "static void fpp_workers_ready_(void){"
    line b "    if (__atomic_load_n(&fpp_wstk_n_, __ATOMIC_ACQUIRE)) return;"
    line b "    { int n = fpp_pool_size() + 1, i; fpprt_ref **a = calloc((size_t)n, sizeof *a);"
    line b "      if (!a) abort();"
    line b "      for (i = 0; i < n; i++) {"
    line b "          a[i] = calloc(FPP_WSTK_SLOTS, sizeof(fpprt_ref)); if (!a[i]) abort();"
    line b "          fpprt_add_static_roots(a[i], FPP_WSTK_SLOTS); }"
    line b "      fpp_wstk_ = a; __atomic_store_n(&fpp_wstk_n_, n, __ATOMIC_RELEASE); } }"
    line b "static void fpp_thread_enter_(void){"
    line b "    if (fpp_tready_) return;"
    line b "    { int k = __atomic_fetch_add(&fpp_wstk_next_, 1, __ATOMIC_ACQ_REL); fpprt_ref *s;"
    line b "      if (k >= __atomic_load_n(&fpp_wstk_n_, __ATOMIC_ACQUIRE)) { fputs(\"fpp: out of worker stacks\\n\", stderr); abort(); }"
    line b "      s = fpp_wstk_[k];"
    // this thread's OWN allocation cache: the worker's mutator was attached
    // by the pool, so its bump pointer and limit exist by now
    line b ("      g_" + cident "$ahp" + " = (uintptr_t)fpprt_inline_hp_addr();")
    line b ("      g_" + cident "$alim" + " = (uintptr_t)fpprt_inline_limit_addr();")
    line b "      g_sp = (uintptr_t)(s + 1) - g_roots;"
    line b "      fpp_stk_end_ = (uintptr_t)(s + FPP_WSTK_SLOTS);"
    line b "      fpp_tready_ = 1; } }"
    if List.isEmpty md.MFnTable then
        line b "static uintptr_t fpp_clocall1_(uintptr_t clo, uintptr_t a){ (void)clo; (void)a; abort(); }"
    else
        line b "static uintptr_t fpp_clocall1_(uintptr_t clo, uintptr_t a){"
        line b "    return ((uintptr_t (*)(uintptr_t, uintptr_t))FPP_FNTAB[*(uintptr_t *)(clo + 2*sizeof(uintptr_t))])(clo, a); }"
    // the closure rides a slot on the DISPATCHER's stack, and every kernel
    // re-reads it per call: a collection during the dispatch moves it
    line b "static void fpp_pfor_kernel_(void *env, int lo, int hi){"
    line b "    int i; fpp_thread_enter_();"
    line b "    for (i = lo; i < hi; i++) { fpp_clocall1_(*(uintptr_t *)env, (uintptr_t)(intptr_t)i); FPPRT_POLL(); } }"
    line b "static uintptr_t fpp_pfor_(uintptr_t n, uintptr_t chunk, uintptr_t clo){"
    line b "    int nn = (int)(intptr_t)n, ch = (int)(intptr_t)chunk; uintptr_t slot;"
    line b "    if (nn <= 0) return 0;"
    line b "    slot = g_roots + g_sp; *(uintptr_t *)slot = clo; g_sp += sizeof(uintptr_t);"
    line b "    if (!fpprt_threads_ok() || __atomic_exchange_n(&fpp_inpar_, 1, __ATOMIC_ACQ_REL)) {"
    line b "        fpp_pfor_kernel_((void *)slot, 0, nn);"
    line b "    } else {"
    line b "        fpp_workers_ready_();"
    line b "        if (ch <= 0) ch = nn / (fpp_pool_size() * 8) + 1;"
    line b "        fpp_pool_dispatch(nn, ch, fpp_pfor_kernel_, (void *)slot);"
    line b "        __atomic_store_n(&fpp_inpar_, 0, __ATOMIC_RELEASE); }"
    line b "    g_sp -= sizeof(uintptr_t); *(uintptr_t *)slot = 0; return 0; }"
    // a phased kernel is curried: applying it to the phase builds a closure,
    // which is rooted on THIS thread's stack while the chunk runs
    line b "static void fpp_pphased_kernel_(void *env, int phase, int lo, int hi){"
    line b "    int i; uintptr_t s;"
    line b "    fpp_thread_enter_();"
    line b "    s = g_roots + g_sp; g_sp += sizeof(uintptr_t);"
    line b "    *(uintptr_t *)s = fpp_clocall1_(*(uintptr_t *)env, (uintptr_t)(intptr_t)phase);"
    line b "    for (i = lo; i < hi; i++) { fpp_clocall1_(*(uintptr_t *)s, (uintptr_t)(intptr_t)i); FPPRT_POLL(); }"
    line b "    g_sp -= sizeof(uintptr_t); *(uintptr_t *)s = 0; }"
    line b "static uintptr_t fpp_pphased_(uintptr_t n, uintptr_t chunk, uintptr_t groups, uintptr_t phases, uintptr_t clo){"
    line b "    int nn = (int)(intptr_t)n, np = (int)(intptr_t)phases, p; uintptr_t slot;"
    line b "    if (nn <= 0 || np <= 0) return 0;"
    line b "    slot = g_roots + g_sp; *(uintptr_t *)slot = clo; g_sp += sizeof(uintptr_t);"
    line b "    if (!fpprt_threads_ok() || __atomic_exchange_n(&fpp_inpar_, 1, __ATOMIC_ACQ_REL)) {"
    line b "        for (p = 0; p < np; p++) fpp_pphased_kernel_((void *)slot, p, 0, nn);"
    line b "    } else {"
    line b "        fpp_workers_ready_();"
    line b "        fpp_pool_dispatch_phased(nn, (int)(intptr_t)chunk, (int)(intptr_t)groups, np, fpp_pphased_kernel_, (void *)slot);"
    line b "        __atomic_store_n(&fpp_inpar_, 0, __ATOMIC_RELEASE); }"
    line b "    g_sp -= sizeof(uintptr_t); *(uintptr_t *)slot = 0; return 0; }"
    line b ""
    // THE STRUCTURAL TRIO. `$eqv`/`$cmpv`/`$hashv` are HAND-EMITTED by the wasm
    // backend, not runtime routines, so this emitter owes its own — and the
    // runtime's `fpp_eqv` beside it is NOT a substitute: it belongs to the old
    // C backend, whose scalars are TAGGED and whose tables (`fpp_tclass_`,
    // `fpp_tfields_`) nothing here fills. Routed there, a record compared
    // unequal to itself with nothing reported.
    //
    // These read exactly what the wasm versions read: the tid -> shape-info
    // table (low 10 bits a word count, the rest a ref bitmask, 0x3FF the array
    // sentinel), the cid-equivalence table, and each type's descriptor for its
    // vtable row and its inline field run. Same tables, same order of tests.
    emitTrio b md
    // startup: types first (nothing may allocate before its shape exists),
    // then the string constants, then the module initialisers
    let hdrBuf = b
    let s2 = { Out = vecNew (); Indent = 0; Tmp = 0; Labels = []; LabelSeq = 0 }
    let b = s2
    line b "static void fpp_register_types(void) {"
    b.Indent <- 1
    for (tid, size, kind, start, offs) in md.MTids do
        if List.isEmpty offs then
            line b ("fpprt_register_type(" + string tid + ", (struct fpprt_type){ "
                    + string size + ", " + string kind + ", " + string start + ", 0, 0 });")
        else
            let nm = "ro_" + string tid
            line b ("static const uint32_t " + nm + "[] = { "
                    + String.concat ", " (List.map (fun o -> string o) offs) + " };")
            line b ("fpprt_register_type(" + string tid + ", (struct fpprt_type){ "
                    + string size + ", " + string kind + ", " + string start + ", "
                    + nm + ", 0 });")
    b.Indent <- 0
    line b "}"
    line b ""
    line b "static void fpp_build_consts(void) {"
    b.Indent <- 1
    line b "uintptr_t t;"
    // THE STARTUP INT ARRAYS, before the constants: the structural trio reads
    // the shape-info table, and building a string constant already hashes.
    for (slot, vals) in md.MIntArrays do
        let n = List.length vals
        if n > 0 then
            line b ("t = (uintptr_t)fpprt_alloc_array(" + string md.MIntTid + ", " + string n + ");")
            vals |> List.iteri (fun i v ->
                if v <> 0 then
                    line b ("*(uint32_t *)(t + " + string (2 * md.MWord + 4 * i) + ") = "
                            + string v + "u;"))
            line b ("FPP_ROOTS[" + string slot + "] = (fpprt_ref)t;")
    for (slot, bytes) in md.MStrConsts do
        let nunits = bytes.Length / 2
        line b ("t = (uintptr_t)fpprt_alloc_array(" + string md.MStrTid + ", " + string nunits + ");")
        for j in 0 .. nunits - 1 do
            let u = (int bytes.[2 * j]) ||| ((int bytes.[2 * j + 1]) <<< 8)
            // the payload starts after the header AND the length — two WORDS,
            // which is 16 bytes at word 8, not the 8 a 32-bit target sees
            line b ("*(uint16_t *)(t + " + string (2 * md.MWord + 2 * j) + ") = " + string u + ";")
        line b ("FPP_ROOTS[" + string slot + "] = (fpprt_ref)t;")
    // CAPTURE-FREE CLOSURE SINGLETONS, startup data exactly as the constants
    // are: `[kind=2][code index]` after the header, into the closure's own
    // root slot. Nothing in a function BODY builds these — the body only reads
    // the slot — so leaving them out is a null closure that is called through.
    for (slot, tid, codeIdx) in md.MCloData do
        line b ("t = (uintptr_t)fpprt_alloc(" + string tid + ");")
        line b ("*(uintptr_t *)(t + " + string md.MWord + ") = 2u;")
        line b ("*(uintptr_t *)(t + " + string (2 * md.MWord) + ") = " + string codeIdx + "u;")
        line b ("FPP_ROOTS[" + string slot + "] = (fpprt_ref)t;")
    b.Indent <- 0
    line b "}"
    line b ""
    // A BIG STACK, because this language RECURSES. Lowering descends per
    // expression node and a match compiles to nested blocks, so the compiler's
    // own sources bottom out ~24000 frames deep — the fsx harness runs
    // emission on a 512 MB thread and stage-1 gets `--max-wasm-stack` for
    // exactly this. A native binary has to arrange its own, rather than
    // depend on whatever `ulimit -s` happens to be: 8 MB is the usual default
    // and it is not enough.
    //
    // fpprt's mutator is per-thread, so the RUNTIME comes up on this thread
    // too — main only spawns and joins. If the thread cannot be created the
    // body still runs inline, which is the old behaviour rather than a
    // failure.
    line b "static void *fpp_main_(void *fpp_arg_) {"
    line b "  (void)fpp_arg_;"
    b.Indent <- 1
    line b "fpprt_init(0);"
    // the inline allocation cache: the lowered code reads the bump pointer
    // and limit THROUGH these addresses, so they have to be the runtime's own
    // — the same two imports the wasm startup binds.
    line b ("g_" + cident "$ahp" + " = (uintptr_t)fpprt_inline_hp_addr();")
    line b ("g_" + cident "$alim" + " = (uintptr_t)fpprt_inline_limit_addr();")
    line b ("g_" + cident "$atbl" + " = (uintptr_t)fpprt_inline_table();")
    line b "g_roots = (uintptr_t)FPP_ROOTS;"
    line b "g_sp = (uintptr_t)(FPP_ROOT_SLOTS_FIXED * sizeof(uintptr_t));"
    line b "fpp_stk_end_ = (uintptr_t)(FPP_ROOTS + FPP_ROOT_SLOTS);"
    line b "fpp_tready_ = 1;"
    line b "fpprt_add_static_roots(FPP_ROOTS, FPP_ROOT_SLOTS);"
    line b "fpp_register_types();"
    // the scan-mask cache covers every type registered at startup; a later
    // tid takes the slow path
    // FIXED SIZE: most cell types register AFTER startup (a list's tid is
    // chosen per element kind on first use), so sizing it to the startup
    // count sent nearly every lookup down the slow path
    line b "fpp_scanmask_ = calloc(65536, sizeof(uint64_t));"
    line b "__atomic_store_n(&fpp_scanmask_n_, fpp_scanmask_ ? 65536u : 0u, __ATOMIC_RELEASE);"
    // THE DESCRIPTOR POOL. Witnesses are POINTERS INTO IT, so it must exist,
    // and stay put, before any generic code runs — it is metadata, never
    // collected, and a witness address has to remain valid across every
    // collection. A word flagged as a pointer holds an INDEX into the pool
    // and becomes that slot's address here.
    // ONE WORD PER SLOT, not four bytes. A pool slot may hold an ADDRESS — a
    // witness points into the pool and a descriptor names its own field
    // descriptors — so a uint32_t slot truncates every one of them at word 8,
    // and the lowered readers index the pool by `word * TIW_x` regardless.
    let w = md.MWord
    line b ("g_" + cident "$ti" + " = (uintptr_t)calloc(" + string (List.length md.MTiData) + " + 64, " + string w + ");")
    line b ("g_" + cident "$tiend" + " = g_" + cident "$ti" + " + "
            + string (w * List.length md.MTiData) + ";")
    line b ("g_" + cident "$tiidx" + " = (uintptr_t)calloc(" + string (1 + (md.MTiIdx |> List.fold (fun a (t, _) -> if t > a then t else a) 0)) + ", " + string w + ");")
    // A TID WITH NO DESCRIPTOR STILL HAS TO ANSWER. A type test reads
    // `tiidx[tid]` and then the class id out of it, and an unmapped tid left
    // that entry null — on wasm the read lands in low linear memory and answers
    // a cid of 0, which is "matches nothing" and is the right answer by
    // accident; natively it dereferences null. Point every entry at a ZERO
    // descriptor past the end of the pool, so the same question gets the same
    // answer without the fault.
    line b ("{ uintptr_t z = g_" + cident "$ti" + " + " + string (w * List.length md.MTiData) + ", i;")
    line b ("  for (i = 0; i <= " + string (md.MTiIdx |> List.fold (fun a (t, _) -> if t > a then t else a) 0) + "u; i++)")
    line b ("    *(uintptr_t *)(g_" + cident "$tiidx" + " + " + string w + "*i) = z; }")
    b.Indent <- 1
    // A ZERO in a POINTER slot means ABSENT (`runOf` answers 0 for an empty
    // field run), not "the descriptor at pool index 0" — leave it zero.
    md.MTiData |> List.iteri (fun i (isPtr, v0) ->
        if v0 <> 0 then
            let v =
                if isPtr then "g_" + cident "$ti" + " + " + string (w * v0)
                else string v0 + "u"
            line b ("*(uintptr_t *)(g_" + cident "$ti" + " + " + string (w * i) + ") = (uintptr_t)("
                    + v + ");"))
    // ...but in the TID table a zero index means NO DESCRIPTOR, not the one at
    // index 0 — the wasm startup skips those and so must this.
    for (tid, ix) in md.MTiIdx do
        if ix <> 0 then
            line b ("*(uintptr_t *)(g_" + cident "$tiidx" + " + " + string (w * tid)
                    + ") = (uintptr_t)(g_" + cident "$ti" + " + " + string (w * ix) + ");")
    b.Indent <- 1
    // the scratch buffer print and format staging use, in root slot 0 with
    // `$sbuf` pointing past its header — the same thing the wasm startup does
    // before any constant is built
    line b ("{ uintptr_t sb = (uintptr_t)fpprt_alloc_array(" + string md.MByteTid + ", "
            + string md.MScratchBytes + ");")
    line b "  FPP_ROOTS[0] = (fpprt_ref)sb;"
    line b ("  g_" + cident "$sbuf" + " = sb + " + string (2 * md.MWord) + "; }")
    line b "fpp_build_consts();"
    // AN INITIALISER'S RESULT HAS TO BE STORED. The wasm emitter does it from
    // a callback outside the body, so a backend that reads only the body sees
    // the value computed and dropped — which is why a record global was read
    // but never assigned, and every program that built one faulted on a null.
    for i in md.MInits do
        match md.MInitStore |> List.tryPick (fun (n, sl) -> if n = i then Some sl else None) with
        | Some (MSSlot (Some slot)) ->
            // the global holds a REFERENCE, so it lives in the traced root
            // table rather than in a C global
            line b ("FPP_ROOTS[" + string slot + "] = (fpprt_ref)" + cname i + "();")
        | Some (MSSlot None) -> line b ("g_" + cident i + " = " + cname i + "();")
        // A BY-VALUE STRUCT GLOBAL IS ONE GLOBAL PER LEAF. The capture lowers
        // its initialiser as a plain object — LowIR has no multi-value return
        // — so unpack that object into the leaves here, at their own widths.
        | Some (MSLeaves ls) ->
            line b ("{ uintptr_t o = " + cname i + "();")
            for (g2, sl, off, t) in ls do
                let rd = "(*(" + cTy t + " *)((char *)o + " + string off + "))"
                match sl with
                | Some slot -> line b ("  FPP_ROOTS[" + string slot + "] = (fpprt_ref)" + rd + ";")
                | None -> line b ("  g_" + cident g2 + " = " + rd + ";")
            line b "}"
        | None -> line b (cname i + "();")
    line b "return 0;"
    b.Indent <- 0
    line b "}"
    line b ""
    line b "int main(void) {"
    // EIGHT GIGABYTES OF VIRTUAL STACK, and FPP_STACK_MB to change it. Only
    // the pages actually touched are committed, so the reservation costs
    // nothing — and it has to be this large because the frames are: a
    // generated function at -O0 has one C local per LowIR register, hundreds
    // of them, so ~24000 frames of the compiler's own lowering wanted about a
    // gigabyte. -O1 coalesces them and needs far less.
    line b "    pthread_attr_t at; pthread_t th;"
    line b "    size_t sz = (size_t)8 << 30;"
    line b "    { const char *e = getenv(\"FPP_STACK_MB\");"
    line b "      if (e) { size_t m = (size_t)atol(e); if (m) sz = m << 20; } }"
    line b "    if (pthread_attr_init(&at) == 0"
    line b "        && pthread_attr_setstacksize(&at, sz) == 0"
    line b "        && pthread_create(&th, &at, fpp_main_, 0) == 0) {"
    line b "        pthread_join(th, 0);"
    line b "        return 0; }"
    line b "    fpp_main_(0);"
    line b "    return 0;"
    line b "}"
    line b ""
    vecToList hdrBuf.Out, vecToList d.Out, vecToList s2.Out,
    [ for f in md.MFuncs -> f, emitFunc f ]

/// One translation unit, for the gate and for small programs.
let emitModule (md : LModule) : string list =
    let hdr, defs, startup, bodies = emitModuleParts md
    hdr @ defs @ startup @ (bodies |> List.collect (fun (_, ls) -> ls @ [ "" ]))

/// The module SPLIT across `n` body units, as (file name, lines) pairs. The
/// header comes first; every `.c` includes it.
let emitModuleFiles (md : LModule) (n : int) : (string * string list) list =
    let hdr, defs, startup, bodies = emitModuleParts md
    let n = if n < 1 then 1 else n
    let total = List.length bodies
    let per = (total + n - 1) / n
    let inc = [ "#include \"fppmod.h\"" ; "" ]
    ("fppmod.h", [ "#ifndef FPPMOD_H"; "#define FPPMOD_H" ] @ hdr @ [ "#endif" ])
    :: ("fppmod_rt.c", inc @ defs @ startup)
    :: [ for k in 0 .. n - 1 do
           let slice =
               bodies |> List.mapi (fun i x -> i, x)
               |> List.filter (fun (i, _) -> i / per = k)
               |> List.map snd
           if not (List.isEmpty slice) then
               yield ("fppmod_" + string k + ".c",
                      inc @ (slice |> List.collect (fun (_, ls) -> ls @ [ "" ]))) ]
