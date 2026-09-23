/// LowIR -> C. PLAN-CBACK.md.
///
/// The SECOND emitter over the shared LowIR, beside the direct wasm one. It
/// does not lower anything: `Workspace.CaptureProgramLowIR` hands it the very
/// tree the gated wasm backend emits, so the two cannot disagree about what
/// the language means. A divergence between their outputs is an emitter bug.
///
/// This replaces the old `CEmit`, which consumed post-Link Core and re-derived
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

/// the signed view of the value word, for the signed word operations
let private sTy = "intptr_t"

let private regName (r : LReg) : string = "r" + string r.Id

/// The names this module actually EMITS. `cname` consults it first: a `$`
/// name that was captured is a function of ours (`$linit0` is an initialiser,
/// not a runtime helper), and only a name we did not emit can be a runtime
/// import. Guessing from the prefix instead mistook the initialisers for
/// helpers and emitted calls to symbols nothing defines.
let mutable private emittedNames : Dict<string, bool> = dictNew ()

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

/// A binary operator's C form, or None when the op needs a call or a cast.
/// Each LowIR op names its operand type, so there is no inference here — the
/// only decision is whether the operands need a signed or unsigned view.
let private binOp (op : LOp) : (string * string) option =
    // (C operator, operand cast: "" = none)
    match op with
    | AddW -> Some ("+", "") | SubW -> Some ("-", "") | MulW -> Some ("*", "")
    | AndW -> Some ("&", "") | OrW -> Some ("|", "")  | XorW -> Some ("^", "")
    | ShlW -> Some ("<<", "")
    | DivUW -> Some ("/", "") | RemUW -> Some ("%", "") | ShrUW -> Some (">>", "")
    | DivSW -> Some ("/", sTy) | RemSW -> Some ("%", sTy) | ShrSW -> Some (">>", sTy)
    | EqW -> Some ("==", "") | NeW -> Some ("!=", "")
    | LtUW -> Some ("<", "") | GtUW -> Some (">", "")
    | LeUW -> Some ("<=", "") | GeUW -> Some (">=", "")
    | LtSW -> Some ("<", sTy) | GtSW -> Some (">", sTy)
    | LeSW -> Some ("<=", sTy) | GeSW -> Some (">=", sTy)
    | AddL -> Some ("+", "") | SubL -> Some ("-", "") | MulL -> Some ("*", "")
    | AndL -> Some ("&", "") | OrL -> Some ("|", "")  | XorL -> Some ("^", "")
    | ShlL -> Some ("<<", "")
    | DivSL -> Some ("/", "") | RemSL -> Some ("%", "") | ShrSL -> Some (">>", "")
    | DivUL -> Some ("/", "uint64_t") | RemUL -> Some ("%", "uint64_t")
    | ShrUL -> Some (">>", "uint64_t")
    | EqL -> Some ("==", "") | NeL -> Some ("!=", "")
    | LtSL -> Some ("<", "") | GtSL -> Some (">", "")
    | LeSL -> Some ("<=", "") | GeSL -> Some (">=", "")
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
    if v >= 0 then string v + "u"
    else "(uintptr_t)" + string v

let rec private expr (b : CBuf) (e : LExpr) : string =
    match e with
    | LConstW v -> wordLit v
    | LConstL v -> string v + "LL"
    | LConstF v -> floatLit v
    | LGet r -> regName r
    | LGetGlobal g -> "g_" + cident g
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
    | LCallIndirect (tys, f, xs) ->
        "((" + fnPtrTy tys + ")(" + expr b f + "))("
        + String.concat ", " (List.map (expr b) xs) + ")"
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
    | "$cmpv" -> Some "fpp_cmpv"
    | "$eqv" -> Some "fpp_eqv"
    | "$hashv" -> Some "fpp_hashv"
    | "$prints" -> Some "fpp_prints"
    | "$eprints" -> Some "fpp_eprints"
    | "$str_cat" -> Some "fpp_str_concat"
    | "$str_cmp" -> Some "fpp_str_cmp"
    | "$str_of_int" -> Some "fpp_to_string"
    | "$str_of_char" -> Some "fpp_char_to_string"
    | "$lappend" -> Some "fpp_append"
    | "$fpalloc" -> Some "fpprt_alloc"
    | "$fpallocn" -> Some "fpprt_alloc_array"
    | "$fpcollect" -> Some "fpprt_collect"
    | "$fpallocated" -> Some "fpprt_allocated_bytes"
    // the shadow stack: defined in the emitted prologue, since with a flat
    // root array these are slot operations rather than runtime calls
    | "$spush" -> Some "fpp_spush"
    | "$spop" -> Some "fpp_spop"
    | "$isa" -> Some "fpp_isa"
    | "$showv" -> Some "fpp_showv"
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
    let isMangled (pfx : string) =
        f.StartsWith pfx && f.Length > pfx.Length
        && f.[pfx.Length] >= '0' && f.[pfx.Length] <= '9'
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
    | LSetGlobal (g, e) -> emitInto b ("g_" + cident g) e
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
        line b ("if (!setjmp(" + h + ".jb)) {")
        b.Indent <- b.Indent + 1
        emitInto b (regName res) body
        line b "fpp_try_pop();"
        b.Indent <- b.Indent - 1
        line b "} else {"
        b.Indent <- b.Indent + 1
        line b (regName exn + " = fpp_exn_;")
        for x in handler do stmt b x
        b.Indent <- b.Indent - 1
        line b "}"
        b.Indent <- b.Indent - 1
        line b "}"

and private labelOf (lbl : string) : string = "L_" + cident lbl

/// the innermost C label standing for a LowIR block name
and private curLabel (b : CBuf) (lbl : string) : string =
    match b.Labels |> List.tryPick (fun (n, c) -> if n = lbl then Some c else None) with
    | Some c -> c
    | None -> labelOf lbl

/// One function, as C. Registers are declared up front from their types —
/// LowIR's `LReg` is already a dense typed index, so there is no allocation
/// to do here (the wasm backend needs one, C does not).
let emitFunc (f : LFunc) : string list =
    let b = { Out = vecNew (); Indent = 0; Tmp = 0; Labels = []; LabelSeq = 0 }
    let ps =
        f.LParams
        |> List.map (fun r -> cTy r.RTy + " " + regName r)
    line b (cTy f.LResult + " " + cname f.LName + "("
            + (if List.isEmpty ps then "void" else String.concat ", " ps) + ") {")
    b.Indent <- 1
    let nparams = List.length f.LParams
    f.LRegs |> List.iteri (fun i t ->
        if i >= nparams then line b (cTy t + " " + regName { Id = i; RTy = t } + " = 0;"))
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
let emitModule (md : LModule) : string list =
    emittedNames <- dictNew ()
    for f in md.MFuncs do dictSet emittedNames f.LName true
    let b = { Out = vecNew (); Indent = 0; Tmp = 0; Labels = []; LabelSeq = 0 }
    line b "/* generated by F++ — LowIR -> C. PLAN-CBACK.md */"
    line b "#include <stdint.h>"
    line b "#include <string.h>"
    line b "#include \"fpprt.h\""
    line b "#include \"fpprt-lang.h\""
    line b ""
    // THE SHADOW STACK. One flat array registered once, exactly as the wasm
    // shim does — `$roots` is its ADDRESS and `$sp` a BYTE offset into it, so
    // the lowered code needs no adjustment at all. See PLAN-CBACK.md for why
    // this rather than fpprt's per-frame scheme.
    let slots = md.MRootSlots + 262144
    line b ("#define FPP_ROOT_SLOTS_FIXED " + string md.MRootSlots)
    line b ("#define FPP_ROOT_SLOTS " + string slots)
    line b "static fpprt_ref FPP_ROOTS[FPP_ROOT_SLOTS];"
    line b "static uintptr_t g_roots;"
    line b "static uintptr_t g_sp;"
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
    for g, _ in dictPairs globals do
        if g <> "$roots" && g <> "$sp" then
            line b ("static uintptr_t g_" + cident g + ";")
    line b ("#define g_" + cident "$roots" + " g_roots")
    line b ("#define g_" + cident "$sp" + " g_sp")
    line b ""
    // forward declarations: C needs every callee visible before its use, and
    // the module is mutually recursive
    for f in md.MFuncs do
        let ps = f.LParams |> List.map (fun r -> cTy r.RTy)
        line b (cTy f.LResult + " " + cname f.LName + "("
                + (if List.isEmpty ps then "void" else String.concat ", " ps) + ");")
    line b ""
    // the closure code table — what `LCallIdx` indexes
    if not (List.isEmpty md.MFnTable) then
        line b ("static void *FPP_FNTAB[" + string (List.length md.MFnTable) + "] = {")
        b.Indent <- 1
        for n in md.MFnTable do line b ("(void *)" + cname n + ",")
        b.Indent <- 0
        line b "};"
        line b ""
    // startup: types first (nothing may allocate before its shape exists),
    // then the string constants, then the module initialisers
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
    for (slot, bytes) in md.MStrConsts do
        let nunits = bytes.Length / 2
        line b ("t = (uintptr_t)fpprt_alloc_array(FPP_TID_STR, " + string nunits + ");")
        for j in 0 .. nunits - 1 do
            let u = (int bytes.[2 * j]) ||| ((int bytes.[2 * j + 1]) <<< 8)
            line b ("*(uint16_t *)(t + " + string (8 + 2 * j) + ") = " + string u + ";")
        line b ("FPP_ROOTS[" + string slot + "] = (fpprt_ref)t;")
    b.Indent <- 0
    line b "}"
    line b ""
    line b "int main(void) {"
    b.Indent <- 1
    line b "fpprt_init(0);"
    line b "g_roots = (uintptr_t)FPP_ROOTS;"
    line b "g_sp = (uintptr_t)(FPP_ROOT_SLOTS_FIXED * sizeof(uintptr_t));"
    line b "fpprt_add_static_roots(FPP_ROOTS, FPP_ROOT_SLOTS);"
    line b "fpp_register_types();"
    line b "fpp_build_consts();"
    for i in md.MInits do line b (cname i + "();")
    line b "return 0;"
    b.Indent <- 0
    line b "}"
    line b ""
    for f in md.MFuncs do
        for l in emitFunc f do vecAdd b.Out l
        vecAdd b.Out ""
    vecToList b.Out
