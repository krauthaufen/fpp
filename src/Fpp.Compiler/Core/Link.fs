module Fpp.Core.Link

open Fpp
open Fpp.Prelude
open Fpp.Analysis
open Fpp.Analysis.Types
open Fpp.Core.Ir

// ---- tier-1 monomorphization ---------------------------------------------
// One stamped copy per distinct STRUCT instantiation; ONE shared body for
// all reference-type instantiations (__Canon). Unclassifiable instantiations
// are errors, never a silent uniform fallback.

type Classification =
    | Stamp of string list      // struct instantiation -> specialize
    | Canon                     // all-reference instantiation -> share
    | Unclassifiable of string  // compile error

/// `isStructName` decides which type names are value types needing layout.
/// int-stamping toggle: a narrow int rides a stamped clone UNBOXED and RAW.
/// The backend reads this (WasmLin.intStamped) to give a stamped-int container
/// slot a precise scan map (raw excluded) — with it off, a narrow int stays a
/// tagged word and the tagged fallback is correct, so the two never disagree.
let intStampNarrow = true

/// WHERE A SCALAR CAN STILL RIDE UNSPECIALISED CODE, counted. A `#id`
/// instantiation is generic code calling generic code at its OWN type
/// variable: nothing there names the type, so the slot is a uniform word and a
/// scalar in it must be tagged. The other Canon case — a concrete REFERENCE
/// argument — shares one body on purpose and never carries a scalar.
/// how many type ARGUMENTS were stamped as `$ref` because they were still
/// symbolic — each one an assertion that a value is a pointer, made without
/// knowing what the value is
let mutable refStampCount = 0
let mutable classifyCanonVar = 0
let mutable classifyCanonRef = 0
let mutable classifyStamp = 0

let classify (stampScalars : bool) (isStructName : string -> bool) (inst : string list) : Classification =
    // "#id" = instantiated at the enclosing binding's type variable. In the
    // UNSTAMPED generic body that is exactly the canonical (uniform) case;
    // inside a stamped clone these have already been substituted away.
    // A struct instantiation always stamps a specialised clone. With
    // `stampScalars` (the wasm-linear target, whose backend unboxes concrete
    // scalars) a boxed scalar ALSO stamps, so a generic carries it unboxed
    // instead of via a heap box: float/double/int64/uint64 don't fit a tagged
    // word, and float32/single ride an f64 box.
    //
    // `int` stamps too (intStampNarrow): a narrow int rides its clones as a
    // RAW word — unboxed, untagged. Four mechanisms keep that sound, each of
    // which was a real failure before it existed:
    //  * globally-unique alphaRename offsets — the old hash-derived delta
    //    collided (birthday paradox at 1M buckets) and aliased two clones'
    //    locals in the flat VarId-keyed tables;
    //  * disjoint synthetic-offset ZONES (stamps 800M, desugar 500M, `this`
    //    +200M) — stamps used to land on CE-synthesized declarations;
    //  * precise/conservative GC split — FK_STRUCT gets exact scan maps
    //    (DFieldSubst substitutes a stamped sub's field types), while the
    //    uniform-word forms (FK_TAGGED, ref arrays, RANGE roots) are traced
    //    CONSERVATIVELY under mmc (validated + pinned, raw ints skipped),
    //    which costs compaction (nofl ambiguous-edges mode);
    //  * a cid -> canonical-cid table for $eqv/$cmpv — a canonical-built
    //    HashLeaf and a stamped HashLeaf$int$int with equal contents must
    //    compare equal, and cids differ per stamp.
    // A SCALAR THAT DOES NOT RIDE A PLAIN INTEGER WORD has to be stamped, or
    // it is boxed at every generic use: the 64-bit widths, and f32, which
    // needs its own register class. A half float has no inline storage form,
    // so it is already a uniform word and gains nothing. Read off the
    // primitive table rather than listed — the same table inference and the
    // backend read.
    let boxedScalar (t : string) =
        stampScalars
        && ((match TypeInfo.primitiveOf t with
             | Some sd -> sd.Bytes = 8 || (sd.Float && sd.Stored)
             | None -> false)
            || (intStampNarrow && (t = "int")))
    if inst |> List.exists (fun t -> t = "" || t.StartsWith "#") then
        (classifyCanonVar <- classifyCanonVar + 1; Canon)
    elif inst |> List.exists (fun t -> isStructName t || boxedScalar t) then
        (classifyStamp <- classifyStamp + 1; Stamp inst)
    else (classifyCanonRef <- classifyCanonRef + 1; Canon)

/// substitute a symbolic element/type name ("#id") with the concrete one
/// An arithmetic prim carries the operand TYPE when it is not one of the
/// primitives the backend spells with a suffix letter — either a type
/// variable of the enclosing binding (`+@#7`) or a named type. Stamping
/// substitutes the variable; this then turns the name back into the letter
/// the emitter understands.
let private opTypeName (op : string) : string option =
    let i = op.IndexOf "@"
    if i < 0 then None else Some (op.Substring (i + 1))

let private withOpType (op : string) (name : string) : string =
    let i = op.IndexOf "@"
    let baseOp = if i < 0 then op else op.Substring (0, i)
    match name with
    | "float" -> baseOp + "f"
    | "float32" -> baseOp + "s"
    | "float16" -> baseOp + "h"
    | "int64" -> baseOp + "l"
    | "uint32" -> baseOp + "w"
    | "uint64" -> baseOp + "v"
    | "string" -> baseOp + "t"
    // byte and sbyte are int-SHAPED: the value is already masked (or sign
    // extended) into an i32, so every operator on them is the integer one.
    // Leaving them out sent `<@byte` looking for an instance member — and
    // found the generated `compare`, whose own body is that comparison.
    // int16 and uint16 are int-SHAPED like byte and sbyte: the value is
    // already masked (or sign extended) into an i32, so every operator on
    // them is the integer one
    | "int" | "char" | "bool" | "byte" | "sbyte" | "int16" | "uint16" ->
        // int-shaped EQUALITY stays typed (i32.eq beats structural $equal);
        // arithmetic on ints is already the bare default
        if baseOp = "=" || baseOp = "<>" then baseOp + "i" else baseOp
    // a type whose instance has a body: still unresolved here, and emission
    // reports it rather than silently running the integer path
    | other -> baseOp + "@" + other

/// Key for one instance member: the class, the member, and the head types.
let instanceKey (cls : string) (memberName : string) (heads : string list) : string =
    cls + "|" + memberName + "|" + String.concat "@" heads

/// A type variable can sit ANYWHERE in an instantiated name, not just be the
/// whole of it: `StructTuple2$<bool.SetNode$<#42>>` is the struct a generic
/// body builds, and a clone that only replaced whole-name variables would
/// keep the `#42` and name a record that is never declared.
/// the type variables an instantiation name MENTIONS ("list$<#42>" -> ["#42"])
let private varsIn (t : string) : string list =
    let acc = vecNew<string> ()
    let mutable i = 0
    while i < t.Length do
        if t.[i] = '#' then
            let start = i
            let mutable j = i + 1
            while j < t.Length && t.[j] >= '0' && t.[j] <= '9' do j <- j + 1
            if j > start + 1 then vecAdd acc (t.Substring (start, j - start))
            i <- j
        else i <- i + 1
    vecToList acc

let private substName (subst : Dict<string, string>) (n : string) =
    if not (n.Contains "#") then n
    else
        let out = vecNew<string> ()
        let mutable i = 0
        while i < n.Length do
            if n.[i] = '#' then
                let start = i
                i <- i + 1
                while i < n.Length && isDigit n.[i] do i <- i + 1
                let var = n.Substring (start, i - start)
                vecAdd out (match dictTryFind subst var with Some c -> c | None -> var)
            else
                vecAdd out (substr n i 1)
                i <- i + 1
        String.concat "" (vecToList out)

/// Split an instantiation name into its constructor and arguments:
/// `list$<int>` is "list" with ["int"], and `Map$<int.list$<int>>` is "Map"
/// with ["int"; "list$<int>"]. Nesting is bracketed, so the split counts
/// depth rather than taking the first separator.
let splitInstName (n : string) : string * string list =
    let i = n.IndexOf "$<"
    if i <= 0 || not (n.EndsWith ">") then n, []
    else
        let head = n.Substring (0, i)
        let inner = n.Substring (i + 2, strLen n - i - 3)
        let args = vecNew<string> ()
        let piece = vecNew<string> ()
        let mutable depth = 0
        let mutable k = 0
        while k < strLen inner do
            let ch = substr inner k 1
            if ch = "<" then depth <- depth + 1
            elif ch = ">" then depth <- depth - 1
            if ch = "." && depth = 0 then
                vecAdd args (String.concat "" (vecToList piece))
                vecClear piece
            else vecAdd piece ch
            k <- k + 1
        if vecLen piece > 0 then vecAdd args (String.concat "" (vecToList piece))
        head, vecToList args

/// Does an instance head PATTERN accept this concrete instantiation name?
/// A `#n` stands for one of the instance's own variables and accepts
/// anything, so `list$<#28>` accepts `list$<int>`.
let rec nameMatches (pat : string) (name : string) : bool =
    if pat.StartsWith "#" then true
    else
        let ph, pa = splitInstName pat
        let nh, na = splitInstName name
        ph = nh && pa.Length = na.Length && List.forall2 nameMatches pa na

/// How general a head pattern is: the number of variables it leaves open.
/// Fewer is more specific, which is how the overlapping instance wins.
let rec nameHoles (pat : string) : int =
    if pat.StartsWith "#" then 1
    else splitInstName pat |> snd |> List.sumBy nameHoles

let private mangleInst (name : string) (inst : string list) =
    name + "$" + String.concat "$" inst

/// Substitute the quantified vars of a scheme with concrete named types.
let private substScheme (inst : string list) (sch : Scheme) : Scheme =
    if List.isEmpty sch.Quantified || sch.Quantified.Length <> inst.Length then sch
    else
        let m = dictNew<int, Type> ()
        List.zip sch.Quantified inst |> List.iter (fun (v, n) -> dictSet m (prunedId v) (TCon (n, [])))
        let rec go (t : Type) : Type =
            match prune t with
            | TVar v -> (match dictTryFind m v.Id with Some c -> c | None -> TVar v)
            | TCon (n, args) -> TCon (n, List.map go args)
            | TFun (a, b) -> TFun (go a, go b)
            | TTuple ts -> TTuple (List.map go ts)
            | TApp (h, args) -> TApp (go h, List.map go args)
        { Quantified = []; Constraints = []; Body = go sch.Body }

/// Specialize the BINDER SCHEMES inside a stamped body.
///
/// `substScheme` above fixes the clone's SIGNATURE; the body was left alone,
/// so a clone stamped at `int` still bound `'a` locals — and a `'a` local
/// rides the UNIFORM representation, which is the only reason a concrete
/// program boxes anything. A census over a small program found 113 of 233
/// top-level functions still binding a type variable after monomorphization.
///
/// The substitution is the decl's own quantified variables against the
/// instantiation, applied to every binder the body introduces: lambda
/// parameters, `let`s, and pattern binders.
let private substBinderTypes (inst : string list) (declSch : Scheme) (over : (string * string) list) (e : Expr) : Expr =
    // ONLY scalar instantiations. Specializing a binder to a REFERENCE type
    // changes no representation — both ride the uniform word — while it does
    // perturb how a typeclass witness is chosen, which cost four adaptive-suite
    // tests (typeclass materialization, derived instances, generic contexts).
    // A SCALAR is the case that matters: that binder stops being a boxed word
    // and becomes a raw register.
    let scalarNames =
        [ "int"; "float"; "float32"; "float16"; "int64"; "uint32"; "uint64"
          "int16"; "uint16"; "byte"; "sbyte"; "bool"; "char"; "nativeint" ]
    let m = dictNew<int, Type> ()
    (if not (List.isEmpty declSch.Quantified) && declSch.Quantified.Length = inst.Length then
        List.zip declSch.Quantified inst
        |> List.iter (fun (v, n) ->
            if List.contains n scalarNames then dictSet m (prunedId v) (TCon (n, []))))
    (for (k, nm) in over do
        if k.Length > 1 && k.[0] = '#' && List.contains nm scalarNames then
            dictSet m (int (k.Substring 1)) (TCon (nm, [])))
    if dictPairs m |> List.isEmpty then e else
    let rec go (t : Type) : Type =
        match prune t with
        | TVar v -> (match dictTryFind m v.Id with Some c -> c | None -> TVar v)
        | TCon (n, args) -> TCon (n, List.map go args)
        | TFun (a, b) -> TFun (go a, go b)
        | TTuple ts -> TTuple (List.map go ts)
        | TApp (h, args) -> TApp (go h, List.map go args)
    // a binder's own quantified vars SHADOW the decl's: leave those alone
    let goSch (sc : Scheme) =
        if List.isEmpty sc.Quantified then { sc with Body = go sc.Body } else sc
    let rec goPat (p : Pat) =
        match p with
        | PVar (v, sc) -> PVar (v, goSch sc)
        | PAs (inner, v, sc) -> PAs (goPat inner, v, goSch sc)
        | PCtor (n, sc, ps) -> PCtor (n, sc, List.map goPat ps)
        | PTuple ps -> PTuple (List.map goPat ps)
        | PListLit ps -> PListLit (List.map goPat ps)
        | PArrLit (k, ps) -> PArrLit (k, List.map goPat ps)
        | PAnd (a, b) -> PAnd (goPat a, goPat b)
        | POr ps -> POr (List.map goPat ps)
        | PCons (h, t) -> PCons (goPat h, goPat t)
        | other -> other
    let rec walk (x : Expr) : Expr =
        let x2 =
            match x with
            | ELam (ps, b) -> ELam (ps |> List.map (fun (v, sc) -> v, goSch sc), walk b)
            | ELet (rc, v, sc, rhs, b) -> ELet (rc, v, goSch sc, walk rhs, walk b)
            | EMatch (sx, cs) -> EMatch (walk sx, cs |> List.map (fun (p, g, b) -> goPat p, Option.map walk g, walk b))
            | ETry (b, cs) -> ETry (walk b, cs |> List.map (fun (p, g, b2) -> goPat p, Option.map walk g, walk b2))
            | EApp (g, args) -> EApp (walk g, List.map walk args)
            | EIf (a, b, c) -> EIf (walk a, walk b, walk c)
            | ETuple xs -> ETuple (List.map walk xs)
            | EListLit xs -> EListLit (List.map walk xs)
            | ESeq xs -> ESeq (List.map walk xs)
            | EPrim (op, xs) -> EPrim (op, List.map walk xs)
            | ECtor (n, sc, xs) -> ECtor (n, sc, List.map walk xs)
            | ERecord (n, fs) -> ERecord (n, fs |> List.map (fun (k, v) -> k, walk v))
            | ERecordExt (n, b, fs) -> ERecordExt (n, walk b, fs |> List.map (fun (k, v) -> k, walk v))
            | EField (b, fn, o) -> EField (walk b, fn, o)
            | EIfaceCall (i, mn, recv, args) -> EIfaceCall (i, mn, walk recv, List.map walk args)
            | ECast (t, b, d) -> ECast (t, walk b, d)
            | ETypeTest (t, b) -> ETypeTest (t, walk b)
            | EFieldSet (b, fn, o, v) -> EFieldSet (walk b, fn, o, walk v)
            | EWhile (c, b) -> EWhile (walk c, walk b)
            | EAssign (v, b) -> EAssign (v, walk b)
            | EArray (n, xs) -> EArray (n, List.map walk xs)
            | EIndex (n, a, i) -> EIndex (n, walk a, walk i)
            | EIndexSet (n, a, i, v) -> EIndexSet (n, walk a, walk i, walk v)
            | EArrayLen (n, a) -> EArrayLen (n, walk a)
            | EArrayCreate (n, a, b) -> EArrayCreate (n, walk a, walk b)
            | EArrayPin (n, a) -> EArrayPin (n, walk a)
            | EArrayUnpin (n, a) -> EArrayUnpin (n, walk a)
            | EArrayBytes (n, a) -> EArrayBytes (n, walk a)
            | other -> other
        x2
    walk e

let rec private mapExpr (f : Expr -> Expr) (e : Expr) : Expr =
    let r = mapExpr f
    let e2 =
        match e with
        | ELam (ps, b) -> ELam (ps, r b)
        | EApp (g, args) -> EApp (r g, List.map r args)
        | ELet (rc, v, s, rhs, b) -> ELet (rc, v, s, r rhs, r b)
        | EIf (a, b, c) -> EIf (r a, r b, r c)
        | EMatch (s, cs) -> EMatch (r s, cs |> List.map (fun (p, g, b) -> p, Option.map r g, r b))
        | ETuple xs -> ETuple (List.map r xs)
        | EListLit xs -> EListLit (List.map r xs)
        | ESeq xs -> ESeq (List.map r xs)
        | EPrim (op, xs) -> EPrim (op, List.map r xs)
        | ECtor (n, s, xs) -> ECtor (n, s, List.map r xs)
        | ERecord (n, fs) -> ERecord (n, fs |> List.map (fun (k, v) -> k, r v))
        | ERecordExt (n, bse, fs) -> ERecordExt (n, r bse, fs |> List.map (fun (k, v) -> k, r v))
        | EField (x, fn, o) -> EField (r x, fn, o)
        | EIfaceCall (i, m, recv, args) -> EIfaceCall (i, m, r recv, List.map r args)
        | ECast (t, x, d) -> ECast (t, r x, d)
        | ETypeTest (t, x) -> ETypeTest (t, r x)
        | EFieldSet (x, fn, o, v) -> EFieldSet (r x, fn, o, r v)
        | EWhile (c, b) -> EWhile (r c, r b)
        | EAssign (v, x) -> EAssign (v, r x)
        | EArray (n, xs) -> EArray (n, List.map r xs)
        | EIndex (n, a, i) -> EIndex (n, r a, r i)
        | EIndexSet (n, a, i, v) -> EIndexSet (n, r a, r i, r v)
        | EArrayLen (n, a) -> EArrayLen (n, r a)
        | EArrayCreate (n, a, b) -> EArrayCreate (n, r a, r b)
        | EArrayPin (n, a) -> EArrayPin (n, r a)
        | EArrayUnpin (n, a) -> EArrayUnpin (n, r a)
        | EArrayBytes (n, a) -> EArrayBytes (n, r a)
        | ETry (b, cs) -> ETry (r b, cs |> List.map (fun (p, g, x) -> p, Option.map r g, r x))
        | other -> other
    f e2

/// Stamp a generic record per instantiation. A `'a` field has no
/// representation until `'a` is known, so sharing one declaration across
/// instantiations would force every field to be boxed. Each instantiation
/// gets its own declaration, and therefore its own layout.
let stampRecords (decls : Decl list) : Decl list =
    let templates =
        decls
        |> List.choose (fun d ->
            match d with
            | DRecord (n, ps, fs, st) when not (List.isEmpty ps) -> Some (n, (ps, fs, st))
            | _ -> None)
    if List.isEmpty templates then decls
    else
        let used = dictNew<string, bool> ()
        let note (n : string) = if n <> "" && n <> "?" then dictSet used n true
        let noteIn (e : Expr) =
            mapExpr
                (fun x ->
                    (match x with
                     | ERecord (n, _) -> note n
                     | EField (_, _, o) | EFieldSet (_, _, o, _) -> note o
                     | EArray (n, _) | EIndex (n, _, _) | EIndexSet (n, _, _, _)
                     | EArrayLen (n, _) | EArrayCreate (n, _, _)
                     | EArrayPin (n, _) | EArrayUnpin (n, _) | EArrayBytes (n, _) -> note n
                     | _ -> ())
                    x)
                e |> ignore
        for d in decls do
            match d with
            | DLet (_, _, _, e) -> noteIn e
            | _ -> ()
        /// `Pair$<int.Pair$<int.int>>` -> ("Pair", ["int"; "Pair$<int.int>"])
        let splitInst (name : string) : (string * string list) option =
            let i = name.IndexOf "$<"
            if i < 0 || not (name.EndsWith ">") then None
            else
                let baseName = name.Substring (0, i)
                let inner = name.Substring (i + 2, name.Length - i - 3)
                let args = vecNew<string> ()
                // chunks joined per argument: a builder is not part of the
                // seam, and string append would be quadratic
                let cur = vecNew<string> ()
                let mutable depth = 0
                for c in inner do
                    if c = '<' then depth <- depth + 1; vecAdd cur (string c)
                    elif c = '>' then depth <- depth - 1; vecAdd cur (string c)
                    elif c = '.' && depth = 0 then
                        vecAdd args (String.concat "" (vecToList cur))
                        vecClear cur
                    else vecAdd cur (string c)
                if vecLen cur > 0 then vecAdd args (String.concat "" (vecToList cur))
                Some (baseName, vecToList args)
        let stamped = vecNew<Decl> ()
        for name, _ in dictPairs used do
            // a name still mentioning a type variable belongs to code that
            // is itself generic; it is stamped when that code is
            if name.Contains "$<" && not (name.Contains "#") then
                match splitInst name with
                | Some (baseName, args) when not (List.isEmpty args) ->
                    (match templates |> List.tryFind (fun (n, _) -> n = baseName) with
                     | Some (_, (ps, fs, st)) when ps.Length = args.Length ->
                         // a field type may EMBED parameters — "KV$<int.'a>"
                         // — so substitution walks the string, not just the
                         // whole-variable case
                         let substIn (t : string) : string =
                             if not (t.Contains "'") then t
                             else
                                 let idc (ch : char) =
                                     (ch >= 'a' && ch <= 'z') || (ch >= 'A' && ch <= 'Z')
                                     || (ch >= '0' && ch <= '9') || ch = '_'
                                 let out = vecNew<string> ()
                                 let mutable k = 0
                                 while k < strLen t do
                                     if substr t k 1 = "'" then
                                         let mutable j = k + 1
                                         while j < strLen t && idc (charAt t j) do j <- j + 1
                                         let nm = t.Substring (k + 1, j - k - 1)
                                         (match ps |> List.tryFindIndex (fun p -> p = nm) with
                                          | Some i -> vecAdd out (List.item i args)
                                          | None -> vecAdd out ("'" + nm))
                                         k <- j
                                     else
                                         vecAdd out (substr t k 1)
                                         k <- k + 1
                                 String.concat "" (vecToList out)
                         let fs2 =
                             fs
                             |> List.map (fun (f, t) -> f, substIn t)
                         vecAdd stamped (DRecord (name, [], fs2, st))
                     | _ -> ())
                | _ -> ()
        decls @ vecToList stamped

/// Stamp one specialized copy per struct instantiation, rewrite the calls,
/// and report anything that cannot be classified.
/// `instanceFns` maps "Class@T1@T2" to the function an instance supplies,
/// so an operator inside a body stamped at a user type becomes a call to it.
/// side channel (linear backend only): a stamped generic-class member's key ->
/// its class type params as (class-var-id, concrete-type-name). Filled while
/// draining the specialization queue from the `enclosingSubst` the stamp
/// already computes; read by WasmLin to seed a CONSTANT witness per class type
/// param, so a `'k`-typed compare/hash inside the member routes by refMask
/// (raw -> direct) instead of $cmpv/$hashv. Additive: the wasm-GC backend
/// never reads it, so its Core/output is unchanged.
let stampedClassWits = dictNew<string * int, (int * string) list> ()

let monomorphizeWith (stampScalars : bool) (isStructName : string -> bool) (instanceFns : Dict<string, VarId * bool * bool>)
                     (decls : Decl list) : Decl list * string list =
    let errors = vecNew<string> ()
    // ---- generic VALUE bindings become nullary FUNCTIONS ------------------
    // A top-level generic value — `let empty : HashNode<'k,'v> = hmEmpty ()` —
    // is initialised ONCE at module load, with no arguments. So its body's
    // type-parameter witnesses have nowhere to come from and default to the
    // UNKNOWN sentinel; under the moving collector that sentinel forces the
    // conservative tagged tid, whose raw ints are then chased as pointers
    // (t100, the adaptive suite and the self-host all trapped once evacuation
    // actually ran). F# compiles a generic value as a METHOD re-evaluated per
    // use — no caching — so do the same: `let v = e` becomes the nullary
    // function `let v () = e`, and every use `v` becomes `v ()`. The existing
    // generic-FUNCTION witness machinery (a Canon body takes a runtime witness
    // per type param, a scalar stamp specialises) then threads the concrete
    // witness the value never could. Only under the wasm-linear witness ABI
    // (stampScalars); the C backend tags its scalars and is left unchanged.
    // Only the EXPANSIVE case — a body that is an application, `hmEmpty ()` —
    // is thunked: that is the shape whose witnesses the value cannot thread,
    // and exactly the one the value restriction newly generalized. A
    // NON-expansive generic value (`let empty : 'a list = []`, a nullary union
    // case, a marker) carries no type-parameter data to witness and already
    // worked as a shared Canon global — thunking those re-evaluates a lazy or
    // recursive one per use and can diverge (the `patterns` suite hung). A
    // `rec` binding is excluded for the same divergence reason.
    let genericValues = dictNew<string * int, bool> ()
    let mutable anyGV = false
    (if stampScalars then
        for d in decls do
            match d with
            | DLet (rc, v, sch, e) when not rc && not (List.isEmpty sch.Quantified) ->
                (match e with EApp _ -> dictSet genericValues (v.Path, v.Offset) true; anyGV <- true | _ -> ())
            | _ -> ())
    let isGV (v : VarId) = (dictTryFind genericValues (v.Path, v.Offset)) = Some true
    let unitTy = TCon ("unit", [])
    let thunkScheme (sch : Scheme) = { sch with Body = TFun (unitTy, sch.Body) }
    let rec rwGV (e : Expr) : Expr =
        match e with
        // produce the application and do NOT recurse into the head we just
        // built — the value is never applied in source, so this is terminal
        | EVarI (v, sch, inst) when isGV v -> EApp (EVarI (v, thunkScheme sch, inst), [ ELit LUnit ])
        | EVar (v, sch) when isGV v -> EApp (EVar (v, thunkScheme sch), [ ELit LUnit ])
        | _ -> mapChildren rwGV e
    let decls =
        if not anyGV then decls
        else
            decls |> List.map (fun d ->
                match d with
                | DLet (rc, v, sch, e) when isGV v ->
                    // an unreferenced unit param, in a zone disjoint from every
                    // other synthetic-offset family (stamps 800M, Lower <=632M,
                    // alphaRename 1G+ — this sits above them all)
                    let up = { Path = v.Path; Offset = v.Offset + 1500000000; Name = "_gvthunk" }
                    DLet (rc, v, thunkScheme sch, ELam ([ (up, mono unitTy) ], rwGV e))
                | DLet (rc, v, sch, e) -> DLet (rc, v, sch, rwGV e)
                | other -> other)
    let bodies = dictNew<string * int, bool * VarId * Scheme * Expr> ()
    for d in decls do
        match d with
        | DLet (rc, v, sch, e) -> dictSet bodies (v.Path, v.Offset) (rc, v, sch, e)
        | _ -> ()
    // A GENERIC class' `static let`, marked by Lower: it runs PER
    // INSTANTIATION rather than once, so it is stamped like a function.
    let classStatic = dictNew<string * int, string> ()
    for d in decls do
        match d with
        | DExport (v, nm) when nm.StartsWith "$classstatic:" ->
            dictSet classStatic (v.Path, v.Offset) (nm.Substring 13)
        | _ -> ()
    // The class' parameters are FREE in a static's type, never QUANTIFIED by
    // the binding — `static let mutable cache : list<'T>` has a scheme
    // quantifying nothing — so the stamp key is its type's free variables.
    // The stamp key is the scheme's QUANTIFIED variables when it has them —
    // Infer puts the class' parameters there for a static, which is the only
    // key a `static let mutable n = 0` has: its TYPE mentions no parameter,
    // yet `Holder<int>` and `Holder<string>` must not share the counter.
    // Falls back to the type's free variables.
    let staticFvs (k : string * int) : int list =
        match dictTryFind bodies k with
        | Some (_, _, sch, _) ->
            // The variables that APPEAR in the type come first: they are the
            // class' parameters as this static actually uses them, and the
            // enclosing stamp settles them (CountingHashSet's Traceable rides
            // its own 'T). The QUANTIFIED list is the fallback for a static
            // whose type mentions no parameter at all — `static let mutable
            // n = 0` — where Infer put the class' parameters and there is no
            // other key. Preferring Quantified outright stamps the Traceable
            // at obj: the appended parameter is not the variable its body
            // names, and it settles differently.
            let inBody = Types.freeVars sch.Body |> List.map prunedId |> List.distinct
            if not (List.isEmpty inBody) then inBody
            else sch.Quantified |> List.map prunedId |> List.distinct
        | None -> []
    // A CLASS STATIC AND A SIBLING MEMBER NAME THE SAME CLASS PARAMETER WITH
    // DIFFERENT VARIABLE IDS. Their schemes are freshened independently, so
    // `IndexList_Traceable<'T>`'s `static let trace` has 'T as #130758 while
    // its own `static member Instance = trace` has it as #130763. An
    // id-identity test therefore reads "this referrer cannot follow the
    // stamp", refuses to stamp the static, and leaves ONE shared copy built at
    // the canonical instantiation — holding `applyDelta$$ref`, a clone that
    // asserts 'T is a pointer. `IndexList<int>` then runs it, and a raw int
    // lands in a slot the collector follows.
    //
    // The correspondence is recoverable STRUCTURALLY: the static's type occurs
    // inside the member's, so matching the two recovers #130758 -> #130763.
    let rec matchVars (a : Type) (b : Type) (m : Dict<int, int>) : bool =
        let rec allPairs (xs : Type list) (ys : Type list) : bool =
            match xs with
            | [] -> (match ys with [] -> true | _ -> false)
            | x :: xr ->
                (match ys with
                 | [] -> false
                 | y :: yr -> matchVars x y m && allPairs xr yr)
        match prune a with
        | TVar va ->
            (match prune b with
             | TVar vb ->
                 let ia = prunedId va
                 let ib = prunedId vb
                 (match dictTryFind m ia with
                  | Some prev -> prev = ib
                  | None -> dictSet m ia ib; true)
             | _ -> false)
        | TCon (na, aa) ->
            (match prune b with
             | TCon (nb, ab) -> na = nb && allPairs aa ab
             | _ -> false)
        | TFun (a1, a2) ->
            (match prune b with
             | TFun (b1, b2) -> matchVars a1 b1 m && matchVars a2 b2 m
             | _ -> false)
        | TTuple ta ->
            (match prune b with
             | TTuple tb -> allPairs ta tb
             | _ -> false)
        | TApp (ha, aa) ->
            (match prune b with
             | TApp (hb, ab) -> matchVars ha hb m && allPairs aa ab
             | _ -> false)
    /// the static's type occurs SOMEWHERE in the referrer's; find where, and
    /// return the variable correspondence that position gives. A fresh dict per
    /// attempt — a failed match leaves partial entries that would poison the
    /// next one.
    let rec findVarMatch (needle : Type) (hay : Type) : Dict<int, int> option =
        let m = dictNew<int, int> ()
        if matchVars needle hay m then Some m
        else
            match prune hay with
            | TCon (_, args) -> tryVarMatch needle args
            | TFun (x, y) -> tryVarMatch needle [ x; y ]
            | TTuple ts -> tryVarMatch needle ts
            | TApp (h, args) -> tryVarMatch needle (h :: args)
            | TVar _ -> None
    and tryVarMatch (needle : Type) (xs : Type list) : Dict<int, int> option =
        match xs with
        | [] -> None
        | x :: rest ->
            (match findVarMatch needle x with
             | Some m -> Some m
             | None -> tryVarMatch needle rest)
    /// (static key, referrer key) -> that referrer's names for the static's
    /// variables. `stampClassStatic` consults it when the clone's own
    /// substitution does not mention them.
    let staticVarMap = dictNew<string, Dict<int, int>> ()
    let svmKey (sk : string * int) (rk : string * int) : string =
        fst sk + ":" + string (snd sk) + "|" + fst rk + ":" + string (snd rk)
    // ALL OR NOTHING per static. A reader whose own type does not mention the
    // class parameter can never be stamped — `static member Count =
    // List.length cache` reads a `list<'T>` global and is itself
    // `unit -> int` — and stamping the static anyway SPLIT the references:
    // writes to the shared copy, reads from the stamp, an int counter
    // answering 1 where F# says 2. Worse than the sharing it fixes.
    // mangled stamp name -> the template it was made from, recorded at
    // creation for the init-order placement at the end of this pass
    let valueStampTemplate = dictNew<string, string * int> ()
    let stampableStatic = dictNew<string * int, bool> ()
    for k, _ in dictPairs classStatic do
        let fvs = staticFvs k
        let mutable ok = not (List.isEmpty fvs)
        if ok then
            for d in decls do
                match d with
                | DLet (_, dv, dsch, de) when (dv.Path, dv.Offset) <> k ->
                    let mutable refs = false
                    mapExpr
                        (fun x ->
                            (match x with
                             | EVar (w, _) | EVarI (w, _, _) | EAssign (w, _) ->
                                 if (w.Path, w.Offset) = k then refs <- true
                             | _ -> ())
                            x)
                        de |> ignore
                    if refs then
                        let dvars =
                            (Types.freeVars dsch.Body |> List.map prunedId)
                            @ (dsch.Quantified |> List.map prunedId)
                        if not (fvs |> List.forall (fun f -> List.contains f dvars)) then
                            // ... unless the referrer names those variables under
                            // ids of its own, which a structural match recovers.
                            // Record the correspondence: the clone needs it to
                            // resolve the static, and without it the reference
                            // falls back to the shared copy — the SPLIT this
                            // rule exists to prevent.
                            let sb = match dictTryFind bodies k with Some (_, _, ssch, _) -> Some ssch.Body | None -> None
                            match sb with
                            | Some sbody ->
                                (match findVarMatch sbody dsch.Body with
                                 | Some m when fvs |> List.forall (fun f -> (dictTryFind m f).IsSome) ->
                                     dictSet staticVarMap (svmKey k (dv.Path, dv.Offset)) m
                                 | _ ->
                                     (if System.Environment.GetEnvironmentVariable "FPP_STATICWHY" = "1" then
                                         eprintfn "STATICWHY %s:%d vetoed by %s (%s:%d) fvs=%A dvars=%A"
                                             (fst k) (snd k) dv.Name dv.Path dv.Offset fvs dvars)
                                     ok <- false)
                            | None -> ok <- false
                | _ -> ()
        dictSet stampableStatic k ok
    let recFieldsIdx = dictNew<string, (string * string) list> ()
    for d in decls do
        match d with
        | DRecord (n, _, fs, _) when not (List.isEmpty fs) -> dictSet recFieldsIdx n fs
        | _ -> ()

    // Two top-level functions may share a bare name (Array.rev and Seq.rev):
    // their stamps must not collide, so an AMBIGUOUS name carries its
    // definition offset. Unique names keep the readable form.
    let nameShared = dictNew<string, bool> ()
    let nameSeenAt = dictNew<string, string * int> ()
    for d in decls do
        match d with
        | DLet (_, v, _, _) ->
            (match dictTryFind nameSeenAt v.Name with
             | Some k when k <> (v.Path, v.Offset) -> dictSet nameShared v.Name true
             | Some _ -> ()
             | None -> dictSet nameSeenAt v.Name (v.Path, v.Offset))
        | _ -> ()
    let mangleFor (v : VarId) (inst : string list) =
        if (dictTryFind nameShared v.Name) = Some true
        then mangleInst (v.Name + "_" + string v.Offset) inst
        else mangleInst v.Name inst
    // A body that performs array/layout operations at a type-variable
    // element type cannot be shared: int[], string[] and struct[] have
    // different representations. Such functions are stamped at EVERY
    // instantiation, not just struct ones.
    let layoutDependent = dictNew<string * int, bool> ()
    let rec usesLayoutVar (e : Expr) : bool =
        let anyOf xs = xs |> List.exists usesLayoutVar
        let symbolic (n : string) = n.StartsWith "#"
        match e with
        | EArray (n, xs) -> symbolic n || anyOf xs
        | EIndex (n, a, i) -> symbolic n || usesLayoutVar a || usesLayoutVar i
        | EIndexSet (n, a, i, v) -> symbolic n || anyOf [ a; i; v ]
        | EArrayLen (n, a) -> symbolic n || usesLayoutVar a
        | EArrayCreate (n, a, b) -> symbolic n || anyOf [ a; b ]
        | EArrayPin (n, a) | EArrayUnpin (n, a) | EArrayBytes (n, a) -> symbolic n || usesLayoutVar a
        | ELam (_, b) -> usesLayoutVar b
        | EApp (f, args) -> usesLayoutVar f || anyOf args
        | ELet (_, _, _, r, b) -> usesLayoutVar r || usesLayoutVar b
        | EIf (a, b, c) -> anyOf [ a; b; c ]
        // the GUARD counts as much as the body: an operator or array op in
        // a `when` clause is just as unshareable across instantiations
        | EMatch (s, cs) ->
            let rec patLayout (p : Pat) =
                match p with
                | PTypeTest tn -> tn.Contains "#"
                | PCtor (_, _, ps) | PTuple ps | PListLit ps | PArrLit (_, ps) | POr ps -> List.exists patLayout ps
                | PAnd (a, b) -> patLayout a || patLayout b
                | PCons (a, b) -> patLayout a || patLayout b
                | PAs (inner, _, _) -> patLayout inner
                | _ -> false
            usesLayoutVar s
            || (cs |> List.exists (fun (p, g, b) ->
                    patLayout p || usesLayoutVar b || (match g with Some x -> usesLayoutVar x | None -> false)))
        | ETuple xs | EListLit xs | ESeq xs -> anyOf xs
        // an operator at a type variable cannot be shared either: the
        // instance — and so the machine instruction — differs per type
        | EPrim (op, xs) ->
            (match opTypeName op with Some n -> symbolic n | None -> false) || anyOf xs
        // an unresolved class member is unshareable for the same reason an
        // operator is: which function it denotes depends on the type
        | EUnknown n -> (n.StartsWith "$class:" || n.StartsWith "$zero:") && n.Contains "#"
        | ECtor (_, _, xs) -> anyOf xs
        // a record whose NAME still mentions a type variable has no layout
        // yet, so code building it must be stamped just like an array op
        | ERecord (n, fs) -> n.Contains "#" || (fs |> List.exists (fun (_, v) -> usesLayoutVar v))
        | ERecordExt (_, bse, fs) -> usesLayoutVar bse || (fs |> List.exists (fun (_, v) -> usesLayoutVar v))
        | EField (r, _, o) -> o.Contains "#" || usesLayoutVar r
        | EIfaceCall (_, _, recv, args) -> usesLayoutVar recv || anyOf args
        | ECast (t, x, _) -> t.Contains "#" || usesLayoutVar x
        | ETypeTest (t, x) -> t.Contains "#" || usesLayoutVar x
        | EFieldSet (r, _, o, v) -> o.Contains "#" || usesLayoutVar r || usesLayoutVar v
        | EWhile (c, b) -> usesLayoutVar c || usesLayoutVar b
        | EAssign (_, x) -> usesLayoutVar x
        | ETry (b, cs) ->
            usesLayoutVar b
            || (cs |> List.exists (fun (_, g, x) ->
                    usesLayoutVar x || (match g with Some y -> usesLayoutVar y | None -> false)))
        | _ -> false
    for d in decls do
        match d with
        | DLet (_, v, _, e) -> dictSet layoutDependent (v.Path, v.Offset) (usesLayoutVar e)
        | _ -> ()
    // transitive: calling a layout-dependent generic at a symbolic
    // instantiation makes the caller layout-dependent too (fixpoint)
    let rec callsLayoutDep (e : Expr) : bool =
        let anyOf xs = xs |> List.exists callsLayoutDep
        match e with
        | EVarI (v, _, inst) ->
            (dictTryFind layoutDependent (v.Path, v.Offset)) = Some true
            && inst |> List.exists (fun t -> t = "" || t.Contains "#")
        | ELam (_, b) -> callsLayoutDep b
        | EApp (f, args) -> callsLayoutDep f || anyOf args
        | ELet (_, _, _, r, b) -> callsLayoutDep r || callsLayoutDep b
        | EIf (a, b, c) -> anyOf [ a; b; c ]
        | EMatch (s, cs) ->
            callsLayoutDep s
            || (cs |> List.exists (fun (_, g, b) ->
                    callsLayoutDep b || (match g with Some x -> callsLayoutDep x | None -> false)))
        | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) -> anyOf xs
        | ECtor (_, _, xs) -> anyOf xs
        | ERecord (_, fs) -> fs |> List.exists (fun (_, v) -> callsLayoutDep v)
        | ERecordExt (_, bse, fs) -> callsLayoutDep bse || (fs |> List.exists (fun (_, v) -> callsLayoutDep v))
        | EField (r, _, _) -> callsLayoutDep r
        | EIfaceCall (_, _, recv, args) -> callsLayoutDep recv || anyOf args
        | ECast (_, x, _) -> callsLayoutDep x
        | ETypeTest (_, x) -> callsLayoutDep x
        | EFieldSet (r, _, _, v) -> callsLayoutDep r || callsLayoutDep v
        | EWhile (c, b) -> callsLayoutDep c || callsLayoutDep b
        | EAssign (_, x) -> callsLayoutDep x
        | EArray (_, xs) -> anyOf xs
        | EIndex (_, a, i) -> anyOf [ a; i ]
        | EIndexSet (_, a, i, v) -> anyOf [ a; i; v ]
        | EArrayLen (_, a) | EArrayPin (_, a) | EArrayUnpin (_, a) | EArrayBytes (_, a) -> callsLayoutDep a
        | EArrayCreate (_, a, b) -> anyOf [ a; b ]
        | ETry (b, cs) ->
            callsLayoutDep b
            || (cs |> List.exists (fun (_, g, x) ->
                    callsLayoutDep x || (match g with Some y -> callsLayoutDep y | None -> false)))
        | _ -> false
    let mutable changed = true
    while changed do
        changed <- false
        for d in decls do
            match d with
            | DLet (_, v, _, e) ->
                if (dictTryFind layoutDependent (v.Path, v.Offset)) <> Some true && callsLayoutDep e then
                    dictSet layoutDependent (v.Path, v.Offset) true
                    changed <- true
            | _ -> ()
    // A class whose VTABLE members depend on the layout drags its
    // constructor in with them, however plain the constructor looks. The
    // constructor is what allocates, and allocating is what picks the
    // vtable: without a stamp per instantiation there is nowhere to hang
    // one, and the interface call lands in the canonical member that reads
    // a packed array as uniform.
    let vtableLayoutDep = dictNew<string, bool> ()
    for d in decls do
        match d with
        | DClass (n, _, own, impls) ->
            let ms =
                (own |> List.map snd)
                @ (impls |> List.collect (fun (_, mems) -> mems |> List.map snd))
            if ms |> List.exists (fun mv -> (dictTryFind layoutDependent (mv.Path, mv.Offset)) = Some true) then
                dictSet vtableLayoutDep n true
        | _ -> ()
    // ... and DOWN the inheritance chain: a subclass INHERITS the dependent
    // member, so its own constructions need a stamped vtable just the same
    let mutable vprop = true
    while vprop do
        vprop <- false
        for d in decls do
            match d with
            | DClass (n, Some b, _, _) when
                    (dictTryFind vtableLayoutDep b) = Some true
                    && (dictTryFind vtableLayoutDep n) <> Some true ->
                dictSet vtableLayoutDep n true
                vprop <- true
            | _ -> ()
    /// constructors forced into stamping by their class' vtable, NOT by
    /// anything in their own body
    let vtableCtor = dictNew<string * int, bool> ()
    for d in decls do
        match d with
        | DLet (_, v, sch, ELam _) when
                (dictTryFind vtableLayoutDep v.Name) = Some true
                && not (List.isEmpty sch.Quantified) ->
            if (dictTryFind layoutDependent (v.Path, v.Offset)) <> Some true then
                dictSet vtableCtor (v.Path, v.Offset) true
            dictSet layoutDependent (v.Path, v.Offset) true
        | _ -> ()

    let stamped = dictNew<string, Decl> ()      // mangled name -> clone
    let queue = vecNew<(string * int) * string list * (string * string) list> ()
    let seen = dictNew<string, bool> ()
    /// each stamp's PROJECTION substitution, so a second use that names the
    /// same clone with a different one is caught rather than silently reusing
    let stampExtras = dictNew<string, (string * string) list> ()
    // A DIVERGENCE CAP. Poisoned member schemes (class vars mutated by a
    // use — the shared-representative hazard) hand the vtable stamper
    // instantiations that GROW each round: IndexList<T> begets
    // IndexList<StructTuple2<T, T>> begets its double, and the queue never
    // drains. An instantiation nested deeper than any real program writes
    // degrades to the uniform representation — boxed, correct, and finite.
    // A stamp's IDENTITY. It used to be offset + hash(mangled) mod 1e6 —
    // and with a few thousand stamps two different clones COLLIDE, one
    // reading the other's signature: a zip crash when the arities differ,
    // invalid wasm when they happen to agree. The registry hands each
    // mangled name one offset, first come first served, deterministically.
    // The base sits far above every synthetic-offset family the lowerer
    // mints (7e6 _fmt, 1.5e7/1.7e7, 7e7 set_Item, 9.5e7 Dispose, 9.7e7) —
    // dense allocation from a shared base COLLIDED with 7e6+offset vars.
    let stampOffsets = dictNew<string, int> ()
    // stamp offset -> the TEMPLATE's offset. What lets a demand on a stamped
    // constructor unpark the class members that parked on the template.
    let stampOrigins = dictNew<int, int> ()
    // 800M zone: DISJOINT from desugar synthetics (500M..~500.1M — sharing
    // 500M made a stamped clone collide with a CE-synthesized declaration at
    // the same path:offset, corrupting whichever the function table kept) and
    // from every Lower bias zone (<=632M) and alphaRename (1G+).
    let mutable stampNext = 800000000
    // FPP_STAMP_DUMP=1: offset -> mangled name. A runtime backtrace names a
    // stamped clone by its 800M offset and nothing else could turn that back
    // into "which instantiation is this".
    let stampDump = System.Environment.GetEnvironmentVariable "FPP_STAMP_DUMP" = "1"
    let stampOffsetOf (baseOffset : int) (mangled : string) : int =
        match dictTryFind stampOffsets mangled with
        | Some o -> o
        | None ->
            let o = stampNext
            stampNext <- stampNext + 1
            dictSet stampOffsets mangled o
            dictSet stampOrigins o baseOffset
            (if stampDump then eprintfn "STAMP %d = %s" o mangled)
            o
    let mutable cappedWarned = false
    let mutable capOwner = "?"
    let capInst (i : string list) : string list =
        i |> List.map (fun t ->
            let mutable depth = 0
            let mutable worst = 0
            for k in 0 .. strLen t - 1 do
                if charAt t k = '<' then
                    depth <- depth + 1
                    if depth > worst then worst <- depth
                elif charAt t k = '>' then depth <- depth - 1
            if worst > 5 then
                if not cappedWarned then
                    cappedWarned <- true
                    ewarn ("mono: instantiation depth capped (" + substr t 0 (min 60 (strLen t)) + "...) — a scheme is poisoned, see CLAUDE.md")
                "$ref"
            // A STAMP MUST BE GROUND. A clone named after a type VARIABLE
            // (`show_317610$#103190$#103191`) is generic in that variable, yet
            // being a stamp it takes no witness parameters and has no caller to
            // forward one — so every use of it inside fell back to the UNKNOWN
            // witness. Nothing observes such an argument's layout either, which
            // is exactly what the uniform name means.
            elif t.Contains "#" then
                // `$ref` ASSERTS POINTER. That is not what "nothing observes
                // this layout" means — uniform is tagged-or-pointer — and when
                // the clone is reached with a raw scalar the assertion is
                // simply false: every slot it decides is then wrong, and the
                // collector follows an integer.
                (if System.Environment.GetEnvironmentVariable "FPP_CLSWHY" = "1" then
                    eprintfn "CLSWHY sym-to-ref %s in %s" t capOwner)
                refStampCount <- refStampCount + 1
                "$ref"
            else t)

    // rewrite EVarI uses: struct instantiations point at the stamped clone,
    // reference instantiations keep the shared body
    // `isTemplate` marks the original body of a layout-dependent generic:
    // it is never emitted (every use is stamped, DCE drops it), so demands
    // that are still symbolic there are not errors — they resolve in clones.
    /// Demand one stamped copy of `v` at `i` and return the reference to it.
    /// The worklist is what actually clones the body, so a reference that is
    /// PRODUCED during rewriting (rather than walked over) has to enqueue the
    /// work itself — `mapExpr` never revisits what its callback returns.
    let stampRef (v : VarId) (sch : Scheme) (i : string list) (fallback : Expr) : Expr =
        capOwner <- v.Name + " <- (stampRef)"
        let i = capInst i
        let key = (v.Path, v.Offset)
        match dictTryFind bodies key with
        | Some _ ->
            let mangled = mangleFor v i
            if not (dictTryFind seen mangled).IsSome then
                dictSet seen mangled true
                vecAdd queue (key, i, [])
            EVar ({ Path = v.Path; Offset = stampOffsetOf v.Offset mangled
                    Name = mangled }, substScheme i sch)
        | None -> fallback

    // members of a CLASS: a call at a concrete NON-UNIFORM instantiation
    // must reach the constructor family's stamp, never the canonical
    // template — the template pairs with canonically-built objects, and an
    // object built by the stamped ctor family carries packed fields (the
    // known-issue Enumerator shape: GetEnumerator itself is not
    // layout-dependent, but the BoxEn it constructs is)
    let classMemberDef = dictNew<string * int, bool> ()
    // members a backend replaces with runtime intrinsics, KEYED BY THE
    // CANONICAL DEF (the deleted Core-level C emitter's st.Intrin): a stamped clone has a new identity,
    // misses the intrinsic, and emits the prelude's STRONG source body —
    // WeakReference.TryGetTarget then handed the weak WRAPPER out as the
    // target and the adaptive suite died on `no vtable entry (tid 0)`.
    // These members are not layout-dependent (the payload is a ref), so
    // never stamping them loses nothing.
    let backendOwned (n : string) =
        let bare =
            let i = n.IndexOf "$<"
            let n2 = if i > 0 then n.Substring (0, i) else n
            let j = n2.IndexOf "`"
            if j > 0 then n2.Substring (0, j) else n2
        bare = "WeakReference" || bare = "ConditionalWeakTable"
    for d in decls do
        match d with
        | DClass (n, _, own, impls) when not (backendOwned n) ->
            for _, v in own do dictSet classMemberDef (v.Path, v.Offset) true
            for _, ms in impls do
                for _, v in ms do dictSet classMemberDef (v.Path, v.Offset) true
        | DMembers (n, own) when not (backendOwned n) ->
            for _, v in own do dictSet classMemberDef (v.Path, v.Offset) true
        | _ -> ()

    // member names a CLASS can be asked for through DISPATCH — its own
    // interface impls, abstract/override slots anywhere in its base chain,
    // and the by-name protocols the backends wire (three-way compare, the
    // duck-typed seq protocol, the object overrides). A stamped subclass
    // must answer these the moment it exists; every OTHER own member is
    // only ever called directly, and the call site stamps it itself (same
    // mangled name, deduplicated by `seen`).
    let dispImplNames = dictNew<string, string list> ()
    let dispBaseOf = dictNew<string, string> ()
    for d in decls do
        match d with
        | DClass (n, b, _, impls) ->
            dictSet dispImplNames n (impls |> List.collect (fun (_, ms) -> ms |> List.map fst))
            (match b with Some bb when bb <> n -> dictSet dispBaseOf n bb | _ -> ())
        | _ -> ()
    // names the program ACTUALLY dispatches virtually somewhere: every
    // vtable call is an EIfaceCall (interface AND abstract-through-class),
    // so one scan names them all. DMembers alone is no signal — Lower
    // registers every class's member set there too.
    let dispatchedNames = dictNew<string, bool> ()
    for d in decls do
        match d with
        | DLet (_, _, _, e) ->
            mapExpr
                (fun x ->
                    (match x with
                     | EIfaceCall (_, mn, _, _) -> dictSet dispatchedNames (bareMemberOf mn) true
                     | _ -> ())
                    x)
                e |> ignore
        | _ -> ()
    let dispSpecials =
        [ "CompareTo"; "MoveNext"; "Current"; "Dispose"; "GetEnumerator"
          "ToString"; "GetHashCode"; "Equals" ]
    let dispatchable (cls : string) (mn : string) : bool =
        List.contains mn dispSpecials
        || (dictTryFind dispatchedNames mn).IsSome
        || (let rec up (c : string) (d : int) : bool =
                d < 16
                && ((match dictTryFind dispImplNames c with
                     | Some ns -> List.contains mn ns
                     | None -> false)
                    || (match dictTryFind dispBaseOf c with
                        | Some b -> up b (d + 1)
                        | None -> false))
            up cls 0)

    /// is the definition being rewritten GENERIC in this type variable? Only
    /// then is there a witness in scope to forward for it.
    let ownerQuantifies (ok : string * int) (t : string) : bool =
        match dictTryFind bodies ok with
        | Some (_, _, sch, _) ->
            sch.Quantified
            |> List.exists (fun qv -> t = "#" + string qv.Id || t = "#" + string (prunedId qv))
        | None -> false

    /// `isClone` says this body is a STAMPED COPY: its instantiation is ground
    /// (capInst forces it), so `substScheme` leaves it quantifying nothing. A
    /// variable the substitution did not resolve therefore has nothing left to
    /// resolve it, and `obj` is its name — asking `ownerQuantifies` about the
    /// ORIGINAL definition answers a question the clone is not the subject of,
    /// and kept 59 names symbolic that no witness parameter existed for.
    let rewrite (owner : string) (ownerKey : string * int) (subst : Dict<string, string>) (isTemplate : bool) (isClone : bool) (e : Expr) : Expr =
        // A class static named with NO instantiation of its own (`static
        // member TraceNoRefCount = traceNoRefCount` is a plain EVar). The
        // enclosing stamp settles the class' variables; they ride to the clone
        // as an explicit substitution, since the queue builds its own from
        // sch.Quantified, which for a static is empty.
        let stampClassStatic (v : VarId) : VarId option =
            if (dictTryFind stampableStatic (v.Path, v.Offset)) <> Some true then None
            else
                // the clone's substitution is keyed by the OWNER's variable
                // ids; a sibling member names the class parameter under ids of
                // its own, so translate through the correspondence recorded
                // when the static was judged stampable.
                let vmap = dictTryFind staticVarMap (svmKey (v.Path, v.Offset) ownerKey)
                let pairs =
                    staticFvs (v.Path, v.Offset)
                    |> List.map (fun id ->
                          let key =
                              match vmap with
                              | Some m -> (match dictTryFind m id with Some j -> j | None -> id)
                              | None -> id
                          id, (match dictTryFind subst ("#" + string key) with
                               | Some n -> n
                               | None -> "#"))
                if List.isEmpty pairs || pairs |> List.exists (fun (_, n) -> n.Contains "#") then None
                else
                    let i = capInst (pairs |> List.map snd)
                    let mangled = mangleFor v i
                    if not (dictTryFind seen mangled).IsSome then
                        dictSet seen mangled true
                        vecAdd queue ((v.Path, v.Offset), i,
                                      pairs |> List.map (fun (id, n) -> "#" + string id, n))
                    // remember WHICH template this stamp came from: the
                    // placement below needs it, and recovering it from the
                    // stamp's offset matches the wrong decl (measured: the
                    // clone initialised at slot 9, its template at 45).
                    dictSet valueStampTemplate mangled (v.Path, v.Offset)
                    Some { Path = v.Path; Offset = stampOffsetOf v.Offset mangled; Name = mangled }
        e |> mapExpr (fun x ->
            match x with
            | EVar (v, sch) when (dictTryFind classStatic (v.Path, v.Offset)).IsSome ->
                (match stampClassStatic v with
                 | Some nv -> EVar (nv, sch)
                 | None -> x)
            // the static now CARRIES the class' parameters, so a read of it
            // lowers WITH an instantiation and would otherwise fall to the
            // general EVarI arm and canonicalize — writes went to the stamp
            // while reads came from the shared copy, and the counter read 0.
            // The guard runs the lookup, so a static this use cannot settle
            // falls through to that arm exactly as before.
            | EVarI (v, sch, _) when (dictTryFind classStatic (v.Path, v.Offset)).IsSome
                                     && (stampClassStatic v).IsSome ->
                (match stampClassStatic v with
                 | Some nv -> EVar (nv, sch)
                 | None -> x)
            // the WRITE side: mapExpr does not map an assignment's VarId, so
            // without this a mutable static's writes stay on the shared copy
            // while its reads move to the stamp.
            | EAssign (v, rhs) when (dictTryFind classStatic (v.Path, v.Offset)).IsSome ->
                (match stampClassStatic v with
                 | Some nv -> EAssign (nv, rhs)
                 | None -> x)
            // A MEMBER OF A GENERIC CLASS IS STAMPED FROM ITS RECEIVER.
            //
            // Its scheme quantifies NOTHING — the class' parameters are free in
            // it — so the USE carries no instantiation and the Canon-to-Stamp
            // rule below has nothing to stamp on. Meanwhile the CONSTRUCTOR is
            // stamped (`ChangeableValue$int` exists), so the object's field is
            // a RAW int while this member reads it as a uniform word. That is
            // the split CLAUDE.md already forbids — "the constructor and the
            // members must be stamped at the SAME instantiation, or the
            // object's storage and its accessors disagree" — and it is how a
            // raw int reached canonical `equals` and then a root slot, where
            // the collector traced it as a pointer.
            //
            // The receiver names the instantiation, so match the member's
            // DECLARED receiver type against the ACTUAL one and stamp on that.
            | EApp ((EVar (mv, msch) | EVarI (mv, msch, _)), (recvArg :: _ as callArgs)) when
                    stampScalars
                    && (dictTryFind classMemberDef (mv.Path, mv.Offset)).IsSome
                    && mv.Offset < 800000000
                    && (dictTryFind bodies (mv.Path, mv.Offset)).IsSome ->
                let declRecv =
                    match prune msch.Body with TFun (a, _) -> Some (prune a) | _ -> None
                let actualRecv =
                    match recvArg with
                    | EVar (_, rs) | EVarI (_, rs, _) -> Some (prune rs.Body)
                    | _ -> None
                let names = dictNew<int, string> ()
                let rec matchNames (d : Type) (a : Type) : bool =
                    let rec allPairs (xs : Type list) (ys : Type list) : bool =
                        match xs with
                        | [] -> (match ys with [] -> true | _ -> false)
                        | x :: xr ->
                            (match ys with
                             | [] -> false
                             | y :: yr -> matchNames x y && allPairs xr yr)
                    match prune d with
                    | TVar dv ->
                        let nm = Types.typeConName (prune a)
                        if nm = "" || nm.Contains "#" then false
                        else
                            (match dictTryFind names (prunedId dv) with
                             | Some prev -> prev = nm
                             | None -> dictSet names (prunedId dv) nm; true)
                    | TCon (dn, da) ->
                        (match prune a with
                         | TCon (an, aa) -> dn = an && allPairs da aa
                         | _ -> false)
                    | _ -> false
                let ok =
                    match declRecv, actualRecv with
                    | Some d, Some a -> matchNames d a
                    | _ -> false
                // The INSTANTIATION is keyed on `Quantified`, so its length
                // matches what `substScheme` expects and the clone's SIGNATURE
                // specialises with its body; the free variables ride the
                // explicit substitution beside it, the way a class static's
                // stamp does. A member of a generic class has both: the class'
                // parameter is quantified here AND free in the members that
                // merely mention it.
                let qs = msch.Quantified |> List.map prunedId
                let fvs = (qs @ (Types.freeVars msch.Body |> List.map prunedId)) |> List.distinct
                let resolved = fvs |> List.map (fun f -> f, (match dictTryFind names f with Some n -> n | None -> "#"))
                let instNames = qs |> List.map (fun q -> match dictTryFind names q with Some n -> n | None -> "#")
                (if System.Environment.GetEnvironmentVariable "FPP_MEMSTAMP" = "1" then
                    eprintfn "MEMSTAMP %s ok=%b fvs=%d resolved=[%s] decl=%s actual=%s"
                        mv.Name ok (List.length fvs)
                        (resolved |> List.map snd |> String.concat ",")
                        (match declRecv with Some d -> typeString d | None -> "-")
                        (match actualRecv with Some a -> typeString a | None -> "-"))
                if not ok || List.isEmpty qs
                   || instNames |> List.exists (fun n -> n.Contains "#")
                   || resolved |> List.exists (fun (_, n) -> n.Contains "#") then x
                else
                    // only where the representation actually differs: a
                    // reference instantiation shares the canonical body on
                    // purpose, and stamping every generic member at every
                    // reference type is the explosion the Canon path exists
                    // to avoid.
                    (match classify stampScalars isStructName instNames with
                     | Stamp _ ->
                         let i = capInst instNames
                         let mangled = mangleFor mv i
                         if not (dictTryFind seen mangled).IsSome then
                             dictSet seen mangled true
                             vecAdd queue ((mv.Path, mv.Offset), i,
                                           resolved |> List.map (fun (f, n) -> "#" + string f, n))
                         EApp (EVar ({ Path = mv.Path
                                       Offset = stampOffsetOf mv.Offset mangled
                                       Name = mangled }, msch), callArgs)
                     | _ -> x)
            // WITNESS-ONLY: keep the names, make no demand. Stripped here, so
            // no later pass ever sees the marker.
            | EVarI (v, sch, m :: rest) when m = witnessOnly ->
                EVarI (v, sch, rest |> List.map (fun t ->
                    if t.Contains "#" then
                        let r = substName subst t
                        if r.Contains "#" then
                            let sb = dictNew<string, string> ()
                            for mv in varsIn r do
                                if not (ownerQuantifies ownerKey mv) then dictSet sb mv "obj"
                            substName sb r
                        else r
                    else t))
            | EVarI (v, sch, inst00) ->
                // AN INSTANCE MEMBER'S PROJECTION VARIABLES ride here as
                // NAMED entries (`#42=float`) beside the positional ones.
                // They are declaration variables the member scheme does not
                // quantify — the element a `type Result = V3<Mul<'a,'b>.Result>`
                // projects — so they cannot be positional (`substScheme`
                // demands the list match `Quantified` exactly) and they are
                // split off before anything reads the instantiation. They
                // reach the clone as its explicit substitution, which is what
                // resolves the `{V3$<#42>|...}` literal and the `+@#43`
                // operator markers in its body. See the matching comment in
                // Infer, where the binding is derived.
                let extraSub =
                    inst00 |> List.choose (fun (t : string) ->
                        let i = t.IndexOf '='
                        if i > 0 && t.StartsWith "#" then Some (t.Substring (0, i), t.Substring (i + 1))
                        else None)
                let inst0 = inst00 |> List.filter (fun (t : string) -> not (t.StartsWith "#" && t.Contains "="))
                // propagate the caller's instantiation into nested demands
                let inst =
                    inst0 |> List.map (fun t ->
                        if t.Contains "#" then
                            // substName, not a whole-name lookup: an
                            // instantiation may MENTION a variable rather
                            // than be one (`list$<#42>`)
                            match (let r = substName subst t
                                   if r.Contains "#" then None else Some r) with
                            | Some concrete -> concrete
                            | None ->
                                // outside a template an unsubstituted var is
                                // UNCONSTRAINED at this call: nothing observes
                                // it, so it carries no layout requirement and
                                // canonicalizes (this is not a deopt — there
                                // is no representation to specialize for).
                                // EXCEPT under the wasm-linear witness ABI: a
                                // Canon body is emitted once but GENERIC, taking
                                // a runtime witness per type-var. An inner call
                                // that forwards one of those vars (`#id`) must
                                // KEEP naming it so the backend forwards the
                                // caller's witness — collapsing it to "obj" gave
                                // a ref witness and scanned raw scalars as refs.
                                //
                                // But only a variable THIS DEFINITION IS GENERIC
                                // IN can be forwarded. One it does not quantify
                                // is observed by nothing, and keeping it symbolic
                                // asked the backend for a witness that does not
                                // exist — it emitted the UNKNOWN sentinel, which
                                // drops the whole object onto the uniform tagged
                                // shape. Nothing stamped such a slot, so nothing
                                // put a raw scalar in it: it holds an ordinary
                                // uniform word, and `obj` names that honestly.
                                // A TEMPLATE COLLAPSES TOO. The template body is
                                // itself EMITTED, as the shared Canon function —
                                // clones are rewritten from the ORIGINAL body in a
                                // pass of their own, so nothing downstream reads
                                // this copy's names but the backend. Leaving a
                                // variable the owner does not quantify symbolic
                                // there asked it to forward a witness that has no
                                // parameter: 220 of the port's 380 uniform
                                // fallbacks were exactly this, a name for a
                                // variable the enclosing definition is not
                                // generic in.
                                if isClone && stampScalars then "obj"
                                elif not stampScalars then (if isTemplate then t else "obj")
                                else
                                    let sb = dictNew<string, string> ()
                                    for mv in varsIn t do
                                        if not (ownerQuantifies ownerKey mv) then dictSet sb mv "obj"
                                    // and a MIXED name keeps what it resolved:
                                    // `list$<#7.#9>` where the owner quantifies
                                    // only #7 becomes `list$<#7.obj>`, not the
                                    // original. Refusing a partial answer left
                                    // the whole name symbolic and both halves
                                    // unresolved.
                                    substName sb t
                        else t)
                // a TUPLE argument stamps by its elements only where a class
                // CONSTRAINT observes that variable — element names are what
                // instance dispatch needs, and nothing else reads them. An
                // unconstrained tuple slot collapses to the shared uniform
                // body, or every generic a tuple passes through would stamp
                // per element combination
                let inst =
                    if List.length sch.Quantified = List.length inst
                       && inst |> List.exists (fun t -> t.StartsWith "$tup") then
                        List.map2
                            (fun (qv : Var) (t : string) ->
                                if t.StartsWith "$tup"
                                   && not (sch.Constraints |> List.exists (fun c ->
                                            c.Args
                                            |> List.collect freeVars
                                            |> List.exists (fun fv -> fv.Id = qv.Id)))
                                then "$ref" else t)
                            sch.Quantified inst
                    else inst
                let needsLayout = (dictTryFind layoutDependent (v.Path, v.Offset)) = Some true
                // A demand with no NAME at all can never become one: stamping
                // substitutes "#id" variables, and there is nothing to
                // substitute. So it is an error even inside a template, where
                // a symbolic demand would legitimately resolve per clone.
                // Suppressing it there is what let a class member fail
                // SILENTLY — the template is never emitted, every use was
                // supposed to be stamped, and the member simply vanished.
                let nameless = inst |> List.exists (fun t -> t = "")
                let cls =
                    if needsLayout then
                        // a slot with NO name is one nothing observes at this
                        // call (an empty dictionary passed straight in, say):
                        // the uniform representation is correct for it, so
                        // stamp at $ref rather than leaving the use naming a
                        // template that specialization removes
                        if not isTemplate then
                            // OUTSIDE a template nothing will ever clone this
                            // body, so a slot that is still symbolic (or has
                            // no name at all) will never become concrete —
                            // and nothing observes its layout here. Uniform
                            // is the right answer, and it keeps the use from
                            // naming a template that specialization removes.
                            (if System.Environment.GetEnvironmentVariable "FPP_CLSWHY" = "1"
                                && inst |> List.exists (fun t -> t = "" || t.Contains "#") then
                                eprintfn "CLSWHY layout-sym-to-ref %s <%s> in %s [%s:%d] clone=%b tmpl=%b subst=%s"
                                    v.Name (String.concat "," inst) owner
                                    (fst ownerKey) (snd ownerKey) isClone isTemplate
                                    (dictPairs subst |> List.map (fun (a, b) -> a + "->" + b) |> String.concat ";"))
                            // KEEPING THIS Canon INSTEAD WAS TRIED AND FAILS,
                            // so it is not the fix to reach for: the adaptive
                            // suite then traps in `novt` at every heap size —
                            // a layout-dependent generic class is monomorphized
                            // BECAUSE its vtable row is per-instantiation (see
                            // CLAUDE.md, ".NET collections"), so a canonical
                            // form has no row to dispatch through. The `$ref`
                            // name is still a lie; the fix is to specialize
                            // through, not to stop stamping.
                            Stamp (inst |> List.map (fun t -> if t = "" || t.Contains "#" then "$ref" else t))
                        elif nameless then
                            Unclassifiable "the type argument has no name to specialize on"
                        elif inst |> List.exists (fun t -> t.Contains "#") then
                            Unclassifiable "element layout is not statically known here"
                        else Stamp inst
                    else
                        match classify stampScalars isStructName inst with
                        | Canon when
                              (dictTryFind classMemberDef (v.Path, v.Offset)).IsSome
                              && inst |> List.forall (fun t -> t <> "" && not (t.Contains "#"))
                              && inst |> List.exists (fun t -> t <> "obj" && t <> "$ref") ->
                            Stamp inst
                        | other -> other
                // A top-level VALUE binding (its body is not a lambda) is
                // initialised ONCE at module load. A scalar-stamped clone of it
                // is emitted but never wired into module init — only FUNCTION
                // stamps are — so the clone's global stays NULL and every read
                // faults (a stamped `Map.empty : Map<'k,'v> = MapEmpty` read
                // back 0, then the consumer's cid dispatch hit its `unreachable`).
                // A value gains nothing from scalar stamping — a nullary union
                // case shares one singleton, a scalar rides its box — so keep it
                // Canon, which stays initialised and interoperates by cid.
                // ... EXCEPT a generic class' static, which RUNS PER
                // INSTANTIATION and whose value captures the instantiation.
                // Its clone IS wired into module init: stamped VALUES are
                // spliced at their template's position, not appended.
                let cls =
                    match cls with
                    | Stamp si ->
                        (match dictTryFind bodies (v.Path, v.Offset) with
                         | Some (_,_,_,ELam _) -> cls
                         | Some _ ->
                            if (dictTryFind stampableStatic (v.Path, v.Offset)) = Some true then cls
                            else
                                // A SCALAR DEMOTED ONTO THE UNIFORM PATH. The
                                // comment below says a scalar "rides its box"
                                // here — that stopped being true when
                                // intStampNarrow made a narrow int a RAW word.
                                (if System.Environment.GetEnvironmentVariable "FPP_CLSWHY" = "1"
                                    && si |> List.exists (fun t -> t = "int" || (match TypeInfo.primitiveOf t with Some _ -> true | None -> false)) then
                                    eprintfn "CLSWHY demote-value %s@%s:%d <%s> in %s" v.Name v.Path v.Offset (String.concat "," si) owner)
                                Canon
                         | None -> cls)
                    | other -> other
                (match cls with
                 // The shared (Canon) body is emitted once and generic. Under
                 // the wasm-linear witness ABI (stampScalars) a raw scalar like
                 // `int` is NOT a tagged word — `map<int,int>` and
                 // `map<string,string>` share the SAME body but need different
                 // element witnesses (raw vs ref). So the concrete instantiation
                 // must survive on the call for the backend to pass the right
                 // witness; dropping it defaulted every element to a ref witness
                 // and made the GC scan raw ints as pointers. The wasm-GC path
                 // (stampScalars = false) keeps the plain EVar and is unchanged.
                 | Canon -> if stampScalars then EVarI (v, sch, inst) else EVar (v, sch)
                 | Unclassifiable why ->
                     if not isTemplate || nameless then
                         vecAdd errors ("cannot specialize '" + v.Name + "' in " + owner + ": " + why)
                     // KEEP THE INSTANTIATION. No clone will be made, so the call
                     // goes to the shared body — which under the witness ABI is
                     // GENERIC and takes one witness per type variable. Dropping
                     // the names left the caller with nothing to forward, and
                     // every such call passed a uniform witness that knows no
                     // type. `EVar` here is the wasm-GC shape (no witnesses).
                     if stampScalars then EVarI (v, sch, inst) else EVar (v, sch)
                 | Stamp i0 ->
                     capOwner <- v.Name + " <- " + owner
                     let i = capInst i0
                     let mangled = mangleFor v i
                     let key = (v.Path, v.Offset)
                     (match dictTryFind bodies key with
                      | Some (_, _, _, _) ->
                          if not (dictTryFind seen mangled).IsSome then
                              dictSet seen mangled true
                              dictSet stampExtras mangled extraSub
                              vecAdd queue (key, i, extraSub)
                          else
                              // THE STAMP NAME IS POSITIONAL, so two uses that
                              // agree on the head share one clone — and the
                              // projection variables ride BESIDE the name. They
                              // are determined by the head in any instance that
                              // resolves (an undetermined one stays a variable
                              // and is recorded as nothing), so a disagreement
                              // here is not a stamp to add, it is a claim that
                              // one body must be two. Say so rather than
                              // silently reusing the first.
                              match dictTryFind stampExtras mangled with
                              | Some prev when prev <> extraSub ->
                                  vecAdd errors
                                    ("'" + v.Name + "' stamps as " + mangled
                                     + " with two different projections in " + owner)
                              | _ -> ()
                          EVar ({ Path = v.Path; Offset = stampOffsetOf v.Offset mangled
                                  Name = mangled }, substScheme i sch)
                      | None ->
                          // a struct instantiation whose body we cannot see
                          // would have to run on the uniform representation:
                          // that is a silent deoptimization, so it is an error
                          if not isTemplate then
                              vecAdd errors
                                ("cannot specialize '" + v.Name + "' at struct instantiation <"
                                 + String.concat ", " i + "> in " + owner
                                 + ": the body is not available for stamping")
                          EVar (v, sch)))
            | EPrim (op, xs) ->
                (match opTypeName op with
                 | Some n ->
                     let resolved = withOpType op (substName subst n)
                     // A CLONE IS GROUND, so a marker still naming a variable
                     // here has nothing left to resolve it — and the fallback
                     // is not "no code", it is the INT ARITHMETIC DEFAULT. A
                     // float addition inside an instance body whose operand
                     // type the stamp could not name therefore compiled to an
                     // integer add over the bit pattern and printed a number
                     // no one can recognise, with nothing said anywhere.
                     //
                     // It happens when the operand type is a PROJECTION the
                     // instance's own head does not determine: the second
                     // addition of `a.M00*b.X + a.M01*b.Y + a.M02*b.Z` in
                     // `instance Mul<M33<'a>, V3<'b>>` takes the FIRST
                     // addition's result, which is `Add<Mul<'a,'b>.Result,
                     // Mul<'a,'b>.Result>.Result` — knowable only once 'a and
                     // 'b are, which is to say only in the clone, and nothing
                     // re-solves an instance body's constraints per stamp.
                     // Rejecting is the honest answer until something does.
                     // ONLY ARITHMETIC. `=`, `<>` and the orderings fall back
                     // to the generic STRUCTURAL walker, which is the right
                     // answer for any type — rejecting those turned a working
                     // hkt-gate program (`=` inside `eval$int`) into a build
                     // failure. Arithmetic has no such fallback: it lands on
                     // the int default and is simply wrong.
                     let atIdx = resolved.IndexOf "@"
                     let arith =
                         atIdx > 0
                         && (match Classes.operatorClass (resolved.Substring (0, atIdx)) with
                             | Some ("Add" | "Sub" | "Mul" | "Div" | "Rem" | "Neg" | "Floating") -> true
                             | _ -> false)
                     (if isClone && arith && resolved.Contains "#" then
                         vecAdd errors
                           ("cannot specialize the operator '"
                            + resolved.Substring (0, atIdx)
                            + "' in " + owner
                            + ": its operand type is a projection this instantiation does not name"))
                     // still named: the operand type has an instance with a
                     // body, so the operator is a call to it. Only the
                     // homogeneous case is reachable here — a heterogeneous
                     // use is never generic in both operands at once.
                     (match opTypeName resolved with
                      | Some tn ->
                          let cls =
                              match Classes.operatorClass (resolved.Substring (0, resolved.IndexOf "@")) with
                              | Some c -> c
                              | None -> ""
                          // homogeneous two-parameter, else single-parameter
                          let baseOp = resolved.Substring (0, resolved.IndexOf "@")
                          let mem = Classes.operatorMemberName baseOp
                          let key2 = instanceKey cls mem [ tn; tn ]
                          let key1 = instanceKey cls mem [ tn ]
                          let asCall (fnp : VarId * bool * bool) =
                              let fn, _, tupled = fnp
                              // a `static member (+)` body takes ONE tuple
                              let callArgs = if tupled then [ ETuple xs ] else xs
                              // a member on a GENERIC head is a template —
                              // stamp it at the head's own arguments, the
                              // way the $class path below does
                              let _, hdArgs = splitInstName tn
                              let sch0 = mono (TCon ("?", []))
                              let ref0 = EVar (fn, sch0)
                              let ref1 =
                                  if (dictTryFind layoutDependent (fn.Path, fn.Offset)) = Some true
                                     && not (List.isEmpty hdArgs)
                                  then stampRef fn sch0 hdArgs ref0
                                  else ref0
                              let call = EApp (ref1, callArgs)
                              // ordering has one operation; the predicates
                              // test its result. The FOUR ordering operators
                              // are a PARTIAL order in F# — a NaN met anywhere
                              // in the walk makes all four false while
                              // `compare` stays total — so they are marked for
                              // the backend rather than compared to 0 here.
                              if cls = "Ordered" then
                                  match baseOp with
                                  | "<" | ">" | "<=" | ">=" -> EApp (EUnknown ("$per:" + baseOp), [ call ])
                                  | _ -> EPrim (baseOp, [ call; ELit (LInt "0") ])
                              else call
                          // resolving to the function BEING rewritten turns
                          // its own body into a call to itself. That is
                          // exactly the shape of the generated `compare`,
                          // whose body IS the two ordering primitives — so
                          // for it the primitive stands, and a type the
                          // backend cannot spell is reported at emission
                          // rather than looping forever at runtime.
                          let notSelf (fnp : VarId * bool * bool) =
                              let fn, _, _ = fnp
                              (fn.Path, fn.Offset) <> ownerKey
                          // an instantiated head (`GV$<float>`) registers
                          // under its CONSTRUCTOR, exactly as in the $class
                          // resolver below — fall back to the stripped name
                          let hd0, _ = splitInstName tn
                          let keyh2 = instanceKey cls mem [ hd0; hd0 ]
                          let keyh1 = instanceKey cls mem [ hd0 ]
                          (match dictTryFind instanceFns key2 with
                           | Some fn when notSelf fn -> asCall fn
                           | Some _ -> EPrim (resolved, xs)
                           | None ->
                               match dictTryFind instanceFns key1 with
                               | Some fn when notSelf fn -> asCall fn
                               | Some _ -> EPrim (resolved, xs)
                               | None ->
                                   if hd0 = tn then EPrim (resolved, xs)
                                   else
                                       match dictTryFind instanceFns keyh2 with
                                       | Some fn when notSelf fn -> asCall fn
                                       | Some _ -> EPrim (resolved, xs)
                                       | None ->
                                           match dictTryFind instanceFns keyh1 with
                                           | Some fn when notSelf fn -> asCall fn
                                           | Some _ -> EPrim (resolved, xs)
                                           | None -> EPrim (resolved, xs))
                      | None -> EPrim (resolved, xs))
                 | None -> EPrim (op, xs))
            | EUnknown n when n.StartsWith "$zero:" ->
                // the zero of the SUBSTITUTED type: scalar stamps get their
                // scalar zero, reference ones stay null (resolved at emission)
                EUnknown ("$zero:" + substName subst (n.Substring 6))
            | EUnknown n when n.StartsWith "$sizeof:" ->
                // resolve the SYMBOLIC instantiation the way $class does:
                // the size is only knowable once the stamp names the type
                EUnknown ("$sizeof:" + substName subst (n.Substring 8))
            | EUnknown n when n.StartsWith "$typename:" ->
                // the same for the NAME: a stamp knows the type, so the marker
                // must be substituted alongside $sizeof or a stamped clone
                // reaches the backend still naming a variable nothing binds
                EUnknown ("$typename:" + substName subst (n.Substring 10))
            | EUnknown n when n.StartsWith "$class:" ->
                // an ARRAY pattern would read better here, but F++ has no
                // array patterns yet (see PLAN.md) — an array literal in
                // pattern position parses as a list pattern
                (let parts = n.Substring(7).Split ':'
                 match parts.Length with
                 | 3 | 4 ->
                     let cls = parts.[0]
                     let memberName = parts.[1]
                     let tn = substName subst parts.[2]
                     // 4-part marker: the member's OWN element instantiation
                     // in signature order, "@k" splicing the chosen head's
                     // arguments — a member generic beyond the class params
                     let elems =
                         if parts.Length = 4 then
                             parts.[3].Split ',' |> Array.toList
                             |> List.map (fun e ->
                                 if e.StartsWith "@" then e else substName subst e)
                         else []
                     // a one-parameter class keys on one head, a homogeneous
                     // two-parameter one on the pair
                     let byOne = dictTryFind instanceFns (instanceKey cls memberName [ tn ])
                     let byTwo = dictTryFind instanceFns (instanceKey cls memberName [ tn; tn ])
                     // An instantiation names its arguments (`list$<int>`),
                     // but an instance registers under its CONSTRUCTOR. So a
                     // miss falls back to the constructor — and then hands
                     // the arguments on as the instance's own instantiation,
                     // which is what lets a GENERIC instance's `when` context
                     // resolve here: `Sized<list<'a>>` reached at list$<int>
                     // stamps its body at 'a = int.
                     let hd, hdArgs = splitInstName tn
                     let byHead =
                         if hd = tn then None
                         else
                             match dictTryFind instanceFns (instanceKey cls memberName [ hd ]) with
                             | Some v -> Some v
                             | None -> dictTryFind instanceFns (instanceKey cls memberName [ hd; hd ])
                     // Neither the exact name nor the constructor found one:
                     // scan the class' instance heads as PATTERNS. This is
                     // what resolves `list$<int>` against `instance C<list<'a>>`
                     // once overlapping instances make the constructor alone
                     // ambiguous — and among several matches the one with the
                     // fewest open variables wins, which is the same
                     // most-specific rule the checker used.
                     let byPattern () =
                         let prefix = cls + "|" + memberName + "|"
                         let hits = vecNew<int * (VarId * bool * bool)> ()
                         for key, value in dictPairs instanceFns do
                             if key.StartsWith prefix then
                                 let heads = key.Substring(strLen prefix).Split '@' |> Array.toList
                                 match heads with
                                 | [ h ] when nameMatches h tn -> vecAdd hits (nameHoles h, value)
                                 | [ h1; h2 ] when nameMatches h1 tn && nameMatches h2 tn ->
                                     vecAdd hits (nameHoles h1, value)
                                 | _ -> ()
                         let ranked = vecToList hits |> List.sortBy fst
                         match ranked with
                         | [] -> None
                         | [ (_, v) ] -> Some v
                         // a tie at the same generality is the ambiguity the
                         // checker already rejects; leave it unresolved
                         | (n1, v) :: (n2, _) :: _ -> if n1 < n2 then Some v else None
                     let chosen =
                         match byOne with
                         | Some _ -> byOne
                         | None ->
                             match byTwo with
                             | Some _ -> byTwo
                             | None -> (match byHead with Some _ -> byHead | None -> byPattern ())
                     (match chosen with
                      | Some (fn, takesUnit, _) ->
                          // "@k" placeholders expand to the chosen head's
                          // own arguments (empty for a ground head like
                          // `list`), yielding the member fn's instantiation
                          let inst =
                              if List.isEmpty elems then hdArgs
                              else
                                  elems |> List.collect (fun e ->
                                      if e.StartsWith "@" then hdArgs else [ e ])
                          // Only a template needs the instantiation; an
                          // ordinary instance member is one body and naming
                          // it with arguments would stamp copies nobody asked
                          // for.
                          let needsInst =
                              (dictTryFind layoutDependent (fn.Path, fn.Offset)) = Some true
                              && not (List.isEmpty inst)
                          let plain = EVar (fn, mono (TCon ("?", [])))
                          let r =
                              if needsInst then stampRef fn (mono (TCon ("?", []))) inst plain
                              else plain
                          // a value-like member (`static mempty = ...`) lifts
                          // as a function of unit, so the NAME applies it
                          if takesUnit then EApp (r, [ ELit LUnit ]) else r
                      | None -> EUnknown ("$class:" + cls + ":" + memberName + ":" + tn))
                 | _ -> EUnknown n)
            | ERecord (n, fs) -> ERecord (substName subst n, fs)
            // the dispatch name carries the call's instantiation, which is
            // symbolic in the enclosing definition's variables until a stamp
            // settles them — the same rewrite ERecord and ECast take
            | EIfaceCall (i, mn, r2, xs) -> EIfaceCall (i, substName subst mn, r2, xs)
            | ECast (t, x, d) -> ECast (substName subst t, x, d)
            | ETypeTest (t, x) -> ETypeTest (substName subst t, x)
            | EMatch (sc, cs) ->
                let rec subPat (p : Pat) =
                    match p with
                    | PTypeTest tn -> PTypeTest (substName subst tn)
                    | PCtor (n2, s2, ps) -> PCtor (n2, s2, List.map subPat ps)
                    | PTuple ps -> PTuple (List.map subPat ps)
                    | PListLit ps -> PListLit (List.map subPat ps)
                    | PArrLit (k, ps) -> PArrLit (k, List.map subPat ps)
                    | PAnd (a, b) -> PAnd (subPat a, subPat b)
                    | POr ps -> POr (List.map subPat ps)
                    | PCons (a, b) -> PCons (subPat a, subPat b)
                    | PAs (inner, v2, s2) -> PAs (subPat inner, v2, s2)
                    | other -> other
                EMatch (sc, cs |> List.map (fun (p, g, b) -> subPat p, g, b))
            | EField (x, fn, o) -> EField (x, fn, substName subst o)
            | EFieldSet (x, fn, o, v) -> EFieldSet (x, fn, substName subst o, v)
            | EArray (n, xs) -> EArray (substName subst n, xs)
            | EIndex (n, a, i) -> EIndex (substName subst n, a, i)
            | EIndexSet (n, a, i, v) -> EIndexSet (substName subst n, a, i, v)
            | EArrayLen (n, a) -> EArrayLen (substName subst n, a)
            | EArrayCreate (n, a, b) -> EArrayCreate (substName subst n, a, b)
            | EArrayPin (n, a) -> EArrayPin (substName subst n, a)
            | EArrayUnpin (n, a) -> EArrayUnpin (substName subst n, a)
            | EArrayBytes (n, a) -> EArrayBytes (substName subst n, a)
            | other -> other)

    /// Give a clone its own binder identities. Two stamped copies of the
    /// same template otherwise share parameter and local VarIds, and every
    /// backend table keyed by those (scalarized parameters, local kinds)
    /// would then leak state from one specialization into another.
    // GLOBALLY-UNIQUE binder offsets per stamped clone, so no two clones' locals
    // can ever share a (path, offset) key — the hash-derived `delta` collided
    // (1M buckets, ~1000 clones = birthday-paradox likely), and a collision
    // aliased two clones' locals in the flat VarId-keyed backend tables.
    // GLOBALLY-UNIQUE binder offsets per stamped clone, so no two clones' locals
    // share a (path, offset) key — the hash-derived `delta` collided (1M
    // buckets, ~1000s of clones = birthday-paradox), aliasing two clones' locals
    // in the flat VarId-keyed backend tables and silently corrupting values
    // (a stamped node's byte field read 0 where 1 was stored). Fixed 24->6
    // adaptive failures; self-host stays byte-exact.
    let alphaCounter = ref 1000000000
    let alphaRename (delta : int) (e : Expr) : Expr =
        ignore delta
        let bound = dictNew<string * int, bool> ()
        let renMap = dictNew<string * int, int> ()
        let rec collectPat (p : Pat) =
            match p with
            | PVar (v, _) -> dictSet bound (v.Path, v.Offset) true
            | PAs (inner, v, _) -> dictSet bound (v.Path, v.Offset) true; collectPat inner
            | PCtor (_, _, ps) | PTuple ps | PListLit ps | PArrLit (_, ps) | POr ps -> List.iter collectPat ps
            | PAnd (a, b) -> collectPat a; collectPat b
            | PCons (h, t) -> collectPat h; collectPat t
            | PWild | PLit _ | PTypeTest _ -> ()
        // mapExpr visits every node; we only use it to gather binders
        mapExpr
            (fun x ->
                (match x with
                 | ELam (ps, _) -> for v, _ in ps do dictSet bound (v.Path, v.Offset) true
                 | ELet (_, v, _, _, _) -> dictSet bound (v.Path, v.Offset) true
                 | EMatch (_, cs) -> for p, _, _ in cs do collectPat p
                 | ETry (_, cs) -> for p, _, _ in cs do collectPat p
                 | _ -> ())
                x)
            e |> ignore
        let ren (v : VarId) =
            if (dictTryFind bound (v.Path, v.Offset)).IsSome then
                let no =
                    match dictTryFind renMap (v.Path, v.Offset) with
                    | Some o -> o
                    | None -> let o = alphaCounter.Value in alphaCounter.Value <- o + 1; dictSet renMap (v.Path, v.Offset) o; o
                { v with Offset = no }
            else v
        let rec renPat (p : Pat) =
            match p with
            | PVar (v, sc) -> PVar (ren v, sc)
            | PAs (inner, v, sc) -> PAs (renPat inner, ren v, sc)
            | PCtor (n, sc, ps) -> PCtor (n, sc, List.map renPat ps)
            | PTuple ps -> PTuple (List.map renPat ps)
            | PListLit ps -> PListLit (List.map renPat ps)
            | POr ps -> POr (List.map renPat ps)
            | PCons (h, t) -> PCons (renPat h, renPat t)
            | other -> other
        e
        |> mapExpr (fun x ->
            match x with
            | EVar (v, sc) -> EVar (ren v, sc)
            | EVarI (v, sc, inst) -> EVarI (ren v, sc, inst)
            | EAssign (v, rhs) -> EAssign (ren v, rhs)
            | ELam (ps, b) -> ELam (ps |> List.map (fun (v, sc) -> ren v, sc), b)
            | ELet (rc, v, sc, rhs, b) -> ELet (rc, ren v, sc, rhs, b)
            | EMatch (sc, cs) -> EMatch (sc, cs |> List.map (fun (p, g, b) -> renPat p, g, b))
            | ETry (b, cs) -> ETry (b, cs |> List.map (fun (p, g, x2) -> renPat p, g, x2))
            | other -> other)

    let out = vecNew<Decl> ()
    for d in decls do
        match d with
        | DLet (rc, v, sch, e) ->
            let isFunction = (match e with ELam _ -> true | _ -> false)
            // a TEMPLATE is a GENERIC layout-dependent function: its uses are
            // stamped, so symbolic demands inside it resolve per clone. A
            // MONOMORPHIC one is never cloned, so its symbolic demands must
            // be settled here rather than deferred forever.
            // A MEMBER OF A GENERIC CLASS QUANTIFIES NOTHING: the class'
            // parameters are FREE in its scheme, not quantified (the same fact
            // the class-static stamping keys on). Testing `Quantified` alone
            // therefore called `MapExt<'Key,'Value>`'s own members monomorphic,
            // so the self-reference inside them — `MapExt<'Key,'Value>(...)` in
            // `empty`, `new(key, value)`, `FromSeq` — was settled HERE, at
            // `MapExt<$ref,$ref>`. That clone asserts both parameters are
            // POINTERS, takes no witness (a stamp has none), and is the body
            // reached when the class is used at `int`: the raw int went into a
            // slot the collector follows, and a collection later died tracing
            // it. Ask for free variables, which a member has and a genuinely
            // monomorphic function does not.
            // ... and the OWNER need not be layout-dependent itself. `empty`,
            // `FromSeq` and the `new`s above are ordinary members that merely
            // MENTION MapExt; the layout dependence belongs to what they
            // demand. What decides the question is whether THIS decl is cloned
            // per instantiation — and a member of a generic class is, by the
            // per-instantiation vtable rule — so a symbolic demand inside it
            // resolves per clone and must not be settled here.
            let isMemberOfGeneric =
                isFunction
                && (dictTryFind classMemberDef (v.Path, v.Offset)).IsSome
                && not (List.isEmpty sch.Quantified && List.isEmpty (Types.freeVars sch.Body))
            // A GENERIC CLASS' `static let` IS CLONED PER INSTANTIATION and is
            // NOT a lambda, so `isFunction` excluded it and every demand inside
            // it was settled at `$ref`. That is where the chain actually
            // starts: `IndexList_Traceable<'T>`'s `trace` captures
            // `IndexList.applyDelta` at the class' 'T, and the record it builds
            // held `applyDelta$$ref` — a clone asserting 'T is a pointer, run
            // with 'T = int. It is the exact twin of `CountingHashSet`'s
            // `traceNoRefCount`, which CLAUDE.md records as the fifth heap GC
            // regression; that one was fixed by stamping the static, and this
            // is the other half — stamping the static is worth nothing while
            // its own demands are settled at `$ref` first.
            let isStampedStatic =
                (dictTryFind stampableStatic (v.Path, v.Offset)) = Some true
                && not (List.isEmpty sch.Quantified && List.isEmpty (Types.freeVars sch.Body))
            let isTemplate =
                isMemberOfGeneric
                || isStampedStatic
                || (isFunction
                    && not (List.isEmpty sch.Quantified && List.isEmpty (Types.freeVars sch.Body)))
            (if System.Environment.GetEnvironmentVariable "FPP_TMPLWHY" = "trace" && v.Name = "trace" then
                eprintfn "TRACE %s:%d fn=%b classStatic=%b stampable=%A quant=%d free=%d"
                    v.Path v.Offset isFunction
                    (dictTryFind classStatic (v.Path, v.Offset)).IsSome
                    (dictTryFind stampableStatic (v.Path, v.Offset))
                    (List.length sch.Quantified) (List.length (Types.freeVars sch.Body)))
            (if System.Environment.GetEnvironmentVariable "FPP_TMPLWHY" = "1"
                && isFunction && (dictTryFind layoutDependent (v.Path, v.Offset)) = Some true then
                eprintfn "TMPLWHY %s template=%b quantified=%d freevars=%d"
                    v.Name isTemplate (List.length sch.Quantified)
                    (List.length (Types.freeVars sch.Body)))
            vecAdd out (DLet (rc, v, sch, rewrite v.Name (v.Path, v.Offset) (dictNew ()) isTemplate false e))
        | other -> vecAdd out other

    // transitive closure: stamping a clone may demand further stamps
    // ---- per-instantiation vtables ----------------------------------------
    //
    // A member reached through a vtable keeps the canonical all-anyref
    // signature — that IS the dispatch contract — so it is never specialized,
    // and it would read a `'a[]` field at the uniform representation while a
    // C<int> holds a PACKED array. One class, one descriptor, one vtable,
    // shared by every instantiation: the cast fails.
    //
    // So each instantiation of a class that implements an interface becomes a
    // SUBCLASS of it. The stamped constructor allocates C$<int>, whose vtable
    // slots name the members stamped at int; everything else — the fields,
    // their order, the field reads that cast to C — is inherited and
    // unchanged, and `:? C` still answers true because the chain says so.
    let classImplsOf = dictNew<string, (string * (string * VarId) list) list> ()
    let classOwnOf = dictNew<string, (string * VarId) list> ()
    let classBaseOf = dictNew<string, string> ()
    let classBaseInstOf = dictNew<string, string list> ()
    for d in decls do
        match d with
        // a class with OWN members and no direct impls still needs the
        // treatment: an override (MapVal's Compute) fills a base-declared
        // vtable slot, and only a stamped copy of it can run at this
        // instantiation
        | DClass (n, _, own, impls) when not (List.isEmpty impls) || not (List.isEmpty own) ->
            dictSet classImplsOf n impls
            dictSet classOwnOf n own
        | _ -> ()
    for d in decls do
        match d with
        | DClass (n, Some b, _, _) -> dictSet classBaseOf n b
        | DBaseInst (n, inst) -> dictSet classBaseInstOf n inst
        | _ -> ()

    /// the class a constructor builds — a class' ctor is the top-level
    /// function that carries its name
    let classOfCtor = dictNew<string * int, string> ()
    let ctorSchemeOf = dictNew<string, Scheme> ()
    for d in decls do
        match d with
        | DLet (_, v, sch, ELam _) when (dictTryFind classImplsOf v.Name).IsSome ->
            dictSet classOfCtor (v.Path, v.Offset) v.Name
            dictSet ctorSchemeOf v.Name sch
        | _ -> ()
    // a stamped sub's FULL substituted field layout (base prefix + own, every
    // `#id` resolved) — emitted ONLY when SOME field is a narrow-raw scalar
    // (a stamped int/bool/char), so int-off (no such stamps) is untouched.
    let narrowRaw (t : string) =
        match t with
        | "int" | "int32" | "uint32" | "nativeint" | "unativeint"
        | "bool" | "char" | "int16" | "uint16" | "byte" | "sbyte" -> true
        | _ -> false
    let substOwn (cn : string) (sb : Dict<string, string>) : (string * string) list =
        match dictTryFind recFieldsIdx cn with
        | Some fs ->
            fs |> List.map (fun (fn, ty) ->
                if ty.StartsWith "&" then fn, "&" + substName sb (ty.Substring 1)
                else fn, substName sb ty)
        | None -> []
    let rec substChain (seen : string list) (cn : string) (sb : Dict<string, string>) : (string * string) list =
        let prefix =
            match dictTryFind classBaseOf cn with
            | Some b when b <> cn && not (List.contains b seen) ->
                let binst = match dictTryFind classBaseInstOf cn with Some xs -> xs |> List.map (substName sb) | None -> []
                let bsubst = dictNew<string, string> ()
                (match dictTryFind ctorSchemeOf b with
                 | Some bsch when bsch.Quantified.Length = binst.Length ->
                     List.zip bsch.Quantified binst
                     |> List.iter (fun (qv, nm) ->
                            dictSet bsubst ("#" + string (prunedId qv)) nm
                            dictSet bsubst ("#" + string qv.Id) nm)
                 | _ -> ())
                substChain (cn :: seen) b bsubst
            | _ -> []
        prefix @ substOwn cn sb
    let substFieldsFor (cn : string) (sb : Dict<string, string>) : (string * string) list =
        let full = substChain [] cn sb
        // only when a field became a NARROW-RAW scalar the base named as `#`:
        // that is the sole case the tagged fallback would chase. Float/struct/
        // ref stamps produce no entry, so int-off compilation is byte-identical.
        if full |> List.exists (fun (_, ty) -> narrowRaw (if ty.StartsWith "&" then ty.Substring 1 else ty)) then full else []

    /// the instantiated subclasses to declare, in discovery order
    let instClasses = vecNew<string * string * (string * (string * VarId) list) list * (string * VarId) list * (string * string) list> ()
    let instClassSeen = dictNew<string, bool> ()

    let mutable i = 0
    while i < vecLen queue do
        let key, inst, substOverride = vecGet queue i
        (match dictTryFind bodies key with
         | Some (rc, v, sch, e) ->
             let mangled = mangleFor v inst
             let nv = { Path = v.Path; Offset = stampOffsetOf v.Offset mangled; Name = mangled }
             // map the callee's quantified vars to this instantiation so
             // demands nested in the body specialize too
             let subst = dictNew<string, string> ()
             // POSITIONAL over the common prefix, not all-or-nothing: a member
             // of an instance with a CONTEXT-BOUND variable (`instance
             // Add<V2<'a>, V2<'b>> when Add<'a,'b> = 'c`) quantifies one more
             // var than the head instantiates, and the old length guard then
             // substituted NOTHING — the body kept `+@#7` and the linear
             // backend, which has no runtime operator dispatch, compiled it
             // as the intArithOp default (rem: `1 + 3` answered 1).
             List.zip (List.truncate (min sch.Quantified.Length inst.Length) sch.Quantified)
                      (List.truncate (min sch.Quantified.Length inst.Length) inst)
             |> List.iter (fun (qv, n) ->
                    // keyed by BOTH spellings: a late parked-member
                    // retry can re-link a quantified var after one
                    // channel rendered its id and before another did
                    dictSet subst ("#" + string (prunedId qv)) n
                    dictSet subst ("#" + string qv.Id) n)
             // an OBJECT EXPRESSION member: monomorphic in its own scheme,
             // generic through its captures — the enclosing stamp's
             // substitution rides along explicitly
             for k, nm in substOverride do dictSet subst k nm
             // A marker can name a type variable that is not either spelling of
             // the scheme's own. `t * (One - One * t)` in a `when Num<'a>` body
             // renders its constant as `$class:Num:One:#4`, where #4 is the
             // FRESH variable the constant was typed with and was unified with
             // 'a only afterwards — so the string was baked before the two
             // became one, and stamping left it. The backend then had a class
             // constant at an unresolved type and emitted a trap, while the
             // same body with `let one : 'a = One` bound first worked
             // (KNOWN-ISSUES #3). In a clone with ONE type parameter there is
             // nothing else a leftover variable can be.
             // The mapping is taken from the marker's CLASS, never guessed: a
             // body can nest a generic lambda with type variables of its own,
             // and mapping those to the instantiation is how a vtable slot
             // ended up unresolved in the adaptive suite. `$class:Num:One:#4`
             // says the constraint is Num, the scheme says Num applies to 'a,
             // and 'a's position picks the instantiation — evidence, not
             // position.
             let qIndexOf (t : Type) : int =
                 match prune t with
                 | TVar v ->
                     let mutable idx = -1
                     List.iteri
                         (fun i (qv : Var) -> if idx < 0 && prunedId qv = prunedId v then idx <- i)
                         sch.Quantified
                     idx
                 | _ -> -1
             let classVarInst (cls : string) : string option =
                 // every constraint for the class must AGREE on which variable
                 // it applies to. A body that mentions a constant repeatedly
                 // carries one constraint per occurrence until they merge, and
                 // demanding exactly one left the nested spelling unresolved.
                 let idxs =
                     sch.Constraints
                     |> List.filter (fun c -> c.Class = cls && not (List.isEmpty c.Args))
                     |> List.map (fun c -> qIndexOf (List.head c.Args))
                     |> List.filter (fun i -> i >= 0 && i < inst.Length)
                 match idxs with
                 | [] -> None
                 | first :: rest ->
                     if rest |> List.forall (fun i -> i = first) then Some (List.item first inst)
                     else None
             mapExpr
                 (fun x ->
                     (match x with
                      | EUnknown n when n.StartsWith "$class:" ->
                          let parts = n.Substring(7).Split ':'
                          if parts.Length >= 3 && parts.[2].StartsWith "#"
                             && (dictTryFind subst parts.[2]).IsNone then
                              (match classVarInst parts.[0] with
                               | Some nm -> dictSet subst parts.[2] nm
                               | None -> ())
                      | _ -> ())
                     x)
                 e |> ignore
             // forward the class-var -> concrete-type map (WasmLin-only): this
             // stamped member's `'k` is concrete here, keyed by the SAME id the
             // body's TVar carries, so the backend seeds a constant witness.
             let classWs =
                 substOverride |> List.choose (fun (k, nm) ->
                     if k.Length > 1 && k.[0] = '#' then Some (int (k.Substring 1), nm) else None)
             // ALSO this instance's OWN quantified vars: the stamp renames the
             // function but leaves a concrete tvar (e.g. `add_..$int`'s 'a) free in
             // the body, so the backend needs its concrete type to tell a raw
             // element from a pointer — without it the element reaches the
             // tag-scanning fallback and an even int is mis-traced as a heap ref.
             let ownWs =
                 if sch.Quantified.Length = inst.Length then
                     List.zip sch.Quantified inst
                     |> List.collect (fun (qv, n) -> if n.Contains "#" then [] else [ prunedId qv, n; qv.Id, n ])
                 else []
             let allWs = classWs @ ownWs
             if not (List.isEmpty allWs) then dictSet stampedClassWits (nv.Path, nv.Offset) allWs
             // A recursive call carries no instantiation: inside its own
             // body a function is monomorphic, so the self-call is a plain
             // EVar. In a stamped clone it must target the clone, not the
             // template that specialization removed.
             let selfKey = (v.Path, v.Offset)
             let selfFix (x : Expr) =
                 mapExpr
                     (fun y ->
                         match y with
                         | EVar (w, s2) when (w.Path, w.Offset) = selfKey -> EVar (nv, s2)
                         | other -> other)
                     x
             // this instantiation's own subclass, if the class has a vtable
             let instClass =
                 match dictTryFind classOfCtor key with
                 | Some cn ->
                     let sub = mangleInst cn inst
                     // one member stamp per interface method — the SAME
                     // instantiation the constructor got, so the member's
                     // quantified variables have to line up with it
                     // A member's quantified list is not the class' — it may
                     // carry variables of its own (an interface method's
                     // result type brings one). The class' parameters are
                     // found POSITIONALLY, through the receiver: whatever
                     // `self` is generic in gets this instantiation, and a
                     // variable the class does not name is unconstrained
                     // here, which is what canonical means.
                     let memberInstFor (ownerName : string) (ownerInst : string list) (msch : Scheme) : string list option =
                         match prune msch.Body with
                         | TFun (self, _) ->
                             (match prune self with
                              | TCon (n, args) when n = ownerName && args.Length = ownerInst.Length ->
                                  let m = dictNew<int, string> ()
                                  List.zip args ownerInst
                                  |> List.iter (fun (a, t) ->
                                        match prune a with
                                        | TVar v -> dictSet m v.Id t
                                        | _ -> ())
                                  Some (msch.Quantified
                                        |> List.map (fun q ->
                                              match dictTryFind m (prunedId q) with
                                              | Some t -> t
                                              | None -> "obj"))
                              | _ -> None)
                         | _ -> None
                     let memberInst (msch : Scheme) : string list option = memberInstFor cn inst msch
                     // the class type params this member sees, as (class-var-id,
                     // concrete-name) — the receiver zip memberInstFor computes
                     // but discards. Forwarded (WasmLin-only) so the backend can
                     // seed a constant witness for a `'k` that the member's own
                     // Quantified does NOT cover; the body/stamping is untouched.
                     let classMapOf (msch : Scheme) : (int * string) list =
                         match prune msch.Body with
                         | TFun (self, _) ->
                             (match prune self with
                              | TCon (n, args) when n = cn && args.Length = inst.Length ->
                                  List.zip args inst |> List.choose (fun (a, t) -> match prune a with TVar v -> Some (v.Id, t) | _ -> None)
                              | _ -> [])
                         | _ -> []
                     let stampMember (mv : VarId) : VarId =
                         match dictTryFind bodies (mv.Path, mv.Offset) with
                         | Some (_, _, msch, _) when not (List.isEmpty msch.Quantified) ->
                             (match memberInst msch with
                              | Some minst ->
                                  let minst = capInst minst
                                  let mm = mangleFor mv minst
                                  if not (dictTryFind seen mm).IsSome then
                                      dictSet seen mm true
                                      vecAdd queue ((mv.Path, mv.Offset), minst, [])
                                  let cmap = classMapOf msch
                                  if not (List.isEmpty cmap) then dictSet stampedClassWits (mv.Path, stampOffsetOf mv.Offset mm) cmap
                                  { Path = mv.Path
                                    Offset = stampOffsetOf mv.Offset mm
                                    Name = mm }
                              | None -> mv)
                         | _ -> mv
                     if not (dictTryFind instClassSeen sub).IsSome then
                         dictSet instClassSeen sub true
                         let impls =
                             match dictTryFind classImplsOf cn with
                             | Some xs -> xs |> List.map (fun (ifn, ms) -> ifn, ms |> List.map (fun (mn, mv) -> mn, stampMember mv))
                             | None -> []
                         let own =
                             // only DISPATCH-reachable members ride the
                             // subclass eagerly. Stamping the WHOLE set
                             // amplified self-recursive members (PairwiseV
                             // returns IndexList<struct('T,'T)>, whose stamp
                             // demands the next ctor...) into an unbounded
                             // chain the depth cap had to cut five dead
                             // subclasses deep. A direct call stamps its own
                             // member on demand and lands on the same name.
                             match dictTryFind classOwnOf cn with
                             | Some xs ->
                                 xs |> List.choose (fun (mn, mv) ->
                                     if dispatchable cn mn
                                     then Some (mn, stampMember mv)
                                     else None)
                             | None -> []
                         // INHERITED layout-dependent members (a base body
                         // tests `:? 'T`, reads a packed field...): stamped
                         // at the BASE's instantiation — recorded at the
                         // inherit clause, substituted through this stamp —
                         // and hung on the subclass, where the vtable walk
                         // finds them before the canonical base body
                         let taken = dictNew<string, bool> ()
                         for mn, _ in own do dictSet taken mn true
                         for _, ms in impls do for mn, _ in ms do dictSet taken mn true
                         let inherited = vecNew<string * VarId> ()
                         let rec walkBase (child : string) (csubst : Dict<string, string>) =
                             match dictTryFind classBaseOf child with
                             | Some bn ->
                                 let binst =
                                     match dictTryFind classBaseInstOf child with
                                     | Some xs -> xs |> List.map (substName csubst)
                                     | None -> []
                                 if not (List.isEmpty binst) then
                                     (match dictTryFind classOwnOf bn with
                                      | Some bown ->
                                          for mn, mv in bown do
                                              if not (dictTryFind taken mn).IsSome
                                                 && (dictTryFind layoutDependent (mv.Path, mv.Offset)) = Some true then
                                                  (match dictTryFind bodies (mv.Path, mv.Offset) with
                                                   | Some (_, _, msch, _) when not (List.isEmpty msch.Quantified) ->
                                                       (match memberInstFor bn binst msch with
                                                        | Some minst ->
                                                            let minst = capInst minst
                                                            let mm = mangleFor mv minst
                                                            if not (dictTryFind seen mm).IsSome then
                                                                dictSet seen mm true
                                                                vecAdd queue ((mv.Path, mv.Offset), minst, [])
                                                            dictSet taken mn true
                                                            vecAdd inherited
                                                                (mn,
                                                                 { Path = mv.Path
                                                                   Offset = stampOffsetOf mv.Offset mm
                                                                   Name = mm })
                                                        | None -> ())
                                                   | _ -> ())
                                      | None -> ())
                                     (match dictTryFind ctorSchemeOf bn with
                                      | Some bsch when bsch.Quantified.Length = binst.Length ->
                                          let bsubst = dictNew<string, string> ()
                                          List.zip bsch.Quantified binst
                                          |> List.iter (fun (qv, nm) ->
                                                dictSet bsubst ("#" + string (prunedId qv)) nm
                                                dictSet bsubst ("#" + string qv.Id) nm)
                                          walkBase bn bsubst
                                      | _ -> ())
                             | None -> ()
                         walkBase cn subst
                         vecAdd instClasses (sub, cn, impls, own @ vecToList inherited, substFieldsFor cn subst)
                     Some sub
                 | None -> None
             // allocate the subclass instead of the class itself
             let allocFix (x : Expr) =
                 match instClass with
                 | None -> x
                 | Some sub ->
                     let cn = (dictTryFind classOfCtor key) |> Option.defaultValue ""
                     mapExpr
                         (fun y ->
                             match y with
                             | ERecord (n, fs) when n = cn -> ERecord (sub, fs)
                             | ERecordExt (n, b, fs) when n = cn -> ERecordExt (sub, b, fs)
                             | other -> other)
                         x
             // an OBJECT EXPRESSION in a stamped body is an anonymous class
             // generic in the enclosing binding's variables: its allocation
             // must name a stamped subclass whose members carry this
             // instantiation, or the members run the uniform template
             // against specialized state
             let idMap = dictNew<int, string> ()
             if sch.Quantified.Length = inst.Length then
                 List.zip sch.Quantified inst
                 |> List.iter (fun (qv, nm) -> dictSet idMap (prunedId qv) nm)
             let objFix (x : Expr) =
                 mapExpr
                     (fun y ->
                         match y with
                         | ERecord (n, fs) when n.StartsWith "obj@" && (dictTryFind classImplsOf n).IsSome && not (List.isEmpty inst) ->
                             let sub = mangleInst n inst
                             let enclosingSubst =
                                 if sch.Quantified.Length = inst.Length then
                                     List.zip sch.Quantified inst
                                     |> List.collect (fun (qv, nm) ->
                                            let keys = [ "#" + string (prunedId qv), nm ]
                                            if qv.Id <> prunedId qv then ("#" + string qv.Id, nm) :: keys
                                            else keys)
                                 else []
                             let objStamp (mv : VarId) : VarId =
                                 if List.isEmpty enclosingSubst then mv
                                 else
                                     let mm = mangleFor mv inst
                                     if not (dictTryFind seen mm).IsSome then
                                         dictSet seen mm true
                                         // the enclosing inst DRIVES THE NAME
                                         // (the member's own scheme is
                                         // monomorphic, so the positional
                                         // subst no-ops and the override
                                         // carries the variables)
                                         vecAdd queue ((mv.Path, mv.Offset), inst, enclosingSubst)
                                     { Path = mv.Path
                                       Offset = stampOffsetOf mv.Offset mm
                                       Name = mm }
                             if not (dictTryFind instClassSeen sub).IsSome then
                                 dictSet instClassSeen sub true
                                 let impls =
                                     match dictTryFind classImplsOf n with
                                     | Some xs -> xs |> List.map (fun (ifn, ms) -> ifn, ms |> List.map (fun (mn, mv) -> mn, objStamp mv))
                                     | None -> []
                                 let own =
                                     match dictTryFind classOwnOf n with
                                     | Some xs -> xs |> List.map (fun (mn, mv) -> mn, objStamp mv)
                                     | None -> []
                                 let esb = dictNew<string, string> ()
                                 for k2, nm2 in enclosingSubst do dictSet esb k2 nm2
                                 vecAdd instClasses (sub, n, impls, own, substFieldsFor n esb)
                             ERecord (sub, fs)
                         | ERecordExt (n, b, fs) when n.StartsWith "obj@" && (dictTryFind classImplsOf n).IsSome && not (List.isEmpty inst) ->
                             let sub = mangleInst n inst
                             let enclosingSubst =
                                 if sch.Quantified.Length = inst.Length then
                                     List.zip sch.Quantified inst
                                     |> List.collect (fun (qv, nm) ->
                                            let keys = [ "#" + string (prunedId qv), nm ]
                                            if qv.Id <> prunedId qv then ("#" + string qv.Id, nm) :: keys
                                            else keys)
                                 else []
                             let objStamp (mv : VarId) : VarId =
                                 if List.isEmpty enclosingSubst then mv
                                 else
                                     let mm = mangleFor mv inst
                                     if not (dictTryFind seen mm).IsSome then
                                         dictSet seen mm true
                                         vecAdd queue ((mv.Path, mv.Offset), inst, enclosingSubst)
                                     { Path = mv.Path
                                       Offset = stampOffsetOf mv.Offset mm
                                       Name = mm }
                             if not (dictTryFind instClassSeen sub).IsSome then
                                 dictSet instClassSeen sub true
                                 let impls =
                                     match dictTryFind classImplsOf n with
                                     | Some xs -> xs |> List.map (fun (ifn, ms) -> ifn, ms |> List.map (fun (mn, mv) -> mn, objStamp mv))
                                     | None -> []
                                 let own =
                                     match dictTryFind classOwnOf n with
                                     | Some xs -> xs |> List.map (fun (mn, mv) -> mn, objStamp mv)
                                     | None -> []
                                 let esb = dictNew<string, string> ()
                                 for k2, nm2 in enclosingSubst do dictSet esb k2 nm2
                                 vecAdd instClasses (sub, n, impls, own, substFieldsFor n esb)
                             ERecordExt (sub, b, fs)
                         | other -> other)
                     x
             let clone =
                 // the binder schemes in the BODY are specialized too, not just
                 // the signature — see substBinderTypes. NOT env-gated: an
                 // env-gated pass cannot be validated by the fixpoint, because
                 // GetEnvironmentVariable answers null inside the wasm-hosted
                 // compiler, so stage-0 would run it and stage-1 would not.
                 let body0 = objFix (allocFix (selfFix (rewrite mangled selfKey subst false true e)))
                 let body1 = substBinderTypes inst sch substOverride body0
                 DLet (rc, nv, substScheme inst sch,
                       alphaRename (10000000 + (abs (strHash mangled) % 1000000) * 10) body1)
             dictSet stamped mangled clone
         | None -> ())
        i <- i + 1

    // A layout-dependent template is normally unreachable — every use of one
    // is stamped — but "normally" is not "always": a use whose instantiation
    // is all-reference classifies CANON and keeps naming the template. So the
    // rule is reachability, measured AFTER rewriting: drop a template only if
    // nothing still refers to it. (Removing them unconditionally is how
    // `dictNew` became an unbound variable at two call sites, and an earlier
    // form of the same rule deleted `infer` and `emit` outright.)
    let stillNamed = dictNew<string * int, bool> ()
    let rec noteRefs (e : Expr) : unit =
        mapExpr
            (fun x ->
                (match x with
                 | EVar (v, _) | EVarI (v, _, _) -> dictSet stillNamed (v.Path, v.Offset) true
                 | _ -> ())
                x)
            e |> ignore
    for d in vecToList out do
        match d with
        | DLet (_, _, _, e) -> noteRefs e
        // a class's member list REFERENCES its members — they are reached
        // through the vtable, and dropping an object expression's template
        // member left its interface slot null
        | DClass (_, _, own, impls) ->
            for _, v in own do dictSet stillNamed (v.Path, v.Offset) true
            for _, ms in impls do
                for _, v in ms do dictSet stillNamed (v.Path, v.Offset) true
        | DMembers (_, own) ->
            for _, v in own do dictSet stillNamed (v.Path, v.Offset) true
        | _ -> ()
    for _, d in dictPairs stamped do
        match d with
        | DLet (_, _, _, e) -> noteRefs e
        | _ -> ()
    let emitted =
        vecToList out
        |> List.filter (fun d ->
            match d with
            | DLet (_, v, sch, ELam _) ->
                (dictTryFind layoutDependent (v.Path, v.Offset)) <> Some true
                || List.isEmpty sch.Quantified
                // A constructor forced into stamping by its class' vtable is
                // not a template: its own body is layout-free, and the call
                // sites that carry no instantiation — every construction at a
                // reference element type, where the canonical vtable is
                // already right — still name it. Dropping it made every such
                // call an "unbound variable HashSet".
                || (dictTryFind vtableCtor (v.Path, v.Offset)) = Some true
                // ... and the rule the comment above promises: drop a
                // template only if NOTHING still names it. A secondary
                // constructor's body names its primary SYMBOLICALLY inside a
                // template, and dropping the primary unbound it (History).
                || (dictTryFind stillNamed (v.Path, v.Offset)) = Some true
            | _ -> true)
    // the instantiated subclasses: no fields of their own, so they inherit
    // the class' layout exactly; only the vtable differs
    let instDecls =
        vecToList instClasses
        |> List.collect (fun (sub, cn, impls, own, sfields) ->
            (if List.isEmpty sfields then [] else [ DFieldSubst (sub, sfields) ])
            @ [ DRecord (sub, [], [], false)
                DClass (sub, Some cn, own, impls) ])
    if System.Environment.GetEnvironmentVariable "FPP_INSTCLS" = "1" then
        for sub, cn, _, own, _ in vecToList instClasses do
            eprintfn "INSTCLS %s <- %s (%d own)" sub cn (List.length own)
        for k, _ in dictPairs vtableLayoutDep do eprintfn "VTLAYDEP %s" k
    // A stamped VALUE is a global with an INITIALIZER, and the backend runs
    // those in DECL ORDER — appending it with the function stamps would
    // initialise it after the module-level code that reads it. It carries its
    // template's dependencies, whose position already satisfies them.
    let stampedAll = dictPairs stamped |> List.map snd
    let isValueStamp (d : Decl) = match d with DLet (_, _, _, ELam _) -> false | DLet _ -> true | _ -> false
    let valueStamps = stampedAll |> List.filter isValueStamp
    let otherStamps = stampedAll |> List.filter (fun d -> not (isValueStamp d))
    let stampsAfter = dictNew<string * int, Decl list> ()
    for d in valueStamps do
        match d with
        | DLet (_, nv, _, _) ->
            (match dictTryFind valueStampTemplate nv.Name with
             | Some kk ->
                 dictSet stampsAfter kk (match dictTryFind stampsAfter kk with Some xs -> xs @ [ d ] | None -> [ d ])
             | None -> ())
        | _ -> ()
    let placed =
        emitted
        |> List.collect (fun d ->
              match d with
              | DLet (_, v, _, _) ->
                  (match dictTryFind stampsAfter (v.Path, v.Offset) with
                   | Some xs -> d :: xs
                   | None -> [ d ])
              | _ -> [ d ])
    let placedKeys = dictNew<string * int, bool> ()
    for d in placed do
        match d with DLet (_, v, _, _) -> dictSet placedKeys (v.Path, v.Offset) true | _ -> ()
    let orphans =
        valueStamps
        |> List.filter (fun d -> match d with DLet (_, v, _, _) -> (dictTryFind placedKeys (v.Path, v.Offset)).IsNone | _ -> false)
    placed @ orphans @ otherStamps @ instDecls, vecToList errors

// The link step, v0: demand-closure over symbols. Roots are the program's
// top-level value initializers; only reachable functions survive. Tier-1
// instantiation stamping plugs in here once call sites carry instantiations.

/// FPP_KEYCHECK=1: report every (path, offset) key claimed by two binders of
/// DIFFERENT names — a key collision aliases the two in every flat VarId-keyed
/// table (cells, kinds, function table) and corrupts one of them silently.
let keyCollisionCheck (decls : Decl list) : unit =
    if System.Environment.GetEnvironmentVariable "FPP_KEYCHECK" = "1" then
        let ownerOf = dictNew<string * int, string> ()
        let reported = dictNew<string * int, bool> ()
        let claim (v : VarId) (what : string) =
            let k = (v.Path, v.Offset)
            match dictTryFind ownerOf k with
            | Some prev when prev <> v.Name && not ((dictTryFind reported k).IsSome) ->
                dictSet reported k true
                eprintfn "KEYCLASH %s:%d  %s  vs  %s (%s)" v.Path v.Offset prev v.Name what
            | Some _ -> ()
            | None -> dictSet ownerOf k v.Name
        let rec pat (p : Pat) =
            match p with
            | PVar (v, _) -> claim v "pat"
            | PAs (i, v, _) -> pat i; claim v "pat-as"
            | PCtor (_, _, ps) | PTuple ps | PListLit ps | PArrLit (_, ps) | POr ps -> List.iter pat ps
            | PAnd (a, b) -> pat a; pat b
            | PCons (h, t) -> pat h; pat t
            | _ -> ()
        let rec walk (e : Expr) =
            (match e with
             | ELam (ps, _) -> for v, _ in ps do claim v "param"
             | ELet (_, v, _, _, _) -> claim v "let"
             | EMatch (_, cs) | ETry (_, cs) -> for p, _, _ in cs do pat p
             | _ -> ())
            List.iter walk (children e)
        for d in decls do
            match d with
            | DLet (_, v, _, e) -> claim v "decl"; walk e
            | _ -> ()

let deadCodeEliminate (decls : Decl list) : Decl list =
    let keep = dictNew<string * int, bool> ()
    let bodies = dictNew<string * int, Expr> ()
    for d in decls do
        match d with
        | DLet (_, v, _, e) -> dictSet bodies (v.Path, v.Offset) e
        | _ -> ()
    let work = vecNew<string * int> ()
    let demand (k : string * int) =
        if not (dictTryFind keep k).IsSome then
            dictSet keep k true
            vecAdd work k
    let rec scan (e : Expr) =
        match e with
        | EVarI (v, _, _) -> demand (v.Path, v.Offset)
        | EVar (v, _) -> demand (v.Path, v.Offset)
        | ELam (_, b) -> scan b
        | EApp (f, args) -> scan f; List.iter scan args
        | ELet (_, _, _, r, b) -> scan r; scan b
        | EIf (a, b, c) -> scan a; scan b; scan c
        | EMatch (s, cs) ->
            scan s
            for _, g, b in cs do
                (match g with Some g -> scan g | None -> ())
                scan b
        | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) -> List.iter scan xs
        | ECtor (_, _, xs) -> List.iter scan xs
        | ERecord (_, fs) -> for _, v in fs do scan v
        | ERecordExt (_, bse, fs) -> scan bse; (for _, v in fs do scan v)
        | EField (r, _, _) -> scan r
        | EIfaceCall (_, _, recv, args) -> scan recv; List.iter scan args
        | ECast (_, x, _) -> scan x
        | ETypeTest (_, x) -> scan x
        | EFieldSet (r, _, _, v) -> scan r; scan v
        | EWhile (c, b) -> scan c; scan b
        | EAssign (v, e) -> demand (v.Path, v.Offset); scan e
        | ETry (b, cs) ->
            scan b
            for _, g, e in cs do
                (match g with Some g -> scan g | None -> ())
                scan e
        | EArray (_, xs) -> List.iter scan xs
        | EIndex (_, a, i) -> scan a; scan i
        | EIndexSet (_, a, i, v) -> scan a; scan i; scan v
        | EArrayLen (_, a) -> scan a
        | EArrayCreate (_, n, v) -> scan n; scan v
        | EArrayPin (_, a) -> scan a
        | EArrayUnpin (_, a) | EArrayBytes (_, a) -> scan a
        | _ -> ()
    // roots: members reached through a vtable. Nothing names them, so
    // scanning cannot find them — but only a class that is CONSTRUCTED can
    // have any of them called, so park them on the constructor (the DLet over
    // the type's own def) and demand them if and when construction turns out
    // to be reachable. Demanding them outright keeps every class in every
    // program: one class hierarchy in the prelude then costs each module its
    // whole vtable, used or not.
    //
    // A class whose constructor cannot be identified falls back to the
    // unconditional rule, which is never wrong, only bigger.
    // a class's constructor and every STAMPED clone of it: members parked on
    // the class must wake when ANY of them is demanded — a generic class is
    // usually constructed only through its stamps
    let classNames = dictNew<string, bool> ()
    for d in decls do
        match d with
        | DClass (n, _, _, _) -> dictSet classNames n true
        | _ -> ()
    let ctorKeys = dictNew<string, (string * int) list> ()
    for d in decls do
        match d with
        | DLet (_, v, _, ELam _) ->
            // a STAMP's mangled name is the template's name plus argument
            // segments; strip from the right until a class name appears
            let baseName =
                if v.Offset >= 500000000 && not (dictTryFind classNames v.Name).IsSome then
                    let mutable n = v.Name
                    let mutable go = true
                    while go do
                        match n.LastIndexOf '_' with
                        | i when i > 0 ->
                            n <- n.Substring (0, i)
                            if (dictTryFind classNames n).IsSome then go <- false
                        | _ -> go <- false
                    if (dictTryFind classNames n).IsSome then n else v.Name
                else v.Name
            let prev = match dictTryFind ctorKeys baseName with Some p -> p | None -> []
            dictSet ctorKeys baseName ((v.Path, v.Offset) :: prev)
        | _ -> ()
    /// members waiting for their class to be constructed somewhere
    let onCtor = dictNew<string * int, (string * int) list> ()
    // STATIC members are reached by name, never through a vtable, so the
    // class roots none of them. A class with no identifiable constructor
    // (`type Api = static member …`) otherwise demanded them all outright —
    // including the CANONICAL copy of a constrained generic static, which can
    // name an instance at `$ref` that exists nowhere: a stub nothing calls,
    // and `--strict` rejected the program for it (the stamped clone that
    // actually runs was correct).
    let staticMember = dictNew<string * int, bool> ()
    for d in decls do
        match d with
        | DExport (v, "$staticmember") -> dictSet staticMember (v.Path, v.Offset) true
        | _ -> ()
    let notStatic (k : string * int) = (dictTryFind staticMember k).IsNone
    /// did the members park on `cls`'s constructor?
    let parkOn (cls : string) (ms : (string * int) list) =
        match dictTryFind ctorKeys cls with
        | Some ks ->
            for k in ks do
                let prev = match dictTryFind onCtor k with Some p -> p | None -> []
                dictSet onCtor k (ms @ prev)
            true
        | None -> false
    for d in decls do
        match d with
        | DMembers (n, own) ->
            let ms = own |> List.map (fun (_, v) -> v.Path, v.Offset) |> List.filter notStatic
            // records and DUs declare members too, and those are not reached
            // through a constructor function
            if not (dictTryFind classNames n).IsSome || not (parkOn n ms) then
                for k in ms do demand k
        | DClass (n, _, own, impls) ->
            let ms =
                (own |> List.map (fun (_, v) -> v.Path, v.Offset) |> List.filter notStatic)
                @ (impls
                   |> List.map (fun (_, mems) -> mems |> List.map (fun (_, v) -> v.Path, v.Offset))
                   |> List.concat)
            if not (parkOn n ms) then for k in ms do demand k
        | _ -> ()
    // ---- which initializers have to run at all? -----------------------------
    // A value binding is a root because its EFFECTS must happen. One that
    // cannot have effects only needs to run if the value is read, and an
    // unread pure global is dead weight: `HashMap.empty` alone would
    // otherwise root a class hierarchy's entire vtable, in every program.
    //
    // Conservative throughout: unresolved names, dynamic dispatch, mutation,
    // loops and exception handling all count as effects, and so does calling
    // anything that has them. Only a binding PROVEN effect-free is skipped.
    let directEffect = dictNew<string * int, bool> ()
    let calleesOf = dictNew<string * int, (string * int) list> ()
    let mutable sawEffect = false
    let mutable callAcc = vecNew<string * int> ()
    let rec walk (e : Expr) =
        match e with
        // an unresolved name is resolved by NAME at emit time, so what it
        // does is unknown here
        | EUnknown _ -> sawEffect <- true
        | EIfaceCall (_, _, recv, args) -> sawEffect <- true; walk recv; List.iter walk args
        | EAssign (_, x) -> sawEffect <- true; walk x
        | EFieldSet (r, _, _, v) -> sawEffect <- true; walk r; walk v
        | EIndexSet (_, a, i, v) -> sawEffect <- true; walk a; walk i; walk v
        | EWhile (c, b) -> sawEffect <- true; walk c; walk b
        | EArrayPin (_, a) -> sawEffect <- true; walk a
        | EArrayUnpin (_, a) -> sawEffect <- true; walk a
        | EArrayBytes (_, a) -> walk a
        | ETry (b, cs) ->
            sawEffect <- true
            walk b
            for _, g, x in cs do
                (match g with Some g -> walk g | None -> ())
                walk x
        // READING a name is pure, whatever the name holds: an effect happens
        // when something is CALLED, so only the callee position is an edge
        | EVarI (_, _, _) -> ()
        | EVar (_, _) -> ()
        | ELam (_, b) -> walk b
        | EApp (f, args) ->
            // THE EDGE FOLLOWS THE NAME, SO THE NAME MUST HOLD THE CODE. A
            // binding whose body is not a lambda is an ALIAS — `let g = f`
            // reads as pure here (reading a name is pure, whatever it holds),
            // so `g ()` had no callee with effects, the statement was not a
            // root, and DCE deleted f, g and the call. The program printed
            // nothing where it should have printed, `--strict` clean.
            //
            // Calling through such a name is a call to whatever it holds,
            // which is the "computed callee" case one indirection along — so
            // it takes the same conservative answer. This can only KEEP code.
            let known (v : VarId) =
                match dictTryFind bodies (v.Path, v.Offset) with
                | Some (ELam _) -> true
                | Some _ -> false
                // no binding here at all (a parameter, a builtin): the
                // propagation below already treats that as opaque
                | None -> true
            (match f with
             | EVar (v, _) | EVarI (v, _, _) ->
                 if known v then vecAdd callAcc (v.Path, v.Offset)
                 else sawEffect <- true
             // calling something computed — a parameter holding a function,
             // a field, a closure out of a list — has an unknown target
             | _ -> sawEffect <- true; walk f)
            List.iter walk args
        | ELet (_, _, _, r, b) -> walk r; walk b
        | EIf (a, b, c) -> walk a; walk b; walk c
        | EMatch (s, cs) ->
            // a match with no unguarded irrefutable arm can TRAP — the
            // MatchFailureException F# raises is the effect an assert-only
            // binding (`let (1, 2) = e`) exists to deliver
            let rec irref (p : Pat) =
                match p with
                | PWild | PVar _ -> true
                | PLit LUnit -> true
                | PAs (i, _, _) -> irref i
                | PTuple ps -> List.forall irref ps
                | _ -> false
            if not (cs |> List.exists (fun (p, g, _) -> g.IsNone && irref p)) then
                sawEffect <- true
            walk s
            for _, g, b in cs do
                (match g with Some g -> walk g | None -> ())
                walk b
        | ETuple xs | EListLit xs | ESeq xs | EPrim (_, xs) -> List.iter walk xs
        | ECtor (_, _, xs) -> List.iter walk xs
        | ERecord (_, fs) -> for _, v in fs do walk v
        | ERecordExt (_, bse, fs) -> walk bse; (for _, v in fs do walk v)
        | EField (r, _, _) -> walk r
        | ECast (_, x, _) -> walk x
        | ETypeTest (_, x) -> walk x
        | EArray (_, xs) -> List.iter walk xs
        | EIndex (_, a, i) -> walk a; walk i
        | EArrayLen (_, a) -> walk a
        | EArrayCreate (_, n, v) -> walk n; walk v
        | _ -> ()
    for d in decls do
        match d with
        | DLet (_, v, _, e) ->
            sawEffect <- false
            callAcc <- vecNew<string * int> ()
            walk e
            dictSet directEffect (v.Path, v.Offset) sawEffect
            dictSet calleesOf (v.Path, v.Offset) (vecToList callAcc)
        | _ -> ()
    // propagate: a binding has effects if it does anything effectful itself or
    // reaches something that does
    let hasEffect = dictNew<string * int, bool> ()
    for k, eff in dictPairs directEffect do
        if eff then dictSet hasEffect k true
    let mutable changed = true
    while changed do
        changed <- false
        for k, cs in dictPairs calleesOf do
            if not (dictTryFind hasEffect k).IsSome then
                let reaches =
                    cs
                    |> List.exists (fun c ->
                        // a name with no binding of its own here (a parameter
                        // holding a function, a builtin) is opaque
                        (dictTryFind hasEffect c).IsSome
                        || not (dictTryFind directEffect c).IsSome)
                if reaches then
                    dictSet hasEffect k true
                    changed <- true
    let mustRun (k : string * int) = (dictTryFind hasEffect k).IsSome

    // roots: value initializers that have effects to deliver
    for d in decls do
        match d with
        | DLet (_, v, _, e) ->
            (match e with
             | ELam _ -> ()
             | _ ->
                 if mustRun (v.Path, v.Offset) then
                     demand (v.Path, v.Offset)
                     scan e)
        // an exported function is a root: the HOST is the caller, and
        // nothing in the program names it. The `$inline` marker is NOT a
        // root — it is a note about a function, and pinning it would keep
        // every fully-inlined body alive forever.
        | DExport (v, nm) -> if nm <> "$inline" && nm <> "$staticmember" && not (nm.StartsWith "$classstatic:") then demand (v.Path, v.Offset)
        | _ -> ()
    let mutable i = 0
    while i < vecLen work do
        let k = vecGet work i
        (match dictTryFind bodies k with
         | Some body -> scan body
         | None -> ())
        // this key is a constructor: everything reachable through the class's
        // vtable becomes reachable with it. A STAMPED constructor stands for
        // its template — members parked there become reachable too.
        (match dictTryFind onCtor k with
         | Some ms -> for m in ms do demand m
         | None -> ())

        i <- i + 1
    decls
    |> List.filter (fun d ->
        match d with
        | DLet (_, v, _, ELam _) -> (dictTryFind keep (v.Path, v.Offset)).IsSome
        // a marker whose function died goes with it, or a later pass meets
        // a DExport naming nothing
        | DExport (v, "$inline") | DExport (v, "$staticmember") -> (dictTryFind keep (v.Path, v.Offset)).IsSome
        | DExport (v, nm) when nm.StartsWith "$classstatic:" -> (dictTryFind keep (v.Path, v.Offset)).IsSome
        | DExtern (v, _) -> (dictTryFind keep (v.Path, v.Offset)).IsSome
        // a value nobody reads, whose initializer cannot have an effect, does
        // not need to be computed — and dropping it drops whatever only its
        // initializer reached
        | DLet (_, v, _, _) ->
            (dictTryFind keep (v.Path, v.Offset)).IsSome || mustRun (v.Path, v.Offset)
        | _ -> true)

/// The bodies of the primitive instances. `instance Add<int,int>` declares
/// no member because `a + b` compiles to `i32.add`, but `Add.(+)` names the
/// member, and a name must denote a function. Generated here rather than
/// written in the prelude, because a prelude body would have to spell the
/// very operation it is defining — `compare` written with `<` at int would
/// call itself.
///
/// Only members the instance did NOT give a body get one here.
let builtinInstanceWrappers (classes : Classes.Tables) : Decl list =
    [ for cls, insts in dictPairs classes.Instances do
        match dictTryFind classes.Classes cls with
        | None -> ()
        | Some cd ->
            for i in vecToList insts do
                if i.Builtin then
                    for index, (m, msch) in List.indexed cd.Members do
                        let alreadyBodied = i.Members |> List.exists (fun (mn, _) -> mn = m)
                        // the operand types come from the head; the result
                        // from the associated type where the class has one
                        // (Add), and from the member's own signature where it
                        // does not (compare returns int)
                        let rec arity (t : Type) = match prune t with TFun (_, b) -> 1 + arity b | _ -> 0
                        let operands =
                            match i.Head with
                            | [ only ] -> List.replicate (max 1 (arity msch.Body)) only
                            | many -> many
                        let result =
                            match i.Assoc with
                            | [ (_, res) ] -> res
                            | _ ->
                                let rec ret (t : Type) = match prune t with TFun (_, b) -> ret b | other -> other
                                ret msch.Body
                        let im = Classes.wrapperMember i index m
                        let v = { Path = im.MPath; Offset = im.MOffset; Name = im.MName }
                        let ps =
                            operands
                            |> List.mapi (fun k t ->
                                { Path = im.MPath; Offset = im.MOffset * 16 + k; Name = "p" + string k }, mono t)
                        let sch = mono (List.foldBack (fun t acc -> TFun (t, acc)) operands result)
                        let args = ps |> List.map (fun (pv, psch) -> EVar (pv, psch))
                        let opnd = typeConName (List.head operands)
                        let prim (name : string) = EPrim (withOpType (name + "@") opnd, args)
                        // the types whose ordering PREDICATES are total, so a
                        // three-way compare folds out of them
                        let isPrimOpnd (o : string) =
                            List.contains o [ "int"; "int32"; "uint32"; "nativeint"; "unativeint"
                                              "int64"; "uint64"; "int16"; "uint16"; "byte"; "sbyte"
                                              "bool"; "char"; "string" ]
                        let body =
                            match Classes.memberOperator m with
                            | Some op -> Some (prim (Classes.primOperator op))
                            // three-way comparison out of the two primitive
                            // predicates — the one place the ordering
                            // predicates are more primitive than `compare`
                            | None when m = "compare" ->
                                let lt = EPrim (withOpType "<@" opnd, args)
                                let gt = EPrim (withOpType ">@" opnd, args)
                                if opnd = "float" || opnd = "float32" then
                                    // ONE primitive: it answers the total
                                    // order AND records that it met a NaN, so
                                    // an ordering operator over a structure
                                    // that contains this float can answer
                                    // false. Spelled out of `<`/`>`/`=` the
                                    // walk could not tell the two apart.
                                    Some (EPrim ("$cmpf", args))
                                elif opnd = "float16" then
                                    // a FLOAT's comparison is a TOTAL order —
                                    // NaN equal to itself and below every
                                    // number — while its <, > and = are IEEE
                                    // and all answer false for a NaN. Falling
                                    // through to 0 called NaN EQUAL to every
                                    // number wherever this generated body is
                                    // the witness (`compare (Some nan) (Some
                                    // 0.0)`), even though the shaped compare
                                    // and the runtime walker both order it.
                                    let self (k : int) =
                                        let x = List.item k args
                                        EPrim (withOpType "<>@" opnd, [ x; x ])
                                    Some (EIf (lt, ELit (LInt "-1"),
                                           EIf (gt, ELit (LInt "1"),
                                            EIf (EPrim (withOpType "=@" opnd, args), ELit (LInt "0"),
                                             EIf (self 0,
                                                  EIf (self 1, ELit (LInt "0"), ELit (LInt "-1")),
                                                  ELit (LInt "1"))))))
                                elif isPrimOpnd opnd then
                                    Some (EIf (lt, ELit (LInt "-1"), EIf (gt, ELit (LInt "1"), ELit (LInt "0"))))
                                else
                                    // a COMPOUND (an option, a record, a
                                    // union): its `<` and `>` are the partial
                                    // order, so a compare folded out of them
                                    // answers 0 for values that merely contain
                                    // a NaN. The structural comparator IS the
                                    // total order — take it directly.
                                    Some (EApp (EUnknown "compare", args))
                            // unary machine instructions
                            | None when m = "sqrt" || m = "abs" || m = "truncate" -> Some (prim m)
                            | None -> None
                        let emit =
                            match body with
                            | Some b -> if alreadyBodied then [] else [ DLet (false, v, sch, ELam (ps, b)) ]
                            | None -> []
                        yield! emit ]

/// Every instance member that has a function behind it — the bodies an
/// instance wrote, plus the wrappers generated for the primitive ones. This
/// is what a use site resolves against once monomorphization has made the
/// type concrete.
let instanceFunctions (classes : Classes.Tables) : Dict<string, VarId * bool * bool> =
    let table = dictNew<string, VarId * bool * bool> ()
    for cls, insts in dictPairs classes.Instances do
        match dictTryFind classes.Classes cls with
        | None -> ()
        | Some cd ->
            for i in vecToList insts do
                let heads = i.Head |> List.map instConName
                for index, (m, _) in List.indexed cd.Members do
                    let key = instanceKey cls m heads
                    match i.Members |> List.tryPick (fun (mn, im) -> if mn = m then Some im else None) with
                    | Some im ->
                        dictSet table key
                            ({ Path = im.MPath; Offset = im.MOffset; Name = im.MName }, im.MTakesUnit, im.MTupled)
                    | None ->
                        if i.Builtin then
                            let im = Classes.wrapperMember i index m
                            dictSet table key
                                ({ Path = im.MPath; Offset = im.MOffset; Name = im.MName }, im.MTakesUnit, im.MTupled)
    // A GENERIC instance head registers under its mangled name — `list$<#28>`,
    // `Map$<#31.#32>` — because that is what the head type prints as. A
    // constraint discharged inside a generic function knows only the head
    // constructor (`list`), so register that spelling too and head-based
    // resolution finds the instance. Two instances of one class sharing a head
    // constructor would be overlapping instances: there is nothing safe to
    // pick, so those are left out rather than resolved arbitrarily.
    let stripHead (n : string) =
        let i = n.IndexOf "$<"
        if i <= 0 then n else n.Substring (0, i)
    let altCount = dictNew<string, int> ()
    let altValue = dictNew<string, VarId * bool * bool> ()
    for key, value in dictPairs table do
        let parts = key.Split '|'
        if parts.Length = 3 then
            let heads = parts.[2].Split '@' |> Array.toList
            let stripped = heads |> List.map stripHead
            if stripped <> heads then
                let alt = parts.[0] + "|" + parts.[1] + "|" + String.concat "@" stripped
                if not (dictTryFind table alt).IsSome then
                    let prev = match dictTryFind altCount alt with Some c -> c | None -> 0
                    dictSet altCount alt (prev + 1)
                    dictSet altValue alt value
    for alt, n in dictPairs altCount do
        if n = 1 then
            match dictTryFind altValue alt with
            | Some v -> dictSet table alt v
            | None -> ()
    table

/// Monomorphize with no user instances in play.
let monomorphize (isStructName : string -> bool) (decls : Decl list) : Decl list * string list =
    monomorphizeWith false isStructName (dictNew ()) decls
