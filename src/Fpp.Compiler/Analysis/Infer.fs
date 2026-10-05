module Fpp.Analysis.Infer

open Fpp
open Fpp.Prelude
open Fpp.Syntax
open Fpp.Analysis
open Fpp.Analysis.Types

// Type inference for the HM core, v0. The key trick: name resolution has
// already solved all scoping, so schemes are keyed by *definition offset* —
// a use looks up its definition through the resolver's use->def table and
// instantiates that definition's scheme. No environment threading at all.
//
// Anything unresolved (BCL, other files, member access, brace-soup) gets a
// fresh unconstrained variable — inference degrades to "unknown", never to a
// false error. Mismatch diagnostics therefore only fire where both sides are
// genuinely known.

type InferResult =
    { Diagnostics : (int * string) list
      /// WARNINGS: the program is accepted, and probably not what was meant
      /// (an incomplete match). Separate from Diagnostics, which reject.
      Warnings : (int * string) list
      /// bare-ident uses that bottomed out at a FRESH type variable — the
      /// resolver's missing-open candidates are confirmed against these
      FreshIdents : int list
      /// definition offset, length, pretty-printed type
      DefTypes : (int * int * string) list
      /// operator token offset -> resolved kind: "f"=float "s"=float32
      /// "h"=float16
      /// "l"=int64 "t"=string ""=int/other — drives typed prim emission
      OpKinds : (int * string) list
      /// array-site offset -> element type name (for flat struct arrays)
      ArrKinds : (int * string) list
      /// use offset -> concrete type per quantified var of the callee's
      /// scheme (tier-1 specialization demands; "" when not concrete)
      InstSites : (int * string list) list
      /// derived Arb shapes: (instance key, record/ctor name, synth offset,
      /// isUnion, entries as (field-or-case, component type names))
      OrdDerive : (string * string * int * bool * int list * (string * string list) list) list
      /// derived Show instances, in the same shape
      ShowDerive : (string * string * int * bool * int list * (string * string list) list) list
      /// `%A` hole offset -> the type name whose Show instance renders it
      ShowTypes : (int * string) list
      /// `string x` sites that render through Show's `str` member, by offset
      StrTypes : (int * string) list
      ArbDerive : (string * string * int * bool * int list * (string * string list) list) list
      /// member/field name-token offset -> the receiver's type name. Member
      /// names are not unique, so this — not the name — binds a dot-access
      /// to the member it calls.
      MemberSites : (int * string) list
      /// application-head offset -> the definition offset of the chosen
      /// constructor, when a type offers more than one
      CtorSites : (int * int) list
      /// use offset of a class member -> the (path, offset) of the instance
      /// member it resolved to. Absent when the instance is builtin, which
      /// is exactly when the backend emits the operation itself.
      ClassUses : (int * Classes.InstMember) list
      /// a class-member use that did NOT resolve, because the type is still
      /// a variable of the enclosing binding: "Class:member:typeName". The
      /// binding is stamped, and the member resolves in each copy.
      ClassPending : (int * string) list
      /// existential-case ctor USE offset -> the packed member fns (path,
      /// offset, name), in class member order
      ExistPack : (int * (string * int * string * string list) list) list
      /// existential case name -> packed member count (arity extension)
      ExistCases : (string * int) list
      /// pattern head offset of an existential case match -> case name
      ExistMatch : (int * string) list
      /// member-use offset inside such a branch -> (pattern head offset,
      /// member index) — dispatches through the bound hidden slot
      DictUses : (int * (int * int)) list
      /// arithmetic-operator offset -> the operand type's name, or "#id"
      /// when it is a type variable of the enclosing binding. The suffix
      /// letters in OpKinds only cover the primitive types; this covers the
      /// rest, and survives into monomorphization.
      OpTypes : (int * string) list
      /// EVERY expression node, keyed by its SPAN (start, end) -> its inferred
      /// type, pretty-printed once unification settles. The span and not the
      /// offset: a node and its leftmost descendant share a first token, so
      /// offsets alone cannot tell `p.X` from `p`.
      ExprTypes : (int * int * string) list
      /// offset -> the OWNER type at its instantiation (`Pair$int$int`), for
      /// record construction and field access. Distinct from MemberSites,
      /// which names the declaring type for member dispatch.
      FieldOwners : (int * string) list
      /// computation-expression offset -> the BUILDER's type name. F# picks
      /// a computation expression's shape from what the builder declares —
      /// `Run` and `Delay` appear only if it has them — so the rewrite needs
      /// this before it can run, which is why it runs after a probe pass.
      CompBuilders : (int * string) list
      /// `[<CustomOperation("op")>] member b.Method` on a builder type:
      /// (builder type name, operation name, method name).
      CustomOps : (string * string * string) list
      /// offsets of computation-expression body items that have no value:
      /// statements, where anything else in the same position would be an
      /// implicit `yield`
      CompStatements : int list
      /// offsets of computation-expression body items the probe typed and
      /// found to HAVE a value — the other half of CompStatements, and the
      /// only positions where "this value would be discarded" can be said
      /// with certainty: an item the probe never typed (a branch body, a
      /// loop body) is unknown, not a statement
      CompValues : int list }

type FieldInfo =
    { TypeName : string
      /// the owner type's parameters — substituted by the receiver's args
      Params : Var list
      /// the member's own generic variables — freshened per access
      Quantified : Var list
      FieldType : Type
      /// for a member: the (path, offset) of the function it lifts to, so a
      /// use site can instantiate THAT scheme and record the specialization
      /// demand. None for plain record fields.
      DefKey : (string * int) option
      IsStatic : bool
      /// how many TRAILING parameters were declared `?x` — a caller may
      /// leave that many off the end, and each one it leaves off is None
      Optionals : int
      /// the parameters' names in declaration order, "" where the parameter
      /// is not a plain identifier. What lets a CALL name its arguments.
      ParamNames : string list
      /// the member's declared `when` context, over Params/Quantified —
      /// instantiated with the same substitution as FieldType at a use,
      /// then demanded there. Also what ranks an overload set: a candidate
      /// whose context cannot hold is rejected, a strictly stronger
      /// context wins.
      Constraints : Constraint list
      /// 0 = public, 1 = private (declaring type only), 2 = internal
      Access : int }

/// A constraint in the pool, carrying what the last pass that failed to
/// discharge it was looking at.
///
/// EVERY binding solves the WHOLE file's pool, not its own share of it, so
/// a constraint that cannot yet be discharged is re-selected once per
/// binding for the rest of the file. Re-running a selection whose inputs
/// have all held still re-runs an identical failure: 3.45M of the 3.49M
/// constraint visits in a fpp.base build were exactly that.
///
/// Three inputs decide a selection, and each is cheap to compare. The
/// arguments can only move by binding a variable they were left blocked
/// on; a new INSTANCE can turn `NoInstance` into a match; and the ambient
/// givens can discharge it directly. The pruned form of an argument is
/// otherwise fixed, so while all three hold the answer is the one already
/// recorded.
type WEntry =
    { WOff : int
      WCon : Constraint
      /// variables the failed attempt was blocked on. An unbound `Link` on
      /// every one proves the pruned arguments are unchanged.
      mutable WVars : Var list
      /// the class-table generation that attempt saw. -1 means the entry
      /// has never been attempted, which always re-examines.
      mutable WInst : int
      /// the ambient givens it was tried against — an immutable list, only
      /// ever replaced wholesale, so identity is the comparison.
      mutable WGivens : Constraint list
      /// the givens SEATED at its offset. A constraint raised later at the
      /// same offset seats them if none were, and `byGiven` would then
      /// discharge this one — so the seat is an input like the rest.
      mutable WSeat : Constraint list }

/// `shared` carries generalized schemes of earlier files keyed
/// "path:offset" (and receives this file's); `aliases` carries type
/// abbreviations keyed by short name across the project.
/// `fields` is shared across the project under two keyings per field:
/// bare "fieldName" (last declaration wins, F# shadowing) and
/// "TypeName.fieldName" (for dot-access on a known record type).
let infer (path : string) (root : GreenNode) (binder : Resolve.BindResult)
          (shared : Dict<string, Scheme>) (aliases : Dict<string, Var list * Type>)
          (fields : Dict<string, FieldInfo>) (ifaces : Dict<string, (string * int) list>)
          (bases : Dict<string, Var list * Type>)
          (impls : Dict<string, string list>)
          (implTys : Dict<string, (Var list * Type) list>)
          (structTypes : Dict<string, bool>)
          (ctors : Dict<string, (int * Scheme) list>)
          (classes : Classes.Tables) : InferResult =
    let tInfer00 = monoMs ()
    let st = TypeState()
    /// The field table, INDEXED: by owner (a key up to its last dot) and by
    /// label (its last segment, an overload ordinal `#n` dropped). The record
    /// lookups — "the fields of record T", "which records declare label X" —
    /// scanned every field the project declares, once per record literal and
    /// per label: a fifth of inference on fpp.base. Built once per file, kept
    /// current by `setField`, the only way this file writes `fields`. Buckets
    /// keep insertion order, which is `dictPairs`' order — several callers
    /// take the first or the last match, and each keeps its own filter.
    let fieldsByOwner = dictNew<string, Vec<string>> ()
    let fieldsByLabel = dictNew<string, Vec<string>> ()
    let fileUnder (idx : Dict<string, Vec<string>>) (b : string) (k : string) : unit =
        match dictTryFind idx b with
        | Some v -> vecAdd v k
        | None ->
            let v = vecNew<string> ()
            vecAdd v k
            dictSet idx b v
    let indexFieldKey (k : string) : unit =
        let bare = if k.Contains "#" then k.Substring (0, k.IndexOf "#") else k
        let dot = k.LastIndexOf '.'
        (if dot > 0 then fileUnder fieldsByOwner (k.Substring (0, dot)) k)
        let bdot = bare.LastIndexOf '.'
        fileUnder fieldsByLabel (if bdot >= 0 then bare.Substring (bdot + 1) else bare) k
    for k, _ in dictPairs fields do indexFieldKey k
    let setField (k : string) (fi : FieldInfo) : unit =
        (if (dictTryFind fields k).IsNone then indexFieldKey k)
        dictSet fields k fi
    let bucketPairs (idx : Dict<string, Vec<string>>) (b : string) : (string * FieldInfo) list =
        match dictTryFind idx b with
        | Some v ->
            vecToList v |> List.choose (fun k ->
                match dictTryFind fields k with
                | Some fi -> Some (k, fi)
                | None -> None)
        | None -> []
    /// every (key, field) whose key is `<tn>.<something>` — a superset of
    /// what any "fields of record tn" filter keeps
    let fieldsOwnedBy (tn : string) : (string * FieldInfo) list = bucketPairs fieldsByOwner tn
    /// every (key, field) whose last segment is `m`
    let fieldsLabelled (m : string) : (string * FieldInfo) list = bucketPairs fieldsByLabel m
    let diags = vecNew<int * string> ()
    /// every `null` literal and the variable it was typed at, judged AFTER
    /// inference: `null` takes a fresh variable so annotation and context
    /// still flow through it, and the JUDGMENT is that the settled type must
    /// be one that has null as a value. A union, record, struct or scalar
    /// does not — `let x : DU = null` built and TRAPPED at the first match.
    let nullSites = vecNew<int * Type> ()
    /// every numeric printf hole and the variable it was typed at, judged
    /// AFTER inference like the null literals: the hole is polymorphic so
    /// any integer (or float) width fits, and the WIDTH is decided by the
    /// recorded kind at expansion — but a type outside the family entirely
    /// fell through every kind to the "?" renderer. `%d` swallowed a
    /// ByRefCell and printed a question mark.
    let numHoleSites = vecNew<int * char * Type> ()
    let opKindsRaw = vecNew<int * Type> ()
    let arrKindsRaw = vecNew<int * Type> ()
    // `for x in e` whose source type was still UNKNOWN when the loop was
    // typed — a parked dot resolves after the walk. Promoted to a real
    // marker at the end, but only if it turned out to be a list or an
    // array: the enumerator protocol needs member accesses parked DURING
    // the walk, so promoting one here would emit an array walk over a class
    /// (loop offset, collection-token offset, collection type, binder type)
    let lateLoopSources = vecNew<int * int * Type * Type> ()
    let instRaw = vecNew<int * Type list> ()
    // index expressions whose RECEIVER is an array: `a.[i] <- v` may tie the
    // value to the element type, which a member setter's shape may not
    let arrIndexTargets = dictNew<int, bool> ()
    // index sites that bound a user-defined `Item` member instead: the store
    // goes through `set_Item`, whose value parameter has the getter's type,
    // so the same tie is sound there
    let indexerTargets = dictNew<int, bool> ()
    /// Types this compilation has actually SEEN the members of. "T has no
    /// indexer" is only sayable about those: the dogfooding gate types each
    /// source with nothing resolved, where every .NET type is a bare name.
    let knownTypes = dictNew<string, bool> ()
    let defSchemes = dictNew<int, Scheme> ()
    let defTypes = vecNew<int * int * Type> ()

    let useDefs = dictNew<int, Resolve.Definition> ()
    for u in binder.Resolutions do dictSet useDefs u.UseOffset u.Def
    let defsAt = dictNew<int, Resolve.Definition> ()
    for d in binder.Definitions do dictSet defsAt d.Offset d

    let setScheme (offset : int) (sch : Scheme) : unit =
        dictSet defSchemes offset sch
        dictSet shared (path + ":" + string offset) sch

    /// The AMBIENT trail for GADT branch refinement: while a clause of a
    /// GADT match types, every binding is recorded here and rolled back on
    /// exit — `I : int -> E<int>` teaches the BRANCH that 'a = int and the
    /// equation never leaks. Shadowing `unify` routes the whole file's
    /// unification through it; None means plain unification.
    let mutable gadtTrail : Types.Trial option = None
    let unify (t1 : Type) (t2 : Type) : string option =
        Types.unifyWith gadtTrail t1 t2

    /// Instantiate the scheme of a definition. Imported schemes are deep-
    /// freshened over ALL their variables (not just quantified ones), so
    /// residual free variables — value restriction, inference gaps — can
    /// never let one file's unifications contaminate another file.
    /// Instantiate, reporting the fresh var used for each quantified var so
    /// the call site becomes a specialization demand once solving finishes.
    let instantiateTracked (sch : Scheme) : Type * Type list * Constraint list =
        if List.isEmpty sch.Quantified then sch.Body, [], sch.Constraints
        else
            let subst = dictNew<int, Type> ()
            let fresh = sch.Quantified |> List.map (fun v ->
                // keyed by the var's CURRENT representative: unification may
                // have re-pointed the recorded var since generalization —
                // including onto ANOTHER quantified var (a parked member
                // resolution retried after the snapshot). Two entries that
                // pruned together share ONE fresh copy, or the use split a
                // variable the body meanwhile proved equal.
                let k = prunedId v
                match dictTryFind subst k with
                | Some f -> f
                | None ->
                    let f = st.Fresh ()
                    dictSet subst k f
                    f)
            let rec go (t : Type) : Type =
                match prune t with
                | TVar v -> (match dictTryFind subst v.Id with Some f -> f | None -> TVar v)
                | TCon (n, args) -> TCon (n, List.map go args)
                | TFun (a, b) -> TFun (go a, go b)
                | TTuple ts -> TTuple (List.map go ts)
                | TApp (h, args) -> TApp (go h, List.map go args)
            go sch.Body, fresh, List.map (mapConstraint go) sch.Constraints

    /// Instantiate an IMPORTED scheme. Every variable is freshened, not just
    /// the quantified ones, so a residual free variable in another file's
    /// scheme can never be unified here — but the fresh counterparts of the
    /// quantified vars are still reported, because a call across a file
    /// boundary is a specialization demand exactly like a local one.
    let instantiateImported (sch : Scheme) : Type * Type list * Constraint list =
        let subst = dictNew<int, Type> ()
        let rec go (t : Type) : Type =
            match prune t with
            | TVar v ->
                (match dictTryFind subst v.Id with
                 | Some f -> f
                 | None ->
                     let f = st.Fresh ()
                     dictSet subst v.Id f
                     f)
            | TCon (c, xs) -> TCon (c, List.map go xs)
            | TFun (a, b) -> TFun (go a, go b)
            | TTuple ts -> TTuple (List.map go ts)
            | TApp (h, xs) -> TApp (go h, List.map go xs)
        let body = go sch.Body
        let cs = List.map (mapConstraint go) sch.Constraints
        let fresh =
            sch.Quantified
            |> List.map (fun v -> match dictTryFind subst v.Id with Some f -> f | None -> st.Fresh ())
        body, fresh, cs

    let schemeOfDef (d : Resolve.Definition) : Scheme option =
        if d.Path = path then dictTryFind defSchemes d.Offset
        else dictTryFind shared (d.Path + ":" + string d.Offset)

    let instantiateFor (d : Resolve.Definition) : (Type * Constraint list) option =
        if d.Path = path then
            dictTryFind defSchemes d.Offset |> Option.map st.InstantiateC
        else
            dictTryFind shared (d.Path + ":" + string d.Offset)
            |> Option.map (fun sch ->
                let subst = dictNew<int, Type> ()
                let rec go (t : Type) : Type =
                    match prune t with
                    | TVar v ->
                        (match dictTryFind subst v.Id with
                         | Some f -> f
                         | None ->
                             let f = st.Fresh ()
                             dictSet subst v.Id f
                             f)
                    | TCon (c, xs) -> TCon (c, List.map go xs)
                    | TFun (a, b) -> TFun (go a, go b)
                    | TTuple ts -> TTuple (List.map go ts)
                    | TApp (h, xs) -> TApp (go h, List.map go xs)
                go sch.Body, List.map (mapConstraint go) sch.Constraints)

    /// A use of a definition in THIS file whose scheme does not exist YET is a
    /// FORWARD reference — legal only inside a `let rec ... and` group. The
    /// variable handed out is remembered here so the binding, once typed,
    /// unifies with it. A throwaway fresh var instead left the use with a
    /// type nothing ever taught: `(payload k).IsSome` ahead of `and payload
    /// ... : int option` parked on a variable that never learned it was an
    /// option, the member never resolved, and the access reached emission as
    /// an unlowered field — a MISCOMPILE, silent under every diagnostic.
    /// The link makes the forward use monomorphic in the group, which is what
    /// F# does for a `let rec` group too.
    let forwardVars = dictNew<int, Type> ()
    let forwardVarFor (d : Resolve.Definition) : Type =
        // ONLY a `let` binding: a TYPE used in expression position (`Vec<'a>
        // (xs)` with the prelude empty) also has no scheme, and sharing one
        // variable across its uses unified a nullary construction with a
        // one-argument one.
        if d.Path <> path || d.Kind <> Resolve.DefLet then st.Fresh ()
        else
            match dictTryFind forwardVars d.Offset with
            | Some t -> t
            | None ->
                let v = st.Fresh ()
                dictSet forwardVars d.Offset v
                v

    /// Substitute specific vars (by id) with given types, freshening nothing else.
    /// Memoized on node identity so a shared sub-DAG is copied ONCE.
    let substVars (subst : Dict<int, Type>) (t : Type) : Type =
        let memo = refMapNew<Type, Type> shallowHash
        let rec go (t : Type) : Type =
            let p = prune t
            match refMapTryFind memo p with
            | Some r -> r
            | None ->
                let r =
                    match p with
                    | TVar v -> (match dictTryFind subst v.Id with Some a -> a | None -> TVar v)
                    | TCon (c, xs) -> TCon (c, List.map go xs)
                    | TFun (a, b) -> TFun (go a, go b)
                    | TTuple ts -> TTuple (List.map go ts)
                    | TApp (h, xs) -> TApp (go h, List.map go xs)
                refMapSet memo p r
                r
        go t

    let unifyAt (offset : int) (t1 : Type) (t2 : Type) : unit =
        match unify t1 t2 with
        | Some msg -> vecAdd diags (offset, msg)
        | None -> ()

    /// Nominal subtyping: is `sup` `sub` itself, an ancestor of it, or an
    /// interface it implements? Inheritance and interfaces both count.
    // `seq<'a>` IS `IEnumerable<'a>`, and arrays, lists and any type
    // implementing it genuinely are sequences
    let isSeqName (n : string) = n = "seq" || n = "IEnumerable"
    let rec isSupertypeOf (sup : string) (sub : string) : bool =
        // obj is the top type: everything widens to it
        sup = "obj" || sup = sub
        || (isSeqName sup
            && (isSeqName sub || sub = "array" || sub = "list" || sub = "List"
                || sub = "string"
                || (match dictTryFind impls sub with
                    | Some is -> is |> List.exists isSeqName
                    | None -> false)))
        // an implemented interface's OWN bases count too. An interface
        // inheriting an interface is recorded in `bases`, so the recursion
        // reaches it — a flat `List.contains` stopped at the directly
        // implemented ones, and a class implementing `IDer : IBase` did not
        // widen to IBase at all.
        || (match dictTryFind impls sub with
            | Some is -> is |> List.exists (fun i -> i = sup || isSupertypeOf sup i)
            | None -> false)
        || (match dictTryFind bases sub with
            | Some (_, bt) ->
                (match prune bt with
                 | TCon (b, _) -> isSupertypeOf sup b
                 | _ -> false)
            | None -> false)

    // (iface-side, class-side) -> the DECLARED interface instantiation to
    // unify against, or the identity pair when only the NAME relation is
    // known (the arguments then stay open and later uses pin them)
    do Types.subsumeHook <-
        Some (fun ifaceTy clsTy ->
            match prune ifaceTy, prune clsTy with
            | TCon (iname, iargs), TCon (cname, cargs) when iname <> "obj" ->
                let rec resolve (cname : string) (cargs : Type list) : (Type * Type) option =
                    // an entry whose parameter count differs is ANOTHER
                    // class sharing the bare name (two AbstractReaders):
                    // substituting nothing and unifying its RAW parameter
                    // variables bound them globally and corrupted every
                    // later use of that class
                    let viaDecl =
                        match dictTryFind implTys cname with
                        | Some entries ->
                            entries |> List.tryPick (fun (ps, ity) ->
                                match prune ity with
                                // the ARITY must match too: IOpReader<'d>
                                // and IOpReader<'s, 'd> share the bare name
                                | TCon (inm, ia) when inm = iname
                                                      && ia.Length = iargs.Length
                                                      && ps.Length = cargs.Length ->
                                    let subst = dictNew<int, Type> ()
                                    List.zip ps cargs
                                    |> List.iter (fun (pv, ca) -> dictSet subst (prunedId pv) ca)
                                    for fv in freeVars ity do
                                        if (dictTryFind subst (prunedId fv)).IsNone then
                                            dictSet subst (prunedId fv) (st.Fresh ())
                                    Some (substVars subst ity, ifaceTy)
                                | _ -> None)
                        | None -> None
                    match viaDecl with
                    | Some r -> Some r
                    | None ->
                        match dictTryFind bases cname with
                        | Some (ps, bt) when ps.Length = cargs.Length ->
                            let subst = dictNew<int, Type> ()
                            List.zip ps cargs
                            |> List.iter (fun (pv, ca) -> dictSet subst (prunedId pv) ca)
                            for fv in freeVars bt do
                                if (dictTryFind subst (prunedId fv)).IsNone then
                                    dictSet subst (prunedId fv) (st.Fresh ())
                            (match prune (substVars subst bt) with
                             | TCon (bn, bargs) -> resolve bn bargs
                             | _ -> None)
                        | _ -> None
                (match resolve cname cargs with
                 | Some r -> Some r
                 | None ->
                     // a STRING carries no type argument of its own, so the
                     // name-only answer below would leave seq<'a> open. It is
                     // a seq of CHAR and nothing else.
                     if cname = "string" && isSeqName iname then
                         Some (ifaceTy, TCon (iname, [ tChar ]))
                     // name-only knowledge: the value widens, the arguments
                     // stay the interface's own business
                     elif isSupertypeOf iname cname then Some (ifaceTy, ifaceTy)
                     else None)
            | _ -> None)

    /// The DECLARED instantiation of `target` that `t`'s class provides, walking
    /// the inheritance and interface chain and substituting the arguments at
    /// each step: a `CVal<string>` whose class says `inherit AVal<'T>` answers
    /// `AVal<string>`.
    ///
    /// Unlike `subsumeHook` this has NO NAME-ONLY FALLBACK. The hook ends with
    /// "the value widens, the arguments stay the interface's own business",
    /// which answers the parameter unified with ITSELF — fine when committing,
    /// useless in a TRIAL, where it makes every candidate of the right
    /// constructor fit. That is exactly what went wrong: both
    /// `Yield(AVal<seq<Attribute>>)` and `Yield(AVal<string>)` "fitted" a
    /// `CVal<string>` and declaration order took the first.
    let declaredAncestor (target : string) (t0 : Type) : Type option =
        let rec go (fuel : int) (t : Type) : Type option =
            if fuel <= 0 then None
            else
                match prune t with
                | TCon (cname, cargs) when cname = target -> Some (TCon (cname, cargs))
                | TCon (cname, cargs) ->
                    let step (ps : Var list) (ity : Type) : Type option =
                        if List.length ps <> List.length cargs then None
                        else
                            let subst = dictNew<int, Type> ()
                            List.zip ps cargs |> List.iter (fun (pv, ca) -> dictSet subst (prunedId pv) ca)
                            for fv in freeVars ity do
                                if (dictTryFind subst (prunedId fv)).IsNone then
                                    dictSet subst (prunedId fv) (st.Fresh ())
                            go (fuel - 1) (substVars subst ity)
                    let viaImpl =
                        match dictTryFind implTys cname with
                        | Some entries -> entries |> List.tryPick (fun (ps, ity) -> step ps ity)
                        | None -> None
                    (match viaImpl with
                     | Some r -> Some r
                     | None ->
                         match dictTryFind bases cname with
                         | Some (ps, bt) -> step ps bt
                         | None -> None)
                | _ -> None
        go 16 t0

    /// Unify an argument against a parameter, allowing the argument to be a
    /// subtype — F# inserts the upcast, and the representation is identical.
    /// a value of this type is a RAW 32-bit word at rest, so widening it to a
    /// reference needs a box the lowering has to insert
    let isRawScalarTy (t : Type) : bool =
        match prune t with
        | TCon (n, _) ->
            List.contains n [ "int"; "bool"; "char"; "byte"; "sbyte"; "int16"; "uint16"; "uint32" ]
        | _ -> false

    /// the first token of a green node — where a diagnostic about THAT
    /// sub-expression belongs, rather than at the operator or the binder
    let nodeOff (fallback : int) (g : GreenNode) : int =
        match Green.firstTokenWhere (fun _ -> true) (GNode g) with
        | Some t -> t.Offset
        | None -> fallback

    let isObjTy (t : Type) : bool =
        match prune t with TCon ("obj", _) -> true | _ -> false

    let rec unifyArg (offset : int) (paramTy : Type) (argTy : Type) : unit =
        match prune paramTy, prune argTy with
        | TCon (p, pa), TCon (a, aa) when p <> a && isSupertypeOf p a ->
            // widening: the positional pairing is right whenever the
            // subtype passes its parameters straight through (list -> seq),
            // and it is TRIED first so those keep their exact old path. A
            // reader's own parameter is the ELEMENT while IOpReader's is
            // the DELTA — there the pairs cannot unify, and the class's
            // DECLARED instantiation of the supertype carries the real
            // argument mapping instead.
            let resolved =
                match Types.subsumeHook with
                | Some hook -> hook (TCon (p, pa)) (TCon (a, aa))
                | None -> None
            (match resolved with
             | Some (da, db) -> unifyAt offset da db
             | None -> ())
            // the positional pairing still applies wherever it fits — it is
            // what a subtype passing its parameters straight through relies
            // on; after the declared-instantiation unify it is a no-op there
            let strictFit =
                pa.Length = aa.Length
                && List.forall2 (fun x y -> (Types.unifyTrial false x y).IsNone) pa aa
            // the elements may need to widen THEMSELVES:
            // `array<array<string>>` reaches `seq<seq<'a>>` only if the inner
            // array widens to the inner seq, which plain unification refuses
            let widenFit =
                pa.Length = aa.Length
                && List.forall2 (fun x y ->
                       match prune x, prune y with
                       | TCon (px, _), TCon (ax, _) -> px <> ax && isSupertypeOf px ax
                       | _ -> false) pa aa
            if strictFit then
                List.iter2 (unifyAt offset) pa aa
            elif widenFit then
                List.iter2 (unifyArg offset) pa aa
            // ONLY the built-in container widenings, where the element is
            // passed straight through and so MUST pair. A user class reaching
            // seq through `impls`, or any class widening to an interface, is
            // the IOpReader shape instead: its own parameter is the ELEMENT
            // while the interface's is the DELTA, they cannot pair, and the
            // declared instantiation above carries the real mapping.
            elif isSeqName p && (a = "list" || a = "List" || a = "array" || isSeqName a)
                 && pa.Length = aa.Length && not (List.isEmpty pa) then
                // The NAMES widen but the arguments cannot: `list<int>` is
                // not a `seq<string>`. isSupertypeOf answers on constructor
                // names ALONE, so without this the element mismatch was
                // dropped in silence — `String.concat "," [ 1; 2; 3 ]`
                // type-checked and rendered three EMPTY strings where F#
                // rejects the call outright.
                //
                // Reported HERE rather than by unifying the two whole types:
                // that path re-enters this same widening and succeeds again,
                // so it would say nothing. Only the SAME-ARITY case — a
                // `string` widening to `seq<char>` pairs nothing positionally
                // and the declared-instantiation hook above carries it.
                vecAdd diags
                    (offset,
                     "type mismatch: " + Types.typeString (prune paramTy)
                     + " vs " + Types.typeString (prune argTy))
        // a multi-argument member packs its arguments into a tuple, and each
        // POSITION widens independently — `M(cmp, leaf)` against
        // `(IEqualityComparer * SetNode)` must accept a MapLeaf second
        | TTuple ps, TTuple has when ps.Length = has.Length ->
            List.iter2 (unifyArg offset) ps has
        // a function RESULT is read-only, so it widens covariantly — which
        // is also all that `#IOpReader<...>` in a declared callback result
        // needs, since the flexible marker itself is dropped at parse
        | TFun (p1, r1), TFun (p2, r2) ->
            // the domain the same way round as the trial above: the ARGUMENT's
            // may be a SUPERTYPE of the parameter's, because the callee only
            // ever passes the parameter's own type
            (match prune p1, prune p2 with
             | TCon (n1, _), TCon (n2, _) when n1 <> n2 && isSupertypeOf n2 n1 -> ()
             | _ -> unifyAt offset p1 p2)
            unifyArg offset r1 r2
        | _ -> unifyAt offset paramTy argTy

    /// Unify a MEMBER's type against the type its use demands, letting each
    /// argument position widen: `Outputs.Remove x` passes the class where the
    /// declaration says the interface, exactly as F# inserts the upcast.
    let rec unifyMemberAt (offset : int) (demanded : Type) (memT : Type) : unit =
        match prune demanded, prune memT with
        | TFun (dArg, dRes), TFun (mArg, mRes) ->
            unifyArg offset mArg dArg
            unifyMemberAt offset dRes mRes
        | _ -> unifyAt offset demanded memT

    /// The name of a type at its instantiation. A name still mentioning a
    /// type variable (`Pair$<#7.int>`) marks code that is itself generic:
    /// stamping that code substitutes the variable and fixes the layout.
    /// Only a STRUCT type is named per instantiation. A reference type's
    /// fields are uniform whatever it is instantiated at, so stamping it
    /// would buy nothing and only split the type.
    let instName (t : Type) : string =
        match prune t with
        | TCon (n, args) when not (List.isEmpty args) && (dictTryFind structTypes n) = Some true ->
            typeConName t
        | TCon (n, _) -> n
        | other -> typeConName other

    let recordDef (t : Token) (ty : Type) : unit =
        vecAdd defTypes (t.Offset, strLen t.Text, ty)

    // ---- deferred dot-access resolution -----------------------------------
    // `x.M` is meaningless until x's type is known, and that can happen long
    // after the access is first seen (a later call fixes the parameter, say).
    // Every access therefore returns a fresh variable immediately and parks
    // here; the parked set is retried to fixpoint once the file is inferred.
    let mutable pendingStructAttr = false
    let mutable pendingAbstractAttr = false
    /// member signatures seen in the CURRENT type-declaration block, for
    /// the duplicate check — reset per TypeDecl
    let mutable curBlockMemberSigs = dictNew<string, int> ()
    /// types declared [<AbstractClass>] — constructing one is an error
    let abstractTypes = dictNew<string, bool> ()
    /// "Type.Member" for every member a type supplies a BODY for — a
    /// `default`, an `override`, or a plain concrete member. An abstract
    /// slot with a body here is already filled, so a derived class need not
    /// fill it again.
    let concreteMembers = dictNew<string, bool> ()
    // Both facts are needed by OTHER files too — a class declared abstract in
    // one file is constructed in another, a base with a `default` is
    // inherited across files — so they also ride the project-wide interface
    // table, like the `$union:` case lists: `$abstract:<Type>` (present = abstract)
    // and `$concrete:<Type>` (the members it supplies a body for).
    let isAbstractType (tn : string) : bool =
        (dictTryFind abstractTypes tn).IsSome || (dictTryFind ifaces ("$abstract:" + tn)).IsSome
    let concreteOf (tn : string) : string list =
        match dictTryFind ifaces ("$concrete:" + tn) with
        | Some ms -> List.map fst ms
        | None -> []
    let memberSitesRaw = vecNew<int * string> ()
    /// the same sites by offset, in insertion order: a call head with no
    /// local signature looked its owner up by SCANNING every member site of
    /// the file so far — a list copy and a walk per such call, quadratic in
    /// the file
    let memberSitesAt = dictNew<int, Vec<string>> ()
    let addMemberSite (site : int * string) : unit =
        vecAdd memberSitesRaw site
        let (o, tn) = site
        match dictTryFind memberSitesAt o with
        | Some v -> vecAdd v tn
        | None ->
            let v = vecNew<string> ()
            vecAdd v tn
            dictSet memberSitesAt o v
    let fieldOwnersRaw = vecNew<int * string> ()
    let pendingOwners = vecNew<int * Type> ()
    /// dot accesses that bound to a plain DATA field (a record or DU field,
    /// never a member with a body). Assigning to one is as safe to unify
    /// through as assigning to a variable — see the `assign` case.
    let recordFieldTargets = dictNew<int, bool> ()
    /// field-ident offset -> the record type it resolved to, for the
    /// assignment mutability check
    let recordFieldOwnerAt = dictNew<int, string> ()
    /// a field assignment whose target had no owner yet when it was typed —
    /// its dot parked — checked again once the end passes have placed it
    let pendingMutChecks = vecNew<int * string> ()
    /// definition offsets of `let mutable` binders (this file) — the only
    /// idents `<-` may target
    let mutableLets = dictNew<int, bool> ()
    /// dot-use offsets that reached a member THROUGH THE TYPE (`C.S`) or a
    /// synthetic static park — a static member resolved at any OTHER dot
    /// offset was called through a value, which F# rejects
    let staticAccessOk = dictNew<int, bool> ()

    /// Constructor offsets registered by `predeclareCtor`. Those schemes are
    /// PROVISIONAL — built from their own fresh variables so a body typed
    /// before the declaration has something to call — and the real
    /// registration REPLACES them. Kept, they decide overloads with a
    /// quantification that is not the declaration's: `MapExt<'K,'V>(comparer,
    /// root)` unified its comparer with 'K ("the type IComparer<'a> would
    /// contain itself"), and the type-token/`new`-keyword choice for the
    /// ctor's site read a non-empty table where the real one is empty.
    let predeclaredCtorOffsets = dictNew<int, bool> ()
    /// The constructors of `name` that a real declaration registered.
    let realCtors (ctorsTbl : Dict<string, (int * Scheme) list>) (name : string) : (int * Scheme) list =
        match dictTryFind ctorsTbl name with
        | Some l -> l |> List.filter (fun (o, _) -> (dictTryFind predeclaredCtorOffsets o) <> Some true)
        | None -> []

    let ctorSitesRaw = vecNew<int * int> ()
    /// record literals, resolved after solving so the instantiation is known
    let pendingRecords = vecNew<int * Type> ()
    let pendingDots = vecNew<int * Type * Type * string> ()
    /// `when 'B :> IFace` — the subtype bound, by the variable's id: member
    /// access on the bounded variable resolves through the interface
    let subtypeBounds = dictNew<int, string> ()

    // ---- the class layer's POOL — ahead of dot resolution, which feeds it.
    // Wanted constraints accumulate as inference proceeds and are solved to
    // fixpoint. Anything still unsolved when a binding generalizes becomes
    // part of its scheme — the caller inherits the obligation.
    let mutable wanted : WEntry list = []
    /// constraints the enclosing binding DECLARED (`when Num<'a>`); a wanted
    /// entailed by one of these is already discharged
    let mutable givens : Constraint list = []
    /// true while a CLASS MEMBER body is inferred. A member has no
    /// constraint-carrying scheme for its class' variables, so a constraint
    /// raised there must commit eagerly — a let body's constraint defers on
    /// an open match and rides the scheme to the stamp instead.
    let mutable inMemberBody = false
    /// the offsets whose constraints were raised inside a member body
    let eagerSeats = dictNew<int, bool> ()

    /// the givens in scope when a wanted was raised, by its offset: a
    /// wanted born in an instance body often RESOLVES late (its operands
    /// come from parked field reads), long after the ambient givens are
    /// gone — kept here, the context's associated-type equalities
    /// (`Mul<'a,'a> = 'a` from Num) still discharge it, the operators
    /// decorate with the instance's own variable, and the stamp rewrites
    /// them to TYPED instructions instead of runtime dispatch
    let seatGivens = dictNew<int, Constraint list> ()

    /// A fresh pool entry. `WInst = -1` marks it never attempted, so the
    /// next pass examines it whatever the generations say.
    let mkW (offset : int) (c : Constraint) : WEntry =
        { WOff = offset; WCon = c; WVars = []; WInst = -1; WGivens = []; WSeat = [] }

    let seatOf (offset : int) : Constraint list =
        match dictTryFind seatGivens offset with
        | Some g -> g
        | None -> []

    /// Record what an attempt that could not discharge `e` was looking at.
    /// Only the outcomes that change NOTHING may mark: a deferral, an
    /// ambiguity that is not yet ground, a missing instance for arguments
    /// that are not yet ground. Anything that unifies, improves or reports
    /// has had an effect, and re-running it is not a no-op.
    let markBlocked (e : WEntry) : unit =
        e.WInst <- Classes.instGeneration ()
        e.WGivens <- givens
        e.WSeat <- seatOf e.WOff
        e.WVars <-
            List.collect freeVars e.WCon.Args
            @ List.collect (fun (_, t) -> freeVars t) e.WCon.Assoc

    let stillBlocked (e : WEntry) : bool =
        e.WInst >= 0
        && e.WInst = Classes.instGeneration ()
        && System.Object.ReferenceEquals (e.WGivens, givens)
        && System.Object.ReferenceEquals (e.WSeat, seatOf e.WOff)
        && e.WVars |> List.forall (fun v -> v.Link.IsNone)
    /// projection constraints minted by `C<args>.Assoc` in TYPE position —
    /// an instance declaration drains the ones minted while its assoc
    /// types were read into its OWN context, so every use re-poses them
    let projCons = vecNew<Constraint> ()
    /// every class NAME a written `when` clause used, validated once the
    /// file's own classes are all declared: an unknown one used to pass
    /// silently and surface as `no instance` at every distant use
    let writtenConNames = vecNew<int * string> ()

    /// AN ASSOCIATED TYPE IS A FUNCTION OF THE CLASS ARGUMENTS. Instance
    /// selection is unique, so `Mul<'a,'b>.Result` names ONE type for a given
    /// 'a and 'b — but every constraint mints a fresh result variable, and
    /// nothing brought two of them together while the arguments were still
    /// variables. The body of `instance Mul<M33<'a>, V3<'b>>` typed its nine
    /// products at nine unrelated variables and its six additions at six more,
    /// and the stamp — which can only substitute what the head names — left
    /// every one symbolic in the clone: `+@#18231` markers the linear backend
    /// has no runtime dispatch for, beside a `{V3$<#18218>|...}` literal at no
    /// known element type. A float matrix times a float vector built a V3 of
    /// nothing, and the program trapped in the collector.
    ///
    /// The key renders arguments IDENTITY-PRECISELY (`dumpTy` prints a variable
    /// by id; `typeString` would collapse two different 'a into one key and
    /// merge constraints that are not the same), so two entries share a key
    /// only when they really are the same constraint.
    let assocPin = dictNew<string, (string * Type) list> ()
    let pinAssoc (c : Constraint) : unit =
        if not (List.isEmpty c.Assoc) then
            let k = c.Class + "|" + String.concat "," (List.map Classes.dumpTy c.Args)
            match dictTryFind assocPin k with
            | Some prev ->
                for n, ty in c.Assoc do
                    match prev |> List.tryFind (fun (an, _) -> an = n) with
                    // failures are left to the ordinary discharge to report:
                    // this rule only brings together what selection would have
                    // to agree on anyway, and an error here would name an
                    // arbitrary one of the two sites for a mistake that belongs
                    // to neither
                    | Some (_, pt) -> (match unify ty pt with _ -> ())
                    | None -> ()
            | None -> dictSet assocPin k c.Assoc

    let addWanted (offset : int) (c : Constraint) : unit =
        if inMemberBody then dictSet eagerSeats offset true
        if not (List.isEmpty givens) && (dictTryFind seatGivens offset).IsNone then
            dictSet seatGivens offset givens
        pinAssoc c
        wanted <- wanted @ [ mkW offset c ]

    let isGround (c : Constraint) : bool = List.isEmpty (List.collect freeVars c.Args)

    /// Discharge a wanted against the declared context, if the context
    /// entails it. Returns the associated-type bindings the given fixes.
    /// A given matches by UNIFICATION, not equality: `Num<'a>` entails
    /// `Sub<'a,'a> = 'a`, and the wanted from `x - One` is `Sub<'a, ?v>` —
    /// the match must tie ?v to 'a, or ?v numeric-defaults to int behind
    /// the given's back and the float stamp unboxes an int One. Rigid
    /// variables stay rigid in the trial, so a given never matches by
    /// GROUNDING the binding's own parameter.
    let givenMatch (gs : Constraint list) (c : Constraint) : (string * Type) list option =
        gs
        |> List.collect (Classes.entailed classes)
        |> List.tryPick (fun g ->
            if Classes.sameHead g c then Some g.Assoc
            // DISABLED pending the wasm-linear temp-rooting fix: with this
            // on, prelude generics type CORRECTLY (`x - One` keeps 'a, so
            // float stamps stop unboxing an int One) — but the changed
            // emission shape surfaces a latent wasm-linear hazard (a ref
            // TEMP across an allocating subexpression is un-rooted; named
            // locals are Slotted, temporaries are not) and the 16 MB
            // self-host traps in ToString->concat->str_cat. Re-enable
            // together with temp rooting; the guarded shape below is
            // correct (shared-variable gate, rigid trial).
            elif g.Class = c.Class && g.Args.Length = c.Args.Length
                 // only when the given and the wanted already SHARE a
                 // variable: `Sub<'a,'a> = 'a` completing `Sub<'a, ?v>` is
                 // the given finishing its own entanglement. A fully
                 // concrete given capturing `Ordered<?v>` would be a pure
                 // guess — the first matching given won over whatever
                 // instance selection would have chosen once ?v grounded
                 // (14 wrong string-vs-int bindings in the self-host).
                 && (let gvs =
                         g.Args |> List.collect freeVars
                         |> List.map (fun v -> v.Id) |> Set.ofList
                     not (Set.isEmpty gvs)
                     && (c.Args |> List.collect freeVars
                         |> List.exists (fun v -> Set.contains v.Id gvs)))
                 && (Types.unifyTrial true (TTuple g.Args) (TTuple c.Args)).IsNone then
                List.iter2 (fun ga ca -> unify ga ca |> ignore) g.Args c.Args
                Some g.Assoc
            else None)
    let byGiven (c : Constraint) : (string * Type) list option = givenMatch givens c
    /// computation-expression offset -> the builder expression's type. Only
    /// the PROBE pass fills this: by the time the rewrite has run there is
    /// no CompExpr left to see.
    let compBuildersRaw = vecNew<int * Type> ()
    let compValuesRaw = vecNew<int> ()
    let customOpsRaw = vecNew<string * string * string> ()
    /// offsets of bare body expressions that turned out to have NO value —
    /// statements, not implicit yields
    let compStmtsRaw = vecNew<int> ()
    /// What a comprehension YIELDS, by the offset of the `yield` / `yield!` /
    /// `->` token that produced it, and whether it was a `yield!` (whose
    /// operand is a whole collection, not one element). A `for` types as
    /// unit, so without this the list's element type stayed a free variable:
    /// `[ for i in xs -> i * 10 ]` had element `'a`, and `List.sum` of it
    /// stamped its Num instance at `$ref` and trapped.
    let compYieldAt = dictNew<int, Type * bool> ()

    /// A body item with no computation keyword of its own: the only kind
    /// whose reading depends on its type.
    let isBareCompItem (m : GreenNode) : bool =
        let kws =
            m.Children
            |> List.choose (fun c -> match c with GToken t when t.Kind = Keyword -> Some t.Text | _ -> None)
        not (List.contains "let" kws) && not (List.contains "use" kws)
        && not (List.contains "do" kws) && not (List.contains "and" kws)
        && not (List.contains "yield" kws) && not (List.contains "return" kws)
        && m.NodeKind <> ForExpr && m.NodeKind <> WhileExpr
        && m.NodeKind <> IfExpr && m.NodeKind <> MatchExpr && m.NodeKind <> TryExpr
    /// `downcast`/`upcast` sites: the target type is only known once the
    /// surrounding expression has been solved
    let pendingCasts = vecNew<int * Type> ()
    let pendingBaseInsts = vecNew<int * Type> ()
    /// `a.[i]` whose receiver was still a variable when the walk reached it —
    /// which is every index into the result of a PARKED dot access, e.g.
    /// `(s.Split ':').[0]`. Retried once the dot fixpoint has run.
    // head offset, receiver, result, bracket offset, index type — the last two
    // are what a user-defined `Item` needs to bind once the receiver settles
    let pendingIndex = vecNew<int * Type * Type * int * Type> ()

    /// Register a member's FieldInfo. A second declaration under the same
    /// name is an OVERLOAD: it keeps its own entry under an ordinal suffix
    /// ("HashMap.CopyTo#2"), assigned in declaration order — the same order
    /// the resolver assigns, so the two suffixes name the same definition.

    /// a STATIC member's definition -> its owner type, so a bare use of an
    /// `[<AutoOpen>]` type's static can be selected like `Type.Member`
    let staticMemberOwner = dictNew<string * int, string> ()
    /// the bare overloaded statics that parked (see the IdentExpr arm)
    let bareStaticParked = dictNew<int, bool> ()
    let mutable bareStaticLive = 0

    let registerField (key : string) (fi : FieldInfo) : unit =
        dictSet knownTypes fi.TypeName true
        (match fi.DefKey with
         | Some dk when fi.IsStatic -> dictSet staticMemberOwner dk fi.TypeName
         | _ -> ())
        // a MEMBER may not take a record FIELD's name. Accepted, `member
        // r.Name = r.Name` resolved its own body's `r.Name` to the MEMBER
        // and the program hung in it at run time — F# rejects the
        // declaration, and the field entry (DefKey = None) is right here to
        // ask. The member's own key token is the blame offset.
        (match fi.DefKey, dictTryFind fields key with
         | Some (dp, doff), Some prior when
               prior.DefKey.IsNone && prior.TypeName = fi.TypeName && dp = path
               && not (key.Contains ".get_") && not (key.Contains ".set_") ->
             vecAdd diags
                 (doff,
                  "a member may not have the same name as a field of "
                  + fi.TypeName + ": the name '" + key + "' already denotes the field")
         | _ -> ())
        // A second entry keyed by the DEFINITION, so a use site that resolved
        // to the definition (a static member through its type, say) can ask
        // how many arguments it may leave off without knowing the receiver.
        // `fields` is the project-wide table, so this crosses files.
        (match fi.DefKey with
         | Some (dp, doff) when fi.Optionals > 0 || not (List.isEmpty fi.ParamNames) ->
             setField ("$sig:" + dp + ":" + string doff) fi
         | _ -> ())
        if (dictTryFind fields key).IsNone then setField key fi
        else
            let mutable k = 2
            while (dictTryFind fields (key + "#" + string k)).IsSome do k <- k + 1
            setField (key + "#" + string k) fi

    // ---- builtin members on `string` --------------------------------------
    // F# code says `name.StartsWith "$<"`, so F++ has to mean it. A string is
    // a primitive with no class to hang members on, so the surface is
    // registered here and emitted through the $str primitives. It is a
    // BOUNDED set, derived from what the compiler's own sources actually
    // call — not the beginning of general extension members on builtins
    // (see DIVERGENCES.md).
    //
    // Overloads use the ordinal mechanism: the second Substring is
    // "string.Substring#2", chosen by the shape the use site was
    // constrained to, exactly like a user-declared overload set.
    let registerStringMembers () =
        if (dictTryFind fields "string.Substring").IsNone then
            let m (ty : Type) =
                { TypeName = "string"; Params = []; Quantified = []
                  FieldType = ty; DefKey = None; IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
            let strArr = TCon ("array", [ tString ])
            let charArr = TCon ("array", [ tChar ])
            // the 1-arg form first: ordinal order IS declaration order
            registerField "string.Substring" (m (TFun (tInt, tString)))
            registerField "string.Substring" (m (TFun (TTuple [ tInt; tInt ], tString)))
            registerField "string.StartsWith" (m (TFun (tString, tBool)))
            registerField "string.EndsWith" (m (TFun (tString, tBool)))
            registerField "string.Contains" (m (TFun (tString, tBool)))
            registerField "string.IndexOf" (m (TFun (tString, tInt)))
            registerField "string.IndexOf" (m (TFun (tChar, tInt)))
            registerField "string.IndexOf" (m (TFun (TTuple [ tString; tInt ], tInt)))
            registerField "string.LastIndexOf" (m (TFun (tChar, tInt)))
            registerField "string.LastIndexOf" (m (TFun (tString, tInt)))
            registerField "string.Split" (m (TFun (tChar, strArr)))
            registerField "string.Replace" (m (TFun (TTuple [ tString; tString ], tString)))
            registerField "string.Trim" (m (TFun (tUnit, tString)))
            registerField "string.TrimEnd" (m (TFun (charArr, tString)))
            registerField "string.TrimStart" (m (TFun (charArr, tString)))
            // .NET has both; the runtime normalises a single char into a set
            registerField "string.TrimStart" (m (TFun (tChar, tString)))
            registerField "string.TrimEnd" (m (TFun (tChar, tString)))
            registerField "string.ToUpper" (m (TFun (tUnit, tString)))
            registerField "string.ToLower" (m (TFun (tUnit, tString)))
            registerField "string.PadLeft" (m (TFun (tInt, tString)))
            registerField "string.PadRight" (m (TFun (tInt, tString)))
            registerField "string.ToCharArray" (m (TFun (tUnit, charArr)))
            registerField "string.Insert" (m (TFun (TTuple [ tInt; tString ], tString)))
            registerField "string.Remove" (m (TFun (tInt, tString)))
            registerField "string.Remove" (m (TFun (TTuple [ tInt; tInt ], tString)))
            // .NET's other overloads of these three. The ordinals are
            // positional, so a use site picks by the shape it was
            // constrained to — keep these together and in this order, since
            // Lower routes them to the prelude by ordinal.
            registerField "string.Trim" (m (TFun (charArr, tString)))        // #2
            registerField "string.Split" (m (TFun (charArr, strArr)))        // #2
            registerField "string.Split" (m (TFun (tString, strArr)))        // #3
            registerField "string.StartsWith" (m (TFun (tChar, tBool)))
            registerField "string.EndsWith" (m (TFun (tChar, tBool)))
            registerField "string.Contains" (m (TFun (tChar, tBool)))
    registerStringMembers ()

    // ---- `ToString ()` on a primitive -------------------------------------
    // Every .NET value has one, and F# code reaches for it beside `string x`.
    // A primitive has no class to hang it on, so it is registered here and
    // lowered to the SAME conversion `string x` is — which is what .NET's
    // ToString answers for each of these.
    let registerToString () =
        for tn in [ "int"; "int32"; "int64"; "uint32"; "uint64"; "int16"; "uint16"
                    "byte"; "sbyte"; "nativeint"; "unativeint"
                    "float"; "float32"; "bool"; "char"; "string" ] do
            if (dictTryFind fields (tn + ".ToString")).IsNone then
                registerField (tn + ".ToString")
                    { TypeName = tn; Params = []; Quantified = []
                      FieldType = TFun (tUnit, tString); DefKey = None; IsStatic = false
                      Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
    registerToString ()

    // ---- builtin members on `option` --------------------------------------
    // F# code says `d.IsSome`, so F++ has to mean it. These COULD be written
    // as ordinary members on the prelude's `Option` DU — that compiles — but
    // a member on a generic DU is stamped per instantiation, and `option` is
    // instantiated at nearly every type in the compiler: doing it that way
    // took the 20-file self-emit from 115s/0.6GB to over 30min/30GB. They are
    // properties of the TAG, identical at every element type, so they belong
    // here and lower to a match instead (see DIVERGENCES.md).
    let registerOptionMembers () =
        if (dictTryFind fields "Option.IsSome").IsNone then
            // `Value` reads the payload, so its type IS the receiver's type
            // argument: one parameter, substituted per use site
            let elem = match st.Fresh () with TVar v -> v | _ -> failwith "fresh"
            let m (ty : Type) =
                { TypeName = "Option"; Params = [ elem ]; Quantified = []
                  FieldType = ty; DefKey = None; IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
            registerField "Option.IsSome" (m tBool)
            registerField "Option.IsNone" (m tBool)
            registerField "Option.Value" (m (TVar elem))
        // ValueOption carries the same three. Without them `v.IsNone`
        // type-checked through the forced dot pass and trapped at run time.
        if (dictTryFind fields "ValueOption.IsSome").IsNone then
            let velem = match st.Fresh () with TVar v -> v | _ -> failwith "fresh"
            let vm (ty : Type) =
                { TypeName = "ValueOption"; Params = [ velem ]; Quantified = []
                  FieldType = ty; DefKey = None; IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
            registerField "ValueOption.IsSome" (vm tBool)
            registerField "ValueOption.IsNone" (vm tBool)
            registerField "ValueOption.Value" (vm (TVar velem))
    registerOptionMembers ()

    // ---- `.contents` on a ref cell ----------------------------------------
    // F# spells the payload both `r.Value` and `r.contents`. The cell holds
    // ONE field; the second name is registered here and Lower reads it as
    // `Value`. Without this the access typed against nothing, and reached
    // emission as a bare field — a trap with no diagnostic.
    let registerRefMembers () =
        if (dictTryFind fields "ByRefCell.contents").IsNone then
            let elem = match st.Fresh () with TVar v -> v | _ -> failwith "fresh"
            let fi =
                { TypeName = "ByRefCell"; Params = [ elem ]; Quantified = []
                  FieldType = TVar elem; DefKey = None; IsStatic = false
                  Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
            registerField "ByRefCell.contents" fi
            // and it is MUTABLE, the way `Value` is: `r.contents <- v`
            registerField "$mut:ByRefCell.contents" fi
    registerRefMembers ()

    // ---- builtin members on `list` ----------------------------------------
    // Same argument as `option`: F# code says `xs.IsEmpty`, and these are
    // properties of the cons CELL, identical at every element type. A member
    // on the generic list would be stamped per element type for nothing.
    let registerListMembers () =
        if (dictTryFind fields "list.IsEmpty").IsNone then
            let elem = match st.Fresh () with TVar v -> v | _ -> failwith "fresh"
            let m (ty : Type) =
                { TypeName = "list"; Params = [ elem ]; Quantified = []
                  FieldType = ty; DefKey = None; IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
            registerField "list.IsEmpty" (m tBool)
            registerField "list.Length" (m tInt)
            registerField "list.Head" (m (TVar elem))
            registerField "list.Tail" (m (tList (TVar elem)))
    registerListMembers ()

    /// A member's overload set, with the ordinal that reaches each entry
    /// (0 = the plain key).
    /// source spans of every declaration of a type (the declaration and
    /// its extensions): what a PRIVATE member's accessibility is judged
    /// against — by the USE's offset, so deferred (retry-loop) resolution
    /// judges the original site, not whatever is being inferred later
    let ownerRanges = dictNew<string, (int * int) list> ()
    let memberVisible (offset : int) (fi : FieldInfo) : bool =
        fi.Access <> 1
        || (match dictTryFind ownerRanges fi.TypeName with
            | Some rs -> rs |> List.exists (fun (lo, hi) -> offset >= lo && offset <= hi)
            | None -> false)

    let fieldCandidates (key : string) : (int * FieldInfo) list =
        match dictTryFind fields key with
        | None -> []
        | Some first ->
            let rest =
                List.unfold
                    (fun k ->
                        match dictTryFind fields (key + "#" + string k) with
                        | Some fi -> Some ((k, fi), k + 1)
                        | None -> None)
                    2
            (0, first) :: rest

    /// Could a member of this type serve a use already constrained to that
    /// shape? Purely structural and non-committing — this picks among
    /// OVERLOADS, and a trial unification would corrupt the losers. Any
    /// variable is a wildcard; only concrete structure discriminates, which
    /// is exactly what overloads differ by (a struct tuple against a ref
    /// tuple, one arity against another).
    /// `strict` refuses the supertype allowance: `Equals : obj -> bool`
    /// fits EVERY call once obj widens, so exact fits must outrank widened
    /// ones or the most general overload always wins.
    let rec shapeFits (strict : bool) (cand : Type) (actual : Type) : bool =
        match prune cand, prune actual with
        | TVar _, _ | _, TVar _ -> true
        | TCon (c, ca), TCon (a, aa) ->
            (c = a || (not strict && isSupertypeOf c a))
            && (ca.Length <> aa.Length || List.forall2 (shapeFits strict) ca aa)
        | TFun (a1, b1), TFun (a2, b2) -> shapeFits strict a1 a2 && shapeFits strict b1 b2
        | TTuple xs, TTuple ys -> xs.Length = ys.Length && List.forall2 (shapeFits strict) xs ys
        | _ -> false

    /// The type an overloaded member access is being asked for, keyed by its
    /// name token. Set by the application that surrounds it, for the length
    /// of typing that head and no longer.
    ///
    /// It informs the CHOICE and nothing else. The chosen member is still
    /// unified with the access's own result the way it always was, because
    /// that unification widens arguments — `hs.UnionWith [ 5; 6 ]` passes a
    /// list where a seq is declared — and a demand unified directly would
    /// refuse it.
    /// (offset, demanded type, SYNTACTIC argument count). The count is what
    /// separates `d.TryGetValue v` from `d.TryGetValue (k, &v)` when v's
    /// type is still a variable: one written element means the out-parameter
    /// VIEW, the full count means the .NET signature — exactly F#'s rule.
    let mutable dotDemand : (int * Type * int * int) option = None

    /// The TUPLE VIEW of a member whose last parameter is an out. F#
    /// synthesizes one for every such method — `d.TryGetValue k` returns
    /// `(found, value)` — so a library writes the .NET signature and calls it
    /// either way. Returns the view and the out parameter's type name, which
    /// is what lowering needs to make the cell.
    let outView (t : Type) : (Type * string) option =
        let nameOf (o : Type) =
            match prune o with
            | TCon (n, _) -> n
            | _ -> "?"
        match prune t with
        | TFun (dom, res) ->
            (match prune dom with
             | TTuple ps when List.length ps >= 2 ->
                 (match prune (List.item (List.length ps - 1) ps) with
                  | TCon ("ByRefCell", [ o ]) ->
                      let rest = ps |> List.take (List.length ps - 1)
                      let d2 = match rest with [ one ] -> one | many -> TTuple many
                      Some (TFun (d2, TTuple [ res; o ]), nameOf o)
                  | _ -> None)
             | TCon ("ByRefCell", [ o ]) -> Some (TFun (tUnit, TTuple [ res; o ]), nameOf o)
             | _ -> None)
        | _ -> None

    /// Try to bind one dot-access. Returns false only when the receiver type
    /// is still unknown — i.e. when retrying later could learn something.
    let rec tryResolveDotCore (force : bool) (offset : int) (recvTy : Type) (result : Type) (name : string) : bool =

        // members are inherited: walk up the base chain to the type that
        // actually declares this one, and bind to THAT declaration
        // Walk to the type that declares this member, carrying the receiver's
        // type arguments up through each `inherit` so a generic base is
        // instantiated the way the derived class instantiated it.
        // Types are keyed by BARE NAME, so `IAdaptiveValue` and
        // `IAdaptiveValue<'T>` share one entry and the generic one's
        // `inherit IAdaptiveValue` can make a type its own base. The record
        // below refuses the self-edge; this refuses every longer cycle, and
        // costs one set on a walk that is a handful of links deep.
        let seenOwners = dictNew<string, bool> ()
        let rec declaringOwner (tn : string) (args : Type list) : ((int * FieldInfo) list * string * Type list) option =
            if (dictTryFind seenOwners tn).IsSome then None else
            dictSet seenOwners tn true
            match fieldCandidates (tn + "." + name)
                  |> List.filter (fun (_, fi) -> memberVisible offset fi) with
            | (_ :: _) as cs -> Some (cs, tn, args)
            | [] ->
                match dictTryFind bases tn with
                | Some (ps, baseTy) ->
                    let subst = dictNew<int, Type> ()
                    if ps.Length = args.Length then
                        List.zip ps args |> List.iter (fun (pv, a) -> dictSet subst (prunedId pv) a)
                    (match prune (substVars subst baseTy) with
                     | TCon (bn, bargs) -> declaringOwner bn bargs
                     | _ -> None)
                | None ->
                    // an EXTENSION member on an interface the receiver
                    // implements (`type IAdaptiveObject with member
                    // x.MarkOutdated ...`) declares through the interface;
                    // without this hop the access fell to the by-name field
                    // lookup, which types fine and records nothing — and
                    // emission then read an unknown FIELD
                    // NOT for the enumerator protocol: the for-in lowering
                    // has its own resolution for those, and binding them here
                    // broke `for e in x` over a class enumerated another way
                    if name = "GetEnumerator" || name = "MoveNext" || name = "Current" || name = "Dispose" then None else
                    match dictTryFind impls tn with
                    | Some ifs ->
                        ifs |> List.tryPick (fun i ->
                            match fieldCandidates (i + "." + name)
                                  |> List.filter (fun (_, fi) -> memberVisible offset fi) with
                            | (_ :: _) as cs -> Some (cs, i, [])
                            | [] -> None)
                    | None -> None
        // Instantiating the member's own scheme (rather than substituting
        // into its type) is what turns the use into a specialization demand:
        // a generic class' members must be stamped per element type just
        // like a generic function's.
        // Only when the member is declared on the receiver's OWN type: for an
        // inherited member the declared self is the base, and unifying it
        // with the receiver would demand a subtyping the unifier has no
        // notion of. Type arguments are unified, never the nominal head.
    /// OPTIONAL-JOIN at a member demand: the written tuple may be SHORTER
        /// than the parameters — trailing Option parameters absorb the
        /// difference, exactly as the local-sig join does; Lower reads the same
        /// "$optargs" marker at the application offset.
        let optJoinDemand (memT : Type) (demanded : Type) (appOff : int option) (result : Type) : Type =
            match prune memT, prune demanded, appOff with
            | TFun (pt, _), TFun (dArg, dRes), Some ao ->
                // the same one-parameter shape the selection padding had to
                // learn: a single `?p` is the bare Option type, not a tuple,
                // and the fill has to record its omission too or the call is
                // selected and then lowered without the None
                (match (match prune pt with TTuple xs -> Some xs | TCon ("Option", _) as one -> Some [ one ] | _ -> None) with
                 | Some ps ->
                     let supplied =
                         match prune dArg with
                         | TTuple ys -> ys
                         | TCon ("unit", []) -> []
                         | one -> [ one ]
                     let have = List.length supplied
                     let need = List.length ps
                     let omit =
                         ps |> List.rev
                         |> List.takeWhile (fun p2 ->
                             match prune p2 with
                             | TCon ("Option", _) -> true
                             | _ -> false)
                         |> List.length
                     let firstOpt = need - omit
                     let wrapsAt =
                         if have > need then []
                         else
                             supplied
                             |> List.mapi (fun i x -> i, x)
                             |> List.filter (fun (i, x) ->
                                 i >= firstOpt
                                 // WRAP where the option does not fit the
                                 // written value but its INNER type does —
                                 // `?flag : bool` given `true`. The test was
                                 // NEGATED here (and only here; the two
                                 // fills beside it have it right), so with
                                 // more than one optional declared — the
                                 // only shape that reaches this path — a
                                 // positional optional was left unwrapped
                                 // and the call failed to type: "Option<bool>
                                 // vs bool" (~/claude/fpp-base-snags.md #50).
                                 && (match prune (List.item i ps) with
                                     | TCon ("Option", [ inner ]) ->
                                         (Types.unifyTrial false (List.item i ps) x).IsSome
                                         && (Types.unifyTrial false inner x).IsNone
                                     | _ -> false))
                             |> List.map fst
                     // `have = need` REACHES THIS TOO, but ONLY to wrap. Nothing
                     // is omitted there, and rebuilding the demand when there is
                     // nothing to change is not a no-op — it replaces `result`
                     // with a freshly built type, and the corpus fixpoint went
                     // out of bounds when it did. So the full-arity case is taken
                     // only when some argument really has to become `Some v`:
                     // `Teapot(?color : int)` called `P.Teapot(7)` was selected
                     // correctly and then rejected "Option<int> vs int", because
                     // the fill only ever ran when the call left something OFF.
                     // A member with two optionals always leaves one off in
                     // practice, which is why only the single-optional shape
                     // showed it.
                     if (have < need && need - have <= omit)
                        || (have = need && not (List.isEmpty wrapsAt)) then
                         let wraps = wrapsAt
                         let filled =
                             supplied
                             |> List.mapi (fun i x ->
                                 if List.contains i wraps then List.item i ps else x)
                         // the SUPPLIED count rides the marker: a call that
                         // wrote no arguments at all still hands lowering a
                         // unit literal, and with one optional parameter
                         // (`Teapot(?color)` called as `Teapot()`) that unit
                         // is the empty argument list, not a value to pass.
                         // Lowering cannot tell the two apart on its own —
                         // it built `((), None)` for a single `Option<int>`
                         // parameter and the module trapped.
                         if need - have > 0 || not (List.isEmpty wraps) then
                             vecAdd fieldOwnersRaw
                                 (ao, "$optargs:" + string (need - have) + ":"
                                      + String.concat "," (List.map (fun i -> string i) wraps)
                                      + ":" + string have)
                         // FPP_OPTARG_DBG=1 shows what an omitted optional
                         // filled to, and which written arguments were
                         // WRAPPED — the two decisions this path makes
                         (if not (isNull (System.Environment.GetEnvironmentVariable "FPP_OPTARG_DBG")) then
                             eprintfn "OPTFILL ao=%d have=%d need=%d wraps=%s -> %s" ao have need
                                 (String.concat "," (List.map string wraps))
                                 (typeString (TFun (TTuple (filled @ List.skip have ps), dRes))))
                         let all = filled @ List.skip have ps
                         TFun ((match all with [ one ] -> one | many -> TTuple many), dRes)
                     else result
                 | _ -> result)
            | _ -> result

        let tracked (ownerTag : string) (tn : string) (args : Type list) (fi : FieldInfo) : bool =
            match fi.DefKey with
            | Some (dp, doff) when not fi.IsStatic && fi.TypeName = tn ->
                // ANOTHER FILE's member is a specialization demand just like
                // this file's — the prelude's own generic classes are reached
                // that way, and without the demand the linker dropped their
                // layout-dependent templates and the call named nothing
                // ("unbound variable Add" on a ResizeArray<int>)
                (match (if dp = path then dictTryFind defSchemes doff
                        else dictTryFind shared (dp + ":" + string doff)) with
                 | Some sch ->
                     (match (if dp = path then instantiateTracked sch else instantiateImported sch) with
                      | TFun (selfT, memT), fresh, cs ->
                          (match prune selfT with
                           | TCon (sn, sargs) when sn = tn && sargs.Length = args.Length ->
                               List.iter2 (unifyAt offset) sargs args
                               // the same out-parameter view the general path
                               // takes; a member of THIS file arrives here
                               let demanded, argc, appOff =
                                   match dotDemand with
                                   | Some (off, want, c, ao) when off = offset -> want, Some c, Some ao
                                   // DEFERRED (retry-loop) resolution: the
                                   // demand is gone but result carries the
                                   // written shape; the member token keys
                                   // the marker (Lower checks it too)
                                   | _ -> result, None, Some offset
                               // the WRITTEN element count decides between the
                               // .NET byref signature and its tuple view — a
                               // still-variable argument fits both, and the
                               // full signature then swallowed the variable
                               let viewFits () =
                                   match outView memT with
                                   | Some (v, outName) when (Types.unifyTrial false v demanded).IsNone ->
                                       Some (v, outName)
                                   | _ -> None
                               let fullParams =
                                   match prune memT with
                                   | TFun (d, _) ->
                                       (match prune d with TTuple ps -> List.length ps | _ -> 1)
                                   | _ -> 0
                               let preferView =
                                   match argc with
                                   | Some c -> c = fullParams - 1
                                   | None -> false
                               let memT =
                                   if preferView then
                                       match viewFits () with
                                       | Some (v, outName) ->
                                           vecAdd fieldOwnersRaw (offset, "$out:" + outName)
                                           v
                                       | None -> memT
                                   elif (Types.unifyTrial false memT demanded).IsNone then memT
                                   else
                                       match viewFits () with
                                       | Some (v, outName) ->
                                           vecAdd fieldOwnersRaw (offset, "$out:" + outName)
                                           v
                                       | _ -> memT
                               let result2 = optJoinDemand memT demanded appOff result
                               unifyMemberAt offset result2 memT
                               if not (List.isEmpty fresh) then vecAdd instRaw (offset, fresh)
                               addMemberSite (offset, ownerTag)
                               // the member's declared context becomes this
                               // use's obligation — instantiated alongside
                               // the type, demanded here
                               for c in cs do addWanted offset c
                               true
                           | _ -> false)
                      | _ -> false)
                 | None -> false)
            | _ -> false
        match prune recvTy, name with
        // a variable BOUNDED by `when 'B :> IFace` dispatches its members
        // through the bound, exactly as F# types it
        | TVar v, _ when (dictTryFind subtypeBounds v.Id).IsSome ->
            tryResolveDotCore force offset (TCon ((dictTryFind subtypeBounds v.Id).Value, [])) result name
        // `.Length` on an array or a string is a BUILTIN: there is no
        // "array.Length" in the fields table, so without this the parked
        // path fell through to a by-name field lookup and bound the access
        // to some unrelated record that happens to declare a `Length` —
        // silently, since a field WAS found. The eager path (where the
        // receiver type is already known) has always answered here; a
        // receiver that only takes shape through another parked dot
        // (`(s.Substring 1).Split ':'`) reaches this one and must agree.
        | TCon ("array", [ e ]), "Length" ->
            unifyAt offset result tInt
            vecAdd arrKindsRaw (offset, TCon ("array", [ e ]))
            true
        | TCon ("string", []), "Length" ->
            // sentinel: string RECEIVER, not string elements
            unifyAt offset result tInt
            vecAdd arrKindsRaw (offset, TCon ("$str", []))
            true
        | _ ->
        match prune recvTy with
        | TCon (tn, args) ->
            let universal () =
                // .NET's UNIVERSAL object members: every class answers
                // GetHashCode and Equals even without declaring them. The
                // defaults are reference semantics (a constant hash is
                // legal — all-equal — and Equals is identity), marked for
                // lowering by a sentinel owner.
                if (name = "GetHashCode" || name = "Equals" || name = "ToString")
                   && (dictTryFind knownTypes tn).IsSome then
                    (match name with
                     | "GetHashCode" -> unifyMemberAt offset result (TFun (tUnit, tInt))
                     // ToString ANSWERS FOR EVERY OBJECT, as in .NET. Without
                     // it, `x.ToString ()` on a receiver whose type declares
                     // none — an INTERFACE, typically: `(AVal.map f a)
                     // .ToString ()` — type-checked and reached the backend
                     // unlowered, which is a trap at run time with nothing
                     // reported (~/claude/fpp-base-snags.md #46). It lowers to
                     // the dynamic renderer, which dispatches to the object's
                     // OWN ToString through its vtable row.
                     | "ToString" -> unifyMemberAt offset result (TFun (tUnit, tString))
                     | _ -> unifyMemberAt offset result (TFun (TCon ("obj", []), tBool)))
                    addMemberSite (offset, "$object")
                    true
                elif name = "HasFlag" then
                    // enums answer HasFlag: `(x &&& f) = f` over the int
                    // representation, marked for lowering by a sentinel
                    unifyMemberAt offset result (TFun (TCon (tn, args), tBool))
                    addMemberSite (offset, "$hasflag")
                    true
                else false
            (match declaringOwner tn args with
             | Some (cands, own, ownArgs) ->
                 // one candidate is today's path; several are an overload
                 // set, filtered by the shape the use site has ALREADY been
                 // constrained to (the retry runs after the whole file is
                 // typed, so a call's arguments are visible through `result`)
                 // With several candidates, the use site has to have taken
                 // SHAPE before choosing means anything — an access resolves
                 // eagerly, before its application has constrained `result`,
                 // and everything fits an unconstrained variable. So an
                 // uninformative overload set stays parked; the retry runs
                 // after the whole file is typed, and a final FORCED pass
                 // breaks genuine ties in declaration order.
                 let demanded, demandArgc =
                     match dotDemand with
                     | Some (off, want, argc, _) when off = offset -> want, Some argc
                     | _ -> result, None
                 let informative =
                     match prune demanded with
                     | TVar _ -> false
                     // A DEMAND IS `TFun (argTy, fresh)`, so it is ALWAYS a
                     // TFun and the old test called every one of them
                     // informative — including the ones whose argument is still
                     // a variable, which is exactly the case this guard exists
                     // to park. What distinguishes candidates differing only in
                     // their PARAMETER is the domain, and an unconstrained
                     // domain fits all of them equally.
                     //
                     // `Yield` is the shape: every overload returns unit, so the
                     // demand's result says nothing, while the argument —
                     // `Sg.Render 3`, itself a parked static overload — is still
                     // a fresh variable. The set was judged informative, the
                     // FIRST candidate won by declaration order, and the nested
                     // call then clashed with it ("Attribute vs Node"). Parked
                     // instead, the inner overload resolves first and the retry
                     // sees a real argument type.
                     | TFun (dom, _) when (match prune dom with TVar _ -> true | _ -> false) ->
                         // The domain says nothing yet. That only matters when
                         // the candidates cannot be told apart WITHOUT it — if
                         // their RESULTS differ, the demand's result still
                         // discriminates and the set is informative as before.
                         //
                         // `Yield` is the case that needs this: every overload
                         // returns unit, so nothing discriminates while the
                         // argument is a variable, the FIRST candidate won by
                         // declaration order, and a nested overloaded argument
                         // then clashed with it ("Attribute vs Node").
                         //
                         // Narrow on purpose. Parking EVERY variable-domain set
                         // sent `MapExt.TryRemove(key)` to the forced pass, which
                         // broke the tie in declaration order and picked
                         // `TryRemove(key, &result, &removed)` — "the type would
                         // contain itself", the very failure the comment below
                         // records. Results differ there, so it stays eager.
                         // ARITY DISCRIMINATES, BUT IT FILTERS — IT DOES NOT
                         // VOTE. The demand carries a syntactic argument count
                         // (that is what separates `d.TryGetValue v` from
                         // `d.TryGetValue (k, &v)`), and a candidate whose arity
                         // disagrees with what was WRITTEN cannot apply at all.
                         // So drop those first, then ask whether what remains is
                         // blind.
                         //
                         // Counting arity as a distinguishing FEATURE instead
                         // was wrong, and adding one overload proved it: a
                         // `Yield(IMeta * Node)` beside `Yield(Attribute)` and
                         // `Yield(Node)` made the shapes differ, so the set
                         // looked informative and went eager again — and the
                         // ordinary one-argument `Sg.Uniform 1` clashed exactly
                         // as before the fix. An inapplicable candidate must not
                         // be able to make a blind set look sighted.
                         //
                         // After the filter the question is the original one:
                         // can these be told apart WITHOUT the domain? If their
                         // RESULTS differ, the demand's result discriminates and
                         // the set stays eager. `Yield` is the case that needs
                         // parking — every remaining overload takes the written
                         // number of arguments and returns unit, so nothing
                         // discriminates while the argument is a variable.
                         //
                         // If the filter leaves exactly ONE candidate the set is
                         // not blind at all — the count already chose. That is
                         // what keeps `MapExt.TryRemove(key)` eager: parking it
                         // sent it to the forced pass, which broke the tie in
                         // declaration order and picked the three-parameter
                         // overload — "the type would contain itself".
                         let arityOf (fi2 : FieldInfo) =
                             match prune fi2.FieldType with
                             | TFun (d, _) -> (match prune d with TTuple xs -> List.length xs | _ -> 1)
                             | _ -> 0
                         let applicable =
                             match demandArgc with
                             | Some k ->
                                 // nothing matches the written count: no filter
                                 // to apply, judge the whole set as before
                                 (match cands |> List.filter (fun (_, fi2) -> arityOf fi2 = k) with
                                  | [] -> cands
                                  | keep -> keep)
                             | None -> cands
                         let resultOf (fi2 : FieldInfo) =
                             match prune fi2.FieldType with
                             | TFun (_, r) -> typeString (prune r)
                             | t -> typeString t
                         List.length applicable <= 1
                         || (applicable |> List.map (fun (_, fi2) -> resultOf fi2)
                                        |> List.distinct |> List.length) > 1
                     | _ -> true
                 if List.length cands > 1 && not informative && not force then false else
                 // Selection is a real unification, tried and then undone.
                 // What this replaced was a structural stand-in that called
                 // every unresolved type a wildcard — so a three-parameter
                 // member "fit" a one-argument call, and the overload
                 // declared FIRST won. `MapExt.TryRemove(key)` reached
                 // `TryRemove(key, &result, &removed)` that way, and the
                 // mismatch surfaced a line off from the call.
                 //
                 // Under `unifyTrial true` the caller's own type parameters
                 // are RIGID: the body has to work for every instantiation,
                 // so a candidate may not choose them to make itself fit.
                 // That is the question F# asks, and asking it properly is
                 // what makes arity fall out rather than be special-cased.
                 let ord, fi =
                     match cands with
                     | [ one ] -> one
                     | many ->
                         // Fit first, exactness second. Exactness is measured
                         // on the PARAMETER positions only: `IndexOf(Index)`
                         // takes an Index argument with zero bindings where
                         // `IndexOf('T)` must bind one — and picking the
                         // generic member bound the receiver's own class
                         // parameter, corrupting every later use of the type.
                         // Result positions stay out of the count (they bind
                         // the use's fresh result either way), and a still
                         // unconstrained argument scores every candidate the
                         // same, which leaves the tie to declaration order.
                         // judge a candidate's `when` context while the fit's
                         // bindings are LIVE: satisfiable? its entailment
                         // closure (the specificity order)? ground enough to
                         // compare at all?
                         let judgeCons (cs2 : Constraint list) : bool * string list * bool =
                             let mutable ok = true
                             let mutable ground = true
                             let keys = vecNew<string> ()
                             for c2 in cs2 do
                                 let c3 = mapConstraint prune c2
                                 if c3.Args |> List.exists (fun a2 -> not (List.isEmpty (freeVars a2))) then
                                     ground <- false
                                 (match byGiven c3 with
                                  | Some _ -> ()
                                  | None ->
                                      (match Classes.select classes false c3.Class c3.Args c3.Assoc with
                                       | Classes.NoInstance -> ok <- false
                                       | _ -> ()))
                                 for g in Classes.entailed classes c3 do
                                     vecAdd keys
                                         (g.Class + "<"
                                          + String.concat "," (g.Args |> List.map (fun a2 -> typeString (prune a2)))
                                          + ">")
                             ok, (vecToList keys |> List.distinct), ground
                         let score (c : FieldInfo) : (int * (bool * string list * bool)) option =
                             let subst = dictNew<int, Type> ()
                             for pv in c.Params do dictSet subst (prunedId pv) (st.Fresh ())
                             for qv in c.Quantified do dictSet subst (prunedId qv) (st.Fresh ())
                             for fv in freeVars c.FieldType do
                                 if (dictTryFind subst (prunedId fv)).IsNone then
                                     dictSet subst (prunedId fv) (st.Fresh ())
                             let ft = substVars subst c.FieldType
                             // a call may leave TRAILING Option parameters
                             // off — pad the demand before judging the fit
                             // WIDENING IS LESS SPECIFIC, and has to rank that
                             // way. `M(Base)` beside `M(Derived)` given a Derived
                             // fits BOTH once a derived argument may widen — and
                             // an exact fit binds no variables, so both scored 0
                             // and declaration order handed it to `M(Base)`. The
                             // adapted candidates carry a penalty so any
                             // unwidened fit outranks them; among themselves they
                             // compete as before.
                             let mutable widened = false
                             let demanded =
                                 match Types.unifyTrialScore true ft demanded with
                                 | Some _ -> demanded
                                 | None ->
                                     match prune ft, prune demanded with
                                     | TFun (pt, _), TFun (dArg, dRes) ->
                                         // ONE OPTIONAL PARAMETER IS NOT A TUPLE.
                                         // The padding matched `TTuple ps` only, so
                                         // `static member Teapot(?color : int)`
                                         // called as `P.Teapot()` was never padded:
                                         // the trial compared `Option<int> -> int`
                                         // against `unit -> 'r`, failed, and the
                                         // candidate was dropped. With the other
                                         // overload dropped too the set was EMPTY
                                         // and the fallback took the first
                                         // declaration — `Teapot(color : string)`,
                                         // which requires an argument, so a
                                         // zero-argument call was rejected "string
                                         // vs unit". Two or more parameters make a
                                         // tuple and always worked, which is why
                                         // this only ever showed on a member with
                                         // exactly one.
                                         let ps = match prune pt with TTuple xs -> xs | one -> [ one ]
                                         let sup =
                                             match prune dArg with
                                             | TTuple ys -> ys
                                             | TCon ("unit", []) -> []
                                             | one -> [ one ]
                                         let omit =
                                             ps |> List.rev
                                             |> List.takeWhile (fun p2 ->
                                                 match prune p2 with
                                                 | TCon ("Option", _) -> true
                                                 | _ -> false)
                                             |> List.length
                                         let have = List.length sup
                                         let need = List.length ps
                                         // A SUPPLIED OPTIONAL IS WRAPPED, TOO. The
                                         // padding fills what the call left OFF; a
                                         // value written AT an optional position has
                                         // to become `Some v` for the trial to fit,
                                         // and without that `P.Teapot(7)` matched
                                         // neither `Teapot(color : string)` nor
                                         // `Teapot(?color : int)` — the set came out
                                         // empty and the fallback took the first
                                         // declaration. `optJoinDemand` has always
                                         // done this for the JOIN; selection never
                                         // did, and only a member whose optionals
                                         // can also be reached positionally shows it.
                                         let firstOpt = need - omit
                                         let wrapAt (i : int) (x : Type) =
                                             if i < firstOpt then x
                                             else
                                                 match List.tryItem i ps with
                                                 | Some p2 ->
                                                     (match prune p2 with
                                                      // `unifyTrial` answers Some ERROR, so
                                                      // IsSome is "does NOT fit" — the same
                                                      // polarity the wrap tests beside it use
                                                      | TCon ("Option", [ inner ]) when
                                                            (Types.unifyTrial false p2 x).IsSome
                                                            && (Types.unifyTrial false inner x).IsNone -> p2
                                                      | _ -> x)
                                                 | None -> x
                                         if have <= need && need - have <= omit then
                                             let filled = (sup |> List.mapi wrapAt) @ List.skip have ps
                                             // a one-element parameter list is the
                                             // bare type, not a one-tuple
                                             TFun ((match filled with [ one ] -> one | many -> TTuple many), dRes)
                                         else demanded
                                     | _ -> demanded
                             // A FUNCTION ARGUMENT'S DOMAIN IS CONTRAVARIANT,
                             // in the SAFE direction. The callee passes what the
                             // PARAMETER's domain says — a `Tap` — and a lambda
                             // whose own domain is a SUPERTYPE (`Pointer -> unit`,
                             // because its body calls a helper taking the base)
                             // accepts that, so it fits. Unification demands
                             // equality, so neither overload of
                             // `OnTap(Tap -> bool)` / `OnTap(Tap -> unit)` fitted
                             // `Pointer -> unit`; both return bool, so nothing
                             // else could tell them apart and the FIRST won by
                             // declaration order. Rejected "bool vs unit".
                             //
                             // The other direction is refused and stays refused:
                             // a lambda that only accepts strings cannot stand
                             // where any obj may be passed (see the `(<>) "a"`
                             // note — that is the UNSAFE direction).
                             let demanded =
                                 match Types.unifyTrialScore true ft demanded with
                                 | Some _ -> demanded
                                 | None ->
                                     // A DERIVED VALUE FITS A BASE PARAMETER, and
                                     // the trial cannot see it. Widening is
                                     // COMMITTING-only on purpose (Types.fs says
                                     // why: letting a seq subsume into a HashSet
                                     // parameter made the wrong overload fit) —
                                     // but that is the UNSAFE direction, the
                                     // argument widening into a more specific
                                     // parameter. This is the other one: the
                                     // parameter is the SUPERTYPE, and a `CVal<'T>`
                                     // that inherits `AVal<'T>` really is an
                                     // `AVal<'T>`.
                                     //
                                     // Without it neither `Yield(AVal<seq<Attribute>>)`
                                     // nor `Yield(AVal<string>)` fitted a
                                     // `CVal<string>` — different constructors, so
                                     // plain unification refuses both — the set came
                                     // out empty and declaration order took the
                                     // FIRST. The committing path then widened it by
                                     // NAME and paired the arguments, so `string`
                                     // (which widens to `seq<char>`) met
                                     // `seq<Attribute>`: "Attribute vs char", at a
                                     // synthetic offset naming nothing in the source.
                                     //
                                     // The DECLARED instantiation is what makes this
                                     // precise rather than positional: the hook
                                     // answers `AVal<string>` for a `CVal<string>`,
                                     // so the seq candidate is still correctly
                                     // REJECTED — it is not a different reading of
                                     // the same call, it is the wrong overload.
                                     let widenBase (pty : Type) (aty : Type) : Type =
                                         match prune pty, prune aty with
                                         | TCon (pn, _), TCon (an, _) when
                                               pn <> an && pn <> "obj" && isSupertypeOf pn an ->
                                             (match declaredAncestor pn (prune aty) with
                                              | Some declared -> declared
                                              | None -> aty)
                                         | _ -> aty
                                     let widenDom (pty : Type) (aty : Type) : Type =
                                         match prune pty, prune aty with
                                         | TFun (pd, _), TFun (ad, ar) ->
                                             (match prune pd, prune ad with
                                              | TCon (pn, _), TCon (an, _) when
                                                    pn <> an && isSupertypeOf an pn -> TFun (pd, ar)
                                              | _ -> aty)
                                         | _ -> widenBase pty aty
                                     match prune ft, prune demanded with
                                     | TFun (pt, _), TFun (dArg, dRes) ->
                                         let mark (p2 : Type) (a2 : Type) : Type =
                                             let r = widenDom p2 a2
                                             (if not (System.Object.ReferenceEquals (r, a2)) then widened <- true)
                                             r
                                         (match prune pt, prune dArg with
                                          | TTuple ps, TTuple das when List.length ps = List.length das ->
                                              TFun (TTuple (List.map2 mark ps das), dRes)
                                          | one, da -> TFun (mark one da, dRes))
                                     | _ -> demanded
                             match Types.unifyTrialScore true ft demanded with
                             | None -> None
                             | Some _ ->
                                 let coninfo =
                                     if List.isEmpty c.Constraints then (true, [], true)
                                     else
                                         let cs2 = c.Constraints |> List.map (mapConstraint (substVars subst))
                                         match Types.unifyTrialUnder true ft demanded (fun () -> judgeCons cs2) with
                                         | Some r -> r
                                         | None -> (true, [], true)
                                 match prune ft, prune demanded with
                                 | TFun (p1, _), TFun (p2, _) ->
                                     let penalty = if widened then 1000 else 0
                                     (match Types.unifyTrialScore true p1 p2 with
                                      | Some n -> Some (n + penalty, coninfo)
                                      | None -> Some (1000000, coninfo))
                                 | _ -> Some ((if widened then 1000 else 0), coninfo)
                         let scored =
                             many |> List.choose (fun (o, c) -> score c |> Option.map (fun (n, ci) -> n, ci, (o, c)))
                         // a candidate whose declared context CANNOT hold is
                         // out — unless that empties the set, where binding
                         // one keeps the error at this very use
                         let viable =
                             match scored |> List.filter (fun (_, (ok, _, _), _) -> ok) with
                             | [] -> scored
                             | v -> v
                         (match viable with
                          | _ :: _ ->
                              // an EXACT fit (zero parameter bindings)
                              // outranks declaration order; anything less
                              // exact keeps the old first-fit rule, which
                              // matters when arguments are still variables
                              let grp =
                                  match viable |> List.filter (fun (n, _, _) -> n = 0) with
                                  | [] -> viable
                                  | ex -> ex
                              // among equal fits the declared contexts rank:
                              // a strictly STRONGER context (entailment
                              // closure a strict superset) is more specific —
                              // Fractional beats Num at float, two unrelated
                              // constraints beat one. Only GROUND contexts
                              // compare; equal ones keep declaration order;
                              // incomparable ones are a real ambiguity and
                              // say so instead of picking silently.
                              let keysOf (x : int * (bool * string list * bool) * (int * FieldInfo)) =
                                  let _, (_, ks, _), _ = x in ks
                              let supset (a : string list) (b : string list) =
                                  b |> List.forall (fun k -> List.contains k a)
                              let sameKeys a b = supset a b && supset b a
                              let pick =
                                  match grp with
                                  | [ only ] -> only
                                  | first :: rest ->
                                      let allGround =
                                          grp |> List.forall (fun (_, (_, _, g), _) -> g)
                                      if not allGround
                                         || rest |> List.forall (fun x -> sameKeys (keysOf first) (keysOf x)) then first
                                      else
                                          let maximal =
                                              grp |> List.filter (fun x ->
                                                  not (grp |> List.exists (fun y ->
                                                      supset (keysOf y) (keysOf x)
                                                      && not (supset (keysOf x) (keysOf y)))))
                                          (match maximal with
                                           | [ one ] -> one
                                           | m1 :: mrest ->
                                               if mrest |> List.forall (fun x -> sameKeys (keysOf m1) (keysOf x)) then m1
                                               else
                                                   vecAdd diags
                                                       (offset,
                                                        "ambiguous overload " + name
                                                        + ": the constraint contexts order neither way — "
                                                        + String.concat " vs " (maximal |> List.map (fun x ->
                                                            match keysOf x with
                                                            | [] -> "(none)"
                                                            | ks -> String.concat " and " ks)))
                                                   m1
                                           | [] -> first)
                                  | [] -> List.head viable
                              (let _, _, pc = pick in pc)
                          | [] ->
                              // Nothing fits EXACTLY. Widening is the one
                              // rule plain unification does not model —
                              // `Equals : obj -> bool` takes anything once
                              // obj widens — so the structural test gets the
                              // second word, and only then declaration order.
                              match many |> List.filter (fun (_, c) -> shapeFits false c.FieldType demanded) with
                              | picked :: _ -> picked
                              // none at all: the use is wrong, and binding
                              // the first puts the mismatch at THIS use with
                              // both types named
                              | [] -> List.head many)
                 let ownerTag =
                     if ord = 0 then fi.TypeName else fi.TypeName + "#" + string ord
                 if own = tn && tracked ownerTag tn args fi then true
                 elif fi.Params.Length = ownArgs.Length || (fi.IsStatic && List.isEmpty ownArgs) then
                     // a STATIC access parked before its declaration carries
                     // no receiver arguments; freshen the class parameters
                     let ownArgs =
                         if fi.Params.Length = ownArgs.Length then ownArgs
                         else fi.Params |> List.map (fun _ -> st.Fresh ())
                     let subst = dictNew<int, Type> ()
                     List.zip fi.Params ownArgs |> List.iter (fun (pv, a) -> dictSet subst (prunedId pv) a)
                     for qv in fi.Quantified do dictSet subst (prunedId qv) (st.Fresh ())
                     // EVERY remaining free variable freshens too: the stored
                     // type is shared project-wide, and unifying a var that
                     // leaked into it from another declaration bound that
                     // declaration's parameter FOR EVERYONE (MapExt's 'Key
                     // went to int through one such use)
                     for fv in freeVars fi.FieldType do
                         if (dictTryFind subst (prunedId fv)).IsNone then
                             dictSet subst (prunedId fv) (st.Fresh ())
                     // F# synthesizes a TUPLE VIEW for a trailing out
                     // parameter: `d.TryGetValue k` is `(found, value)` where
                     // the declaration says `TryGetValue(k, value : byref<_>)`.
                     // The declaration stays .NET's; the view is the
                     // compiler's, as it is in F#.
                     let declared = substVars subst fi.FieldType
                     let chosen =
                         if (Types.unifyTrial false declared demanded).IsNone then declared
                         else
                             match outView declared with
                             | Some (v, outName) when (Types.unifyTrial false v demanded).IsNone ->
                                 vecAdd fieldOwnersRaw (offset, "$out:" + outName)
                                 v
                             | _ -> declared
                     let demanded2, appOff2 =
                         match dotDemand with
                         | Some (off, want, _, ao) when off = offset -> want, Some ao
                         | _ -> result, Some offset
                     let result2 = optJoinDemand chosen demanded2 appOff2 result
                     unifyMemberAt offset result2 chosen
                     addMemberSite (offset, ownerTag)
                     // a STATIC member reached through a VALUE receiver: the
                     // call compiled against a receiver the member does not
                     // take, and trapped
                     (if fi.IsStatic && fi.DefKey.IsSome
                        && not ((dictTryFind staticAccessOk offset).IsSome) then
                         vecAdd diags (offset, "'" + name + "' is a static member of " + fi.TypeName + " — call it through the type"))
                     // the declared context, under the same substitution the
                     // type took — this use owes it
                     for c in fi.Constraints do
                         addWanted offset (mapConstraint (substVars subst) c)
                     if fi.DefKey.IsNone then
                         // named AFTER solving, like a record literal: at
                         // this moment the receiver's arguments may still be
                         // variables, and naming it now produced the BARE
                         // template name while the write named the
                         // instantiation — two representations for one value
                         vecAdd pendingOwners (offset, recvTy)
                         dictSet recordFieldTargets offset true
                         dictSet recordFieldOwnerAt offset fi.TypeName
                     // a SAME-FILE member is a generic function once lifted:
                     // this use is a specialization demand like any other,
                     // recorded in the definition scheme's own variable
                     // order so the stamper's zip lines up. Without it a
                     // layout-dependent static resolved through the PARKED
                     // path emitted a bare EVar — and the template it named
                     // had been removed by stamping
                     (match fi.DefKey with
                      | Some (dp, doff) ->
                          // ANOTHER FILE's member records the demand too:
                          // a layout-dependent static (a `when Pinnable`
                          // body) called cross-file otherwise ran the
                          // unstamped template
                          (match (if dp = path then dictTryFind defSchemes doff
                                  else dictTryFind shared (dp + ":" + string doff)) with
                           | Some sch when not (List.isEmpty sch.Quantified) && dp = path
                                           && sch.Quantified |> List.forall (fun qv -> (dictTryFind subst qv.Id).IsSome) ->
                               let inst =
                                   sch.Quantified
                                   |> List.map (fun qv ->
                                       match dictTryFind subst qv.Id with
                                       | Some t -> t
                                       | None -> st.Fresh ())
                               vecAdd instRaw (offset, inst)
                           | Some sch when not (List.isEmpty sch.Quantified) ->
                               // an IMPORTED scheme's variables are not the
                               // FieldInfo's — and neither are an INHERITED
                               // member's, whose scheme belongs to the BASE
                               // while `subst` is keyed by the receiver's own
                               // parameters. A missed variable used to become
                               // an unconstrained fresh one, so the stamper
                               // monomorphized the access against an
                               // instantiation unrelated to the receiver:
                               // `n.Key` on `n = node :?> Inner<'K,'V>` read a
                               // different layout than the write through the
                               // base did, and MapExt built an unordered tree.
                               // so the subst cannot name them:
                               // instantiate it and TIE the copy to this
                               // use's declaration by unification — the
                               // fresh list then prunes concrete for the
                               // stamper
                               let ty, fresh0, _ = instantiateImported sch
                               // TIE THE SELF, not just the member's type. The
                               // member names only the variables it mentions —
                               // `Key : 'K` leaves the class' 'V free — and a
                               // variable left free here is one the stamper
                               // freshens into an instantiation unrelated to
                               // the receiver. `tracked` does this for a member
                               // declared on the receiver's OWN type; an
                               // inherited one needs the base's arguments,
                               // which `declaringOwner` already carried down.
                               let selfArgs =
                                   if fi.IsStatic then None
                                   else
                                       match prune ty with
                                       | TFun (selfT, _) ->
                                           (match prune selfT with
                                            | TCon (sn, sargs) when sn = own && sargs.Length = List.length ownArgs ->
                                                List.iter2 (unifyAt offset) sargs ownArgs
                                                Some sargs
                                            | _ -> None)
                                       | _ -> None
                               // and take the INSTANTIATION from those same
                               // arguments. `instantiateImported` reads its
                               // fresh list off `sch.Quantified`, whose
                               // variables are a separate copy from the ones
                               // the BODY carries when the member is inherited
                               // from a generic base — so every entry missed
                               // the substitution and came back untethered.
                               // The self's arguments ARE the class'
                               // parameters, in order, and they are tied.
                               let fresh =
                                   match selfArgs with
                                   | Some sargs when List.length sargs = List.length fresh0 -> sargs
                                   | _ -> fresh0
                               let memT =
                                   if not fi.IsStatic then
                                       (match prune ty with TFun (_, r) -> r | _ -> ty)
                                   elif (Types.unifyTrial false ty declared).IsNone then ty
                                   else (match prune ty with TFun (_, r) -> r | _ -> ty)
                               unifyAt offset memT declared
                               vecAdd instRaw (offset, fresh)
                           | _ -> ())
                      | _ -> ())
                     true
                 else true
             | None ->
                 // "no such member" is only meaningful once the FIELDS table
                 // is complete — during the main pass a member declared later
                 // in the same class has not registered yet, and giving up
                 // here silently unbound `for e in x` over self. Stay parked;
                 // the forced pass concedes to the UNIVERSAL object members
                 // when the name is one of theirs — and to NOTHING else:
                 // the old unconditional concession claimed success while
                 // binding nothing, which swallowed every misspelled member
                 // on a known type ((1.5).Bogus, r.Bogus, float's .Zero)
                 // and left the backend to guess a field and stub.
                 if force then universal () else false)
        | _ -> false

    /// `recv.[i]` where the receiver declares `member x.Item` — a .NET
    /// indexer. There is no `Item` TOKEN in the source to key the binding on,
    /// so the access is bound at a synthetic offset derived from the bracket,
    /// exactly the way the `for … in` protocol binds GetEnumerator. The
    /// setter is bound too whenever the type declares one; `b.[i] <- v` needs
    /// it, and a get-only indexer simply leaves it unbound.
    let tryResolveIndexer (recvTy : Type) (br : int) (idxTy : Type) (result : Type) : bool =
        match prune recvTy with
        | TCon (tn, _) when tn <> "array" && tn <> "string" ->
            if tryResolveDotCore false (60000000 + br) recvTy (TFun (idxTy, result)) "Item" then
                tryResolveDotCore false (70000000 + br) recvTy (TFun (idxTy, TFun (result, tUnit))) "set_Item"
                |> ignore
                true
            else false
        | _ -> false

    let nodesOf (n : GreenNode) : GreenNode list =
        n.Children |> List.choose (fun c -> match c with GNode m -> Some m | _ -> None)

    /// how many of this member's parameters were written `?x`. F# requires
    /// them last, so the count IS how many a caller may leave off.
    let optionalArity (m : GreenNode) : int =
        nodesOf m
        |> List.filter (fun p -> p.NodeKind = ParenPat)
        |> List.sumBy (fun p ->
            p.Children
            |> List.sumBy (fun c ->
                match c with
                | GToken q when q.Kind = Operator && q.Text = "?" -> 1
                | _ -> 0))

    let tokensOf (n : GreenNode) : Token list =
        n.Children |> List.choose (fun c -> match c with GToken t -> Some t | _ -> None)

    /// the member's parameter names, in order. "" for a parameter that is
    /// not a plain identifier — it can never be named at a call.
    /// the binder names of ONE parameter pattern — the `(a, b)` of a member or
    /// of a constructor. A constructor's parameters are the pattern itself
    /// (the primary one is a child of the TypeDecl), where a member's are
    /// wrapped in the member node, so the two callers differ only in how they
    /// reach the ParenPat.
    let rec patParamNames (pp : GreenNode) : string list =
            // `(a, b)` is a ParenPat wrapping ONE TuplePat, where `(a)` is a
            // ParenPat wrapping the pattern directly. A type's primary
            // constructor is written the first way as soon as it takes two
            // parameters, so reading the ParenPat's children gave [""] and
            // every multi-parameter constructor looked nameless.
            match nodesOf pp |> List.filter (fun p ->
                    match p.NodeKind with
                    | IdentPat | WildcardPat | LiteralPat | TuplePat | StructTuplePat
                    | ConsPat | AppPat | ParenPat | ListPat | ArrayPat | AndPat | AsPat | TypeTestPat -> true
                    | _ -> false) with
            | [ t ] when t.NodeKind = TuplePat -> patParamNames t
            | _ ->
            nodesOf pp
            // the OTHER children are the ascriptions' type nodes
            |> List.filter (fun p ->
                match p.NodeKind with
                | IdentPat | WildcardPat | LiteralPat | TuplePat | StructTuplePat
                | ConsPat | AppPat | ParenPat | ListPat | ArrayPat | AndPat | AsPat | TypeTestPat -> true
                | _ -> false)
            |> List.map (fun p ->
                // the match comes LAST: a `match` with an `else` after it
                // swallows the else, and this has to compile under itself
                let ids = tokensOf p |> List.filter (fun t -> t.Kind = Ident)
                if p.NodeKind <> IdentPat then ""
                else
                    match ids with
                    | [ nt ] -> nt.Text
                    | _ -> "")

    /// `abstract Capture : state : obj * pointerId : int -> unit` names its
    /// parameters in the SIGNATURE, and the labels are what a named call
    /// (`ctx.Capture(pointerId = 7, state = self)`) reorders by. Read off the
    /// tokens: the first arrow-separated domain, split at `*`, each element
    /// named when it starts `label :`. Unlabelled elements answer "".
    let abstractParamNames (m : GreenNode) : string list =
        let toks = Green.tokens (GNode m)
        match toks |> List.tryFindIndex (fun t -> t.Text = "abstract") with
        | None -> []
        | Some ai ->
            let rest = List.skip (ai + 1) toks
            // `abstract Name : sig` — the signature starts after the first colon
            match rest |> List.tryFindIndex (fun t -> t.Text = ":") with
            | None -> []
            | Some ci ->
                let sigToks = List.skip (ci + 1) rest
                let rec domain (ts : Token list) (depth : int) (acc : Token list) : Token list =
                    match ts with
                    | [] -> List.rev acc
                    | t :: tl ->
                        if depth = 0 && t.Text = "->" then List.rev acc
                        elif t.Text = "(" || t.Text = "<" then domain tl (depth + 1) (t :: acc)
                        elif t.Text = ")" || t.Text = ">" then domain tl (depth - 1) (t :: acc)
                        else domain tl depth (t :: acc)
                let dom = domain sigToks 0 []
                let rec split (ts : Token list) (depth : int) (cur : Token list) (acc : Token list list) : Token list list =
                    match ts with
                    | [] -> List.rev (List.rev cur :: acc)
                    | t :: tl ->
                        if depth = 0 && t.Text = "*" then split tl depth [] (List.rev cur :: acc)
                        elif t.Text = "(" || t.Text = "<" then split tl (depth + 1) (t :: cur) acc
                        elif t.Text = ")" || t.Text = ">" then split tl (depth - 1) (t :: cur) acc
                        else split tl depth (t :: cur) acc
                let names =
                    split dom 0 [] []
                    |> List.map (fun el ->
                        match el with
                        | a :: b :: _ when a.Kind = Ident && b.Text = ":" -> a.Text
                        | _ -> "")
                if List.exists (fun n -> n <> "") names then names else []

    let paramNames (m : GreenNode) : string list =
        match nodesOf m |> List.filter (fun p -> p.NodeKind = ParenPat) with
        | pp :: _ -> patParamNames pp
        | [] -> abstractParamNames m

    /// A CONSTRUCTOR'S PARAMETER NAMES, by the offset `ctors` keys it at.
    /// `X(name = v)` has two readings in F#: a NAMED ARGUMENT when the name is
    /// a constructor parameter, and an object-initializer assignment to a
    /// settable property otherwise. Only the second was implemented, so every
    /// named constructor argument was reported as "X has no field name" —
    /// including on the PRIMARY constructor, where the reporter happened to
    /// hit the secondary one.
    let ctorParamNames = dictNew<int, string list> ()


    /// The label of a record-literal field. It may be qualified with the
    /// owning type or module (`{ Classes.MPath = p; ... }`), in which case
    /// the label is the LAST identifier before the '=', not the first.
    let recordFieldLabel (f : GreenNode) : Token option =
        let mutable found = None
        let mutable stop = false
        for t in tokensOf f do
            if not stop then
                if t.Kind = Operator && t.Text = "=" then stop <- true
                elif t.Kind = Ident then found <- Some t
        found

    let hasOpToken (text : string) (n : GreenNode) : bool =
        tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = text)

    let isPatKind (k : NodeKind) =
        k = IdentPat || k = WildcardPat || k = LiteralPat || k = TuplePat || k = StructTuplePat
        || k = ConsPat || k = AppPat || k = ParenPat || k = ListPat || k = ArrayPat || k = AndPat || k = AsPat || k = TypeTestPat || k = RecordPat

    let isTypeKind (k : NodeKind) =
        k = NamedType || k = VarType || k = AnonType || k = TupleType || k = StructTupleType
        || k = FunType || k = AppType || k = AssocType || k = PostfixType || k = ParenType

    let isExprish (k : NodeKind) = not (isPatKind k) && not (isTypeKind k) && k <> TyParams

    /// `enum` / `enum<T>` as an application head — F#'s enum conversion.
    /// Returns the WRITTEN type arguments (empty when none were spelled).
    let enumHeadTyParams (h : GreenNode) : GreenNode list option =
        let named (g : GreenNode) =
            g.NodeKind = IdentExpr
            && (match tokensOf g |> List.tryHead with
                | Some t -> t.Text = "enum" && (dictTryFind useDefs t.Offset).IsNone
                | None -> false)
        if named h then Some []
        elif h.NodeKind = AppExpr then
            match nodesOf h with
            | [ i; tp ] when named i && tp.NodeKind = TyParams ->
                Some (nodesOf tp |> List.filter (fun x -> isTypeKind x.NodeKind))
            | _ -> None
        else None

    // ---- syntax types -> Type ---------------------------------------------

    /// Convert a type node. `vars` maps type-variable names to Types and is
    /// per-declaration so repeated 'a in one signature mean the same thing.
    // ---- multi-arity type names -------------------------------------------
    // .NET keys a type as Name`N — the arity is part of the name, which is
    // how `IOpReader<'D>` and `IOpReader<'S,'D>` coexist in one namespace.
    // Types here were keyed by BARE name, so the two merged: they shared a
    // layout, and a five-line repro died with `missing field`. The same
    // decoration is adopted: the FIRST arity seen keeps the plain name (so
    // nothing that does not collide is renamed, and the deliberate merge
    // with a same-named prelude type still happens), each further arity is
    // `Name`N`. The table rides in `aliases`, which is already project-wide.
    let arityDeclared (name : string) (n : int) : unit =
        match dictTryFind aliases ("$arity:" + name) with
        | None ->
            let vs =
                List.init n (fun _ -> st.Fresh ())
                |> List.choose (fun t -> match prune t with TVar v -> Some v | _ -> None)
            dictSet aliases ("$arity:" + name) (vs, TCon (name, []))
        | Some (ps, _) ->
            if ps.Length <> n then
                dictSet aliases ("$arity:" + name + ":" + string n) ([], TCon (name, []))
    /// the KEY for this name at this arity — plain unless a colliding
    /// variant was declared at exactly this arity
    let arityName (name : string) (n : int) : string =
        if (dictTryFind aliases ("$arity:" + name + ":" + string n)).IsSome
        then name + "`" + string n
        else name
    /// the variant a resolved DEFINITION means — for a bare use, where no
    /// written arguments say which type of this name is intended
    let arityNameOfDef (d : Resolve.Definition) : string =
        match dictTryFind aliases ("$adecl:" + d.Path + ":" + string d.Offset) with
        // the seat carries the DECORATED name when this declaration lost a
        // same-name-same-arity collision
        | Some (_, TCon (dn, _)) when dn <> d.Name && dn <> "" -> dn
        | Some (ps, _) -> arityName d.Name ps.Length
        | None -> d.Name

    /// the name THIS declaration's type goes by — its own seat's decorated
    /// name when a collision renamed it, the arity variant otherwise
    let declaredTypeName (path0 : string) (tok : Token) (n : int) : string =
        match dictTryFind aliases ("$adecl:" + path0 + ":" + string tok.Offset) with
        | Some (_, TCon (dn, _)) when dn <> tok.Text && dn <> "" -> dn
        | _ -> arityName tok.Text n

    /// every declared variant of a name, for a use that does not write its
    /// type arguments (a bare constructor call chooses by ARGUMENT fit).
    /// The variants are read off the recorded markers, not probed against
    /// a guessed range — a probe capped at eight silently lost any wider
    /// declaration.
    let arityVariants (name : string) : string list =
        let prefix = "$arity:" + name + ":"
        name
        :: (dictPairs aliases
            |> List.filter (fun (k, _) -> k.StartsWith prefix)
            |> List.map (fun (k, _) -> name + "`" + k.Substring prefix.Length))

    /// A constructor's PARAMETER NAMES, for named arguments (`Loc(x = 1)`),
    /// project-wide. `ctorParamNames` is keyed by the constructor's offset in
    /// THIS file, so a constructor declared in another file had no names and
    /// every named argument to it read as an object-initializer assignment —
    /// "Loc has no field x" — while the same two files concatenated were fine.
    /// The names ride the interface table under `$ctorparams:<type>@<offset>`
    /// (keys starting `$` are never interface names), like `$abstract:`.
    let setCtorParamNames (typeKey : string) (off : int) (names : string list) : unit =
        dictSet ctorParamNames off names
        dictSet ifaces ("$ctorparams:" + typeKey + "@" + string off) (names |> List.mapi (fun i n -> n, i))
    let ctorParamNamesOf (typeName : string) (off : int) : string list option =
        match arityVariants typeName |> List.tryPick (fun v -> dictTryFind ifaces ("$ctorparams:" + v + "@" + string off)) with
        | Some ps -> Some (ps |> List.map fst)
        | None -> dictTryFind ctorParamNames off
    /// the type a constructor-call head names, through an abbreviation
    let ctorTypeOfHead (ht : Token) : string =
        match dictTryFind useDefs ht.Offset with
        | Some d when d.Kind = Resolve.DefType ->
            (match dictTryFind aliases d.Name with
             | Some (_, body) -> (match prune body with TCon (t, _) -> t | _ -> d.Name)
             | None -> d.Name)
        | _ -> ht.Text

    /// A constructor's quantified variables, DECLARED parameters first.
    /// `H<'S, 'D>(x : voption<W<'D>>, ...)` writes 'D before 'S in its
    /// parameters, so free-variable encounter order is ['D; 'S] — and the
    /// explicit type application `H<'S, 'D>(...)` pins POSITIONALLY against
    /// scheme order. Crossed pins unified 'S into 'D and every History
    /// constructor collapsed to Traceable<'a, 'a>.
    let ctorQuantified (declared : Type list) (ctorTy : Type) : Var list =
        let declVars = declared |> List.choose (fun t -> match prune t with TVar v -> Some v | _ -> None)
        let declIds = declVars |> List.map (fun v -> v.Id) |> Set.ofList
        declVars
        @ (freeVars ctorTy
           |> List.distinctBy (fun v -> v.Id)
           |> List.filter (fun v -> not (Set.contains v.Id declIds)))

    /// the type a WRITTEN name at this argument count denotes: when the
    /// resolver bound the token to a declaration of exactly this arity,
    /// that declaration's (possibly collision-decorated) name wins; the
    /// count-based arity variant otherwise
    let writtenTypeName (tok : Token) (argc : int) : string =
        match dictTryFind useDefs tok.Offset with
        | Some d when d.Kind = Resolve.DefType ->
            (match dictTryFind aliases ("$adecl:" + d.Path + ":" + string d.Offset) with
             | Some (ps, TCon (dn, _)) when ps.Length = argc && dn <> "" -> dn
             | _ -> arityName tok.Text argc)
        // The WRITTEN spelling is kept: `int32` stays `int32` through
        // inference so a diagnostic can name the type the way the author
        // did. It unifies with `int` (Types.unify compares canonically) and
        // the boundary below canonicalizes every name that leaves, so
        // lowering and the backends still see one name per scalar.
        | _ -> arityName tok.Text argc

    let rec typeFromNode (vars : Dict<string, Type>) (n : GreenNode) : Type =
        let namedVar (name : string) : Type =
            match dictTryFind vars name with
            | Some t -> t
            | None ->
                let t = st.Fresh ()
                dictSet vars name t
                t
        // THE DECLARATION THE RESOLVER BOUND wins over the bare name: two
        // modules may each declare `type Word = …`, and the bare-name entry is
        // whichever registered last — `module B`'s record field `value : Word`
        // expanded to `module A`'s uint32.
        let expandAliasAt (tok : Token option) (name : string) (args : Type list) : Type option =
            let byDecl =
                match tok |> Option.bind (fun t -> dictTryFind useDefs t.Offset) with
                | Some d when d.Kind = Resolve.DefType ->
                    dictTryFind aliases ("$aliasdecl:" + d.Path + ":" + string d.Offset)
                | _ -> None
            match (match byDecl with Some e -> Some e | None -> dictTryFind aliases name) with
            | Some (ps, body) when ps.Length = args.Length ->
                let subst = dictNew<int, Type> ()
                List.zip ps args |> List.iter (fun (p, a) -> dictSet subst p.Id a)
                let rec go (t : Type) : Type =
                    match prune t with
                    | TVar v -> (match dictTryFind subst v.Id with Some a -> a | None -> TVar v)
                    | TCon (c, xs) -> TCon (c, List.map go xs)
                    | TFun (a, b) -> TFun (go a, go b)
                    | TTuple ts -> TTuple (List.map go ts)
                    | TApp (h, xs) -> TApp (go h, List.map go xs)
                Some (go body)
            | _ -> None
        let expandAlias (name : string) (args : Type list) : Type option = expandAliasAt None name args
        match n.NodeKind with
        | VarType ->
            (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
             | Some t -> namedVar t.Text
             | None -> st.Fresh ())
        | AnonType -> st.Fresh ()
        | AssocType ->
            // `Mul<'a,'b>.Result` — the projection is not a type FUNCTION
            // (unification stays first-order): it is a fresh variable
            // bound by the constraint `Mul<'a,'b> with Result = 'r` at
            // this spot. Concrete arguments solve on the spot; generic
            // ones ride the enclosing declaration like any inferred
            // context.
            (match nodesOf n, tokensOf n |> List.tryLast with
             | inner :: _, Some assocTok when assocTok.Kind = Ident ->
                 let clsName =
                     match nodesOf inner with
                     | h :: _ ->
                         (match tokensOf h |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                          | Some t -> t.Text
                          | None -> "?")
                     | [] ->
                         (match tokensOf inner |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                          | Some t -> t.Text
                          | None -> "?")
                 let args =
                     nodesOf inner |> List.tail
                     |> List.filter (fun m -> isTypeKind m.NodeKind)
                     |> List.map (typeFromNode vars)
                 (match dictTryFind classes.Classes clsName with
                  | Some cd when List.contains assocTok.Text cd.Assoc ->
                      if cd.Params.Length <> args.Length then
                          vecAdd diags
                              (assocTok.Offset,
                               "class " + clsName + " takes " + string cd.Params.Length
                               + " type arguments, not " + string args.Length)
                      let r = st.Fresh ()
                      let con = { Class = clsName; Args = args; Assoc = [ assocTok.Text, r ] }
                      addWanted assocTok.Offset con
                      vecAdd projCons con
                      r
                  | Some cd ->
                      vecAdd diags
                          (assocTok.Offset,
                           "class " + cd.Name + " has no associated type " + assocTok.Text)
                      st.Fresh ()
                  | None ->
                      vecAdd diags
                          (assocTok.Offset,
                           clsName + " is not a class, so it has no associated type to project")
                      st.Fresh ())
             | _ -> st.Fresh ())
        | NamedType ->
            let nameTok =
                tokensOf n |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
            let name = match nameTok with Some t -> t.Text | None -> "?"
            (match expandAliasAt nameTok name [] with
             | Some t -> t
             | None ->
                 TCon ((match nameTok with
                        | Some t -> writtenTypeName t 0
                        | None -> name), []))
        | AppType ->
            (match nodesOf n with
             | head :: _ ->
                 let args =
                     nodesOf n |> List.tail |> List.filter (fun m -> isTypeKind m.NodeKind)
                     |> List.map (typeFromNode vars)
                 (match nodesOf n |> List.tryHead with
                  | Some h when h.NodeKind = NamedType ->
                      let nameTok =
                          tokensOf h |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
                      let name =
                          match nameTok with
                          | Some t -> t.Text
                          | None -> "?"
                      (match expandAliasAt nameTok name args with
                       | Some t -> t
                       | None ->
                           // an abbreviation applied at the WRONG argument
                           // count used to fall through silently and invent
                           // a type named after itself — the error then
                           // surfaced far away, against a type that does
                           // not exist. Only when no REAL type of this name
                           // exists at this count: that one is legitimate.
                           (match dictTryFind aliases name with
                            | Some (ps, _) when
                                  not (List.isEmpty args)
                                  && ps.Length <> args.Length
                                  && arityName name args.Length = name ->
                                (match tokensOf h |> List.tryHead with
                                 | Some ht ->
                                     vecAdd diags
                                         (ht.Offset,
                                          "the abbreviation " + name + " takes "
                                          + string ps.Length + " type argument"
                                          + (if ps.Length = 1 then "" else "s")
                                          + ", not " + string args.Length)
                                 | None -> ())
                            | _ -> ())
                           TCon ((match nameTok with
                                  | Some t -> writtenTypeName t args.Length
                                  | None -> arityName name args.Length), args))
                  | _ ->
                      match typeFromNode vars head with
                      | TCon (name, []) -> TCon (name, args)
                      | TVar _ as hv when args.Length > 0 ->
                          // `'f<_>` in a parameter list DECLARES a kind —
                          // the type is just the constructor variable.
                          // `'f<'a>` is a real application: TApp.
                          let argNodes =
                              nodesOf n |> List.tail |> List.filter (fun m -> isTypeKind m.NodeKind)
                          if head.NodeKind = VarType
                             && argNodes |> List.forall (fun m -> m.NodeKind = AnonType) then hv
                          else TApp (hv, args)
                      | other -> other)
             | [] -> st.Fresh ())
        | PostfixType ->
            (match nodesOf n, tokensOf n with
             | [ inner ], [ t ] when t.Kind = Ident ->
                 let arg = typeFromNode vars inner
                 (match expandAlias t.Text [ arg ] with
                  | Some ty -> ty
                  | None -> TCon (writtenTypeName t 1, [ arg ]))
             | [ inner ], _ -> TCon ("array", [ typeFromNode vars inner ])   // int[]
             | _ -> st.Fresh ())
        | FunType ->
            (match nodesOf n with
             | [ a; b ] -> TFun (typeFromNode vars a, typeFromNode vars b)
             | _ -> st.Fresh ())
        | TupleType ->
            TTuple (nodesOf n |> List.filter (fun m -> isTypeKind m.NodeKind) |> List.map (typeFromNode vars))
        | StructTupleType ->
            // the same generic struct the expression and pattern forms use
            let rec elems (m : GreenNode) =
                if m.NodeKind = ParenType || m.NodeKind = TupleType then
                    nodesOf m |> List.filter (fun x -> isTypeKind x.NodeKind) |> List.collect elems
                else [ m ]
            let ts =
                nodesOf n |> List.filter (fun m -> isTypeKind m.NodeKind) |> List.collect elems
            TCon ("StructTuple" + string ts.Length, ts |> List.map (typeFromNode vars))
        | ParenType ->
            (match nodesOf n with
             | [ inner ] -> typeFromNode vars inner
             | _ -> st.Fresh ())
        | _ -> st.Fresh ()

    // ---- literals ---------------------------------------------------------

    // ---- the class layer ---------------------------------------------------
    // Wanted constraints accumulate as inference proceeds and are solved to
    // fixpoint. Anything still unsolved when a binding generalizes becomes
    // part of its scheme — the caller inherits the obligation.

    /// class-member use offset -> the instance member it resolved to
    let classUsesRaw = vecNew<int * Classes.InstMember> ()
    let classPendingRaw = vecNew<int * string> ()
    /// the TYPE each pending class use waited on, judged at the end of the
    /// file: a variable no binding of this file generalizes is one nothing
    /// will ever stamp, and the use would trap
    let classPendingTypes = vecNew<int * string * Type> ()
    /// pendingClassUses indexes already resolved IN SCOPE (a GADT clause
    /// resolves its own uses while the branch's refinements still hold)
    let classUseConsumed = dictNew<int, bool> ()
    /// class-member uses parked until solving finishes: the instance is
    /// often only pinned down by a later unification
    /// (offset, member, constraint, byName). A use written as a NAME
    /// (`Add.(+)`) must denote a function even at a primitive instance; one
    /// written as an operator (`a + b`) emits the instruction instead.
    let pendingClassUses = vecNew<int * string * Constraint * bool * Type list> ()
    /// dot-callable class members: member name -> (class, anchor param NAME)
    let dotMembers = dictNew<string, string * string> ()
    /// INSTANCE member definitions — a dot whose last ident resolves here
    /// is a member access, never a module qualification
    let instMemberDefs = dictNew<string * int, bool> ()
    /// offsets whose fieldOwner is a `$clsdot:` marker — the deferred
    /// owner flush must not overwrite these
    let clsDotOffsets = dictNew<int, bool> ()
    // ---- existential cases: `| Many of 'm<'a> when ListLike<'m>` --------
    // the ctor PACKS the chosen instance's members into hidden payload
    // slots; a MATCH binds them and the branch's member calls dispatch
    // through the bound slots — no instance is ever chosen at the use.
    let existCtor = dictNew<string * int, string> ()      // ctor def -> case
    /// [<Struct>] decls and enums, for the compiler-derived Unmanaged
    /// instances: (name, params, field types); enums carry no fields
    let unmanagedCands = vecNew<string * Var list * Type list> ()

    let unmanagedDerived = dictNew<string, bool> ()
    /// derive `instance Unmanaged<T>` for a [<Struct>] whose fields qualify.
    /// Runs EAGERLY at the declaration — an eager solveWanted inside a later
    /// binding (an arithmetic operator solves greedily) must find it — and
    /// again at end-of-file for structs whose field types come later.
    let deriveUnmanaged (tn : string) (ps : Var list) (fts : Type list) : unit =
        if (dictTryFind unmanagedDerived tn).IsNone then
            let prims =
                [ "int"; "uint32"; "int64"; "uint64"; "int16"; "uint16"; "byte"; "sbyte"
                  "char"; "bool"; "float"; "float32"; "float16"; "double"; "single"
                  "nativeint"; "unativeint" ]
            let rec um (t : Type) : bool =
                match prune t with
                | TCon (p, []) -> List.contains p prims || (dictTryFind structTypes p).IsSome
                | TCon (p, args) -> (dictTryFind structTypes p).IsSome && List.forall um args
                | TVar v -> ps |> List.exists (fun q -> prunedId q = prunedId v)
                | _ -> false
            if fts |> List.forall um then
                dictSet unmanagedDerived tn true
                Classes.addInstance classes
                    { Class = "Unmanaged"; Params = ps
                      Head = [ TCon (tn, ps |> List.map TVar) ]
                      Assoc = []
                      Context = ps |> List.map (fun q -> { Class = "Unmanaged"; Args = [ TVar q ]; Assoc = [] })
                      Members = []; Builtin = true; Path = path
                      Offset = 0 }
    /// subtype-bounded case vars: ctor def -> (quantified index, iface)
    let existSubCtor = dictNew<string * int, (int * string) list> ()
    let pendingSubChecks = vecNew<int * Type * string> ()
    let patGivens = vecNew<int * string * Constraint> ()  // patOff, case, con
    /// every `match`/`function`: its keyword offset and its clauses' pattern
    /// nodes (alternatives) with whether the clause has a guard
    let matchSites = vecNew<int * (GreenNode list * bool) list> ()
    let patSubs = vecNew<int * Type * string> ()          // patOff, payload ty, iface
    let skolemCases = dictNew<int, int * string> ()       // var id -> patOff, class
    let dictUsesRaw = vecNew<int * (int * int)> ()        // useOff -> patOff, memberIdx
    let packSitesRaw = vecNew<int * string * Constraint * Type list> ()
    let existMatchRaw = vecNew<int * string> ()           // patOff, case
    /// which class DECLARED the member at (path, offset) — the bare name
    /// is no longer unique across classes, so ownership keys on the def
    let memberOwnerByDef = dictNew<string * int, string> ()
    /// which class declares the member a USE resolved to, or None.
    ///
    /// A class member's name is global, so a use in another file can only be
    /// recognized BY NAME — and a name is a poor witness: `show`, `create`,
    /// `read`, `min` and `compare` are all class members here, and all of
    /// them are names a program legitimately binds. Taking such a binding's
    /// use for the class member ran the INSTANCE body in its place, silently:
    /// `let show (x : 'a) = "v(" + string x + ")"` answered "7" for `show 7`,
    /// its literal parts gone, because the body executed was Show's
    /// (~/claude/fpp-base-snags.md #45).
    ///
    /// The name counts only when the definition it resolved to LIVES WHERE
    /// THE CLASS WAS DECLARED — a member declaration sits inside its class,
    /// so its file and a position after the class' own token are what no
    /// ordinary binding elsewhere can imitate.
    let memberOwnerOfUse (d : Resolve.Definition) (name : string) : string option =
        match dictTryFind memberOwnerByDef (d.Path, d.Offset) with
        | Some cls -> Some cls
        | None ->
            match dictTryFind classes.MemberOwner name with
            | Some cls ->
                (match dictTryFind classes.Classes cls with
                 | Some cd when cd.Path = d.Path && d.Offset >= cd.Offset -> Some cls
                 | _ -> None)
            | None -> None
    /// operator offset -> the left operand's type, for the backend
    let opTypesRaw = vecNew<int * Type> ()
    let exprTypesRaw = vecNew<int * int * Type> ()

    /// superclass requirements of this file's instances, verified once the
    /// whole file has registered its declarations
    let pendingSuperChecks = vecNew<int * string * Constraint> ()
    /// bare idents whose whole resolution chain bottomed out at fresh
    let freshIdentsRaw = vecNew<int> ()
    // name tokens that turned out to be NAMED ARGUMENTS (`recursive = true`
    // against a callee that declares `recursive`): the overload demand types
    // the element as an equality first, bottoming the name out at a fresh
    // variable — but the name is an argument LABEL, not a value use, so it
    // must not feed the resolver's unbound-value cross-check
    let namedArgNameOffs = vecNew<int> ()

    // ---- derived Arb instances -------------------------------------------
    // A record or union with no written Arb instance GETS one, GENERIC in
    // the type's own parameters: fields generate recursively, a union picks
    // a case at random. Registered on demand AND eagerly for every declared
    // shape, so a stamped generic use resolves even when no ground demand
    // ever named the type. The body is synthesized by lowering.
    /// class DOT-members: a member the receiver's own type declares wins;
    /// when the receiver declares NO such member, the classes' anchored
    /// members answer `xs.Count` — BEFORE the core's by-name field guess,
    /// which would otherwise bind the access to an unrelated record
    let dotMemberOwner (name : string) : (string * string) option =
        match dictTryFind dotMembers name with
        | Some x -> Some x
        | None ->
            // a class declared in ANOTHER file: the shared table carries
            // its dot-member names
            dictPairs classes.Classes
            |> List.tryPick (fun ((_ : string), cd) ->
                if List.contains name cd.DotMembers then Some (cd.Name, "") else None)

    let classDotFallback (offset : int) (recvTy : Type) (result : Type) (name : string) : bool =
            match dotMemberOwner name with
            | Some (cls, _) ->
                (match dictTryFind classes.Classes cls with
                 | Some cd ->
                     (match cd.Members |> List.tryFind (fun (mn, _) -> mn = name) with
                      | Some (_, msch) ->
                          let ty, fresh, cs = instantiateTracked msch
                          (match prune ty with
                           | TFun (r0, rest) ->
                               if (Types.unify r0 recvTy).IsSome then false
                               else
                                   unifyAt offset result rest
                                   for c in cs do addWanted offset c
                                   (match cs |> List.tryFind (fun c -> c.Class = cls) with
                                    | Some c -> vecAdd pendingClassUses (offset, name, c, true, fresh)
                                    | None -> ())
                                   vecAdd fieldOwnersRaw (offset, "$clsdot:" + name)
                                   dictSet clsDotOffsets offset true
                                   true
                           | _ -> false)
                      | None -> false)
                 | None -> false)
            | None -> false

    let tryResolveDot (force : bool) (offset : int) (recvTy : Type) (result : Type) (name : string) : bool =
        let classFirst =
            (dotMemberOwner name).IsSome
            && (match prune recvTy with
                | TCon (tn, _) -> List.isEmpty (fieldCandidates (tn + "." + name))
                | _ -> false)
        if classFirst then
            classDotFallback offset recvTy result name
            || tryResolveDotCore force offset recvTy result name
        else
            tryResolveDotCore force offset recvTy result name
            || classDotFallback offset recvTy result name

    /// union name -> (its parameters, cases as (name, payload components))
    let unionCasesReg = dictNew<string, Var list * (string * Type list) list> ()
    /// `C()` sites whose head named a type with no visible constructor at
    /// the moment of typing — judged AFTER the walk, when every `new`
    /// member has registered
    let noCtorSitesRaw = vecNew<int * string> ()
    /// a GADT declares per-case signatures; deriving those would be wrong
    let unionGadt = dictNew<string, bool> ()
    /// types declared as RECORDS — classes never derive (their constructor
    /// is the only sanctioned builder)
    let recordsReg = dictNew<string, bool> ()
    /// types declared as UNIONS, for the inherit check below (same-file
    /// resolution only, like recordsReg)
    let unionsReg = dictNew<string, bool> ()
    let arbDeriveRaw = vecNew<string * string * int * bool * int list * (string * Type list) list> ()
    /// the same shape for DERIVED Ordered instances: Lower builds the bodies
    let ordDeriveRaw = vecNew<string * string * int * bool * Var list * (string * Type list) list> ()
    /// and for DERIVED Show instances
    let showDeriveRaw = vecNew<string * string * int * bool * Var list * (string * Type list) list> ()
    /// `%A` holes whose type has NO renderer: lowering keeps the walker there
    let showUnsolved = vecNew<int> ()
    /// every `%A` hole and the type it renders
    let showHolesRaw = vecNew<int * Type> ()
    /// `string x` sites whose argument is STRUCTURED: they render through the
    /// Show class' `str` member, the same way `%A` renders through `show`.
    let strHolesRaw = vecNew<int * Type> ()
    /// type name -> the synthesized instance's offset, so a WRITTEN instance
    /// arriving later (a generated file lands after the type it derives for)
    /// can evict the derived one instead of overlapping with it
    let arbDerived = dictNew<string, int> ()
    let mutable arbSynthNext = 300000000

    /// F# DERIVES structural comparison for every record and union. Asking an
    /// author to write `instance Ordered<T>` by hand for each one is a
    /// divergence with no upside now that the comparator agrees with a
    /// hand-written instance: the backend lowers `$class:Ordered:compare:T`
    /// straight to the structural comparator, which walks a record's fields in
    /// DECLARATION order (mixed records stopped being reordered for exactly
    /// this reason). So a demand that finds no instance registers a PRIMITIVE
    /// one — no bodies, the backend supplies the operation — and re-queues. A
    /// type that writes its own instance never reaches here; this fires only
    /// after selection has already failed.
    let orderedDerived = dictNew<string, bool> ()
    /// n fresh type variables. Total on purpose: a `failwith` here would run
    /// inside the compiler's own solve loop, and the self-host compile threw
    /// exactly that.
    let varsOf (n : int) : Var list =
        List.init n (fun _ -> st.Fresh ())
        |> List.choose (fun t -> match t with TVar v -> Some v | _ -> None)
    /// A union declared in ANOTHER file, rebuilt from its case constructors'
    /// schemes (`$unioncase:` names where each lives): its parameters and each
    /// case's payload, in terms of ONE fresh set of parameter variables. The
    /// registers below (`unionCasesReg`, `recordsReg`) hold this file's types
    /// only, so `Map.ofList [ k, v ]` with another file's record or union as
    /// the key had no derived Ordered at all — "no instance Ordered<Sym>" —
    /// while the two files concatenated were fine.
    let foreignUnionShape (tn : string) : (Var list * (string * Type list) list) option =
        match dictTryFind ifaces ("$unioncase:" + tn) with
        | None -> None
        | Some entries ->
            let resultArgs (b : Type) =
                match prune b with
                | TFun (_, r) -> (match prune r with TCon (_, a) -> a | _ -> [])
                | TCon (_, a) -> a
                | _ -> []
            let schs =
                entries |> List.map (fun (s, _) ->
                    let i = s.IndexOf "|"
                    s.Substring (0, i), dictTryFind shared (s.Substring (i + 1)))
            if List.isEmpty schs || schs |> List.exists (fun (_, so) -> so.IsNone) then None
            else
                let n = match schs with (_, Some s0) :: _ -> List.length (resultArgs s0.Body) | _ -> 0
                let ps = varsOf n
                if List.length ps <> n then None
                else
                    let cases =
                        schs |> List.map (fun (cn, so) ->
                            let sch = so.Value
                            let subst = dictNew<int, Type> ()
                            resultArgs sch.Body |> List.iteri (fun i a ->
                                match prune a with
                                | TVar v when i < n -> dictSet subst (prunedId v) (TVar (List.item i ps))
                                | _ -> ())
                            let comps =
                                match prune sch.Body with
                                | TFun (p, _) ->
                                    (match prune (substVars subst p) with
                                     | TTuple ts -> ts
                                     | one -> [ one ])
                                | _ -> []
                            cn, comps)
                    Some (ps, cases)
    let unionShapeOf (tn : string) : (Var list * (string * Type list) list) option =
        match dictTryFind unionCasesReg tn with
        | Some sh -> Some sh
        | None -> foreignUnionShape tn
    let isRecordType (tn : string) : bool =
        (dictTryFind recordsReg tn).IsSome || (dictTryFind ifaces ("$record:" + tn)).IsSome
    let deriveOrdered (tn : string) : bool =
        if (dictTryFind orderedDerived tn).IsSome then true
        else
            let ps =
                match unionShapeOf tn with
                | Some (ps, _) -> Some ps
                | None ->
                    if isRecordType tn then Some []
                    else
                        // the PRELUDE's own structural unions are not in the
                        // registry a user compilation sees, and F# derives
                        // comparison for them too. Declaring the instances in
                        // the prelude instead was TRIED and broke the byte
                        // fixpoint — a statically present instance perturbs
                        // selection while a derived one only appears where it
                        // is demanded.
                        let want = match tn with
                                   | "Option" | "ValueOption" -> 1
                                   | "Result" -> 2
                                   | _ -> 0 - 1
                        if want < 0 then None
                        else
                            let vs = varsOf want
                            if List.length vs = want then Some vs else None
            // the type's STRUCTURE, when this compilation can see it: a real
            // body compares each component through the COMPONENT's instance,
            // where the walker only sees words (and read a uint32 payload as
            // a signed one). Without a visible structure the instance stays
            // primitive and the walker serves, as before.
            let shape =
                match unionShapeOf tn with
                | Some (ps2, cases) -> Some (ps2, cases, true)
                | None when (match ps with Some _ -> true | None -> false)
                            && (tn = "Option" || tn = "ValueOption" || tn = "Result") ->
                    // the PRELUDE's own structural unions: a user compilation
                    // cannot see their cases, so the structure is spelled here
                    let ps2 = match ps with Some v -> v | None -> []
                    let a0 = TVar (List.item 0 ps2)
                    (match tn with
                     | "Option" -> Some (ps2, [ "None", []; "Some", [ a0 ] ], true)
                     | "ValueOption" -> Some (ps2, [ "ValueNone", []; "ValueSome", [ a0 ] ], true)
                     | _ ->
                         let e0 = TVar (List.item 1 ps2)
                         Some (ps2, [ "Ok", [ a0 ]; "Error", [ e0 ] ], true))
                | None ->
                    if isRecordType tn then
                        let fs =
                            fieldsOwnedBy tn
                            |> List.choose (fun (k, fi) ->
                                if fi.TypeName = tn && fi.DefKey.IsNone && not fi.IsStatic
                                   && k.StartsWith (tn + ".")
                                   && not ((k.Substring (tn.Length + 1)).Contains ".") then
                                    Some (fi.Params, (k.Substring (tn.Length + 1), [ fi.FieldType ]))
                                else None)
                        (match fs with
                         | [] -> None
                         | (ps2, _) :: _ -> Some (ps2, fs |> List.map snd, false))
                    else None
            match ps with
            | None -> false
            | Some ps ->
                dictSet orderedDerived tn true
                let comparable =
                    match shape with
                    | Some (_, entries, _) ->
                        not (List.isEmpty entries)
                        && entries |> List.forall (fun (_, comps) ->
                               comps |> List.forall (fun t ->
                                   match prune t with
                                   | TFun (_, _) -> false
                                   | _ -> true))
                    | None -> false
                match shape with
                | Some (ps2, entries, isUnion) when comparable ->
                    let off = arbSynthNext
                    // ROOM for the body's own binders: the generated comparer
                    // names one per component and per case pair, all keyed by
                    // offsets above this one, and a 10-wide stride had them
                    // land on the NEXT derivation's function
                    arbSynthNext <- arbSynthNext + 100000
                    let headArgs = ps2 |> List.map TVar
                    vecAdd ordDeriveRaw
                        (tn, instName (TCon (tn, headArgs)), off, isUnion, ps2, entries)
                    let ctx =
                        entries
                        |> List.collect (fun (_, comps) -> comps)
                        |> List.map (fun t -> { Class = "Ordered"; Args = [ t ]; Assoc = [] })
                    Classes.addInstance classes
                        { Class = "Ordered"; Params = ps2
                          Head = [ TCon (tn, headArgs) ]
                          Assoc = []
                          Context = ctx
                          Members = [ "compare", { MPath = path; MOffset = off; MName = "$ordD@" + tn; MTakesUnit = false; MTupled = false; MInst = [] } ]
                          Builtin = false; Path = path; Offset = off }
                    true
                | _ ->
                    Classes.addInstance classes
                        { Class = "Ordered"; Params = ps
                          Head = [ TCon (tn, ps |> List.map TVar) ]
                          Assoc = []
                          // every component must be comparable too, as F#'s
                          // derived comparison demands
                          Context = ps |> List.map (fun p -> { Class = "Ordered"; Args = [ TVar p ]; Assoc = [] })
                          Members = []
                          Builtin = true; Path = path; Offset = 0 }
                    true

    /// F# renders EVERY record and union with `%A`; a user type gets a Show
    /// instance derived the way its comparison is, with a body Lower builds
    /// out of the type's own structure.
    let showDerived = dictNew<string, bool> ()
    let deriveShow (tn : string) : bool =
        if (dictTryFind showDerived tn).IsSome then true
        else
            let shape =
                match unionShapeOf tn with
                | Some (ps2, cases) -> Some (ps2, cases, true)
                | None ->
                    if isRecordType tn then
                        let fs =
                            fieldsOwnedBy tn
                            |> List.choose (fun (k, fi) ->
                                if fi.TypeName = tn && fi.DefKey.IsNone && not fi.IsStatic
                                   && k.StartsWith (tn + ".")
                                   && not ((k.Substring (tn.Length + 1)).Contains ".") then
                                    Some (fi.Params, (k.Substring (tn.Length + 1), [ fi.FieldType ]))
                                else None)
                        (match fs with
                         | [] -> None
                         | (ps2, _) :: _ -> Some (ps2, fs |> List.map snd, false))
                    else None
            match shape with
            | None -> false
            | Some (ps2, entries, isUnion) ->
                let renderable =
                    not (List.isEmpty entries)
                    && entries |> List.forall (fun (_, comps) ->
                           comps |> List.forall (fun t ->
                               match prune t with
                               | TFun (_, _) -> false
                               | _ -> true))
                if not renderable then false
                else
                    dictSet showDerived tn true
                    let off = arbSynthNext
                    arbSynthNext <- arbSynthNext + 100000
                    let headArgs = ps2 |> List.map TVar
                    vecAdd showDeriveRaw
                        (tn, instName (TCon (tn, headArgs)), off, isUnion, ps2, entries)
                    let ctx =
                        entries
                        |> List.collect (fun (_, comps) -> comps)
                        |> List.map (fun t -> { Class = "Show"; Args = [ t ]; Assoc = [] })
                    Classes.addInstance classes
                        { Class = "Show"; Params = ps2
                          Head = [ TCon (tn, headArgs) ]
                          Assoc = []
                          Context = ctx
                          // `str` (what `string x` answers) IS `show` for a
                          // record or union: .NET keeps the structured form,
                          // quotes and all. Only the containers differ, and
                          // they are hand-written in the prelude.
                          Members = [ "show", { MPath = path; MOffset = off; MName = "$showD@" + tn; MTakesUnit = false; MTupled = false; MInst = [] }
                                      "str", { MPath = path; MOffset = off; MName = "$showD@" + tn; MTakesUnit = false; MTupled = false; MInst = [] } ]
                          Builtin = false; Path = path; Offset = off }
                    true

    let deriveArbGeneric (tn : string) : bool =
        if (dictTryFind arbDerived tn).IsSome then true
        elif (dictTryFind unionGadt tn).IsSome then false
        else
            let hasWritten =
                match dictTryFind classes.Instances "Arb" with
                | Some insts ->
                    vecToList insts
                    |> List.exists (fun i ->
                        match i.Head with
                        | [ h ] ->
                            (match prune h with
                             | TCon (hn, _) -> hn = tn
                             | _ -> false)
                        | _ -> false)
                | None -> false
            if hasWritten then false
            else
                let shape =
                    match unionShapeOf tn with
                    | Some (ps, cases) -> Some (ps, cases, true)
                    | None ->
                        if isRecordType tn then
                            let fs =
                                fieldsOwnedBy tn
                                |> List.choose (fun (k, fi) ->
                                    if fi.TypeName = tn && fi.DefKey.IsNone && not fi.IsStatic
                                       && k.StartsWith (tn + ".")
                                       && not ((k.Substring (tn.Length + 1)).Contains ".") then
                                        Some (fi.Params, (k.Substring (tn.Length + 1), [ fi.FieldType ]))
                                    else None)
                            (match fs with
                             | [] -> None
                             | (ps, _) :: _ -> Some (ps, fs |> List.map snd, false))
                        else None
                match shape with
                | None -> false
                | Some (ps, entries, isUnion) ->
                    // every component must be generatable: a concrete type,
                    // or one of the TYPE'S OWN parameters (those resolve per
                    // stamp). A function, or a foreign variable, refuses.
                    let generable =
                        entries |> List.forall (fun (_, comps) ->
                            comps |> List.forall (fun t ->
                                match prune t with
                                | TFun (_, _) -> false
                                | TVar v -> ps |> List.exists (fun p -> prunedId p = v.Id)
                                | _ -> true))
                    if not generable || List.isEmpty entries then false
                    else
                        let off = arbSynthNext
                        arbSynthNext <- arbSynthNext + 10
                        let name2 = "$arbD@" + tn
                        dictSet arbDerived tn off
                        let headArgs = ps |> List.map TVar
                        vecAdd arbDeriveRaw
                            (tn, instName (TCon (tn, headArgs)), off, isUnion,
                             ps |> List.map prunedId, entries)
                        let ctx =
                            entries
                            |> List.collect (fun (_, comps) -> comps)
                            |> List.map (fun t -> { Class = "Arb"; Args = [ t ]; Assoc = [] })
                        Classes.addInstance classes
                            { Class = "Arb"; Params = ps
                              Head = [ TCon (tn, headArgs) ]
                              Assoc = []
                              Context = ctx
                              Members = [ "arbitrary", { MPath = path; MOffset = off; MName = name2; MTakesUnit = false; MTupled = false; MInst = [] } ]
                              Builtin = false; Path = path; Offset = off }
                        true

    /// One solving pass. Returns whether anything changed, and the wanteds
    /// that survive.
    let solveOnce () : bool =
        if wanted |> List.forall stillBlocked then false
        else
        let mutable progress = false
        let survivors = vecNew<WEntry> ()
        let queue = vecNew<WEntry> ()
        // an entry nothing has moved keeps the answer it already got, and
        // skips selection entirely — it does still SURVIVE, so the pool it
        // rebuilds is the same pool
        // re-pin over the pool: an argument that was a variable when the
        // constraint was posed may have settled since, and two entries that
        // could not share a key then can share one now
        for w in wanted do pinAssoc w.WCon
        for w in wanted do
            if stillBlocked w then vecAdd survivors w else vecAdd queue w
        let mutable i = 0
        // an instance context that re-demands its own class would grow the
        // queue forever INSIDE this pass — dedupe repeats, bound the work
        let seenKey = dictNew<string, bool> ()
        // the key must separate what is genuinely distinct: variables by ID
        // (typeString prints two different 'a alike, and a key collision
        // STARVES the later wanted — it re-deduped against a leftover every
        // pass and its discharge never ran), and the SITE, so two call sites
        // sharing a constraint each get their assoc pinned. What remains
        // deduped is one site re-demanding the same constraint in one pass.
        let keyOf (offset : int) (c : Constraint) =
            string offset + "|" + c.Class + "|" + String.concat "," (List.map Classes.dumpTy c.Args)
        let budget = vecLen queue * 4 + 256
        while i < vecLen queue && i < budget do
            let entry = vecGet queue i
            let offset = entry.WOff
            let c = entry.WCon
            i <- i + 1
            // main's SITE-keyed dedup, this branch's WEntry pool: the key
            // gained the offset so two call sites sharing a constraint each
            // get their assoc pinned, and the pool carries the entry whole
            let k = keyOf offset c
            if (dictTryFind seenKey k).IsSome then vecAdd survivors entry
            else
            dictSet seenKey k true
            match (match byGiven c with
                   | Some a -> Some a
                   | None ->
                       match dictTryFind seatGivens offset with
                       | Some gs -> givenMatch gs c
                       | None -> None) with
            | Some assoc ->
                progress <- true
                for n, ty in c.Assoc do
                    match assoc |> List.tryFind (fun (an, _) -> an = n) with
                    | Some (_, gt) -> unifyAt offset ty gt
                    | None -> ()
            | None ->
                // ordering on TUPLES is structural, as in F#: the builtin
                // instance demands orderedness of every component instead
                match c.Class, c.Args |> List.map prune with
                | "Ordered", [ TTuple ts ] ->
                    progress <- true
                    for t in ts do
                        vecAdd queue (mkW offset { Class = "Ordered"; Args = [ t ]; Assoc = [] })
                | _ ->
                match Classes.select classes ((dictTryFind eagerSeats offset).IsSome) c.Class c.Args c.Assoc with
                | Classes.Solved (inst, sub) ->
                    progress <- true
                    // an instance variable that appears only in the CONTEXT
                    // or an associated type — 'c in `when Add<'a,'b> = 'c` —
                    // is not bound by the head match, so it is missing from
                    // `sub`. Left alone it is ONE variable shared by every
                    // use of the instance: the first use's element type
                    // leaked into all later ones. Freshen it per use, which
                    // is what "freshened per match" always meant.
                    let scanExtra (t : Type) : unit =
                        for v in freeVars t do
                            if (dictTryFind sub v.Id).IsNone then dictSet sub v.Id (st.Fresh ())
                    for _, it in inst.Assoc do scanExtra it
                    for ctx in inst.Context do
                        for a2 in ctx.Args do scanExtra a2
                        for _, at2 in ctx.Assoc do scanExtra at2
                    for n, ty in c.Assoc do
                        match inst.Assoc |> List.tryFind (fun (an, _) -> an = n) with
                        | Some (_, it) -> unifyAt offset ty (Classes.substInst sub it)
                        | None ->
                            vecAdd diags (offset, "instance " + inst.Class + " does not define the associated type " + n)
                    for ctx in inst.Context do
                        vecAdd queue (mkW offset (mapConstraint (Classes.substInst sub) ctx))
                | Classes.Improve inst ->
                    // exactly one instance could still apply, so its head is
                    // forced: committing to it is improvement, not a guess
                    progress <- true
                    let sub = dictNew<int, Type> ()
                    for v in inst.Params do dictSet sub v.Id (st.Fresh ())
                    let mutable failed = false
                    List.iter2
                        (fun h a ->
                            match unify (Classes.substInst sub h) a with
                            | Some err ->
                                failed <- true
                                vecAdd diags (offset, err)
                            | None -> ())
                        inst.Head c.Args
                    // a FAILED improvement is terminal: re-queueing the
                    // unchanged constraint would improve it again, forever,
                    // inside this very pass — the fuel counter never fires
                    if not failed then vecAdd queue (mkW offset c)
                | Classes.Deferred ->
                    markBlocked entry
                    vecAdd survivors entry
                | Classes.Ambiguous insts ->
                    // overlapping instances that order neither way. More
                    // information cannot break the tie, so say so here
                    // rather than letting the use fall through unresolved.
                    if isGround c then
                        progress <- true
                        vecAdd diags
                            (offset,
                             "overlapping instances for " + c.Class + "<"
                             + String.concat ", " (List.map typeString c.Args)
                             + ">: " + String.concat " and " (insts |> List.map (fun i ->
                                 // render the `when` context too: two heads
                                 // that differ only there print identically,
                                 // and a context does not select (it is
                                 // discharged AFTER selection) — without it
                                 // the message reads as one instance twice
                                 i.Class + "<" + String.concat ", " (List.map typeString i.Head) + ">"
                                 + (if List.isEmpty i.Context then ""
                                    else
                                        " when "
                                        + String.concat " and " (i.Context |> List.map (fun k ->
                                            k.Class + "<" + String.concat ", " (List.map typeString k.Args) + ">")))))
                             + " — neither is more specific, and a `when` context does not select")
                    else
                        markBlocked entry
                        vecAdd survivors entry
                | Classes.NoInstance ->
                    if c.Class = "Show"
                       && (match c.Args |> List.map prune with
                           | [ TCon (tn, _) ] -> deriveShow tn
                           | _ -> false) then
                        // derived renderer: requeue, it exists now
                        progress <- true
                        vecAdd queue (mkW offset c)
                    elif c.Class = "Ordered"
                       && (match c.Args |> List.map prune with
                           | [ TCon (tn, _) ] -> deriveOrdered tn
                           | _ -> false) then
                        // derived structural comparison: requeue, it exists now
                        progress <- true
                        vecAdd queue (mkW offset c)
                    elif c.Class = "Arb"
                       && (match c.Args |> List.map prune with
                           | [ TCon (tn, _) ] -> deriveArbGeneric tn
                           | _ -> false) then
                        // derived on demand: requeue, the instance now exists
                        progress <- true
                        vecAdd queue (mkW offset c)
                    elif isGround c && c.Class = "Show" then
                        // `%A` is OPTIONAL: a type with no renderer of its own
                        // (a class, `obj`) falls back to the runtime walker
                        // rather than failing the compile. The site is
                        // recorded so lowering knows not to route it.
                        progress <- true
                        vecAdd showUnsolved offset
                    elif isGround c then
                        progress <- true
                        vecAdd diags
                            (offset,
                             "no instance " + c.Class + "<"
                             + String.concat ", " (List.map typeString c.Args) + ">")
                    else
                        markBlocked entry
                        vecAdd survivors entry
        // whatever the budget cut off survives untouched for the next pass
        while i < vecLen queue do
            vecAdd survivors (vecGet queue i)
            i <- i + 1
        wanted <- vecToList survivors
        progress

    /// Solve to fixpoint. Cheap: each pass either discharges a constraint or
    /// stops, and the store is small.
    let solveWanted () : unit =
        let mutable go = true
        let mutable fuel = 100
        while go && fuel > 0 do
            fuel <- fuel - 1
            go <- solveOnce ()

    /// The instance a resolved constraint selected, if it has a body for
    /// `member`. A builtin instance has none: the backend emits it directly.
    /// Close a binding over its type AND its context. Whatever the body left
    /// unsolved becomes the caller's obligation; anything the binding itself
    /// declared with `when` is kept whether or not the body needed it.
    /// > 0 while typing a nested let — those must neither solve nor move
    /// the wanted pool, which belongs to the enclosing top-level binding
    /// The type `base` denotes inside the type declaration being inferred.
    /// Set for the whole declaration, so members and `do` bindings alike see
    /// it.
    let mutable currentBase : Type option = None
    /// Mark (or unmark) every type parameter a signature wrote. Rigidity is
    /// a property of the BODY being typed, not of the variable forever.
    let setRigid (vars : Dict<string, Type>) (on : bool) : Var list =
        let touched = vecNew<Var> ()
        for _, t in dictPairs vars do
            match prune t with
            | TVar v ->
                // only ones this call actually changes come back, so an
                // enclosing binding's rigidity survives a nested one
                if v.Rigid <> on then
                    v.Rigid <- on
                    vecAdd touched v
            | _ -> ()
        vecToList touched

    /// The member-name token of a head that IS a member access, and nothing
    /// else — a qualified value or a constructor is somebody else's job.
    /// A bare name that is an OVERLOADED static of an auto-opened type: its
    /// owner. `Value 7` beside `static member Value(string)` and
    /// `Value(int)` bound to whichever overload the resolver saw last and
    /// rejected the other ("string vs int"), while `Attributes.Value 7`
    /// selected — so the bare use takes the qualified route.
    let overloadedStaticOwner (t : Token) : string option =
        match dictTryFind useDefs t.Offset with
        | Some d ->
            // a static declared in ANOTHER file is not in this file's
            // `staticMemberOwner`; the member table knows it by definition
            let owner =
                match dictTryFind staticMemberOwner (d.Path, d.Offset) with
                | Some tn -> Some tn
                | None ->
                    fieldsLabelled t.Text
                    |> List.tryPick (fun (_, (fi : FieldInfo)) ->
                        match fi.DefKey with
                        | Some (p, o) when fi.IsStatic && p = d.Path && o = d.Offset -> Some fi.TypeName
                        | _ -> None)
            (match owner with
             | Some tn when List.length (fieldCandidates (tn + "." + t.Text)) > 1 -> Some tn
             | _ -> None)
        | None -> None

    let memberDemandTok (head : GreenNode) : Token option =
        if head.NodeKind = IdentExpr then
            match tokensOf head with
            | [ t ] when t.Kind = Ident && (overloadedStaticOwner t).IsSome -> Some t
            | _ -> None
        elif head.NodeKind <> DotExpr then None
        else Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode head)

    /// What the pattern about to be typed must BE. Consumed by whoever
    /// reads it, so a nested pattern never inherits its parent's answer by
    /// accident — the parent passes it down deliberately or not at all.
    ///
    /// Only one question needs it: whether a parenthesised comma pattern
    /// destructures a REFERENCE tuple or a STRUCT one. Nothing in the
    /// pattern says, and F# reads it from the scrutinee — allowing
    /// `ValueSome (a, b)` over a struct-tuple payload while rejecting the
    /// same pattern in a `let`.
    /// Uses of parameters DECLARED `byref`/`outref`. F# dereferences a byref
    /// on read — but only a byref: a `ref` CELL is the same representation
    /// here and must not be touched, or `r.Contents` reads through the cell
    /// twice. So the declaration decides, not the type.
    let byrefParams = dictNew<int, bool> ()

    /// Suppresses the automatic dereference of a byref. A byref READ in F#
    /// means the value — `let x = location` copies what the cell holds — but
    /// two positions want the CELL: the operand of `&`, which forwards it,
    /// and the left of an assignment, which writes through it.
    let mutable noDeref = false

    let mutable patExpect : Type option = None
    /// typing a MATCH-CLAUSE pattern: or-alternatives there REBIND one name,
    /// and the alternatives must agree on its type — `| x, 0.0 | 0, x ->`
    /// bound x at int in one arm and float in the other, and `string x`
    /// answered off the wrong representation with no diagnostic anywhere.
    /// Parameters stay out: `let f (x : int) (x : string)` is legal
    /// shadowing, not an or-pattern.
    let mutable inClausePat = false

    /// What the expression about to be typed is expected to BE. Consumed by
    /// whoever reads it, so nothing inherits it by accident.
    ///
    /// One question needs it, and it is the mirror of the pattern one:
    /// `(a, b)` builds a REFERENCE tuple unless a struct tuple is what the
    /// context asks for. F# reads it the same way, and the library relies on
    /// it — `PairwiseCyclicV` stores `struct(v0, v1)` in its loop and
    /// `(v0, initial)` after it, into the same map.
    let mutable exprExpect : Type option = None


    let mutable letDepth = 0

    /// The enclosing binding's named type variables ('K of the member or
    /// class being typed). Written type arguments in EXPRESSION position
    /// (`HashMap<'K, 'V>(...)`) must resolve here — a fresh scope would
    /// disconnect them from the signature they name
    let mutable tyScope : Dict<string, Type> = dictNew<string, Type> ()
    /// the enclosing class' type variables while one of its `let`s is typed
    let mutable classLetScope : Dict<string, Type> option = None

    let retryBareStatics () : unit =
        // A BARE OVERLOADED STATIC used as a VALUE (`x |> AVal.map Value`)
        // is chosen by the function type its context gives it, which this
        // binding has settled by now. Left for the end-of-file retry, a later
        // binding (`input { mappedValue }`) picked a Yield overload against
        // the still-open element type first, and the right `Value` then no
        // longer fitted. F# resolves the method group within the binding.
        if bareStaticLive > 0 then
            let all = vecToList pendingDots
            let keep =
                all |> List.filter (fun (off, recv, res, nm) ->
                    not ((dictTryFind bareStaticParked off).IsSome
                         && tryResolveDot false off recv res nm))
            let solved = List.length all - List.length keep
            if solved > 0 then
                bareStaticLive <- bareStaticLive - solved
                vecTruncate pendingDots 0
                for x in keep do vecAdd pendingDots x

    let generalizeBinding (declared : Constraint list) (ty : Type) : Scheme =
        if letDepth > 0 then
            // a LOCAL binding: solving here is premature — `let acc = mempty`
            // has not met the annotation that ties its variable down yet, and
            // a lone instance would let improvement ground it. The wanteds
            // stay pooled for the enclosing top-level binding.
            //
            // And a local may NOT generalize a variable those wanteds
            // mention: its body is emitted once inside the enclosing
            // binding, so the operation must resolve through the ENCLOSING
            // substitution. Freshening the variable at the use severed that
            // tie — `let cmp a b = compare b a` in sortDescending kept its
            // constraint on a variable nothing ever pinned, and the compare
            // defaulted to int behind the body's back.
            let constrained =
                wanted
                |> List.collect (fun e -> constraintVars e.WCon)
                |> List.map (fun v -> v.Id)
                |> Set.ofList
            let sch = st.Generalize ty
            // spelled out, not `with`-copied: Quantified is also a FieldInfo
            // field, and the copy resolves its record by FIELD NAME
            { Quantified = sch.Quantified |> List.filter (fun v -> not (Set.contains v.Id constrained))
              Constraints = sch.Constraints
              Body = sch.Body }
        else
        // solve UNDER the binding's declared context: without it, a lone
        // instance lets improvement GROUND the annotated variable — a
        // `when Monoid<'a>` function silently became int-only
        let saved = givens
        givens <- givens @ declared
        solveWanted ()
        givens <- saved
        retryBareStatics ()
        // A RECORD LABEL STILL PARKED ON AN UNKNOWN RECEIVER is not generic.
        // `fun o -> o.soCalls` parks until the file's dots are retried, which
        // is after this binding generalizes — so the receiver and everything
        // hanging off the access (`List.sumBy`'s result, its Zero) were
        // quantified, each use freshened them, and the Zero defaulted to obj:
        // a stub. F# resolves the label on the spot and the binding is
        // monomorphic in it; pinning the variables to this level says the
        // same, and the retry then binds them once.
        for _, recv, res, nm in vecToList pendingDots do
            match prune recv, dictTryFind fields nm with
            | TVar _, Some fi when fi.DefKey.IsNone && not fi.IsStatic ->
                for v in freeVars recv @ freeVars res do
                    if v.Level > st.Level then v.Level <- st.Level
            | _ -> ()
        let sch = st.GeneralizeWith (declared @ List.map (fun e -> e.WCon) wanted) ty
        let moved (c : Constraint) =
            sch.Constraints |> List.exists (fun k -> System.Object.ReferenceEquals (k, c))
        wanted <- wanted |> List.filter (fun e -> not (moved e.WCon))
        sch

    /// Which function an operator or a named member resolves to.
    ///
    /// The rule is PER MEMBER, not per instance: a member the instance gives
    /// a body to is called; one it leaves out is a machine instruction. That
    /// is what lets `instance Floating<float>` write `exp` in source while
    /// `sqrt` stays an `f64.sqrt`, and what stops `compare`'s own body from
    /// calling itself through the `<` it is written with.
    ///
    /// A NAMED use additionally falls back to a generated wrapper, because a
    /// name has to denote something callable even where the operator is an
    /// instruction.
    let instanceMember (eager : bool) (byName : bool) (c : Constraint) (memberName : string)
                       (qfresh : Type list) : Classes.InstMember option =
        // `eager` for a member-body use (nothing to ride); a let-body OPEN
        // use answers None here and takes the caller's stamping fallback
        match Classes.select classes eager c.Class c.Args c.Assoc with
        | Classes.Solved (_, sub) when not eager && Classes.openSub sub ->
            // the TYPES committed in the solver; the CODE waits for the
            // stamp — binding here froze a later file's better instance out
            None
        | Classes.Solved (inst, sub) ->
            let nameTy (t : Type) : string =
                match prune t with
                // named like any other instantiation, ARGUMENTS and
                // all — an instance over `'a[]` reached at float[][]
                // must stamp at float[], not at a bare "array"
                | TCon (_, targs) when not (List.isEmpty targs) -> instConName t
                | TCon (n, _) -> n
                | TVar tv -> "#" + string tv.Id
                | TTuple _ -> instConName t
                | TFun _ -> "$ref"
                // an applied variable: `#7$<int>`, substituted at the stamp
                | TApp (_, _) -> typeConName t
                | _ -> ""
            // What the instance's own variables were matched to HERE. A
            // generic instance body is a template like any other generic
            // binding, and this is the instantiation that stamps it.
            let instArgs =
                inst.Params |> List.map (fun v ->
                    match (match dictTryFind sub v.Id with
                           | Some t -> Some t
                           | None -> dictTryFind sub (prunedId v)) with
                    | Some t -> nameTy t
                    | None -> "")
            // THE INSTANCE MEMBER'S BODY NAMES VARIABLES THE HEAD DOES NOT.
            // `instance Mul<M33<'a>, V3<'b>>` with
            // `type Result = V3<Mul<'a,'b>.Result>` projects a THIRD type, and
            // the member body is written in it: the record literal is
            // `{V3$<#N>| ...}` and each addition is a `+@#M` operator marker at
            // that same type. The stamp's instantiation is POSITIONAL over the
            // member scheme's `Quantified`, which covers the head's two and
            // nothing else, so every one of those names stayed symbolic in the
            // CLONE — markers the linear backend has no runtime dispatch for,
            // and a record literal at no known element type. A float matrix
            // times a float vector built a V3 of nothing.
            //
            // They are not guesses: the class member's own scheme says WHERE
            // the projection sits in the member's type (its constraint names
            // the variable), and the use has already settled both the class
            // arguments and the projection. So substituting the use into the
            // class member's shape gives a fully concrete type to match the
            // INSTANCE member's scheme against, and the match binds the body's
            // variables structurally. They ride the stamp as named entries
            // (`#N=float`) beside the positional ones — the shape Link already
            // uses for a class static's free variables.
            //
            // MATCH THE INSTANCE MEMBER'S OWN SCHEME, not the instance's
            // declared associated type. The declaration's `type Result = ...`
            // is typed with its own copy of the head variables (?18199, ?18200)
            // while the member bodies get another (?18216, ?18217), so binding
            // through the declaration resolved a variable no body ever names.
            let extraArgs (k : Classes.InstMember) : string list =
                let acc = dictNew<int, string> ()
                let rec bind (decl : Type) (actual : Type) : unit =
                    match prune decl, prune actual with
                    | TVar dv, a ->
                        (match a with
                         // only a settled component is worth carrying; a
                         // variable names nothing the clone could use
                         | TVar _ -> ()
                         | _ ->
                             let n = nameTy a
                             if n <> "" then dictSet acc (prunedId dv) n)
                    | TCon (dn, da), TCon (an, aa) when dn = an && List.length da = List.length aa ->
                        List.iter2 bind da aa
                    | TTuple ds, TTuple as2 when List.length ds = List.length as2 -> List.iter2 bind ds as2
                    | TFun (d1, d2), TFun (a1, a2) -> bind d1 a1; bind d2 a2
                    | TApp (dh, da), TApp (ah, aa) when List.length da = List.length aa ->
                        bind dh ah; List.iter2 bind da aa
                    | _ -> ()
                (match dictTryFind classes.Classes c.Class, dictTryFind defSchemes k.MOffset with
                 | Some cd, Some isch when k.MPath = path ->
                     (match cd.Members |> List.tryFind (fun (mn, _) -> mn = memberName) with
                      | Some (_, msch) ->
                          // the class member's shape, with the use's own types
                          // put where the class names its parameters and its
                          // projection
                          let sb = dictNew<int, Type> ()
                          List.iteri
                            (fun i (pv : Var) ->
                                match List.tryItem i c.Args with
                                | Some a -> dictSet sb pv.Id a
                                | None -> ())
                            cd.Params
                          for con in msch.Constraints do
                              if con.Class = c.Class then
                                  for n, t in con.Assoc do
                                      match prune t, c.Assoc |> List.tryFind (fun (an, _) -> an = n) with
                                      | TVar tv, Some (_, actual) -> dictSet sb tv.Id actual
                                      | _ -> ()
                          bind isch.Body (Classes.substInst sb msch.Body)
                      | None -> ())
                 | _ -> ())
                dictPairs acc
                |> List.sortBy fst
                |> List.map (fun (id, n) -> "#" + string id + "=" + n)
            // A member that is generic BEYOND the class parameters (mapf's
            // element types) stamps its body per use like any generic
            // function; its quantified ORDER is the free-var encounter
            // order of the class signature with the class parameters
            // replaced by the instance head — so walk that shape, splicing
            // the instance's own variables at class-param positions and
            // the USE's instantiation at member positions.
            let memberInst : string list option =
                if List.isEmpty qfresh then None
                else
                    match dictTryFind classes.Classes c.Class with
                    | Some cd ->
                        (match cd.Members |> List.tryFind (fun (mn, _) -> mn = memberName) with
                         | Some (_, msch) when List.length msch.Quantified = List.length qfresh ->
                             let paramIds = cd.Params |> List.map (fun v -> v.Id)
                             let qIds = msch.Quantified |> List.map (fun v -> v.Id)
                             let seen = dictNew<int, bool> ()
                             let out = vecNew<string> ()
                             let mutable bad = false
                             let rec go (t : Type) : unit =
                                 match prune t with
                                 | TVar v ->
                                     if not (dictTryFind seen v.Id).IsSome then
                                         dictSet seen v.Id true
                                         (match List.tryFindIndex (fun i -> i = v.Id) paramIds with
                                          | Some k ->
                                              // splice the instance head's own vars
                                              (match List.tryItem k inst.Head with
                                               | Some headArg ->
                                                   for hv in freeVars headArg do
                                                       if not (dictTryFind seen hv.Id).IsSome then
                                                           dictSet seen hv.Id true
                                                           (match dictTryFind sub hv.Id with
                                                            | Some ht -> vecAdd out (nameTy ht)
                                                            | None -> bad <- true)
                                               | None -> bad <- true)
                                          | None ->
                                              match List.tryFindIndex (fun i -> i = v.Id) qIds with
                                              | Some qi -> vecAdd out (nameTy (List.item qi qfresh))
                                              | None -> bad <- true)
                                 | TCon (_, xs) -> List.iter go xs
                                 | TFun (a2, b2) -> go a2; go b2
                                 | TTuple ts -> List.iter go ts
                                 | TApp (h, xs) -> go h; List.iter go xs
                             go msch.Body
                             if bad || vecLen out = 0 then None else Some (vecToList out)
                         | _ -> None)
                    | None -> None
            let attach (k : Classes.InstMember) =
                { k with Classes.MInst =
                            ((match memberInst with Some xs -> xs | None -> instArgs) @ extraArgs k) }
            match inst.Members |> List.tryPick (fun (m, k) -> if m = memberName then Some k else None) with
            | Some k -> Some (attach k)
            | None when byName ->
                (match dictTryFind classes.Classes c.Class with
                 | Some cd ->
                     (match cd.Members |> List.tryFindIndex (fun (m, _) -> m = memberName) with
                      | Some index -> Some (attach (Classes.wrapperMember inst index memberName))
                      | None -> None)
                 | None -> None)
            | None -> None
        | _ -> None

    /// Resolve one recorded class-member use: existential skolems dispatch
    /// through hidden slots, solved constraints bind the instance member,
    /// and anything still symbolic becomes a stamping marker.
    let resolveClassUse (offset : int) (name : string) (c : Constraint)
                        (byName : bool) (qfresh : Type list) : unit =
        // an EXISTENTIAL dispatch: the constraint's argument is a case
        // skolem — no instance to pick, the member rides a hidden slot
        let skolemHit =
            match c.Args |> List.tryHead |> Option.map prune with
            | Some (TVar v) -> dictTryFind skolemCases v.Id
            | _ -> None
        match skolemHit with
        | Some (po, cls) ->
            (match dictTryFind classes.Classes cls with
             | Some cd ->
                 (match cd.Members |> List.tryFindIndex (fun (mn, _) -> mn = name) with
                  | Some mi -> vecAdd dictUsesRaw (offset, (po, mi))
                  | None -> ())
             | None -> ())
        | None ->
        // A named use whose constraint still CONTAINS a variable never binds
        // its code here, member body or not: it takes the marker below, and
        // the stamp resolves it against the WHOLE program's instances. The
        // solver still discharges such a constraint eagerly in a member
        // body (there is no scheme to carry it, and leaving it pooled lets
        // defaulting eat it) — but that settles the TYPES; which instance's
        // code runs is decided per copy, where a later file's more specific
        // instance is on the table. Committing code here instead is what
        // froze Box<Mine>.Same to the catch-all its own file could see.
        let openArgs =
            byName && c.Args |> List.exists (fun a -> not (List.isEmpty (freeVars a)))
        match (if openArgs then None
               else instanceMember ((dictTryFind eagerSeats offset).IsSome) byName c name qfresh) with
        | Some key -> vecAdd classUsesRaw (offset, key)
        | None ->
            // unresolved because the operand type is still a variable: name
            // the class, the member and the variable, and let stamping
            // finish the job in each specialized copy
            if byName then
                let tn =
                    match c.Args |> List.tryHead |> Option.map prune with
                    | Some (TCon (_, targs) as ct) when not (List.isEmpty targs) -> typeConName ct
                    | Some (TCon (n, _)) -> n
                    | Some (TVar v) ->
                        vecAdd classPendingTypes (offset, c.Class, TVar v)
                        "#" + string v.Id
                    // an APPLIED variable (`Shows<'f<int>>`) names itself
                    // `#7$<int>`: substName rewrites the `#7` inside it at
                    // the stamp, yielding `list$<int>` — the instantiation
                    // grammar the $class resolver already speaks
                    | Some (TApp (_, _) as at) -> typeConName at
                    | _ -> ""
                // a member generic BEYOND the class parameters needs its
                // element instantiation carried to stamping: entries in the
                // class signature's free-var order, "@k" marking where the
                // eventually-chosen instance's own head arguments splice in
                let elems =
                    if List.isEmpty qfresh then ""
                    else
                        match dictTryFind classes.Classes c.Class with
                        | Some cd ->
                            (match cd.Members |> List.tryFind (fun (mn, _) -> mn = name) with
                             | Some (_, msch) when
                                   List.length msch.Quantified = List.length qfresh
                                   && List.length msch.Quantified > List.length cd.Params ->
                                 let paramIds = cd.Params |> List.map (fun v -> v.Id)
                                 let qIds = msch.Quantified |> List.map (fun v -> v.Id)
                                 let seen = dictNew<int, bool> ()
                                 let out = vecNew<string> ()
                                 let mutable bad = false
                                 let rec go (t : Type) : unit =
                                     match prune t with
                                     | TVar v ->
                                         if not (dictTryFind seen v.Id).IsSome then
                                             dictSet seen v.Id true
                                             (match List.tryFindIndex (fun i -> i = v.Id) paramIds with
                                              | Some k -> vecAdd out ("@" + string k)
                                              | None ->
                                                  match List.tryFindIndex (fun i -> i = v.Id) qIds with
                                                  | Some qi ->
                                                      let e = List.item qi qfresh
                                                      (match prune e with
                                                       | TCon (_, ta) as ct when not (List.isEmpty ta) -> vecAdd out (instConName ct)
                                                       | TCon (n2, _) -> vecAdd out n2
                                                       | TVar tv -> vecAdd out ("#" + string tv.Id)
                                                       | TTuple _ -> vecAdd out (instConName e)
                                                       | TFun _ -> vecAdd out "$ref"
                                                       | _ -> bad <- true)
                                                  | None -> bad <- true)
                                     | TCon (_, xs) -> List.iter go xs
                                     | TFun (a2, b2) -> go a2; go b2
                                     | TTuple ts -> List.iter go ts
                                     | TApp (h, xs) -> go h; List.iter go xs
                                 go msch.Body
                                 if bad then "" else String.concat "," (vecToList out)
                             | _ -> "")
                        | None -> ""
                if tn <> "" then
                    let marker =
                        if elems = "" then c.Class + ":" + name + ":" + tn
                        else c.Class + ":" + name + ":" + tn + ":" + elems
                    vecAdd classPendingRaw (offset, marker)

    /// The head of `class C<'a,'b>` / `instance C<int,int>`: the class name
    /// and its arguments, typed in `vars`.
    /// declared kinds of a class's parameters: `'f<_>` is 1, a plain
    /// parameter is 0. Shape only — nested constructor shapes count as
    /// their arity.
    let classParamKinds (n : GreenNode) : int list =
        match nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
        | Some hd when hd.NodeKind = AppType ->
            nodesOf hd |> List.tail |> List.filter (fun m -> isTypeKind m.NodeKind)
            |> List.map (fun a ->
                if a.NodeKind = AppType then
                    (nodesOf a |> List.tail |> List.filter (fun m -> isTypeKind m.NodeKind)
                     |> List.length)
                else 0)
        | _ -> []

    /// an UNAPPLIED alias as a constructor argument eta-reduces:
    /// `Functor<option>` with `type option<'a> = Option<'a>` names the
    /// constructor Option — the head must carry the REAL constructor or
    /// no inferred Option<'x> ever matches the instance.
    let etaReduceCon (t : Type) : Type =
        match prune t with
        | TCon (an, []) ->
            (match dictTryFind aliases an with
             | Some (aps, body) when not (List.isEmpty aps) ->
                 (match prune body with
                  | TCon (bn, bargs) when
                        List.length bargs = List.length aps
                        && List.forall2
                               (fun (b : Type) (pv : Var) ->
                                   match prune b with
                                   | TVar v2 -> v2.Id = pv.Id
                                   | _ -> false) bargs aps ->
                      TCon (bn, [])
                  | _ -> t)
             | _ -> t)
        | _ -> t

    let classHead (vars : Dict<string, Type>) (n : GreenNode) : (string * Type list) option =
        match nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
        | Some hd when hd.NodeKind = AppType ->
            (match nodesOf hd with
             | h :: _ ->
                 let name =
                     tokensOf h |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
                     |> Option.map (fun t -> t.Text)
                 let args =
                     nodesOf hd |> List.tail |> List.filter (fun m -> isTypeKind m.NodeKind)
                     |> List.map (typeFromNode vars >> etaReduceCon)
                 name |> Option.map (fun nm -> nm, args)
             | [] -> None)
        | Some hd ->
            tokensOf hd |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
            |> Option.map (fun t -> t.Text, [])
        | None -> None

    /// `when C<'a> with Result = 'a` (and the `= 'a` shorthand, which names
    /// the class' only associated type).
    /// F#'s own constraint spellings, as the classes that mean the same
    /// thing. `equality` and the rest are not omissions: structural `=` is
    /// builtin, so an equality constraint asks for nothing, and `struct` /
    /// `not struct` / `null` / `new` say things about a CLR representation
    /// that has no counterpart here.
    let fsharpConstraintClass (name : string) : string option =
        match name with
        | "comparison" -> Some "Ordered"
        | "unmanaged" -> Some "Unmanaged"
        | _ -> None

    /// `when 'a : comparison` — F#'s INLINE form, which spells the same
    /// thing as `when Ordered<'a>` and reads through the same function.
    let fsharpInlineConstraint (vars : Dict<string, Type>) (n : GreenNode) : Constraint option =
        let idents = tokensOf n |> List.filter (fun t -> t.Kind = Ident)
        let hasColon = tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = ":")
        if not hasColon then None
        else
            match idents |> List.tryLast with
            | Some last ->
                (match fsharpConstraintClass last.Text with
                 | Some cls ->
                     // the constrained variable, read from the TOKENS: the
                     // inline form is absorbed verbatim (that is what keeps
                     // the parse lossless), so there is no type node to read
                     let rec varAfterTick (ts : Token list) =
                         match ts with
                         | a :: b :: rest ->
                             if a.Kind = Operator && a.Text = "'" && b.Kind = Ident then Some b.Text
                             else varAfterTick (b :: rest)
                         | _ -> None
                     (match varAfterTick (tokensOf n) |> Option.bind (dictTryFind vars) with
                      | Some argTy -> Some { Class = cls; Args = [ argTy ]; Assoc = [] }
                      | None ->
                          match n.Children |> List.tryPick (fun c ->
                                    match c with
                                    | GNode ty when isTypeKind ty.NodeKind -> Some (typeFromNode vars ty)
                                    | _ -> None) with
                          | Some argTy -> Some { Class = cls; Args = [ argTy ]; Assoc = [] }
                          | None -> None)
                 | None -> None)
            | None -> None

    let constraintOf (vars : Dict<string, Type>) (n : GreenNode) : Constraint option =
        // `when 'B :> IFace` is not a class constraint, but the BOUND is
        // what resolves member access on 'B — recorded as a side effect,
        // since every when-clause reader comes through here
        (let rec scanBound (ts : Token list) =
            match ts with
            | a :: b :: c :: rest when
                    a.Kind = Operator && a.Text = "'" && b.Kind = Ident
                    && c.Kind = Operator && c.Text = ":>" ->
                let rec ifaceOf (ts2 : Token list) (last : Token option) =
                    match ts2 with
                    | t :: more when t.Kind = Ident -> ifaceOf more (Some t)
                    | t :: more when t.Kind = Operator && t.Text = "." -> ifaceOf more last
                    | _ -> last
                (match ifaceOf rest None, dictTryFind vars b.Text with
                 | Some it, Some tv ->
                     (match prune tv with
                      | TVar v -> dictSet subtypeBounds v.Id it.Text
                      | _ -> ())
                 | _ -> ())
                scanBound rest
            | _ :: rest -> scanBound rest
            | [] -> ()
         scanBound (tokensOf n))
        match fsharpInlineConstraint vars n with
        | Some c -> Some c
        | None ->
        classHead vars n
        |> Option.map (fun (cls, args) ->
            // remember the written name for end-of-file validation —
            // except subtype bounds (`when 'B :> IFace`), whose "head"
            // is not a class use
            (if not (tokensOf n |> List.exists (fun tk -> tk.Kind = Operator && tk.Text = ":>")) then
                match tokensOf n |> List.tryHead with
                | Some t -> vecAdd writtenConNames (t.Offset, cls)
                | None -> ())
            let assocName =
                    match tokensOf n |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                    | Some t when tokensOf n |> List.exists (fun t2 -> t2.Kind = Keyword && t2.Text = "with") -> Some t.Text
                    | _ ->
                        match dictTryFind classes.Classes cls with
                        | Some cd -> (match cd.Assoc with [ only ] -> Some only | _ -> None)
                        | None -> None
            let rhs =
                    // the type after `=`, if any
                    let rec afterEq (cs : Green list) =
                        match cs with
                        | GToken t :: GNode ty :: _ when t.Kind = Operator && t.Text = "=" && isTypeKind ty.NodeKind ->
                            Some (typeFromNode vars ty)
                        | _ :: rest -> afterEq rest
                        | [] -> None
                    afterEq n.Children
            let assoc =
                match assocName, rhs with
                | Some a, Some r -> [ a, r ]
                | _ -> []
            { Class = cls; Args = args; Assoc = assoc })

    let memberNameOf (m : GreenNode) : Token option =
        // `member 'v.ScaledBy` / `member v.ScaledBy` name themselves AFTER
        // the dot; the leading ident is the receiver
        let toks = tokensOf m
        let rec afterDot (ts : Token list) =
            match ts with
            | d :: rest when d.Kind = Operator && d.Text = "." ->
                rest |> List.tryFind (fun t -> t.Kind = Ident)
            | _ :: rest -> afterDot rest
            | [] -> None
        match afterDot toks with
        | Some t -> Some t
        | None -> toks |> List.tryFind (fun t -> t.Kind = Ident)

    /// the class parameter a `member 'v.Name` anchors on, when this decl
    /// is the tyvar-receiver form
    let memberAnchorOf (m : GreenNode) : string option =
        let toks = tokensOf m
        let rec go (ts : Token list) =
            match ts with
            | q :: v :: d :: _ when
                  q.Kind = Operator && q.Text = "'" && v.Kind = Ident
                  && d.Kind = Operator && d.Text = "." -> Some v.Text
            | _ :: rest -> go rest
            | [] -> None
        go toks

    let isAssocDecl (m : GreenNode) : bool =
        tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "type")

    let hasBody (m : GreenNode) : bool =
        m.Children |> List.exists (fun c -> match c with GNode b -> isExprish b.NodeKind | _ -> false)

    /// Replace a bare `Result` (an associated-type name) with the variable
    /// standing for it. Associated types never enter `Type` as a projection;
    /// they are variables tied down by the member's own constraint.
    let bindAssoc (assocVars : Dict<string, Type>) (t : Type) : Type =
        let rec go (t : Type) : Type =
            match prune t with
            | TCon (n, []) ->
                (match dictTryFind assocVars n with Some v -> v | None -> TCon (n, []))
            | TCon (n, args) -> TCon (n, List.map go args)
            | TFun (a, b) -> TFun (go a, go b)
            | TTuple ts -> TTuple (List.map go ts)
            | other -> other
        go t

    let literalType (t : Token) : Type =
        match t.Kind with
        | IntLit ->
            // integer literal suffixes, F#'s: 5y sbyte, 5uy byte, 5s int16,
            // 5us uint16, 5u/5ul uint32, 5L int64, 5UL uint64. The longer
            // ones are tested FIRST — `5UL` ends with `L` too.
            if t.Text.EndsWith "UL" || t.Text.EndsWith "uL"
               || t.Text.EndsWith "Ul" || t.Text.EndsWith "uLL" then TCon ("uint64", [])
            elif t.Text.EndsWith "L" then TCon ("int64", [])
            elif t.Text.EndsWith "uy" || t.Text.EndsWith "UY" then TCon ("byte", [])
            elif t.Text.EndsWith "y" || t.Text.EndsWith "Y" then TCon ("sbyte", [])
            elif t.Text.EndsWith "us" || t.Text.EndsWith "US" then TCon ("uint16", [])
            elif t.Text.EndsWith "s" || t.Text.EndsWith "S" then TCon ("int16", [])
            elif t.Text.EndsWith "u" || t.Text.EndsWith "U" then tUInt
            else tInt
        | FloatLit ->
            // `1.5h` is a half — F# has no such literal, so the spelling is
            // ours; `f` keeps its F# meaning
            if t.Text.EndsWith "h" || t.Text.EndsWith "H" then TCon ("float16", [])
            elif t.Text.EndsWith "f" || t.Text.EndsWith "F" then TCon ("float32", [])
            // `1.5m` is a DECIMAL in F#: 128-bit, base ten, exact for the
            // values money is written in. There is no such type here, and
            // reading the suffix as a float made `0.1m + 0.2m` answer
            // 0.30000000000000004 — silently, which is the one outcome a
            // compiler must never ship. Rejected instead; the type name
            // `decimal` was never declared, so this is the only way in.
            elif t.Text.EndsWith "m" || t.Text.EndsWith "M" then
                vecAdd diags
                    (t.Offset,
                     "decimal is not supported: the 'm' suffix would be computed as a binary float, so `0.1m + 0.2m` would not be 0.3. Drop the suffix if binary precision is acceptable")
                tFloat
            else tFloat
        | StringLit -> tString
        | CharLit -> tChar
        | Keyword when t.Text = "true" || t.Text = "false" -> tBool
        | Keyword when t.Text = "null" ->
            let v = st.Fresh ()
            vecAdd nullSites (t.Offset, v)
            v
        | _ -> st.Fresh ()

    // ---- patterns ---------------------------------------------------------

    /// Type of a pattern; assigns fresh monomorphic schemes to the names the
    /// pattern binds (identified as definitions by the resolver). `pvars`
    /// scopes type variables of ascriptions to the enclosing binding, so
    /// `(v : Vec<'a>) (x : 'a)` share one 'a.
    let rec patType (pvars : Dict<string, Type>) (n : GreenNode) : Type =
        match n.NodeKind with
        | WildcardPat -> st.Fresh ()
        | LiteralPat ->
            (match tokensOf n |> List.tryLast with
             | Some t -> literalType t
             | None -> st.Fresh ())
        | IdentPat ->
            // A QUALIFIED case pattern (`Classes.Improve inst`) names its
            // case in the LAST identifier — the leading spine is a module.
            // Taking the first typed the pattern off the MODULE name, so the
            // constructor was never instantiated and the payload binder
            // stayed unknown, along with everything read out of it.
            let identToks = tokensOf n |> List.filter (fun t -> t.Kind = Ident)
            let headTok =
                if tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = ".") then
                    List.tryLast identToks
                else List.tryHead identToks
            (match headTok with
             | Some t ->
                 match dictTryFind defsAt t.Offset with
                 | Some _ ->
                     // a binding introduced here. In a match clause the NAME
                     // keys the type, so every or-alternative rebinding it
                     // gets the same variable — see `inClausePat`.
                     let ty =
                         if inClausePat then
                             match dictTryFind pvars ("$bind:" + t.Text) with
                             | Some prior -> prior
                             | None ->
                                 let v = st.Fresh ()
                                 dictSet pvars ("$bind:" + t.Text) v
                                 v
                         else st.Fresh ()
                     setScheme t.Offset (mono ty)
                     recordDef t ty
                     ty
                 | None ->
                     // a constructor use
                     (match dictTryFind useDefs t.Offset with
                      | Some d ->
                          (match schemeOfDef d with
                           | Some sc ->
                               let t2, fresh, cs =
                                   if d.Path = path then instantiateTracked sc
                                   else instantiateImported sc
                               // existential case pattern: the constraint
                               // becomes a GIVEN for the clause body, its
                               // fresh args are the case's skolems
                               (match dictTryFind existCtor (d.Path, d.Offset) with
                                | Some cn ->
                                    for c in cs do
                                        vecAdd patGivens (t.Offset, cn, c)
                                | None -> ())
                               // a subtype-bounded case var: the branch's
                               // skolem dispatches through the interface
                               // the bound is applied AFTER the whole
                               // pattern unifies — union-by-level may
                               // re-point the var, and the bound must land
                               // on the final representative
                               (match dictTryFind existSubCtor (d.Path, d.Offset) with
                                | Some entries ->
                                    for qi, ifc in entries do
                                        (match List.tryItem qi fresh with
                                         | Some ft -> vecAdd patSubs (t.Offset, ft, ifc)
                                         | None -> ())
                                | None -> ())
                               t2
                           | None ->
                               match instantiateFor d with
                               | Some (t2, _) -> t2
                               | None -> st.Fresh ())
                      | None ->
                          // an UNRESOLVED case head: remembered exactly like
                          // an unbound expression ident, so the resolver's
                          // unknown-case candidate can become an error (the
                          // FreshIdents cross-check in Workspace)
                          vecAdd freshIdentsRaw t.Offset
                          st.Fresh ())
             | None -> st.Fresh ())
        | AppPat ->
            (match nodesOf n with
             | head :: args ->
                 let want = patExpect
                 patExpect <- None
                 let ctorTy = patType pvars head
                 // Tie the case's RESULT to what this pattern must be FIRST:
                 // that is what makes the payload's type known, and the
                 // payload pattern is about to be typed against it.
                 (match want, prune ctorTy with
                  | Some w, TFun (_, res) -> unify res w |> ignore
                  | _ -> ())
                 let payloadWant =
                     match prune ctorTy with
                     | TFun (dom, _) -> Some dom
                     | _ -> None
                 let argTys =
                     args
                     |> List.filter (fun m -> isPatKind m.NodeKind)
                     |> List.map (fun m ->
                         patExpect <- payloadWant
                         let t = patType pvars m
                         patExpect <- None
                         t)
                 (match argTys with
                  | [] -> ctorTy
                  | [ argTy ] ->
                      let res = st.Fresh ()
                      (match tokensOf head |> List.tryHead with
                       | Some t -> unifyAt t.Offset ctorTy (TFun (argTy, res))
                       | None -> unify ctorTy (TFun (argTy, res)) |> ignore)
                      res
                  | _ -> st.Fresh ())
             | [] -> st.Fresh ())
        | TypeTestPat ->
            // `:? T` narrows to T; the scrutinee itself stays a supertype.
            // The resolved target is recorded in the owner channel: written
            // against a GENERIC parameter the name alone is meaningless, and
            // lowering needs the symbolic form stamping can substitute.
            (match nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
             | Some tn ->
                 let ty = typeFromNode pvars tn
                 (match Green.firstTokenWhere (fun _ -> true) (GNode tn) with
                  | Some t -> vecAdd pendingOwners (t.Offset, ty)
                  | None -> ())
                 ty
             | None -> st.Fresh ())
        | TuplePat ->
            let want = patExpect
            patExpect <- None
            let elems = nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind)
            let asStruct =
                match want with
                | Some w ->
                    (match prune w with
                     | TCon (sn, args) when
                            sn.StartsWith "StructTuple" && List.length args = List.length elems ->
                         Some (sn, args)
                     | _ -> None)
                | None -> None
            (match asStruct with
             | Some (sn, args) ->
                 // A struct tuple destructured by a plain comma pattern.
                 // Marked at the pattern's offset, because lowering reads
                 // the node KIND and this node lies about it.
                 let tys = elems |> List.map (patType pvars)
                 List.iter2 (fun t a -> unify t a |> ignore) tys args
                 // recorded in the OWNER channel, which is where lowering
                 // already looks for a struct pattern's instantiated name
                 (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                  | Some t -> vecAdd pendingOwners (t.Offset, TCon (sn, args))
                  | None -> ())
                 TCon (sn, args)
             | None ->
                 // a tuple matched against a TUPLE passes each element's
                 // expected type down: `| ValueSome(_, l), ValueNone ->`
                 // needs the left element to know its payload is a struct
                 let elemWant =
                     match want with
                     | Some w ->
                         (match prune w with
                          | TTuple ts when List.length ts = List.length elems -> ts
                          | _ -> [])
                     | None -> []
                 if List.isEmpty elemWant then
                     TTuple (elems |> List.map (patType pvars))
                 else
                     TTuple (List.map2
                                 (fun (e : GreenNode) (w : Type) ->
                                     patExpect <- Some w
                                     let t = patType pvars e
                                     patExpect <- None
                                     t)
                                 elems elemWant))
        | StructTuplePat ->
            // the same generic struct the `struct(a, b)` expression builds
            let rec unwrap (m : GreenNode) =
                if m.NodeKind = ParenPat || m.NodeKind = TuplePat then
                    nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind) |> List.collect unwrap
                else [ m ]
            let ps =
                nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) |> List.collect unwrap
            let ty = TCon ("StructTuple" + string ps.Length, ps |> List.map (patType pvars))
            // the element types are fixed by the right-hand side, so the
            // instantiated name is only known after solving
            (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
             | Some t -> vecAdd pendingRecords (t.Offset, ty)
             | None -> ())
            ty
        | ConsPat ->
            (match nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) with
             | [ h; t ] ->
                 let hd = patType pvars h
                 let tl = patType pvars t
                 (match tokensOf n |> List.tryHead with
                  | Some tok -> unifyAt tok.Offset tl (tList hd)
                  | None -> unify tl (tList hd) |> ignore)
                 tl
             | items -> (items |> List.iter (patType pvars >> ignore)); st.Fresh ())
        | ListPat ->
            let elem = st.Fresh ()
            for m in nodesOf n do
                if isPatKind m.NodeKind then unify (patType pvars m) elem |> ignore
            tList elem
        | AndPat ->
            // both sides describe the SAME value
            (match nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) with
             | [ a; b ] ->
                 let ta = patType pvars a
                 unify (patType pvars b) ta |> ignore
                 ta
             | [ one ] -> patType pvars one
             | _ -> st.Fresh ())
        | ArrayPat ->
            let elem = st.Fresh ()
            for m in nodesOf n do
                if isPatKind m.NodeKind then unify (patType pvars m) elem |> ignore
            // the element KIND, keyed by the pattern's own offset: lowering
            // reads it back to spell the element loads, the way an index
            // expression does
            (match tokensOf n |> List.tryHead with
             | Some t -> vecAdd arrKindsRaw (t.Offset, TCon ("array", [ elem ]))
             | None -> ())
            TCon ("array", [ elem ])
        | RecordPat ->
            // `{ F1 = p1; F2 = p2 }`: resolve the record from the written
            // labels (a PATTERN may name a SUBSET of the fields), type each
            // sub-pattern at its field's declared type, and remember the
            // owner at the brace token for lowering's field reads.
            let kids = nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind)
            let rec pairs (ks : GreenNode list) : (GreenNode * GreenNode) list =
                match ks with
                | nm :: sub :: rest -> (nm, sub) :: pairs rest
                | _ -> []
            let fps = pairs kids
            let fieldNames =
                fps |> List.choose (fun (nm, _) -> tokensOf nm |> List.tryHead |> Option.map (fun t -> t.Text))
            let owner =
                match fieldNames with
                | first :: _ ->
                    fieldsLabelled first
                    |> List.choose (fun (k, fi) ->
                        if k = fi.TypeName + "." + first && not (k.Contains "$") && fi.DefKey.IsNone && not fi.IsStatic
                        then Some fi else None)
                    |> List.filter (fun fi -> fieldNames |> List.forall (fun m -> (dictTryFind fields (fi.TypeName + "." + m)).IsSome))
                    |> List.tryLast
                | [] -> None
            (match owner with
             | Some info ->
                 let subst = dictNew<int, Type> ()
                 for pv in info.Params do dictSet subst pv.Id (st.Fresh ())
                 let recTy = TCon (info.TypeName, info.Params |> List.map (fun pv -> substVars subst (TVar pv)))
                 (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                  | Some t -> vecAdd fieldOwnersRaw (t.Offset, info.TypeName)
                  | None -> ())
                 for nm, sub in fps do
                     (match tokensOf nm |> List.tryHead with
                      | Some t0 ->
                          (match dictTryFind fields (info.TypeName + "." + t0.Text) with
                           | Some fi -> unifyAt t0.Offset (patType pvars sub) (substVars subst fi.FieldType)
                           | None -> patType pvars sub |> ignore)
                      | None -> ())
                 recTy
             | None ->
                 // no record covers ALL the labels: if one knows at least
                 // one of them, the stray label deserves a name — silence
                 // bound nothing and the arm matched on garbage
                 (let byScrut, nearest =
                     // the SCRUTINEE names the record when the labels
                     // cannot: `match (r : R) with { zz = x }` should say
                     // R has no zz, not stay quiet
                     match patExpect |> Option.map prune with
                     | Some (TCon (sn, _)) when (dictTryFind recordsReg sn).IsSome -> true, Some sn
                     | _ ->
                         false,
                         fieldNames
                         |> List.tryPick (fun m ->
                             fieldsLabelled m
                             |> List.tryPick (fun (k, fi) ->
                                 if k = fi.TypeName + "." + m && not (k.Contains "$")
                                    && fi.DefKey.IsNone && not fi.IsStatic
                                 then Some fi.TypeName else None))
                  match nearest with
                  | Some tn ->
                      // a scrutinee-named record is CERTAIN; a bare-name
                      // guess must cover MOST of the labels before a stray
                      // one errors — matching one label of a cross-file
                      // record (bare single-file inference) stays quiet
                      let hits = fieldNames |> List.filter (fun m -> (dictTryFind fields (tn + "." + m)).IsSome) |> List.length
                      if byScrut || hits >= List.length fieldNames - hits then
                          for nm, _ in fps do
                              (match tokensOf nm |> List.tryHead with
                               | Some t0 when not ((dictTryFind fields (tn + "." + t0.Text)).IsSome) ->
                                   vecAdd diags (t0.Offset, "the record " + tn + " has no field '" + t0.Text + "'")
                               | _ -> ())
                  | None -> ())
                 for _, sub in fps do patType pvars sub |> ignore
                 st.Fresh ())
        | AsPat ->
            // `pat as name` — the name gets the pattern's type
            (match nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) with
             | [ inner; name ] ->
                 let t = patType pvars inner
                 unify (patType pvars name) t |> ignore
                 t
             | [ inner ] -> patType pvars inner
             | _ -> st.Fresh ())
        | ParenPat ->
            // sequence of patterns, each optionally ascribed, comma-separated
            let want = patExpect
            patExpect <- None
            let items = vecNew<Type> ()
            let kids = n.Children
            // a tuple matched against a TUPLE passes each element's expected
            // type down: `| ValueSome(_, l), ValueNone ->` needs the left
            // element to know its payload is a struct tuple
            let elemWant =
                match want with
                | Some w ->
                    (match prune w with
                     | TTuple ts -> ts
                     | _ -> [])
                | None -> []
            let mutable elemIx = 0
            // `?retries : int` declares an `int option`. The `?` is its own
            // token in the tree, so it is seen just before the pattern it
            // belongs to.
            let mutable optNext = false
            let rec walk (ks : Green list) =
                match ks with
                | GToken q :: rest when q.Kind = Operator && q.Text = "?" ->
                    optNext <- true
                    walk rest
                | GNode p :: rest when isPatKind p.NodeKind ->
                    let isOpt = optNext
                    optNext <- false
                    (if elemIx < List.length elemWant then
                        patExpect <- Some (List.item elemIx elemWant))
                    elemIx <- elemIx + 1
                    let ty = patType pvars p
                    patExpect <- None
                    (match rest with
                     | GToken c :: GNode a :: rest2 when c.Text = ":" && isTypeKind a.NodeKind ->
                         // `(location : byref<int>)` — the DECLARATION is
                         // what makes a read dereference, not the type: a
                         // `ref` cell is the same representation and must be
                         // read as itself
                         (match Green.firstTokenWhere (fun x -> x.Kind = Ident) (GNode a) with
                          | Some ht when ht.Text = "byref" || ht.Text = "outref" ->
                              (match Green.firstTokenWhere (fun x -> x.Kind = Ident) (GNode p) with
                               | Some bt -> dictSet byrefParams bt.Offset true
                               | None -> ())
                          | _ -> ())
                         let declared = typeFromNode pvars a
                         unify ty (if isOpt then TCon ("Option", [ declared ]) else declared) |> ignore
                         vecAdd items ty
                         walk rest2
                     | GToken b :: _ when b.Kind = Operator && b.Text = "|" ->
                         // or-alternatives: all unify, one item
                         let rec ors (ks2 : Green list) =
                             match ks2 with
                             | GToken b2 :: GNode alt :: rest3 when b2.Kind = Operator && b2.Text = "|" && isPatKind alt.NodeKind ->
                                 unify (patType pvars alt) ty |> ignore
                                 ors rest3
                             | _ -> ks2
                         let rest2 = ors rest
                         vecAdd items ty
                         walk rest2
                     | _ ->
                         vecAdd items ty
                         walk rest)
                | _ :: rest -> walk rest
                | [] -> ()
            walk kids
            match vecToList items with
            | [] -> tUnit
            | [ one ] -> one
            | many ->
                // A comma pattern says nothing about which KIND of tuple it
                // takes apart, and F# reads that from what it is matched
                // against: `ValueSome (a, b)` over a struct-tuple payload is
                // allowed, the same pattern in a `let` is not. Marked at the
                // pattern's offset in the owner channel, which is where
                // lowering already looks for a struct pattern's name.
                match want with
                | Some w ->
                    (match prune w with
                     | TCon (sn, args) when
                            sn.StartsWith "StructTuple" && List.length args = List.length many ->
                         List.iter2 (fun t a -> unify t a |> ignore) many args
                         (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                          | Some t -> vecAdd pendingOwners (t.Offset, TCon (sn, args))
                          | None -> ())
                         TCon (sn, args)
                     | _ -> TTuple many)
                | None -> TTuple many
        | _ -> st.Fresh ()

    // ---- expressions ------------------------------------------------------

    let opClass (text : string) : string =
        if text = "&&" || text = "||" then "logic"
        elif text = "::" then "cons"
        elif text = "|>" then "pipe"
        elif text = ".." then "range"
        elif text = "||>" then "pipe2"
        elif text = "|||>" then "pipe3"
        elif text = "<|" then "pipeBack"
        elif text = ">>" then "compose"
        elif text = "<<" then "composeBack"
        elif text = "=" || text = "<>" || text = "<" || text = ">" || text = "<=" || text = ">=" then "cmp"
        elif text = "+" || text = "-" || text = "*" || text = "/" || text = "%" || text = "**" then "arith"
        elif text = "&&&" || text = "|||" || text = "^^^" || text = "<<<" || text = ">>>" then "bits"
        elif text = "@" then "append"
        elif text = "<-" || text = ":=" then "assign"
        else "unknown"

    let rec exprType (g : Green) : Type =
        let t = exprTypeOf g
        // remember what every node came out as; pruning happens at the end,
        // once unification has settled
        // first and last real token, found from each end: listing every
        // token of the subtree here walked it once per level of nesting
        (match g with
         | GNode _ ->
             let real (tk : Token) = tk.Kind <> Eof
             (match Green.firstTokenWhere real g, Green.lastTokenWhere real g with
              | Some first, Some last ->
                  vecAdd exprTypesRaw (first.Offset, last.Offset + last.Text.Length, t)
              | _ -> ())
         | GToken _ -> ())
        t

    and exprTypeOf (g : Green) : Type =
        // Consumed HERE, once, by whichever node is about to be typed. An
        // expectation left standing leaks into a NESTED expression — it
        // reached a constructor inside `ValueSome struct(v, HashMap(...))`
        // and tied its result to the tuple. Only the nodes that deliberately
        // pass it on set it again.
        let expected = exprExpect
        exprExpect <- None
        ignore expected
        match g with
        | GToken _ -> st.Fresh ()
        | GNode n ->
            match n.NodeKind with
            | LiteralExpr ->
                (match tokensOf n |> List.tryHead with
                 | Some t -> literalType t
                 | None -> st.Fresh ())
            | IdentExpr when
                    tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "base") ->
                (match currentBase with
                 | Some t -> t
                 | None -> st.Fresh ())
            | IdentExpr ->
                (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                 | Some t when (tokensOf n |> List.head).Kind = Ident && (overloadedStaticOwner t).IsSome ->
                     let tn = (overloadedStaticOwner t).Value
                     let result = st.Fresh ()
                     dictSet staticAccessOk t.Offset true
                     if not (tryResolveDot false t.Offset (TCon (tn, [])) result t.Text) then
                         vecAdd pendingDots (t.Offset, TCon (tn, []), result, t.Text)
                         dictSet bareStaticParked t.Offset true
                         bareStaticLive <- bareStaticLive + 1
                     result
                 | Some t when (tokensOf n |> List.head).Kind = Ident ->
                     (match dictTryFind useDefs t.Offset with
                      | Some d ->
                          // a use OWES the scheme's context: instantiating it
                          // at int is what turns `Zero` into zero-at-int
                          let owe (qfresh : Type list) (cs : Constraint list) : unit =
                              for c in cs do addWanted t.Offset c
                              (match dictTryFind existSubCtor (d.Path, d.Offset) with
                               | Some entries ->
                                   for qi, ifc in entries do
                                       (match List.tryItem qi qfresh with
                                        | Some ft -> vecAdd pendingSubChecks (t.Offset, ft, ifc)
                                        | None -> ())
                               | None -> ())
                              (match dictTryFind existCtor (d.Path, d.Offset) with
                               | Some cninfo ->
                                   (match cs with
                                    | c0 :: _ ->
                                        // the ELEMENT instantiation: the
                                        // ctor's quantifieds minus the very
                                        // Type nodes the constraint holds
                                        let elems =
                                            qfresh |> List.filter (fun ty ->
                                                not (c0.Args |> List.exists (fun a2 ->
                                                    System.Object.ReferenceEquals (a2, ty))))
                                        vecAdd packSitesRaw (t.Offset, cninfo, c0, elems)
                                    | [] -> ())
                               | None -> ())
                              match memberOwnerOfUse d t.Text with
                              | Some cls ->
                                  (match cs |> List.tryFind (fun c -> c.Class = cls) with
                                   | Some c -> vecAdd pendingClassUses (t.Offset, t.Text, c, true, qfresh)
                                   | None -> ())
                              | None -> ()
                          (match schemeOfDef d with
                           | Some sc when not (List.isEmpty sc.Quantified) && d.Path = path ->
                               let ty, fresh, cs = instantiateTracked sc
                               owe fresh cs
                               vecAdd instRaw (t.Offset, fresh)
                               ty
                           | Some sc when not (List.isEmpty sc.Quantified) ->
                               // another file's generic binding: still a
                               // specialization demand, so record it
                               let ty, fresh, cs = instantiateImported sc
                               owe fresh cs
                               vecAdd instRaw (t.Offset, fresh)
                               ty
                           | _ ->
                               match instantiateFor d with
                               | Some (ty, cs) ->
                                   owe [] cs
                                   // A byref READ means the value. F#
                                   // dereferences it silently and the
                                   // library writes `let mutable initial =
                                   // location`; without this the CELL came
                                   // out, and `f initial` asked `'T` to
                                   // become `ByRefCell<'T>`. Two positions
                                   // want the cell and say so — `&x` and the
                                   // left of an assignment.
                                   (match prune ty with
                                    | TCon ("ByRefCell", [ inner ]) when
                                           not noDeref && (dictTryFind byrefParams d.Offset).IsSome ->
                                        vecAdd fieldOwnersRaw (t.Offset, "$deref")
                                        inner
                                    | _ -> ty)
                               | None -> forwardVarFor d)
                      // `isNull` used as a VALUE (`List.filter isNull`). Like
                      // the conversions below it is emitted at its
                      // APPLICATION, so the bare name needs a function type
                      // here and an eta-expansion in Lower — without both it
                      // reached the backend as itself and trapped.
                      | None when t.Text = "isNull" ->
                          TFun (st.Fresh (), tBool)
                      | None when
                            List.contains (canonTypeName t.Text) [ "int"; "int64"; "uint32"; "uint64"; "int16"; "uint16"; "float"; "float32"; "float16"; "string"; "char"; "byte"; "sbyte"; "nativeint" ] ->
                          // a builtin conversion USED AS A VALUE (`|> int`,
                          // `List.map int`): F#'s result type is FIXED by the
                          // name — without this the piped result stayed a
                          // fresh var and generalized, so downstream code
                          // (the linear print classifier included) saw '?'
                          let src = st.Fresh ()
                          // the SOURCE kind rides the same channel an
                          // application's does, so lowering can eta-expand
                          // this into a real function. Without it the name
                          // reached emission as itself and the stub trapped.
                          vecAdd opKindsRaw (t.Offset, src)
                          // the RESULT is the canonical scalar: `double` and
                          // `float` name one type, and a result spelled
                          // `double` was a nominal type of its own
                          TFun (src, TCon (canonTypeName t.Text, []))
                      | None ->
                          // truly unbound: nothing resolved it, nothing
                          // will — remembered so the resolver's
                          // missing-open candidates can become errors
                          vecAdd freshIdentsRaw t.Offset
                          st.Fresh ())
                 | _ -> st.Fresh ())   // quote-ident type variable
            | AppExpr when
                  (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                   | [ h; _ ] -> (enumHeadTyParams h).IsSome
                   | _ -> false) ->
                // `enum<Colour> 2`: an enum IS its integer, so the value
                // passes through and the WRITTEN type argument names the
                // result. The head is `AppExpr [ enum; TyParams ]`, which no
                // conversion path recognised — the statement lowered to
                // nothing at all.
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ h; x ] ->
                     Types.unify (exprType (GNode x)) (TCon ("int", [])) |> ignore
                     (match enumHeadTyParams h with
                      | Some (tp :: _) -> typeFromNode tyScope tp
                      | _ -> st.Fresh ())
                 | _ -> st.Fresh ())
            | AppExpr when
                  (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                   | [ h; _ ] when h.NodeKind = IdentExpr ->
                       (match tokensOf h |> List.tryHead with
                        | Some t -> t.Text = "fixed" && (dictTryFind useDefs t.Offset).IsNone
                        | None -> false)
                   | _ -> false) ->
                // `fixed x` pins through Pinnable: Pin gives the binding's
                // value, Unpin is parked for the scope's exit paths
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ h; x ] ->
                     let off = (tokensOf h |> List.head).Offset
                     // `fixed &target` — an INTRINSIC: the target must own
                     // its layout (Unmanaged), and the address comes from
                     // pinning the location itself, no Pinnable involved
                     let isAddr =
                         x.NodeKind = PrefixExpr
                         && (tokensOf x |> List.exists (fun t -> t.Kind = Operator && t.Text = "&"))
                     if isAddr then
                         (match nodesOf x |> List.filter (fun m -> isExprish m.NodeKind) with
                          | [ tgt ] ->
                              let tt = exprType (GNode tgt)
                              addWanted off { Class = "Unmanaged"; Args = [ tt ]; Assoc = [] }
                          | _ -> ())
                         TCon ("nativeint", [])
                     else
                     let xt = exprType (GNode x)
                     let pTy = st.Fresh ()
                     if not (tryResolveDot false (85000000 + off) xt pTy "Pin") then
                         vecAdd pendingDots (85000000 + off, xt, pTy, "Pin")
                     let uTy = st.Fresh ()
                     if not (tryResolveDot false (86000000 + off) xt uTy "Unpin") then
                         vecAdd pendingDots (86000000 + off, xt, uTy, "Unpin")
                     pTy
                 | _ -> st.Fresh ())
            | AppExpr ->
                (match nodesOf n with
                 | head :: args ->
                     // a numeric conversion needs the SOURCE type, which the
                     // backend's kind analysis cannot see through a global
                     (match head.NodeKind, args with
                      | IdentExpr, [ onlyArg ] when
                            (match tokensOf head |> List.tryHead with
                             | Some t -> List.contains (canonTypeName t.Text) [ "int"; "int64"; "uint32"; "uint64"; "int16"; "uint16"; "float"; "float32"; "float16"; "string"; "char"; "byte"; "sbyte"; "nativeint" ]
                             | None -> false) ->
                          (match tokensOf head |> List.tryHead with
                           | Some ct ->
                               let aty = exprType (GNode onlyArg)
                               vecAdd opKindsRaw (ct.Offset, aty)
                               // `string x` on a record, union, tuple or list
                               // renders through the Show class' `str` — the
                               // runtime walker cannot know field or case
                               // names and answered "?". An UNSATISFIED Show
                               // is not an error (it lands in showUnsolved),
                               // so demanding it here costs nothing where
                               // there is no instance; the export below drops
                               // every primitive, whose `str` IS `string x`
                               // and would recurse into itself.
                               if ct.Text = "string" then
                                   addWanted ct.Offset { Class = "Show"; Args = [ aty ]; Assoc = [] }
                                   vecAdd strHolesRaw (ct.Offset, aty)
                           | None -> ())
                      | _ -> ())
                     (match head.NodeKind, args with
                      | IdentExpr, [ onlyArg ] when
                            (tokensOf head |> List.tryHead |> Option.map (fun t -> t.Text)) = Some "print" ->
                          (match tokensOf head |> List.tryHead with
                           | Some pt -> vecAdd opKindsRaw (pt.Offset, exprType (GNode onlyArg))
                           | None -> ())
                      | _ -> ())
                     // the printf family: the format literal IS the type —
                     // each hole a curried parameter, its resolved kind
                     // recorded at a synthetic offset inside the literal for
                     // the expansion to read. The application may be flat
                     // (`sprintf fmt a b` in one AppExpr), so the remaining
                     // arguments unify here.
                     let formatFamily =
                         match head.NodeKind, args with
                         | IdentExpr, fmtArg :: rest ->
                             (match tokensOf head |> List.tryHead with
                              | Some t when List.contains t.Text [ "sprintf"; "printf"; "printfn"; "failwithf" ]
                                            && (dictTryFind useDefs t.Offset).IsNone ->
                                  (match Green.firstTokenWhere (fun _ -> true) (GNode fmtArg) with
                                   | Some ft when ft.Kind = StringLit ->
                                       let raw = ft.Text.Substring (1, ft.Text.Length - 2)
                                       (match Format.parse raw with
                                        | Ok segs ->
                                            let holeTys =
                                                Format.holes segs
                                                |> List.mapi (fun i (c, _, _, _, _, _) ->
                                                    let ty =
                                                        match c with
                                                        // any integer width, decided by
                                                        // the recorded kind at expansion
                                                        | 'd' | 'i' | 'x' | 'X' | 'o' | 'u' ->
                                                            let v = st.Fresh ()
                                                            vecAdd numHoleSites (ft.Offset + 1 + i, c, v)
                                                            v
                                                        | 's' -> tString
                                                        | 'c' -> tChar
                                                        | 'b' -> tBool
                                                        // a float hole takes EITHER width:
                                                        // F# renders a float32 with `%f`
                                                        // too, and float32 is its own type
                                                        // here, so pinning the hole to
                                                        // `float` rejected it
                                                        | 'f' | 'e' | 'E' | 'g' | 'G' ->
                                                            let v = st.Fresh ()
                                                            vecAdd numHoleSites (ft.Offset + 1 + i, c, v)
                                                            v
                                                        | _ -> st.Fresh ()   // %A and %O take anything
                                                    vecAdd opKindsRaw (ft.Offset + 1 + i, ty)
                                                    // `%A` renders through the Show class, so the
                                                    // hole DEMANDS it — which is what makes a record
                                                    // or union derive one (see deriveShow)
                                                    if c = 'A' then
                                                        addWanted (ft.Offset + 1 + i) { Class = "Show"; Args = [ ty ]; Assoc = [] }
                                                        vecAdd showHolesRaw (ft.Offset + 1 + i, ty)
                                                    ty)
                                            let ret =
                                                match t.Text with
                                                | "sprintf" -> tString
                                                | "failwithf" -> st.Fresh ()
                                                | _ -> tUnit
                                            let restExprs = rest |> List.filter (fun m -> isExprish m.NodeKind)
                                            let restTys = restExprs |> List.map (fun a -> exprType (GNode a))
                                            let applied = List.truncate restTys.Length holeTys
                                            if restTys.Length <= holeTys.Length then
                                                List.iter2 (unifyAt t.Offset) applied restTys
                                            let remaining = List.skip (min restTys.Length holeTys.Length) holeTys
                                            Some (List.foldBack (fun h acc -> TFun (h, acc)) remaining ret)
                                        | Error msg ->
                                            vecAdd diags (ft.Offset, msg)
                                            Some (st.Fresh ()))
                                   | _ ->
                                       vecAdd diags (t.Offset, "a format string must be a literal")
                                       Some (st.Fresh ()))
                              | _ -> None)
                         | _ -> None
                     match formatFamily with
                     | Some t -> t
                     | None ->
                     // `sizeof<'T>` — the compiler KNOWS every layout, so
                     // this is a real constant, resolved per instantiation
                     // at monomorphization. Typed int; the written
                     // argument's INSTANTIATION NAME rides to lowering.
                     let sizeofMark =
                         match head.NodeKind with
                         | IdentExpr when
                               (tokensOf head |> List.tryHead |> Option.map (fun t -> t.Text)) = Some "sizeof"
                               && (tokensOf head |> List.tryHead |> Option.map (fun t -> (dictTryFind useDefs t.Offset).IsNone)) = Some true ->
                             (match tokensOf head |> List.tryHead,
                                    args |> List.tryFind (fun m -> m.NodeKind = TyParams) with
                              | Some ht, Some tp ->
                                  (match nodesOf tp |> List.filter (fun x -> isTypeKind x.NodeKind) with
                                   | [ ta ] ->
                                       let ty = typeFromNode tyScope ta
                                       vecAdd fieldOwnersRaw (ht.Offset, "$sizeof:" + instName ty)
                                       // sizeof is Unmanaged's one member:
                                       // only layout-owning types have one
                                       addWanted ht.Offset { Class = "Unmanaged"; Args = [ ty ]; Assoc = [] }
                                       true
                                   | _ -> false)
                              | _ -> false)
                         | _ -> false
                     // `typeName<'T> ()` — the NAME of a type, which the
                     // witness now carries as an id. Mirrors sizeof: the
                     // written argument's instantiation name rides to
                     // lowering, and monomorphization resolves it per stamp.
                     // Unlike sizeof it constrains nothing — every type has a
                     // name, managed or not.
                     let tynameMark =
                         match head.NodeKind with
                         | IdentExpr when
                               (tokensOf head |> List.tryHead |> Option.map (fun t -> t.Text)) = Some "typeName"
                               && (tokensOf head |> List.tryHead |> Option.map (fun t -> (dictTryFind useDefs t.Offset).IsNone)) = Some true ->
                             (match tokensOf head |> List.tryHead,
                                    args |> List.tryFind (fun m -> m.NodeKind = TyParams) with
                              | Some ht, Some tp ->
                                  (match nodesOf tp |> List.filter (fun x -> isTypeKind x.NodeKind) with
                                   | [ ta ] ->
                                       vecAdd fieldOwnersRaw (ht.Offset, "$typename:" + instName (typeFromNode tyScope ta))
                                       true
                                   | _ -> false)
                              | _ -> false)
                         | _ -> false
                     if tynameMark then TCon ("string", []) else
                     if sizeofMark then tInt else
                     // `nameof x` is the SOURCE NAME, decided here and never
                     // evaluated — the argument is not typed, so `nameof` of
                     // a member or a type does not need a value to exist. A
                     // dotted argument is named by its LAST segment.
                     let nameofMark =
                         match head.NodeKind, args with
                         | IdentExpr, [ onlyArg ] when
                               (tokensOf head |> List.tryHead |> Option.map (fun t -> t.Text)) = Some "nameof"
                               && (tokensOf head |> List.tryHead |> Option.map (fun t -> (dictTryFind useDefs t.Offset).IsNone)) = Some true ->
                             // the name is the LAST segment, and TYPE
                             // ARGUMENTS are not part of it: `typeof<int>`
                             // and `List<int>` are named for the head, not
                             // for the `int` inside. An operator has no Ident
                             // token at all — `nameof (+)` is "+".
                             let nameTokens =
                                 let rec upto (ts : Token list) (acc : Token list) : Token list =
                                     match ts with
                                     | t :: _ when t.Text = "<" -> List.rev acc
                                     | t :: more -> upto more (t :: acc)
                                     | [] -> List.rev acc
                                 upto (Green.tokens (GNode onlyArg)) []
                             let named =
                                 match nameTokens |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                                 | Some t -> Some t
                                 | None ->
                                     nameTokens
                                     |> List.filter (fun t -> t.Kind = Operator && t.Text <> ".")
                                     |> List.tryLast
                             (match tokensOf head |> List.tryHead, named with
                              | Some ht, Some nt ->
                                  // a ``quoted`` identifier keeps its
                                  // delimiters in the token text; the NAME
                                  // is what is between them
                                  let raw = nt.Text
                                  let bare =
                                      if strLen raw > 4 && charAt raw 0 = '`' && charAt raw 1 = '`' then
                                          raw.Substring (2, strLen raw - 4)
                                      else raw
                                  vecAdd fieldOwnersRaw (ht.Offset, "$nameof:" + bare)
                                  true
                              | Some ht, None ->
                                  vecAdd diags (ht.Offset, "nameof needs a name")
                                  true
                              | _ -> false)
                         | _ -> false
                     if nameofMark then tString else
                     // `System.String (chars)` — F#'s way of spelling what
                     // the prelude calls `String.ofArray`. `System` is one of
                     // the roots that reach the backend unresolved, so
                     // without this the call is a GAP.
                     let sysStringMark =
                         match head.NodeKind, args with
                         | DotExpr, [ onlyArg ] when
                               (Green.tokens (GNode head)
                                |> List.filter (fun t -> t.Kind = Ident)
                                |> List.map (fun t -> t.Text)) = [ "System"; "String" ] ->
                             (match Green.tokens (GNode head)
                                    |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                              | Some nt ->
                                  unifyAt nt.Offset (exprType (GNode onlyArg)) (TCon ("array", [ tChar ]))
                                  vecAdd fieldOwnersRaw (nt.Offset, "$sysstring")
                                  true
                              | None -> false)
                         | _ -> false
                     if sysStringMark then tString else
                     // `System.Object.ReferenceEquals (a, b)` and `.Equals`.
                     // LOWERING has always intercepted these, but nothing
                     // TYPED them — `System` never resolves, so the result was
                     // a free variable that defaulted to int. `%b` of it
                     // printed correctly (the value is a 0/1 word either way)
                     // and `string` of it printed "0", which is the shape this
                     // repo calls a silent wrong answer: two spellings of one
                     // thing disagreeing.
                     let sysObjEqMark =
                         match head.NodeKind, args with
                         | DotExpr, [ onlyArg ] when
                               (match Green.tokens (GNode head)
                                      |> List.filter (fun t -> t.Kind = Ident)
                                      |> List.map (fun t -> t.Text) with
                                | [ "System"; "Object"; "ReferenceEquals" ]
                                | [ "System"; "Object"; "Equals" ] -> true
                                | _ -> false) ->
                             exprType (GNode onlyArg) |> ignore
                             true
                         | _ -> false
                     if sysObjEqMark then tBool else
                     // `System.String.Join (sep, xs)` — same story as
                     // `System.String (chars)`: `System` never resolves, so
                     // without this the call has no type at all.
                     let sysJoinMark =
                         match head.NodeKind, args with
                         | DotExpr, [ onlyArg ] when
                               (match Green.tokens (GNode head)
                                      |> List.filter (fun t -> t.Kind = Ident)
                                      |> List.map (fun t -> t.Text) with
                                // ONLY the System-qualified spelling. Bare
                                // `String.Join` already resolves to the
                                // prelude's `module String` function, which
                                // takes a string LIST — grabbing that name
                                // too forced its argument to an array and
                                // turned every list call into an emission
                                // error.
                                | [ "System"; "String"; "Join" ] -> true
                                | _ -> false) ->
                             (match Green.tokens (GNode head)
                                    |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                              | Some nt ->
                                  unifyAt nt.Offset (exprType (GNode onlyArg))
                                          (TTuple [ tString; TCon ("array", [ tString ]) ])
                                  true
                              | None -> false)
                         | _ -> false
                     if sysJoinMark then tString else
                     // numeric conversions are primitives, not functions
                     let conversion =
                         match head.NodeKind, args with
                         | IdentExpr, [ onlyArg ] ->
                             (match tokensOf head |> List.tryHead with
                              | Some t when t.Text = "int64" && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some (TCon ("int64", []))
                              // the ADDRESS integer: pointer-wide, rides the
                              // tagged rail (64-bit tags carry full width; the
                              // 32-bit spill boxes cover the rest)
                              | Some t when t.Text = "nativeint" && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some (TCon ("nativeint", []))
                              | Some t when (t.Text = "int" || t.Text = "uint32")
                                            && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some (if t.Text = "int" then tInt else tUInt)
                              // int16/uint16 are int-shaped like byte: the
                              // conversion produces the NARROW type itself and
                              // the emitter masks/sign-extends to the width.
                              // They used to share the int/uint32 arm above,
                              // so `uint16 x` TYPED as uint32 and no
                              // expression could produce a uint16 value at
                              // all (fpp.base #30, the C3us/C4us blocker).
                              | Some t when (t.Text = "int16" || t.Text = "uint16")
                                            && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some (TCon (t.Text, []))
                              // widening and narrowing between float widths
                              | Some t when List.contains t.Text [ "float"; "float32"; "float16" ]
                                            && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some (TCon (t.Text, []))
                              // uint64 was ABSENT here (a second int64 arm sat
                              // in its place): `uint64 s` typed as a fresh
                              // variable, and a later `int64 b` kind-detected
                              // "" and widened the box POINTER
                              | Some t when t.Text = "uint64" && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some (TCon ("uint64", []))
                              | Some t when t.Text = "string" && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some tString
                              // a char IS its code point, so this only
                              // changes how the value reads
                              | Some t when t.Text = "char" && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some tChar
                              // byte and sbyte are int-shaped like char: the
                              // conversion changes how the value READS, and
                              // the emitter masks to the width
                              | Some t when (t.Text = "byte" || t.Text = "sbyte")
                                            && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some (TCon (t.Text, []))

                              | Some t when t.Text = "isNull" && (dictTryFind useDefs t.Offset).IsNone ->
                                  exprType (GNode onlyArg) |> ignore
                                  Some tBool
                              | _ -> None)
                         | _ -> None
                     match conversion with
                     | Some t -> t
                     | None ->
                     // A type may offer several constructors. Type the
                     // arguments first, then take the one whose parameter
                     // actually accepts them — F#'s overload resolution,
                     // restricted to constructors.
                     let ctorChoice =
                         // the WRITTEN type-argument count, taken from the
                         // outer head before ctorHead narrows to the bare
                         // identifier — `Reader<int, string>(1)` says 2
                         let writtenCount =
                             match nodesOf head |> List.tryFind (fun m -> m.NodeKind = TyParams) with
                             | Some tp ->
                                 Some (nodesOf tp |> List.filter (fun x -> isTypeKind x.NodeKind) |> List.length)
                             | None -> None
                         // the head may carry explicit type arguments:
                         // `HashSet<'K>(comparer, root)`
                         let ctorHead =
                             if head.NodeKind = IdentExpr then Some head
                             // QUALIFIED: `Impl.Node(k, v)` names the type by
                             // its path, and the overload set belongs to the
                             // last segment. Without this the qualified call
                             // never reached selection and took the primary
                             // constructor whatever its arity.
                             elif head.NodeKind = DotExpr then Some head
                             elif head.NodeKind = AppExpr
                                  && (nodesOf head |> List.exists (fun x -> x.NodeKind = TyParams)) then
                                 (match nodesOf head |> List.tryFind (fun x -> x.NodeKind = IdentExpr) with
                                  | Some h -> Some h
                                  | None -> nodesOf head |> List.tryFind (fun x -> x.NodeKind = DotExpr))
                             else None
                         match ctorHead with
                         | None -> None
                         | Some head ->
                             match tokensOf head |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                             | Some ht ->
                                 (match dictTryFind useDefs ht.Offset with
                                  | Some d when d.Kind = Resolve.DefType ->
                                      // an ABBREVIATION constructs the type
                                      // it names: `cval 1` builds a
                                      // ChangeableValue, so the constructor
                                      // set is the TARGET's
                                      let ctorName =
                                          match dictTryFind aliases d.Name with
                                          | Some (_, body) ->
                                              (match prune body with
                                               | TCon (t, _) -> t
                                               | _ -> d.Name)
                                          | None -> d.Name
                                      // the written type arguments pick the
                                      // VARIANT; without them, every variant's
                                      // constructors compete and the argument
                                      // fit decides — the same trial that
                                      // separates ordinary overloads
                                      // constructing what CANNOT be
                                      // constructed: silence here built a
                                      // stub object whose first dispatch
                                      // trapped
                                      (if isAbstractType ctorName then
                                          vecAdd diags (ht.Offset, "cannot instantiate '" + ctorName + "': it is abstract")
                                       elif (dictTryFind ctors ctorName).IsNone
                                            && (dictTryFind ifaces ctorName).IsSome then
                                          vecAdd diags (ht.Offset, "cannot instantiate the interface '" + ctorName + "'"))
                                      let written = writtenCount
                                      let cands =
                                          match written with
                                          | Some k ->
                                              (match dictTryFind ctors (arityName ctorName k) with
                                               | Some cs -> cs
                                               | None -> [])
                                          | None ->
                                              arityVariants ctorName
                                              |> List.collect (fun v ->
                                                  match dictTryFind ctors v with
                                                  | Some cs -> cs
                                                  | None -> [])
                                      // ONE candidate is still the answer
                                      // when the name has variants: the
                                      // ordinary path resolves the name to
                                      // its LAST declaration, which may be
                                      // the wrong variant entirely
                                      let hasVariants = (arityVariants ctorName).Length > 1
                                      // an ABBREVIATION whose target is a
                                      // BCL-shaped reimplementation (RefMap ->
                                      // Dictionary, Vec -> ResizeArray) may be
                                      // constructed with arguments the prelude
                                      // class never declared. The hop commits on
                                      // arg COUNT, so a second target ctor of the
                                      // right arity but wrong TYPE — a capacity
                                      // `new (int)` beside a `(comparer)` the
                                      // reimpl lacks — would commit the hop and
                                      // then find nothing that fits. Carried to
                                      // the resolver so a no-fit on an alias hop
                                      // falls back to the lenient path instead of
                                      // erroring, the way the single-ctor form did.
                                      let isAbbrev = ctorName <> d.Name
                                      // the hop through an ABBREVIATION is
                                      // tentative: commit only when a target
                                      // constructor matches the written
                                      // argument count — the compiler's own
                                      // BCL-shaped aliases (Vec, RefMap)
                                      // construct with arguments the
                                      // prelude's classes never declared,
                                      // and those keep the lenient path
                                      let hopOk () =
                                          if ctorName = d.Name then true
                                          else
                                              // a bare `Vec<'a>` head carries NO
                                              // argument node at all — that is a
                                              // type-applied VALUE, not a
                                              // construction; `Vec<'a>()` still
                                              // counts as zero via its empty parens
                                              let writtenArgs =
                                                  match args |> List.filter (fun a -> isExprish a.NodeKind) with
                                                  | [] -> -1
                                                  | [ one ] when one.NodeKind = ParenExpr
                                                                 && (nodesOf one |> List.filter (fun m -> isExprish m.NodeKind) |> List.isEmpty) -> 0
                                                  | xs -> List.length xs
                                              cands |> List.exists (fun (_, csch) ->
                                                  match prune csch.Body with
                                                  | TFun (dom, _) ->
                                                      let n =
                                                          match prune dom with
                                                          | TCon ("unit", []) -> 0
                                                          | TTuple ts -> List.length ts
                                                          | _ -> 1
                                                      n = writtenArgs
                                                  | _ -> false)
                                      (match cands with
                                       | cs when cs.Length > 1 && hopOk () -> Some (ht, cs, isAbbrev)
                                       // ONE candidate is still the answer
                                       // when the ordinary path has nothing:
                                       // a struct-block type's scheme lives
                                       // on its `new` members, and the TYPE
                                       // definition itself carries none
                                       | [ _ ] when (hasVariants || (schemeOfDef d).IsNone) && hopOk () -> Some (ht, cands, isAbbrev)
                                       | [] when
                                            // `C()` on a class with NO ctor in
                                            // sight: remembered, not judged —
                                            // a struct-block type's `new`
                                            // members register only when the
                                            // walk REACHES them, so a use
                                            // inside an earlier member body
                                            // sees an empty set transiently.
                                            // The verdict comes after the walk
                                            ctorName = d.Name
                                            && (args |> List.exists (fun a -> isExprish a.NodeKind)) ->
                                           vecAdd noCtorSitesRaw (ht.Offset, ctorName)
                                           None
                                       | _ -> None)
                                  | _ -> None)
                             | None -> None
                     // `new T(Prop = v, ...)` — an object INITIALIZER. The
                     // constructor takes nothing and the named pairs set
                     // fields on what it made; read as an application, each
                     // pair is an equality test and the call comes out as a
                     // tuple of bools.
                     // the head must name a TYPE. `LBool (b = "1")` applies a
                     // union CASE to a comparison and looks identical
                     // `new T<_>(...)` writes its type arguments, so the head
                     // is an application and its LAST identifier is a type
                     // ARGUMENT — the name is the first one
                     let headTok =
                         if head.NodeKind = AppExpr then
                             nodesOf head
                             |> List.tryFind (fun x -> x.NodeKind = IdentExpr)
                             |> Option.bind (fun x -> Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode x))
                         else Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode head)
                     let headIsType =
                         match headTok with
                         | Some ht ->
                             (match dictTryFind useDefs ht.Offset with
                              | Some d -> d.Kind = Resolve.DefType
                              | None -> false)
                         | None -> false
                     let initPairs =
                         match args |> List.filter (fun a -> isExprish a.NodeKind) with
                         | [ one ] when headIsType && one.NodeKind = ParenExpr ->
                             let items =
                                 match nodesOf one |> List.filter (fun m -> isExprish m.NodeKind) with
                                 | [ t ] when t.NodeKind = TupleExpr ->
                                     nodesOf t |> List.filter (fun m -> isExprish m.NodeKind)
                                 | ms -> ms
                             let asPair (m : GreenNode) =
                                 if m.NodeKind <> BinaryExpr then None
                                 else
                                     match nodesOf m, tokensOf m with
                                     | [ l; r ], [ op ] when op.Text = "=" && l.NodeKind = IdentExpr ->
                                         (match tokensOf l |> List.tryHead with
                                          | Some nt when nt.Kind = Ident -> Some (nt, r)
                                          | _ -> None)
                                     | _ -> None
                             let pairs = items |> List.map asPair
                             // A NAME THAT IS A CONSTRUCTOR PARAMETER IS AN
                             // ARGUMENT, NOT A FIELD. `X(p = v)` reads two ways
                             // in F#: a NAMED ARGUMENT when `p` is a parameter
                             // of some constructor of X, and an object
                             // initializer assigning a settable property
                             // otherwise. Only the initializer reading was
                             // implemented, so every named constructor
                             // argument was rejected — `Location(value = 13)`
                             // against `new(value : int)` reported "Location
                             // has no field value", and the PRIMARY
                             // constructor's parameters were no better off.
                             //
                             // The parameter reading wins where both could
                             // apply, as it does in F#: a parameter is what
                             // the constructor DECLARES, a settable property
                             // merely what the object happens to expose.
                             // ONLY THE LABELS ARE ASKED ABOUT. Requiring every
                             // element to be one made `M(1, b = 3)` — a MIXED
                             // named-argument call — look like an initializer,
                             // and `b` was reported as a missing field. And the
                             // candidate has to take the written COUNT: that is
                             // what separates `M(1, b = 3)`, which fills both of
                             // M's parameters, from `R(5, Extra = 9)`, where
                             // `Extra` is no parameter of R at all.
                             let namesAreCtorParams =
                                 match headTok with
                                 | Some ht ->
                                     let written =
                                         pairs |> List.choose (fun p -> p) |> List.map (fun (t, _) -> t.Text)
                                     let tn =
                                         match dictTryFind useDefs ht.Offset with
                                         | Some d -> (match dictTryFind aliases d.Name with
                                                      | Some (_, body) ->
                                                          (match prune body with TCon (t, _) -> t | _ -> d.Name)
                                                      | None -> d.Name)
                                         | None -> ht.Text
                                     arityVariants tn
                                     |> List.collect (fun v ->
                                         match dictTryFind ctors v with Some cs -> cs | None -> [])
                                     |> List.exists (fun (off, _) ->
                                         match ctorParamNamesOf tn off with
                                         | Some ns ->
                                             not (List.isEmpty written)
                                             && List.length ns = List.length items
                                             && written |> List.forall (fun w -> List.contains w ns)
                                         | None -> false)
                                 | _ -> false
                             // CONSTRUCTOR ARGUMENTS MAY COME FIRST. F# reads
                             // `R(5, Extra = 9)` as "construct with 5, then set
                             // Extra" — the positional prefix is the call, the
                             // trailing labels are property assignments. Only
                             // the all-labels form was recognised, so the mixed
                             // one went to the constructor path and its label
                             // typed as an equality comparison ("int vs
                             // int * bool").
                             //
                             // The split is a SUFFIX of labels: everything up to
                             // the first one is positional. A label that names a
                             // constructor parameter is not one of these at all
                             // — `namesAreCtorParams` above has already claimed
                             // that reading.
                             let prefix =
                                 items |> List.filter (fun m -> (asPair m).IsNone)
                             let suffix = items |> List.filter (fun m -> (asPair m).IsSome)
                             let labelsLast =
                                 List.length prefix + List.length suffix = List.length items
                                 && (items |> List.skip (List.length prefix)
                                           |> List.forall (fun m -> (asPair m).IsSome))
                             if not (List.isEmpty suffix) && labelsLast && not namesAreCtorParams
                             then Some (prefix, suffix |> List.map (fun m -> (asPair m).Value))
                             else None
                         | _ -> None
                     match initPairs with
                     | Some (prefix, pairs) ->
                         let headTy = prune (exprType (GNode head))
                         let selfTy =
                             match headTy with
                             | TFun (_, res) -> res
                             | other -> other
                         // the positional prefix IS the constructor call, so it
                         // has to fit the constructor's argument type — the head
                         // carries it, and with no prefix that is `unit`, which
                         // is what the all-labels form has always passed
                         (match headTy with
                          | TFun (ctorArg, _) ->
                              let ptys = prefix |> List.map (fun m -> exprType (GNode m))
                              let want =
                                  match ptys with
                                  | [] -> tUnit
                                  | [ one ] -> one
                                  | many -> TTuple many
                              (match prefix |> List.tryHead |> Option.bind (fun m -> Green.firstTokenWhere (fun _ -> true) (GNode m)) with
                               | Some t -> unifyArg t.Offset ctorArg want
                               | None -> ())
                          | _ -> ())
                         (match prune selfTy with
                          | TCon (tn, _) ->
                              for nameTok, valueNode in pairs do
                                  let vt = exprType (GNode valueNode)
                                  (match dictTryFind fields (tn + "." + nameTok.Text) with
                                   | Some fi ->
                                       let subst = dictNew<int, Type> ()
                                       for pv in fi.Params do dictSet subst (prunedId pv) (st.Fresh ())
                                       for qv in fi.Quantified do dictSet subst (prunedId qv) (st.Fresh ())
                                       for fv in freeVars fi.FieldType do
                                           if (dictTryFind subst (prunedId fv)).IsNone then
                                               dictSet subst (prunedId fv) (st.Fresh ())
                                       unifyAt nameTok.Offset (substVars subst fi.FieldType) vt
                                       addMemberSite (nameTok.Offset, tn)
                                   | None ->
                                       vecAdd diags (nameTok.Offset, tn + " has no field " + nameTok.Text))
                              (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                               | Some t -> vecAdd fieldOwnersRaw (t.Offset, "$init:" + tn)
                               | None -> ())
                          | _ ->
                              for _, valueNode in pairs do exprType (GNode valueNode) |> ignore)
                         selfTy
                     | None ->
                     match ctorChoice with
                     | Some (ht, cs, isAbbrev) ->
                         // NAMED ARGUMENTS ON AN EXPLICIT CONSTRUCTOR. A type
                         // with its own `new` is resolved HERE rather than by
                         // the generic application path, because selection has
                         // to record WHICH constructor ran — so the reorder the
                         // generic path does for a named call has to happen
                         // here as well. Left alone every `name = value` types
                         // as an equality comparison and no candidate fits.
                         //
                         // The candidate is the one whose parameter names cover
                         // every written label and that takes the written
                         // count; the spec recorded is the same `$call:` a
                         // named method call emits, so lowering needs to know
                         // nothing about constructors.
                         let ctorElems =
                             match args |> List.filter (fun a -> isExprish a.NodeKind) with
                             | [ one ] when one.NodeKind = ParenExpr ->
                                 (match nodesOf one |> List.filter (fun m -> isExprish m.NodeKind) with
                                  | [ t ] when t.NodeKind = TupleExpr ->
                                      nodesOf t |> List.filter (fun m -> isExprish m.NodeKind)
                                  | ms -> ms)
                             | xs -> xs
                         let ctorLabel (a : GreenNode) =
                             if a.NodeKind <> BinaryExpr then None
                             else
                                 match nodesOf a |> List.filter (fun m -> isExprish m.NodeKind), tokensOf a with
                                 | [ l; r ], [ op ] when op.Text = "=" && l.NodeKind = IdentExpr ->
                                     (match tokensOf l |> List.filter (fun t -> t.Kind = Ident) with
                                      | [ nt ] -> Some (nt, r)
                                      | _ -> None)
                                 | _ -> None
                         let namedPlan =
                             if not (ctorElems |> List.exists (fun a -> (ctorLabel a).IsSome)) then None
                             else
                                 let written = ctorElems |> List.choose (fun a -> ctorLabel a |> Option.map (fun (t, _) -> t.Text))
                                 cs
                                 |> List.tryPick (fun (coff, _) ->
                                     match ctorParamNamesOf (ctorTypeOfHead ht) coff with
                                     | Some ns when List.length ns = List.length ctorElems
                                                    && written |> List.forall (fun w -> List.contains w ns) ->
                                         let slot = dictNew<int, GreenNode> ()
                                         let from = dictNew<int, int> ()
                                         let named = dictNew<int, bool> ()
                                         ctorElems |> List.iteri (fun k a ->
                                             match ctorLabel a with
                                             | Some (nt, v) ->
                                                 let i = List.findIndex (fun x -> x = nt.Text) ns
                                                 dictSet slot i v; dictSet from i k; dictSet named i true
                                                 vecAdd namedArgNameOffs nt.Offset
                                             | None -> ())
                                         let mutable pos = 0
                                         ctorElems |> List.iteri (fun k a ->
                                             if (ctorLabel a).IsNone then
                                                 while (dictTryFind slot pos).IsSome do pos <- pos + 1
                                                 dictSet slot pos a; dictSet from pos k
                                                 pos <- pos + 1)
                                         if [ 0 .. List.length ns - 1 ] |> List.forall (fun i -> (dictTryFind slot i).IsSome)
                                         then Some (ns, slot, from, named) else None
                                     | _ -> None)
                         (match namedPlan, args |> List.filter (fun m -> m.NodeKind <> TyParams) |> List.tryHead with
                          | Some (ns, _, from, named), Some a0 ->
                              // KEYED THE WAY LOWERING LOOKS IT UP: the first
                              // token of the first ARGUMENT node — the paren,
                              // not the element inside it. Recorded a token
                              // deeper, the spec was simply never found and the
                              // label reached the backend as an unknown value.
                              let off =
                                  match Green.firstTokenWhere (fun _ -> true) (GNode a0) with
                                  | Some t -> t.Offset
                                  | None -> ht.Offset
                              vecAdd fieldOwnersRaw
                                  (off, "$call:" + String.concat ","
                                       [ for i in 0 .. List.length ns - 1 ->
                                           (if (dictTryFind named i) = Some true then "P" else "p")
                                           + string (match dictTryFind from i with Some k -> k | None -> 0) ])
                          | _ -> ())
                         let argTys =
                             match namedPlan with
                             | Some (ns, slot, _, _) ->
                                 [ for i in 0 .. List.length ns - 1 ->
                                     exprType (GNode (dictTryFind slot i).Value) ]
                             | None ->
                                 args |> List.filter (fun a -> isExprish a.NodeKind)
                                      |> List.map (fun a -> exprType (GNode a))
                         let argTy =
                             match argTys with
                             | [] -> tUnit
                             | [ one ] -> one
                             | many -> TTuple many
                         // A trial unifies for REAL and is then undone, so
                         // one candidate's attempt cannot corrupt the next —
                         // which is what a structural stand-in was there to
                         // avoid, at the cost of calling every unresolved
                         // type a wildcard. That cost was the bug: two
                         // constructors of the same arity both "fit" a call
                         // whose arguments are the caller's own type
                         // parameters, and the first declared won.
                         //
                         // Under `unifyTrial true` those parameters are
                         // RIGID — the body has to work for every
                         // instantiation, so a candidate may not choose them
                         // — and `MapExt(comparer, root)` fails against
                         // `(key, value)` for the same reason F# fails it.
                         //
                         // Subtyping is the one thing unification does not
                         // know: F# widens a constructor argument like any
                         // other, so a parameter declaring a BASE gets a
                         // second chance against the argument's own type
                         // arguments under that base's name.
                         //
                         // The DECLARED instantiation comes first, as in member
                         // selection: `Source` implementing IEnumerable<int>
                         // has no type arguments to pair with seq<int>'s, so
                         // the name-and-arity rule below never fitted it.
                         let rec couldAccept (dom : Type) (arg : Type) : bool =
                             (Types.unifyTrial true dom arg).IsNone
                             || (match prune dom, prune arg with
                                 | TCon (d, _), TCon (a, _) when
                                        d <> a && d <> "obj" && isSupertypeOf d a
                                        && (match declaredAncestor d (prune arg) with
                                            | Some declared -> (Types.unifyTrial true dom declared).IsNone
                                            | None -> false) -> true
                                 | TCon (d, da), TCon (a, aa) when
                                        d <> a && isSupertypeOf d a && List.length da = List.length aa ->
                                     (Types.unifyTrial true (TCon (d, da)) (TCon (d, aa))).IsNone
                                 | TTuple xs, TTuple ys when List.length xs = List.length ys ->
                                     List.forall2 couldAccept xs ys
                                 // a callback's RESULT widens, as at the call
                                 | TFun (p1, r1), TFun (p2, r2) ->
                                     (Types.unifyTrial true p1 p2).IsNone && couldAccept r1 r2
                                 | _ -> false)
                         // `LazyOrValue<'T> create` WRITES its type argument,
                         // and that is what tells the two constructors apart:
                         // against `new(value : 'T)` the argument would have
                         // to make 'T contain itself. Ignoring the written
                         // arguments left both candidates fitting, and the
                         // first declared won — F# picks the other.
                         let writtenArgs =
                             match nodesOf head |> List.tryFind (fun m -> m.NodeKind = TyParams) with
                             | Some tp ->
                                 nodesOf tp
                                 |> List.filter (fun x -> isTypeKind x.NodeKind)
                                 |> List.map (typeFromNode tyScope)
                             | None -> []
                         // pins a FRESH instantiation, so there is nothing to undo
                         let pin (res : Type) =
                             match writtenArgs, prune res with
                             | (_ :: _), TCon (_, ras) when writtenArgs.Length = ras.Length ->
                                 List.iter2 (fun w r -> Types.unify w r |> ignore) writtenArgs ras
                             | _ -> ()
                         let fits (sch : Scheme) =
                             match prune (st.Instantiate sch) with
                             | TFun (dom, res) ->
                                 pin res
                                 couldAccept dom argTy
                             | _ -> false
                         let chosen =
                             // one fit is the answer; several is an ambiguity
                             // F# breaks in declaration order, and so do we
                             match cs |> List.filter (fun (_, sch) -> fits sch) with
                             | picked :: _ -> Some picked
                             | [] -> None
                         (match chosen with
                          | Some (o, sch) ->
                              vecAdd ctorSitesRaw (ht.Offset, o)
                              (match prune (st.Instantiate sch) with
                               | TFun (dom, res) ->
                                   pin res
                                   // the SPECIALIZATION DEMAND: this arm
                                   // returns without typing the head, so
                                   // nothing else records the instantiation
                                   // — and an undemanded generic class is a
                                   // template the stamper drops, leaving the
                                   // call to name nothing
                                   // NOT gated on the class being declared in
                                   // THIS file. The old gate (a table of
                                   // explicit-constructor types, since removed)
                                   // was filled while inferring a type
                                   // declaration, so it held only local classes — while this arm
                                   // also serves the prelude's, whose `ctors`
                                   // entry is project-wide. Undemanded, the
                                   // constructor never stamped: the canonical
                                   // one built `ResizeArray<V>`'s backing as a
                                   // REF array while the stamped Add/Item/
                                   // ToArray read it as POD, and a `V` element
                                   // came back as a pointer made of a double's
                                   // bits. `ResizeArray` of any struct faulted
                                   // on the first read.
                                   //
                                   // RECORDED FOR EVERY GENERIC CONSTRUCTION.
                                   // It used to be withheld unless the class was
                                   // declared in this file or the instantiation
                                   // carried a struct, because demanding one for
                                   // all of them "asked for stamps nothing can
                                   // supply and the adaptive suite trapped".
                                   // That reason is gone (capInst forces a stamp
                                   // ground, and a template no longer keeps names
                                   // its owner cannot bind), and the cost of
                                   // withholding it is real: the instantiation is
                                   // also what a call passes WITNESSES by, so
                                   // `Dictionary ()` and `ChangeableValue x`
                                   // handed their constructor a witness that
                                   // knows no type. Re-checked against the port
                                   // and the full gate suite.
                                   (match prune res with
                                    | TCon (_, ras) when not (List.isEmpty ras) ->
                                        vecAdd instRaw (ht.Offset, ras)
                                    | _ -> ())
                                   // widen per argument, not on the tuple
                                   (match prune dom, prune argTy with
                                    | TTuple ds, TTuple has when ds.Length = has.Length ->
                                        List.iter2 (unifyArg ht.Offset) ds has
                                    | d, a -> unifyArg ht.Offset d a)
                                   res
                               | other -> other)
                          | None when isAbbrev ->
                              // an alias hop that committed on arg count but
                              // fits no target ctor by TYPE: the BCL-shaped
                              // reimplementation simply lacks the constructor
                              // the alias is built with (RefMap's identity
                              // comparer). Yield the constructed type — the
                              // args are already typed — rather than reporting
                              // a constructor the writer never named.
                              (match cs with
                               | (_, sch) :: _ ->
                                   (match prune (st.Instantiate sch) with
                                    | TFun (_, res) -> pin res; res
                                    | other -> other)
                               | [] -> st.Fresh ())
                          | None ->
                              vecAdd diags (ht.Offset, "no constructor of " + ht.Text + " accepts these arguments")
                              st.Fresh ())
                     | None ->
                     // An overloaded MEMBER is chosen the same way a
                     // constructor is: by what the call passes. So when the
                     // head is a member access, the arguments are typed
                     // FIRST and the demand handed down, which is the only
                     // moment the caller's type parameters are still rigid.
                     // Waiting for the application to constrain the result
                     // after the fact is too late — the binding has been
                     // generalized by then, and the member's result comes out
                     // quantified and empty.
                     // Its result is KEPT. Typing the argument here and again
                     // in the loop below doubles the work per nesting level,
                     // and a computation expression nests once per `yield`:
                     // eight yields took 8 s, thirty-two now take 0.2 s.
                     // The demand is still taken for EVERY member — it is not
                     // only about choosing an overload, the out-parameter view
                     // is built from it too.
                     let mutable demandArg : (int * Type) option = None
                     (match memberDemandTok head, args |> List.filter (fun a -> isExprish a.NodeKind) with
                      | Some mt, ([ only ] as argNodes) ->
                          // A NAMED ARGUMENT MUST NOT REPORT AS A COMPARISON.
                          // `t = 8` reads as one until the reorder runs, and
                          // the masking below already keeps its bogus `bool`
                          // out of the demand — but the TYPING that produced it
                          // has already spoken. With a same-named value in
                          // scope it speaks loudly: `let color = "red"` beside
                          // `P.Teapot(color = 3)` reported "string vs int" at
                          // the 3, naming a comparison the writer never wrote.
                          // The diagnostics from this speculative pass are
                          // rolled back; the reorder types the same nodes a
                          // moment later, and anything genuinely wrong is
                          // reported there (or by the ordinary argument loop,
                          // which runs when no reorder does).
                          let diagMark = vecLen diags
                          let argTys = argNodes |> List.map (fun a -> exprType (GNode a))
                          // an argument like `xs |> AVal.map Class` may hold a
                          // parked bare static its own typing just settled —
                          // choose it BEFORE this call's overload is chosen
                          // against it (`div { … }`'s Yield)
                          retryBareStatics ()
                          let argTy0 = match argTys with [ one ] -> one | many -> TTuple many
                          // A NAMED ARGUMENT HAS NO TYPE YET. `t = 8` reads as
                          // a COMPARISON until the reorder runs, so typing the
                          // argument list here puts `bool` in the demand — and
                          // the demand is what chooses the overload and what
                          // `optJoinDemand` pads positionally. Both then met
                          // `bool` where the callee declares `Option<int>`:
                          // `c.J(2.0, u = 5)` was rejected "Option<int> vs
                          // bool", and the overloaded `S.Sphere(2.0,
                          // tessellation = 8)` "string vs float * bool".
                          //
                          // Which parameter it fills is not known until the
                          // callee is chosen, so the honest demand for such a
                          // position is a VARIABLE — unknown, fits anything.
                          // The reorder types it properly a moment later, and
                          // a position that really was a comparison is typed
                          // bool there just the same.
                          let elemNodes =
                              if only.NodeKind = ParenExpr then
                                  match nodesOf only |> List.filter (fun m -> isExprish m.NodeKind) with
                                  | [ t ] when t.NodeKind = TupleExpr ->
                                      nodesOf t |> List.filter (fun x -> isExprish x.NodeKind)
                                  | xs -> xs
                              else [ only ]
                          let looksNamed (a : GreenNode) =
                              a.NodeKind = BinaryExpr
                              && (match nodesOf a |> List.filter (fun m -> isExprish m.NodeKind), tokensOf a with
                                  | [ l; _ ], [ op ] -> op.Text = "=" && l.NodeKind = IdentExpr
                                  | _ -> false)
                          if List.exists looksNamed elemNodes then vecTruncate diags diagMark
                          let argTy =
                              match prune argTy0, elemNodes with
                              | TTuple ys, ns when List.length ys = List.length ns
                                                   && List.exists looksNamed ns ->
                                  TTuple (List.map2 (fun y nd -> if looksNamed nd then st.Fresh () else y) ys ns)
                              | _, [ one ] when looksNamed one -> st.Fresh ()
                              | _ -> argTy0
                          (match Green.firstTokenWhere (fun _ -> true) (GNode only) with
                           | Some t -> demandArg <- Some (t.Offset, argTy)
                           | None -> ())
                          // how many elements the call WROTE
                          let argc =
                              let counted (m : GreenNode) =
                                  if m.NodeKind = TupleExpr
                                  then nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) |> List.length
                                  else 1
                              if only.NodeKind = ParenExpr then
                                  match nodesOf only |> List.filter (fun m -> isExprish m.NodeKind) with
                                  | [ t ] -> counted t
                                  | xs -> List.length xs
                              else counted only
                          dotDemand <-
                              (let ao = match Green.firstTokenWhere (fun _ -> true) (GNode n) with Some t0 -> t0.Offset | None -> mt.Offset
                               Some (mt.Offset, TFun (argTy, st.Fresh ()), argc, ao))
                      | _ -> ())
                     let want = expected
                     let mutable funTy = exprType (GNode head)
                     dotDemand <- None
                     // Tie the application's RESULT to what it must be before
                     // the arguments are typed. Otherwise a parameter whose
                     // type only a LATER argument settles is still a variable
                     // when an earlier one is checked against it — which is
                     // how `add i0 (v0, initial) res` typed its tuple as a
                     // reference tuple and only then learned the map wanted a
                     // struct.
                     // ONLY when an argument is a tuple LITERAL, and only if
                     // the tie cannot itself fail. Tying the result of every
                     // application to its context is a much bigger change
                     // than this question needs — it takes the result away
                     // from the widening the argument path does — and the
                     // only thing that cannot be settled later is whether a
                     // written `(a, b)` is a struct.
                     let hasTupleLiteral =
                         let rec tupleish (m : GreenNode) =
                             if m.NodeKind = TupleExpr then true
                             elif m.NodeKind = ParenExpr then nodesOf m |> List.exists tupleish
                             else false
                         args |> List.exists (fun a -> isExprish a.NodeKind && tupleish a)
                     (match want with
                      | Some w when hasTupleLiteral ->
                          let argCount = args |> List.filter (fun a -> isExprish a.NodeKind) |> List.length
                          let rec tail (k : int) (t : Type) =
                              if k = 0 then Some t
                              else
                                  match prune t with
                                  | TFun (_, r) -> tail (k - 1) r
                                  | _ -> None
                          (match tail argCount funTy with
                           | Some r ->
                               if (Types.unifyTrial false r w).IsNone then unify r w |> ignore
                           | None -> ())
                      | _ -> ())
                     let off =
                         match Green.firstTokenWhere (fun _ -> true) (GNode head) with
                         | Some t -> t.Offset
                         | None -> 0
                     // where an ARGUMENT is the thing that does not fit, blame
                     // the argument: `f "s"` is wrong at the string, not at f.
                     // `off` stays the head's, since the marker channels and
                     // the RESULT type are the call's, not the argument's.
                     let argOff =
                         match args |> List.filter (fun m -> m.NodeKind <> TyParams) |> List.tryHead with
                         | Some a ->
                             (match Green.firstTokenWhere (fun _ -> true) (GNode a) with
                              | Some t -> t.Offset
                              | None -> off)
                         | None -> off
                     // explicit type application `zeroCreate<struct(int*int)>`:
                     // typing the head recorded its freshened quantified vars
                     // under the name token, in scheme order — the written
                     // arguments pin exactly those
                     (match args |> List.tryFind (fun m -> m.NodeKind = TyParams) with
                      | Some tp ->
                          let written =
                              // resolved in the ENCLOSING binding's type-var
                              // scope: `HashMap<'K, 'V>(...)` inside a member
                              // means the member's 'K, not a fresh one
                              nodesOf tp |> List.filter (fun x -> isTypeKind x.NodeKind)
                              |> List.map (typeFromNode tyScope)
                          (match Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode head) with
                           | Some ht ->
                               let fresh =
                                   vecToList instRaw |> List.rev
                                   |> List.tryPick (fun (o, fs) -> if o = ht.Offset then Some fs else None)
                               (match fresh with
                                | Some fs when fs.Length = written.Length ->
                                    List.iter2 (unifyAt ht.Offset) fs written
                                | _ -> ())
                           | None -> ())
                      | None -> ())
                     // how many trailing arguments this callee lets the call
                     // leave off — each one it leaves off is None
                     let calleeSig =
                         match Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode head) with
                         | Some ht ->
                             let bySig =
                                 match dictTryFind useDefs ht.Offset with
                                 | Some d -> dictTryFind fields ("$sig:" + d.Path + ":" + string d.Offset)
                                 | None -> None
                             (match bySig with
                              | Some s -> Some s
                              | None ->
                                  // a CROSS-FILE member has no local def to
                                  // key by; the dot-demand recorded the OWNER
                                  // at the member token — accept only a sig
                                  // whose owner MATCHES that record
                                  match (match dictTryFind memberSitesAt ht.Offset with
                                         | Some v -> vecToList v
                                         | None -> [])
                                        |> List.tryPick (fun tn ->
                                            if not (tn.StartsWith "$") && not (tn.StartsWith "#")
                                            then Some tn else None) with
                                  | Some tn ->
                                      (match dictTryFind fields (tn + "." + ht.Text) with
                                       | Some fi when fi.TypeName = tn -> Some fi
                                       | _ -> None)
                                  | None -> None)
                             |> fun found ->
                                    // A CONSTRUCTOR HAS PARAMETER NAMES TOO.
                                    // `M(a = 1, b = 3)` is a named-argument call
                                    // like any other, but a constructor is not a
                                    // member and has no `$sig:` entry — so the
                                    // labels were never recognised, each
                                    // `name = value` stayed an equality
                                    // comparison, and the call was rejected
                                    // ("unbound value 'a'", "int vs bool") or,
                                    // where the name happened to be a field,
                                    // silently read as an object initializer.
                                    //
                                    // Synthesised here, the reorder below is the
                                    // one named METHOD calls already use, and
                                    // lowering consumes the same `$call:` spec.
                                    // Only when a label is actually written: a
                                    // positional construction must keep whatever
                                    // the ordinary path found.
                                    match found with
                                    | Some _ -> found
                                    | None ->
                                        let written =
                                            args |> List.filter (fun a -> isExprish a.NodeKind)
                                            |> List.collect (fun a ->
                                                let rec elems (x : GreenNode) =
                                                    if x.NodeKind = ParenExpr || x.NodeKind = TupleExpr then
                                                        nodesOf x |> List.filter (fun y -> isExprish y.NodeKind)
                                                        |> List.collect elems
                                                    else [ x ]
                                                elems a)
                                            |> List.choose (fun a ->
                                                if a.NodeKind <> BinaryExpr then None
                                                else
                                                    match nodesOf a |> List.filter (fun m -> isExprish m.NodeKind), tokensOf a with
                                                    | [ l; _ ], [ op ] when op.Text = "=" && l.NodeKind = IdentExpr ->
                                                        (match tokensOf l |> List.filter (fun t -> t.Kind = Ident) with
                                                         | [ nt ] -> Some nt.Text
                                                         | _ -> None)
                                                    | _ -> None)
                                        if List.isEmpty written then None
                                        else
                                            // `G<int>(first = 1)` writes its type
                                            // ARGUMENTS, so the head is an
                                            // application whose LAST identifier is
                                            // `int` — the type's name is the FIRST.
                                            // Taking the last looked the constructor
                                            // up under the argument's name and found
                                            // nothing, so the labels stayed unbound.
                                            let ht =
                                                if head.NodeKind = AppExpr then
                                                    match nodesOf head
                                                          |> List.tryFind (fun x -> x.NodeKind = IdentExpr)
                                                          |> Option.bind (fun x ->
                                                              Green.tokens (GNode x)
                                                              |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast) with
                                                    | Some t -> t
                                                    | None -> ht
                                                else ht
                                            let tn =
                                                match dictTryFind useDefs ht.Offset with
                                                | Some d when d.Kind = Resolve.DefType ->
                                                    (match dictTryFind aliases d.Name with
                                                     | Some (_, body) ->
                                                         (match prune body with TCon (t, _) -> t | _ -> d.Name)
                                                     | None -> d.Name)
                                                | _ -> ht.Text
                                            arityVariants tn
                                            |> List.collect (fun v ->
                                                match dictTryFind ctors v with Some cs -> cs | None -> [])
                                            |> List.tryPick (fun (coff, (csch : Scheme)) ->
                                                match ctorParamNamesOf tn coff with
                                                | Some ns when not (List.isEmpty ns)
                                                               && written |> List.forall (fun w -> List.contains w ns) ->
                                                    Some { TypeName = tn; Params = []; Quantified = csch.Quantified
                                                           FieldType = csch.Body; DefKey = None; IsStatic = true
                                                           Optionals = 0; ParamNames = ns
                                                           Constraints = csch.Constraints; Access = 0 }
                                                | _ -> None)
                             |> fun bySigOrOwner ->
                                    // A WRITTEN LABEL PICKS THE OVERLOAD.
                                    //
                                    // Without a pinned signature there are no
                                    // parameter NAMES, so `tessellation = 8`
                                    // stays a comparison and `tessellation`
                                    // comes out an unbound value. Worse, the
                                    // lookup may pin the WRONG candidate —
                                    // `S.Sphere(2.0, tessellation = 8)` found
                                    // `Sphere(color : string)`, whose
                                    // parameters do not include the label, so
                                    // the reorder never ran at all.
                                    //
                                    // A label the call wrote is itself a
                                    // discriminator: prefer the candidate of
                                    // this member name that DECLARES every
                                    // label written. Only used to recognize
                                    // the labels and order the arguments —
                                    // the overload is still chosen by the
                                    // demand — and a call that names nothing
                                    // keeps whatever the lookup found.
                                    let writtenElems =
                                        // A PAREN CARRYING AN ASCRIPTION IS A LEAF.
                                        // `(e : T)` is a ParenExpr whose type sits
                                        // beside the expression as a non-exprish
                                        // child, so descending into it threw the
                                        // annotation away — and a record literal
                                        // resolves by field-name SET, so
                                        // `({Radius=1.0} : Shape)` typed as `Other`,
                                        // the OTHER record declaring a Radius.
                                        // Neither overload then fitted, both
                                        // `covers` failed, and the fallback took the
                                        // first declaration.
                                        let ascribed (a : GreenNode) =
                                            a.NodeKind = ParenExpr
                                            && nodesOf a |> List.exists (fun x ->
                                                match x.NodeKind with
                                                | NamedType | VarType | AnonType | TupleType
                                                | StructTupleType | FunType | AppType | AssocType
                                                | PostfixType | ParenType -> true
                                                | _ -> false)
                                        let rec elems (a : GreenNode) =
                                            if (a.NodeKind = ParenExpr && not (ascribed a)) || a.NodeKind = TupleExpr then
                                                nodesOf a |> List.filter (fun x -> isExprish x.NodeKind)
                                                |> List.collect elems
                                            else [ a ]
                                        args |> List.filter (fun a -> isExprish a.NodeKind)
                                        |> List.collect elems
                                    let labels =
                                        writtenElems
                                        |> List.choose (fun a ->
                                            if a.NodeKind <> BinaryExpr then None
                                            else
                                                match nodesOf a |> List.filter (fun m -> isExprish m.NodeKind), tokensOf a with
                                                | [ l; _ ], [ op ] when op.Text = "=" && l.NodeKind = IdentExpr ->
                                                    (match tokensOf l |> List.filter (fun t -> t.Kind = Ident) with
                                                     | [ nt ] -> Some nt.Text
                                                     | _ -> None)
                                                | _ -> None)
                                    // COVERING THE LABELS IS NOT ENOUGH: the
                                    // written arguments must also be able to
                                    // fill every REQUIRED parameter. Both
                                    // `Sphere(radius, color : string,
                                    // ?tessellation)` and `Sphere(radius,
                                    // ?color, ?tessellation)` declare
                                    // `tessellation`, and only the second can
                                    // take `Sphere(2.0, tessellation = 8)` —
                                    // the first needs a `color`. Picking by
                                    // the label alone chose that one and the
                                    // reorder then refused, leaving the call
                                    // to reach the backend as a stub.
                                    // …and the POSITIONAL TYPES have to fit
                                    // too. Two overloads can both declare the
                                    // label and both take the written count —
                                    // `Sphere(radius : string, ?color,
                                    // ?tessellation)` beside `Sphere(radius :
                                    // float, …)` — and then only the argument
                                    // types tell them apart. Taking the first
                                    // that covered chose the string one and
                                    // `S.Sphere(2.0, tessellation = 8)` was
                                    // rejected "string vs float".
                                    //
                                    // Only a DEFINITE clash rejects: two
                                    // concrete constructors with different
                                    // names, neither widening to the other. A
                                    // variable on either side fits, so a
                                    // generic parameter or an argument whose
                                    // type is not settled yet never narrows
                                    // the set here — this picks the signature
                                    // whose LABELS to read, it does not
                                    // replace overload selection.
                                    /// each written label WITH its value node — the
                                    /// type check below needs the value, and `labels`
                                    /// keeps only the names
                                    let labelValues =
                                        writtenElems
                                        |> List.choose (fun a ->
                                            if a.NodeKind <> BinaryExpr then None
                                            else
                                                match nodesOf a |> List.filter (fun m -> isExprish m.NodeKind), tokensOf a with
                                                | [ l; r ], [ op ] when op.Text = "=" && l.NodeKind = IdentExpr ->
                                                    (match tokensOf l |> List.filter (fun t -> t.Kind = Ident) with
                                                     | [ nt ] -> Some (nt.Text, r)
                                                     | _ -> None)
                                                | _ -> None)
                                    let isLabelledElem (a : GreenNode) =
                                        a.NodeKind = BinaryExpr
                                        && (match nodesOf a |> List.filter (fun m -> isExprish m.NodeKind), tokensOf a with
                                            | [ l; _ ], [ op ] -> op.Text = "=" && l.NodeKind = IdentExpr
                                            | _ -> false)
                                    let positionalElems = writtenElems |> List.filter (isLabelledElem >> not)
                                    let paramTys (fi : FieldInfo) =
                                        match prune fi.FieldType with
                                        | TFun (d, _) -> (match prune d with TTuple xs -> xs | one -> [ one ])
                                        | _ -> []
                                    // A FUNCTION ARGUMENT IS A DISCRIMINATOR TOO.
                                    // `TFun` fell through the `| _ -> true`
                                    // catch-all, so two overloads taking
                                    // `string -> bool` and `string -> unit` were
                                    // indistinguishable here and the lookup's own
                                    // first answer won. With a label written —
                                    // the only shape that reaches this pick —
                                    // `D.Before((fun _ -> ()), preventDefault=true)`
                                    // therefore chose the BOOL overload and was
                                    // rejected "bool vs unit", while the same call
                                    // without the label picked correctly.
                                    //
                                    // Compared structurally, keeping the rule the
                                    // comment above states: only a DEFINITE clash
                                    // rejects, and a variable anywhere still fits.
                                    // The Option unwrap stays at the TOP level —
                                    // an optional PARAMETER is written as its
                                    // value, but an `Option` nested inside a
                                    // function type is an ordinary type.
                                    let rec cmp (pty : Type) (aty : Type) =
                                        match prune pty, prune aty with
                                        | TVar _, _ | _, TVar _ -> true
                                        | TFun (pa, pr), TFun (aa, ar) -> cmp pa aa && cmp pr ar
                                        | TCon (pn, _), TCon (an, _) -> pn = an || isSupertypeOf pn an
                                        | _ -> true
                                    let compatible (pty : Type) (aty : Type) =
                                        let unwrap (t : Type) =
                                            match prune t with
                                            | TCon ("Option", [ inner ]) -> prune inner
                                            | other -> other
                                        cmp (unwrap pty) aty
                                    let covers (fi : FieldInfo) =
                                        let n = List.length fi.ParamNames
                                        let required = n - fi.Optionals
                                        let labelled =
                                            labels
                                            |> List.choose (fun l -> List.tryFindIndex (fun x -> x = l) fi.ParamNames)
                                            |> Set.ofList
                                        let ptys = paramTys fi
                                        labels |> List.forall (fun l -> List.contains l fi.ParamNames)
                                        && Set.count labelled = List.length labels
                                        && (let mutable rest = positionalElems
                                            let mutable ok = true
                                            for i in 0 .. n - 1 do
                                                let filled =
                                                    if Set.contains i labelled then
                                                        // A LABELLED SLOT HAS A TYPE TOO. Only the
                                                        // POSITIONAL elements were checked, so two
                                                        // overloads that both declare the label were
                                                        // indistinguishable however badly the written
                                                        // value fitted: `P.Teapot(color = 3)` against
                                                        // `Teapot(color : string)` beside
                                                        // `Teapot(?color : int)` covered the STRING
                                                        // one, and the reorder then unified 3 with
                                                        // string.
                                                        (match labelValues
                                                               |> List.tryPick (fun (l, v) ->
                                                                   if List.tryItem i fi.ParamNames = Some l then Some v else None),
                                                               List.tryItem i ptys with
                                                         | Some v, Some pty ->
                                                             if not (compatible pty (exprType (GNode v))) then ok <- false
                                                         | _ -> ())
                                                        true
                                                    else
                                                        match rest with
                                                        | a :: tl ->
                                                            rest <- tl
                                                            (match List.tryItem i ptys with
                                                             | Some pty when not (compatible pty (exprType (GNode a))) ->
                                                                 ok <- false
                                                             | _ -> ())
                                                            true
                                                        | [] -> false
                                                if not filled && i < required then ok <- false
                                            ok && List.isEmpty rest)
                                    let byLabel () =
                                        if List.isEmpty labels then None
                                        else
                                            fieldsLabelled ht.Text
                                            |> List.tryPick (fun (k, (fi : FieldInfo)) ->
                                                let mem =
                                                    let bare = if k.Contains "#" then k.Substring (0, k.IndexOf "#") else k
                                                    match bare.LastIndexOf '.' with
                                                    | i when i >= 0 -> bare.Substring (i + 1)
                                                    | _ -> bare
                                                if mem = ht.Text && covers fi then Some fi else None)
                                    match bySigOrOwner with
                                    | Some fi when List.isEmpty labels || covers fi -> Some fi
                                    | Some fi -> (match byLabel () with Some g -> Some g | None -> Some fi)
                                    | None -> byLabel ()
                         | None -> None
                     let omittable =
                         match calleeSig with
                         | Some fi -> fi.Optionals
                         | None ->
                             // no signature record (a cross-file member seen
                             // through the demand): the demanded type itself
                             // says how many TRAILING Option parameters the
                             // call may leave off — F# optionals ARE options
                             match prune funTy with
                             | TFun (pt, _) ->
                                 (match prune pt with
                                  | TTuple ps ->
                                      ps |> List.rev
                                      |> List.takeWhile (fun p2 ->
                                          match prune p2 with
                                          | TCon ("Option", _) -> true
                                          | _ -> false)
                                      |> List.length
                                  | _ -> 0)
                             | _ -> 0
                     // The elements a call actually wrote, whether or not
                     // they came wrapped in a paren and a tuple.
                     let suppliedNodes =
                         match args |> List.filter (fun a -> isExprish a.NodeKind) with
                         | [ one ] when one.NodeKind = ParenExpr ->
                             (match nodesOf one |> List.filter (fun m -> isExprish m.NodeKind) with
                              | [ t ] when t.NodeKind = TupleExpr ->
                                  nodesOf t |> List.filter (fun m -> isExprish m.NodeKind)
                              | xs -> xs)
                         | xs -> xs
                     /// `name = value`, but ONLY for a name the callee declares
                     /// — anywhere else `x = v` is an equality test and stays one
                     let namedArg (known : string list) (a : GreenNode) =
                         let parts = nodesOf a |> List.filter (fun m -> isExprish m.NodeKind)
                         let ops = tokensOf a
                         if a.NodeKind <> BinaryExpr then None
                         else
                             // the match comes LAST, so nothing follows it
                             match parts, ops with
                             | [ l; r ], [ op ] when op.Text = "=" && l.NodeKind = IdentExpr ->
                                 let ids = tokensOf l |> List.filter (fun t -> t.Kind = Ident)
                                 // `?x = e` passes the OPTION; `x = e` a value
                                 let through =
                                     tokensOf l |> List.exists (fun t -> t.Kind = Operator && t.Text = "?")
                                 (match ids with
                                  | [ nt ] when List.contains nt.Text known ->
                                      vecAdd namedArgNameOffs nt.Offset
                                      Some (nt.Text, r, through)
                                  | _ -> None)
                             | _ -> None
                     let names =
                         match calleeSig with Some fi -> fi.ParamNames | None -> []
                     let anyNamed =
                         not (List.isEmpty names)
                         && suppliedNodes |> List.exists (fun a -> (namedArg names a).IsSome)
                     // A named argument reads as a comparison (`height = 9` :
                     // bool) until the reorder runs, so the argTy the dot
                     // demand carried never matched the member's parameters
                     // and `funTy` came back an unresolved variable. The sig
                     // record already holds the member's real type — pin it
                     // here so the reorder below sees the parameter tuple.
                     (if anyNamed then
                        let usable =
                            match prune funTy with
                            | TFun (pt, _) ->
                                (match prune pt with
                                 | TTuple ps -> List.length ps = List.length names
                                 | _ -> false)
                            | _ -> false
                        if not usable then
                            match calleeSig with
                            | Some fi ->
                                let subst = dictNew<int, Type> ()
                                for pv in fi.Params do dictSet subst (prunedId pv) (st.Fresh ())
                                for qv in fi.Quantified do dictSet subst (prunedId qv) (st.Fresh ())
                                for fv in freeVars fi.FieldType do
                                    if (dictTryFind subst (prunedId fv)).IsNone then
                                        dictSet subst (prunedId fv) (st.Fresh ())
                                let pinned = substVars subst fi.FieldType
                                // TAKE THE SIGNATURE, do not merely try it on.
                                // `funTy` here is whatever the demand settled —
                                // and with a label written the demand is built
                                // from an argument that still READS AS A
                                // COMPARISON, so it can name a different
                                // overload entirely. When the two do not unify
                                // the demand's is the wrong one: the labels
                                // being read are THIS signature's, and
                                // reordering against the other one typed the
                                // written value against a parameter it was
                                // never going to fill (`P.Teapot(color = 3)`
                                // against `Teapot(color : string)`, rejected
                                // "string vs int"). Left unifying, the failure
                                // was silent and funTy simply stayed wrong.
                                match unify funTy pinned with
                                | Some _ -> funTy <- pinned
                                | None -> ()
                            | None -> ())
                     let mutable handled = false
                     (if anyNamed then
                        (if System.Environment.GetEnvironmentVariable "FPP_NAMEDARG" = "1" then
                            eprintfn "NAMEDARG-INFER off=%d names=[%s] supplied=%d funTy=%s"
                                off (String.concat "," names) (List.length suppliedNodes)
                                (typeString (prune funTy)))
                        match prune funTy with
                        | TFun (pt, rt) ->
                            // ONE PARAMETER IS THE BARE TYPE, not a one-tuple.
                            // The reorder matched `TTuple ps` only, so a single
                            // named argument to a single-parameter member never
                            // reordered and never wrapped: `P.Teapot(color = 3)`
                            // against `Teapot(?color : int)` was left reading as
                            // an equality comparison.
                            (match (match prune pt with
                                    | TTuple ps -> Some ps
                                    | one when List.length names = 1 -> Some [ one ]
                                    | _ -> None) with
                             | Some ps when List.length ps = List.length names ->
                                 // each written element takes the slot its name
                                 // gives it; the rest fill the slots left over,
                                 // in order, as F# reads them
                                 let slotOf = dictNew<int, GreenNode> ()
                                 let fromSlot = dictNew<int, int> ()
                                 let namedSlot = dictNew<int, bool> ()
                                 let passThrough = dictNew<int, bool> ()
                                 suppliedNodes |> List.iteri (fun k a ->
                                     match namedArg names a with
                                     | Some (nm, v, through) ->
                                         let i = List.findIndex (fun x -> x = nm) names
                                         dictSet slotOf i v
                                         dictSet fromSlot i k
                                         dictSet namedSlot i true
                                         if through then dictSet passThrough i true
                                     | None -> ())
                                 let mutable pos = 0
                                 suppliedNodes |> List.iteri (fun k a ->
                                     match namedArg names a with
                                     | Some _ -> ()
                                     | None ->
                                         while (dictTryFind slotOf pos).IsSome do pos <- pos + 1
                                         dictSet slotOf pos a
                                         dictSet fromSlot pos k
                                         pos <- pos + 1)
                                 let firstOpt = List.length ps - (match calleeSig with Some fi -> fi.Optionals | None -> 0)
                                 let spec = vecNew<string> ()
                                 let built = vecNew<Type> ()
                                 let mutable ok = true
                                 ps |> List.iteri (fun i pty ->
                                     match dictTryFind slotOf i with
                                     | Some v ->
                                         exprExpect <-
                                             (match prune pty with
                                              | TCon ("Option", [ inner ]) when
                                                     i >= firstOpt && (dictTryFind passThrough i) <> Some true -> Some inner
                                              | other -> Some other)
                                         let vt = exprType (GNode v)
                                         exprExpect <- None
                                         let k = match dictTryFind fromSlot i with Some k -> k | None -> 0
                                         let isNamed = (dictTryFind namedSlot i) = Some true
                                         // an optional parameter given its VALUE
                                         // is wrapped, the way F# wraps it
                                         let wrap =
                                             i >= firstOpt
                                             && (dictTryFind passThrough i) <> Some true
                                             && (match prune pty with
                                                 | TCon ("Option", [ inner ]) ->
                                                     ((Types.unifyTrial false pty vt).IsSome
                                                      && (Types.unifyTrial false inner vt).IsNone)
                                                     // AN OPEN VALUE TYPE DECIDES NOTHING. The
                                                     // test above asks "does it fit the option
                                                     // but not the inner", and against a type
                                                     // that is still a VARIABLE both trials
                                                     // succeed — so it answered "do not wrap"
                                                     // and the variable then unified with the
                                                     // OPTION. `let make blocked = D.Before(cb,
                                                     // preventDefault=blocked)` inferred
                                                     // `blocked : Option<bool>` and rejected
                                                     // `make true`, where F# infers bool.
                                                     //
                                                     // A NAMED argument names the inner type;
                                                     // `?name=` is the spelling that passes an
                                                     // option through, and it is `passThrough`
                                                     // above. So when the value's type is open
                                                     // and the slot was written by name, wrap —
                                                     // which is also what `exprExpect` already
                                                     // told the argument it would be.
                                                     || (isNamed && not (List.isEmpty (freeVars vt)))
                                                 | _ -> false)
                                         (if wrap then
                                            (match prune pty with
                                             | TCon ("Option", [ inner ]) -> unifyArg off inner vt
                                             | _ -> ())
                                            vecAdd built pty
                                          else
                                            vecAdd built vt)
                                         vecAdd spec
                                             ((if wrap then (if isNamed then "S" else "s")
                                               else (if isNamed then "P" else "p")) + string k)
                                     | None ->
                                         if i >= firstOpt then
                                             vecAdd built pty
                                             vecAdd spec "n"
                                         else ok <- false)
                                 if ok then
                                     unifyArg off pt
                                         (match vecToList built with
                                          | [ one ] -> one
                                          | many -> TTuple many)
                                     // KEYED AT THE ARGUMENTS, not at `off`.
                                     // `off` is the head's FIRST TOKEN, and in
                                     // `C().H(x, t = 8)` the inner `C()` is an
                                     // application whose head starts at that
                                     // same token — so both nodes found this
                                     // marker, and the inner one then indexed
                                     // slot 1 of its own (empty) argument list
                                     // and CRASHED the compiler. The argument
                                     // node belongs to exactly one call.
                                     vecAdd fieldOwnersRaw
                                         (argOff, "$call:" + String.concat "," (vecToList spec))
                                     funTy <- rt
                                     handled <- true
                             | _ -> ())
                        | _ -> ())
                     let mutable firstArg = true
                     let mutable firstArgTy = None
                     for a in (if handled then [] else args) do
                         if isExprish a.NodeKind then
                             (match prune funTy with
                              | TFun (pt, _) -> exprExpect <- Some pt
                              | _ -> exprExpect <- None)
                             let already =
                                 match demandArg, Green.firstTokenWhere (fun _ -> true) (GNode a) with
                                 | Some (o, t), Some at when o = at.Offset -> Some t
                                 | _ -> None
                             let argTy =
                                 match already with
                                 | Some t -> t
                                 | None -> exprType (GNode a)
                             exprExpect <- None
                             if firstArg then
                                 firstArgTy <- Some argTy
                                 firstArg <- false
                             let res = st.Fresh ()
                             // decompose first so a subclass argument can widen
                             (match prune funTy with
                              | TFun (pt, rt) ->
                                  // `File.ReadAllTextSafe file` against
                                  // `(string * int option)`: the parameters
                                  // the call left off take their declared
                                  // types, and Lower passes None for each
                                  let supplied =
                                      match prune argTy with
                                      | TTuple ys -> ys
                                      | one -> [ one ]
                                  // the sig record may be unavailable for a
                                  // cross-file member; the parameter tuple
                                  // itself names the trailing optionals
                                  let omitHere =
                                      if omittable > 0 then omittable
                                      else
                                          match prune pt with
                                          | TTuple ps2 ->
                                              ps2 |> List.rev
                                              |> List.takeWhile (fun p2 ->
                                                  match prune p2 with
                                                  | TCon ("Option", _) -> true
                                                  | _ -> false)
                                              |> List.length
                                          | _ -> 0
                                  (match prune pt with
                                   | TTuple ps when
                                          omitHere > 0
                                          && List.length supplied <= List.length ps
                                          && List.length ps - List.length supplied <= omitHere ->
                                       let have = List.length supplied
                                       let need = List.length ps
                                       let firstOpt = need - omitHere
                                       // an optional parameter may be given
                                       // its VALUE rather than an option, and
                                       // F# wraps it — but `?x = e` passes the
                                       // option straight through, so only wrap
                                       // where the option itself does not fit
                                       let wraps =
                                           supplied
                                           |> List.mapi (fun i x -> i, x)
                                           |> List.filter (fun (i, x) ->
                                               i >= firstOpt
                                               && (match prune (List.item i ps) with
                                                   | TCon ("Option", [ inner ]) ->
                                                       (Types.unifyTrial false (List.item i ps) x).IsSome
                                                       && (Types.unifyTrial false inner x).IsNone
                                                   | _ -> false))
                                           |> List.map fst
                                       let filled =
                                           supplied
                                           |> List.mapi (fun i x ->
                                               if List.contains i wraps then List.item i ps else x)
                                       vecAdd fieldOwnersRaw
                                           (off, "$optargs:" + string (need - have) + ":"
                                                 + String.concat "," (List.map (fun i -> string i) wraps))
                                       unifyArg argOff pt (TTuple (filled @ List.skip have ps))
                                       for i in wraps do
                                           (match prune (List.item i ps) with
                                            | TCon ("Option", [ inner ]) ->
                                                unifyArg argOff inner (List.item i supplied)
                                            | _ -> ())
                                   | _ -> unifyArg argOff pt argTy)
                                  unifyAt off res rt
                              | _ -> unifyAt off funTy (TFun (argTy, res)))
                             funTy <- res
                     // prefer an array-typed result (Array.create), else an
                     // array-typed first argument (Array.pin/unpin)
                     (match prune funTy, firstArgTy |> Option.map prune with
                      | TCon ("array", _), _ -> vecAdd arrKindsRaw (off, funTy)
                      | _, Some (TCon ("array", _) as at) -> vecAdd arrKindsRaw (off, at)
                      | _ -> vecAdd arrKindsRaw (off, funTy))
                     funTy
                 | [] -> st.Fresh ())
            | BinaryExpr ->
                (match nodesOf n, tokensOf n with
                 // `a +++ b` where `+++` is a BINDING: resolution recorded
                 // the operator like any other use, so it is an application
                 // and not a primitive
                 | [ l; r ], [ op ] when
                        (dictTryFind useDefs op.Offset).IsSome
                        // a symbol the CLASS layer owns keeps its dispatch:
                        // `/` is `Div.(/)`, chosen by the operand type, and a
                        // class declares it exactly as a binding would
                        && (Classes.operatorClass op.Text).IsNone ->
                     let fnTy =
                         match dictTryFind useDefs op.Offset with
                         | Some d -> (match instantiateFor d with Some (t, _) -> t | None -> st.Fresh ())
                         | None -> st.Fresh ()
                     let lt = exprType (GNode l)
                     let rt = exprType (GNode r)
                     let res = st.Fresh ()
                     unifyAt op.Offset fnTy (TFun (lt, TFun (rt, res)))
                     res
                 | [ l; r ], [ op ] ->
                     // the target of an assignment is the CELL, not what it
                     // holds: `location <- v` writes through the byref
                     if opClass op.Text = "assign" then noDeref <- true
                     let lt = exprType (GNode l)
                     noDeref <- false
                     // an assignment says what its right-hand side must be,
                     // and a call on that side needs to hear it BEFORE its
                     // arguments are typed
                     if opClass op.Text = "assign" then exprExpect <- Some lt
                     let rt = exprType (GNode r)
                     exprExpect <- None
                     // captured HERE: inside the arms below `r` is rebound to a
                     // result TYPE, so the operand nodes are out of reach there
                     let lOff = nodeOff op.Offset l
                     let rOff = nodeOff op.Offset r
                     (match opClass op.Text with
                      | "arith" | "cmp" | "bits" -> vecAdd opKindsRaw (op.Offset, lt)
                      | _ -> ())
                     (match opClass op.Text with
                      | "logic" ->
                          unifyAt op.Offset lt tBool
                          unifyAt op.Offset rt tBool
                          tBool
                      | "range" ->
                          // `a .. b` in VALUE position denotes the list of
                          // its elements, for ANY countable ordered element.
                          // A STEPPED range's inner `..` already produced the
                          // list, so its element is the shared one. The
                          // element travels in the instantiation channel so
                          // lowering can specialize the materializer.
                          let elem =
                              // blame the UPPER bound: `1 .. "s"` takes its
                              // element from the lower one, so the second is
                              // the operand that disagrees
                              match prune lt with
                              | TCon ("list", [ e ]) ->
                                  unifyAt rOff e rt
                                  e
                              | _ ->
                                  unifyAt rOff lt rt
                                  lt
                          // constrain only a CONCRETE element: a variable
                          // resolves per stamp inside RangeOps.Seq, and a
                          // wanted here would numeric-default a generic
                          // wrapper's parameter to int behind its back
                          // ... and only when the classes exist at all: the
                          // dogfooding gate infers with an EMPTY prelude,
                          // where a constraint could never be discharged
                          (match prune elem with
                           | TVar _ -> ()
                           // a char range is ordinal: the inline builder
                           // steps it as a raw scalar, no instances needed
                           | TCon ("char", []) -> ()
                           | _ when (dictTryFind classes.Classes "Num").IsNone -> ()
                           | _ ->
                               // stepping needs One and subtraction, nothing
                               // integral — float ranges step by 1.0, as F#
                               addWanted op.Offset { Class = "Num"; Args = [ elem ]; Assoc = [] }
                               addWanted op.Offset { Class = "Ordered"; Args = [ elem ]; Assoc = [] }
                               solveWanted ())
                          vecAdd instRaw (op.Offset, [ elem ])
                          TCon ("list", [ elem ])
                      | "cmp" ->
                          // comparison stays homogeneous; what the class adds
                          // is that a body generic in the operand type gets
                          // stamped, instead of silently running the integer
                          // comparison at every type
                          unifyAt op.Offset lt rt
                          // EQUALITY has no class (it is structural), so the
                          // class branch below never records its operand
                          // type — and without a type name the backend has
                          // to fall back to the structural walk even where
                          // the operand is an enum-like union or a scalar.
                          // Record it here: homogeneous by the unify above.
                          // ONLY an argument-free type constructor: a
                          // generic one (SetLinked<'K>, StructTuple2<..>)
                          // would put a new instantiation name into the
                          // operator, and stamping reads those — which
                          // renamed stamped records out from under their
                          // callers. Arg-free names (NodeKind, TokenKind)
                          // are exactly what the backend can exploit.
                          if op.Text = "=" || op.Text = "<>" then
                              (match prune lt with
                               | TCon (_, []) -> vecAdd opTypesRaw (op.Offset, lt)
                               | _ -> ())
                          (match Classes.operatorClass op.Text with
                           | Some cls when (dictTryFind classes.Classes cls).IsSome ->
                               let c = { Class = cls; Args = [ lt ]; Assoc = [] }
                               addWanted op.Offset c
                               vecAdd pendingClassUses (op.Offset, Classes.operatorMemberName op.Text, c, false, [])
                               vecAdd opTypesRaw (op.Offset, lt)
                               solveWanted ()
                           | _ -> ())
                          tBool
                      | "arith" ->
                          // an operator is a class member: the operand pair
                          // selects the instance, and the result is whatever
                          // that instance says it is
                          (match Classes.operatorClass op.Text with
                           | Some cls when (dictTryFind classes.Classes cls).IsSome ->
                               let cd = (dictTryFind classes.Classes cls).Value
                               // a two-parameter class (Add) takes the operand
                               // PAIR and yields its associated Result; a
                               // one-parameter one (`**` through Floating) is
                               // homogeneous and closed
                               let res = st.Fresh ()
                               let c =
                                   if cd.Params.Length = 1 then
                                       unifyAt op.Offset lt rt
                                       unifyAt op.Offset res lt
                                       { Class = cls; Args = [ lt ]; Assoc = [] }
                                   else { Class = cls; Args = [ lt; rt ]; Assoc = [ "Result", res ] }
                               addWanted op.Offset c
                               // if this resolves to an instance with a body,
                               // the operator IS a call to it
                               vecAdd pendingClassUses (op.Offset, Classes.operatorMemberName op.Text, c, false, [])
                               // solve eagerly: with one operand known the
                               // choice is often already forced, and fixing
                               // it here keeps later inference honest
                               solveWanted ()
                               vecAdd opTypesRaw (op.Offset, lt)
                               res
                           | _ ->
                               unifyAt op.Offset lt rt
                               lt)
                      | "bits" ->
                          // F#: `&&&`/`|||`/`^^^` are same-type; the shift
                          // operators take an int distance and keep the type
                          if op.Text = "<<<" || op.Text = ">>>" then
                              unifyAt op.Offset rt tInt
                              lt
                          else
                              unifyAt op.Offset lt rt
                              lt
                      | "cons" ->
                          unifyAt op.Offset rt (tList lt)
                          rt
                      | "append" ->
                          unifyAt op.Offset lt rt
                          lt
                      | "pipe" ->
                          // decompose first, so the piped value may WIDEN to
                          // the parameter (a list into a seq)
                          let res = st.Fresh ()
                          (match prune rt with
                           | TFun (pt, rt2) ->
                               unifyArg op.Offset pt lt
                               unifyAt op.Offset res rt2
                           | _ -> unifyAt op.Offset rt (TFun (lt, res)))
                          res
                      | "pipe2" | "pipe3" ->
                          // `(a, b) ||> f` is `f a b`: the left is a tuple,
                          // the right a curried function over its elements
                          let arity = if opClass op.Text = "pipe2" then 2 else 3
                          let elems = List.init arity (fun _ -> st.Fresh ())
                          let res = st.Fresh ()
                          unifyAt op.Offset lt (TTuple elems)
                          unifyAt op.Offset rt (List.foldBack (fun e acc -> TFun (e, acc)) elems res)
                          res
                      | "pipeBack" ->
                          let res = st.Fresh ()
                          (match prune lt with
                           | TFun (pt, lt2) ->
                               unifyArg op.Offset pt rt
                               unifyAt op.Offset res lt2
                           | _ -> unifyAt op.Offset lt (TFun (rt, res)))
                          res
                      | "compose" | "composeBack" ->
                          // f >> g : the output of one feeds the other. Same
                          // decomposition as a pipe, so an argument may widen
                          let a = st.Fresh ()
                          let b = st.Fresh ()
                          let c = st.Fresh ()
                          let first, second = (if opClass op.Text = "compose" then lt, rt else rt, lt)
                          unifyAt op.Offset first (TFun (a, b))
                          unifyAt op.Offset second (TFun (b, c))
                          TFun (a, c)
                      | "assign" ->
                          // the RHS must fit the target — like an argument,
                          // so a list may still widen into a seq-typed cell.
                          // Without this, `inner <- Some e` constrained
                          // NOTHING and the payload stayed unknown forever
                          // the tie is what lets an option CELL learn its
                          // payload (`inner <- Some e`) — but ONLY for a
                          // plain variable target. A dot target can resolve
                          // to a SETTER shape the dot machinery still
                          // mistypes, and unifying through that poisons the
                          // value's type far from the assignment
                          // an ARRAY index target is safe for the same reason
                          // a variable is: the target type IS the element
                          // type, so `a.[i] <- x` is what tells a generic
                          // element what it holds
                          let isArrayIndex =
                              l.NodeKind = DotExpr
                              && (nodesOf l |> List.exists (fun m -> m.NodeKind = ListExpr))
                              && (match Green.firstTokenWhere (fun _ -> true) (GNode l) with
                                  | Some t -> (dictTryFind arrIndexTargets t.Offset).IsSome
                                  | None -> false)
                          // a RECORD FIELD target is safe for the same reason
                          // again: its type is the declared field type, and
                          // the store has to fit it. Leaving it out is how
                          // `r.Slots <- Array.zeroCreate n` (Slots : int[])
                          // built a UNIFORM array — nothing pinned the
                          // element type, so the write and every later read
                          // disagreed about the representation
                          let isRecordField =
                              l.NodeKind = DotExpr
                              && not isArrayIndex
                              // an INDEXED target is never a field write: the
                              // last identifier of `image.[p.X, p.Y]` is the Y
                              // INSIDE the brackets, and `p.Y` was then
                              // reported as an immutable field being assigned
                              && not (nodesOf l |> List.exists (fun m -> m.NodeKind = ListExpr))
                              && (match Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode l) with
                                  | Some t -> (dictTryFind recordFieldTargets t.Offset).IsSome
                                  | None -> false)
                          // `p <- v` where p is a BYREF: the write goes
                          // through the cell, and what it must fit is the
                          // cell's CONTENT. Recorded under the target's own
                          // offset as a field owner, which is what lowering
                          // reads to emit the store.
                          let byrefTarget =
                              if l.NodeKind <> IdentExpr then None
                              else
                                  match prune lt with
                                  | TCon ("ByRefCell", [ inner ]) ->
                                      (match Green.firstTokenWhere (fun t -> t.Kind = Ident) (GNode l) with
                                       | Some t -> Some (t.Offset, inner)
                                       | None -> None)
                                  | _ -> None
                          (match byrefTarget with
                           | Some (off, inner) ->
                               vecAdd fieldOwnersRaw (off, "ByRefCell")
                               unifyArg rOff inner rt
                           | None -> ())
                          // an INDEXER target ties the same way: `set_Item`'s
                          // value parameter is the getter's result type
                          let isIndexer =
                              l.NodeKind = DotExpr
                              && (nodesOf l |> List.exists (fun m -> m.NodeKind = ListExpr))
                              && (match Green.firstTokenWhere (fun _ -> true) (GNode l) with
                                  | Some t -> (dictTryFind indexerTargets t.Offset).IsSome
                                  | None -> false)
                          if op.Text = "<-" && byrefTarget.IsNone
                             && (l.NodeKind = IdentExpr || isArrayIndex || isIndexer || isRecordField) then
                              unifyArg rOff lt rt
                          // assignability. A plain ident target must be a
                          // `let mutable`; a record/val field target must be
                          // declared `mutable`. Silence here compiled
                          // `x <- 2` against an immutable binding and the
                          // write vanished or corrupted.
                          (if op.Text = "<-" && byrefTarget.IsNone && l.NodeKind = IdentExpr then
                              match Green.firstTokenWhere (fun t -> t.Kind = Ident) (GNode l) with
                              | Some t ->
                                  (match dictTryFind useDefs t.Offset with
                                   | Some d when d.Path = path && not ((dictTryFind mutableLets d.Offset).IsSome) ->
                                       vecAdd diags (t.Offset, "'" + t.Text + "' is not mutable")
                                   | _ -> ())
                              | None -> ())
                          // a dotted target whose dot PARKED is not known to be
                          // a field yet: keep it for the end, where the check
                          // below runs once the dot is placed (only a DATA
                          // field records an owner, so a setter never trips it)
                          (if op.Text = "<-" && byrefTarget.IsNone && not isRecordField
                              && l.NodeKind = DotExpr && not isArrayIndex && not isIndexer
                              && not (nodesOf l |> List.exists (fun m -> m.NodeKind = ListExpr)) then
                              match Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode l) with
                              | Some t -> vecAdd pendingMutChecks (t.Offset, t.Text)
                              | None -> ())
                          (if op.Text = "<-" && isRecordField then
                              match Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode l) with
                              | Some t ->
                                  (match dictTryFind recordFieldOwnerAt t.Offset with
                                   | Some tn when not ((dictTryFind fields ("$mut:" + tn + "." + t.Text)).IsSome) ->
                                       vecAdd diags (t.Offset, "the field '" + t.Text + "' of " + tn + " is not mutable")
                                   | Some _ -> ()
                                   | None -> vecAdd pendingMutChecks (t.Offset, t.Text))
                              | None -> ())
                          tUnit
                      | _ ->
                          // `a >>>> b` where `>>>>` is a STATIC MEMBER of an
                          // operand's type — F#'s custom operator members.
                          // Neither a binding nor a class-owned symbol, so
                          // find `(op)` on the left operand's head type (then
                          // the right's) and type the use as a call to it;
                          // the owner rides memberSites for lowering.
                          let mname = "(" + op.Text + ")"
                          let ownerOf (t : Type) : string option =
                              match prune t with
                              | TCon (tn, _) when (dictTryFind fields (tn + "." + mname)).IsSome -> Some tn
                              | _ -> None
                          (match (match ownerOf lt with Some o -> Some o | None -> ownerOf rt) with
                           | Some tn ->
                               let fi = (dictTryFind fields (tn + "." + mname)).Value
                               let subst = dictNew<int, Type> ()
                               for pv in fi.Params do dictSet subst (prunedId pv) (st.Fresh ())
                               for qv in fi.Quantified do dictSet subst (prunedId qv) (st.Fresh ())
                               for fv in freeVars fi.FieldType do
                                   if (dictTryFind subst (prunedId fv)).IsNone then
                                       dictSet subst (prunedId fv) (st.Fresh ())
                               let res = st.Fresh ()
                               (match prune (substVars subst fi.FieldType) with
                                | TFun (d, r) ->
                                    (match prune d, prune r with
                                     | TTuple [ a; b ], _ ->
                                         unifyArg lOff a lt
                                         unifyArg rOff b rt
                                         unifyAt op.Offset res r
                                     | a, TFun (b, r2) ->
                                         unifyArg lOff a lt
                                         unifyArg rOff b rt
                                         unifyAt op.Offset res r2
                                     | a, r2 ->
                                         unifyArg lOff a lt
                                         unifyAt op.Offset res r2)
                                | _ -> ())
                               addMemberSite (op.Offset, tn)
                               res
                           | None -> st.Fresh ()))
                 | _ ->
                     for m in nodesOf n do exprType (GNode m) |> ignore
                     st.Fresh ())
            | PrefixExpr ->
                // `&x` forwards the CELL; everything else reads through it
                let isAddr =
                    match tokensOf n |> List.tryHead with
                    | Some t -> t.Text = "&"
                    | None -> false
                let inner =
                    nodesOf n |> List.filter (fun m -> isExprish m.NodeKind)
                    |> List.map (fun m ->
                        if isAddr then noDeref <- true
                        let t = exprType (GNode m)
                        noDeref <- false
                        t)
                (match tokensOf n |> List.tryHead with
                 | Some t when t.Text = "not" ->
                     (match inner with
                      | [ i ] ->
                          unifyAt t.Offset i tBool
                          tBool
                      // `not` with nothing to negate is the FUNCTION
                      | _ -> TFun (tBool, tBool))
                 | Some t when t.Text = "yield" ->
                     // `yield!` lexes as `yield` then `!`, and its operand is
                     // a whole COLLECTION rather than one element
                     let isBang =
                         tokensOf n |> List.exists (fun t2 -> t2.Kind = Operator && t2.Text = "!")
                     (match inner with
                      | [ i ] -> dictSet compYieldAt t.Offset (i, isBang)
                      | _ -> ())
                     st.Fresh ()
                 | Some t when t.Text = "assert" ->
                     (match inner with
                      | [ i ] -> unifyAt t.Offset i tBool
                      | _ -> ())
                     tUnit
                 | Some t when t.Text = "&" ->
                     // record which kind this is: forwarding an existing
                     // cell, or taking the address of a LOCATION, which the
                     // call site has to copy in and out around the call
                     (match inner with
                      | [ i ] ->
                          (match prune i with
                           | TCon ("ByRefCell", _) -> vecAdd fieldOwnersRaw (t.Offset, "ByRefCell")
                           | _ -> vecAdd fieldOwnersRaw (t.Offset, "ByRefCopy"))
                      | _ -> ())
                     // `&x` for a byref argument. Forwarding a byref
                     // parameter (`f (key, &value)` where value is already
                     // one) hands the SAME cell on; anything else is a
                     // location whose cell the call site makes.
                     (match inner with
                      | [ i ] ->
                          (match prune i with
                           | TCon ("ByRefCell", _) -> i
                           | other -> TCon ("ByRefCell", [ other ]))
                      | _ -> st.Fresh ())
                 | Some t when t.Text = "!" ->
                     // `!x` reads through a ref cell: operand ByRefCell<'a>,
                     // result 'a (the deref itself is lowered as .Value)
                     (match inner with
                      | [ i ] ->
                          let a = st.Fresh ()
                          unifyAt t.Offset i (TCon ("ByRefCell", [ a ]))
                          a
                      | _ -> st.Fresh ())
                 | Some t when t.Text = "~~~" ->
                     // bitwise complement keeps its operand's integer type
                     (match inner with
                      | [ i ] -> i
                      | _ -> tInt)
                 | Some t when t.Text = "new" ->
                     // `new X(args)` IS `X(args)`; the inner application was
                     // typed above, and dropping it for a fresh var left every
                     // `new`-built enumerator with an unknown type
                     (match inner with
                      | [ i ] -> i
                      | _ -> st.Fresh ())
                 | Some t when t.Text = "-" || t.Text = "+" ->
                     (match inner with
                      | [ i ] ->
                          vecAdd opKindsRaw (t.Offset, i)
                          if t.Text = "-" && (dictTryFind classes.Classes "Neg").IsSome then
                              let c = { Class = "Neg"; Args = [ i ]; Assoc = [] }
                              addWanted t.Offset c
                              vecAdd pendingClassUses (t.Offset, Classes.operatorMemberName "~-", c, false, [])
                              vecAdd opTypesRaw (t.Offset, i)
                              solveWanted ()
                          i
                      | _ -> st.Fresh ())
                 | _ -> st.Fresh ())
            | QuoteExpr ->
                // Type the BODY like any other expression — that is what makes
                // the quoted code resolve, report its own errors and hover. The
                // quotation itself denotes code, not the value the body would
                // produce.
                // the quotation is Code<'t> where 't is what the body produces
                let bodyTy =
                    n.Children
                    |> List.choose (fun c ->
                        match c with
                        | GNode m when isExprish m.NodeKind -> Some (exprType (GNode m))
                        | _ -> None)
                    |> List.tryHead
                TCon ("Code", [ (match bodyTy with Some t -> t | None -> st.Fresh ()) ])
            | SpliceExpr ->
                let hole = st.Fresh ()
                // `%x` splices code in, so `x` must denote code; what the
                // spliced fragment evaluates to is not known here, so the hole
                // takes a fresh variable and the surrounding quote still checks
                n.Children
                |> List.iter (fun c ->
                    match c with
                    | GNode m when isExprish m.NodeKind ->
                        let t = exprType (GNode m)
                        let off = match tokensOf n |> List.tryHead with Some tk -> tk.Offset | None -> 0
                        // `%x` fills a hole of type 'a, and x must be Code<'a>
                        unifyAt off t (TCon ("Code", [ hole ]))
                    | _ -> ())
                hole
            | ParenExpr ->
                let vars = dictNew<string, Type> ()
                // the ascription is read FIRST: `({ ... } : T)` hands T to
                // the inner expression as its expectation, which is what
                // lets an annotated record literal pick the annotated type
                let ascribed =
                    nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind)
                    |> Option.map (typeFromNode vars)
                let inner =
                    n.Children
                    |> List.filter (fun c -> match c with GNode m -> isExprish m.NodeKind | _ -> false)
                    // parentheses pass the expectation through: `(a, b)` as
                    // an argument is a ParenExpr wrapping the tuple
                    |> List.map (fun m ->
                        exprExpect <- (match ascribed with Some a -> Some a | None -> expected)
                        let t = exprType m
                        exprExpect <- None
                        t)
                match inner, ascribed with
                | [], _ when (tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text <> ":")) ->
                    // an operator SECTION `(+)`: the operator as a function.
                    // Typed exactly as its infix use would be, against two
                    // fresh operands — same class wanted, same markers, so
                    // lowering and stamping treat the body like any infix use
                    let op = tokensOf n |> List.find (fun t -> t.Kind = Operator && t.Text <> ":")
                    let lt = st.Fresh ()
                    let rt = st.Fresh ()
                    (match opClass op.Text with
                     | "arith" | "cmp" | "bits" -> vecAdd opKindsRaw (op.Offset, lt)
                     | _ -> ())
                    (match opClass op.Text with
                     | "logic" ->
                         unifyAt op.Offset lt tBool
                         unifyAt op.Offset rt tBool
                         TFun (tBool, TFun (tBool, tBool))
                     | "cmp" ->
                         unifyAt op.Offset lt rt
                         (match Classes.operatorClass op.Text with
                          | Some cls when (dictTryFind classes.Classes cls).IsSome ->
                              let c = { Class = cls; Args = [ lt ]; Assoc = [] }
                              addWanted op.Offset c
                              vecAdd pendingClassUses (op.Offset, Classes.operatorMemberName op.Text, c, false, [])
                              vecAdd opTypesRaw (op.Offset, lt)
                          | _ -> ())
                         TFun (lt, TFun (rt, tBool))
                     | "arith" ->
                         (match Classes.operatorClass op.Text with
                          | Some cls when (dictTryFind classes.Classes cls).IsSome ->
                              let cd = (dictTryFind classes.Classes cls).Value
                              let res = st.Fresh ()
                              let c =
                                  if cd.Params.Length = 1 then
                                      unifyAt op.Offset lt rt
                                      unifyAt op.Offset res lt
                                      { Class = cls; Args = [ lt ]; Assoc = [] }
                                  else { Class = cls; Args = [ lt; rt ]; Assoc = [ "Result", res ] }
                              addWanted op.Offset c
                              vecAdd pendingClassUses (op.Offset, Classes.operatorMemberName op.Text, c, false, [])
                              vecAdd opTypesRaw (op.Offset, lt)
                              TFun (lt, TFun (rt, res))
                          | _ ->
                              unifyAt op.Offset lt rt
                              TFun (lt, TFun (rt, lt)))
                     | "bits" ->
                         if op.Text = "<<<" || op.Text = ">>>" then
                             unifyAt op.Offset rt tInt
                         else unifyAt op.Offset lt rt
                         TFun (lt, TFun (rt, lt))
                     | "cons" ->
                         unifyAt op.Offset rt (tList lt)
                         TFun (lt, TFun (rt, rt))
                     | "append" ->
                         unifyAt op.Offset lt rt
                         TFun (lt, TFun (rt, lt))
                     | _ -> st.Fresh ())
                | [], _ -> tUnit
                | [ t ], Some a -> unify t a |> ignore; t
                | [ t ], None -> t
                | many, _ -> List.last many
            | TupleExpr ->
                let want = expected
                // an expected TUPLE hands each element its own expectation —
                // this is what lets `f ({ ... }, { ... })` disambiguate the
                // record literals by the parameter types
                let elemWants =
                    match want with
                    | Some w ->
                        (match prune w with
                         | TTuple ws -> ws |> List.map Some
                         | _ -> [])
                    | None -> []
                let elemNodes =
                    n.Children
                    |> List.filter (fun c -> match c with GNode m -> isExprish m.NodeKind | _ -> false)
                let elems =
                    elemNodes
                    |> List.mapi (fun i m ->
                        exprExpect <-
                            (if List.length elemWants = List.length elemNodes
                             then List.item i elemWants
                             else None)
                        let t = exprType m
                        exprExpect <- None
                        (if List.length elemWants = List.length elemNodes then
                            match List.item i elemWants with
                            | Some w ->
                                let eoff =
                                    match Green.tokens m |> List.tryHead with
                                    | Some tk -> tk.Offset
                                    | None -> 0
                                // an element widening to obj is boxed, same as
                                // a list item or a record field value
                                (if isObjTy w && isRawScalarTy t then
                                     vecAdd fieldOwnersRaw (eoff, "$boxobj"))
                                // and it is checked HERE, at the element, so a
                                // mismatch blames `(1, "s")`'s string rather
                                // than the opening paren
                                if eoff <> 0 then unifyArg eoff w t
                            | None -> ())
                        t)
                (match want with
                 | Some w ->
                     (match prune w with
                      | TCon (sn, args) when
                             sn.StartsWith "StructTuple" && List.length args = List.length elems ->
                          // marked in the owner channel, where lowering reads
                          // a struct tuple's instantiated name
                          List.iter2 (fun a e -> unify a e |> ignore) args elems
                          (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                           | Some t -> vecAdd pendingOwners (t.Offset, TCon (sn, args))
                           | None -> ())
                          TCon (sn, args)
                      | _ -> TTuple elems)
                 | None -> TTuple elems)
            | ListExpr ->
                let elem = st.Fresh ()
                // An expected list type fixes the ELEMENT before the items are
                // typed: `let xs : obj list = [ 1; 2 ]` types each item
                // against obj, which is how F# converts them. A list is
                // INVARIANT, so widening the whole list afterwards is not
                // available — `obj list` and `int list` share a constructor
                // and never subsume.
                (match expected with
                 | Some et ->
                     (match prune et with
                      | TCon ("list", [ e ]) -> unify elem e |> ignore
                      | _ -> ())
                 | None -> ())
                let rec addItems (m : GreenNode) =
                    if m.NodeKind = BlockExpr then
                        for c in nodesOf m do addItems c
                    elif m.NodeKind = LetDecl || m.NodeKind = ForExpr || m.NodeKind = WhileExpr then
                        exprType (GNode m) |> ignore
                        // a comprehension item types as UNIT, so its element
                        // type has to come from what it YIELDS — otherwise
                        // the list's element stayed free and a class
                        // constraint on it (`List.sum`) had nothing to
                        // dispatch on
                        unifyYields m elem
                    elif isExprish m.NodeKind then
                        let off = match Green.firstTokenWhere (fun _ -> true) (GNode m) with Some t -> t.Offset | None -> 0
                        // a RANGE item splices: `[ a .. b ]` is the range's
                        // own list, not a list holding one
                        let isRange =
                            m.NodeKind = BinaryExpr
                            && (m.Children |> List.exists (fun c ->
                                    match c with
                                    | GToken t2 -> t2.Kind = Operator && t2.Text = ".."
                                    | _ -> false))
                        // the ELEMENT type is the target: `[ 1; 2 ] : obj list`
                        let ity = exprType (GNode m)
                        if isRange then unifyArg off (tList elem) ity
                        else
                            if isObjTy elem && isRawScalarTy ity then
                                vecAdd fieldOwnersRaw (off, "$boxobj")
                            unifyArg off elem ity
                for m in nodesOf n do addItems m
                tList elem
            | LambdaExpr ->
                let pats = nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind)
                let lvars = dictNew<string, Type> ()
                let paramTys = pats |> List.map (patType lvars)
                // Tie the parameters to what the context asks for BEFORE the
                // body is typed. Otherwise they are still variables while it
                // runs, and a pattern inside it cannot tell a struct tuple
                // from a reference one — which is what `(fun left self right
                // -> match left, right with | ValueSome(_, l), ...)` needs.
                (match expected with
                 | Some w ->
                     let rec tie (ps : Type list) (t : Type) =
                         match ps, prune t with
                         | p :: rest, TFun (dom, res) ->
                             unify p dom |> ignore
                             tie rest res
                         | _ -> ()
                     tie paramTys w
                 | None -> ())
                let body =
                    nodesOf n |> List.filter (fun m -> isExprish m.NodeKind)
                    |> List.map (fun m -> exprType (GNode m))
                let resT = match List.tryLast body with Some t -> t | None -> tUnit
                List.foldBack (fun p acc -> TFun (p, acc)) paramTys resT
            | IfExpr ->
                let exprs = nodesOf n |> List.filter (fun m -> isExprish m.NodeKind)
                (match exprs with
                 | cond :: rest ->
                     let condOff =
                         match Green.firstTokenWhere (fun _ -> true) (GNode cond) with
                         | Some t -> t.Offset | None -> 0
                     unifyAt condOff (exprType (GNode cond)) tBool
                     // an elif continuation nests as a child IfExpr and
                     // completes the chain just like `else` does
                     let hasElse =
                         (tokensOf n |> List.exists (fun t -> t.Text = "else"))
                         || (rest |> List.exists (fun m -> m.NodeKind = IfExpr))
                     let branchTys = rest |> List.map (fun m -> exprType (GNode m))
                     (match branchTys with
                      | [] -> tUnit
                      | [ one ] -> if hasElse then one else tUnit
                      | first :: others ->
                          if hasElse then
                              // blame the BRANCH that disagrees, not the `if`:
                              // `if c then 1 else "s"` is wrong at the string
                              let branchNodes = match rest with _ :: t -> t | [] -> []
                              others
                              |> List.iteri (fun i o ->
                                  let off =
                                      match List.tryItem i branchNodes with
                                      | Some bn ->
                                          (match Green.firstTokenWhere (fun _ -> true) (GNode bn) with
                                           | Some t -> t.Offset
                                           | None -> 0)
                                      | None ->
                                          (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                                           | Some t -> t.Offset
                                           | None -> 0)
                                  unifyAt off first o)
                              first
                          else tUnit)
                 | [] -> st.Fresh ())
            | TryExpr when
                    n.Children
                    |> List.exists (fun c ->
                        match c with
                        | GToken t -> t.Kind = Keyword && t.Text = "finally"
                        | _ -> false) ->
                // `try B finally F`: the value is B's and F is run for its
                // effect only, so it must NOT unify with the result
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ b; f ] ->
                     let r = exprType (GNode b)
                     exprType (GNode f) |> ignore
                     r
                 | [ b ] -> exprType (GNode b)
                 | ms ->
                     for m in ms do exprType (GNode m) |> ignore
                     st.Fresh ())
            | TryExpr ->
                let result = st.Fresh ()
                let exnTy = TCon ("exn", [])
                for c in nodesOf n do
                    if c.NodeKind = MatchClause then
                        let cvars = dictNew<string, Type> ()
                        for m in nodesOf c do
                            if isPatKind m.NodeKind then
                                inClausePat <- true
                                let pt = patType cvars m
                                inClausePat <- false
                                unify pt exnTy |> ignore
                        let bodies = nodesOf c |> List.filter (fun m -> isExprish m.NodeKind)
                        (match List.tryLast bodies with
                         | Some b -> unify (exprType (GNode b)) result |> ignore
                         | None -> ())
                    elif isExprish c.NodeKind then
                        unify (exprType (GNode c)) result |> ignore
                result
            | MatchExpr ->
                let scrutTy =
                    nodesOf n
                    |> List.tryFind (fun m -> m.NodeKind <> MatchClause && isExprish m.NodeKind)
                    |> Option.map (fun m -> exprType (GNode m))
                let scrut = match scrutTy with Some t -> t | None -> st.Fresh ()
                let result = st.Fresh ()
                // `function` has no scrutinee written: it IS the function
                let isFunctionForm = scrutTy.IsNone
                // for the incomplete-match warning, judged once types settle
                // blamed where F# blames FS0025: the matched EXPRESSION (the
                // keyword for `function`, which has none)
                let blame =
                    match nodesOf n |> List.tryFind (fun m -> m.NodeKind <> MatchClause && isExprish m.NodeKind) with
                    | Some sc -> Green.firstTokenWhere (fun _ -> true) (GNode sc)
                    | None -> tokensOf n |> List.tryHead
                (match blame with
                 | Some kw ->
                     let clauses =
                         nodesOf n
                         |> List.filter (fun c -> c.NodeKind = MatchClause)
                         |> List.map (fun c ->
                             (nodesOf c |> List.filter (fun m -> isPatKind m.NodeKind)),
                             (tokensOf c |> List.exists (fun t -> t.Kind = Keyword && t.Text = "when")))
                     vecAdd matchSites (kw.Offset, clauses)
                 | None -> ())
                // a GADT match refines PER BRANCH: the clause runs on a
                // trail and rolls back on exit, so `I : int -> E<int>`
                // teaches only its own branch that 'a = int
                let gadtHere =
                    match prune scrut with
                    | TCon (un, _) -> (dictTryFind unionGadt un).IsSome
                    | _ -> false
                for cl in nodesOf n do
                    if cl.NodeKind = MatchClause then
                        let savedTrail = gadtTrail
                        let clauseTrail =
                            if gadtHere then
                                let tr = Types.newTrial ()
                                gadtTrail <- Some tr
                                Some tr
                            else None
                        let pcuMark = vecLen pendingClassUses
                        let barOff = match tokensOf cl |> List.tryHead with Some t -> t.Offset | None -> 0
                        // pattern nodes (before ->) unify with the scrutinee
                        let cvars = dictNew<string, Type> ()
                        let rec isTypeTest (m : GreenNode) =
                            m.NodeKind = TypeTestPat
                            || (m.NodeKind = AsPat
                                && (nodesOf m |> List.exists isTypeTest))
                        let pgMark = vecLen patGivens
                        let psMark = vecLen patSubs
                        for m in nodesOf cl do
                            if isPatKind m.NodeKind then
                                // A `:?` clause states a runtime test, not an
                                // equation: the tested type need not even be
                                // one we have a declaration for. Typing its
                                // binder is enough.
                                inClausePat <- true
                                if isTypeTest m then
                                    patType cvars m |> ignore
                                    inClausePat <- false
                                else
                                    // the scrutinee is what this pattern must
                                    // be, and a comma pattern needs to know
                                    patExpect <- Some scrut
                                    let pt = patType cvars m
                                    patExpect <- None
                                    inClausePat <- false
                                    unifyArg barOff scrut pt
                        // bar-separated ALTERNATIVES (several pattern nodes
                        // in one clause) must bind the same names: a binder
                        // missing from the matching alternative read a local
                        // that nothing ever wrote
                        (let alts = nodesOf cl |> List.filter (fun m -> isPatKind m.NodeKind)
                         if List.length alts > 1 then
                             let nameSet (a : GreenNode) : string list =
                                 Green.tokens (GNode a)
                                 |> List.filter (fun t ->
                                     t.Kind = Ident && t.Text <> "_"
                                     && (dictTryFind defsAt t.Offset).IsSome)
                                 |> List.map (fun t -> t.Text)
                                 |> List.distinct |> List.sort
                             let sets = alts |> List.map nameSet
                             let inter =
                                 sets |> List.reduce (fun a b -> a |> List.filter (fun x -> List.contains x b))
                             let uni = List.concat sets |> List.distinct
                             for nm2 in uni do
                                 if not (List.contains nm2 inter) then
                                     vecAdd diags (barOff, "'" + nm2 + "' is not bound in every alternative of this pattern"))
                        // existential patterns in THIS clause: their
                        // constraints are givens while the body types, and
                        // their fresh args are the clause's skolems
                        (let mutable k = psMark
                         while k < vecLen patSubs do
                             let _, ft, ifc = vecGet patSubs k
                             (match prune ft with
                              | TVar vv -> dictSet subtypeBounds vv.Id ifc
                              | _ -> ())
                             k <- k + 1)
                        let clauseGivens = vecNew<int * string * Constraint> ()
                        (let mutable k = pgMark
                         while k < vecLen patGivens do
                             vecAdd clauseGivens (vecGet patGivens k)
                             k <- k + 1)
                        for po, cn, c in vecToList clauseGivens do
                            vecAdd existMatchRaw (po, cn)
                            for a in c.Args do
                                (match prune a with
                                 | TVar v -> dictSet skolemCases v.Id (po, c.Class)
                                 | _ -> ())
                        let savedGivens = givens
                        (if vecLen clauseGivens > 0 then
                            givens <- givens @ (vecToList clauseGivens |> List.map (fun (_, _, c) -> c)))
                        // body: expr children; when-guard is bool but we keep it loose
                        let bodies = nodesOf cl |> List.filter (fun m -> isExprish m.NodeKind)
                        (match List.tryLast bodies with
                         | Some b ->
                             for extra in bodies do
                                 if not (System.Object.ReferenceEquals (extra, b)) then
                                     exprType (GNode extra) |> ignore
                             // blame the arm's BODY, not its `|`: the clause
                             // that disagrees is wrong at its expression
                             let bodyOff =
                                 match Green.firstTokenWhere (fun _ -> true) (GNode b) with
                                 | Some t -> t.Offset
                                 | None -> barOff
                             unifyAt bodyOff (exprType (GNode b)) result
                         | None -> ())
                        // solve while the clause's givens are in scope —
                        // file-level solving would default the skolems away
                        (if vecLen clauseGivens > 0 then solveWanted ())
                        givens <- savedGivens
                        // a refining clause resolves its class uses NOW,
                        // while the branch equations still hold, and rolls
                        // the equations back
                        (match clauseTrail with
                         | Some tr ->
                             (let mutable k = pcuMark
                              while k < vecLen pendingClassUses do
                                  let offset2, nm2, c2, bn2, qf2 = vecGet pendingClassUses k
                                  resolveClassUse offset2 nm2 c2 bn2 qf2
                                  dictSet classUseConsumed k true
                                  k <- k + 1)
                             Types.undoTrial tr
                         | None -> ())
                        gadtTrail <- savedTrail
                if isFunctionForm then TFun (scrut, result) else result
            | BlockExpr ->
                let mutable last = tUnit
                for m in nodesOf n do
                    last <- exprType (GNode m)
                last
            | LetDecl ->
                letDepth <- letDepth + 1
                let r = inferLet n
                letDepth <- letDepth - 1
                r
            | ObjExpr ->
                // an anonymous class implementing one interface: type its
                // members against a synthetic receiver, yield the interface
                let synth =
                    match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                    | Some t -> "obj@" + string t.Offset
                    | None -> "obj@?"
                let ivars = dictNew<string, Type> ()
                // the enclosing binding's written variables stay visible: a
                // `^T` in the obj-expression's base type IS the enclosing
                // `^T`, and a fresh scope split it into a second quantified
                // variable nothing at the use site ever pinned
                for k, v in dictPairs tyScope do dictSet ivars k v
                let ifaceTy =
                    match nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
                    | Some tn -> typeFromNode ivars tn
                    | None -> st.Fresh ()
                let ifaceName =
                    match prune ifaceTy with
                    | TCon (nm, _) -> nm
                    | _ -> "?"
                let selfTy = TCon (synth, [])
                // members share the INTERFACE's type-variable scope: a
                // `'a` in a member annotation is the interface's `'a`, which
                // the context's unification links to the enclosing binding's
                // — a fresh dict left it dangling, so `compare a b` in an
                // object expression defaulted instead of going class-pending
                for m in nodesOf n do
                    if m.NodeKind = MemberDecl then
                        let wasMember = inMemberBody
                        inMemberBody <- true
                        inferMember (synth + "." + ifaceName) ivars [] selfTy (Some ifaceTy) m
                        inMemberBody <- wasMember
                    // a CLASS base's constructor arguments:
                    // `{ new AbstractReader<'d>(empty) with ... }` — typed
                    // like any expression, so their member accesses resolve
                    elif isExprish m.NodeKind then
                        exprType (GNode m) |> ignore
                ifaceTy
            // `downcast e` / `upcast e`: the target is whatever the context
            // demands, so park the result and read it back once solved
            | StructTupleExpr ->
                // `struct(a, b)` IS the generic struct StructTuple2<'a,'b> —
                // no separate concept, just different syntax
                let rec unwrap (m : GreenNode) =
                    if m.NodeKind = ParenExpr || m.NodeKind = TupleExpr then
                        nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) |> List.collect unwrap
                    else [ m ]
                let elems =
                    nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) |> List.collect unwrap
                let ts = elems |> List.map (fun m -> exprType (GNode m))
                let ty = TCon ("StructTuple" + string ts.Length, ts)
                // like the pattern form: the element types are only settled
                // once the whole file is solved, so naming the instantiation
                // here would freeze a variable that later unification links
                // away — and the stamper's substitution would then miss it
                (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                 | Some t -> vecAdd pendingRecords (t.Offset, ty)
                 | None -> ())
                ty
            | CastExpr when tokensOf n |> List.exists (fun t -> t.Kind = Keyword && (t.Text = "downcast" || t.Text = "upcast")) ->
                (match nodesOf n |> List.tryFind (fun m -> isExprish m.NodeKind) with
                 | Some operand -> exprType (GNode operand) |> ignore
                 | None -> ())
                let result = st.Fresh ()
                (match tokensOf n |> List.tryHead with
                 | Some t -> vecAdd pendingCasts (t.Offset, result)
                 | None -> ())
                result
            | CastExpr ->
                // `e :> T` / `e :?> T`: the operand is typed for its own
                // sake, the result is the target type
                let cvars = dictNew<string, Type> ()
                let mutable opTy = None
                (match nodesOf n |> List.tryFind (fun m -> isExprish m.NodeKind) with
                 | Some operand -> opTy <- Some (exprType (GNode operand))
                 | None -> ())
                if hasOpToken ":?" n then
                    (match nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
                     | Some tn ->
                         let ty = typeFromNode cvars tn
                         (match Green.firstTokenWhere (fun _ -> true) (GNode tn) with
                          | Some t -> vecAdd pendingOwners (t.Offset, ty)
                          | None -> ())
                     | None -> ())
                    tBool
                else
                    match nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
                    | Some tn ->
                        let ty = typeFromNode cvars tn
                        // Lowering needs the resolved identity, including a
                        // module-collision suffix, for explicit casts too.
                        (match Green.firstTokenWhere (fun _ -> true) (GNode tn) with
                         | Some t -> vecAdd pendingOwners (t.Offset, ty)
                         | None -> ())
                        // AN UPCAST'S TYPE ARGUMENTS COME FROM THE CLASS.
                        // `ConstantVal<'T>(v) :> aval<_>` is an `aval<'T>` and
                        // nothing else — the class declares which
                        // instantiation of the interface it implements. Left
                        // to the wildcard, the two were INDEPENDENT: the
                        // adaptive port's `AVal.constant` inferred
                        // `'a -> aval<'b>`, so `constant (Some x)` fitted a
                        // parameter declared `aval<seq<_>>`, an overload was
                        // chosen on that lie, and the option was ENUMERATED at
                        // run time. F# rejects the program (FS0001); here it
                        // built and trapped in a vtable row that does not
                        // exist (~/claude/fpp-base-snags.md #48).
                        (match opTy with
                         | Some ot ->
                             (match prune ot, prune ty with
                              | TCon (cname, cargs), TCon (iname, iargs) when
                                     cname <> iname && iname <> "obj"
                                     && not (List.isEmpty iargs) && not (List.isEmpty cargs)
                                     && isSupertypeOf iname cname ->
                                  (match Types.subsumeHook with
                                   | Some hook ->
                                       (match hook (TCon (iname, iargs)) (TCon (cname, cargs)) with
                                        | Some (da, db) ->
                                            (match Green.firstTokenWhere (fun _ -> true) (GNode tn) with
                                             | Some t -> unifyAt t.Offset da db
                                             | None -> unify da db |> ignore)
                                        | None -> ())
                                   | None -> ())
                              | _ -> ())
                         | None -> ())
                        ty
                    | None -> st.Fresh ()
            | DotExpr when
                  (nodesOf n |> List.exists (fun m -> m.NodeKind = ListExpr))
                  // the ListExpr must be the INDEX, not the receiver:
                  // `[ 9; 9 ].Count` is a member access ON a list literal
                  && (match nodesOf n |> List.tryFind (fun m -> isExprish m.NodeKind) with
                      | Some f -> f.NodeKind <> ListExpr
                      | None -> false) ->
                // index access a.[i]: element type when the receiver is known
                let lhsTy =
                    nodesOf n
                    |> List.tryFind (fun m -> m.NodeKind <> ListExpr && isExprish m.NodeKind)
                    |> Option.map (fun m -> exprType (GNode m))
                // the bracket group parses as a LIST, so the index's own type
                // is that list's element — taken from the same typing the
                // array path already ran, because typing the index expression
                // a second time would duplicate its effects
                let mutable idxTy = st.Fresh ()
                for m in nodesOf n do
                    if m.NodeKind = ListExpr then
                        match prune (exprType (GNode m)) with
                        | TCon ("list", [ e ]) -> idxTy <- e
                        | _ -> ()
                // `a.[lo..hi]` is a SLICE: the bracket holds a range and the
                // result is an array, not an element
                // a slice is any index that spells a RANGE: `lo..hi`, and the
                // open forms `lo..`, `..hi` and `*`, whose missing bound is
                // the array's own edge
                let isSlice =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind = ListExpr)
                    |> List.exists (fun ix ->
                        let toks = Green.tokens (GNode ix)
                        (toks |> List.exists (fun t -> t.Kind = Operator && t.Text = ".."))
                        || Fpp.Syntax.IndexTokens.isStarSlice toks)
                (match lhsTy |> Option.map prune with
                 | Some (TCon ("array", [ e ])) when isSlice ->
                     (match nodesOf n |> List.tryFind (fun m -> m.NodeKind = ListExpr)
                            |> Option.bind (fun ix -> Green.firstTokenWhere (fun _ -> true) (GNode ix)) with
                      | Some br ->
                          vecAdd arrKindsRaw (br.Offset, TCon ("array", [ e ]))
                          dictSet arrIndexTargets br.Offset true
                          vecAdd fieldOwnersRaw (br.Offset, "$slice")
                      | None -> ())
                     (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                      | Some t ->
                          vecAdd arrKindsRaw (t.Offset, TCon ("array", [ e ]))
                          dictSet arrIndexTargets t.Offset true
                      | None -> ())
                     TCon ("array", [ e ])
                 | Some (TCon ("array", [ e ])) ->
                     // keyed by THIS index's bracket: `a.[i].[j]` has two
                     // index sites whose expressions start at the same token,
                     // and the inner one silently overwrote the outer's
                     // element kind (the outer read used the inner's layout)
                     // keyed by THIS index's own bracket — the first token of
                     // the ListExpr child. Not "the last bracket in the node":
                     // the index expression may contain brackets of its own
                     // (`a.[i.[0]]`), and not the head token either — chained
                     // indexes share it and overwrote each other's layout
                     (match nodesOf n |> List.tryFind (fun m -> m.NodeKind = ListExpr)
                            |> Option.bind (fun ix -> Green.firstTokenWhere (fun _ -> true) (GNode ix)) with
                      | Some br ->
                          vecAdd arrKindsRaw (br.Offset, TCon ("array", [ e ]))
                          dictSet arrIndexTargets br.Offset true
                      | None -> ())
                     // ALSO under the head token, which is where a later
                     // dot-resolution records the RESOLVED element type; the
                     // bracket key disambiguates chained indexes, the head key
                     // carries the resolution, and lowering prefers whichever
                     // is not still a type variable
                     (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                      | Some t ->
                          vecAdd arrKindsRaw (t.Offset, TCon ("array", [ e ]))
                          dictSet arrIndexTargets t.Offset true
                          // an array index IS an int — free, `a.[true]`
                          // read whatever the bit pattern addressed
                          unifyAt t.Offset idxTy tInt
                      | None -> ())
                     e
                 // a LIST is indexed and sliced too, and neither is an array
                 // operation: `l.[1]` answered 0 and `l.[1..2]` faulted,
                 // because both took the array path. The sentinel keeps the
                 // receiver's shape, the way `$str` does for a string.
                 | Some (TCon ("list", [ le ])) ->
                     (if isSlice then
                        match nodesOf n |> List.tryFind (fun m -> m.NodeKind = ListExpr)
                              |> Option.bind (fun ix -> Green.firstTokenWhere (fun _ -> true) (GNode ix)) with
                        | Some br ->
                            vecAdd arrKindsRaw (br.Offset, TCon ("$list", [ le ]))
                            vecAdd fieldOwnersRaw (br.Offset, "$slice")
                        | None -> ())
                     (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                      | Some t ->
                          vecAdd arrKindsRaw (t.Offset, TCon ("$list", [ le ]))
                          unifyAt t.Offset idxTy tInt
                      | None -> ())
                     if isSlice then TCon ("list", [ le ]) else le
                 | Some (TCon ("string", [])) when isSlice ->
                     // `s.[lo..hi]` is a SUBSTRING, not a character: the same
                     // range sugar an array takes
                     (match nodesOf n |> List.tryFind (fun m -> m.NodeKind = ListExpr)
                            |> Option.bind (fun ix -> Green.firstTokenWhere (fun _ -> true) (GNode ix)) with
                      | Some br ->
                          vecAdd arrKindsRaw (br.Offset, TCon ("$str", []))
                          vecAdd fieldOwnersRaw (br.Offset, "$slice")
                      | None -> ())
                     (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                      | Some t -> vecAdd arrKindsRaw (t.Offset, TCon ("$str", []))
                      | None -> ())
                     tString
                 | Some (TCon ("string", [])) ->
                     // the marker means "the RECEIVER is a string", which is
                     // not the same thing as an array whose ELEMENTS are
                     // strings — a sentinel keeps the two apart
                     (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                      | Some t ->
                          vecAdd arrKindsRaw (t.Offset, TCon ("$str", []))
                          // a string index IS an int, like an array's
                          unifyAt t.Offset idxTy tInt
                      | None -> ())
                     tChar
                 | _ ->
                     // the receiver is still a variable: park the site rather
                     // than leaving it nameless, which reaches emission as
                     // "array read needs a statically known element type"
                     let result = st.Fresh ()
                     let br =
                         nodesOf n |> List.tryFind (fun m -> m.NodeKind = ListExpr)
                         |> Option.bind (fun ix -> Green.firstTokenWhere (fun _ -> true) (GNode ix))
                         |> Option.map (fun t -> t.Offset)
                     let head = Green.firstTokenWhere (fun _ -> true) (GNode n)
                     let bound =
                         match lhsTy, br with
                         | Some recv, Some b -> tryResolveIndexer recv b idxTy result
                         | _ -> false
                     if bound then
                         (match head with
                          | Some t -> dictSet indexerTargets t.Offset true
                          | None -> ())
                     else
                         (match lhsTy, head, br with
                          | Some recv, Some t, Some b -> vecAdd pendingIndex (t.Offset, recv, result, b, idxTy)
                          | Some recv, Some t, None -> vecAdd pendingIndex (t.Offset, recv, result, 0, idxTy)
                          | _ -> ())
                     result)
            | DotExpr ->
                let lastIdent =
                    Green.tokens (GNode n)
                    |> List.filter (fun t -> t.Kind = Ident)
                    |> List.tryLast
                // a member name binds through the receiver's type, never
                // through the resolver's by-name candidate
                let qualified =
                    lastIdent
                    |> Option.bind (fun t -> dictTryFind useDefs t.Offset)
                    |> Option.filter (fun d ->
                        d.Kind <> Resolve.DefMember
                        && not (dictTryFind instMemberDefs (d.Path, d.Offset)).IsSome)
                // `Unchecked.defaultof<_>`: the context decides the type, and
                // the zero value depends on it
                let isDefaultOf =
                    match lastIdent with
                    | Some t -> t.Text = "defaultof" && (dictTryFind useDefs t.Offset).IsNone
                    | None -> false
                if isDefaultOf then
                    let result = st.Fresh ()
                    (match lastIdent with
                     | Some t ->
                         vecAdd pendingCasts (t.Offset, result)
                         // `defaultof<VolatileSetData>` WRITES its type: the
                         // enclosing application's written-argument pinning
                         // reads instRaw at the head token, so registering
                         // the result there is all it takes
                         vecAdd instRaw (t.Offset, [ result ])
                     | None -> ())
                    result
                else
                // `C.M` where C names a type: a static member, so the owner
                // is the type itself and there is no receiver to type
                let staticOwner =
                    // the head may be a bare type name or a generic
                    // application: `Comparer.Instance` or `Comparer<int>.Instance`
                    let rec headIdent (h : GreenNode) =
                        if h.NodeKind = IdentExpr then tokensOf h |> List.tryFind (fun t -> t.Kind = Ident)
                        // QUALIFIED: `Inner.Box.Make` names the type by its
                        // path, and the type is the LAST segment of the head
                        elif h.NodeKind = DotExpr then
                            Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode h)
                        elif h.NodeKind = AppExpr
                             && (nodesOf h |> List.forall (fun m -> m.NodeKind = IdentExpr || m.NodeKind = TyParams || m.NodeKind = DotExpr)) then
                            // only a PURE type application: `C(args).M` is an
                            // instance access, and seeing through the call
                            // typed it as a static
                            match nodesOf h |> List.tryHead with
                            | Some inner when inner.NodeKind = IdentExpr || inner.NodeKind = DotExpr ->
                                headIdent inner
                            | _ -> None
                        else None
                    // the fallback below may only ask about a head that IS a
                    // bare name. A DOTTED head is a member access on a value,
                    // and its last segment is a FIELD — `w1.Cam.Location`,
                    // where the record's field is named after its type, then
                    // read as a static of `Cam` and answered zero
                    let bareHead =
                        match nodesOf n |> List.tryHead with
                        | Some h -> h.NodeKind = IdentExpr
                        | None -> false
                    match nodesOf n |> List.tryHead |> Option.bind headIdent with
                    | Some t ->
                        (match dictTryFind useDefs t.Offset with
                         | Some d when d.Kind = Resolve.DefType -> Some (arityNameOfDef d)
                         | Some _ -> None
                         | None when not bareHead -> None
                         | None ->
                             // ANOTHER FILE's type. Resolve records a use only
                             // for a name its own env can answer, and a type
                             // declared elsewhere is not in it — so a
                             // cross-file `T.Member` head stayed unrecorded,
                             // the access was not read as a static one, and
                             // its type stayed a free VARIABLE: it fitted
                             // every annotation and reached the backend as
                             // `unsupported unknown T`, a stub that is silent
                             // without --strict. The member table is
                             // project-wide, so it can answer — and asking it
                             // for THIS member name is what keeps a value
                             // whose name merely matches a type from being
                             // read as one.
                             match lastIdent with
                             | Some nm ->
                                 arityVariants t.Text
                                 |> List.tryFind (fun v ->
                                     (dictTryFind fields (v + "." + nm.Text)).IsSome)
                             | None -> None)
                    | None -> None
                // `V3<int>.ZeroV` WRITES the class' arguments. `headIdent`
                // above keeps only the NAME, so they were dropped: the class
                // parameters below were freshened, the specialization demand
                // recorded those fresh variables, and the stamper settled them
                // at `$ref` — `V3<int>.ZeroV` trapped while
                // `let z : V3<int> = V3.ZeroV` worked (KNOWN-ISSUES #5).
                let staticArgs =
                    match nodesOf n |> List.tryHead with
                    | Some h when h.NodeKind = AppExpr ->
                        (match nodesOf h |> List.tryFind (fun m -> m.NodeKind = TyParams) with
                         | Some tp ->
                             nodesOf tp
                             |> List.filter (fun x -> isTypeKind x.NodeKind)
                             |> List.map (typeFromNode tyScope)
                         | None -> [])
                    | _ -> []
                (match staticOwner, lastIdent with
                 | Some _, Some name -> dictSet staticAccessOk name.Offset true
                 | _ -> ())
                match staticOwner, lastIdent with
                | Some tn, Some name when (dictTryFind fields (tn + "." + name.Text)).IsSome ->
                    (match fieldCandidates (tn + "." + name.Text)
                           |> List.filter (fun (_, fi) -> memberVisible name.Offset fi) with
                     | [ (_, fi) ] ->
                         // `C.M` where M is an INSTANCE member: there is no
                         // receiver to call it on — accepting it ran the
                         // body against garbage. Properties are exempt: a
                         // static property registers through the accessor
                         // pair and its value entry does not carry IsStatic
                         (if not fi.IsStatic && fi.DefKey.IsSome
                             && not ((dictTryFind fields (tn + ".get_" + name.Text)).IsSome)
                             && not ((dictTryFind fields (tn + ".set_" + name.Text)).IsSome) then
                             vecAdd diags (name.Offset, "'" + name.Text + "' is an instance member of " + tn + " — call it on an instance"))
                         let subst = dictNew<int, Type> ()
                         for pv in fi.Params do dictSet subst (prunedId pv) (st.Fresh ())
                         for qv in fi.Quantified do dictSet subst (prunedId qv) (st.Fresh ())
                         // and TIE the class parameters to what the use wrote
                         if not (List.isEmpty staticArgs)
                            && List.length staticArgs = List.length fi.Params then
                             List.iter2
                                 (fun (pv : Var) (a : Type) ->
                                     match dictTryFind subst (prunedId pv) with
                                     | Some f -> unifyAt name.Offset f a
                                     | None -> ())
                                 fi.Params staticArgs
                         addMemberSite (name.Offset, tn)
                         let declared = substVars subst fi.FieldType
                         // `V3<int>.ZeroV` WROTE the type's arguments, and a
                         // static PROPERTY of V3 returning a V3 returns THAT V3: the
                         // member's own variable in `unit -> V3<'b>` is the
                         // type's parameter, as in F#. Pinning only the class
                         // parameters left it free and the stamp read
                         // `ZeroV$obj$int` — Zero at obj, a stub.
                         // ONLY a no-argument static (a property, `unit -> T<…>`):
                         // a static TAKING arguments may be generic in its own
                         // right — `T<'a>.Map : … -> T<'b>` returns another
                         // instantiation, and pinning it broke the adaptive port
                         (if not (List.isEmpty staticArgs) then
                             let res =
                                 match prune declared with
                                 | TFun (d, r) when (match prune d with TCon ("unit", []) -> true | _ -> false) -> Some (prune r)
                                 | TFun _ -> None
                                 | t -> Some t
                             match res with
                             | None -> ()
                             | Some res ->
                             match res with
                             | TCon (rn, rargs) when (rn = tn || arityName rn (List.length rargs) = tn)
                                                     && List.length rargs = List.length staticArgs ->
                                 List.iter2 (unifyAt name.Offset) rargs staticArgs
                             | _ -> ())
                         // the declared `when` context is this use's
                         // obligation, under the same substitution
                         for c in fi.Constraints do
                             addWanted name.Offset (mapConstraint (substVars subst) c)
                         // a static member of a generic type is a generic
                         // function once lifted, so this use is a
                         // specialization demand — recorded in the definition
                         // scheme's own variable order so the stamper's zip
                         // lines up. Without it a layout-dependent static
                         // emitted a bare EVar naming a template that
                         // stamping had already removed.
                         (match fi.DefKey with
                          | Some (dp, doff) when dp = path ->
                              (match dictTryFind defSchemes doff with
                               | Some sch when not (List.isEmpty sch.Quantified) ->
                                   let inst =
                                       // what the use WROTE, when it wrote it.
                                       // The substitution above is keyed by the
                                       // FieldInfo's parameters, and the
                                       // definition scheme's quantified
                                       // variables are a different set — so
                                       // pinning the former left this lookup
                                       // missing and the demand freshened to
                                       // `$ref` anyway.
                                       if not (List.isEmpty staticArgs)
                                          && List.length staticArgs = List.length sch.Quantified
                                       then staticArgs
                                       else
                                           sch.Quantified
                                           |> List.map (fun qv ->
                                               match dictTryFind subst qv.Id with
                                               | Some t -> t
                                               | None -> st.Fresh ())
                                   vecAdd instRaw (name.Offset, inst)
                               | _ -> ())
                          | Some (dp, doff) ->
                              // ANOTHER FILE's static: the imported scheme's
                              // variables are not the FieldInfo's, so TIE an
                              // instantiated copy to this use by unification
                              // — the fresh list then prunes concrete for
                              // the stamper
                              (match dictTryFind shared (dp + ":" + string doff) with
                               | Some sch when not (List.isEmpty sch.Quantified) ->
                                   let ty, fresh, _ = instantiateImported sch
                                   let memT =
                                       if not fi.IsStatic then
                                           (match prune ty with TFun (_, r) -> r | _ -> ty)
                                       elif (Types.unifyTrial false ty declared).IsNone then ty
                                       else (match prune ty with TFun (_, r) -> r | _ -> ty)
                                   unifyAt name.Offset memT declared
                                   vecAdd instRaw (name.Offset, fresh)
                               | _ -> ())
                          | _ -> ())
                         declared
                     | (_, first) :: _ ->
                         // STATIC overloads park like instance ones: at this
                         // moment the application has not been typed, so
                         // nothing distinguishes the candidates yet. A
                         // synthetic receiver carries the owner to the retry.
                         let result = st.Fresh ()
                         let recv = TCon (tn, first.Params |> List.map (fun _ -> st.Fresh ()))
                         vecAdd pendingDots (name.Offset, recv, result, name.Text)
                         result
                     | [] ->
                         // the RAW table has this member (the guard above
                         // hit), so an empty candidate list means the
                         // visibility filter removed it
                         vecAdd diags (name.Offset, "member " + name.Text + " of " + tn + " is private")
                         st.Fresh ())
                | _ ->
                (match qualified with
                 | Some d ->
                     // qualified use (Module.fn): record its instantiation too
                     let oweAt (tk : Token) (qfresh : Type list) (cs : Constraint list) : unit =
                         for c in cs do addWanted tk.Offset c
                         // `Zero<float>.Zero` / `Num<float>.Zero`: written
                         // type arguments on the HEAD pin the member's
                         // class constraint. Unpinned, the member stayed a
                         // free variable and quietly defaulted — int zero
                         // and float zero both print "0", which hid this
                         // for a while.
                         (match nodesOf n |> List.tryHead with
                          | Some lhs when
                                lhs.NodeKind = AppExpr
                                && (nodesOf lhs |> List.exists (fun x -> x.NodeKind = TyParams))
                                && (nodesOf lhs |> List.forall (fun x ->
                                        x.NodeKind = TyParams || x.NodeKind = IdentExpr || x.NodeKind = DotExpr)) ->
                              let written =
                                  nodesOf lhs
                                  |> List.filter (fun x -> x.NodeKind = TyParams)
                                  |> List.collect nodesOf
                                  |> List.filter (fun x -> isTypeKind x.NodeKind)
                                  |> List.map (typeFromNode tyScope)
                              let pinTo (c : Constraint) =
                                  if c.Args.Length = written.Length then
                                      List.iter2 (unifyAt tk.Offset) c.Args written
                              (match memberOwnerOfUse d d.Name with
                               | Some cls ->
                                   (match cs |> List.tryFind (fun c -> c.Class = cls) with
                                    | Some c -> pinTo c
                                    | None -> ())
                               | None ->
                                   // not a class member: pin the freshened
                                   // quantifieds positionally, as an
                                   // applied call head would
                                   if qfresh.Length = written.Length then
                                       List.iter2 (unifyAt tk.Offset) qfresh written)
                          | _ -> ())
                         // `Num.Zero` binds to an instance member exactly as
                         // the bare `Zero` does — the qualification only says
                         // which class, never which instance
                         match memberOwnerOfUse d d.Name with
                         | Some cls ->
                             (match cs |> List.tryFind (fun c -> c.Class = cls) with
                              | Some c -> vecAdd pendingClassUses (tk.Offset, d.Name, c, true, qfresh)
                              | None -> ())
                         | None -> ()
                     (match schemeOfDef d, lastIdent with
                      | Some sc, Some tk when not (List.isEmpty sc.Quantified) && d.Path = path ->
                          let ty, fresh, cs = instantiateTracked sc
                          oweAt tk fresh cs
                          vecAdd instRaw (tk.Offset, fresh)
                          ty
                      | Some sc, Some tk when not (List.isEmpty sc.Quantified) ->
                          let ty, fresh, cs = instantiateImported sc
                          oweAt tk fresh cs
                          vecAdd instRaw (tk.Offset, fresh)
                          ty
                      | _ ->
                          match instantiateFor d, lastIdent with
                          | Some (t, cs), Some tk -> oweAt tk [] cs; t
                          | _ ->
                          match instantiateFor d with
                          | Some (t, _) -> t
                          | None -> st.Fresh ())
                 | None ->
                     // `Num<float>.Zero` — a CLASS name with written type
                     // arguments qualifies its member exactly as `Num.Zero`
                     // does, the class parameters pinned to what was
                     // written. Without this the class name typed as an
                     // unresolved value and the member fell to a by-name
                     // field guess that stubbed and trapped.
                     let mutable resultOverride : Type option = None
                     let classApplied =
                         match nodesOf n |> List.tryHead, lastIdent with
                         | Some lhs, Some mtk when
                               lhs.NodeKind = AppExpr
                               && (nodesOf lhs |> List.exists (fun x -> x.NodeKind = TyParams))
                               && (nodesOf lhs |> List.forall (fun x ->
                                       x.NodeKind = TyParams || x.NodeKind = IdentExpr)) ->
                             (match tokensOf (List.head (nodesOf lhs)) |> List.tryFind (fun t -> t.Kind = Ident) with
                              | Some ct ->
                                  (match (match dictTryFind classes.Classes ct.Text with
                                          | Some cd -> Some cd
                                          | None ->
                                              // `Zero<float>.Zero`: the head is a class
                                              // MEMBER, not a class — pin the member's
                                              // own constraint with the written types
                                              // and let the trailing access stand or
                                              // fall on the CONCRETE receiver (floats
                                              // have no member Zero, and now the check
                                              // says so instead of the backend
                                              // stubbing a guess)
                                              match dictTryFind classes.MemberOwner ct.Text with
                                              | Some owner ->
                                                  (match dictTryFind classes.Classes owner with
                                                   | Some ocd ->
                                                       (match ocd.Members |> List.tryFind (fun (mn, _) -> mn = ct.Text) with
                                                        | Some (_, msch) ->
                                                            let written =
                                                                nodesOf lhs
                                                                |> List.filter (fun x -> x.NodeKind = TyParams)
                                                                |> List.collect nodesOf
                                                                |> List.filter (fun x -> isTypeKind x.NodeKind)
                                                                |> List.map (typeFromNode tyScope)
                                                            let ty, fresh, cs = instantiateTracked msch
                                                            (match cs |> List.tryFind (fun c -> c.Class = ocd.Name) with
                                                             | Some c when c.Args.Length = written.Length ->
                                                                 List.iter2 (unifyAt ct.Offset) c.Args written
                                                             | _ -> ())
                                                            for c in cs do addWanted ct.Offset c
                                                            (match cs |> List.tryFind (fun c -> c.Class = ocd.Name) with
                                                             | Some c -> vecAdd pendingClassUses (ct.Offset, ct.Text, c, true, fresh)
                                                             | None -> ())
                                                            vecAdd instRaw (ct.Offset, fresh)
                                                            let result = st.Fresh ()
                                                            vecAdd pendingDots (mtk.Offset, ty, result, mtk.Text)
                                                            resultOverride <- Some result
                                                        | None -> ())
                                                   | None -> ())
                                                  None
                                              | None -> None) with
                                   | Some cd ->
                                       (match cd.Members |> List.tryFind (fun (mn, _) -> mn = mtk.Text) with
                                        | Some (_, msch) ->
                                            let written =
                                                nodesOf lhs
                                                |> List.filter (fun x -> x.NodeKind = TyParams)
                                                |> List.collect nodesOf
                                                |> List.filter (fun x -> isTypeKind x.NodeKind)
                                                |> List.map (typeFromNode tyScope)
                                            let ty, fresh, cs = instantiateTracked msch
                                            (match cs |> List.tryFind (fun c -> c.Class = cd.Name) with
                                             | Some c when c.Args.Length = written.Length ->
                                                 List.iter2 (unifyAt mtk.Offset) c.Args written
                                             | _ -> ())
                                            for c in cs do addWanted mtk.Offset c
                                            (match cs |> List.tryFind (fun c -> c.Class = cd.Name) with
                                             | Some c -> vecAdd pendingClassUses (mtk.Offset, mtk.Text, c, true, fresh)
                                             | None -> ())
                                            vecAdd instRaw (mtk.Offset, fresh)
                                            Some ty
                                        | None ->
                                            let hint =
                                                match dictTryFind classes.MemberOwner mtk.Text with
                                                | Some owner ->
                                                    " — " + mtk.Text + " is a member of class " + owner
                                                | None -> ""
                                            vecAdd diags
                                                (mtk.Offset,
                                                 "class " + cd.Name + " has no member " + mtk.Text + hint)
                                            Some (st.Fresh ()))
                                   | None -> None)
                              | None -> None)
                         | _ -> None
                     match (match classApplied with
                            | Some t -> Some t
                            | None -> resultOverride) with
                     | Some t -> t
                     | None ->
                     let lhsTy =
                         match nodesOf n |> List.tryHead with
                         | Some lhs -> Some (exprType (GNode lhs))
                         | None -> None
                     (match lhsTy |> Option.map prune, lastIdent with
                      | Some (TCon ("array", [ e ])), Some nm when nm.Text = "Length" ->
                          // keyed by the MEMBER token: `a.[i].Length` has an
                          // index site and a length site whose expressions
                          // start at the SAME token, and one overwrote the
                          // other's element kind
                          vecAdd arrKindsRaw (nm.Offset, TCon ("array", [ e ]))
                          tInt
                      | Some (TCon ("string", [])), Some nm when nm.Text = "Length" ->
                          // sentinel: string RECEIVER, not string elements
                          vecAdd arrKindsRaw (nm.Offset, TCon ("$str", []))
                          tInt
                      | _ ->
                     match lhsTy, lastIdent with
                      | Some lt, Some name ->
                          // when the head names a TYPE, this is a static
                          // member used above its declaration (nothing else
                          // reached here) — park on the OWNER, not on the
                          // meaningless type-in-expression-position value
                          let recv =
                              match staticOwner with
                              | Some tn -> TCon (tn, [])
                              | None -> lt
                          let result = st.Fresh ()
                          if not (tryResolveDot false name.Offset recv result name.Text) then
                              vecAdd pendingDots (name.Offset, recv, result, name.Text)
                          result
                      | _ -> st.Fresh ()))
            | ForExpr | WhileExpr ->
                let fvars = dictNew<string, Type> ()
                // the source and the binder are typed HERE, once — the
                // general loop below must not re-type them, or the binder's
                // freshly re-created scheme orphans the element unification
                // and every constraint on it
                let mutable handled : GreenNode list = []
                // `for x in arr do`: bind x to the element type and record
                // the collection's element name for lowering
                let hasToKw =
                    tokensOf n
                    |> List.exists (fun t -> t.Kind = Keyword && (t.Text = "to" || t.Text = "downto"))
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 // `for i = lo to hi do` / `downto`: both bounds and the
                 // counter are ints; no collection, no protocol
                 | lo :: hi :: _ when n.NodeKind = ForExpr && hasToKw ->
                     handled <- lo :: hi :: handled
                     (match Green.firstTokenWhere (fun _ -> true) (GNode lo) with
                      | Some t -> unifyAt t.Offset (exprType (GNode lo)) tInt
                      | None -> unify (exprType (GNode lo)) tInt |> ignore)
                     (match Green.firstTokenWhere (fun _ -> true) (GNode hi) with
                      | Some t -> unifyAt t.Offset (exprType (GNode hi)) tInt
                      | None -> unify (exprType (GNode hi)) tInt |> ignore)
                     (match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
                      | Some ip ->
                          handled <- ip :: handled
                          unify (patType fvars ip) tInt |> ignore
                      | None -> ())
                 | coll :: _ when n.NodeKind = ForExpr ->
                     handled <- coll :: handled
                     (match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
                      | Some ip -> handled <- ip :: handled
                      | None -> ())
                     let ct = exprType (GNode coll)
                     (match prune ct with
                      | TCon ("array", [ e ]) ->
                          (match Green.firstTokenWhere (fun _ -> true) (GNode coll) with
                           | Some t -> vecAdd arrKindsRaw (t.Offset, ct)
                           | None -> ())
                          (match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
                           | Some ip -> unify (patType fvars ip) e |> ignore
                           | None -> ())
                      | TCon ("list", [ e ]) ->
                          // a cons walk, not the protocol: the marker is the
                          // recorded element type, exactly as for arrays
                          (match Green.firstTokenWhere (fun _ -> true) (GNode coll) with
                           | Some t -> vecAdd arrKindsRaw (t.Offset, ct)
                           | None -> ())
                          (match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
                           | Some ip -> unify (patType fvars ip) e |> ignore
                           | None -> ())
                      | TCon ("string", []) ->
                          // `for c in s`: a string is walked by index, like
                          // an array. The "$str" sentinel is the marker the
                          // emitter already reads for a string receiver, so
                          // the array lowering does the rest
                          (match Green.firstTokenWhere (fun _ -> true) (GNode coll) with
                           | Some t -> vecAdd arrKindsRaw (t.Offset, TCon ("$str", []))
                           | None -> ())
                          (match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
                           | Some ip -> unify (patType fvars ip) tChar |> ignore
                           | None -> ())
                      | TCon (tn, _) when tn <> "string" ->
                          // the enumerator protocol: three member accesses
                          // that have no tokens of their own, parked at
                          // SYNTHETIC offsets derived from the loop's — the
                          // lowering derives the same three and reads what
                          // they bound to
                          ignore tn
                          let fo =
                              match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                              | Some t -> t.Offset
                              | None -> 0
                          let enTy = st.Fresh ()
                          let gTy = st.Fresh ()
                          if not (tryResolveDot false (30000000 + fo) ct gTy "GetEnumerator") then
                              vecAdd pendingDots (30000000 + fo, ct, gTy, "GetEnumerator")
                          unify gTy (TFun (tUnit, enTy)) |> ignore
                          let mTy = st.Fresh ()
                          if not (tryResolveDot false (40000000 + fo) enTy mTy "MoveNext") then
                              vecAdd pendingDots (40000000 + fo, enTy, mTy, "MoveNext")
                          unify mTy (TFun (tUnit, tBool)) |> ignore
                          let cTy = st.Fresh ()
                          if not (tryResolveDot false (50000000 + fo) enTy cTy "Current") then
                              vecAdd pendingDots (50000000 + fo, enTy, cTy, "Current")
                          (match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
                           | Some ip -> unify (patType fvars ip) cTy |> ignore
                           | None -> ())
                      | _ ->
                          // the type is not known YET — a parked dot may
                          // still resolve it. Remember the source so the
                          // finalization can look again
                          // neither array, list nor protocol YET: bind the
                          // pattern so the body sees its names, and remember
                          // BOTH types so the finalization can wire the
                          // protocol once the source's type has resolved
                          let bt =
                              match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
                              | Some ip -> patType fvars ip
                              | None -> st.Fresh ()
                          (match Green.firstTokenWhere (fun _ -> true) (GNode n),
                                 Green.firstTokenWhere (fun _ -> true) (GNode coll) with
                           | Some t, Some c -> vecAdd lateLoopSources (t.Offset, c.Offset, ct, bt)
                           | _ -> ()))
                 // `while c do`: the condition IS a bool — leaving it free
                 // compiled `while 1 do` and looped on the bit pattern
                 | cond :: _ when n.NodeKind = WhileExpr ->
                     handled <- cond :: handled
                     (match Green.firstTokenWhere (fun _ -> true) (GNode cond) with
                      | Some t -> unifyAt t.Offset (exprType (GNode cond)) tBool
                      | None -> unify (exprType (GNode cond)) tBool |> ignore)
                 | _ -> ())
                // `[ for i in xs -> e ]`: the arrow form yields `e` and has
                // no `yield` token to key on, so its type is recorded at the
                // ARROW. The general loop below is where the body is typed —
                // once — so the type is captured from it rather than by
                // typing the body a second time.
                let arrowOff =
                    tokensOf n
                    |> List.tryFind (fun t -> t.Kind = Operator && t.Text = "->")
                    |> Option.map (fun t -> t.Offset)
                let mutable lastBody : Type option = None
                for m in nodesOf n do
                    if List.exists (fun h -> System.Object.ReferenceEquals (h, m)) handled then ()
                    elif isPatKind m.NodeKind then patType fvars m |> ignore
                    elif isExprish m.NodeKind then lastBody <- Some (exprType (GNode m))
                (match arrowOff, lastBody with
                 | Some ao, Some bt -> dictSet compYieldAt ao (bt, false)
                 | _ -> ())
                tUnit
            | CompExpr ->
                // The PROBE. Type the BUILDER — that is what decides the
                // shape the rewrite emits — and then, separately, type the
                // bare expressions in the body. A bare expression is an
                // implicit `yield` unless it is a STATEMENT, and in F# the
                // only thing that tells those apart is whether it has a
                // value. Nothing else in the body is typed here: it is still
                // written in `let!` and `yield`, which mean nothing until the
                // rewrite has turned them into calls.
                (match nodesOf n |> List.tryHead with
                 | Some b ->
                     let bt = exprType (GNode b)
                     (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                      | Some t -> vecAdd compBuildersRaw (t.Offset, bt)
                      | None -> ())
                 | None -> ())
                (match nodesOf n |> List.filter (fun m -> m.NodeKind = BraceExpr) |> List.tryHead with
                 | Some brace ->
                     let items =
                         match nodesOf brace with
                         | [ one ] when one.NodeKind = BlockExpr -> nodesOf one
                         | ms -> ms
                     // An item that is NOT a bare expression — a `for`, an
                     // `if`, a `yield`, a `let!` — is deliberately left
                     // untyped here: it is still written in the forms the
                     // rewrite has not produced yet. But a CE NESTED inside
                     // one is a computation of its own, and its builder has
                     // to be typed or the rewrite gets the UNKNOWN builder
                     // for it: no Run, no Delay, and the inner CE's
                     // statements desugar onto the OUTER builder. That was a
                     // silent wrong tree — `div { for i in 1 .. 3 do span
                     // { … } }` put the spans' content on the div and
                     // produced no span at all (~/claude/fpp-base-snags.md
                     // #50). Typing the nested CompExpr re-enters this arm,
                     // so its own body and its own nesting are covered.
                     let rec probeNestedCe (m : GreenNode) : unit =
                         if m.NodeKind = CompExpr then exprType (GNode m) |> ignore
                         else for x in nodesOf m do probeNestedCe x
                     for it in items do
                         if isBareCompItem it then
                             let t = exprType (GNode it)
                             (match Green.firstTokenWhere (fun _ -> true) (GNode it) with
                              | Some tok ->
                                  (match prune t with
                                   | TCon ("unit", []) -> vecAdd compStmtsRaw tok.Offset
                                   | TVar _ -> ()
                                   | _ -> vecAdd compValuesRaw tok.Offset)
                              | None -> ())
                         else probeNestedCe it
                 | None -> ())
                st.Fresh ()
            | RecordExpr ->
                let fieldNodes = nodesOf n |> List.filter (fun m -> m.NodeKind = RecordExprField)
                let baseExpr = nodesOf n |> List.tryFind (fun m -> m.NodeKind <> RecordExprField && isExprish m.NodeKind)
                let fieldNames =
                    fieldNodes
                    |> List.choose recordFieldLabel
                    |> List.map (fun t -> t.Text)
                // determine the record type from ALL labels (F# semantics):
                // among candidate owners, the first whose field set covers
                // every written label wins
                // the EXPECTED type wins when it names a record covering
                // every written label — the F# rule, and what lets a
                // {Module; EntryPoint} literal mean GPUVertexState rather
                // than whichever base dictionary declares those two first
                let expectOwner =
                    match expected, fieldNames with
                    | Some et, first :: _ ->
                        (match prune et with
                         | TCon (en, _) when fieldNames |> List.forall (fun m -> (dictTryFind fields (en + "." + m)).IsSome) ->
                             dictTryFind fields (en + "." + first)
                         | _ -> None)
                    | _ -> None
                let recFieldsOf (tn : string) =
                    fieldsOwnedBy tn
                    |> List.choose (fun (k, fi) ->
                        if fi.TypeName = tn && k.StartsWith (tn + ".")
                           && not (k.Contains "$") && fi.DefKey.IsNone && not fi.IsStatic
                           && not ((k.Substring (tn.Length + 1)).Contains ".")
                           && not ((k.Substring (tn.Length + 1)).Contains "#")
                        then Some (k.Substring (tn.Length + 1)) else None)
                let owner =
                    // COPY-AND-UPDATE takes its type from the BASE: `{ r with
                    // X = 7 }` is an r, whatever else declares an X. Without
                    // this the owner came from the written labels alone, so a
                    // second record sharing them captured the literal — and
                    // an anonymous record, whose synthesized type is
                    // deliberately not a by-label candidate, had nothing to
                    // resolve to at all.
                    let baseOwner =
                        match baseExpr, fieldNames with
                        | Some b, first :: _ ->
                            (match prune (exprType (GNode b)) with
                             | TCon (bn, _) when fieldNames |> List.forall (fun m -> (dictTryFind fields (bn + "." + m)).IsSome) ->
                                 dictTryFind fields (bn + "." + first)
                             | _ -> None)
                        | _ -> None
                    match baseOwner with
                    | Some i -> Some i
                    | None ->
                    match expectOwner with
                    | Some i -> Some i
                    | None ->
                        // candidates: every RECORD (member entries carry a
                        // DefKey and are not literal targets) whose declared
                        // fields cover the written labels. The LAST-declared
                        // wins, as F# reads shadowing — except when another
                        // candidate's fields are a STRICT SUBSET of the
                        // winner's: a flattened derived dictionary covers its
                        // base's labels too, and a literal writing only base
                        // labels means the BASE.
                        let first = List.head fieldNames
                        let cands =
                            fieldsLabelled first
                            |> List.choose (fun (k, fi) ->
                                if k = fi.TypeName + "." + first && not (k.Contains "$")
                                   && fi.DefKey.IsNone && not fi.IsStatic
                                then Some fi else None)
                            |> List.filter (fun fi ->
                                let fs = recFieldsOf fi.TypeName
                                (fieldNames |> List.forall (fun m -> List.contains m fs))
                                // and every REQUIRED field is written — a
                                // literal missing GPUTextureDescriptor's
                                // Format cannot mean that type
                                && (fs |> List.forall (fun f2 ->
                                        (dictTryFind fields (fi.TypeName + "." + f2 + "$opt")).IsSome
                                        || List.contains f2 fieldNames)))
                        (match List.tryLast cands with
                         | Some pick0 ->
                             let mutable best = pick0
                             let mutable bestFields = recFieldsOf best.TypeName
                             for c in cands do
                                 if c.TypeName <> best.TypeName then
                                     let cf = recFieldsOf c.TypeName
                                     if List.length cf < List.length bestFields
                                        && cf |> List.forall (fun f2 -> List.contains f2 bestFields) then
                                         best <- c
                                         bestFields <- cf
                             Some best
                         | None ->
                             // no record candidate: the OLD bare-name rule
                             // (class members with settable fields etc.)
                             fieldNames
                             |> List.tryPick (fun n ->
                                 match dictTryFind fields n with
                                 | Some info when fieldNames |> List.forall (fun m -> (dictTryFind fields (info.TypeName + "." + m)).IsSome) ->
                                     Some info
                                 | _ -> None))
                (match owner with
                 | Some info ->
                     let subst = dictNew<int, Type> ()
                     for pv in info.Params do dictSet subst pv.Id (st.Fresh ())
                     // SEED THE INSTANTIATION FROM THE EXPECTATION. The field
                     // types are what a nested literal is told to expect, and
                     // through a generic record they are the PARAMETERS — so
                     // with every parameter a fresh variable, `{ Value = {
                     // Radius = 1.0 } } : Cell<Shape>` told the inner literal
                     // nothing, and a record literal resolves by field-name
                     // SET: it typed as `Other`, the other record declaring a
                     // Radius, and the call was rejected "float32 vs float".
                     // The literal is unified with the expectation moments
                     // later in any case; seeding only makes it available to
                     // the fields, and a wrong expectation still reports
                     // exactly where it did before.
                     (match expected with
                      | Some et ->
                          (match prune et with
                           | TCon (en, eargs) when en = info.TypeName
                                                   && List.length eargs = List.length info.Params ->
                               List.iteri
                                   (fun i (pv : Var) ->
                                       match List.tryItem i eargs with
                                       | Some a -> dictSet subst pv.Id a
                                       | None -> ())
                                   info.Params
                           | _ -> ())
                      | None -> ())
                     let recTy = TCon (info.TypeName, info.Params |> List.map (fun pv -> substVars subst (TVar pv)))
                     // remember which instantiation this literal builds, so
                     // the stamped record (and its layout) is the one used
                     (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                      | Some t -> vecAdd pendingRecords (t.Offset, recTy)
                      | None -> ())
                     (match baseExpr with
                      | Some b ->
                          let off = match Green.firstTokenWhere (fun _ -> true) (GNode b) with Some t -> t.Offset | None -> 0
                          unifyAt off (exprType (GNode b)) recTy
                      | None -> ())
                     for f in fieldNodes do
                         let nameTok = recordFieldLabel f
                         // the declared field type flows into the value as
                         // its expectation (optionals expect the INNER type)
                         let saved = exprExpect
                         (match nameTok with
                          | Some t0 ->
                              (match dictTryFind fields (info.TypeName + "." + t0.Text) with
                               | Some fi0 ->
                                   let d0 = substVars subst fi0.FieldType
                                   let isOpt0 = (dictTryFind fields (info.TypeName + "." + t0.Text + "$opt")).IsSome
                                   let q0 = tokensOf f |> List.exists (fun tk -> tk.Kind = Operator && tk.Text = "?")
                                   exprExpect <-
                                       (if isOpt0 && not q0 then
                                            match prune d0 with
                                            | TCon ("Option", [ inner0 ]) -> Some inner0
                                            | _ -> Some d0
                                        else Some d0)
                               | None -> ())
                          | None -> ())
                         let valTy =
                             nodesOf f |> List.filter (fun m -> isExprish m.NodeKind)
                             |> List.map (fun m -> exprType (GNode m))
                         exprExpect <- saved
                         (match nameTok, List.tryLast valTy with
                          | Some t, Some vt ->
                              (match dictTryFind fields (info.TypeName + "." + t.Text) with
                               | Some fi ->
                                   let declared = substVars subst fi.FieldType
                                   let isOpt = (dictTryFind fields (info.TypeName + "." + t.Text + "$opt")).IsSome
                                   let qSpelled = tokensOf f |> List.exists (fun tk -> tk.Kind = Operator && tk.Text = "?")
                                   if isOpt && not qSpelled then
                                       // a bare value wraps in Some — mark
                                       // the site so lowering builds it
                                       (match prune declared with
                                        | TCon ("Option", [ inner ]) ->
                                            unifyArg t.Offset inner vt
                                            vecAdd fieldOwnersRaw (t.Offset, "$somewrap")
                                        | _ -> unifyArg t.Offset declared vt)
                                   // the DECLARED field type is the target, so
                                   // a value widens into it: `{ F = 5 }` for
                                   // `F : obj` is F#'s type-directed
                                   // conversion, same as an argument. A raw
                                   // scalar needs its box, marked on the VALUE
                                   // expression (which is what lowering wraps)
                                   else
                                       // the VALUE's offset, not the field
                                       // NAME's: `{ A = "s" }` is wrong at the
                                       // string, which is where F# points
                                       let valOff =
                                           match nodesOf f |> List.filter (fun m -> isExprish m.NodeKind) |> List.tryLast with
                                           | Some vn ->
                                               (match Green.firstTokenWhere (fun _ -> true) (GNode vn) with
                                                | Some vt0 -> Some vt0.Offset
                                                | None -> None)
                                           | None -> None
                                       (if isObjTy declared && isRawScalarTy vt then
                                            match valOff with
                                            | Some o -> vecAdd fieldOwnersRaw (o, "$boxobj")
                                            | None -> ())
                                       unifyArg (match valOff with Some o -> o | None -> t.Offset) declared vt
                               | None -> ())
                          | _ -> ())
                     // a full literal (no `with` base) must WRITE every
                     // field the record declares, optionals aside — the
                     // bare-name owner rule accepted `{ a = 1 }` for a
                     // two-field record and the missing field ran as null
                     (match baseExpr with
                      | None ->
                          let noff = match Green.firstTokenWhere (fun _ -> true) (GNode n) with Some t -> t.Offset | None -> 0
                          for f2 in recFieldsOf info.TypeName do
                              if not (List.contains f2 fieldNames)
                                 && not ((dictTryFind fields (info.TypeName + "." + f2 + "$opt")).IsSome) then
                                  vecAdd diags (noff, "the record literal for " + info.TypeName + " leaves field '" + f2 + "' out")
                      | Some _ -> ())
                     recTy
                 | None ->
                     // no type covers ALL the written labels. If some record
                     // knows at least one of them, the literal MEANT a type
                     // and the stray label deserves a name — silence here
                     // built a phantom record and every read of it was
                     // garbage. A literal whose labels no known type
                     // declares stays quiet: bare single-file inference
                     // legitimately sees types it cannot resolve.
                     let nearest =
                         fieldNames
                         |> List.tryPick (fun m ->
                             fieldsLabelled m
                             |> List.tryPick (fun (k, fi) ->
                                 if k = fi.TypeName + "." + m && not (k.Contains "$")
                                    && fi.DefKey.IsNone && not fi.IsStatic
                                 then Some fi.TypeName else None))
                     (match nearest with
                      | Some tn ->
                          let known = recFieldsOf tn
                          let hits = fieldNames |> List.filter (fun m -> List.contains m known) |> List.length
                          let noff = match Green.firstTokenWhere (fun _ -> true) (GNode n) with Some t -> t.Offset | None -> 0
                          // tn is only a CREDIBLE owner when the literal
                          // writes most of tn's own fields (a valid literal
                          // writes all of them, a typo'd one all but one).
                          // A guess that shares two labels of a ten-field
                          // record is a cross-file type this bare
                          // single-file inference cannot see — stay quiet
                          // (Scheme literals inside the compiler matched
                          // FieldInfo through Quantified/Constraints).
                          if hits * 2 >= List.length known && hits >= List.length fieldNames - hits then
                              for m in fieldNames do
                                  if not (List.contains m known) then
                                      vecAdd diags (noff, "the record " + tn + " has no field '" + m + "'")
                      | None -> ())
                     // walk values, stay unconstrained
                     for f in fieldNodes do
                         for m in nodesOf f do
                             if isExprish m.NodeKind then exprType (GNode m) |> ignore
                     (match baseExpr with
                      | Some b -> exprType (GNode b) |> ignore
                      | None -> ())
                     st.Fresh ())
            | ArrayExpr ->
                let elem = st.Fresh ()
                // an expected array type hands its ELEMENT expectation to
                // every entry — nested record literals disambiguate by it
                let savedA = exprExpect
                let elemExpect =
                    match expected with
                    | Some et ->
                        (match prune et with
                         | TCon ("array", [ e ]) -> Some e
                         | _ -> None)
                    | None -> None
                // and it FIXES the element, not merely the expectation:
                // `[| 1; "a" |] : obj[]` needs each item typed against obj
                (match elemExpect with
                 | Some e -> unify elem e |> ignore
                 | None -> ())
                // comprehension items (for/while/let) yield through the
                // rewrite, not through their own type — a ForExpr types as
                // unit, and unifying THAT with elem froze every array
                // comprehension's element to unit (keep in sync with
                // ListExpr's addItems)
                let rec addItems (m : GreenNode) =
                    if m.NodeKind = BlockExpr then
                        for c in nodesOf m do addItems c
                    elif m.NodeKind = LetDecl || m.NodeKind = ForExpr || m.NodeKind = WhileExpr then
                        exprType (GNode m) |> ignore
                        unifyYields m elem
                    elif isExprish m.NodeKind then
                        exprExpect <- elemExpect
                        let off = match Green.firstTokenWhere (fun _ -> true) (GNode m) with Some t -> t.Offset | None -> 0
                        // `[| a .. b |]` splices, exactly as in a list
                        let isRange =
                            m.NodeKind = BinaryExpr
                            && (m.Children |> List.exists (fun c ->
                                    match c with
                                    | GToken t2 -> t2.Kind = Operator && t2.Text = ".."
                                    | _ -> false))
                        let ity = exprType (GNode m)
                        if isRange then unifyArg off (tList elem) ity
                        else
                            if isObjTy elem && isRawScalarTy ity then
                                vecAdd fieldOwnersRaw (off, "$boxobj")
                            unifyArg off elem ity
                for m in nodesOf n do addItems m
                exprExpect <- savedA
                (match Green.firstTokenWhere (fun _ -> true) (GNode n) with
                 | Some t -> vecAdd arrKindsRaw (t.Offset, TCon ("array", [ elem ]))
                 | None -> ())
                TCon ("array", [ elem ])
            | BraceExpr -> st.Fresh ()
            | ErrorNode -> st.Fresh ()
            | _ ->
                for m in nodesOf n do
                    if isExprish m.NodeKind then exprType (GNode m) |> ignore
                    elif isPatKind m.NodeKind then patType (dictNew ()) m |> ignore
                st.Fresh ()

    // ---- declarations -----------------------------------------------------

    /// Unify a comprehension item's YIELDS with the collection's element
    /// type. The item has already been typed (a `for` answers unit), so this
    /// only reads what the yields recorded — nothing is typed twice, which
    /// matters because a comprehension nests once per level.
    and unifyYields (m : GreenNode) (elem : Type) : unit =
        // A NESTED collection literal owns its own yields: the outer element
        // of `[| for i in .. -> [| for j in .. -> j |] |]` is an ARRAY, and
        // taking the inner arrow for it froze the outer element to int.
        // A nested `for` is NOT such a boundary — its yields are this
        // comprehension's.
        let rec walk (nd : GreenNode) : unit =
            for c in nd.Children do
                match c with
                | GToken t -> visit t
                | GNode inner ->
                    if inner.NodeKind = ListExpr || inner.NodeKind = ArrayExpr
                       || inner.NodeKind = CompExpr || inner.NodeKind = BraceExpr then ()
                    else walk inner
        and visit (t : Token) : unit =
            let isYield = t.Kind = Keyword && t.Text = "yield"
            let isArrow = t.Kind = Operator && t.Text = "->"
            if isYield || isArrow then
                match dictTryFind compYieldAt t.Offset with
                // `yield! xs` hands over a whole collection: its ELEMENT is
                // the element here, and the collection may be a list or an
                // array
                | Some (ty, true) ->
                    (match prune ty with
                     | TCon (("list" | "array" | "seq" | "IEnumerable"), [ e ]) -> unifyAt t.Offset e elem
                     | _ -> ())
                | Some (ty, false) -> unifyAt t.Offset ty elem
                | None -> ()
        walk m

    and inferLet (n : GreenNode) : Type =
        let isRec =
            tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "rec")
        // `let rec inline` asks for a body copied into itself forever — the
        // inliner refuses recursive candidates, so left accepted the keyword
        // was a silent no-op, which is the one thing `inline` must never be
        (if isRec && tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "inline") then
            match tokensOf n |> List.tryFind (fun t -> t.Kind = Keyword && t.Text = "inline") with
            | Some t -> vecAdd diags (t.Offset, "a recursive function cannot be inline: its body would be copied into itself without end")
            | None -> ())
        // split at `=`
        let mutable seenEq = false
        let before = vecNew<Green> ()
        let after = vecNew<Green> ()
        for c in n.Children do
            match c with
            | GToken t when t.Kind = Operator && t.Text = "=" && not seenEq -> seenEq <- true
            | c -> vecAdd (if seenEq then after else before) c
        let pats =
            vecToList before
            |> List.choose (fun c -> match c with GNode p when isPatKind p.NodeKind -> Some p | _ -> None)
        let vars = dictNew<string, Type> ()
        // a TOP-LEVEL binding owns the written-type-variable scope; a nested
        // let keeps its enclosing binding's scope, as F# scoping demands
        if letDepth = 0 then
            // a CONSTRUCTOR `let` is top-level here but lives inside its class:
            // `Unchecked.defaultof<'d>` names the CLASS' 'd, and a fresh scope
            // minted a new one that nothing could ever settle
            (match classLetScope with
             | Some cv -> for k, v in dictPairs cv do dictSet vars k v
             | None -> ())
            tyScope <- vars
        else
            // SEED IT. The comment above was the intent; `vars` was fresh and
            // empty, so a nested let's WRITTEN type variable minted a brand
            // new variable instead of naming the enclosing binding's. That is
            // unsound — `let f (v : 'T) = let idT (a : 'T) = a in idT "x"`
            // type-checked, because idT's 'T was not f's and generalized —
            // and it is where the adaptive port's GC crash came from:
            //
            //   let inline apply (_k : Index) (o : voption<'C>) (d : Op<'T>) =
            //
            // inside a member of a class generic in 'T and 'C annotates every
            // parameter with the class's variables, so `apply` came out
            // generic in two FRESH ones. The closure the backend lifts for it
            // then has type variables with no relation to the witnesses its
            // enclosing scope encodes, every witness lookup misses, and the
            // `Set` it builds falls back to the tag-scanning shape — whose
            // payload holds a raw int the collector then follows as a pointer.
            //
            // A name the enclosing scope does not know is still freshened, and
            // into `vars` only: a genuinely new 'a in a nested let is that
            // let's own, exactly as in F#.
            for k, v in dictPairs tyScope do dictSet vars k v
        // NOTE: must be called only after EnterLevel — variables created by
        // the ascription have to live at the binding's level to generalize
        let ascriptionOf () =
            vecToList before
            |> List.tryPick (fun c -> match c with GNode t when isTypeKind t.NodeKind -> Some (typeFromNode vars t) | _ -> None)
        // `let r : byref<int> = ...` — the same DECLARATION-driven rule as a
        // byref parameter: reads dereference, writes go through. The
        // declaration is the only sound driver — `ref<'a>` is the SAME
        // ByRefCell type, and a `let r = ref 5` must keep reading as the
        // cell. (Unannotated `let r = f ()` from a byref-returning f keeps
        // cell semantics: writes alias, and a read in a scalar position is
        // now a type error rather than a silent "?".)
        (match vecToList before |> List.tryFind (fun c -> match c with GNode pn -> pn.NodeKind = IdentPat | _ -> false) with
         | Some (GNode bp) ->
             (match vecToList before
                    |> List.tryPick (fun c ->
                        match c with
                        | GNode t when isTypeKind t.NodeKind ->
                            Green.tokens (GNode t)
                            |> List.filter (fun x -> x.Kind = Ident)
                            |> List.tryHead
                        | _ -> None) with
              | Some ht when ht.Text = "byref" || ht.Text = "outref" ->
                  (match Green.firstTokenWhere (fun x -> x.Kind = Ident) (GNode bp) with
                   | Some bt -> dictSet byrefParams bt.Offset true
                   | None -> ())
              | _ -> ())
         | _ -> ())
        let isDestructure =
            (vecToList before |> List.exists (fun c -> match c with GToken t -> t.Kind = Comma | _ -> false))
            // `let (x, y) as whole = e` binds the parts AND the whole — a
            // destructure however simple its inner pattern is (in step with
            // Lower)
            || (match pats with [ p ] -> p.NodeKind = AsPat | _ -> false)
            // `let (k, v) = e` — the parens hide the comma from the token
            // scan, and treating it as a SIMPLE binding bound only k
            || (match pats with
                | [ p ] when p.NodeKind = ParenPat ->
                    p.Children
                    |> List.exists (fun c ->
                        match c with
                        // the parens hold a FLAT comma-separated pattern
                        | GToken t -> t.Kind = Comma
                        // `let (Some v) = …` / or-alternatives are
                        // destructures too — keep in sync with Lower
                        | GNode inner ->
                            inner.NodeKind = ConsPat || inner.NodeKind = ListPat || inner.NodeKind = AppPat)
                    || (p.Children
                        |> List.exists (fun c ->
                            match c with
                            | GToken t -> t.Kind = Operator && t.Text = "|"
                            | _ -> false))
                    || (match p.Children |> List.choose (fun c -> match c with GNode m when isPatKind m.NodeKind -> Some m | _ -> None) with
                        // `let () = ()` — empty parens are the unit pattern
                        | [] -> true
                        // `let (1) = (1)` — a literal asserts, binds nothing
                        | [ one ] when one.NodeKind = LiteralPat -> true
                        // `let (None) = None` — a bare name that RESOLVES to
                        // a union case matches the case, it does not bind
                        | [ one ] when one.NodeKind = IdentPat ->
                            (match Green.firstTokenWhere (fun _ -> true) (GNode one) with
                             | Some t ->
                                 (match dictTryFind useDefs t.Offset with
                                  | Some d -> d.Kind = Resolve.DefCase
                                  | None -> false)
                             | None -> false)
                        | _ -> false)
                | [ p ] ->
                    p.NodeKind = WildcardPat || p.NodeKind = LiteralPat
                    || p.NodeKind = StructTuplePat || p.NodeKind = ListPat
                    // ArrayPat belongs here, and Lower keeps the SAME list —
                    // change one side and you must change the other. Missing
                    // here, `let [| a; b |] = arr` typed as a simple binding
                    // (a := the whole array) while lowering destructured it,
                    // and the two disagreed: one element gave a wrong VALUE,
                    // two gave a type error far from the binding.
                    || p.NodeKind = ArrayPat
                    || p.NodeKind = ConsPat || p.NodeKind = RecordPat
                | _ -> false)
        // every binder of a `let mutable` pattern is assignable —
        // `let mutable struct(h, t) = ...` binds two, through the
        // DESTRUCTURE arm below, not the plain one
        (if tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "mutable") then
            for p in pats do
                for t in Green.tokens (GNode p) do
                    if t.Kind = Ident && (dictTryFind defsAt t.Offset).IsSome then
                        dictSet mutableLets t.Offset true)
        match pats with
        | [] ->
            for c in vecToList after do exprType c |> ignore
            tUnit
        | namePat :: paramPats when not isDestructure ->
            let hasIn =
                tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "in")
            st.EnterLevel ()
            let ascription = ascriptionOf ()
            let nameTy = patType vars namePat
            let paramTys = paramPats |> List.map (patType vars)
            // a declared `when C<'a>` is a GIVEN inside the body: a wanted it
            // entails is already discharged, which is how a closed class like
            // Fractional keeps generic math from inferring a chain of
            // unreduced projections
            let declared =
                vecToList before
                |> List.choose (fun c ->
                    match c with
                    | GNode w when w.NodeKind = WhenDecl -> constraintOf vars w
                    | _ -> None)
            let savedGivens = givens
            givens <- givens @ declared
            // The type parameters this binding WROTE are rigid while its body
            // is typed: the body has to work for every instantiation, so an
            // overload may not choose them. Only overload trials consult the
            // flag — ordinary unification is unchanged, and the flag is
            // cleared before generalization.
            let rigidHere = setRigid vars true
            // with `in`, ONLY the binding body types inside the binding's
            // level: the continuation has to see the GENERALIZED scheme, or
            // `let f x = x in f 1, f "a"` pins f to its first use — so it
            // types after the setScheme below
            let afterAll = vecToList after
            let bodyGreens, contGreens =
                if hasIn then
                    match afterAll with
                    | b :: rest -> [ b ], rest
                    | [] -> [], []
                else afterAll, []
            // a mismatch INSIDE the body (a tuple element, a list item) is the
            // precise report; the ascription would then add a second, vaguer
            // one at the whole expression. F# prints one error, and so do we.
            let diagsBeforeBody = vecLen diags
            let bodyTys =
                // the ASCRIPTION is the body's expectation — it is what lets
                // `let x : GPUTexelCopyTextureInfo = { Texture = t }` pick
                // the annotated record over a flattened derived one
                (match ascription, paramTys with
                 | Some at, [] -> exprExpect <- Some at
                 | _ -> ())
                try bodyGreens |> List.map exprType
                finally
                    // cleared HERE, not at the end of the branch: a rigid
                    // variable that outlives its binding poisons every later
                    // overload trial, and the branches out of this function
                    // are many
                    for v in rigidHere do v.Rigid <- false
            givens <- savedGivens
            // with `in`, the last after-expr is the continuation, the first
            // is the binding body

            let bodyTy =
                match bodyTys, hasIn with
                | b :: _, true -> b
                | _, _ -> (match List.tryLast bodyTys with Some t -> t | None -> st.Fresh ())
            let resultTy =
                match ascription with
                | Some a ->
                    // The ANNOTATION is the target and the body is what flows
                    // into it, so this subsumes exactly as an argument does:
                    // F#'s type-directed conversion makes `let x : obj = 1`
                    // and `let s : seq<int> = [1;2;3]` legal, and a plain
                    // unify rejected both. `box` is the identity at run time
                    // here, so widening to obj costs nothing to emit.
                    // BLAME THE BODY, not the binder: `let x : int = "s"` is
                    // wrong at the string, which is where F# points too.
                    // Reporting at the name sent the reader to a line that is
                    // correct as written.
                    let blameOff =
                        match bodyGreens |> List.tryLast with
                        | Some b ->
                            (match Green.tokens b |> List.tryHead with
                             | Some bt -> Some bt.Offset
                             | None -> None)
                        | None -> None
                    let nameOff =
                        match Green.firstTokenWhere (fun _ -> true) (GNode namePat) with
                        | Some t -> Some t.Offset
                        | None -> None
                    (if vecLen diags > diagsBeforeBody then
                         // already reported inside the body — tie the types
                         // without a second diagnostic
                         unify bodyTy a |> ignore
                     else
                         match (match blameOff with Some o -> Some o | None -> nameOff) with
                         | Some o -> unifyArg o a bodyTy
                         | None -> unify bodyTy a |> ignore)
                    // the binding IS the annotation, not the body's own type.
                    // Under plain unification the two were equal so it never
                    // mattered; subsumption makes them differ, and returning
                    // the body's type left `let x : obj = 1` typed INT — the
                    // annotation silently ignored.
                    a
                | None -> bodyTy
            let funTy = List.foldBack (fun p acc -> TFun (p, acc)) paramTys resultTy
            (match Green.firstTokenWhere (fun _ -> true) (GNode namePat) with
             | Some t -> unifyAt t.Offset nameTy funTy
             | None -> unify nameTy funTy |> ignore)
            // a FORWARD reference from an earlier member of this `let rec ...
            // and` group is holding a variable for this binding: tie it to
            // the real type now, or the use keeps a type nothing taught
            (match Green.firstTokenWhere (fun _ -> true) (GNode namePat) with
             | Some t ->
                 (match dictTryFind forwardVars t.Offset with
                  | Some fv -> unifyAt t.Offset fv funTy
                  | None -> ())
             | None -> ())
            ignore isRec   // rec already works: the name's tvar was bound before the body
            st.ExitLevel ()
            // `use x = e` disposes at the end of the scope. There is no
            // `Dispose` token to key on, so the access is parked at a
            // synthetic offset off the `use` keyword, exactly as the
            // enumerator protocol parks its three
            if paramPats.IsEmpty
               && (tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "use")) then
                let fo =
                    match tokensOf n |> List.tryHead with
                    | Some t -> t.Offset
                    | None -> 0
                let dTy = st.Fresh ()
                let direct = tryResolveDot false (95000000 + fo) resultTy dTy "Dispose"
                // An interface implementation is not an ordinary member:
                // `r.Dispose ()` on a class that only implements IDisposable
                // is a compile error in F#, and member lookup here agrees.
                // But `use` is the one construct that reaches through the
                // interface anyway, so when the direct lookup misses, resolve
                // against the interface the type implements — otherwise the
                // dot stayed parked, lowering found no member and quietly
                // emitted a plain `let`, and the resource was never disposed
                // with nothing said anywhere.
                //
                // NULLARY interfaces only. IDisposable takes no parameters,
                // and a generic one would need the class' declared interface
                // ARGUMENTS, which this site does not have.
                let viaIface =
                    if direct then false
                    else
                        match prune resultTy with
                        | TCon (cn, _) ->
                            (match dictPairs ifaces
                                   |> List.filter (fun (iname, ms) ->
                                       iname <> cn && isSupertypeOf iname cn
                                       && ms |> List.exists (fun (m, _) -> m = "Dispose")) with
                             | (iname, _) :: _ ->
                                 tryResolveDot false (95000000 + fo) (TCon (iname, [])) dTy "Dispose"
                             | [] -> false)
                        | _ -> false
                if not direct && not viaIface then
                    vecAdd pendingDots (95000000 + fo, resultTy, dTy, "Dispose")
                unify dTy (TFun (tUnit, tUnit)) |> ignore
            // generalize and overwrite the monomorphic scheme. A MUTABLE
            // binding never generalizes (the value restriction): its cell is
            // one location, and quantifying it hands every read a fresh copy
            // of a variable the writes can no longer reach — `let mutable
            // acc = mempty` lost its tie to the annotation this way
            let isMutable =
                tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "mutable")
            // the value restriction, FULL form: a parameterless binding
            // whose right-hand side is expansive (an application, a match —
            // anything that COMPUTES) must stay monomorphic. Generalizing
            // `let a = Array.zeroCreate n` hands every use a fresh variable:
            // the writes and the reads stop agreeing on the element type,
            // and inside a generic body the stamper can no longer tie the
            // array's layout to the enclosing instantiation
            let rec nonExpansive (c : Green) =
                match c with
                | GToken _ -> true
                | GNode m ->
                    match m.NodeKind with
                    | LiteralExpr | IdentExpr | LambdaExpr | ObjExpr -> true
                    | ListExpr | ArrayExpr | TupleExpr | StructTupleExpr | ParenExpr ->
                        m.Children |> List.forall nonExpansive
                    | _ -> false
            // EXPLICIT type parameters exempt a binding from the value
            // restriction. `let empty<'k, 'v> : Mp<'k, 'v> = ...` names what
            // it is generic in, which is exactly the promise the restriction
            // exists to withhold from a binding that made no such promise —
            // F# reads it the same way and calls the result a generic value.
            //
            // Without this every use of `MapExt.empty` shared ONE type, so a
            // map bound empty before a loop was tied to the map the loop read
            // from, and storing a pair into it asked `'T` to become `'T * 'T`.
            // That surfaced as an occurs check on the tuple, a long way from
            // the binding that caused it.
            let tyParamNode =
                vecToList before
                |> List.tryPick (fun c ->
                    match c with
                    | GNode t when t.NodeKind = TyParams -> Some t
                    | _ -> None)
            let declaresTyParams = tyParamNode.IsSome
            // AN EXPLICITLY DECLARED TYPE PARAMETER IS QUANTIFIED, whether or
            // not the binding's TYPE mentions it. `let rec union<'K, 'V> (cmp :
            // IEqualityComparer<'K>) (na : SetNode<'K>) (nb : SetNode<'K>)` uses
            // 'V only in a CAST TARGET (`na :?> MapLeaf<'K,'V>`) and in the
            // nodes it builds — so HM generalization, which reads the type,
            // dropped it. It is observable all the same: the cast's success
            // depends on it, and the objects the body constructs carry its
            // witness. Every caller spells `union<'K, 'V>`, so the argument is
            // there to be passed; without the quantifier there was no parameter
            // to pass it in, and the witness fell back to uniform at each use.
            //
            // DECLARED PARAMETERS COME FIRST, in written order: an explicit
            // application (`union<'K, 'V> cmp na nb`) pins positionally against
            // the scheme, so the two orders have to be the one order.
            let declaredParamVars : Var list =
                if letDepth > 0 then []
                else
                    match tyParamNode with
                    | Some tp ->
                        tp.Children
                        |> List.choose (fun c ->
                            match c with
                            | GNode x when isTypeKind x.NodeKind ->
                                (match prune (typeFromNode vars x) with
                                 | TVar v -> Some v
                                 | _ -> None)
                            | _ -> None)
                    | None -> []
            // An ANNOTATION with free type variables is the same promise a
            // `<'k,'v>` makes: `let empty : HashNode<'k,'v> = hmEmpty ()` is a
            // GENERIC VALUE, so it is exempt from the value restriction exactly
            // as an explicitly-parameterized one is. Without this the RHS being
            // an application (`hmEmpty ()`) left it MONOMORPHIC with free body
            // variables — one shared instance whose type-parameter witnesses
            // default, so under the moving collector every HashMap node built
            // from it was traced against the wrong GC nature. The level check
            // in generalizeBinding still refuses an outer-bound variable, so a
            // `let x : 'a = ...` inside a generic body stays mono.
            // only a TOP-LEVEL binding (letDepth = 0) is a generic value: a
            // LOCAL `let dkeys : 'k[] = Array.zeroCreate n` names the enclosing
            // function's variable, which generalizeBinding must NOT quantify —
            // its body is emitted once, inside the enclosing substitution.
            let annotationGeneric =
                letDepth = 0
                && (match ascription with
                    | Some a -> not (List.isEmpty (freeVars (prune a)))
                    | None -> false)
            let expansiveValue =
                paramPats.IsEmpty
                && not declaresTyParams
                && not annotationGeneric
                && (let body =
                        match vecToList after, hasIn with
                        | b :: _, true -> Some b
                        | xs, _ -> List.tryLast xs
                    match body with
                    | Some b -> not (nonExpansive b)
                    | None -> false)
            (match Green.firstTokenWhere (fun t -> t.Kind = Ident) (GNode namePat) with
             | Some t when (dictTryFind defsAt t.Offset).IsSome ->
                 if isMutable || expansiveValue then
                     (if letDepth = 0 then retryBareStatics ())
                     setScheme t.Offset (mono funTy)
                 else
                     let sch0 = generalizeBinding declared funTy
                     let declQ =
                         declaredParamVars
                         // the same level rule GeneralizeWith applies: a
                         // variable an OUTER binding owns is not this one's to
                         // quantify
                         |> List.filter (fun v -> v.Level > st.Level)
                     let sch =
                         if List.isEmpty declQ then sch0
                         else
                             let rest =
                                 sch0.Quantified
                                 |> List.filter (fun q -> not (declQ |> List.exists (fun v -> v.Id = q.Id)))
                             { Quantified = declQ @ rest
                               Constraints = sch0.Constraints
                               Body = sch0.Body }
                     setScheme t.Offset sch
                 // an ACTIVE PATTERN definition must answer its cases'
                 // carrier: the parser spells `(|A|B|)` as `$ap$A$B`. A
                 // total multi-case answers ActiveChoiceN, a partial
                 // (`$ap$A$_`) an option, a single total case its payload
                 // (no constraint). Checked at the DEFINITION: left to the
                 // uses, an unused bad definition was accepted outright —
                 // F# rejects it — and a used one failed far from the
                 // mistake.
                 if t.Text.StartsWith "$ap$" then
                     let rest = substr t.Text 4 (strLen t.Text - 4)
                     let mutable nCases = 0
                     let mutable isPartial = false
                     let mutable partStart = 0
                     for i in 0 .. strLen rest do
                         if i = strLen rest || charAt rest i = '$' then
                             let piece = substr rest partStart (i - partStart)
                             (if piece = "_" then isPartial <- true
                              elif piece <> "" then nCases <- nCases + 1)
                             partStart <- i + 1
                     let rec strip (k : int) (ty : Type) : Type =
                         if k <= 0 then prune ty
                         else
                             match prune ty with
                             | TFun (_, r) -> strip (k - 1) r
                             | other -> other
                     (match strip (List.length paramPats) funTy with
                      | TCon (rn, _) when
                            (if isPartial then rn <> "Option"
                             else nCases > 1 && rn <> ("ActiveChoice" + string nCases)) ->
                          vecAdd diags
                              (t.Offset,
                               (if isPartial then
                                   "a partial active pattern must return an option, not '" + rn + "'"
                                else
                                   "an active pattern with " + string nCases
                                   + " cases must return a " + string nCases
                                   + "-way choice, not '" + rn + "'"))
                      | _ -> ())
             | _ -> ())
            // `let x = e in body` evaluates to the continuation, typed HERE
            // — after generalization — so every use in it instantiates the
            // scheme afresh
            if hasIn then
                (match contGreens |> List.map exprType |> List.tryLast with
                 | Some t -> t
                 | None -> tUnit)
            else tUnit
        | _ ->
            // destructuring: bind all pattern names, unify with the body.
            // With `in` the FIRST after-expr is the value and the last is the
            // continuation — unifying the pattern with the continuation
            // instead is how `let (x, y) = pair () in x + y` reported
            // "int * int vs int", and made the whole let type as unit
            let hasIn =
                tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "in")
            st.EnterLevel ()
            let patTys = pats |> List.map (patType vars)
            // with `in`, ONLY the value types inside the binding's level: the
            // continuation must see the binders' GENERALIZED schemes, so it
            // types after the unify-and-generalize below
            let afterList = vecToList after
            let valueTy, contGreens =
                if hasIn then
                    match afterList with
                    | v :: rest -> Some (exprType v), rest
                    | [] -> None, []
                else
                    (afterList |> List.map exprType |> List.tryLast), []
            st.ExitLevel ()
            // REPORTED, not discarded. `let (p, q) = struct(1, "x")` is an
            // error in F# — one tuple is a struct, the other is not — and
            // swallowing it here let the binding compile and then trap,
            // which is the worst of the three outcomes available.
            let at =
                match pats |> List.tryHead |> Option.bind (fun p -> Green.firstTokenWhere (fun _ -> true) (GNode p)) with
                | Some t -> t.Offset
                | None -> 0
            (match patTys, valueTy with
             | [ single ], Some b -> unifyAt at single b
             | many, Some b -> unifyAt at (TTuple many) b
             | _ -> ())
            // pattern binders GENERALIZE, as F#'s let-polymorphism for
            // non-trivial patterns demands: `let (R2 (a, b)) = R2 ([], [[]])`
            // leaves a and b polymorphic. patType gave each binder a mono
            // scheme; overwrite it now that the value has been unified in —
            // unless the value restriction withholds it (an application
            // COMPUTES; its result is one value at one type)
            let rec nonExpansiveP (c : Green) =
                match c with
                | GToken _ -> true
                | GNode m ->
                    match m.NodeKind with
                    | LiteralExpr | IdentExpr | LambdaExpr -> true
                    | ListExpr | ArrayExpr | TupleExpr | StructTupleExpr | ParenExpr
                    | AppExpr | RecordExpr ->
                        // an application head that RESOLVES to a union case
                        // is a constructor, not a computation — `Some 1` and
                        // `R2 ([], [])` generalize, `f ()` does not
                        (match m.NodeKind with
                         | AppExpr ->
                             (match Green.firstTokenWhere (fun t -> t.Kind = Ident) (GNode m) with
                              | Some t ->
                                  (match dictTryFind useDefs t.Offset with
                                   | Some d -> d.Kind = Resolve.DefCase
                                   | None -> false)
                              | None -> false)
                         | _ -> true)
                        && m.Children |> List.forall nonExpansiveP
                    | _ -> false
            let valueGreen =
                match afterList, hasIn with
                | b :: _, true -> Some b
                | xs, _ -> List.tryLast xs
            let expansive =
                match valueGreen with
                | Some b -> not (nonExpansiveP b)
                | None -> false
            if not expansive then
                let rec binderToks (g : Green) : Token list =
                    match g with
                    | GToken _ -> []
                    | GNode m when m.NodeKind = IdentPat ->
                        (Green.tokens g
                         |> List.filter (fun t ->
                             t.Kind = Ident && t.Text <> "_" && (dictTryFind defsAt t.Offset).IsSome))
                    | GNode m -> m.Children |> List.collect binderToks
                for p in pats do
                    for t in binderToks (GNode p) do
                        (match dictTryFind defSchemes t.Offset with
                         | Some sch when sch.Quantified.IsEmpty ->
                             setScheme t.Offset (generalizeBinding [] sch.Body)
                         | _ -> ())
            if hasIn then
                (match contGreens |> List.map exprType |> List.tryLast with
                 | Some t -> t
                 | None -> tUnit)
            else tUnit

    and inferTypeDecl (n : GreenNode) : unit =
        // EVERY type predeclares its constructors, not just an `and`-chained
        // one. A member body is typed where it stands, so a static member
        // above the `new(...)` it calls found no constructor and its type
        // stayed a VARIABLE — `static member Top = AdaptiveToken(...)` above
        // `internal new(caller)` then fitted every type, and cross-file the
        // imported (unit-lifted) definition flowed into that variable and the
        // use read as the un-applied property (~/claude/fpp-base-snags.md's
        // successor: fpp.rendering's scene.fpp). The call is idempotent — the
        // real pass re-registers the same offsets with its own variables.
        predeclareCtor n
        if pendingStructAttr then
            (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
             | Some t -> dictSet structTypes t.Text true
             | None -> ())
        pendingStructAttr <- false
        if pendingAbstractAttr then
            (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
             | Some t ->
                 dictSet abstractTypes t.Text true
                 dictSet ifaces ("$abstract:" + t.Text) []
             | None -> ())
        pendingAbstractAttr <- false
        curBlockMemberSigs <- dictNew<string, int> ()
        // declared type parameters
        let vars = dictNew<string, Type> ()
        tyScope <- vars
        let tyParams = vecNew<Type> ()
        for m in nodesOf n do
            if m.NodeKind = TyParams then
                // 'a sits inside VarType nodes — walk all descendant tokens,
                // but NOT those of an inline constraint (`'Key : comparison`),
                // whose identifiers name a class rather than a parameter
                let paramToks =
                    m.Children
                    |> List.collect (fun c ->
                        match c with
                        | GNode w when w.NodeKind = WhenDecl -> []
                        | other -> Green.tokens other)
                for t in paramToks do
                    if t.Kind = Ident && t.Text <> "_" && not (dictTryFind vars t.Text).IsSome then
                        let v = st.Fresh ()
                        dictSet vars t.Text v
                        vecAdd tyParams v
        let written =
            match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
            | Some t -> t.Text
            | None -> "?"
        // An extension on an ALIAS extends what the alias NAMES. `type
        // List<'T> with` adds members to ResizeArray, because that is what
        // `List` is — F# reads it the same way, and attaching them to the
        // alias instead left the members on a type nothing has.
        //
        // But NOT for the abbreviation's OWN declaration. The pre-scan
        // registers abbreviations before this runs, so `type MultiSetMap =
        // HashMap<'k, HashSet<'v>>` found ITSELF here, took the name
        // `HashMap`, and re-registered the alias under it — after which
        // every `HashMap<K, V>` in the project expanded with a HashSet
        // wrapped around its value type.
        // ONE structure test for the whole declaration: the alias remap
        // below and the abbreviation registration further down must agree
        // on what an abbreviation is, and two spellings of the same
        // predicate is how they would quietly stop agreeing
        let hasStructure =
            nodesOf n
            |> List.exists (fun m ->
                m.NodeKind = UnionCase || m.NodeKind = RecordRepr
                || m.NodeKind = MemberDecl || m.NodeKind = InterfaceImpl)
        let isAbbreviation =
            not hasStructure
            && (nodesOf n |> List.exists (fun m -> isTypeKind m.NodeKind))
        let plain =
            if isAbbreviation then written
            else
                match dictTryFind aliases written with
                | Some (_, body) ->
                    (match prune body with
                     | TCon (target, _) -> target
                     | _ -> written)
                | None -> written
        // a name redeclared at a DIFFERENT arity — or at the SAME arity in
        // another module — is a DIFFERENT type; the pre-sweep recorded the
        // decoration per declaration, so it is known here
        // `plain` may be the ALIAS-REMAPPED target (`type List<'T> with`
        // extends ResizeArray) — the decorated per-declaration name only
        // takes over when a collision actually renamed THIS declaration
        let name =
            match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
            | Some t ->
                let dn = declaredTypeName path t (vecToList tyParams |> List.length)
                if dn <> t.Text then dn
                else arityName plain (vecToList tyParams |> List.length)
            | None -> arityName plain (vecToList tyParams |> List.length)
        if name <> plain then
            (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
             | Some t -> vecAdd fieldOwnersRaw (t.Offset, "$tyname:" + name)
             | None -> ())
        let selfTy = TCon (name, vecToList tyParams)
        // `inherit Base(...)`: remember the base so member lookup and layout
        // can walk the chain
        (match nodesOf n |> List.tryFind (fun m -> m.NodeKind = InheritDecl) with
         | Some inh ->
             (match nodesOf inh |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
              | Some tn ->
                  // typed in the class' own scope, so `inherit Node<'K>` on
                  // `Pair<'K,'V>` records Node applied to Pair's first param
                  let ownParams =
                      vecToList tyParams
                      |> List.choose (fun t -> match prune t with TVar v -> Some v | _ -> None)
                  let baseTy = typeFromNode vars tn
                  // the instantiation handed to the base, rendered once
                  // solving settles: stamping a construction substitutes the
                  // class' variables, so an inherited layout-dependent
                  // member can specialize at the BASE's own arguments
                  (match Green.firstTokenWhere (fun _ -> true) (GNode tn) with
                   | Some t -> vecAdd pendingBaseInsts (t.Offset, baseTy)
                   | None -> ())
                  // TYPE THE BASE CONSTRUCTOR'S ARGUMENTS, with the base's own
                  // parameter type flowing IN. They were lowered but never
                  // inferred — `inherit Base<'T>("s")` against a base taking
                  // `list<'T>` compiled clean, `--strict` included — and with
                  // nothing typing them no instantiation was recorded, so a
                  // generic value passed here stayed canonical and its witness
                  // went out UNIFORM (`IndexList.trace` reaching
                  // AbstractReader is 6 of fpp.adaptive's sites).
                  //
                  // `exprExpect` is the channel an ordinary argument uses, and
                  // it is REQUIRED here, not a refinement: typing the argument
                  // bottom-up and unifying afterwards rejects `(<>) "Input"`
                  // passed where `obj -> bool` is declared (F# accepts it; the
                  // expectation is what pins 'a to obj before the literal is
                  // typed), and it records the instantiation at `obj`, which is
                  // WORSE than the flagged fallback it replaces.
                  let baseArgNodes = nodesOf inh |> List.filter (fun m -> isExprish m.NodeKind)
                  // the token Lower keys the base call by: the last segment
                  // of the NamedType (Lower's `baseNameTok`)
                  let rec baseNameTok (g : GreenNode) : Token option =
                      if g.NodeKind = NamedType then
                          Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode g)
                      else
                          match nodesOf g |> List.tryFind (fun m -> m.NodeKind = NamedType || m.NodeKind = AppType) with
                          | Some inner -> baseNameTok inner
                          | None -> Green.firstTokenWhere (fun t -> t.Kind = Ident) (GNode g)
                  if not (List.isEmpty baseArgNodes) then
                      let ctorParams =
                          match prune baseTy with
                          | TCon (bn, _) ->
                              let byArity =
                                  realCtors ctors bn
                                  |> List.filter (fun (_, csch) ->
                                        let rec arity (t : Type) (n : int) =
                                            match prune t with TFun (_, r) -> arity r (n + 1) | _ -> n
                                        arity csch.Body 0 = List.length baseArgNodes)
                              // SEVERAL constructors take this many arguments:
                              // the argument TYPES choose, as at a construction.
                              // `inherit Event(value)` with `new(value : int)`
                              // beside the primary `Event(data : Data)` called
                              // the primary with an int and read 0 for every
                              // field — no diagnostic anywhere.
                              let cands =
                                  match byArity with
                                  | _ :: _ :: _ ->
                                      let argTys = baseArgNodes |> List.map (fun m -> exprType (GNode m))
                                      let fitting =
                                          byArity |> List.filter (fun (_, csch) ->
                                              let rec peelT (t : Type) (acc : Type list) =
                                                  match prune t with
                                                  | TFun (a2, r) -> peelT r (acc @ [ a2 ])
                                                  | _ -> acc
                                              let ps = peelT (st.Instantiate csch) []
                                              List.length ps = List.length argTys
                                              && List.forall2 (fun p a -> (Types.unifyTrial false p a).IsNone) ps argTys)
                                      (match fitting with
                                       | picked :: _ -> [ picked ]
                                       | [] -> byArity)
                                  | _ -> byArity
                              (match cands, inh |> baseNameTok with
                               | [ (o, _) ], Some bt -> vecAdd ctorSitesRaw (bt.Offset, o)
                               | _ -> ())
                              (match cands with
                               | [ (_, csch) ] ->
                                   let cty = st.Instantiate csch
                                   let rec peelC (t : Type) (acc : Type list) =
                                       match prune t with
                                       | TFun (a2, r) -> peelC r (acc @ [ a2 ])
                                       | res -> acc, res
                                   let ps, res = peelC cty []
                                   // pin the class' arguments first, so a
                                   // parameter mentioning 'T is expected at the
                                   // base's instantiation and not at a fresh var
                                   Types.unify res baseTy |> ignore
                                   if List.length ps = List.length baseArgNodes then ps else []
                               | _ -> [])
                          | _ -> []
                      baseArgNodes
                      |> List.iteri (fun i m ->
                            (match List.tryItem i ctorParams with
                             | Some pt -> exprExpect <- Some pt
                             | None -> exprExpect <- None)
                            let at = exprType (GNode m)
                            match List.tryItem i ctorParams with
                            | Some pt ->
                                (match Green.firstTokenWhere (fun _ -> true) (GNode m) with
                                 | Some at0 -> unifyArg at0.Offset pt at
                                 | None -> ())
                            | None -> ())
                  // `and IAdaptiveValue<'T> = inherit IAdaptiveValue` names
                  // the SAME key as the type being declared, because a type
                  // is keyed by its bare name. Recording it would make the
                  // type its own base and the member walk would never end.
                  match prune baseTy with
                  | TCon (b, _) when b = name -> ()
                  | TCon (b, _) when (dictTryFind unionsReg b).IsSome || (dictTryFind recordsReg b).IsSome ->
                      // a union or record is not a base class — recording it
                      // silently accepted `inherit DiscUnion` and the
                      // "subclass" ran with no base at all
                      (match Green.firstTokenWhere (fun _ -> true) (GNode tn) with
                       | Some t -> vecAdd diags (t.Offset, "cannot inherit from '" + b + "': it is not a class")
                       | None -> ())
                  | TCon (b, _) when
                        (dictTryFind ifaces b).IsSome && (dictTryFind ctors b).IsNone
                        // an INTERFACE inheriting an interface is the normal
                        // spelling — only a CLASS may not `inherit` one
                        && not (let ms = nodesOf n |> List.filter (fun m -> m.NodeKind = MemberDecl)
                                not (List.isEmpty ms)
                                && ms |> List.forall (fun m ->
                                       tokensOf m |> List.exists (fun tk -> tk.Kind = Keyword && tk.Text = "abstract"))) ->
                      (match Green.firstTokenWhere (fun _ -> true) (GNode tn) with
                       | Some t -> vecAdd diags (t.Offset, "'" + b + "' is an interface — implement it with `interface " + b + " with`, not `inherit`")
                       | None -> ())
                  | _ -> dictSet bases name (ownParams, baseTy)
              | None -> ())
         | None -> ())
        // A CONCRETE class must fill every abstract slot it inherits. Left
        // unimplemented the slot stays 0, `$novt`, and the call TRAPS when
        // reached — accepted at compile time and dead at run time, which is
        // the shape this compiler refuses to ship. `[<AbstractClass>]` opts
        // out, exactly as in F#.
        //
        // Only the members declared on the base are checked, not the whole
        // chain: a base that inherits its own abstract slots is checked at
        // ITS declaration, so a missing one is reported once, where it is
        // introduced, rather than again at every descendant.
        currentBase <-
            match dictTryFind bases name with
            | Some (_, bt) -> Some bt
            | None -> None
        // this declaration's source span: uses inside it may reach the
        // type's private members (extensions included — each `type X with`
        // block adds its own span)
        (match Green.tokens (GNode n) with
         | (first :: _) as ts ->
             let last = List.last ts
             let prev = match dictTryFind ownerRanges name with Some l -> l | None -> []
             dictSet ownerRanges name ((first.Offset, last.Offset + strLen last.Text) :: prev)
         | [] -> ())
        // Any abstract member declares a dispatch slot — on a pure interface
        // (all members abstract) or on a base class with overridable methods.
        let memberDecls = nodesOf n |> List.filter (fun m -> m.NodeKind = MemberDecl)
        let isAbstractM (m : GreenNode) =
            tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "abstract")
        // A VALUE TYPE cannot dispatch, inherit, or run a constructor body of
        // `let`s — F# rejects all three, and here each was worse than
        // rejected: accepted and silently broken. The abstract slot has no
        // vtable to land in (a struct receiver carries no header), `inherit`
        // has no base object to embed, and a class-body `let` was DROPPED
        // WHOLE, side effects included.
        (if (dictTryFind structTypes name).IsSome
            || (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                | Some t -> (dictTryFind structTypes t.Text).IsSome
                | None -> false) then
            for m in memberDecls |> List.filter isAbstractM do
                (match tokensOf m |> List.filter (fun t -> t.Kind = Ident) with
                 | [ _; nm ] | [ nm ] -> vecAdd diags (nm.Offset, "a struct cannot declare an abstract member: a value has no vtable to dispatch through")
                 | _ -> ())
            (match nodesOf n |> List.tryFind (fun m -> m.NodeKind = InheritDecl) with
             | Some ih ->
                 (match Green.firstTokenWhere (fun _ -> true) (GNode ih) with
                  | Some t -> vecAdd diags (t.Offset, "a struct cannot inherit: a value embeds no base object")
                  | None -> ())
             | None -> ())
            for m in nodesOf n do
                // `static let` is legal on a struct (the adaptive port's
                // CountingHashSet keeps its Traceable instances that way);
                // it is the INSTANCE `let` — a constructor body a value
                // type does not run — that F# forbids and this dropped
                if m.NodeKind = LetDecl
                   && not (tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static")) then
                    match Green.firstTokenWhere (fun _ -> true) (GNode m) with
                    | Some lt -> vecAdd diags (lt.Offset, "a struct cannot contain an instance `let` binding")
                    | None -> ()
            // a struct field OF THE STRUCT'S OWN TYPE has no finite layout —
            // the value would contain itself by value. Checked on the raw
            // written name: the field walk below prunes through aliases, but
            // the direct self-reference is what the layout recursion dies on.
            let selfNames =
                [ name ]
                @ (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                   | Some t when t.Text <> name -> [ t.Text ]
                   | _ -> [])
            // a field whose TYPE names the struct itself has no finite
            // layout. The first Ident of a val field / record field is the
            // field's NAME — a field may legitimately be NAMED like the
            // type — so only identifiers after it are the type's.
            let checkFieldTokens (toks : Token list) =
                match toks |> List.filter (fun t -> t.Kind = Ident) with
                // exactly ONE type identifier, and it is the struct: the
                // BARE self type. `S option` stays legal — the option is a
                // heap reference, so the layout is finite (matching F#,
                // which rejects only the by-value cycle).
                | [ _name; only ] when List.contains only.Text selfNames ->
                    vecAdd diags (only.Offset, "a struct cannot contain a field of its own type: the value would have no finite size")
                | _ -> ()
            for m in nodesOf n do
                if m.NodeKind = MemberDecl
                   && tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "val") then
                    checkFieldTokens (Green.tokens (GNode m))
                elif m.NodeKind = RecordRepr then
                    for f in nodesOf m do
                        if f.NodeKind = RecordField then
                            checkFieldTokens (Green.tokens (GNode f)))
        let memberNameTok (m : GreenNode) =
            match tokensOf m |> List.filter (fun t -> t.Kind = Ident) with
            | [ _; nm ] -> Some nm
            | [ nm ] -> Some nm
            | _ -> None
        // ONE NAME, ONE SLOT. A vtable row is keyed by (interface, member),
        // so a second abstract of the same name takes the first one's row and
        // makes it unreachable — a call lands on whichever registered last.
        // F# rejects the declaration, and the CLASS-member side of this rule
        // is already enforced at its declaration; this is the interface side.
        for m in memberDecls do
            if not (isAbstractM m)
               || tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "default") then
                match memberNameTok m with
                | Some t ->
                    dictSet concreteMembers (name + "." + t.Text) true
                    let prev = match dictTryFind ifaces ("$concrete:" + name) with Some l -> l | None -> []
                    if not (prev |> List.exists (fun (m, _) -> m = t.Text)) then
                        dictSet ifaces ("$concrete:" + name) (prev @ [ (t.Text, 0) ])
                | None -> ()
        let seenAbstract = dictNew<string, bool> ()
        for m in memberDecls |> List.filter isAbstractM do
            // `abstract inline` is a contradiction now that `inline` is
            // real: inlining copies a KNOWN body to the call site, and an
            // abstract member's body is chosen by dispatch at run time
            if tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "inline") then
                (match memberNameTok m with
                 | Some t -> vecAdd diags (t.Offset, "an abstract member cannot be inline: there is no known body to copy to the call site")
                 | None -> ())
            match memberNameTok m with
            | Some t ->
                if (dictTryFind seenAbstract t.Text).IsSome then
                    vecAdd diags
                        (t.Offset,
                         "duplicate abstract member '" + t.Text + "' on " + name
                         + ": one name is one dispatch slot, so the second is unreachable")
                else dictSet seenAbstract t.Text true
            | None -> ()

        // An INTERFACE inheriting an interface inherits its slots; it does
        // not fill them — the implementing CLASS does. `IOpReader\`2 :
        // IAdaptiveObject` is that shape, and it is the normal spelling.
        let isInterfaceDecl =
            not (List.isEmpty memberDecls) && List.forall isAbstractM memberDecls
        // and an EXTENSION (`type X with ...`) is not a declaration of X at
        // all — it adds members to a type declared elsewhere, so it neither
        // owns X's slots nor has to fill them. `type IOpReader<..> with` in
        // the adaptive port is exactly this, and reads as a concrete type
        // with a base to every test above.
        let isExtensionDecl =
            tokensOf n |> List.exists (fun k -> k.Kind = Keyword && k.Text = "with")
            && not (tokensOf n |> List.exists (fun k -> k.Kind = Operator && k.Text = "="))
        // Three extension shapes F# rejects and this compiler used to accept
        // AND SILENTLY BREAK — each found by running the accepted program:
        //
        //  * an extension on a BUILTIN type. `string`'s members are a fixed
        //    builtin set (DIVERGENCES.md), so the added member resolves to
        //    nothing — and the statement using it was DROPPED WHOLE: the
        //    program ran, printed nothing, exit 0.
        //  * a `let` inside an extension block: silently discarded, effects
        //    included.
        //  * an `override` inside an extension block: registered nowhere the
        //    dispatch looks, so the real method keeps answering.
        (if isExtensionDecl then
            (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
             | _ -> ())
            for m in nodesOf n do
                if m.NodeKind = LetDecl then
                    // the binder is inside an IdentPat NODE, so direct tokens
                    // hold only the `let` keyword — blame that
                    match Green.firstTokenWhere (fun _ -> true) (GNode m) with
                    | Some lt -> vecAdd diags (lt.Offset, "a `let` binding is not allowed in a type extension")
                    | None -> ()
                elif m.NodeKind = MemberDecl
                     && tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "override") then
                    match tokensOf m |> List.tryFind (fun t -> t.Kind = Ident) with
                    | Some ot -> vecAdd diags (ot.Offset, "an `override` is not allowed in a type extension: dispatch never sees it, so the original method keeps answering")
                    | None -> ())
        // `abstractTypes` is keyed by the token as WRITTEN, while `name` may
        // carry the arity decoration (`AbstractReader\`2`) — ask under both,
        // or an [<AbstractClass>] at a second arity looks concrete
        let isAbstractDecl =
            (dictTryFind abstractTypes name).IsSome
            || (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                | Some t -> (dictTryFind abstractTypes t.Text).IsSome
                | None -> false)
        (if not isAbstractDecl && not isInterfaceDecl && not isExtensionDecl then
            // what THIS class supplies, then each ancestor in turn: a slot is
            // filled by the nearest type below the one that declared it
            let have = dictNew<string, bool> ()
            for m in memberDecls do
                match memberNameTok m with
                | Some t -> dictSet have t.Text true
                | None -> ()
            let mutable cur =
                match dictTryFind bases name with
                | Some (_, TCon (bn, _)) -> Some bn
                | _ -> None
            let seenTy = dictNew<string, bool> ()
            let mutable fuel = 32
            while cur.IsSome && fuel > 0 do
                fuel <- fuel - 1
                let bn = cur.Value
                if (dictTryFind seenTy bn).IsSome then cur <- None
                else
                dictSet seenTy bn true
                (match dictTryFind ifaces bn with
                 | Some slots ->
                     for mn, _ in slots do
                         if (dictTryFind have mn).IsNone
                            && (dictTryFind concreteMembers (bn + "." + mn)).IsNone
                            && not (List.contains mn (concreteOf bn)) then
                             match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                             | Some t ->
                                 vecAdd diags
                                     (t.Offset,
                                      name + " does not implement inherited abstract member '"
                                      + bn + "." + mn + "'")
                             | None -> ()
                 | None -> ())
                // anything this ancestor supplies counts as filled for the
                // ancestors above it
                for k, _ in dictPairs concreteMembers do
                    if k.StartsWith (bn + ".") then
                        dictSet have (k.Substring (strLen bn + 1)) true
                for mn in concreteOf bn do dictSet have mn true
                cur <-
                    match dictTryFind bases bn with
                    | Some (_, TCon (nb, _)) -> Some nb
                    | _ -> None)
        if memberDecls |> List.exists isAbstractM then
            dictSet ifaces name
                (memberDecls
                 |> List.filter isAbstractM
                 |> List.choose (fun m ->
                     let nameTok =
                         match tokensOf m |> List.filter (fun t -> t.Kind = Ident) with
                         | [ _; nm ] -> Some nm
                         | [ nm ] -> Some nm
                         | _ -> None
                     nameTok |> Option.map (fun t ->
                         // a TYPE-ONLY abstract (`abstract Apply : 'D -> 'D`)
                         // declares its parameters as arrows, not patterns —
                         // the count feeds eta-expansion of member VALUES,
                         // so a method must not look like a getter
                         let patCount = nodesOf m |> List.filter (fun p -> isPatKind p.NodeKind) |> List.length
                         let arity =
                             if patCount > 0 then patCount
                             else
                                 let rec arrows (g : GreenNode) =
                                     if g.NodeKind = FunType then
                                         match nodesOf g |> List.filter (fun x -> isTypeKind x.NodeKind) |> List.rev with
                                         | cod :: _ -> 1 + arrows cod
                                         | [] -> 1
                                     else 0
                                 match nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                                 | Some ty -> arrows ty
                                 | None -> 0
                         t.Text, arity)))
        // type abbreviation: register for same-file expansion
        if not hasStructure then
            match nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
            | Some repr ->
                let body = typeFromNode vars repr
                let paramVars =
                    vecToList tyParams
                    |> List.choose (fun t -> match prune t with TVar v -> Some v | _ -> None)
                dictSet aliases name (paramVars, body)
                (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                 | Some nt -> dictSet aliases ("$aliasdecl:" + path + ":" + string nt.Offset) (paramVars, body)
                 | None -> ())
            | None -> ()
        let paramVarList () =
            vecToList tyParams
            |> List.choose (fun t -> match prune t with TVar v -> Some v | _ -> None)
        // `type Box<'a> when Ordered<'a> = ...` — the type's own context. It
        // travels on the CONSTRUCTOR's scheme, so building a Box<Opaque>
        // wants Ordered<Opaque> the way any other call would, and F#'s
        // inline spelling (`<'a when 'a : comparison>`) lands in the same
        // place: `constraintOf` reads both.
        let declaredTypeCons =
            nodesOf n
            |> List.filter (fun m -> m.NodeKind = WhenDecl)
            |> List.choose (constraintOf vars)
        let inlineTypeCons =
            nodesOf n
            |> List.filter (fun m -> m.NodeKind = TyParams)
            |> List.collect (fun m ->
                    m.Children
                    |> List.choose (fun c ->
                        match c with
                        | GNode w when w.NodeKind = WhenDecl -> constraintOf vars w
                        | _ -> None))
        let typeCons = declaredTypeCons @ inlineTypeCons
        // an ENUM (every case an `= literal`) is a bare integer at run
        // time: Unmanaged, derived like a fieldless struct
        (let cases2 = nodesOf n |> List.filter (fun m -> m.NodeKind = UnionCase)
         if not (List.isEmpty cases2)
            && cases2 |> List.forall (fun m ->
                   tokensOf m |> List.exists (fun t -> t.Kind = Operator && t.Text = "=")) then
             vecAdd unmanagedCands (name, [], [])
             deriveUnmanaged name [] [])
        (if nodesOf n |> List.exists (fun m -> m.NodeKind = UnionCase) then
            dictSet unionsReg name true)
        // one union, one name per case — a duplicate silently registered
        // the LAST declaration and every construction/match of the first
        // meant the other
        (let caseSeen = dictNew<string, bool> ()
         for m in nodesOf n do
             if m.NodeKind = UnionCase then
                 match tokensOf m |> List.tryFind (fun t -> t.Kind = Ident) with
                 | Some t ->
                     if (dictTryFind caseSeen t.Text).IsSome then
                         vecAdd diags (t.Offset, "the union " + name + " declares the case '" + t.Text + "' twice")
                     dictSet caseSeen t.Text true
                 | None -> ())
        // union cases become constructor schemes
        //
        // everything in a TYPE body — members, let fields, do blocks —
        // resolves its constraints eagerly: there is no constraint-carrying
        // scheme on the class' variables for a deferral to ride, and the
        // stamp machinery re-resolves per instantiation from the eager pick
        let wasBody = inMemberBody
        inMemberBody <- true
        let mutable pendingCustomOp : string option = None
        for m in nodesOf n do
            match m.NodeKind with
            | AttributeList ->
                let atoks = Green.tokens (GNode m)
                if atoks |> List.exists (fun t -> t.Kind = Ident && t.Text = "CustomOperation") then
                    match atoks |> List.tryFind (fun t -> t.Kind = StringLit) with
                    | Some sct ->
                        // strip the surrounding quotes without String.Trim(char)
                        // (the self-host prelude has only the no-arg Trim)
                        let raw = sct.Text
                        let unq =
                            if strLen raw >= 2 && charAt raw 0 = '"' && charAt raw (strLen raw - 1) = '"'
                            then substr raw 1 (strLen raw - 2) else raw
                        pendingCustomOp <- Some unq
                    | None -> ()
            | RecordRepr ->
                dictSet recordsReg name true
                // project-wide: another file deriving an instance for this
                // record needs to know it IS one (its fields already travel)
                dictSet ifaces ("$record:" + name) []
                (if (dictTryFind structTypes name).IsSome then
                    let fts =
                        nodesOf m
                        |> List.filter (fun f -> f.NodeKind = RecordField)
                        |> List.choose (fun f ->
                            nodesOf f |> List.tryFind (fun x -> isTypeKind x.NodeKind)
                            |> Option.map (typeFromNode vars))
                    vecAdd unmanagedCands (name, paramVarList (), fts)
                    deriveUnmanaged name (paramVarList ()) fts)
                for f in nodesOf m do
                    if f.NodeKind = RecordField then
                        let nameTok = tokensOf f |> List.tryFind (fun t -> t.Kind = Ident)
                        let tyNode = nodesOf f |> List.tryFind (fun x -> isTypeKind x.NodeKind)
                        (match nameTok, tyNode with
                         | Some t, Some tn ->
                             // `?F : T` — an OPTIONAL field: the stored type
                             // is option<T>, a literal may omit it (None), a
                             // bare value wraps in Some, `?F = e` passes the
                             // option — the optional-ARGUMENT conventions
                             let isOpt = tokensOf f |> List.exists (fun tk -> tk.Kind = Operator && tk.Text = "?")
                             let ft0 = typeFromNode vars tn
                             let ft = if isOpt then TCon ("Option", [ ft0 ]) else ft0
                             if isOpt && (dictTryFind structTypes name).IsSome then
                                 vecAdd diags (t.Offset, "a [<Struct>] record cannot have optional fields")
                             recordDef t ft
                             let info =
                                 { TypeName = name; Params = paramVarList (); Quantified = []
                                   FieldType = ft; DefKey = None; IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
                             // bare name: last declaration wins (F# shadowing);
                             // qualified key: dot-access on a known record type
                             setField t.Text info
                             setField (name + "." + t.Text) info
                             if isOpt then setField (name + "." + t.Text + "$opt") info
                             // mutability rides the PROJECT-WIDE fields
                             // table under a prefix key no field scan can
                             // match (a suffix key read as a real field and
                             // broke the struct layouts; a local dict lost
                             // cross-file declarations)
                             if tokensOf f |> List.exists (fun tk -> tk.Kind = Keyword && tk.Text = "mutable") then
                                 setField ("$mut:" + name + "." + t.Text) info
                         | _ -> ())
            | UnionCase ->
                let caseTok = tokensOf m |> List.tryFind (fun t -> t.Kind = Ident)
                // a case name must start uppercase (F#'s FS0053) — and here
                // it is not just fidelity: this compiler's own pattern rule
                // reads a lowercase identifier in a case pattern as a BINDER
                // whenever the case is out of scope, so a lowercase case
                // declares something that silently stops matching the moment
                // an `open` is missing
                (match caseTok with
                 | Some t when strLen t.Text > 0 && charAt t.Text 0 >= 'a' && charAt t.Text 0 <= 'z' ->
                     vecAdd diags (t.Offset, "union case '" + t.Text + "' must start with an uppercase letter")
                 | _ -> ())
                let hasArrow = hasOpToken "->" m
                let isGadt = hasArrow || hasOpToken ":" m
                let tyNodes = nodesOf m |> List.filter (fun x -> isTypeKind x.NodeKind)
                let ctorTy =
                    if hasArrow then
                        // `| Lit of value : int -> E<int>` — the arrow
                        // names the case's result instantiation; payload
                        // and result vars share the case's scope
                        match tyNodes with
                        | payload :: res :: _ ->
                            TFun (typeFromNode vars payload, typeFromNode vars res)
                        | [ only ] -> typeFromNode vars only
                        | [] -> selfTy
                    elif isGadt then
                        // payload-less refined case: `| Nil : E<unit>`
                        match tyNodes with
                        | res :: _ -> typeFromNode vars res
                        | [] -> selfTy
                    else
                        match tyNodes with
                        | tn :: _ -> TFun (typeFromNode vars tn, selfTy)
                        | [] -> selfTy
                // an EXISTENTIAL case: `when C<'m>` on the case makes the
                // constructor a constrained function, and marks the case
                // for dictionary packing (of-form scope only in v1)
                let caseCons =
                    nodesOf m
                    |> List.filter (fun x ->
                        x.NodeKind = WhenDecl
                        && not (tokensOf x |> List.exists (fun tk ->
                               tk.Kind = Operator && tk.Text = ":>")))
                    |> List.choose (constraintOf vars)
                // `when 'a :> IFace` bounds a case variable by an
                // interface — the value carries its vtable, so nothing is
                // packed; the bound licenses dispatch in the branch
                let subWhens =
                    nodesOf m |> List.filter (fun x -> x.NodeKind = WhenDecl)
                    |> List.choose (fun w ->
                        let ts = Green.tokens (GNode w)
                        if ts |> List.exists (fun tk -> tk.Kind = Operator && tk.Text = ":>") then
                            let ids = ts |> List.filter (fun tk -> tk.Kind = Ident)
                            (match ids, List.tryLast ids with
                             | v0 :: _, Some ifc when v0.Text <> ifc.Text ->
                                 Some (v0.Text, ifc.Text)
                             | _ -> None)
                        else None)
                (match caseTok with
                 | Some t when (dictTryFind defsAt t.Offset).IsSome ->
                     let qs = ctorQuantified (vecToList tyParams) ctorTy
                     let sch = { Quantified = qs; Constraints = caseCons; Body = ctorTy }
                     setScheme t.Offset sch
                     (if not (List.isEmpty caseCons) then
                         match caseCons with
                         | c0 :: _ -> dictSet existCtor (path, t.Offset) (t.Text + ":" + c0.Class)
                         | [] -> ())
                     (if not (List.isEmpty subWhens) then
                         let entries =
                             subWhens |> List.choose (fun (vn, ifc) ->
                                 match dictTryFind vars vn with
                                 | Some vt ->
                                     (match prune vt with
                                      | TVar vv ->
                                          (match qs |> List.tryFindIndex (fun q -> prunedId q = prunedId vv) with
                                           | Some qi -> Some (qi, ifc)
                                           | None -> None)
                                      | _ -> None)
                                 | None -> None)
                         if not (List.isEmpty entries) then
                             dictSet existSubCtor (path, t.Offset) entries)
                     recordDef t ctorTy
                 | _ -> ())
                // the case shape, for derived Arb instances
                (match caseTok with
                 | Some t ->
                     if isGadt then dictSet unionGadt name true
                     else
                         let comps =
                             match ctorTy with
                             | TFun (p, _) ->
                                 (match prune p with
                                  | TTuple ts -> ts
                                  | one -> [ one ])
                             | _ -> []
                         let prev =
                             match dictTryFind unionCasesReg name with
                             | Some (_, cs) -> cs
                             | None -> []
                         dictSet unionCasesReg name (paramVarList (), prev @ [ (t.Text, comps) ])
                         // the CASE LIST rides the project-wide interface
                         // table under `$union:` — Lower only ever looks an
                         // interface up by name, and the table already travels
                         // into the prelude cache and into libraries, which is
                         // what a match in ANOTHER file needs to know
                         dictSet ifaces ("$union:" + name)
                             ((prev @ [ (t.Text, comps) ]) |> List.map (fun (cn, cs) -> cn, List.length cs))
                         // and WHERE each case's constructor scheme lives, so
                         // another file can derive the union's structural
                         // instances (`foreignUnionShape`)
                         let prevAt = match dictTryFind ifaces ("$unioncase:" + name) with Some l -> l | None -> []
                         dictSet ifaces ("$unioncase:" + name)
                             (prevAt @ [ (t.Text + "|" + path + ":" + string t.Offset, List.length prevAt) ])
                 | None -> ())
            | LetDecl ->
                // CONSTRUCTOR code runs under the class' own context, as a
                // member body does: `let size = Dimension.count
                // (Unchecked.defaultof<'d>)` in `Fixed<'d, 'a when
                // Dimension<'d>>` had no given to discharge it and was reported
                // "still open", while the same call in a MEMBER compiled
                let isStaticLet = tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static")
                let savedGivens = givens
                if not isStaticLet then givens <- givens @ typeCons
                if not isStaticLet then classLetScope <- Some vars
                inferLet m |> ignore
                classLetScope <- None
                (if not isStaticLet && not (List.isEmpty typeCons) then solveWanted ())
                givens <- savedGivens
                // ... and the `static let` the members read: it is per
                // instantiation for the same reason, and its scheme has to
                // quantify the class' parameters or a member stamped at int
                // has nothing to settle when it names the global.
                if (tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static"))
                   && not (List.isEmpty (paramVarList ())) then
                    (match nodesOf m
                           |> List.tryFind (fun c2 -> c2.NodeKind = IdentPat)
                           |> Option.bind (fun ip -> Green.firstTokenWhere (fun t -> t.Kind = Ident) (GNode ip)) with
                     | Some bt ->
                         (match dictTryFind defSchemes bt.Offset with
                          | Some sch ->
                              let cps =
                                  paramVarList ()
                                  |> List.filter (fun cp -> not (sch.Quantified |> List.exists (fun q -> q.Id = cp.Id)))
                              // spelled out, NOT `{ sch with ... }`: a record
                              // literal resolves by FIELD-NAME SET and
                              // `Quantified` belongs to FieldInfo as well, so
                              // the copy-update read as a FieldInfo and the
                              // dogfooding gate reported "Scheme vs FieldInfo"
                              // on this compiler's own source.
                              if not (List.isEmpty cps) then
                                  setScheme bt.Offset
                                      { Quantified = sch.Quantified @ cps
                                        Constraints = sch.Constraints
                                        Body = sch.Body }
                          | None -> ())
                     | None -> ())
            // a `do` block in a class body is CONSTRUCTOR code and has to be
            // typed like any other: without this its dot-accesses never
            // resolved, so `do db.SetInput ...` reached emission as an
            // unknown field — and only when something made it reachable
            | BlockExpr -> exprType (GNode m) |> ignore
            | MemberDecl when tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "val") ->
                // `val mutable X : T` is a field declaration
                (match tokensOf m |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast,
                       nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                 | Some nameTok, Some tyNode ->
                     let ft = typeFromNode vars tyNode
                     recordDef nameTok ft
                     let info =
                         { TypeName = name; Params = paramVarList (); Quantified = []
                           FieldType = ft; DefKey = None; IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
                     setField nameTok.Text info
                     setField (name + "." + nameTok.Text) info
                     if tokensOf m |> List.exists (fun tk -> tk.Kind = Keyword && tk.Text = "mutable") then
                         setField ("$mut:" + name + "." + nameTok.Text) info
                 | _ -> ())
            | MemberDecl when tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "new") ->
                // an explicit constructor determines how the type is built
                let ps = nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind)
                let argTy =
                    match ps |> List.map (patType vars) with
                    | [] -> tUnit
                    | [ one ] -> one
                    | many -> TTuple many
                // A secondary constructor BUILDS THIS TYPE AT ITS OWN
                // ARGUMENTS: `new() = Fixed(Unchecked.defaultof<'a>)` delegates
                // to the primary, and that call's fresh `'d` is the class' 'd.
                // Typed and discarded, it was left free, stamped at obj, and
                // `Dimension.count` at obj was a stub. Under the class' context,
                // as constructor `let`s are.
                let savedGivens = givens
                givens <- givens @ typeCons
                let bodyTys =
                    nodesOf m
                    |> List.filter (fun b -> isExprish b.NodeKind)
                    |> List.map (fun b -> b, exprType (GNode b))
                (match List.tryLast bodyTys with
                 | Some (b, bt) ->
                     (match prune bt, prune selfTy with
                      | TCon (bn, bargs), TCon (sn, sargs) when bn = sn && List.length bargs = List.length sargs ->
                          (match Green.firstTokenWhere (fun _ -> true) (GNode b) with
                           | Some bt0 -> unifyAt bt0.Offset bt selfTy
                           | None -> ())
                      | _ -> ())
                 | None -> ())
                (if not (List.isEmpty typeCons) then solveWanted ())
                givens <- savedGivens
                let ctorTy = TFun (argTy, selfTy)
                let csch = { Quantified = ctorQuantified (vecToList tyParams) ctorTy; Constraints = typeCons; Body = ctorTy }
                // With no primary constructor the FIRST `new` is what the
                // type name denotes; any others live at their own keyword.
                // only what a real declaration registered: a predeclared
                // entry is a placeholder this registration replaces
                let prior = realCtors ctors name
                let typeTok = tokensOf n |> List.tryFind (fun t -> t.Kind = Ident)
                let siteOffset =
                    match typeTok with
                    | Some tt when List.isEmpty prior && (dictTryFind defsAt tt.Offset).IsSome -> Some tt.Offset
                    | _ ->
                        tokensOf m
                        |> List.tryFind (fun t -> t.Kind = Keyword && t.Text = "new")
                        |> Option.map (fun t -> t.Offset)
                (match siteOffset with
                 | Some off ->
                     setScheme off csch
                     dictSet predeclaredCtorOffsets off false
                     dictSet ctors name (prior @ [ off, csch ])
                     setCtorParamNames name off (paramNames m)
                 | None -> ())
            | MemberDecl ->
                (match pendingCustomOp, memberNameOf m with
                 | Some opName, Some mnt -> vecAdd customOpsRaw (name, opName, mnt.Text)
                 | _ -> ())
                pendingCustomOp <- None
                let wasMember = inMemberBody
                inMemberBody <- true
                inferMember name vars (paramVarList ()) selfTy None m
                inMemberBody <- wasMember
                // `override` must OVERRIDE something: a base-chain member
                // of the same name (same-file resolution, like the inherit
                // checks). The object overrides are always overridable.
                (if tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "override") then
                    match memberNameOf m with
                    | Some nt when
                        not (List.contains nt.Text [ "ToString"; "GetHashCode"; "Equals"; "Finalize" ]) ->
                        let rec chainHas (c : string) (d : int) : bool =
                            d < 16
                            && ((dictTryFind fields (c + "." + nt.Text)).IsSome
                                || (match dictTryFind ifaces c with
                                    | Some ms -> ms |> List.exists (fun (mn, _) -> mn = nt.Text)
                                    | None -> false)
                                || (match dictTryFind bases c with
                                    | Some (_, bt) ->
                                        (match prune bt with
                                         | TCon (bn, _) when bn <> c -> chainHas bn (d + 1)
                                         | _ -> false)
                                    | None -> false))
                        let baseHas =
                            (match dictTryFind bases name with
                             | Some (_, bt) ->
                                 (match prune bt with
                                  | TCon (bn, _) -> chainHas bn 0
                                  | _ -> true)
                             | None -> false)
                            // an abstract member declared on THIS type may
                            // carry a `default`-style override next to it
                            || (match dictTryFind ifaces name with
                                | Some ms -> ms |> List.exists (fun (mn, _) -> mn = nt.Text)
                                | None -> false)
                        if not baseHas then
                            vecAdd diags (nt.Offset, "'" + nt.Text + "' overrides nothing: no base member of that name")
                    | _ -> ())
            | InterfaceImpl ->
                // implementations live under "Class.Interface.Method": they
                // are not accessible as members of the class itself
                let rec ifaceOf (ty : GreenNode) : string option =
                    // DECORATED: `interface IAdaptiveValue<'State> with`
                    // implements IAdaptiveValue`1, and recording the bare
                    // name meant nothing ever widened into the generic
                    // interface
                    match nodesOf ty |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                    | Some hd when ty.NodeKind = AppType ->
                        let n = nodesOf ty |> List.tail |> List.filter (fun x -> isTypeKind x.NodeKind) |> List.length
                        ifaceOf hd |> Option.map (fun nm -> arityName nm n)
                    | _ ->
                        Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode ty)
                        |> Option.map (fun t -> t.Text)
                let ifaceName =
                    nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) |> Option.bind ifaceOf
                let owner = match ifaceName with Some inm -> name + "." + inm | None -> name
                (match ifaceName with
                 | Some inm ->
                     let prior = match dictTryFind impls name with Some l -> l | None -> []
                     dictSet impls name (inm :: prior)
                     // the block must implement EVERY member the interface
                     // declares — a missing one compiled to an empty vtable
                     // slot that trapped (or answered garbage) at dispatch
                     let declared =
                         match dictTryFind ifaces inm with
                         | Some ms -> Some ms
                         | None ->
                             let bare =
                                 match inm.IndexOf "`" with
                                 | i when i > 0 -> inm.Substring (0, i)
                                 | _ -> inm
                             dictTryFind ifaces bare
                     (match declared with
                      | Some ms ->
                          let given =
                              nodesOf m |> List.filter (fun x -> x.NodeKind = MemberDecl)
                              |> List.choose memberNameOf
                              |> List.map (fun t -> t.Text)
                          let ioff = match tokensOf m |> List.tryHead with Some t -> t.Offset | None -> 0
                          for mn2, _ in ms do
                              if not (List.contains mn2 given) then
                                  vecAdd diags (ioff, "this " + inm + " implementation leaves '" + mn2 + "' out")
                      | None -> ())
                 | None -> ())
                for x in nodesOf m do
                    if x.NodeKind = MemberDecl then
                        let wasMember = inMemberBody
                        inMemberBody <- true
                        inferMember owner vars (paramVarList ()) selfTy None x
                        inMemberBody <- wasMember
            | k when isPatKind k ->
                // primary-ctor params — and the class becomes constructible:
                // `State(src, toks)` gets the scheme ctorArgs -> Self
                let ctorArgTy = patType vars m
                (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                 | Some nameTok when (dictTryFind defsAt nameTok.Offset).IsSome ->
                     let ctorTy = TFun (ctorArgTy, selfTy)
                     let sch = { Quantified = ctorQuantified (vecToList tyParams) ctorTy; Constraints = typeCons; Body = ctorTy }
                     setScheme nameTok.Offset sch
                     let prior = realCtors ctors name
                     if not (prior |> List.exists (fun (o, _) -> o = nameTok.Offset)) then
                         dictSet predeclaredCtorOffsets nameTok.Offset false
                         dictSet ctors name (prior @ [ nameTok.Offset, sch ])
                         setCtorParamNames name nameTok.Offset (patParamNames m)
                 | _ -> ())
            | _ -> ()
        inMemberBody <- wasBody
        // A type that declares `CompareTo` IS ordered, and knows it as soon
        // as the declaration is finished — a body typed later asks for the
        // instance, and asking is the only chance it gets.
        //
        // F#'s `'a : comparison` is satisfied by IComparable, and
        // `Ordered<'a>` is how that constraint is spelled here, so a library
        // implementing comparison the .NET way must not also have to declare
        // an instance it never wrote. The member lifts to a function of the
        // receiver and the argument, which is exactly `compare`'s shape, so
        // the instance points straight at it and no code is synthesized.
        deriveOrdered name
        deriveOperators name

    and deriveOrdered (tn : string) : unit =
        match dictTryFind fields (tn + ".CompareTo") with
        | Some fi when fi.DefKey.IsSome && not fi.IsStatic ->
            let already =
                Classes.instancesOf classes "Ordered"
                |> List.exists (fun i ->
                    match i.Head with
                    | [ h ] -> (match prune h with TCon (n, _) -> n = tn | _ -> false)
                    | _ -> false)
            // one argument of the type itself, answering an int: anything
            // else is some other CompareTo and none of our business
            let shapeOk =
                match prune fi.FieldType with
                | TFun (a, r) ->
                    (match prune r with TCon ("int", []) -> true | _ -> false)
                    && (match prune a with TCon (n, _) -> n = tn | _ -> false)
                | _ -> false
            if not already && shapeOk then
                let path, off = fi.DefKey.Value
                Classes.addInstance classes
                    { Class = "Ordered"
                      Params = fi.Params
                      Head = [ TCon (tn, fi.Params |> List.map TVar) ]
                      Assoc = []
                      Context = []
                      Members =
                        [ "compare",
                          // named for the CLASS member, not the type's: a
                          // VarId is identified by path and offset, and the
                          // name is what tells lowering this is a comparison
                          // — `a < b` becomes `compare a b < 0` only for a
                          // member called `compare`
                          { MPath = path; MOffset = off; MName = "compare"
                            MTakesUnit = false; MTupled = false; MInst = [] } ]
                      Builtin = false
                      Path = path
                      Offset = off }
        | _ -> ()

    /// `static member (+)` on a type is sugar for a free-standing instance
    /// (DESIGN.md): the member IS the instance body, nothing is synthesized
    /// — the same move deriveOrdered makes for CompareTo. The operand types
    /// are read off the member's inferred signature, so the heterogeneous
    /// spelling (`static member (+) (x : C, y : float)`) registers the head
    /// it wrote. F# op members are tupled where a class-syntax instance
    /// member is curried; MTupled tells the call sites to build the tuple.
    and deriveOperators (tn : string) : unit =
        for sym in [ "+"; "-"; "*"; "/"; "%"; "~-" ] do
            let cls = (Classes.operatorClass sym).Value
            let mname = Classes.operatorMemberName sym
            match dictTryFind classes.Classes cls with
            | None -> ()
            | Some cd ->
                for _, fi in fieldCandidates (tn + "." + mname) do
                    if fi.DefKey.IsSome && fi.IsStatic then
                        let unary = sym = "~-"
                        let shape =
                            match prune fi.FieldType with
                            | TFun (d, r) when unary -> Some ([ d ], r, false)
                            | TFun (d, r) ->
                                (match prune d, prune r with
                                 | TTuple [ a; b ], _ -> Some ([ a; b ], r, true)
                                 | a, TFun (b, r2) -> Some ([ a; b ], r2, false)
                                 | _ -> None)
                            | _ -> None
                        match shape with
                        | Some (args, res, tupled) when
                            // an operand must be structure, and one of them
                            // this type — a bare variable head would shadow
                            // every instance of the class
                            args |> List.forall (fun a ->
                                match prune a with TVar _ -> false | _ -> true)
                            && args |> List.exists (fun a ->
                                match prune a with
                                | TCon (n2, _) -> n2 = tn
                                | _ -> false) ->
                            let already =
                                Classes.instancesOf classes cls
                                |> List.exists (fun i ->
                                    i.Head.Length = args.Length
                                    && List.forall2 (fun h a -> typeString h = typeString a) i.Head args)
                            if not already then
                                // the instance must NOT hold the member's
                                // live inference variables: later unification
                                // prunes those away and selection's
                                // substitution misses, so the instantiation
                                // came out empty. Clone with fresh
                                // declaration-level variables, exactly what
                                // inferInstanceDecl's own head has.
                                let cloned = dictNew<int, Type> ()
                                let rec cp (t : Type) : Type =
                                    match prune t with
                                    | TVar v ->
                                        (match dictTryFind cloned v.Id with
                                         | Some nv -> nv
                                         | None ->
                                             let nv = st.Fresh ()
                                             (match nv with TVar vv -> vv.Level <- 0 | _ -> ())
                                             dictSet cloned v.Id nv
                                             nv)
                                    | TCon (n2, xs) -> TCon (n2, List.map cp xs)
                                    | TFun (a2, b2) -> TFun (cp a2, cp b2)
                                    | TTuple xs -> TTuple (List.map cp xs)
                                    | TApp (h2, xs) -> TApp (cp h2, List.map cp xs)
                                    | other -> other
                                let args = List.map cp args
                                let res = cp res
                                let ps =
                                    args @ [ res ] |> List.collect freeVars
                                    |> List.distinctBy (fun v -> v.Id)
                                let path2, off = fi.DefKey.Value
                                Classes.addInstance classes
                                    { Class = cls
                                      Params = ps
                                      Head = args
                                      Assoc = (if List.isEmpty cd.Assoc then [] else [ "Result", res ])
                                      Context = fi.Constraints
                                      Members =
                                        [ mname,
                                          { MPath = path2; MOffset = off; MName = mname
                                            MTakesUnit = false; MTupled = tupled; MInst = [] } ]
                                      Builtin = false
                                      Path = path2
                                      Offset = off }
                        | _ -> ()

    and inferMember (tyName : string) (tyVars : Dict<string, Type>) (classParams : Var list) (selfTy : Type) (ifacePin : Type option) (n : GreenNode) : unit =
        // member scope: the class type variables plus the member's own
        let mvars = dictNew<string, Type> ()
        for k, v in dictPairs tyVars do dictSet mvars k v
        tyScope <- mvars
        st.EnterLevel ()
        let mutable seenEq = false
        let idents = vecNew<Token> ()
        let pats = vecNew<GreenNode> ()
        let mutable ascr : Type option = None
        let bodies = vecNew<Green> ()
        for c in n.Children do
            match c with
            | GToken t when t.Kind = Operator && t.Text = "=" && not seenEq -> seenEq <- true
            | GToken t when not seenEq && t.Kind = Ident -> vecAdd idents t
            | GNode p when not seenEq && isPatKind p.NodeKind -> vecAdd pats p
            | GNode ty when not seenEq && isTypeKind ty.NodeKind -> ascr <- Some (typeFromNode mvars ty)
            | GNode b when seenEq && isExprish b.NodeKind -> vecAdd bodies c
            | _ -> ()
        // self identifier gets the enclosing type
        let nameTok =
            match vecToList idents with
            | [ self; name ] ->
                if self.Text <> "_" && (dictTryFind defsAt self.Offset).IsSome then
                    setScheme self.Offset (mono selfTy)
                    recordDef self selfTy
                Some name
            | [ name ] -> Some name
            | _ -> None
        // ---- property accessors -----------------------------------------
        // `member x.P with get() = e and set v = e2` declares TWO members:
        // the property itself and a `set_P` writer.
        let accessors =
            nodesOf n |> List.filter (fun m -> m.NodeKind = AccessorDecl)
        if not (List.isEmpty accessors) then
            let accOf (which : string) =
                accessors
                |> List.tryFind (fun a ->
                    match tokensOf a |> List.tryFind (fun t -> t.Kind = Ident) with
                    | Some t -> t.Text = which
                    | None -> false)
            let accParts (a : GreenNode) =
                // a lone `()` is the getter's no-argument marker, not a param
                let ps =
                    nodesOf a
                    |> List.filter (fun m -> isPatKind m.NodeKind)
                    |> List.filter (fun p -> not (List.isEmpty (Green.tokens (GNode p) |> List.filter (fun t -> t.Kind = Ident))))
                let bodies = nodesOf a |> List.filter (fun m -> isExprish m.NodeKind)
                ps, bodies
            let propTy =
                match accOf "get" with
                | Some g ->
                    let ps, bodies = accParts g
                    let pts = ps |> List.map (patType mvars)
                    let bt = bodies |> List.map (fun b -> exprType (GNode b)) |> List.tryLast
                    let rt = match bt with Some t -> t | None -> st.Fresh ()
                    List.foldBack (fun p acc -> TFun (p, acc)) pts rt
                | None -> st.Fresh ()
            (match accOf "set" with
             | Some sa ->
                 let ps, bodies = accParts sa
                 let pts = ps |> List.map (patType mvars)
                 // the written value has the property's type — tie it BEFORE
                 // typing the body, so the body's own unifications (the
                 // assignment inside the setter) see the settled variable
                 (match pts with
                  | [ only ] -> unifyAt (match tokensOf sa |> List.tryHead with Some t -> t.Offset | None -> 0) only propTy
                  | _ -> ())
                 for b in bodies do exprType (GNode b) |> ignore
                 let setTy = List.foldBack (fun p acc -> TFun (p, acc)) pts tUnit
                 (match tokensOf sa |> List.tryFind (fun t -> t.Kind = Ident) with
                  | Some kt when (dictTryFind defsAt kt.Offset).IsSome ->
                      let defTy = TFun (selfTy, setTy)
                      // hoisted, not the one-line arg form: see the member
                      // setScheme below (wasm-linear self-host shape hazard)
                      let accSch =
                          let qs = freeVars defTy |> List.distinctBy (fun v -> v.Id)
                          for v in qs do (if v.Level > st.Level then v.Level <- 0)
                          { Quantified = qs; Constraints = []; Body = defTy }
                      setScheme kt.Offset accSch
                      (match nameTok with
                       | Some pn ->
                           // registerField, not a raw set: an overloaded
                           // indexer (`Item` by Index AND by int) needs the
                           // second entry DECORATED, or it overwrites the
                           // first and the wrong index type always wins
                           registerField (tyName + ".set_" + pn.Text)
                               { TypeName = tyName; Params = classParams
                                 Quantified = []
                                 FieldType = setTy
                                 DefKey = Some (path, kt.Offset); IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
                       | None -> ())
                  | _ -> ())
             | None -> ())
            // the GETTER registers like the setter does: `get_P` is what the
            // static-through-type check reads to exempt a property — with only
            // a `set_P` entry, a GET-ONLY static property (`static member val
            // RO = 7`) was flagged "instance member — call it on an instance"
            (match accOf "get", nameTok with
             | Some ga, Some pn ->
                 (match tokensOf ga |> List.tryFind (fun t -> t.Kind = Ident) with
                  | Some kt ->
                      registerField (tyName + ".get_" + pn.Text)
                          { TypeName = tyName; Params = classParams; Quantified = []
                            FieldType = propTy
                            DefKey = Some (path, kt.Offset); IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []; Access = 0 }
                  | None -> ())
             | _ -> ())
            st.ExitLevel ()
            (match nameTok with
             | Some t ->
                 recordDef t propTy
                 let defTy = TFun (selfTy, propTy)
                 if (dictTryFind defsAt t.Offset).IsSome then
                     // hoisted, not the one-line arg form: see the member
                     // setScheme below (wasm-linear self-host shape hazard)
                     let propSch =
                         let qs = freeVars defTy |> List.distinctBy (fun v -> v.Id)
                         for v in qs do (if v.Level > st.Level then v.Level <- 0)
                         { Quantified = qs; Constraints = []; Body = defTy }
                     setScheme t.Offset propSch
                 let classIds = classParams |> List.map (fun v -> v.Id) |> Set.ofList
                 // the same name at the SAME signature is a duplicate, not
                 // an overload: the second silently shadowed the first
                 (let dupSig = typeString (prune propTy)
                  if fieldCandidates (tyName + "." + t.Text)
                     |> List.exists (fun (_, ofi) ->
                         ofi.TypeName = tyName && typeString (prune ofi.FieldType) = dupSig) then
                      vecAdd diags (t.Offset, tyName + " already declares '" + t.Text + "' with this signature"))
                 registerField (tyName + "." + t.Text)
                     { TypeName = tyName; Params = classParams
                       Quantified =
                           freeVars propTy |> List.distinctBy (fun v -> v.Id)
                           |> List.filter (fun v -> not (Set.contains v.Id classIds))
                       FieldType = propTy
                       DefKey = (if (dictTryFind defsAt t.Offset).IsSome then Some (path, t.Offset) else None)
                       IsStatic = false; Optionals = 0; ParamNames = []; Constraints = []
                       Access = (match dictTryFind defsAt t.Offset with Some d -> d.Access | None -> 0) }
             | None -> ())
        else

        let paramTys = vecToList pats |> List.map (patType mvars)
        // a declared `when C<'a>` — after the parameters, so the variables
        // it names are already in scope. Givens inside the body, carried on
        // the scheme, demanded at every use — a member is a constrained
        // function the way a let is.
        let memberCons =
            nodesOf n
            |> List.filter (fun m -> m.NodeKind = WhenDecl)
            |> List.choose (constraintOf mvars)
        // an OVERRIDE's parameters take the ABSTRACT's declared types,
        // exactly as F# types them: the body dispatches members on them
        // (`o.Tag` on an IAdaptiveObject), and typing them fresh left the
        // receiver unresolvable — the access fell to a by-name field guess
        let isOverride =
            tokensOf n |> List.exists (fun t -> t.Kind = Keyword && (t.Text = "override" || t.Text = "default"))
        // an OBJECT EXPRESSION'S members take the interface's declared
        // types — but only when the declaration is fully CLOSED after
        // substituting the written arguments. An open declaration might be
        // the wrong arity variant of a split interface name, and pinning
        // that corrupted the member; a closed one can only be the truth or
        // a unification error at this very member, which is the right place.
        let ifaceDecl (nm : Token) : Type option =
            match ifacePin |> Option.map prune with
            | Some (TCon (ifn, iargs)) ->
                (match dictTryFind fields (ifn + "." + nm.Text) with
                 | Some fi when List.length fi.Params = List.length iargs ->
                     let fs = dictNew<int, Type> ()
                     List.iter2 (fun (pv : Var) a -> dictSet fs (prunedId pv) a) fi.Params iargs
                     let r = substVars fs fi.FieldType
                     if List.isEmpty (freeVars r) then Some r else None
                 | _ -> None)
            | _ -> None
        (match nameTok with
         | Some nm when (isOverride || ifacePin.IsSome) && not (List.isEmpty paramTys) ->
             // walk the base chain for the declaration, substituting each
             // hop's own parameters by the instantiation the subclass wrote
             let rec findDecl (cls : string) (args : Type list) (fuel : int) : Type option =
                 if fuel <= 0 then None
                 else
                     match dictTryFind bases cls with
                     | Some (bps, bty) when List.length bps = List.length args ->
                         let subst = dictNew<int, Type> ()
                         List.iter2 (fun (pv : Var) a -> dictSet subst (prunedId pv) a) bps args
                         for fv in freeVars bty do
                             if (dictTryFind subst (prunedId fv)).IsNone then
                                 dictSet subst (prunedId fv) (st.Fresh ())
                         (match prune (substVars subst bty) with
                          | TCon (bn, bargs) ->
                              (match dictTryFind fields (bn + "." + nm.Text) with
                               | Some fi when List.length fi.Params = List.length bargs ->
                                   let fs = dictNew<int, Type> ()
                                   List.iter2 (fun (pv : Var) a -> dictSet fs (prunedId pv) a) fi.Params bargs
                                   for qv in fi.Quantified do dictSet fs (prunedId qv) (st.Fresh ())
                                   for fv in freeVars fi.FieldType do
                                       if (dictTryFind fs (prunedId fv)).IsNone then
                                           dictSet fs (prunedId fv) (st.Fresh ())
                                   Some (substVars fs fi.FieldType)
                               | _ -> findDecl bn bargs (fuel - 1))
                          | _ -> None)
                     | _ -> None
             let declared =
                 if isOverride then findDecl tyName (classParams |> List.map TVar) 8
                 else ifaceDecl nm
             (match declared with
              | Some declared ->
                  let rec pin (ps : Type list) (d : Type) =
                      match ps, prune d with
                      | p :: rest, TFun (dom, cod) ->
                          unifyAt nm.Offset dom p
                          pin rest cod
                      | _ -> ()
                  pin paramTys declared
              | None -> ())
         | _ -> ())
        // body typed only after parameters are bound. The declared context
        // is a GIVEN while it types, and wanteds it entails are solved
        // while the givens are still in scope — the let path's rule.
        let savedGivens = givens
        givens <- givens @ memberCons
        let bodyTys = vecToList bodies |> List.map exprType
        (if not (List.isEmpty memberCons) then solveWanted ())
        givens <- savedGivens
        let bodyTy =
            match List.tryLast bodyTys with
            | Some t -> t
            | None -> (match ascr with Some a -> a | None -> st.Fresh ())
        (match ascr, nameTok with
         | Some a, Some t -> unifyAt t.Offset bodyTy a
         | _ -> ())
        let memberTy = List.foldBack (fun p acc -> TFun (p, acc)) paramTys bodyTy
        st.ExitLevel ()
        // an instance member lowers to a function whose first parameter is
        // the receiver, so the *definition's* scheme carries self; the type
        // seen at a use site (`c.M`) is the self-free one, recorded in fields
        let isStatic = tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static")
        // a static PROPERTY is re-evaluated per access, so it lifts to a
        // function of unit — never a value initializer, which would run in
        // every program whether or not anything reads it
        let defTy =
            if isStatic then
                (if List.isEmpty paramTys then TFun (tUnit, memberTy) else memberTy)
            else TFun (selfTy, memberTy)
        match nameTok with
        | Some t ->
            recordDef t memberTy
            if (dictTryFind defsAt t.Offset).IsSome then
                // quantify explicitly: the class' own type parameters live at
                // the type-declaration level, which level-based
                // generalization would refuse to close over
                // NOT the one-line `(let qs = … in (for …); { … })` form: that
                // exact argument shape MISCOMPILES under the wasm-linear
                // self-host — the for-loop's write landed on a neighboring
                // heap object (IEnumerator's tyParams slot read back as an
                // all-zero Var). Hoisted statements compile correctly; see
                // docs/WASMLIN-SELFHOST-STATUS.md §11.
                let memberSch =
                    let own = freeVars defTy |> List.distinctBy (fun v -> v.Id)
                    // A STATIC member belongs to the CLOSED type, as it does
                    // in .NET: `Holder<int>.Count` and `Holder<string>.Count`
                    // are different members over different statics even when
                    // the member's own type mentions no parameter (`Count :
                    // unit -> int`). Without the class' parameters here the
                    // use records no instantiation, the member is never
                    // stamped, and every instantiation shares one static.
                    // APPENDED, so a member whose type already mentions them
                    // keeps its existing order and mangling.
                    let qs =
                        if isStatic then
                            own @ (classParams
                                   |> List.filter (fun cp ->
                                         not (own |> List.exists (fun v -> v.Id = cp.Id))))
                        else own
                    for v in qs do (if v.Level > st.Level then v.Level <- 0)
                    { Quantified = qs; Constraints = memberCons; Body = defTy }
                setScheme t.Offset memberSch
            let classIds = classParams |> List.map (fun v -> v.Id) |> Set.ofList
            let quantified =
                freeVars memberTy
                |> List.distinctBy (fun v -> v.Id)
                |> List.filter (fun v -> not (Set.contains v.Id classIds))
            // the same name at the SAME signature IN ONE DECLARATION BLOCK
            // is a duplicate, not an overload: the second silently shadowed
            // the first. Scoped to the block on purpose — a `type X with`
            // extension may legitimately re-spell an existing member (F#
            // prefers the intrinsic), and abstract/default pairs and
            // interface impl blocks are different declarations too.
            (let isPlain =
                not (tokensOf n |> List.exists (fun tk ->
                        tk.Kind = Keyword
                        && (tk.Text = "abstract" || tk.Text = "default" || tk.Text = "override")))
             if isPlain && not (tyName.Contains ".") then
                 // the member's `when` context is part of the signature:
                 // F++ overloads legitimately differ by CONSTRAINTS alone
                 let consSig =
                     memberCons
                     |> List.map (fun c -> c.Class + "<" + String.concat "," (List.map typeString c.Args) + ">")
                     |> List.sort |> String.concat "&"
                 let dupSig = t.Text + "|" + typeString (prune memberTy) + "|" + consSig
                 (match dictTryFind curBlockMemberSigs dupSig with
                  | Some prevOff when prevOff <> t.Offset ->
                      vecAdd diags (t.Offset, tyName + " already declares '" + t.Text + "' with this signature")
                  | Some _ -> ()
                  | None -> dictSet curBlockMemberSigs dupSig t.Offset))
            registerField (tyName + "." + t.Text)
                { TypeName = tyName; Params = classParams; Quantified = quantified
                  FieldType = memberTy
                  DefKey = (if (dictTryFind defsAt t.Offset).IsSome then Some (path, t.Offset) else None)
                  IsStatic = isStatic; Optionals = optionalArity n; ParamNames = paramNames n
                  Constraints = memberCons
                  Access = (match dictTryFind defsAt t.Offset with Some d -> d.Access | None -> 0) }
        | None -> ()

    /// An instance member is an ordinary function; the only extra work is
    /// pinning its type to the signature the class declared, at this head.
    and inferInstanceMember (expected : Type option) (t : Token) (m : GreenNode) : unit =
        st.EnterLevel ()
        let mvars = dictNew<string, Type> ()
        tyScope <- mvars
        let pats = nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind)
        let bodies =
            m.Children |> List.filter (fun c -> match c with GNode b -> isExprish b.NodeKind | _ -> false)
        // `member v.ScaledBy s = ...`: the RECEIVER ident is a parameter —
        // the first one, matching the class's anchored scheme
        let recvTok =
            let rec go (ts : Token list) =
                match ts with
                | r :: d :: _ when r.Kind = Ident && d.Kind = Operator && d.Text = "." -> Some r
                | x :: rest -> if x.Kind = Ident then None else go rest
                | [] -> None
            go (tokensOf m)
        let recvTys =
            match recvTok with
            | Some rt ->
                let ty = st.Fresh ()
                setScheme rt.Offset (mono ty)
                recordDef rt ty
                [ ty ]
            | None -> []
        let paramTys = recvTys @ (pats |> List.map (patType mvars))
        let bodyTys = bodies |> List.map exprType
        let bodyTy = match List.tryLast bodyTys with Some x -> x | None -> st.Fresh ()
        st.ExitLevel ()
        let valueTy = List.foldBack (fun p acc -> TFun (p, acc)) paramTys bodyTy
        (match expected with Some e -> unifyAt t.Offset valueTy e | None -> ())
        // a member with no parameters (`static Zero = 0`) lifts to a
        // unit-taking function, never a value initializer: an initializer
        // would run in every program whether or not anything reads it
        let defTy = if List.isEmpty paramTys then TFun (tUnit, valueTy) else valueTy
        recordDef t valueTy
        if (dictTryFind defsAt t.Offset).IsSome then
            setScheme t.Offset
                (let qs = freeVars defTy |> List.distinctBy (fun v -> v.Id)
                 // only the member's OWN vars go declaration-level: an
                 // OBJ-EXPRESSION member's type mentions the enclosing
                 // binding's variables, and zeroing those un-generalized it.
                 for v in qs do (if v.Level > st.Level then v.Level <- 0)
                 { Quantified = qs; Constraints = []; Body = defTy })

    /// Type an instance's bodies. Separate from registering it, because a
    /// body may mention a type declared further down the file, while the
    /// instance TABLE has to exist before any body anywhere is checked.
    and inferInstanceBodies (n : GreenNode) : unit =
        let vars = dictNew<string, Type> ()
        match classHead vars n with
        | None -> ()
        | Some (name, args) ->
            let members = nodesOf n |> List.filter (fun m -> m.NodeKind = MemberDecl)
            let assoc =
                members |> List.filter isAssocDecl
                |> List.choose (fun m ->
                    match memberNameOf m, nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                    | Some t, Some tn -> Some (t.Text, typeFromNode vars tn)
                    | _ -> None)
            let bodied = members |> List.filter (fun m -> not (isAssocDecl m) && hasBody m)
            // The instance's OWN `when` context is a given while its bodies
            // are checked, exactly as a function's declared context is inside
            // that function. Without it the body's demand on the context
            // class is an ordinary wanted: solving grounds it — or defaulting
            // does — and every instantiation of a generic instance collapses
            // onto whichever instance that picked. `size [1.0]` ran the `int`
            // body for precisely this reason.
            let context =
                nodesOf n |> List.filter (fun m -> m.NodeKind = WhenDecl)
                |> List.choose (constraintOf vars)
            match dictTryFind classes.Classes name with
            | None -> ()
            | Some cd ->
                let savedGivens = givens
                givens <- givens @ context
                // instance bodies resolve eagerly, like type bodies: their
                // wanteds must discharge against the instance's OWN context
                // right here — a deferral escapes to the file pool, where
                // defaulting grounds the class variable to int
                let wasBody = inMemberBody
                inMemberBody <- true
                for m in bodied do
                    match memberNameOf m with
                    | None -> ()
                    | Some t ->
                        // the member's declared type, at THIS instance's head
                        let expected =
                            match cd.Members |> List.tryFind (fun (mn, _) -> mn = t.Text) with
                            | Some (_, sch) ->
                                let ty, cs = st.InstantiateC sch
                                // pin the class parameters to the head, and
                                // the associated types to what we bound
                                for c in cs do
                                    if c.Class = name && c.Args.Length = args.Length then
                                        List.iter2 (unifyAt t.Offset) c.Args args
                                        for an, av in c.Assoc do
                                            match assoc |> List.tryFind (fun (bn, _) -> bn = an) with
                                            | Some (_, bt) -> unifyAt t.Offset av bt
                                            | None -> ()
                                Some ty
                            | None ->
                                // after the Zero/One/Num split this is an easy
                                // slip: `instance Num` with the operators in
                                // it. Name the class that owns the member.
                                let hint =
                                    match dictTryFind classes.MemberOwner t.Text with
                                    | Some owner ->
                                        " — " + t.Text + " is a member of class " + owner
                                        + "; declare `instance " + owner + "<...>`"
                                    | None -> ""
                                vecAdd diags (t.Offset, "class " + name + " has no member " + t.Text + hint)
                                None
                        inferInstanceMember expected t m
                // Solve WHILE the context is still given. A member body's
                // wanteds are otherwise pooled and solved at file level,
                // where the context is long out of scope — and a wanted the
                // context entails would there be ground out by defaulting.
                solveWanted ()
                inMemberBody <- wasBody
                givens <- savedGivens

    /// Pre-register the primary-constructor scheme of an `and`-chained type,
    /// so an EARLIER sibling's body can construct it. The real pass
    /// re-registers the same offset with its own variables; both schemes
    /// instantiate by copy, so the two never meet.
    and predeclareCtor (n : GreenNode) : unit =
        let vars = dictNew<string, Type> ()
        let tyParams = vecNew<Type> ()
        for m in nodesOf n do
            if m.NodeKind = TyParams then
                // exactly as inferTypeDecl reads them: an INLINE CONSTRAINT
                // (`'Key : comparison`) names a class, not a parameter, and
                // counting it declared a type of the wrong arity — the
                // predeclared constructor then answered `MapExt<'a,'b,'c>`
                // where the declaration says `MapExt<'a,'b>`
                let paramToks =
                    m.Children
                    |> List.collect (fun c ->
                        match c with
                        | GNode w when w.NodeKind = WhenDecl -> []
                        | other -> Green.tokens other)
                for t in paramToks do
                    if t.Kind = Ident && t.Text <> "_" && not (dictTryFind vars t.Text).IsSome then
                        let v = st.Fresh ()
                        dictSet vars t.Text v
                        vecAdd tyParams v
        match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
        | Some nameTok when (dictTryFind defsAt nameTok.Offset).IsSome ->
            // the same Name`N key the declaration itself will take
            let selfTy = TCon (declaredTypeName path nameTok (vecToList tyParams |> List.length), vecToList tyParams)
            // a struct-block type's only constructors are `new(...)` MEMBERS
            // — predeclare those too, or an earlier member of the and-group
            // calling `new MapExtEnumerator<_,_>(root)` finds nothing and
            // its result stays a variable forever
            for m in nodesOf n do
                if m.NodeKind = MemberDecl then
                    match tokensOf m |> List.tryFind (fun t -> t.Kind = Keyword && t.Text = "new"),
                          nodesOf m |> List.tryFind (fun p -> isPatKind p.NodeKind) with
                    | Some nk, Some p ->
                        let ctorArgTy = patType vars p
                        let ctorTy = TFun (ctorArgTy, selfTy)
                        let sch =
                            { Quantified = ctorQuantified (vecToList tyParams) ctorTy
                              Constraints = []; Body = ctorTy }
                        setScheme nk.Offset sch
                        let key = match prune selfTy with TCon (kn, _) -> kn | _ -> nameTok.Text
                        let prior = match dictTryFind ctors key with Some l -> l | None -> []
                        if not (prior |> List.exists (fun (o, _) -> o = nk.Offset)) then
                            dictSet predeclaredCtorOffsets nk.Offset true
                            dictSet ctors key (prior @ [ nk.Offset, sch ])
                            setCtorParamNames key nk.Offset (patParamNames p)
                    | _ -> ()
            (match nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind) with
             | Some p ->
                 let ctorArgTy = patType vars p
                 let ctorTy = TFun (ctorArgTy, selfTy)
                 let sch =
                     { Quantified = ctorQuantified (vecToList tyParams) ctorTy
                       Constraints = []; Body = ctorTy }
                 setScheme nameTok.Offset sch
                 // into the overload table NOW: in an `and` group an earlier
                 // member's body calls this constructor before the
                 // declaration itself is inferred, and an empty candidate
                 // set fell back to the resolver — which knows only the LAST
                 // declaration of the name
                 let key =
                     match prune selfTy with
                     | TCon (kn, _) -> kn
                     | _ -> nameTok.Text
                 let prior = match dictTryFind ctors key with Some l -> l | None -> []
                 if not (prior |> List.exists (fun (o, _) -> o = nameTok.Offset)) then
                     dictSet predeclaredCtorOffsets nameTok.Offset true
                     dictSet ctors key (prior @ [ nameTok.Offset, sch ])
                     setCtorParamNames key nameTok.Offset (patParamNames p)
             | None -> ())
        | _ -> ()

    and predeclareAndGroups (children : Green list) : unit =
        for c in children do
            match c with
            | GNode n when n.NodeKind = TypeDecl ->
                (match Green.tokens c |> List.tryHead with
                 | Some t when t.Kind = Keyword && t.Text = "and" -> predeclareCtor n
                 | _ -> ())
            | _ -> ()

    and inferDecl (g : Green) : unit =
        match g with
        | GToken _ -> ()
        | GNode n ->
            match n.NodeKind with
            | LetDecl -> inferLet n |> ignore
            | TypeDecl -> inferTypeDecl n
            | ModuleDef ->
                predeclareAndGroups n.Children
                for c in n.Children do inferDecl c
            | AttributeList ->
                if Green.tokens g |> List.exists (fun t -> t.Kind = Ident && t.Text = "Struct") then
                    pendingStructAttr <- true
                if Green.tokens g |> List.exists (fun t -> t.Kind = Ident && t.Text = "AbstractClass") then
                    pendingAbstractAttr <- true
                // `[<Measure>]` declares a UNIT, and nothing here implements
                // units: the attribute made an ordinary empty type and the
                // `<m>` on a literal was discarded, so the checking the
                // attribute exists to buy was never done. The use site is
                // rejected too; this says so at the declaration, where the
                // mistaken expectation starts.
                (match Green.tokens g |> List.tryFind (fun t -> t.Kind = Ident && t.Text = "Measure") with
                 | Some mt ->
                     vecAdd diags
                         (mt.Offset,
                          "units of measure are not supported: [<Measure>] would declare a unit this compiler does not check")
                 | None -> ())
            | ModuleHeader | OpenDecl -> ()
            // the tables are read before any body; only the bodies are
            // typed here, in declaration order like everything else
            | ClassDecl -> ()
            | InstanceDecl -> inferInstanceBodies n
            | _ -> exprType g |> ignore

    // ---- class and instance declarations -----------------------------------
    // Both are read before any body is inferred: a class member may be used
    // above its declaration, and an instance must be selectable from
    // anywhere in the file.

    let inferClassDecl (n : GreenNode) : unit =
        let vars = dictNew<string, Type> ()
        match classHead vars n with
        | None -> ()
        | Some (name, args) ->
            let ps = args |> List.collect freeVars |> List.distinctBy (fun v -> v.Id)
            let members = nodesOf n |> List.filter (fun m -> m.NodeKind = MemberDecl)
            let assocNames =
                members |> List.filter isAssocDecl |> List.choose memberNameOf |> List.map (fun t -> t.Text)
            let assocVars = dictNew<string, Type> ()
            for a in assocNames do dictSet assocVars a (st.Fresh ())
            let self = { Class = name; Args = args
                         Assoc = assocNames |> List.map (fun a -> a, (dictTryFind assocVars a).Value) }
            let supers =
                nodesOf n |> List.filter (fun m -> m.NodeKind = WhenDecl)
                |> List.choose (constraintOf vars)
            let sigs =
                members
                |> List.filter (fun m -> not (isAssocDecl m))
                |> List.choose (fun m ->
                    match memberNameOf m with
                    | None -> None
                    | Some t ->
                        let ty0 =
                            match nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                            | Some tn -> bindAssoc assocVars (typeFromNode vars tn)
                            | None -> st.Fresh ()
                        // `member 'v.Name : T` is the function 'v -> T,
                        // and Name becomes DOT-callable through the class
                        let ty =
                            match memberAnchorOf m with
                            | Some anchor ->
                                (match dictTryFind vars anchor with
                                 | Some av ->
                                     dictSet dotMembers t.Text (name, anchor)
                                     TFun (av, ty0)
                                 | None -> ty0)
                            | None -> ty0
                        let qs =
                            (freeVars ty @ ps @ List.collect freeVars (List.map snd self.Assoc))
                            |> List.distinctBy (fun v -> v.Id)
                        let sch = { Quantified = qs; Constraints = [ self ]; Body = ty }
                        if (dictTryFind defsAt t.Offset).IsSome then setScheme t.Offset sch
                        dictSet memberOwnerByDef (path, t.Offset) name
                        recordDef t ty
                        Some (t.Text, sch))
            let cdef : Classes.ClassDef =
                { Name = name
                  Params = ps; ParamKinds = classParamKinds n
                  DotMembers =
                    members
                    |> List.filter (fun m -> (memberAnchorOf m).IsSome)
                    |> List.choose memberNameOf |> List.map (fun t -> t.Text)
                  Assoc = assocNames; Supers = supers
                  Members = sigs; Path = path
                  Offset = (match tokensOf n |> List.tryHead with Some t -> t.Offset | None -> 0) }
            // one symbol, one class — enforced, not assumed. A silent
            // overwrite left the earlier class' member unreachable and the
            // error surfaced as `no instance <other class>` at the use.
            for mn, _ in sigs do
                match dictTryFind classes.MemberOwner mn with
                | Some owner when owner <> name ->
                    vecAdd diags
                        (cdef.Offset,
                         "member '" + mn + "' is already declared by class " + owner
                         + " — a member name may belong to only one class")
                | _ -> ()
            Classes.addClass classes cdef

    let inferInstanceDecl (n : GreenNode) : unit =
        let vars = dictNew<string, Type> ()
        match classHead vars n with
        | None -> ()
        | Some (name, args) ->
            let ps = args |> List.collect freeVars |> List.distinctBy (fun v -> v.Id)
            let members = nodesOf n |> List.filter (fun m -> m.NodeKind = MemberDecl)
            let projMark = vecLen projCons
            let assoc =
                members |> List.filter isAssocDecl
                |> List.choose (fun m ->
                    match memberNameOf m, nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                    | Some t, Some tn -> Some (t.Text, typeFromNode vars tn)
                    | _ -> None)
            // a projection in an assoc definition (`type Result =
            // V3<Mul<'a,'b>.Result>`) is a REQUIREMENT of the instance:
            // carried in its context, every use re-poses it substituted,
            // and the per-use freshening keys the assoc and the context
            // through one substitution so the result variable coheres
            let projected =
                [ for i in projMark .. vecLen projCons - 1 -> vecGet projCons i ]
            let context =
                (nodesOf n |> List.filter (fun m -> m.NodeKind = WhenDecl)
                 |> List.choose (constraintOf vars))
                @ projected
            // the instance's variables are DECLARATION-level, exactly like a
            // top-level binding's: shared project-wide through the stored
            // head, context and associated types. Left at inner level, one
            // leftover wanted let numeric defaulting ground 'a to int — and
            // the member template then rendered M33$<int> layouts with no
            // `#` left in any name, so nothing marked it for stamping and
            // every use ran the int body.
            for v in ps do v.Level <- 0
            for _, at in assoc do
                for v in freeVars at do v.Level <- 0
            for c in context do
                for a in c.Args do
                    for v in freeVars a do v.Level <- 0
                for _, at in c.Assoc do
                    for v in freeVars at do v.Level <- 0
            let bodied = members |> List.filter (fun m -> not (isAssocDecl m) && hasBody m)
            let offset = match tokensOf n |> List.tryHead with Some t -> t.Offset | None -> 0
            // A PRELUDE instance is primitive: the backend supplies whatever
            // it does not write out. That is per member, so
            // `instance Floating<float>` can write `exp` in source and still
            // let `sqrt` be an f64.sqrt.
            let builtin = path = Classes.builtinPath
            let inst : Classes.InstanceDef =
                { Class = name
                  Params = ps; Head = args; Assoc = assoc; Context = context
                  Members =
                    bodied |> List.choose (fun m ->
                        // a RECEIVER-form member (`member xs.Count = ...`)
                        // takes the receiver — never the unit-lift
                        let hasRecv =
                            let rec go (ts : Token list) =
                                match ts with
                                | r :: d :: _ when r.Kind = Ident && d.Kind = Operator && d.Text = "." -> true
                                | x :: rest -> if x.Kind = Ident then false else go rest
                                | [] -> false
                            go (tokensOf m)
                        let takesUnit =
                            not hasRecv
                            && (nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind) |> List.isEmpty)
                        memberNameOf m
                        |> Option.map (fun t ->
                            dictSet instMemberDefs (path, t.Offset) true
                            t.Text,
                            { Classes.MPath = path; MOffset = t.Offset
                              MName = t.Text; MTakesUnit = takesUnit; MTupled = false; MInst = [] }))
                  Builtin = builtin; Path = path; Offset = offset }
            // a WRITTEN Arb instance beats a derived one even when it is
            // written LATER: eager derivation ran at the end of an earlier
            // file, and a generated instance file necessarily comes after
            // the types it derives for
            if name = "Arb" then
                (match args with
                 | [ h ] ->
                     (match prune h with
                      | TCon (tn, _) ->
                          // the derived one is recognizable by its synthesized
                          // member, whatever file's inference created it
                          (match dictTryFind classes.Instances "Arb" with
                           | Some insts ->
                               let synth = "$arbD@" + tn
                               let keep =
                                   vecToList insts
                                   |> List.filter (fun i ->
                                       not (i.Members |> List.exists (fun (_, m) -> m.MName = synth)))
                               if List.length keep <> vecLen insts then
                                   vecClear insts
                                   for i in keep do vecAdd insts i
                           | None -> ())
                      | _ -> ())
                 | _ -> ())
            Classes.addInstance classes inst
            (if name = "Unmanaged" && path <> Classes.builtinPath then
                vecAdd diags (offset, "Unmanaged is solved by the compiler from a type's layout; instances cannot be written"))
            match dictTryFind classes.Classes name with
            | None -> vecAdd diags (offset, "unknown class " + name)
            | Some cd ->
                if cd.Params.Length <> args.Length then
                    vecAdd diags (offset, "class " + name + " takes " + string cd.Params.Length + " type arguments")
                // the SUPERCLASS promise, enforced: `class Aa when Bb<'a>`
                // says every Aa is a Bb, so `instance Aa<int>` must be able
                // to point at Bb<int>. Unchecked, code that used Bb through
                // the promise compiled clean and trapped. Checked at end of
                // file, once every instance the file declares is registered;
                // a requirement still holding a variable (a conditional
                // instance's) is discharged by that instance's own context
                // at its uses, not here.
                (if cd.Params.Length = args.Length then
                    let ssub = dictNew<int, Type> ()
                    List.iter2 (fun (p : Var) a -> dictSet ssub p.Id a) cd.Params args
                    for s in cd.Supers do
                        vecAdd pendingSuperChecks
                            (offset, name, mapConstraint (Classes.substInst ssub) s))
                // the ORPHAN rule, enforced: an instance lives in the file
                // of its class or of a type its head mentions. Anywhere
                // else, which instance a use sees depends on file order —
                // one program, one class, one type gave two answers.
                let rec headTys (t : Type) : string list =
                    match prune t with
                    | TCon (tn2, xs) -> tn2 :: List.collect headTys xs
                    | TFun (a2, b2) -> headTys a2 @ headTys b2
                    | TTuple ts -> List.collect headTys ts
                    | TApp (h, xs) -> headTys h @ List.collect headTys xs
                    | TVar _ -> []
                // a GENERATED file is exempt: a generator is a deterministic
                // function of the project, so its instances are the
                // project's, not a file's — and derive targets types
                // declared wherever the user wrote them
                if cd.Path <> path && path <> Classes.builtinPath
                   && not (path.StartsWith "(generated)/")
                   && not (args |> List.collect headTys
                           |> List.exists (fun tn2 -> Classes.typeDeclaredAt classes tn2 path)) then
                    vecAdd diags
                        (offset,
                         "orphan instance " + name + "<"
                         + String.concat ", " (List.map typeString args)
                         + ">: an instance must be declared with its class or with a type its head mentions")
                elif not (List.isEmpty cd.ParamKinds) && cd.ParamKinds.Length = args.Length then
                    List.zip cd.ParamKinds args
                    |> List.iter (fun (k, a) ->
                        if k > 0 then
                            match prune a with
                            | TCon (cn, []) ->
                                // an unapplied name is only a constructor if
                                // its declaration takes parameters
                                let arity0 =
                                    List.contains cn
                                        [ "int"; "float"; "float32"; "string"; "char"; "bool"
                                          "unit"; "byte"; "sbyte"; "int16"; "uint16"; "uint32"
                                          "int64"; "uint64"; "obj" ]
                                    || (match dictTryFind aliases ("$arity:" + cn) with
                                        | Some (vs, _) -> List.isEmpty vs
                                        | None -> false)
                                if arity0 then
                                    vecAdd diags (offset, "this argument of " + name
                                                  + " must be a type constructor of "
                                                  + string k + " argument(s); " + cn
                                                  + " takes none")
                            | TVar _ -> ()
                            | other ->
                                vecAdd diags (offset, "this argument of " + name
                                              + " must be a type constructor, not "
                                              + typeString other))
                for a in cd.Assoc do
                    if not (assoc |> List.exists (fun (an, _) -> an = a)) then
                        vecAdd diags (offset, "instance " + name + " must define the associated type " + a)
                if not builtin then
                    for m, _ in cd.Members do
                        if not (inst.Members |> List.exists (fun (mn, _) -> mn = m)) then
                            vecAdd diags (offset, "instance " + name + " must implement " + m)

    // Type abbreviations, all of them, before any signature is read. In an
    // `and` group the abbreviation can come AFTER the interface that uses it
    // — `IVisitor` takes an `aval<'T>` three lines above `and aval<'T> =
    // IAdaptiveValue<'T>` — and registering them in declaration order left
    // that parameter as an opaque `aval`, so no argument ever widened into
    // it. The main pass registers them again; this only makes them early.
    let rec preScanAliases (g : Green) : unit =
        match g with
        | GToken _ -> ()
        | GNode n ->
            if n.NodeKind = TypeDecl then
                let hasStructure =
                    nodesOf n
                    |> List.exists (fun m ->
                        m.NodeKind = UnionCase || m.NodeKind = RecordRepr
                        || m.NodeKind = MemberDecl || m.NodeKind = InterfaceImpl)
                if not hasStructure then
                    match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident),
                          nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind) with
                    | Some nameTok, Some repr ->
                        let vars = dictNew<string, Type> ()
                        let ps = vecNew<Var> ()
                        for m in nodesOf n do
                            if m.NodeKind = TyParams then
                                let paramToks =
                                    m.Children
                                    |> List.collect (fun c ->
                                        match c with
                                        | GNode w when w.NodeKind = WhenDecl -> []
                                        | other -> Green.tokens other)
                                for t in paramToks do
                                    if t.Kind = Ident && t.Text <> "_"
                                       && not (dictTryFind vars t.Text).IsSome then
                                        let v = st.Fresh ()
                                        dictSet vars t.Text v
                                        match prune v with
                                        | TVar vr -> vecAdd ps vr
                                        | _ -> ()
                        let entry = (vecToList ps, typeFromNode vars repr)
                        dictSet aliases nameTok.Text entry
                        dictSet aliases ("$aliasdecl:" + path + ":" + string nameTok.Offset) entry
                    | _ -> ()
            elif n.NodeKind = ModuleDef then n.Children |> List.iter preScanAliases
    // every type name's arities, BEFORE anything reads a signature: the
    // decoration has to be known at the first use, not the declaration
    let tyParamCount (n : GreenNode) : int =
        match nodesOf n |> List.tryFind (fun m -> m.NodeKind = TyParams) with
        | Some m ->
            m.Children
            |> List.collect (fun c ->
                match c with
                | GNode w when w.NodeKind = WhenDecl -> []
                | other -> Green.tokens other)
            |> List.filter (fun t -> t.Kind = Ident && t.Text <> "_")
            |> List.distinctBy (fun t -> t.Text)
            |> List.length
        | None -> 0
    // the MODULE a declaration sits in, threaded through the sweep. An
    // extension is resolved against its own module's declaration of the name
    // (see the collision note below), and the module is the only thing that
    // says which one that is — the parser collapses a dotted type-declaration
    // name to its last segment, so `type Second.Event with` arrives spelled
    // exactly like the bare form.
    let rec aritySweepIn (modName : string) (g : Green) : unit =
        match g with
        | GToken _ -> ()
        | GNode n ->
            if n.NodeKind = TypeDecl then
                match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                | Some t ->
                    arityDeclared t.Text (tyParamCount n)
                    // A SECOND declaration of the same name at the SAME
                    // arity is its own type: it gets a decorated identity
                    // (Name@2), or two modules' unrelated records share one
                    // layout and the loser stubs "missing field". Exempt:
                    // an EXTENSION (`type X with` adds members to the one
                    // type), and a redeclaration of a PRELUDE name (the
                    // deliberate merge that lets user code extend HashSet).
                    let identity = path + ":" + string t.Offset
                    let isExtension =
                        tokensOf n |> List.exists (fun k -> k.Kind = Keyword && k.Text = "with")
                        && not (tokensOf n |> List.exists (fun k -> k.Kind = Operator && k.Text = "="))
                    let dupKey = "$aritydup:" + t.Text + ":" + string (tyParamCount n)
                    // the base name already carries the ARITY decoration
                    // (Pair`1) — the collision ordinal composes on top
                    let baseName = arityName t.Text (tyParamCount n)
                    // AN EXTENSION EXTENDS ITS OWN MODULE'S TYPE. The
                    // exemption below is right — `type X with` adds members to
                    // the one type and must not mint a second identity — but
                    // taking the BARE name for it is not: once two modules
                    // declare `Event` at the same arity, the bare name belongs
                    // to whichever was seen FIRST, and the extension's members
                    // landed on that stranger. `Second.Event(12).Extended`
                    // then resolved to nothing, reached the backend as a bare
                    // field, and the module traps on an unconditional
                    // `unreachable` — a build that is clean under `--strict`
                    // and dies at run time. Removing `First.Event` made it
                    // work, which is what named the collision.
                    let extOwnerKey = "$extowner:" + modName + ":" + t.Text + ":" + string (tyParamCount n)
                    let decorated =
                        if isExtension then
                            match dictTryFind aliases extOwnerKey with
                            | Some (_, TCon (own, _)) -> own
                            // no declaration of this name in this module: the
                            // extension targets whatever the bare name means,
                            // which is the behaviour every non-colliding
                            // program already had
                            | _ -> baseName
                        else
                            match dictTryFind aliases dupKey with
                            | None ->
                                dictSet aliases dupKey ([], TCon (identity, []))
                                baseName
                            | Some (_, TCon (firstId, _)) when firstId = identity ->
                                baseName   // the sweep re-ran over this file
                            | Some (_, TCon (firstId, _)) when firstId.StartsWith (Classes.builtinPath + ":") ->
                                baseName   // prelude merge, by design
                            | _ ->
                                let cKey = "$aritydupc:" + t.Text + ":" + string (tyParamCount n)
                                let nth =
                                    match dictTryFind aliases (cKey + ":" + identity) with
                                    | Some (_, TCon (o, _)) -> o
                                    | _ ->
                                        let o =
                                            match dictTryFind aliases cKey with
                                            | Some (_, TCon (c, _)) -> string (int c + 1)
                                            | _ -> "2"
                                        dictSet aliases cKey ([], TCon (o, []))
                                        dictSet aliases (cKey + ":" + identity) ([], TCon (o, []))
                                        o
                                baseName + "@" + nth
                    // where each type name is declared, for the orphan rule —
                    // recorded in the sweep so the table is complete for a
                    // file before any of its instances register
                    // record what this module's own `Event` is called, for an
                    // extension in the same module to find
                    (if not isExtension then
                        dictSet aliases extOwnerKey ([], TCon (decorated, [])))
                    Classes.addTypePath classes decorated path
                    // per-DECLARATION arity, so a BARE use — `Inner.GetCount`
                    // has no written arguments — can still find the variant
                    // its resolved definition means. The TCon slot carries
                    // the DECORATED name; plain when nothing collided.
                    let seat = "$adecl:" + path + ":" + string t.Offset
                    if (dictTryFind aliases seat).IsNone || decorated <> t.Text then
                        let vs =
                            List.init (tyParamCount n) (fun _ -> st.Fresh ())
                            |> List.choose (fun x -> match prune x with TVar v -> Some v | _ -> None)
                        dictSet aliases seat (vs, TCon (decorated, []))
                | None -> ()
            elif n.NodeKind = ModuleDef then
                let inner =
                    match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                    | Some t -> if modName = "" then t.Text else modName + "." + t.Text
                    | None -> modName
                n.Children |> List.iter (aritySweepIn inner)
    let aritySweep = aritySweepIn ""
    root.Children |> List.iter aritySweep

    root.Children |> List.iter preScanAliases

    // Which interfaces each type implements has to be known BEFORE any
    // body is checked: a type's own members may narrow to it (`:? HashSet`
    // from a `seq`), and that test needs the subtype relation already.
    let rec preScan (g : Green) : unit =
        match g with
        | GToken _ -> ()
        | GNode n ->
            if n.NodeKind = TypeDecl then
                match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                | Some nameTok ->
                    let rec ifaceOf (ty : GreenNode) : string option =
                        // decorated, as in inferTypeDecl's copy above
                        match nodesOf ty |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                        | Some hd when ty.NodeKind = AppType ->
                            let n = nodesOf ty |> List.tail |> List.filter (fun x -> isTypeKind x.NodeKind) |> List.length
                            ifaceOf hd |> Option.map (fun nm -> arityName nm n)
                        | _ ->
                            Green.lastTokenWhere (fun t -> t.Kind = Ident) (GNode ty)
                            |> Option.map (fun t -> t.Text)
                    let names =
                        nodesOf n
                        |> List.filter (fun m -> m.NodeKind = InterfaceImpl)
                        |> List.choose (fun m ->
                            nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) |> Option.bind ifaceOf)
                    // `interface aval<'b> with` implements IAdaptiveValue.
                    // Recorded under the abbreviation's own name, no argument
                    // would ever widen into the interface it stands for.
                    let names =
                        names |> List.map (fun nm ->
                            match dictTryFind aliases nm with
                            | Some (_, body) ->
                                (match prune body with TCon (t, _) -> t | _ -> nm)
                            | None -> nm)
                    if not (List.isEmpty names) then
                        let key = declaredTypeName path nameTok (tyParamCount n)
                        let prior = match dictTryFind impls key with Some l -> l | None -> []
                        dictSet impls key (prior @ names)
                        // the DECLARED instantiation, typed at the class's
                        // own parameters: what subsumption unifies against
                        let pvars = dictNew<string, Type> ()
                        let pvarList =
                            match nodesOf n |> List.tryFind (fun m -> m.NodeKind = TyParams) with
                            | Some m ->
                                m.Children
                                |> List.collect (fun c ->
                                    match c with
                                    | GNode w when w.NodeKind = WhenDecl -> []
                                    | other -> Green.tokens other)
                                |> List.filter (fun t -> t.Kind = Ident && t.Text <> "_")
                                |> List.distinctBy (fun t -> t.Text)
                                |> List.map (fun t ->
                                    let fv = st.Fresh ()
                                    dictSet pvars t.Text fv
                                    match prune fv with
                                    | TVar v -> v
                                    | _ -> { Id = 0; Level = 0; Link = None; Rigid = false })
                            | None -> []
                        let ityps =
                            nodesOf n
                            |> List.filter (fun m -> m.NodeKind = InterfaceImpl)
                            |> List.choose (fun m -> nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind))
                            |> List.map (typeFromNode pvars)
                        if not (List.isEmpty ityps) then
                            let prior2 = match dictTryFind implTys key with Some l -> l | None -> []
                            dictSet implTys key (prior2 @ (ityps |> List.map (fun t -> pvarList, t)))
                | None -> ()
            elif n.NodeKind = ModuleDef then n.Children |> List.iter preScan
    root.Children |> List.iter preScan

    // classes before instances, both before any body: the `= 'a` shorthand
    // in a superclass constraint names the class' only associated type, so
    // the class it mentions has to be on the table already
    let rec scanKind (kind : NodeKind) (f : GreenNode -> unit) (g : Green) : unit =
        match g with
        | GToken _ -> ()
        | GNode n ->
            if n.NodeKind = kind then f n
            elif n.NodeKind = ModuleDef then n.Children |> List.iter (scanKind kind f)
    root.Children |> List.iter (scanKind ClassDecl inferClassDecl)
    root.Children |> List.iter (scanKind InstanceDecl inferInstanceDecl)

    let inferTiming = System.Environment.GetEnvironmentVariable "FPP_INC_TIMES" = "1"
    let tInfer0 = if inferTiming then monoMs () else 0.0
    predeclareAndGroups root.Children
    let tInfer1 = if inferTiming then monoMs () else 0.0
    let declTimes = vecNew<string * float> ()
    for c in root.Children do
        let t0 = if inferTiming then monoMs () else 0.0
        inferDecl c
        (if inferTiming then
            let label =
                match Green.tokens c with
                | tk :: _ -> tk.Text + "@" + string tk.Offset
                | [] -> "?"
            vecAdd declTimes (label, monoMs () - t0))
    let tInfer2 = if inferTiming then monoMs () else 0.0
    (if inferTiming then
        let all = vecToList declTimes |> List.sortBy (fun (_, t) -> 0.0 - t)
        eprintfn "INFER %d top-level children; slowest: %s" (vecLen declTimes)
            (String.concat ", " (List.truncate 8 all |> List.map (fun (l, t) -> l + " " + string (int t)))))

    // every [<Struct>] whose fields are unmanaged IS Unmanaged — derived,
    // never written (the class is sealed); a generic struct derives with
    // Unmanaged contexts on its parameters, and a nested struct field
    // gates through its OWN derived instance at solve time
    // written constraints must name DECLARED classes — checked here, once
    // the file's own classes are all registered. `when Zero<'a>` with no
    // class Zero passed silently and every use said `no instance
    // Zero<float>`, far from the sin; and Zero IS known — as a MEMBER of
    // Num — which is worth saying.
    if (dictTryFind classes.Classes "Num").IsSome then
        for coff, cname in vecToList writtenConNames do
            if (dictTryFind classes.Classes cname).IsNone then
                match dictTryFind classes.MemberOwner cname with
                | Some owner ->
                    vecAdd diags
                        (coff,
                         cname + " is a member of class " + owner + ", not a class — `when "
                         + owner + "<...>` is the constraint that provides it")
                | None ->
                    vecAdd diags (coff, "unknown class " + cname + " in constraint")

    // superclass requirements of this file's instances: a fully concrete
    // one must have an instance NOW (everything that could provide it is
    // declared by the end of this file — the same reasoning as the orphan
    // rule's). One still holding a variable belongs to a conditional
    // instance and is discharged at its uses instead.
    // `C()` on a type that STILL has no constructor: a member-only class,
    // a union/record head, an interface — F# rejects each (FS1133 for the
    // class), and the silent path built a ghost object whose every member
    // read zero. Ifaces/abstract already errored at the site; unions,
    // records, aliases and arity variants construct through their own paths
    for coff, cname in vecToList noCtorSitesRaw do
        if (arityVariants cname |> List.forall (fun v -> (dictTryFind ctors v).IsNone))
           && not (isAbstractType cname)
           && (dictTryFind ifaces cname).IsNone
           && (dictTryFind unionCasesReg cname).IsNone
           && (dictTryFind aliases cname).IsNone
           && (dictTryFind recordsReg cname).IsNone then
            vecAdd diags (coff, "no constructors are available for the type '" + cname + "'")

    for soff, sname, sc in vecToList pendingSuperChecks do
        if sc.Args |> List.forall (fun a -> List.isEmpty (freeVars a)) then
            match Classes.select classes true sc.Class sc.Args sc.Assoc with
            | Classes.NoInstance ->
                vecAdd diags
                    (soff,
                     "this " + sname + " instance promises " + sc.Class + "<"
                     + String.concat ", " (List.map typeString sc.Args)
                     + "> (a `when` of the class), and no such instance exists")
            | _ -> ()

    for tn, ps, fts in vecToList unmanagedCands do
        deriveUnmanaged tn ps fts

    // Every record and union answers Arb unless it wrote its own instance:
    // a stamped GENERIC use may demand one that no ground use ever named,
    // and by then only the instance table can answer.
    for tn, _ in dictPairs recordsReg do deriveArbGeneric tn |> ignore
    for tn, _ in dictPairs unionCasesReg do deriveArbGeneric tn |> ignore

    solveWanted ()

    // Numeric defaulting, as F# does it: a constraint nothing in the program
    // ever pins down resolves at int. `Zero + One` has to mean something, and
    // int is the answer every F# programmer already expects.
    // A parked dot-access carries INFORMATION; defaulting only invents.
    // With the guess running first, an operator's placeholder went to int
    // and the late dot resolution back-propagated int into a generic
    // instance's own variable — its member template froze at int layouts,
    // nothing marked it for stamping, and every use ran the int body. So:
    // resolve everything resolvable, THEN default what remains.
    // The two parked queues need EACH OTHER, in both directions. An index
    // whose receiver only took shape through a parked dot waits on the dot
    // (which is what the final index pass below was written for), and a dot
    // on an index RESULT waits on the index: `lines.[0].Trim()`, where
    // `lines` came from a `Split` that parked because it is overloaded, has
    // no element type to look the member up on. Drained one after the
    // other, that second direction never resolves — the dot reached
    // emission unlowered and the backend answered `unreachable`, with
    // --strict silent, since nothing was ever recorded as missing. So they
    // advance TOGETHER here; the pass below still owns the diagnostics for
    // receivers that genuinely cannot be indexed.
    let indexAdvanced = dictNew<int, bool> ()
    let indexProgress () : bool =
        let mutable made = false
        for offset, recvTy, result, _, _ in vecToList pendingIndex do
            if (dictTryFind indexAdvanced offset).IsNone then
                match prune recvTy with
                | TCon ("array", [ e ]) ->
                    dictSet indexAdvanced offset true
                    unifyAt offset result e
                    vecAdd arrKindsRaw (offset, TCon ("array", [ e ]))
                    dictSet arrIndexTargets offset true
                    made <- true
                | TCon ("string", []) ->
                    dictSet indexAdvanced offset true
                    unifyAt offset result tChar
                    vecAdd arrKindsRaw (offset, TCon ("$str", []))
                    made <- true
                | _ -> ()
        made

    let dotsLeft = vecNew<int * Type * Type * string> ()
    (let mutable parked0 = vecToList pendingDots
     let mutable progress0 = true
     indexProgress () |> ignore
     while progress0 do
         progress0 <- false
         let still0 = vecNew<int * Type * Type * string> ()
         for offset, recvTy, result, name in parked0 do
             if tryResolveDot false offset recvTy result name then progress0 <- true
             else vecAdd still0 (offset, recvTy, result, name)
         parked0 <- vecToList still0
         if indexProgress () then progress0 <- true
     for e in parked0 do vecAdd dotsLeft e)
    solveWanted ()

    let mutable defaulting = true
    while defaulting do
        defaulting <- false
        // never default a DECLARATION-LEVEL variable (level 0): that is some
        // class's or top-level binding's parameter, shared project-wide, and
        // defaulting it bound the parameter for everyone — MapExt's 'Key went
        // to int through one leftover constraint. Such a constraint resolves
        // per instantiation when the use is stamped; drop it here.
        let declLevel (c : Constraint) =
            // CONTAINING a declaration-level variable is enough: the nine
            // `Mul<'a,'a>` wanteds of a generic instance body reach here
            // (field accesses park and resolve after the file walk, past
            // the instance's given-context) and defaulting them ground the
            // instance's 'a to int — the member template then rendered
            // int layouts with no `#` left, nothing marked it for
            // stamping, and every use ran the int body. Dropped instead,
            // the operators dispatch on their boxes at run time.
            // the ASSOCIATED types count too, not just the arguments.
            // `Zero - One` inside a `when Num<'a>` body is `Sub<'z,'o>` whose
            // RESULT is 'a: its arguments are ordinary inner variables, so the
            // constraint did not look declaration-level, and defaulting them to
            // int determined the association — grounding 'a itself. A sibling
            // `member v.Length when Floating<'a>` then rendered
            // `Floating:sqrt:int` and trapped for every receiver
            // (KNOWN-ISSUES #2). Deciding a constraint whose projection is a
            // declaration variable IS deciding that variable.
            (c.Args @ (c.Assoc |> List.map snd)) |> List.exists (fun a ->
                freeVars a |> List.exists (fun v -> v.Level = 0))
        // a declaration-level constraint pulls its ASSOCIATED variables
        // along before anything is dropped: the projection of a per-stamp
        // constraint is itself per-stamp. Left at inner level, the chain
        // `a*b + c*d` defaulted the products' Result variables to int and
        // the record they built pulled int back into the instance's own
        // variable through its declared Result.
        let mutable spread = true
        while spread do
            spread <- false
            for e in wanted do
                let c = e.WCon
                if not (isGround c) && declLevel c then
                    for _, at in c.Assoc do
                        for v in freeVars at do
                            if v.Level <> 0 then
                                v.Level <- 0
                                spread <- true
        wanted <- wanted |> List.filter (fun e -> isGround e.WCon || not (declLevel e.WCon))
        match wanted |> List.tryFind (fun e -> not (isGround e.WCon)) with
        | Some entry ->
            let offset = entry.WOff
            let c = entry.WCon
            (match Classes.select classes true c.Class (c.Args |> List.map (fun _ -> tInt)) [] with
             | Classes.Solved _ ->
                 // a defaulting unification can FAIL (the arg is a tuple,
                 // int is not — or a matrix whose element type nothing
                 // determined): report once and drop the constraint, or
                 // tryFind selects the very same one forever. The raw
                 // unifier message ("M33<'a> vs int") reads as a compiler
                 // bug; the actual situation is an UNDETERMINED type, and
                 // the fix is the user's — say so.
                 let mutable failed = false
                 for a in c.Args do
                     match unify a tInt with
                     | Some _ -> failed <- true
                     | None -> ()
                 if failed then
                     vecAdd diags
                         (offset,
                          "the type here cannot be determined: " + c.Class + "<"
                          + String.concat ", " (List.map typeString c.Args)
                          + "> is still open once everything else is solved, and no"
                          + " default applies — annotate an operand to pin it")
                     wanted <- wanted |> List.filter (fun e -> not (System.Object.ReferenceEquals (e.WCon, c)))
                 defaulting <- true
                 solveWanted ()
             | _ ->
                 // no int-shaped instance either: the constraint cannot
                 // resolve and cannot default. Dropping it SILENTLY left
                 // a binding hovering as a bare 'a with no error anywhere.
                 (if (dictTryFind classes.Classes c.Class).IsSome then
                     vecAdd diags
                         (offset,
                          "the type here cannot be determined: " + c.Class + "<"
                          + String.concat ", " (List.map typeString c.Args)
                          + "> is still open once everything else is solved —"
                          + " annotate an operand to pin it"))
                 wanted <- wanted |> List.filter (fun e -> not (System.Object.ReferenceEquals (e.WCon, c))))
        | None -> ()

    // a class-member use binds to an instance member only once solving has
    // settled; a builtin instance has no member to bind to, which is exactly
    // when the backend emits the operation itself
    for idx in 0 .. vecLen pendingClassUses - 1 do
        if not (dictTryFind classUseConsumed idx).IsSome then
            let offset, name, c, byName, qfresh = vecGet pendingClassUses idx
            resolveClassUse offset name c byName qfresh

    // subtype bounds on constructed cases: the packed value must
    // implement the interface the case demands
    for off, ty, ifc in vecToList pendingSubChecks do
        (match prune ty with
         | TCon (tn0, _) ->
             let rec implements (tn : string) (depth : int) : bool =
                 depth < 16
                 && ((match dictTryFind impls tn with
                      | Some ifs -> List.contains ifc ifs
                      | None -> false)
                     || (match dictTryFind bases tn with
                         | Some (_, bt) ->
                             (match prune bt with
                              | TCon (bn, _) -> bn = ifc || implements bn (depth + 1)
                              | _ -> false)
                         | None -> false))
             if tn0 <> ifc && not (implements tn0 0) then
                 vecAdd diags (off, tn0 + " does not implement " + ifc + ", which this case requires")
         | _ -> ())

    // retry parked dot-accesses
    // retry the dots the pre-defaulting pass could not place: defaulting
    // may have ground the receiver they were waiting on
    let mutable parked = vecToList dotsLeft
    let mutable progress = true
    while progress do
        progress <- false
        let still = vecNew<int * Type * Type * string> ()
        for offset, recvTy, result, name in parked do
            if tryResolveDot false offset recvTy result name then progress <- true
            else vecAdd still (offset, recvTy, result, name)
        parked <- vecToList still
    // F#'s record-label rule, applied LAST: a field access on a receiver
    // nothing ever grounded (`let get sch = sch.Body` — generalized before
    // any use) resolves BY LABEL, fixing the receiver to the record that
    // declares the field. Only a UNIQUE candidate resolves — the result
    // type cannot discriminate here (it is the binding's own rigid
    // variable), and F#'s scoping usually leaves exactly one record with
    // the label visible per file. A still-ambiguous access stays parked
    // and the backend's warned site-trap names it (never the old silent
    // index-0 read). This step just GROUNDS the receiver — the forced pass
    // below then binds through the ordinary path, which records the owner
    // the backends need.
    for offset, recvTy, result, name in parked do
        match prune recvTy with
        | TVar _ ->
            let cands =
                fieldsLabelled name
                |> List.filter (fun (k, fi) ->
                    k = fi.TypeName + "." + name && fi.DefKey.IsNone && not fi.IsStatic
                    && not (k.Contains "$")
                    && (dictTryFind recordsReg fi.TypeName).IsSome)
                |> List.map snd
            (match cands with
             | [ fi ] ->
                 let subst = dictNew<int, Type> ()
                 for pv in fi.Params do dictSet subst (prunedId pv) (st.Fresh ())
                 let target = TCon (fi.TypeName, fi.Params |> List.map (fun pv -> substVars subst (TVar pv)))
                 // TRIAL first: under the empty-prelude dogfood a receiver
                 // may be constrained by knowledge this run lacks — a label
                 // guess must never manufacture a mismatch diagnostic
                 if (Types.unifyTrial false recvTy target).IsSome then
                     unifyAt offset recvTy target
             | _ -> ())
        | _ -> ()
    // `use x = e` on a type that declares no Dispose. Say it HERE, where the
    // type is known: lowering sees only a member that did not bind, and it
    // falls back to a plain `let` — which is right for a receiver whose type
    // nothing pinned down, and wrong to do quietly for one we know.
    for offset, recvTy, _, name in parked do
        if offset >= 95000000 && name = "Dispose" then
            match prune recvTy with
            | TCon (tn, _) when (dictTryFind knownTypes tn).IsSome ->
                vecAdd diags (offset - 95000000, tn + " declares no Dispose member, so `use` has nothing to call")
            | _ -> ()
    // a use that never took shape (the member passed as a VALUE, say) can
    // wait no longer: force the tie, which binds in declaration order.
    // A member the force CANNOT bind on a receiver whose type is KNOWN is
    // an error here, not a stub in the backend: `Zero<float>.Zero` sailed
    // through check and trapped at run — the receiver was a plain float,
    // and floats have no member Zero. Only concrete named receivers say
    // so: a variable may still resolve at a stamp, and the empty-prelude
    // dogfooding gate types everything through variables.
    /// every type the member table knows anything about, built once — the
    /// parked list is short, but `fields` is not
    let typeHasMembers = dictNew<string, bool> ()
    for _, (fi : FieldInfo) in dictPairs fields do
        if fi.TypeName <> "" then dictSet typeHasMembers fi.TypeName true
    for offset, recvTy, result, name in parked do
        if not (tryResolveDot true offset recvTy result name) then
            match prune recvTy with
            // A FUNCTION HAS NO MEMBERS. `V3d.length` where `V3d` is the
            // let-bound constructor function is F#'s reading of that name —
            // a value shadows a module of its own name — and F# says so
            // (FS0039). Here it reached emission unlowered and the module
            // TRAPPED at the access, with `--strict` the only thing that
            // mentioned it.
            | TFun (_, _) when
                  offset < 30000000
                  && (dictTryFind classes.Classes "Num").IsSome ->
                vecAdd diags (offset, "a function has no member '" + name + "'")
            | TCon (tn, _) when
                  offset < 30000000
                  // only when the PRELUDE is present: the dogfooding gate
                  // infers the compiler's own sources with an empty
                  // prelude and demands zero diagnostics — there, every
                  // prelude-provided member is unknowable, not misspelled
                  && (dictTryFind classes.Classes "Num").IsSome
                  && ((dictTryFind knownTypes tn).IsSome
                      || (dictTryFind recordsReg tn).IsSome
                      || (dictTryFind structTypes tn).IsSome
                      || (dictTryFind unionCasesReg tn).IsSome
                      // A TYPE WE HAVE MEMBERS FOR IS A TYPE WE KNOW. The four
                      // registers above are filled while walking THIS file's
                      // declarations, so every PRELUDE type fell straight
                      // through: `m.Nonsense` on a Map, a list, a string or a
                      // HashSet compiled clean and trapped, where the same
                      // misspelling on a user record is reported. The member
                      // table is the evidence — if it knows what this type
                      // declares, it can say what it does not.
                      //
                      // Safe under the empty-prelude dogfooding gate for the
                      // same reason the `Num` test beside it is: with no
                      // prelude there are no entries, so nothing is knowable
                      // and nothing is reported.
                      || (dictTryFind typeHasMembers tn).IsSome
                      || List.contains tn
                          [ "int"; "float"; "float32"; "float16"; "int64"
                            "uint32"; "uint64"; "int16"; "uint16"; "byte"
                            "sbyte"; "bool"; "char"; "nativeint" ])
                  && List.isEmpty (freeVars recvTy)
                  // a name that exists SOMEWHERE may still bind through
                  // the by-name guess (the arity-split sibling shape in
                  // the adaptive port does); only a name known NOWHERE is
                  // certainly a misspelling
                  && (((dictTryFind fields name).IsNone
                       && List.isEmpty (fieldCandidates name)
                       && (dictTryFind classes.MemberOwner name).IsNone
                       && not (fieldsLabelled name
                               |> List.exists (fun (k, _) -> k.EndsWith ("." + name))))
                      // A receiver that CANNOT INHERIT is the exception to
                      // "the name exists somewhere, so the guess may be
                      // legitimate": a member declared on another type can
                      // never be reached on one, so the name existing
                      // elsewhere is exactly the evidence. `b.ToRot3d`, where
                      // ToRot3d is declared on A only, compiled clean and left
                      // a bare `.ToRot3d` in the tree, which the backend
                      // answers with a trap (KNOWN-ISSUES #28).
                      //
                      // Records and unions qualify for the same reason
                      // structs do — F# forbids inheriting from any of the
                      // three. Restricting it to structs was arbitrary, and
                      // the identical shape on a plain record still built and
                      // trapped. CLASSES stay out: a member reached on one may
                      // be declared on a BASE, and this test would call that a
                      // misspelling.
                      || (((dictTryFind structTypes tn) = Some true
                           || (dictTryFind recordsReg tn).IsSome
                           || (dictTryFind unionsReg tn).IsSome)
                          && (dictTryFind fields (tn + "." + name)).IsNone
                          && List.isEmpty (fieldCandidates (tn + "." + name))
                          && fieldsLabelled name
                             |> List.exists (fun (k, _) -> k.EndsWith ("." + name)))) ->
                vecAdd diags (offset, tn + " has no member " + name)
            // the member EXISTS on the receiver's type but is private: the
            // visibility filter kept it out of every candidate list, and
            // silence here would leave the access an unbound guess
            | TCon (tn, _) when
                  offset < 30000000
                  && (match dictTryFind fields (tn + "." + name) with
                      | Some fi -> not (memberVisible offset fi)
                      | None -> false) ->
                vecAdd diags (offset, "member " + name + " of " + tn + " is private")
            | _ -> ()
    // a loop whose source's type only settled during the fixpoint: wire the
    // enumerator protocol NOW, at the same synthetic offsets the eager
    // branch would have used — the lowering derives them from the loop and
    // reads what they bound to. `for kv in dict` was silently unlowerable
    // because the Dictionary ctor's result resolves late.
    for fo, co, ct, bt in vecToList lateLoopSources do
        match prune ct with
        // the source resolved to a DIRECT shape after the loop typed: wire
        // the same markers the eager path records, or the lowering falls
        // through to the enumerator protocol and reports "no GetEnumerator"
        | TCon ("list", [ e ]) | TCon ("array", [ e ]) ->
            vecAdd arrKindsRaw (co, prune ct)
            unify bt e |> ignore
        | TCon ("string", []) ->
            vecAdd arrKindsRaw (co, TCon ("$str", []))
            unify bt tChar |> ignore
        | TCon (_, _) ->
            let enTy = st.Fresh ()
            let gTy = st.Fresh ()
            if tryResolveDot false (30000000 + fo) ct gTy "GetEnumerator"
               || tryResolveDot true (30000000 + fo) ct gTy "GetEnumerator" then
                unify gTy (TFun (tUnit, enTy)) |> ignore
                let mTy = st.Fresh ()
                (if not (tryResolveDot false (40000000 + fo) enTy mTy "MoveNext") then
                    tryResolveDot true (40000000 + fo) enTy mTy "MoveNext" |> ignore)
                unify mTy (TFun (tUnit, tBool)) |> ignore
                let cTy = st.Fresh ()
                (if not (tryResolveDot false (50000000 + fo) enTy cTy "Current") then
                    tryResolveDot true (50000000 + fo) enTy cTy "Current" |> ignore)
                unify bt cTy |> ignore
        | _ -> ()
    // index sites whose receiver only took shape through a parked dot: the
    // element type is known now, so name the read and tie the result to it
    for offset, recvTy, result, br, idxTy in vecToList pendingIndex do
        // already named by the joint fixpoint above; naming it twice would
        // add a second arrKindsRaw entry for the one site
        if (dictTryFind indexAdvanced offset).IsSome then () else
        match prune recvTy with
        | TCon ("array", [ e ]) ->
            unifyAt offset result e
            vecAdd arrKindsRaw (offset, TCon ("array", [ e ]))
            dictSet arrIndexTargets offset true
        | TCon ("string", []) ->
            unifyAt offset result tChar
            vecAdd arrKindsRaw (offset, TCon ("$str", []))
        | _ ->
            // a receiver that only took shape through a parked dot may still
            // be a type with an indexer
            if br > 0 && tryResolveIndexer recvTy br idxTy result then
                dictSet indexerTargets offset true
            else
                // Nothing can index this. Say so HERE: the read used to reach
                // emission as an unnamed array access, which compiles to a
                // cast that fails at run time — a wrong program with no
                // diagnostic anywhere.
                match prune recvTy with
                | TCon (tn, _) when (dictTryFind knownTypes tn).IsSome ->
                    vecAdd diags (offset, tn + " cannot be indexed: it is not an array and declares no Item member")
                | _ -> ()

    // record literals: name the instantiation once everything is solved
    for offset, ty in vecToList pendingRecords do
        vecAdd fieldOwnersRaw (offset, instName ty)
    // field READS the same way, for the same reason — except where a
    // class dot-member already claimed the offset
    for offset, ty in vecToList pendingOwners do
        if not (dictTryFind clsDotOffsets offset).IsSome then
            vecAdd fieldOwnersRaw (offset, instName ty)
    // base instantiations keep their FULL argument names — member stamping
    // maps the base's parameters positionally against them
    for offset, ty in vecToList pendingBaseInsts do
        match prune ty with
        | TCon (_, args) when not (List.isEmpty args) ->
            vecAdd fieldOwnersRaw (offset, "$baseinst:" + String.concat "@" (args |> List.map typeConName))
        | _ -> ()

    // contextual casts: the target is whatever the context settled on.
    // A STRUCT target is flagged: `defaultof` of a struct is a ZEROED value,
    // not a null, and lowering needs to know which to build.
    for offset, ty in vecToList pendingCasts do
        match prune ty with
        | TCon (n, _) ->
            if (dictTryFind structTypes n) = Some true
            then addMemberSite (offset, "$struct:" + n)
            else addMemberSite (offset, n)
        // still a variable: `defaultof<'Value>` inside a generic body. The
        // zero depends on what the STAMP substitutes — record the symbolic
        // name so lowering can defer the choice instead of writing a null
        // into a slot the instantiation unboxes as int.
        | TVar v -> addMemberSite (offset, "#" + string v.Id)
        | _ -> ()

    // Anything still parked has an indeterminate receiver. We do NOT guess a
    // member from the name alone: the access stays unbound, and emission
    // rejects it with a real error rather than calling the wrong function.

    let kindOf (t : Type) : string =
        match prune t with
        | TCon ("float", []) -> "f"
        | TCon ("float32", []) -> "s"
        | TCon ("float16", []) -> "h"
        | TCon ("int64", []) -> "l"
        | TCon ("uint32", []) -> "w"
        | TCon ("uint64", []) -> "v"
        | TCon ("nativeint", []) -> "p"
        | TCon ("string", []) -> "t"
        // conversions and print need these; operator suffixes filter them
        | TCon ("bool", []) -> "b"
        | TCon ("char", []) -> "c"
        // print routing wants the plain cases named too — a `print
        // ((s :> IShape).Area)` had no static classification left by the
        // time the linear backend picked a formatter
        | TCon ("int", []) -> "i"
        | TCon (("byte" | "sbyte" | "int16" | "uint16"), []) -> "i"
        | _ -> ""

    // A NAME MAY BIND ONLY ONCE IN ONE PATTERN. `match (1, 2) with (x, x) -> x`
    // answered 2 — the second binder silently won — where F# rejects it
    // (FS0038). Nobody writes that meaning "the last one"; they mean "both
    // elements equal", which is not what a pattern says in this language.
    //
    // OR-ALTERNATIVES SHARE THEIR NAMES BY DESIGN: `| A x | B x ->` binds `x`
    // on both sides and must. There is no OrPat node — a `|` is a TOKEN
    // between sibling patterns — and it appears at any depth, parenthesised
    // inside a pattern as readily as at the top of a clause. This compiler's
    // own source has `(EVar (v, hsch) | EVarI (v, hsch, _))`, which a walk
    // that merged children blindly rejected. So `|` starts a new BRANCH:
    // duplicates are an error within one branch and expected across them.
    let rec patNames (m : GreenNode) : (string * int) list =
        if m.NodeKind = IdentPat then
            // a DOTTED name is a qualified case, never a binder; an undotted
            // one binds only when it introduced a definition here, which is
            // what tells `x` apart from a nullary case name
            if tokensOf m |> List.exists (fun t -> t.Kind = Operator && t.Text = ".") then []
            else
                match tokensOf m |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead with
                | Some t when (dictTryFind defsAt t.Offset).IsSome -> [ (t.Text, t.Offset) ]
                | _ -> []
        else
            let mutable branch : (string * int) list = []
            let mutable earlier : (string * int) list = []
            // In a RECORD pattern the field LABEL is an identifier too, and
            // `{ a = a }` names the field and the binder the same thing —
            // counted blindly that is a duplicate, and every such pattern was
            // rejected. Only what follows an `=` binds.
            let isRec = m.NodeKind = RecordPat
            let mutable afterEq = not isRec
            for c in m.Children do
                match c with
                | GToken t when isRec && t.Kind = Operator && t.Text = "=" -> afterEq <- true
                | GToken t when isRec && t.Kind = Semicolon -> afterEq <- false
                | GToken t when t.Kind = Operator && t.Text = "|" ->
                    earlier <- earlier @ branch
                    branch <- []
                | GNode m2 when isPatKind m2.NodeKind && not afterEq -> ()
                | GNode m2 when isPatKind m2.NodeKind ->
                    let ns = patNames m2
                    for nm, off in ns do
                        if branch |> List.exists (fun (n2, _) -> n2 = nm) then
                            vecAdd diags (off, "'" + nm + "' is bound twice in this pattern")
                    branch <- branch @ ns
                | _ -> ()
            (earlier @ branch) |> List.distinctBy (fun (n2, _) -> n2)
    let rec dupScan (inPat : bool) (g : Green) : unit =
        match g with
        | GNode n ->
            if not inPat && isPatKind n.NodeKind then patNames n |> ignore
            for c in n.Children do dupScan (inPat || isPatKind n.NodeKind) c
        | GToken _ -> ()
    dupScan false (GNode root)

    // judge the numeric printf holes now that their variables have settled.
    // A type still VARIABLE stays lenient — the argument may be a generic
    // parameter of the enclosing binding, decided per instantiation.
    for off, c, ty in vecToList numHoleSites do
        match prune ty with
        // WHAT A PRIMITIVE IS comes from the one table, not from a list kept
        // here. The list had never been told the spellings the rest of the
        // compiler knows, so `%d` rejected `int32` and `unativeint` and `%f`
        // rejected `double` — all three of which F# accepts, because they are
        // the same types under different names. `bool` and `char` ride an int
        // and are still not numbers, which is what `Numeric` says.
        | TCon (tn, _) when
              (let wantsFloat = (c = 'f' || c = 'e' || c = 'E' || c = 'g' || c = 'G')
               match TypeInfo.primitiveOf tn with
               | Some s -> if wantsFloat then not s.Float else not (s.Numeric && not s.Float)
               | None -> true) ->
            vecAdd diags
                (off,
                 "%" + string c + " expects "
                 + (if c = 'f' || c = 'e' || c = 'E' || c = 'g' || c = 'G' then "a float"
                    else "an integer")
                 + ", not '" + tn + "'")
        | _ -> ()
    // judge the null literals now that their variables have settled
    for off, ty in vecToList nullSites do
        match prune ty with
        | TCon (tn, _) when
              (dictTryFind unionsReg tn).IsSome
              || (dictTryFind recordsReg tn).IsSome
              || (dictTryFind structTypes tn) = Some true
              || List.contains tn
                  [ "int"; "float"; "float32"; "float16"; "int64"; "uint64"
                    "uint32"; "int16"; "uint16"; "byte"; "sbyte"; "bool"
                    "char"; "nativeint"; "unit" ] ->
            vecAdd diags (off, "the type '" + tn + "' does not have 'null' as a proper value")
        | _ -> ()
    // ---- INCOMPLETE MATCHES -------------------------------------------------
    // F#'s FS0025, decided CONSERVATIVELY: a warning only when a missing
    // value can be NAMED. Anything the patterns do not let this decide — a
    // tuple of refutable parts, a list literal, a type test, an active
    // pattern — stays silent; a false warning teaches people to ignore them.
    // A guarded clause covers nothing, as in F#.
    let matchWarnings () : (int * string) list =
        let unionCases = dictNew<string, (string * int) list> ()
        let unionsOfCase = dictNew<string, string list> ()
        for k, cs in dictPairs ifaces do
            if k.StartsWith "$union:" then
                let un = k.Substring 7
                dictSet unionCases un cs
                for cn, _ in cs do
                    let prev = match dictTryFind unionsOfCase cn with Some l -> l | None -> []
                    dictSet unionsOfCase cn (un :: prev)
        let patNodes (n : GreenNode) = nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind)
        // kind: 0 irrefutable, 1 case, 2 literal, 3 nil, 4 cons, 9 undecidable
        let rec classify (p : GreenNode) : int * string * GreenNode list =
            match p.NodeKind with
            | WildcardPat -> 0, "", []
            | ParenPat | AsPat ->
                (match patNodes p with
                 | [ one ] -> classify one
                 | first :: _ when p.NodeKind = AsPat -> classify first
                 | _ -> 9, "", [])
            | TuplePat | StructTuplePat ->
                let ks = patNodes p |> List.map classify
                if ks |> List.forall (fun (k, _, _) -> k = 0) then 0, "", [] else 9, "", []
            | IdentPat ->
                (match tokensOf p |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                 | Some t when (dictTryFind unionsOfCase t.Text).IsSome
                               && (charAt t.Text 0 >= 'A' && charAt t.Text 0 <= 'Z') -> 1, t.Text, []
                 | Some t when charAt t.Text 0 >= 'A' && charAt t.Text 0 <= 'Z' -> 9, "", []
                 | Some _ -> 0, "", []
                 | None -> 9, "", [])
            | AppPat ->
                let headName =
                    match tokensOf p |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                    | Some t -> Some t.Text
                    | None ->
                        match patNodes p with
                        | h :: _ when h.NodeKind = IdentPat ->
                            (match tokensOf h |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                             | Some t -> Some t.Text
                             | None -> None)
                        | _ -> None
                let argNodes =
                    let ps = patNodes p
                    let ps =
                        match ps with
                        | h :: rest when h.NodeKind = IdentPat
                                         && (tokensOf p |> List.filter (fun t -> t.Kind = Ident)).IsEmpty -> rest
                        | _ -> ps
                    match ps with
                    | [ one ] when one.NodeKind = ParenPat ->
                        (match patNodes one with
                         | [ t ] when t.NodeKind = TuplePat -> patNodes t
                         | inner -> inner)
                    | _ -> ps
                (match headName with
                 | Some hn when (dictTryFind unionsOfCase hn).IsSome -> 1, hn, argNodes
                 | _ -> 9, "", [])
            | LiteralPat ->
                (match tokensOf p |> List.tryHead with
                 | Some t -> 2, t.Text, []
                 | None -> 9, "", [])
            | ListPat -> if List.isEmpty (patNodes p) then 3, "", [] else 9, "", []
            | ConsPat -> 4, "", patNodes p
            | _ -> 9, "", []
        // 0 covered, 1 missing (with an example), 2 undecidable
        let rec missing (pats : GreenNode list) (depth : int) : int * string =
            let cls = pats |> List.map classify
            if depth > 4 then 2, ""
            elif cls |> List.exists (fun (k, _, _) -> k = 0) then 0, ""
            elif List.isEmpty cls then 2, ""
            elif cls |> List.exists (fun (k, _, _) -> k = 9) then 2, ""
            elif cls |> List.forall (fun (k, _, _) -> k = 2) then
                let lits = cls |> List.map (fun (_, l, _) -> l)
                if lits |> List.forall (fun l -> l = "true" || l = "false") then
                    if not (List.contains "true" lits) then 1, "true"
                    elif not (List.contains "false" lits) then 1, "false"
                    else 0, ""
                else 1, "_"
            elif cls |> List.forall (fun (k, _, _) -> k = 3 || k = 4) then
                if not (cls |> List.exists (fun (k, _, _) -> k = 3)) then 1, "[]"
                elif not (cls |> List.exists (fun (k, _, _) -> k = 4)) then 1, "_ :: _"
                elif cls |> List.exists (fun (k, _, args) ->
                        k = 4 && args |> List.forall (fun a -> let (ka, _, _) = classify a in ka = 0)) then 0, ""
                else 2, ""
            elif cls |> List.forall (fun (k, _, _) -> k = 1) then
                let names = cls |> List.map (fun (_, n, _) -> n) |> List.distinct
                // the ONE union that declares every case written
                let cands =
                    match dictTryFind unionsOfCase (List.head names) with
                    | Some us ->
                        us |> List.filter (fun u ->
                            match dictTryFind unionCases u with
                            | Some cs -> names |> List.forall (fun n -> cs |> List.exists (fun (c, _) -> c = n))
                            | None -> false)
                    | None -> []
                match cands with
                | [ u ] ->
                    let cs = match dictTryFind unionCases u with Some c -> c | None -> []
                    let mutable result = (0, "")
                    for (cn, arity) in cs do
                        if fst result = 0 then
                            let argLists = cls |> List.filter (fun (_, n, _) -> n = cn) |> List.map (fun (_, _, a) -> a)
                            if List.isEmpty argLists then
                                result <- (1, (if arity = 0 then cn else cn + " _"))
                            elif arity = 0 then ()
                            elif argLists |> List.exists (fun a -> a |> List.forall (fun x -> let (kx, _, _) = classify x in kx = 0)) then ()
                            elif arity = 1 && argLists |> List.forall (fun a -> List.length a = 1) then
                                (match missing (argLists |> List.map List.head) (depth + 1) with
                                 | 1, ex -> result <- (1, cn + " (" + ex + ")")
                                 | 2, _ -> result <- (2, "")
                                 | _ -> ())
                            else result <- (2, "")
                    result
                | _ -> 2, ""
            else 2, ""
        vecToList matchSites
        |> List.choose (fun (off, clauses) ->
            if off >= 30000000 then None
            else
                let pats = clauses |> List.filter (fun (_, guarded) -> not guarded) |> List.collect fst
                match missing pats 0 with
                | 1, ex ->
                    Some (off, "incomplete pattern match: for example, the value '" + ex
                               + "' may indicate a case not covered by the pattern(s)")
                | _ -> None)

    (if inferTiming then
        eprintfn "INFER %s: setup+classes %d, predeclare %d, declarations %d, end passes %d ms"
            path (int (tInfer0 - tInfer00)) (int (tInfer1 - tInfer0)) (int (tInfer2 - tInfer1)) (int (monoMs () - tInfer2)))
    // a field assignment whose dot parked: `let setIt r = r.X <- 5` has no
    // receiver type when the `<-` is typed, the label rule places it only at
    // the end, and the check above found no owner and said nothing — so an
    // IMMUTABLE field was written, where F# reports FS0005
    for off, fname in vecToList pendingMutChecks do
        match dictTryFind recordFieldOwnerAt off with
        | Some tn when not ((dictTryFind fields ("$mut:" + tn + "." + fname)).IsSome) ->
            vecAdd diags (off, "the field '" + fname + "' of " + tn + " is not mutable")
        | _ -> ()
    // A CLASS USE NOTHING WILL EVER STAMP. A pending use names its type
    // variable and waits for the enclosing binding to be specialized — but
    // if no binding of this file quantifies that variable (top-level code,
    // a value whose type defaulting could not settle), no copy is ever made,
    // and the backend could only emit a trap: `let v = Zero` then `v.Size`
    // built clean and died on its first statement. Report it here instead.
    (let quantified = dictNew<int, bool> ()
     let mark (vs : Var list) = for v in vs do dictSet quantified v.Id true
     for _, sch in dictPairs defSchemes do mark sch.Quantified
     for _, (fi : FieldInfo) in dictPairs fields do
         match fi.DefKey with
         | Some (p, _) when p = path ->
             mark fi.Params
             mark fi.Quantified
         | _ -> ()
     for _, v in dictPairs classes.Instances do
         for i in vecToList v do
             if i.Path = path then mark i.Params
     for _, cd in dictPairs classes.Classes do
         if cd.Path = path then mark cd.Params
     for k, _ in dictPairs skolemCases do dictSet quantified k true
     let reported = dictNew<int, bool> ()
     for off, cls, ty in vecToList classPendingTypes do
         match prune ty with
         | TVar v when not (dictTryFind quantified v.Id).IsSome && not (dictTryFind reported off).IsSome ->
             dictSet reported off true
             vecAdd diags
                 (off, "the type here cannot be determined, so no instance of " + cls
                       + " can be chosen for it; add a type annotation")
         | _ -> ())
    { Diagnostics = vecToList diags
      Warnings = matchWarnings ()
      FreshIdents =
          (let named = Set.ofList (vecToList namedArgNameOffs)
           vecToList freshIdentsRaw |> List.filter (fun o -> not (Set.contains o named)))
      DefTypes =
        vecToList defTypes
        |> List.map (fun (off, len, ty) -> off, len, typeString ty)
      OpKinds =
        vecToList opKindsRaw
        |> List.map (fun (off, ty) -> off, kindOf ty)
        |> List.filter (fun (_, k) -> k <> "")
      ShowDerive =
        vecToList showDeriveRaw
        |> List.map (fun (key, rn, off, isU, pvars, entries) ->
            // the ids are read HERE, with the same pruning the component
            // names get — recorded earlier they named a var that had since
            // linked, and the body's `#id` no longer matched the stamp
            key, rn, off, isU, pvars |> List.map (fun (v : Var) -> prunedId v),
            entries |> List.map (fun (n2, comps) -> n2, comps |> List.map instConName))
      OrdDerive =
        vecToList ordDeriveRaw
        |> List.map (fun (key, rn, off, isU, pvars, entries) ->
            // the ids are read HERE, with the same pruning the component
            // names get — recorded earlier they named a var that had since
            // linked, and the body's `#id` no longer matched the stamp
            key, rn, off, isU, pvars |> List.map (fun (v : Var) -> prunedId v),
            entries |> List.map (fun (n2, comps) -> n2, comps |> List.map instConName))
      ArbDerive =
        vecToList arbDeriveRaw
        |> List.map (fun (key, rn, off, isU, pids, entries) ->
            key, rn, off, isU, pids,
            entries |> List.map (fun (n2, comps) -> n2, comps |> List.map instConName))
      InstSites =
        vecToList instRaw
        |> List.map (fun (off, fresh) ->
            off,
            fresh |> List.map (fun f ->
                match prune f with
                // The name carries the ARGUMENTS. Dropping them is what left
                // a constraint inside a generic function with nothing to
                // dispatch on: `total` at list<int> and at list<float> were
                // both just "list", so the `when Sized<'a>` of a generic
                // `instance Sized<list<'a>>` had no element type to resolve.
                // (This is only the INSTANTIATION name; a field owner is
                // still named by its constructor alone — see `instName`.)
                | TCon (_, args) when not (List.isEmpty args) -> instConName f
                | TCon (n, _) -> n
                // still a variable: this use sits inside a generic body and
                // instantiates at the ENCLOSING binding's type variable —
                // name it so stamping can substitute the caller's argument
                | TVar v -> "#" + string v.Id
                // a TUPLE names its arity and elements — instance dispatch
                // needs pair and triple apart, and the elements resolve the
                // instance's own `when` contexts
                | TTuple _ -> instConName f
                // a function is a uniform reference with nothing to dispatch
                | TFun _ -> "$ref"
                // an application whose head is still a constructor VARIABLE:
                // symbolic, like a bare variable — stamping substitutes it
                | TApp (_, _) as ap -> typeConName ap
                | _ -> ""))
        // ONE CALL SITE, ONE INSTANTIATION — and every consumer already
        // assumes it (`for off, i in inf.InstSites do dictSet ik off i`, in
        // three places, so the LAST entry silently wins). An argument is
        // typed more than once: the member path takes a `dotDemand` before
        // typing the head, and a nested application does it again, so
        // `print (string (a.Dot b))` recorded the Dot call FOUR times where
        // `let d = a.Dot b` records it once.
        //
        // The duplicates are not equal. A recording whose variables never
        // settled belongs to an ATTEMPT that was abandoned; the names are
        // read at the END of inference, after everything that could bind
        // them has run, so a variable still free here is one nothing
        // observed. The last of the four was exactly that — `Dot$int$int$#N`
        // collapsed to `Dot$int$int$obj`, a member returning a BOXED int
        // while the `string` at the call had been resolved at int and read
        // the box pointer as the value. It printed an ADDRESS.
        //
        // So prefer the entry with the fewest symbolic components, keeping
        // the last among equals — a site that really is generic has only
        // symbolic entries and is unaffected.
        |> fun sites ->
            let best = dictNew<int, string list> ()
            let openCount (ns : string list) =
                ns |> List.sumBy (fun (n : string) -> if n.Contains "#" then 1 else 0)
            for (off, ns) in sites do
                match dictTryFind best off with
                | Some prev when openCount prev < openCount ns -> ()
                | _ -> dictSet best off ns
            sites
            |> List.map (fun (off, _) -> off, (dictTryFind best off).Value)
            |> List.distinctBy fst
      MemberSites = vecToList memberSitesRaw
      FieldOwners = vecToList fieldOwnersRaw
      CompStatements = vecToList compStmtsRaw
      CompValues = vecToList compValuesRaw
      CustomOps = vecToList customOpsRaw
      CompBuilders =
        vecToList compBuildersRaw
        |> List.map (fun (off, ty) ->
            off,
            match prune ty with
            | TCon (n, _) -> n
            | _ -> "")
        |> List.filter (fun (_, n) -> n <> "")
      CtorSites = vecToList ctorSitesRaw
      ClassUses = vecToList classUsesRaw
      ClassPending = vecToList classPendingRaw
      ExistPack =
        (let out = vecNew<int * (string * int * string * string list) list> ()
         let nameElem (t : Type) : string =
             match prune t with
             | TCon (_, ta) as ct when not (List.isEmpty ta) -> instConName ct
             | TCon (n2, _) -> n2
             | TVar v -> "#" + string v.Id
             | TTuple _ as tt -> instConName tt
             | TFun _ -> "$ref"
             | _ -> ""
         for off, cninfo, c, qf in vecToList packSitesRaw do
             (match dictTryFind classes.Classes c.Class with
              | Some cd ->
                  // the packed member fn is generic in the case's ELEMENTS:
                  // stamp it at the ctor use's element instantiation (the
                  // ctor's quantified vars minus the constraint's own args)
                  let elems =
                      qf |> List.map nameElem |> List.filter (fun e -> e <> "")
                  let fns =
                      cd.Members |> List.choose (fun ((mn : string), _) ->
                          match instanceMember true true c mn [] with
                          | Some k -> Some (k.MPath, k.MOffset, k.MName, elems)
                          | None -> None)
                  (if List.length fns = List.length cd.Members then
                      vecAdd out (off, fns)
                   else vecAdd diags (off, "no instance packs " + cninfo))
              | None -> ())
         vecToList out)
      ExistCases =
        (let out = vecNew<string * int> ()
         for _, cninfo in dictPairs existCtor do
             (match cninfo.Split ':' |> Array.toList with
              | [ cn; cls ] ->
                  (match dictTryFind classes.Classes cls with
                   | Some cd -> vecAdd out (cn, List.length cd.Members)
                   | None -> ())
              | _ -> ())
         vecToList out)
      ExistMatch =
        vecToList existMatchRaw
        |> List.map (fun (po, cninfo) ->
            po, (match cninfo.Split ':' |> Array.toList with cn :: _ -> cn | [] -> cninfo))
      DictUses = vecToList dictUsesRaw
      ExprTypes =
        vecToList exprTypesRaw
        |> List.map (fun (st, en, ty) -> st, en, Types.typeString (prune ty))
      // the `%A` holes that DO have a renderer, by offset. Their own table:
      // these offsets also name operators in OpTypes, and filtering that one
      // took an operator's type with it. (No `let` here — a binding inside a
      // record field is not in the subset the compiler itself compiles.)
      StrTypes =
        vecToList strHolesRaw
        // an unsatisfied Show normally drops the entry — the runtime walker
        // handles it. But a type that OVERRIDES ToString has an answer of its
        // own, and Lower can only route to it if the type reaches Lower at
        // all: a class has no Show instance, so `string c` fell through to
        // the walker and printed "?" while `c.ToString ()` beside it was
        // right (KNOWN-ISSUES #8, the class half).
        |> List.filter (fun (off, ty) ->
            not (List.contains off (vecToList showUnsolved))
            || (match prune ty with
                | TCon (n, _) -> (dictTryFind fields (canonTypeName n + ".ToString")).IsSome
                | _ -> false))
        // a PRIMITIVE keeps the conversion it already had: its `str` is
        // literally `string x`, so routing it through the class is an
        // infinite regress
        |> List.filter (fun (_, ty) -> kindOf ty = "")
        |> List.map (fun (off, ty) ->
            off,
            match prune ty with
            | TCon (n, targs) when not (List.isEmpty targs) ->
                (match Types.instConName (prune ty) with
                 | "" -> canonTypeName n
                 | nm -> nm)
            | TCon (n, _) -> canonTypeName n
            // a TUPLE is a type too, and `string (1, "a")` is one of the
            // shapes this exists for — it has no TCon name, so it is spelled
            // the way every other tuple instantiation is
            | TTuple _ -> Types.instConName (prune ty)
            | _ -> "")
        |> List.filter (fun (_, n) -> n <> "")
      ShowTypes =
        vecToList showHolesRaw
        |> List.filter (fun (off, _) -> not (List.contains off (vecToList showUnsolved)))
        |> List.map (fun (off, ty) ->
            off,
            match prune ty with
            | TCon (n, targs) when not (List.isEmpty targs) ->
                (match Types.instConName (prune ty) with
                 | "" -> canonTypeName n
                 | inm -> inm)
            | TCon (n, _) -> canonTypeName n
            | TTuple _ as tt -> Types.instConName tt
            | _ -> "")
        |> List.filter (fun (_, n) -> n <> "" && not (n.StartsWith "#"))
      OpTypes =
        vecToList opTypesRaw
        |> List.map (fun (off, ty) ->
            off,
            match prune ty with
            // an APPLIED head keeps its arguments (`GV$<#39>`): the operand
            // type of a class operator on a generic type carries the
            // element, and stamping substitutes the `#id` per copy — a bare
            // head resolved every specialized caller to ONE shared body
            | TCon (n, targs) when not (List.isEmpty targs) ->
                (match Types.instConName (prune ty) with
                 | "" -> canonTypeName n
                 | inm -> inm)
            | TCon (n, _) -> canonTypeName n
            // a variable of the enclosing binding: named so that stamping
            // substitutes the caller's argument and the operator resolves
            // in the specialized copy
            | TVar v -> "#" + string v.Id
            // a TUPLE names its own instance head ($tup2$<int.string>), which
            // is how `%A` on a tuple finds the Show instance
            | TTuple _ as tt -> Types.instConName tt
            | _ -> "")
      ArrKinds =
        // a loop source that only became known after the walk joins the
        // markers — but ONLY as a list or an array, the two shapes lowering
        // can walk without anything having been parked for it
        (vecToList arrKindsRaw
         @ (vecToList lateLoopSources
            |> List.choose (fun (_, off, ty, _) ->
                match prune ty with
                | TCon ("list", [ _ ]) | TCon ("array", [ _ ]) -> Some (off, ty)
                // a string walks by index under the sentinel, and can never
                // have been the enumerator protocol
                | TCon ("string", []) -> Some (off, TCon ("$str", []))
                // a loop source whose type NEVER resolved (a forward-referenced
                // rec-group member returns one: the sibling's return type is
                // still a variable when the `for` is typed, and the app-result
                // recorder parks that variable as a bogus "#N" array kind). The
                // value is a cons list at run time, so default to a list walk —
                // else lowering reads its cons cells as packed array elements.
                | TVar _ -> Some (off, TCon ("list", [ st.Fresh () ]))
                | _ -> None)))
        |> List.choose (fun (off, ty) ->
            let nameOf (t : Type) =
                match prune t with
                // a NESTED array is a reference like any other object: the
                // outer array holds pointers, so it is a uniform $ref array.
                // Naming it "array" asked the emitter for a packed layout
                // that does not exist and trapped on the cast.
                | TCon ("array", _) -> Some "$ref"
                // the name carries the instantiation, so an array of
                // Pair<int,int> is packed rather than an array of boxes
                | TCon (_, _) -> Some (instName t)
                // element type is the enclosing binding's type variable:
                // name it so stamping substitutes the real element type
                | TVar v -> Some ("#" + string v.Id)
                // tuples and functions are uniform references: the array is
                // a plain anyref array whatever they are
                | _ -> Some "$ref"
            match prune ty with
            // every site records the ARRAY type, so this unwraps exactly
            // once: `int[][]` names its element `$ref` (a nested array is a
            // reference), never the inner element's packed kind
            | TCon ("array", [ e ]) -> nameOf e |> Option.map (fun n -> off, n)
            | TCon (_, _) -> Some (off, instName ty)
            | TVar v -> Some (off, "#" + string v.Id)
            // an index site records the ELEMENT type directly; a tuple or
            // function element is a uniform reference
            | TTuple _ | TFun _ -> Some (off, "$ref")
            | _ -> None) }
