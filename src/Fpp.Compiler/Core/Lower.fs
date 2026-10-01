module Fpp.Core.Lower

open Fpp.Prelude
open Fpp.Syntax
open Fpp.Analysis
open Fpp.Analysis.Types
open Fpp.Core.Ir

// Surface tree -> typed core, for the v1 emission subset: the functional
// language (let/rec, lambdas, application, match, if, tuples, lists,
// records, DUs, operators). Everything else lowers to EUnknown with a note
// — lossless in spirit: lowering never fails, it reports.

type private LetShape =
    | SimpleLet of bool * VarId * Scheme * Expr * Expr option
    | DestructureLet of Pat * Expr * Expr option
    /// `let struct(a, b) = e`: bind the struct once, then read its fields.
    /// One NODE per element (wildcards keep their position — a binder list
    /// alone would renumber `struct(_, n)` as Item1; a nested tuple stays
    /// one element and is matched out of its field).
    | StructLet of GreenNode list * string * Expr * Expr option

let lower (path : string) (root : GreenNode) (binder : Resolve.BindResult)
          (schemes : Dict<string, Scheme>) (opKinds : Dict<int, string>)
          (arrKinds : Dict<int, string>) (instSites : Dict<int, string list>)
          (memberSites : Dict<int, string>) (fieldOwners : Dict<int, string>)
          (ctorSites : Dict<int, int>)
          (projectMembers : Dict<string, Resolve.Definition>)
          (fieldsTable : Dict<string, Fpp.Analysis.Infer.FieldInfo>)
          (ifaces : Dict<string, (string * int) list>)
          /// derived name -> (own params, base type). Carries INTERFACE
          /// inheritance as well as class inheritance, which is what lets a
          /// class implementing `IDer : IBase` get an IBase vtable row.
          (ifaceBases : Dict<string, Var list * Type>)
          (classUses : Dict<int, Fpp.Analysis.Classes.InstMember>)
          (classPending : Dict<int, string>)
          (opTypes : Dict<int, string>)
          (tyAliases : Dict<string, Var list * Type>)
          (arbDerive : (string * string * int * bool * int list * (string * string list) list) list)
          (ordDerive : (string * string * int * bool * int list * (string * string list) list) list)
          (showDerive : (string * string * int * bool * int list * (string * string list) list) list)
          (showTypes : (int * string) list) (strTypes : (int * string) list)
          (existPack : Dict<int, (string * int * string * string list) list>)
          (existCases : Dict<string, int>)
          (existMatch : Dict<int, string>)
          (dictUses : Dict<int, int * int>) : LowerResult =

    // A SYNTHETIC LOCAL MUST NOT LIVE IN THE SOURCE'S PATH. Every one below is
    // minted at `<some node's offset> + <a bias>`, and the biases are small —
    // 1000, 50000, 600000, 670000. The backend keys its function table by
    // `path:offset`, so in a source longer than the bias the synthetic local
    // lands ON a real top-level function and is taken for one: the interface
    // eta parameter `_eta0` at 223,642 + 670,000 met `YieldFrom` at 893,642 in
    // the 917 KB adaptive port, was eta-expanded to that function's arity, and
    // the resulting closure read a FREE variable as its second argument. MapExt
    // then built an unordered tree, because `cmp.Compare(key, n.Key)` answered
    // on garbage — with no diagnostic anywhere, and only in a source big enough
    // to reach the bias. Its own path cannot be any file's, so the collision
    // cannot happen at any size.
    let synPath = "(syn)"
    let notes = vecNew<int * string> ()
    let decls = vecNew<Decl> ()

    /// A reference to the instance member a class use resolved to. A GENERIC
    /// instance is a template, so the reference carries the instantiation and
    /// monomorphization stamps one body per element type — which is what
    /// makes the instance's own `when` context resolve per use rather than
    /// once for the whole program.
    /// the hidden payload slot of an existential case, bound at the match
    /// and read wherever the branch dispatches through the packed member
    let existSlotVar (patOff : int) (i : int) : VarId =
        { Path = path; Offset = 97000000 + patOff * 8 + i
          Name = "$dm" + string patOff + "_" + string i }

    let classRef (im : Fpp.Analysis.Classes.InstMember) : Expr =
        let v = { Path = im.MPath; Offset = im.MOffset; Name = im.MName }
        let sch = mono (TCon ("?", []))
        if List.isEmpty im.MInst then EVar (v, sch) else EVarI (v, sch, im.MInst)

    let mutable pendingStruct = false
    let mutable pendingExport = false
    let mutable pendingJsImport = false
    // Set while lowering the loop of a list comprehension: the loop's BODY
    // is the yielded element, so it accumulates instead of being evaluated
    // for effect. Consumed on entry to the body, so a nested loop inside it
    // is an ordinary loop again.
    let mutable yieldInto : VarId option = None
    // Set while lowering the STATEMENT form of a comprehension. Unlike the
    // arrow form the yields are explicit and can sit anywhere — inside an
    // `if`, a `match` arm, a nested loop — so the sink is dynamic and the
    // interception happens at `yield` itself, wherever the ordinary lowering
    // reaches it.
    let mutable compAcc : VarId option = None
    // offsets of top-level `let` bindings in this file — the only symbols
    // Link can clone, hence the only uses that carry instantiations
    let topLevelDefs = dictNew<int, bool> ()
    /// type-declaration name tokens seen during the top-level collect; the
    /// definitions resolve AFTER the binder tables are built below
    let typeDeclNames = dictNew<int, string> ()
    let typeDeclArity = dictNew<int, int> ()
    let rec collectTop (g : Green) : unit =
        match g with
        | GToken _ -> ()
        | GNode n ->
            match n.NodeKind with
            | LetDecl ->
                (match n.Children
                       |> List.tryPick (fun c ->
                            match c with
                            | GNode p when p.NodeKind = IdentPat ->
                                Green.tokens (GNode p) |> List.tryFind (fun t -> t.Kind = Ident)
                            | _ -> None) with
                 | Some t -> dictSet topLevelDefs t.Offset true
                 | None -> ())
            | TypeDecl ->
                // a class' constructor and members are top-level functions
                // too, so their uses may carry specialization demands
                (match n.Children |> List.tryPick (fun c -> match c with GToken t when t.Kind = Ident -> Some t | _ -> None) with
                 | Some t ->
                     dictSet topLevelDefs t.Offset true
                     dictSet typeDeclNames t.Offset t.Text
                     // the declared ARITY too: two classes may share the
                     // bare name at different arities (the two
                     // AbstractReaders), and a base-constructor call picks
                     // its target by the WRITTEN argument count
                     let arity =
                         match n.Children |> List.tryPick (fun c -> match c with GNode m when m.NodeKind = TyParams -> Some m | _ -> None) with
                         | Some tp -> Green.tokens (GNode tp) |> List.filter (fun x -> x.Kind = Ident) |> List.length
                         | None -> 0
                     dictSet typeDeclArity t.Offset arity
                 | None -> ())
                let rec collectMembers (m : GreenNode) =
                    if m.NodeKind = MemberDecl then
                        (match m.Children |> List.choose (fun c -> match c with GToken t when t.Kind = Ident -> Some t | _ -> None) with
                         | [ _; nm ] | [ nm ] -> dictSet topLevelDefs nm.Offset true
                         | _ -> ())
                        // `member x.P with get … and set …` declares the
                        // writer as a SEPARATE function, named by the `set`
                        // keyword. Without it here, a use site could not
                        // carry a specialization demand, and a setter whose
                        // body depends on the layout (`items.[i] <- v`) was
                        // called through the template the stamper had already
                        // removed — "unbound variable set_Item".
                        for c in m.Children do
                            match c with
                            | GNode a when a.NodeKind = AccessorDecl ->
                                (match Green.tokens (GNode a) |> List.tryFind (fun t -> t.Kind = Ident) with
                                 | Some t -> dictSet topLevelDefs t.Offset true
                                 | None -> ())
                            | _ -> ()
                    elif m.NodeKind = InterfaceImpl then
                        m.Children |> List.iter (fun c -> match c with GNode x -> collectMembers x | _ -> ())
                    elif m.NodeKind = LetDecl
                         && (Green.tokens (GNode m) |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static")) then
                        // a `static let` lifts to a top-level binding, so its
                        // uses may carry specialization demands too
                        match m.Children
                              |> List.tryPick (fun c ->
                                   match c with
                                   | GNode p when p.NodeKind = IdentPat ->
                                       Green.tokens (GNode p) |> List.tryFind (fun t -> t.Kind = Ident)
                                   | _ -> None) with
                        | Some t -> dictSet topLevelDefs t.Offset true
                        | None -> ()
                n.Children |> List.iter (fun c -> match c with GNode m -> collectMembers m | _ -> ())
            | InstanceDecl ->
                // an instance member is a top-level function like any other
                for c in n.Children do
                    match c with
                    | GNode m when m.NodeKind = MemberDecl ->
                        (match m.Children |> List.choose (fun x -> match x with GToken t when t.Kind = Ident -> Some t | _ -> None) with
                         | [ nm ] -> dictSet topLevelDefs nm.Offset true
                         | _ -> ())
                    | _ -> ()
            | ModuleDef -> n.Children |> List.iter collectTop
            | ModuleAbbrev -> ()
            | _ -> ()
    root.Children |> List.iter collectTop
    let structNames = vecNew<string> ()
    /// ctor-param-backed fields of a [<Struct>] CLASS-shaped type, by name:
    /// what a zeroed instance has to provide (the record path knows its
    /// fields from the fields table; these are private to the constructor)
    let structCtorFields = dictNew<string, string list> ()

    let useDefs = dictNew<int, Resolve.Definition> ()
    for u in binder.Resolutions do dictSet useDefs u.UseOffset u.Def
    /// definitions ASSIGNED anywhere in this file, by the definition they
    /// resolve to (not by name, which shadowing reuses). A mutable captured by
    /// an object expression has to share a CELL with the enclosing scope
    /// however the write is spelled — the object expression may only READ it
    /// and the `<-` happen after construction, and F# still shows the write
    /// through. Keyed on the definition so an inner `let mutable x` cannot
    /// make an outer `x` a cell.
    let assignedDefs = dictNew<string * int, bool> ()
    (let rec markAssigned (ts : Token list) =
        match ts with
        | a :: b :: rest ->
            (if a.Kind = Ident && b.Kind = Operator && b.Text = "<-" then
                match dictTryFind useDefs a.Offset with
                | Some d -> dictSet assignedDefs (d.Path, d.Offset) true
                | None -> ())
            markAssigned (b :: rest)
        | _ -> ()
     markAssigned (Green.tokens (GNode root)))
    let defsAt = dictNew<int, Resolve.Definition> ()
    for d in binder.Definitions do dictSet defsAt d.Offset d
    /// type NAME -> the declaration's definition, for resolving an
    /// ABBREVIATION used as a constructor (`cval 1`) to the class it names
    let typeDeclDefs = dictNew<string, Resolve.Definition> ()
    for off, nm in dictPairs typeDeclNames do
        match dictTryFind defsAt off with
        | Some d ->
            dictSet typeDeclDefs nm d
            // keyed by declared ARITY too, so a use that writes its type
            // arguments can pick among same-named variants
            (match dictTryFind typeDeclArity off with
             | Some k -> dictSet typeDeclDefs (nm + "`" + string k) d
             | None -> ())
        | None -> ()
    // "TypeName.MemberName" -> the member's definition; a use site picks the
    // entry named by the receiver's inferred type (Infer.MemberSites)
    /// type names declared as ENUMS: their values are integers, and their
    /// cases are keyed by the QUALIFIED name ("Colour.Red")
    let enumTypes = dictNew<string, bool> ()
    let showTypeAt = dictNew<int, string> ()
    for off, tn in showTypes do dictSet showTypeAt off tn
    /// `string x` on a structured value: the type whose `str` renders it
    let strTypeAt = dictNew<int, string> ()
    for off, tn in strTypes do dictSet strTypeAt off tn
    let memberIndex = dictNew<string, Resolve.Definition> ()
    for k, d in dictPairs projectMembers do dictSet memberIndex k d
    /// The `ToString` OVERRIDE of a type, if it declares one. A GENERIC type
    /// is recorded at a use site under its INSTANTIATION (`Box$<int>`), and
    /// the member index is keyed by the declared name — so the lookup missed
    /// for every generic class and `string x` fell through to a Show instance
    /// that does not exist: an unresolved `$class:Show:str:Box$<int>`, which
    /// is a stub, which is a trap when reached
    /// (~/claude/fpp-base-snags.md #46). The concrete case always worked,
    /// which is what made it look like a scale bug.
    let overrideToString (tn : string) : Resolve.Definition option =
        match dictTryFind memberIndex (tn + ".ToString") with
        | Some d -> Some d
        | None ->
            if tn.Contains "$<" then dictTryFind memberIndex (tn.Substring (0, tn.IndexOf "$<") + ".ToString")
            else None
    if System.Environment.GetEnvironmentVariable "FPP_MEMBER_DUMP" = "1" then
        for k, _ in dictPairs projectMembers do
            if k.Contains "ToString" then eprintfn "MEMBER %s" k
    for k, d in binder.Members do dictSet memberIndex k d

    /// The exception a `with` clause is handling, while its body is lowered.
    /// `reraise ()` re-raises THAT — F# gives no other way to name it, so
    /// every clause's pattern is wrapped to bind it whether it asked or not.
    let mutable currentReraise : (VarId * Scheme) option = None

    // while lowering a class body: the receiver, and the class-level
    // bindings that became instance fields
    let mutable currentSelf : (VarId * Scheme) option = None
    let mutable currentClass = ""
    let fieldOfVar = dictNew<string * int, string * string> ()
    /// class-level `let mutable` state: ONE storage, shared by members and by
    /// the class body's inner closures. The instance field holds the CELL,
    /// members read/write through it, and the constructor's closures capture
    /// the same cell — a plain field held a snapshot and the two diverged.
    let cellFields = dictNew<string * int, bool> ()

    /// The name of an interface written in a type position. For a generic
    /// application the head is the interface — the LAST identifier is a type
    /// argument (`IEqualityComparer<int>` is IEqualityComparer, not int).
    let rec ifaceNameOf (tn : GreenNode) : string option =
        let sub = tn.Children |> List.choose (fun c -> match c with GNode m -> Some m | _ -> None)
        // `int[]` is a POSTFIX type whose only child is the ELEMENT: the last
        // identifier names the element, not the type. `o :? int[]` lowered to
        // `o :? int` and answered by the int tag instead of the array header.
        let ownToks = tn.Children |> List.choose (fun c -> match c with GToken t -> Some t | _ -> None)
        if tn.NodeKind = PostfixType && List.length sub = 1
           && not (ownToks |> List.exists (fun t -> t.Kind = Ident)) then Some "array"
        else
        match sub |> List.tryFind (fun m -> m.NodeKind = NamedType || m.NodeKind = AppType) with
        | Some head when tn.NodeKind = AppType -> ifaceNameOf head
        | _ ->
            Green.tokens (GNode tn) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
            |> Option.map (fun t ->
                // an ABBREVIATION in interface position names the interface
                // it stands for: `interface aval<'T> with` and a dispatch on
                // IAdaptiveValue`1 must agree on one vtable slot
                match dictTryFind tyAliases t.Text with
                | Some (_, body) ->
                    (match prune body with TCon (rn, _) -> rn | _ -> t.Text)
                | None -> t.Text)

    /// `C.Foo` where C names a type: a static member, so no receiver.
    /// `C(args).Foo` is NOT static — the call built an instance, and seeing
    /// through it here silently dropped the receiver. Only a pure type
    /// application (`Comparer<int>.Instance`) is looked through.
    let isStaticUse (n : GreenNode) : bool =
        let rec headIdent (h : GreenNode) =
            if h.NodeKind = IdentExpr then
                h.Children |> List.tryPick (fun c -> match c with GToken t when t.Kind = Ident -> Some t | _ -> None)
            // QUALIFIED: `Inner.Box.Make` names its type by the LAST segment
            // of the head, exactly as inference does — the two must agree, or
            // inference binds a static member and emission builds a closure
            elif h.NodeKind = DotExpr then
                Green.tokens (GNode h) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
            elif h.NodeKind = AppExpr
                 && (h.Children
                     |> List.forall (fun c ->
                         match c with
                         | GNode m -> m.NodeKind = IdentExpr || m.NodeKind = TyParams || m.NodeKind = DotExpr
                         | GToken _ -> true)) then
                match h.Children |> List.tryPick (fun c -> match c with GNode m -> Some m | _ -> None) with
                | Some inner -> headIdent inner
                | None -> None
            else None
        match n.Children |> List.tryPick (fun c -> match c with GNode m -> Some m | _ -> None) with
        | Some head ->
            (match headIdent head with
             | Some t ->
                 (match dictTryFind useDefs t.Offset with
                  | Some d -> d.Kind = Resolve.DefType
                  | None ->
                      // ANOTHER FILE's type: the resolver records a use only
                      // for a name its own env can answer, so the head of a
                      // cross-file `T.Member` carries nothing. Inference has
                      // already decided — it filed the OWNER against the
                      // member token — so ask the member instead of the head,
                      // and take the receiver away only for a member the
                      // owner declares STATIC.
                      (match Green.tokens (GNode n) |> List.filter (fun x -> x.Kind = Ident) |> List.tryLast with
                       | Some mt when mt.Offset <> t.Offset ->
                           (match dictTryFind memberSites mt.Offset with
                            | Some owner ->
                                let hash = owner.IndexOf "#"
                                let plain = if hash < 0 then owner else owner.Substring (0, hash)
                                (match dictTryFind fieldsTable (plain + "." + mt.Text) with
                                 | Some fi -> fi.IsStatic && fi.DefKey.IsSome
                                 | None -> false)
                            | None -> false)
                       | _ -> false))
             | None -> false)
        | None -> false

    /// The member a dot-access binds to, if inference typed its receiver.
    let memberAt (t : Token) : (string * Resolve.Definition) option =
        match dictTryFind memberSites t.Offset with
        | Some owner ->
            // "HashMap#2" names the second OVERLOAD of the member on
            // HashMap; the ordinal composes into the index key
            let hash = owner.IndexOf "#"
            let key =
                if hash < 0 then owner + "." + t.Text
                else owner.Substring (0, hash) + "." + t.Text + owner.Substring hash
            let plainOwner = if hash < 0 then owner else owner.Substring (0, hash)
            // Inference's own member table FIRST: it is keyed by the
            // receiver's decorated type (Name`N for a multi-arity name),
            // and it knows WHICH declaration the member belongs to. The
            // resolver's index is keyed by plain spelling, where two types
            // of one name collapse to whichever registered last.
            (match dictTryFind fieldsTable key with
             | Some fi when fi.DefKey.IsSome ->
                 let dp, doff = fi.DefKey.Value
                 Some (plainOwner,
                       { Resolve.Definition.Name = t.Text
                         Kind = Resolve.DefMember
                         Path = dp; Offset = doff; Length = strLen t.Text; Access = 0 })
             | _ ->
                 match dictTryFind memberIndex key with
                 | Some d -> Some (plainOwner, d)
                 | None -> None)
        | None -> None

    let schemeOf (d : Resolve.Definition) : Scheme =
        match dictTryFind schemes (d.Path + ":" + string d.Offset) with
        | Some s -> s
        | None -> mono (TCon ("?", []))

    let note (offset : int) (why : string) : Expr =
        vecAdd notes (offset, why)
        EUnknown why

    let nodesOf (n : GreenNode) = n.Children |> List.choose (fun c -> match c with GNode m -> Some m | _ -> None)
    let tokensOf (n : GreenNode) = n.Children |> List.choose (fun c -> match c with GToken t -> Some t | _ -> None)
    /// The label of a record-literal field. It may be qualified with the
    /// owning type or module (`{ Classes.MPath = p; ... }`), in which case
    /// the label is the LAST identifier before the '=', not the first.
    let recordFieldLabel (f : GreenNode) =
        let mutable found = None
        let mutable stop = false
        for t in tokensOf f do
            if not stop then
                if t.Kind = Operator && t.Text = "=" then stop <- true
                elif t.Kind = Ident then found <- Some t
        found
    let offsetOf (n : GreenNode) =
        match Green.tokens (GNode n) |> List.tryHead with
        | Some t -> t.Offset
        | None -> 0

    let isPatKind (k : NodeKind) =
        k = IdentPat || k = WildcardPat || k = LiteralPat || k = TuplePat || k = StructTuplePat
        || k = ConsPat || k = AppPat || k = ParenPat || k = ListPat || k = ArrayPat || k = AndPat || k = AsPat || k = TypeTestPat || k = RecordPat
        || k = SplicePat
    let isTypeKind (k : NodeKind) =
        k = NamedType || k = VarType || k = AnonType || k = TupleType || k = StructTupleType
        || k = FunType || k = AppType || k = AssocType || k = PostfixType || k = ParenType
        // `%t` in type position is a type node like any other
        || k = SpliceType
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

    /// The SLOT-TABLE spelling of an interface in impl position: the
    /// resolved name plus its `N arity. `IAdaptiveValue<'T>` (and `aval<'T>`
    /// through the alias) must key the same vtable slots as the declaration
    /// IAdaptiveValue`1 — the bare head collided with the NON-generic
    /// interface of the same name and the member vanished from the vtable.
    let ifaceKeyOf (tn : GreenNode) : string option =
        let argCount =
            if tn.NodeKind = AppType then
                let subs = tn.Children |> List.choose (fun c -> match c with GNode m -> Some m | _ -> None)
                (subs |> List.filter (fun m -> isTypeKind m.NodeKind) |> List.length) - 1
            else 0
        ifaceNameOf tn
        |> Option.map (fun nm ->
            // the same rule inference's arityName applies: decorate ONLY
            // when a colliding variant exists at exactly this arity — the
            // first-declared arity keeps the plain name
            if argCount > 0 && not (nm.Contains "`")
               && (dictTryFind tyAliases ("$arity:" + nm + ":" + string argCount)).IsSome
            then nm + "`" + string argCount
            // the WRITTEN spelling of a scalar reaches here too — `:? uint8`
            // would name a class id that does not exist, and the test is
            // silently false. Inference canonicalizes the type; this
            // canonicalizes the name emission tests against.
            else canonTypeName nm)


    /// A BINARY (`0b1011`) or OCTAL (`0o17`) literal, rewritten to decimal
    /// with its type suffix kept. Neither backend understood those bases —
    /// wasm-linear's own parser knew only `0x` and folded them to 0, and the
    /// C emitter passes the source text into C, which has no `0o` at all.
    /// Hex stays as written (both ends read it).
    let normIntLit (raw : string) : string =
        let n = strLen raw
        let radix =
            if n > 1 && charAt raw 0 = '0' then
                let c = charAt raw 1
                if c = 'b' || c = 'B' then 2 elif c = 'o' || c = 'O' then 8 else 0
            else 0
        if radix = 0 then raw
        else
            let mutable acc = 0L
            let mutable i = 2
            let mutable go = true
            while go && i < n do
                let c = charAt raw i
                if c = '_' then i <- i + 1
                else
                    let d = if c >= '0' && c <= '9' then int c - int '0' else -1
                    if d < 0 || d >= radix then go <- false
                    else
                        acc <- acc * int64 radix + int64 d
                        i <- i + 1
            string acc + raw.Substring (i, n - i)

    /// F# arithmetic on a NARROW width WRAPS at that width. Those types ride
    /// an i32 here, so the operation is followed by the same truncation the
    /// conversion does — without it `200uy + 100uy` answered 300.
    let narrowWrap (opText : string) (off : int) (e : Expr) : Expr =
        if not (List.contains opText [ "+"; "-"; "*"; "<<<"; "~~~" ]) then e
        else
            match dictTryFind opTypes off with
            | Some tn when tn = "byte" || tn = "sbyte" || tn = "int16" || tn = "uint16" ->
                EApp (EUnknown (tn + "#"), [ e ])
            | _ -> e

    let litOf (t : Token) : Lit option =
        match t.Kind with
        | IntLit -> Some (LInt (normIntLit t.Text))
        | FloatLit -> Some (LFloat t.Text)
        | StringLit -> Some (LString t.Text)
        | CharLit -> Some (LChar t.Text)
        | Keyword when t.Text = "true" -> Some (LBool true)
        | Keyword when t.Text = "false" -> Some (LBool false)
        | _ -> None

    let varIdOf (d : Resolve.Definition) : VarId =
        { Path = d.Path; Offset = d.Offset; Name = d.Name }

    /// The callee for a member bound at `t`: a member of a generic class is a
    /// generic function, so the instantiation recorded at the use site has to
    /// travel with it for the linker to stamp.
    /// def keys that BELONG to a type's member (a property, a value member):
    /// what tells a resolver-linked qualified read (`Counter.Current`) apart
    /// from a module value — the former was lifted as a function and must be
    /// APPLIED, the latter is a global and must not be.
    let memberDefKeys = dictNew<string * int, bool> ()
    do
        for _, fi in dictPairs fieldsTable do
            match fi.DefKey with
            | Some key -> dictSet memberDefKeys key true
            | None -> ()

    let memberFn (t : Token) (d : Resolve.Definition) : Expr =
        match dictTryFind instSites t.Offset with
        | Some inst when
             not (List.isEmpty inst)
             && (if d.Path = path then (dictTryFind topLevelDefs d.Offset).IsSome else true) ->
            EVarI (varIdOf d, schemeOf d, inst)
        | _ -> EVar (varIdOf d, schemeOf d)

    /// `recv.[i]` on a type that declares `Item`. Inference bound the access
    /// at a synthetic offset off the bracket token — there is no `Item` token
    /// to key on — the way the for-in protocol binds its three members.
    let indexerTok (base_ : int) (name : string) (br : Token) : Token =
        { Kind = Ident; Text = name; Leading = []; Trailing = []; Offset = base_ + br.Offset }

    /// Is this dot-access written on `base`? Then the member it names is the
    /// BASE's own, called directly however virtual it is.
    let isBaseReceiver (n : GreenNode) : bool =
        match n.Children |> List.tryHead with
        | Some (GNode r) when r.NodeKind = IdentExpr ->
            r.Children
            |> List.exists (fun c ->
                match c with
                | GToken t -> t.Kind = Keyword && t.Text = "base"
                | _ -> false)
        | _ -> false

    /// The member `base.M()` means. An `abstract` declaration and the
    /// `default` that implements it are BOTH recorded under the type, the
    /// abstract one first and the implementation as the next overload — so
    /// the plain key names a slot with no body, and the last one names the
    /// code. Reading the plain key is what made `base.Speak()` call an
    /// unbound function.
    let baseMemberAt (t : Token) : (string * Resolve.Definition) option =
        match dictTryFind memberSites t.Offset with
        | None -> None
        | Some owner ->
            let hash = owner.IndexOf "#"
            let plainOwner = if hash < 0 then owner else owner.Substring (0, hash)
            // the overload ordinals are not dense — scan a range and keep
            // the LAST one that exists, which is the implementation
            let mutable best = memberAt t
            let mutable k = 1
            while k < 8 do
                (match dictTryFind memberIndex (plainOwner + "." + t.Text + "#" + string k) with
                 | Some d -> best <- Some (plainOwner, d)
                 | None -> ())
                k <- k + 1
            best

    /// A member call the source has no token for — the enumerator protocol,
    /// an indexer, `use`'s Dispose. Inference parked the access at a
    /// synthetic offset derived from the construct's first token; this reads
    /// what it bound to and builds the call, through the vtable when the
    /// owner is an interface and as a lifted function otherwise.
    /// Explicit constructors declared in ANOTHER file, keyed by the offset of
    /// their `new` keyword. Inference picks a constructor project-wide and
    /// records the winner's offset, but `defsAt` covers only the file being
    /// lowered — so a PRELUDE class' secondary constructor resolved to
    /// nothing here and the call quietly fell back to the primary. That is
    /// why `ResizeArray<int> ([1;2;3])` type-checked, ran, and answered an
    /// EMPTY list: the argument was simply dropped.
    let foreignCtors = dictNew<int, Resolve.Definition> ()
    for k, d in dictPairs projectMembers do
        let i = k.IndexOf ".new@"
        if i >= 0 then dictSet foreignCtors (int (k.Substring (i + 5))) d

    /// The vtable rows an `interface I with ...` block produces: one for I,
    /// and one for every interface I INHERITS. F# requires the inherited
    /// members to be implemented in that same block, but a row is keyed by
    /// interface NAME, so without the extra rows a cast to the base found
    /// none, dispatched through table index 0 and hit $novt — the cast
    /// type-checked and the trap named only the helper.
    ///
    /// The rows share the same lifted functions, so this costs a table slot
    /// rather than a copy. `seen` also stops a cyclic `inherit` from looping.
    let ifaceRowsFor (iname : string) (bound : (string * VarId) list)
                     : (string * (string * VarId) list) list =
        let rows = vecNew<string * (string * VarId) list> ()
        vecAdd rows (iname, bound)
        let mutable seen = [ iname ]
        let mutable pending = [ iname ]
        while not (List.isEmpty pending) do
            let cur = List.head pending
            pending <- List.tail pending
            match dictTryFind ifaceBases cur with
            | Some (_, TCon (b, _)) when not (List.contains b seen) ->
                seen <- b :: seen
                pending <- b :: pending
                (match dictTryFind ifaces b with
                 | Some decl ->
                     let names = decl |> List.map fst
                     let sub = bound |> List.filter (fun (mn, _) -> List.contains mn names)
                     if not (List.isEmpty sub) then vecAdd rows (b, sub)
                 | None -> ())
            | _ -> ()
        vecToList rows

    /// The dispatch name for an interface/abstract method call: the member
    /// name, plus the call's INSTANTIATION when inference recorded one.
    ///
    /// A row's signature is fixed and `self` carries only the CLASS' type
    /// arguments, so a member generic BEYOND them (`FoldWith<'s>`) had no
    /// channel for its own — every such parameter fell back to a witness that
    /// says "uniform" and knows no type. Inference already instantiates the
    /// member scheme at each use (`InstSites`, class parameters first), and
    /// the name is the one part of an `EIfaceCall` that Link substitutes, so
    /// a still-symbolic argument (`#123`) is rewritten at a stamp like any
    /// other. Consumers key their slot by `bareMemberOf`.
    ///
    /// Recorded only when EVERY argument is named: a "" is inference saying it
    /// could not name that type, and a partial list has no positions.
    let ifaceMethodName (t : Token) : string =
        match dictTryFind instSites t.Offset with
        | Some inst when not (List.isEmpty inst) && inst |> List.forall (fun i -> i <> "") ->
            t.Text + "$<" + String.concat "." inst + ">"
        | _ -> t.Text

    let synthCall (base_ : int) (fo : int) (name : string) (recv : Expr) (withUnit : bool) : Expr option =
        let t = { Kind = Ident; Text = name; Leading = []; Trailing = []; Offset = base_ + fo }
        // a TYPECLASS dot-member resolved at the synthetic offset: apply
        // the class target to the receiver (`fixed` rides Pinnable.Pin
        // exactly the way `use` rides Dispose)
        match dictTryFind classUses t.Offset with
        | Some im -> Some (EApp (classRef im, [ recv ]))
        | None ->
        match dictTryFind classPending t.Offset with
        | Some payload -> Some (EApp (EUnknown ("$class:" + payload), [ recv ]))
        | None ->
        match memberAt t with
        | None -> None
        | Some (owner, d) ->
            let args = if withUnit then [ ELit LUnit ] else []
            match dictTryFind ifaces owner with
            | Some ms when ms |> List.exists (fun (m, _) -> m = name) ->
                Some (EIfaceCall (owner, ifaceMethodName t, recv, args))
            | _ -> Some (EApp (memberFn t d, recv :: args))

    /// `dst.[lo..hi]` as an assignment TARGET: the array, the element kind
    /// and the two ends, straight from the syntax.
    let sliceTargetOf (l : GreenNode) : (string * GreenNode * GreenNode * GreenNode) option =
        if l.NodeKind <> DotExpr then None
        else
            match nodesOf l |> List.tryFind (fun m -> m.NodeKind = ListExpr) with
            | None -> None
            | Some ix ->
                match Green.tokens (GNode ix) |> List.tryHead with
                | Some br when (dictTryFind fieldOwners br.Offset) = Some "$slice" ->
                    (match nodesOf ix |> List.filter (fun m -> isExprish m.NodeKind) with
                     | [ rng ] ->
                         (match nodesOf rng |> List.filter (fun m -> isExprish m.NodeKind),
                                nodesOf l |> List.tryHead with
                          | [ lo; hi ], Some arr ->
                              let nm =
                                  match dictTryFind arrKinds br.Offset with
                                  | Some k -> k
                                  | None -> ""
                              Some (nm, arr, lo, hi)
                          | _ -> None)
                     | _ -> None)
                | _ -> None

    /// `a.[lo..hi]` — build an array of the range and copy into it. There is
    /// no slice primitive; a counted loop is what one would be.
    /// `s.[lo..hi]` on a STRING is a substring — the same range sugar, but
    /// the value is a string and not a fresh array.
    let strSliceRead (off : int) (src : Expr) (lo : Expr option) (hi : Expr option) : Expr =
        let ish = mono (TCon ("int", []))
        let anon = mono (TCon ("?", []))
        let srcV = { Path = path; Offset = off + 19500000; Name = "_ssrcs" }
        let loV = { Path = path; Offset = off + 19600000; Name = "_slos" }
        let lo0 = match lo with Some e -> e | None -> ELit (LInt "0")
        let lenV = { Path = path; Offset = off + 19800000; Name = "_slens" }
        let len =
            match hi with
            | Some h -> EPrim ("+", [ EPrim ("-", [ h; EVar (loV, ish) ]); ELit (LInt "1") ])
            // a string's length is the same node an array's is, under the
            // "$str" sentinel kind
            | None -> EPrim ("-", [ EArrayLen ("$str", EVar (srcV, anon)); EVar (loV, ish) ])
        // a reversed range is the EMPTY string, as it is the empty array
        ELet (false, srcV, anon, src,
          ELet (false, loV, ish, lo0,
            ELet (false, lenV, ish, len,
              EApp (EUnknown "$str.Substring#2",
                    [ EVar (srcV, anon); EVar (loV, ish)
                      EIf (EPrim ("<", [ EVar (lenV, ish); ELit (LInt "0") ]),
                           ELit (LInt "0"), EVar (lenV, ish)) ]))))

    /// `a.[lo..hi]`, and the OPEN forms `a.[lo..]`, `a.[..hi]` and `a.[*]`,
    /// whose missing bound is the array's own edge (0 or Length - 1).
    let sliceRead (off : int) (kind : string) (src : Expr) (lo : Expr option) (hi : Expr option) : Expr =
        let ish = mono (TCon ("int", []))
        let anon = mono (TCon ("?", []))
        let loV = { Path = path; Offset = off + 19000000; Name = "_slo" }
        let srcV = { Path = path; Offset = off + 19100000; Name = "_ssrc" }
        let nV = { Path = path; Offset = off + 19200000; Name = "_sn" }
        let dstV = { Path = path; Offset = off + 19300000; Name = "_sdst" }
        let iV = { Path = path; Offset = off + 19400000; Name = "_si" }
        let lo = match lo with Some e -> e | None -> ELit (LInt "0")
        // the upper bound reads the LENGTH of the bound source, so it is
        // evaluated inside the `srcV` binding rather than off the expression
        // a second time
        let hi =
            match hi with
            | Some e -> e
            | None -> EPrim ("-", [ EArrayLen (kind, EVar (srcV, anon)); ELit (LInt "1") ])
        // a REVERSED range is EMPTY, not negative: `a.[3..1]` is `[||]` in F#,
        // and a negative count reached EArrayCreate as a huge unsigned length —
        // an out-of-bounds fault rather than an empty slice.
        let rawN = { Path = path; Offset = off + 19700000; Name = "_srawn" }
        ELet (false, srcV, anon, src,
          ELet (false, loV, ish, lo,
            ELet (false, rawN, ish, EPrim ("+", [ EPrim ("-", [ hi; EVar (loV, ish) ]); ELit (LInt "1") ]),
            ELet (false, nV, ish, EIf (EPrim ("<", [ EVar (rawN, ish); ELit (LInt "0") ]),
                                       ELit (LInt "0"), EVar (rawN, ish)),
              ELet (false, dstV, anon, EArrayCreate (kind, EVar (nV, ish), EIndex (kind, EVar (srcV, anon), EVar (loV, ish))),
                ELet (false, iV, ish, ELit (LInt "0"),
                  ESeq [ EWhile (EPrim ("<", [ EVar (iV, ish); EVar (nV, ish) ]),
                           ESeq [ EIndexSet (kind, EVar (dstV, anon), EVar (iV, ish),
                                             EIndex (kind, EVar (srcV, anon),
                                                     EPrim ("+", [ EVar (loV, ish); EVar (iV, ish) ])))
                                  EAssign (iV, EPrim ("+", [ EVar (iV, ish); ELit (LInt "1") ])) ])
                         EVar (dstV, anon) ]))))))

    /// `dst.[lo..hi] <- src` — the same loop, the other way round.
    let sliceWrite (off : int) (kind : string) (dst : Expr) (lo : Expr) (hi : Expr) (src : Expr) : Expr =
        let ish = mono (TCon ("int", []))
        let anon = mono (TCon ("?", []))
        let dstV = { Path = path; Offset = off + 19500000; Name = "_wdst" }
        let srcV = { Path = path; Offset = off + 19600000; Name = "_wsrc" }
        let loV = { Path = path; Offset = off + 19700000; Name = "_wlo" }
        let nV = { Path = path; Offset = off + 19800000; Name = "_wn" }
        let iV = { Path = path; Offset = off + 19900000; Name = "_wi" }
        ELet (false, dstV, anon, dst,
          ELet (false, srcV, anon, src,
            ELet (false, loV, ish, lo,
              ELet (false, nV, ish, EPrim ("+", [ EPrim ("-", [ hi; EVar (loV, ish) ]); ELit (LInt "1") ]),
                ELet (false, iV, ish, ELit (LInt "0"),
                  EWhile (EPrim ("<", [ EVar (iV, ish); EVar (nV, ish) ]),
                    ESeq [ EIndexSet (kind, EVar (dstV, anon),
                                      EPrim ("+", [ EVar (loV, ish); EVar (iV, ish) ]),
                                      EIndex (kind, EVar (srcV, anon), EVar (iV, ish)))
                           EAssign (iV, EPrim ("+", [ EVar (iV, ish); ELit (LInt "1") ])) ]))))))

    /// `try body finally fin` needs no node of its own: catching everything,
    /// running the finalizer and rethrowing IS the semantics, and the
    /// finalizer on the normal path completes it. It is emitted twice — only
    /// one copy ever runs, and a closure to share it would cost an
    /// allocation per entry for code that is typically one call.
    let tryFinally (uniq : int) (body : Expr) (fin : Expr) : Expr =
        let anon = mono (TCon ("?", []))
        let exSch = mono (TCon ("exn", []))
        let resV = { Path = path; Offset = 93000000 + uniq; Name = "_fin" }
        let exV = { Path = path; Offset = 94000000 + uniq; Name = "_finExn" }
        ELet (false, resV, anon,
              ETry (body,
                    [ PVar (exV, exSch), None,
                      ESeq [ fin; EApp (EUnknown "raise", [ EVar (exV, exSch) ]) ] ]),
              ESeq [ fin; EVar (resV, anon) ])

    /// `a .. b` as a VALUE — the list from a to b. Built DOWNWARDS so the
    /// conses come out in order and nothing has to be reversed; both ends
    /// are bound first, so each is evaluated once.
    /// is this op a range, and at which element? "" = unresolved/int
    let rangeElem (op : string) : string option =
        if op = ".." then Some ""
        elif op.StartsWith "..@" then Some (op.Substring 3)
        else None

    /// element kinds the INLINE i32 count loop is correct for — raw 32-bit
    /// ordinals stepping by literal 1. A float/int64/unsigned range stepped
    /// as an i32 word compares garbage (`for x in 1.0 .. 10.0` HUNG); those
    /// materialize through RangeOps.Seq and cons-walk instead.
    let rangeInline (elem : string) : bool =
        elem = "" || elem = "int" || elem = "char" || elem = "bool"
        || elem = "int16" || elem = "uint16" || elem = "byte" || elem = "sbyte"

    let rangeList (off : int) (lo : Expr) (hi : Expr) : Expr =
        let ish = mono (TCon ("int", []))
        let anonScheme = mono (TCon ("?", []))
        let loV = { Path = path; Offset = off + 16000000; Name = "_rlo" }
        let iV = { Path = path; Offset = off + 17000000; Name = "_ri" }
        let outV = { Path = path; Offset = off + 18000000; Name = "_rout" }
        // STOP AT lo rather than stepping past it: at Int32.MinValue the
        // decrement WRAPS to MaxValue and `i >= lo` stays true forever
        // ([Int32.MinValue .. Int32.MinValue + 2] hung).
        let goV = { Path = path; Offset = off + 18500000; Name = "_rgo" }
        let bsch = mono (TCon ("bool", []))
        ELet (false, loV, ish, lo,
          ELet (false, iV, ish, hi,
            ELet (false, outV, anonScheme, EListLit [],
              ELet (false, goV, bsch, EPrim (">=", [ EVar (iV, ish); EVar (loV, ish) ]),
                ESeq [ EWhile (EVar (goV, bsch),
                         ESeq [ EAssign (outV, EPrim ("::", [ EVar (iV, ish); EVar (outV, anonScheme) ]))
                                EIf (EPrim ("<=", [ EVar (iV, ish); EVar (loV, ish) ]),
                                     EAssign (goV, ELit (LBool false)),
                                     EAssign (iV, EPrim ("-", [ EVar (iV, ish); ELit (LInt "1") ]))) ])
                       EVar (outV, anonScheme) ]))))

    /// A range at its ELEMENT: int stays on the inline builder, anything
    /// else calls the prelude's RangeOps.Seq, stamped per element
    let rangeMaterialize (off : int) (elem : string) (lo : Expr) (hi : Expr) : Expr =
        // ordinal elements step as raw i32 words inline
        if rangeInline elem then rangeList off lo hi
        else
            match dictTryFind memberIndex "RangeOps.Seq" with
            | Some d -> EApp (EVarI (varIdOf d, schemeOf d, [ elem ]), [ ETuple [ lo; hi ] ])
            | None -> rangeList off lo hi

    /// A STEPPED range as a VALUE: `[ lo .. step .. hi ]` materializes
    /// through the prelude's RangeOps.Step — the direction is the step's
    /// sign at run time. Every element kind takes this path: the inline i32
    /// loop is only correct for literal +1 steps.
    let rangeMaterializeStep (elem : string) (lo : Expr) (step : Expr) (hi : Expr) : Expr =
        let inst = if elem = "" then "int" else elem
        match dictTryFind memberIndex "RangeOps.Step" with
        | Some d -> EApp (EVarI (varIdOf d, schemeOf d, [ inst ]), [ ETuple [ lo; step; hi ] ])
        | None -> ELit LUnit

    // ---- patterns ---------------------------------------------------------

    /// The identifier a pattern is NAMED by. A qualified case
    /// (`Classes.Improve inst`) is named by its LAST segment — the leading
    /// spine is a module, and that is also where resolution recorded it.
    let patHeadToken (n : GreenNode) : Token option =
        let idents = tokensOf n |> List.filter (fun t -> t.Kind = Ident)
        if tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = ".") then
            List.tryLast idents
        else List.tryHead idents

    let anonScheme = mono (TCon ("?", []))

    /// Materialise a LIST expression as an array: count, seed Array.create
    /// with the head (no zero value of the element type needed), fill by
    /// walking the conses. Plain Core constructs only — every backend
    /// lowers them. Used by array comprehensions and `[| a .. b |]`.
    let listToArrayInline (off : int) (elemName : string) (lst : Expr) : Expr =
        // A POD element needs its packed layout: the stamped prelude
        // generic builds it (hand-built IR stored anyref into POD arrays on
        // the wasm-GC backend). A REFERENCE element ("$ref"/unknown) is a
        // uniform array on both backends — the hand-built walk is correct
        // there, and "$ref" is no stampable type name anyway.
        match (if elemName <> "" && not (elemName.StartsWith "#") && elemName <> "$ref"
               then dictTryFind memberIndex "ArrayOps.OfList" else None) with
        | Some d -> EApp (EVarI (varIdOf d, schemeOf d, [ elemName ]), [ lst ])
        | None ->
        let anon = anonScheme
        let ish = mono (TCon ("int", []))
        let lstV = { Path = path; Offset = off + 16000000; Name = "_cl" }
        let cntV = { Path = path; Offset = off + 16100000; Name = "_cn" }
        let r1V = { Path = path; Offset = off + 16200000; Name = "_cr1" }
        let h0V = { Path = path; Offset = off + 16300000; Name = "_ch0" }
        let arrV = { Path = path; Offset = off + 16400000; Name = "_car" }
        let r2V = { Path = path; Offset = off + 16500000; Name = "_cr2" }
        let ixV = { Path = path; Offset = off + 16600000; Name = "_cix" }
        let hV = { Path = path; Offset = off + 16700000; Name = "_chd" }
        let tV = { Path = path; Offset = off + 16800000; Name = "_ctl" }
        let notNull (e : Expr) =
            EIf (EApp (EUnknown "isNull", [ e ]), ELit (LBool false), ELit (LBool true))
        let countLoop =
            EWhile (notNull (EVar (r1V, anon)),
              EMatch (EVar (r1V, anon),
                [ PCons (PWild, PVar (tV, anon)), None,
                    ESeq [ EAssign (cntV, EPrim ("+", [ EVar (cntV, ish); ELit (LInt "1") ]))
                           EAssign (r1V, EVar (tV, anon)) ]
                  PWild, None, ELit LUnit ]))
        let fillLoop =
            EWhile (notNull (EVar (r2V, anon)),
              EMatch (EVar (r2V, anon),
                [ PCons (PVar (hV, anon), PVar (tV, anon)), None,
                    ESeq [ EIndexSet (elemName, EVar (arrV, anon), EVar (ixV, ish), EVar (hV, anon))
                           EAssign (ixV, EPrim ("+", [ EVar (ixV, ish); ELit (LInt "1") ]))
                           EAssign (r2V, EVar (tV, anon)) ]
                  PWild, None, ELit LUnit ]))
        let build =
            EMatch (EVar (lstV, anon),
              [ PCons (PVar (h0V, anon), PWild), None,
                  ELet (false, arrV, anon, EArrayCreate (elemName, EVar (cntV, ish), EVar (h0V, anon)),
                    ELet (false, r2V, anon, EVar (lstV, anon),
                      ELet (false, ixV, ish, ELit (LInt "0"),
                        ESeq [ fillLoop; EVar (arrV, anon) ])))
                PWild, None, EArray (elemName, []) ])
        ELet (false, lstV, anon, lst,
          ELet (false, cntV, ish, ELit (LInt "0"),
            ELet (false, r1V, anon, EVar (lstV, anon),
              ESeq [ countLoop; build ])))

    /// Every alternative of an or-pattern binds the SAME variables (F#
    /// requires the same names in each), but each writes its own binder, so
    /// each got its own VarId — and the body, which resolves to the FIRST,
    /// then read a local that the matching alternative never wrote. Aliasing
    /// the later alternatives onto the first's identities by NAME is what
    /// makes `| A n | B n -> n` bind one `n`. By name, not position: in
    /// `| TVar v, other | other, TVar v ->` the binders swap sides.
    let alignOrBinders (alts : Pat list) : Pat list =
        let rec binders (p : Pat) : (string * (VarId * Scheme)) list =
            match p with
            | PVar (v, sch) -> [ v.Name, (v, sch) ]
            | PArrLit (_, ps) -> List.collect binders ps
            | PAnd (a, b) -> binders a @ binders b
            | PAs (inner, v, sch) -> (v.Name, (v, sch)) :: binders inner
            | PCtor (_, _, ps) | PTuple ps | PListLit ps | POr ps -> List.collect binders ps
            | PCons (h, t) -> binders h @ binders t
            | PWild | PLit _ | PTypeTest _ -> []
        match alts with
        | [] | [ _ ] -> alts
        | _ ->
            // canonical identity comes from the LAST alternative: the
            // resolver walks the alternatives in order and each shadows the
            // previous, so that is the one the body's uses resolve to
            let canon = dictNew<string, VarId * Scheme> ()
            for name, b in binders (List.last alts) do
                if (dictTryFind canon name).IsNone then dictSet canon name b
            let rec rename (p : Pat) : Pat =
                match p with
                | PVar (v, sch) ->
                    (match dictTryFind canon v.Name with
                     | Some (cv, csch) -> PVar (cv, csch)
                     | None -> PVar (v, sch))
                | PAs (inner, v, sch) ->
                    (match dictTryFind canon v.Name with
                     | Some (cv, csch) -> PAs (rename inner, cv, csch)
                     | None -> PAs (rename inner, v, sch))
                | PCtor (n, sch, ps) -> PCtor (n, sch, List.map rename ps)
                | PTuple ps -> PTuple (List.map rename ps)
                | PListLit ps -> PListLit (List.map rename ps)
                | POr ps -> POr (List.map rename ps)
                | PCons (h, t) -> PCons (rename h, rename t)
                | other -> other
            List.map rename alts

    // Record patterns lower by BINDING the record whole and reading the
    // matched fields out around the clause: lowerPat replaces the node with
    // a fresh binder and stashes (binder, owner, fields) here; the clause /
    // destructure builders drain the stash — refutable field sub-patterns
    // fold into the GUARD (so a mismatch falls to the next clause), binders
    // re-match in the BODY. Nesting works because an inner record pattern's
    // binder sits inside the outer one's field sub-pattern.
    let pendingRecPats = vecNew<VarId * string * (string * Pat) list> ()
    let anonPatScheme = mono (TCon ("?", []))
    let drainRecPats () : (VarId * string * (string * Pat) list) list =
        let obs = vecToList pendingRecPats
        vecClear pendingRecPats
        obs
    let rec irrefutablePat (p : Pat) : bool =
        match p with
        | PVar (_, _) | PWild -> true
        | PAs (inner, _, _) -> irrefutablePat inner
        | PTuple ps -> ps |> List.forall irrefutablePat
        | _ -> false
    /// OUTERMOST FIRST. lowerPat stashes an inner record pattern BEFORE the
    /// outer one that contains it (it lowers the field sub-patterns on the way
    /// down), and folding in that order put the inner field read OUTSIDE the
    /// binder it reads from — `{ Inner = { Age = a } }` bound `a` to 0.
    let outerFirst (obs : (VarId * string * (string * Pat) list) list) = List.rev obs
    let wrapRecPatBody (obs0 : (VarId * string * (string * Pat) list) list) (body : Expr) : Expr =
        let obs = outerFirst obs0
        List.foldBack
            (fun (tmp, owner, fps) acc ->
                List.foldBack
                    (fun (fn, sub) acc2 ->
                        if (match sub with PWild -> true | _ -> false) then acc2
                        else EMatch (EField (EVar (tmp, anonPatScheme), fn, owner), [ sub, None, acc2 ]))
                    fps acc)
            obs body
    let wrapRecPatGuard (obs0 : (VarId * string * (string * Pat) list) list) (guard : Expr option) : Expr option =
        let obs = outerFirst obs0
        let refutable =
            obs |> List.exists (fun (_, _, fps) -> fps |> List.exists (fun (_, sub) -> not (irrefutablePat sub)))
        if not refutable && guard.IsNone then None
        else
            let g0 = match guard with Some g -> g | None -> ELit (LBool true)
            // refutable fields TEST (false falls to the next clause);
            // irrefutable ones still BIND — the guard may read the binders
            Some
                (List.foldBack
                    (fun (tmp, owner, fps) acc ->
                        List.foldBack
                            (fun (fn, sub) acc2 ->
                                match sub with
                                | PWild -> acc2
                                | _ when irrefutablePat sub ->
                                    EMatch (EField (EVar (tmp, anonPatScheme), fn, owner), [ sub, None, acc2 ])
                                | _ ->
                                    EMatch (EField (EVar (tmp, anonPatScheme), fn, owner),
                                            [ sub, None, acc2
                                              PWild, None, ELit (LBool false) ]))
                            fps acc)
                    obs g0)

    let rec lowerPat (n : GreenNode) : Pat =
        match n.NodeKind with
        | WildcardPat -> PWild
        | LiteralPat ->
            // `| -1 ->` is TWO tokens, the minus and the digits. Reading only
            // the last one dropped the sign, so the arm matched +1 — silently,
            // and the negative case fell through to the wildcard.
            let negated =
                match tokensOf n with
                | [ m; d ] when m.Kind = Operator && m.Text = "-" ->
                    (match litOf d with
                     | Some (LInt v) -> Some (LInt ("-" + v))
                     | Some (LFloat v) -> Some (LFloat ("-" + v))
                     | _ -> None)
                | _ -> None
            (match (match negated with Some l -> Some l | None -> tokensOf n |> List.tryLast |> Option.bind litOf) with
             | Some l -> PLit l
             | None ->
                 // `null` is a keyword, not a literal token, so litOf misses
                 // it — falling to PWild made the null arm match EVERYTHING
                 match tokensOf n |> List.tryLast with
                 | Some t when t.Text = "null" -> PLit LNull
                 | _ -> PWild)
        | IdentPat ->
            (match patHeadToken n with
             | Some t ->
                 (match dictTryFind defsAt t.Offset with
                  | Some d -> PVar (varIdOf d, schemeOf d)
                  | None ->
                      // constructor reference
                      (match dictTryFind useDefs t.Offset with
                       | Some d -> PCtor (d.Name, schemeOf d, [])
                       | None -> PWild))
             | None -> PWild)
        | AppPat ->
            (match nodesOf n with
             | head :: args ->
                 let ctorName, ctorSch =
                     match patHeadToken head |> Option.bind (fun t -> dictTryFind useDefs t.Offset) with
                     | Some d -> d.Name, schemeOf d
                     | None -> "?", mono (TCon ("?", []))
                 let subs = args |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map lowerPat
                 // an EXISTENTIAL case: bind the packed member slots too,
                 // by the deterministic names the branch's dispatch reads
                 let subs2 =
                     match patHeadToken head with
                     | Some ht when (dictTryFind existMatch ht.Offset).IsSome ->
                         (match dictTryFind existCases ctorName with
                          | Some nm ->
                              subs @ (List.init nm (fun i ->
                                  PVar (existSlotVar ht.Offset i, mono (TCon ("?", [])))))
                          | None -> subs)
                     | _ -> subs
                 PCtor (ctorName, ctorSch, subs2)
             | [] -> PWild)
        | TypeTestPat ->
            // Use inference's resolved target, including module-collision
            // identities. Generic targets retain their symbolic name for stamping.
            let tyNode = nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind)
            let recorded =
                tyNode
                |> Option.bind (fun m -> Green.tokens (GNode m) |> List.tryHead)
                |> Option.bind (fun t -> dictTryFind fieldOwners t.Offset)
            // THE RECORDED OWNER IS CONSULTED FOR WHAT IT ADDS, and nothing
            // else. It carries two things the written name cannot: a GENERIC
            // parameter's symbolic name (`#42`, which stamping substitutes) and
            // a MODULE-COLLISION identity (`Event@2`, where two modules declare
            // the same spelling). Taking it for EVERY target instead threw away
            // what the written name knows — `ifaceKeyOf`'s interface key, and
            // the canonical spelling of a scalar alias. Two things broke:
            // `box 3uy :? uint8` asked about a type the boxed-scalar tables
            // call `byte`, so the test was false and `:?>` handed back the BOX
            // POINTER; and every interface type test in the adaptive port lost
            // its key, which traps at run time rather than failing to compile.
            (match recorded, tyNode |> Option.bind ifaceKeyOf with
             | Some o, _ when o.StartsWith "#" || o.Contains "@" -> PTypeTest o
             | _, Some tn -> PTypeTest tn
             | Some o, _ -> PTypeTest o
             | _ -> PWild)
        | TuplePat -> PTuple (nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map lowerPat)
        | ConsPat ->
            (match nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) with
             | [ h; t ] -> PCons (lowerPat h, lowerPat t)
             | _ -> PWild)
        | ListPat -> PListLit (nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map lowerPat)
        | ArrayPat ->
            // the element kind inference recorded at the opening bracket: the
            // backend reads a slot by its WIDTH, so a packed float array and a
            // reference array are not the same walk
            let k =
                match tokensOf n |> List.tryHead |> Option.bind (fun t -> dictTryFind arrKinds t.Offset) with
                | Some v -> v
                | None -> ""
            PArrLit (k, nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map lowerPat)
        | RecordPat ->
            let owner =
                match Green.tokens (GNode n) |> List.tryHead |> Option.bind (fun t -> dictTryFind fieldOwners t.Offset) with
                | Some o -> o
                | None -> "?"
            let kids = nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind)
            let rec pairs (ks : GreenNode list) : (GreenNode * GreenNode) list =
                match ks with
                | nm :: sub :: rest -> (nm, sub) :: pairs rest
                | _ -> []
            let fps =
                pairs kids
                |> List.choose (fun (nm, sub) ->
                    match tokensOf nm |> List.tryHead with
                    | Some t -> Some (t.Text, lowerPat sub)
                    | None -> None)
            let tmp = { Path = path; Offset = 160000000 + offsetOf n; Name = "_rp" }
            vecAdd pendingRecPats (tmp, owner, fps)
            PVar (tmp, anonPatScheme)
        | ParenPat ->
            let hasBar = tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = "|")
            (match nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) with
             | [] -> PLit LUnit
             | [ one ] -> lowerPat one
             | many when hasBar -> POr (alignOrBinders (List.map lowerPat many))
             | many -> PTuple (List.map lowerPat many))
        | AndPat ->
            (match nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) with
             | [ a; b ] -> PAnd (lowerPat a, lowerPat b)
             | [ one ] -> lowerPat one
             | _ -> PWild)
        | AsPat ->
            (match nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind) with
             | [ inner; namePat ] ->
                 (match tokensOf namePat |> List.tryFind (fun t -> t.Kind = Ident) |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
                  | Some d -> PAs (lowerPat inner, varIdOf d, schemeOf d)
                  | None -> lowerPat inner)
             | [ inner ] -> lowerPat inner
             | _ -> PWild)
        | _ -> PWild

    // ---- expressions ------------------------------------------------------

    let paramBinds (pats : GreenNode list) : (VarId * Scheme) list * Pat list =
        // simple variable params become ELam binders; anything structured
        // becomes a synthetic match (v1: keep simple — represent structured
        // params as PVar-less lam over a fresh name is overkill; instead we
        // keep the pattern and let emission handle simple cases)
        let isStructParam (p : GreenNode) =
            p.NodeKind = StructTuplePat
            // a RECORD parameter (`let ageOf { Age = a } = a`) lowers to a
            // plain binder plus stashed field reads, so read as a SIMPLE
            // parameter it bound the record and dropped every field read —
            // the body then used an unbound name and trapped
            || p.NodeKind = RecordPat
            || (p.NodeKind = ParenPat
                && (match nodesOf p |> List.filter (fun m -> isPatKind m.NodeKind) with
                    | [ one ] -> one.NodeKind = StructTuplePat || one.NodeKind = RecordPat
                    | _ -> false))
        let binds =
            pats
            |> List.map (fun p ->
                // a STRUCT pattern lowers to PWild (lowerPat has no struct
                // form), which the wildcard arm would swallow as an ignored
                // parameter — report it structured so the caller
                // destructures it instead
                if isStructParam p then None, PWild else
                match lowerPat p with
                | PVar (v, s) -> Some (v, s), PVar (v, s)
                | PLit LUnit -> Some ({ Path = path; Offset = offsetOf p; Name = "_unit" }, mono tUnit), PLit LUnit
                // `_` is a simple parameter with no name, not a structured
                // one: falling to the tupled path collapsed `let f _ o n`
                // into a one-tuple lambda while every call stayed curried
                | PWild -> Some ({ Path = synPath; Offset = offsetOf p + 640000; Name = "_ignored" }, mono (TCon ("?", []))), PWild
                | other -> None, other)
        if binds |> List.forall (fun (b, _) -> b.IsSome) then
            binds |> List.map (fun (b, _) -> b.Value), []
        else
            [], binds |> List.map snd

    /// Curried parameter lowering: every parameter keeps its own binder, and a
    /// structured one destructures a synthetic argument inside the body. Unlike
    /// `paramBinds` this never collapses `fun i (a, b) -> ..` into a single
    /// tupled argument, so the arity survives into the core term.
    let paramBindsCurried (pats : GreenNode list) (body : Expr) : (VarId * Scheme) list * Expr =
        let mutable bodyW = body
        let binds =
            pats
            |> List.map (fun p ->
                match lowerPat p with
                | PVar (v, s) -> v, s
                | PLit LUnit -> { Path = path; Offset = offsetOf p; Name = "_unit" }, mono tUnit
                | other ->
                    let arg = { Path = synPath; Offset = offsetOf p + 660000; Name = "_arg" }
                    let sch = mono (TCon ("?", []))
                    bodyW <- EMatch (EVar (arg, sch), [ other, None, bodyW ])
                    arg, sch)
        // a record pattern among the parameters stashed its field reads
        binds, wrapRecPatBody (drainRecPats ()) bodyW

    /// Does this pattern destructure a struct-tuple payload, at the top or
    /// inside a tuple of cases?
    let rec hasStructPayload (p : GreenNode) : bool =
        (structPayloadOf p).IsSome
        || (p.NodeKind = TuplePat
            && (nodesOf p |> List.filter (fun m -> isPatKind m.NodeKind) |> List.exists hasStructPayload))
    /// One slot per element of a `struct(...)` pattern, in source order:
    /// `Some binder` for a named element, `None` for a wildcard or literal.
    /// The POSITION is what names the field, so a dropped element still
    /// takes its slot.
    /// `Case (a, b)` whose payload inference marked as a STRUCT tuple —
    /// a plain comma pattern that takes apart a struct, which is what F#
    /// allows inside a union case and nowhere else.
    and structPayloadOf (p : GreenNode) : GreenNode option =
        if p.NodeKind <> AppPat then None
        else
            match nodesOf p |> List.filter (fun m -> isPatKind m.NodeKind) with
            | _ :: rest ->
                rest
                |> List.tryPick (fun a ->
                    // an EXPLICIT `struct(a, b)` payload says so itself; a
                    // plain paren/tuple one is a struct only if inference
                    // marked it from the scrutinee
                    if a.NodeKind = StructTuplePat then Some a
                    elif a.NodeKind <> ParenPat && a.NodeKind <> TuplePat then None
                    else
                        // `Case (struct (x, y))` wraps the struct pattern in
                        // the application's parens — look through one level
                        match nodesOf a |> List.filter (fun m -> isPatKind m.NodeKind) with
                        | [ inner ] when inner.NodeKind = StructTuplePat -> Some inner
                        | _ ->
                        match dictTryFind fieldOwners (offsetOf a) with
                        | Some o when o.StartsWith "StructTuple" -> Some a
                        | _ -> None)
            | [] -> None


    /// Top-level elements of a struct-tuple pattern. Parens peel; a NESTED
    /// tuple stays ONE element — `ValueSome((_,old), rest)` has two slots,
    /// and flattening it read `rest` out of Item3 of a two-field struct.
    let structElems (p : GreenNode) : GreenNode list =
        let rec top (m : GreenNode) : GreenNode list =
            match nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind) with
            | [ one ] when one.NodeKind = ParenPat || one.NodeKind = TuplePat -> top one
            | [] -> [ m ]
            | kids -> kids
        top p

    let structSlots (p : GreenNode) : (VarId * Scheme) option list =
        let rec unwrap (m : GreenNode) =
            if m.NodeKind = ParenPat || m.NodeKind = TuplePat then
                nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind) |> List.collect unwrap
            else [ m ]
        nodesOf p
        |> List.filter (fun m -> isPatKind m.NodeKind)
        |> List.collect unwrap
        |> List.map (fun m ->
            Green.tokens (GNode m)
            |> List.filter (fun t -> t.Kind = Ident)
            |> List.tryHead
            |> Option.bind (fun t -> dictTryFind defsAt t.Offset)
            |> Option.map (fun d -> varIdOf d, schemeOf d))

    /// Inference marks the expressions it WIDENED from a raw scalar to `obj`
    /// — a collection item, a record field value. The value keeps its own
    /// scalar type, so the box has to be inserted here, at the expression
    /// itself; the argument and annotation positions carry enough type
    /// information for the backend to decide on its own.
    let rec lowerExpr (g : Green) : Expr =
        let inner = lowerExprRaw g
        match g with
        | GNode n when (dictTryFind fieldOwners (offsetOf n)) = Some "$boxobj" -> EPrim ("$box", [ inner ])
        | _ -> inner

    and lowerExprRaw (g : Green) : Expr =
        match g with
        | GToken t ->
            (match litOf t with
             | Some l -> ELit l
             | None -> EUnknown t.Text)
        | GNode n ->
            match n.NodeKind with
            | LiteralExpr ->
                (match tokensOf n |> List.tryHead |> Option.bind litOf with
                 | Some l -> ELit l
                 | None ->
                     match tokensOf n |> List.tryHead with
                     | Some t when t.Text = "null" -> ELit LNull
                     | _ -> note (offsetOf n) "literal")
            // a byref READ: a VIEW aliases the original location, a plain
            // cell holds the value — dispatch inline on which arrived
            | IdentExpr when
                    (match tokensOf n |> List.tryHead with
                     | Some t -> (dictTryFind fieldOwners t.Offset) = Some "$deref"
                     | None -> false) ->
                (match tokensOf n |> List.tryHead |> Option.bind (fun t -> dictTryFind useDefs t.Offset) with
                 | Some d ->
                     let pv = EVar (varIdOf d, schemeOf d)
                     EIf (ETypeTest ("ByRefView", pv),
                          EApp (EField (pv, "Get", "ByRefView"), [ ELit LUnit ]),
                          EField (pv, "Value", "ByRefCell"))
                 | None -> note (offsetOf n) "byref read")
            | IdentExpr when
                    tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "base") ->
                // `base` IS the receiver — one object, not two. What the
                // keyword changes is which type the member was looked up on,
                // and inference recorded that at the member's own token: the
                // call that comes out names the BASE's implementation
                // directly, which is what makes it non-virtual.
                (match currentSelf with
                 | Some (sv, ssch) -> EVar (sv, ssch)
                 | None -> note (offsetOf n) "base outside a member")
            // a bare OVERLOADED static of an auto-opened type: inference
            // selected the overload like `Type.Member` and filed it at this
            // token — the resolver's by-name binding is only one of them
            | IdentExpr when
                    (match tokensOf n with
                     | [ t ] when t.Kind = Ident ->
                         (match memberAt t, dictTryFind useDefs t.Offset with
                          | Some (_, md), Some ud -> ud.Kind = Resolve.DefMember && (md.Path, md.Offset) <> (ud.Path, ud.Offset)
                          | _ -> false)
                     | _ -> false) ->
                let t = List.head (tokensOf n)
                let _, md = (memberAt t).Value
                EVar (varIdOf md, schemeOf md)
            | IdentExpr ->
                (match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
                 | Some t ->
                     (match dictTryFind classUses t.Offset with
                      // a class member (`Zero`) is a name for whatever the
                      // selected instance provides
                      | Some im ->
                          let r = classRef im
                          if im.MTakesUnit then EApp (r, [ ELit LUnit ]) else r
                      | None ->
                     match dictTryFind dictUses t.Offset with
                      // EXISTENTIAL dispatch: the member was packed into a
                      // hidden payload slot the enclosing match bound
                      | Some (po, mi) ->
                          EVar (existSlotVar po mi, mono (TCon ("?", [])))
                      | None ->
                     match dictTryFind classPending t.Offset with
                      // not resolved yet: the operand type is a variable of
                      // the enclosing binding, which stamping will fix
                      | Some payload -> EUnknown ("$class:" + payload)
                      | None ->
                     match dictTryFind useDefs t.Offset with
                      | Some d when d.Kind = Resolve.DefCase -> ECtor (d.Name, schemeOf d, [])
                      | Some d when currentSelf.IsSome
                                    && (dictTryFind fieldOfVar (d.Path, d.Offset) |> Option.map fst) = Some currentClass ->
                          // a class-level binding (or an object expression's
                          // capture) read from inside a member: it lives on
                          // the instance, not in a local
                          let sv, ssch = currentSelf.Value
                          let fld = EField (EVar (sv, ssch), snd (dictTryFind fieldOfVar (d.Path, d.Offset)).Value, currentClass)
                          if (dictTryFind cellFields (d.Path, d.Offset)).IsSome then
                              EApp (EUnknown "$cellget", [ fld ])
                          else fld
                      | Some d ->
                          // an ABBREVIATION in expression position IS the
                          // constructor of the type it names: `cval 1`
                          // constructs a ChangeableValue. Only when the
                          // binding IS the type: a VALUE that shares the
                          // alias' name (the `aval` builder beside the
                          // `aval<'T>` abbreviation) is itself the use.
                          let d =
                              if d.Kind <> Resolve.DefType then d else
                              match dictTryFind tyAliases d.Name with
                              | Some (_, body) ->
                                  (match prune body with
                                   | TCon (target, _) ->
                                       (match dictTryFind typeDeclDefs target with
                                        | Some td -> td
                                        | None -> d)
                                   | _ -> d)
                              | None -> d
                          (match dictTryFind instSites t.Offset with
                           | Some inst when
                                not (List.isEmpty inst)
                                // another file's top-level binding is just as
                                // stampable — Link sees the whole program, so
                                // the demand is meaningful across files
                                && (if d.Path = path then (dictTryFind topLevelDefs d.Offset).IsSome else true) ->
                               EVarI (varIdOf d, schemeOf d, inst)
                           | _ -> EVar (varIdOf d, schemeOf d))
                      | None ->
                          // A BUILTIN CONVERSION USED AS A VALUE. `string`
                          // and friends are emitted at their APPLICATION, so
                          // `List.map string xs` left the bare name for the
                          // backend to stub — and the stub trapped when
                          // reached, with the program otherwise green. Eta-
                          // expand it against the source kind inference
                          // recorded, which is the same lowering the applied
                          // form gets.
                          // `reraise ()` re-raises what the enclosing `with`
                          // clause caught. Outside a handler it is an error
                          // in F# too; here it stays the unknown it was.
                          if t.Text = "reraise" && currentReraise.IsSome then
                              let rrv, rrs = currentReraise.Value
                              let u = { Path = path; Offset = t.Offset + 29000000; Name = "_rru" }
                              let anon = mono (TCon ("?", []))
                              ELam ([ u, anon ], EApp (EUnknown "raise", [ EVar (rrv, rrs) ]))
                          elif t.Text = "isNull" then
                              // the same story as the conversions below: it
                              // is emitted at its APPLICATION, so a BARE
                              // `isNull` (`List.filter isNull`) reached the
                              // backend as an unknown and trapped, green
                              // build and --strict silent alike
                              let v = { Path = path; Offset = t.Offset + 28000000; Name = "_isnull" }
                              let anon = mono (TCon ("?", []))
                              ELam ([ v, anon ], EApp (EUnknown "isNull", [ EVar (v, anon) ]))
                          else
                          // the ALIAS SPELLINGS are the same conversions:
                          // `double` is `float`, `int32` is `int`, `uint8` is
                          // `byte`. Canonicalize the name rather than growing
                          // the list — the list exists in four copies, and a
                          // name added to three of them is a conversion that
                          // types and then reaches the backend as an unknown.
                          let cname = canonTypeName t.Text
                          let isConv =
                              List.contains cname
                                  [ "int"; "int64"; "uint32"; "uint64"; "int16"; "uint16"
                                    "float"; "float32"; "float16"; "string"; "char"; "byte"
                                    "sbyte"; "nativeint" ]
                          (match (if isConv then dictTryFind opKinds t.Offset else None) with
                           | Some k ->
                               let v = { Path = path; Offset = t.Offset + 27000000; Name = "_conv" }
                               let anon = mono (TCon ("?", []))
                               let arg = EVar (v, anon)
                               let viaPrelude (nm : string) =
                                   match dictTryFind memberIndex nm with
                                   | Some pd -> Some (EApp (EVar (varIdOf pd, schemeOf pd), [ arg ]))
                                   | None -> None
                               let routed =
                                   if cname = "string" && k = "s" then viaPrelude "FloatFmt.ToStrS"
                                   elif cname = "float32" && k = "t" then viaPrelude "FloatFmt.OfStrS"
                                   elif cname = "string" && (k = "f" || k = "d") then viaPrelude "FloatFmt.ToStr"
                                   elif cname = "float" && k = "t" then viaPrelude "FloatFmt.OfStr"
                                   else None
                               let body =
                                   match routed with
                                   | Some e -> e
                                   | None -> EApp (EUnknown (cname + "#" + k), [ arg ])
                               ELam ([ v, anon ], body)
                           | None -> EUnknown t.Text))
                 | None -> note (offsetOf n) "type-variable expression")
            // a numeric conversion carries the source kind inference found
            // The TUPLE VIEW of a trailing out parameter: `d.TryGetValue k`
            // where the declaration is `TryGetValue(k, value : byref<_>)`.
            // Inference chose the view; here the cell is made, passed, and
            // read back beside the result.
            | AppExpr when
                    (match nodesOf n |> List.tryHead with
                     | Some h when h.NodeKind = DotExpr ->
                         (match Green.tokens (GNode h) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                          | Some mt ->
                              (match dictTryFind fieldOwners mt.Offset with
                               | Some o -> o.StartsWith "$out:"
                               | None -> false)
                          | None -> false)
                     | _ -> false) ->
                let head = (nodesOf n |> List.tryHead).Value
                let outTy =
                    match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
                          |> Option.bind (fun mt -> dictTryFind fieldOwners mt.Offset) with
                    | Some o -> o.Substring 5
                    | None -> "?"
                let zeroFor (tn : string) : Expr =
                    match tn with
                    | "int" | "int16" | "uint16" | "byte" | "sbyte" | "char" | "bool" | "uint32" | "nativeint" -> ELit (LInt "0")
                    | "int64" | "uint64" -> ELit (LInt "0L")
                    | "float" | "float32" | "float16" -> ELit (LFloat "0.0")
                    | _ -> ELit LNull
                let anon = mono (TCon ("?", []))
                let cell = { Path = path; Offset = offsetOf n + 4500000; Name = "_out" }
                let res = { Path = path; Offset = offsetOf n + 4600000; Name = "_outRes" }
                // the arguments as WRITTEN, with the cell appended
                let written =
                    nodesOf n
                    |> List.filter (fun m -> isExprish m.NodeKind && not (System.Object.ReferenceEquals (m, head)))
                    |> List.collect (fun a ->
                        if a.NodeKind = ParenExpr then
                            match nodesOf a |> List.filter (fun m -> isExprish m.NodeKind) with
                            | [ t ] when t.NodeKind = TupleExpr ->
                                nodesOf t |> List.filter (fun m -> isExprish m.NodeKind)
                            | ms -> ms
                        else [ a ])
                    |> List.map (fun a -> lowerExpr (GNode a))
                let callArg =
                    match written with
                    | [] -> EVar (cell, anon)
                    | many -> ETuple (many @ [ EVar (cell, anon) ])
                ELet (false, cell, anon, ERecord ("ByRefCell", [ "Value", zeroFor outTy ]),
                      ELet (false, res, anon, EApp (lowerExpr (GNode head), [ callArg ]),
                            ETuple [ EVar (res, anon)
                                     EField (EVar (cell, anon), "Value", "ByRefCell") ]))
            // `new T(Prop = v, ...)` — an object INITIALIZER: build it, then
            // write each named field into what was built
            | AppExpr when
                    (match Green.tokens (GNode n) |> List.tryHead with
                     | Some t ->
                         (match dictTryFind fieldOwners t.Offset with
                          | Some o -> o.StartsWith "$init:"
                          | None -> false)
                     | None -> false) ->
                let tn =
                    match Green.tokens (GNode n) |> List.tryHead |> Option.bind (fun t -> dictTryFind fieldOwners t.Offset) with
                    | Some o -> o.Substring 6
                    | None -> "?"
                let sch = mono (TCon (tn, []))
                let tmp = { Path = path; Offset = offsetOf n + 4300000; Name = "_init" }
                let pairs =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind = ParenExpr)
                    |> List.collect (fun pe ->
                        match nodesOf pe |> List.filter (fun m -> isExprish m.NodeKind) with
                        | [ t ] when t.NodeKind = TupleExpr ->
                            nodesOf t |> List.filter (fun m -> isExprish m.NodeKind)
                        | ms -> ms)
                    |> List.choose (fun m ->
                        match nodesOf m, tokensOf m with
                        | [ l; r ], [ op ] when op.Text = "=" ->
                            (match tokensOf l |> List.tryHead with
                             | Some nt -> Some (nt.Text, lowerExpr (GNode r))
                             | None -> None)
                        | _ -> None)
                // THE POSITIONAL PREFIX IS THE CONSTRUCTOR CALL. `R(5, Extra =
                // 9)` constructs with 5 and then sets Extra; passing unit
                // regardless built the wrong object (and for a constructor that
                // takes arguments, one that cannot be built at all).
                let ctorArgs =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind = ParenExpr)
                    |> List.collect (fun pe ->
                        match nodesOf pe |> List.filter (fun m -> isExprish m.NodeKind) with
                        | [ t ] when t.NodeKind = TupleExpr ->
                            nodesOf t |> List.filter (fun m -> isExprish m.NodeKind)
                        | ms -> ms)
                    |> List.filter (fun m ->
                        // not a `name = value` label — those are the assignments
                        not (m.NodeKind = BinaryExpr
                             && (match nodesOf m, tokensOf m with
                                 | [ _; _ ], [ op ] -> op.Text = "="
                                 | _ -> false)))
                    |> List.map (fun m -> lowerExpr (GNode m))
                // a class is built by CALLING its constructor, the way `E()`
                // is — `ECtor` builds a union case, which this is not
                let built =
                    match Green.tokens (GNode n) |> List.tryHead |> Option.bind (fun t -> dictTryFind useDefs t.Offset) with
                    | Some d ->
                        EApp (EVar (varIdOf d, schemeOf d),
                              [ (match ctorArgs with
                                 | [] -> ELit LUnit
                                 | [ one ] -> one
                                 | many -> ETuple many) ])
                    | None -> ECtor (tn, sch, [])
                // A SETTABLE PROPERTY IS NOT A FIELD. `T(Prop = v)` assigns
                // through the SETTER, exactly as `t.Prop <- v` does — and that
                // is the whole point of the form, since the initializer syntax
                // exists for properties. Writing a raw field of the property's
                // name instead found no such field and the module trapped on
                // `unreachable`, clean under `--strict`. `member val` and an
                // explicit `with get, set` were both affected; a `val mutable`
                // FIELD is the one case the old shape was right for, and it
                // still takes it.
                let assign (f : string) (v : Expr) : Expr =
                    let sd =
                        match dictTryFind fieldsTable (tn + ".set_" + f) with
                        | Some fi when fi.DefKey.IsSome ->
                            let dp, doff = fi.DefKey.Value
                            Some ({ Name = "set_" + f; Kind = Resolve.DefMember
                                    Path = dp; Offset = doff
                                    Length = strLen f; Access = 0 } : Resolve.Definition)
                        | _ -> dictTryFind memberIndex (tn + ".set_" + f)
                    match sd with
                    | Some sd -> EApp (EVar (varIdOf sd, schemeOf sd), [ EVar (tmp, sch); v ])
                    | None -> EFieldSet (EVar (tmp, sch), f, tn, v)
                ELet (false, tmp, sch, built,
                      ESeq ((pairs |> List.map (fun (f, v) -> assign f v))
                            @ [ EVar (tmp, sch) ]))
            | AppExpr when
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ h; _ ] -> (enumHeadTyParams h).IsSome
                 | _ -> false) ->
                // an enum IS its integer: `enum<Colour> 2` passes the value
                // through unchanged
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ _; a ] -> lowerExpr (GNode a)
                 | _ -> note (offsetOf n) "enum conversion shape")
            | AppExpr when
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | head :: [ _ ] when head.NodeKind = IdentExpr ->
                     (match tokensOf head |> List.tryHead with
                      | Some t ->
                          List.contains (canonTypeName t.Text) [ "int"; "int64"; "uint32"; "uint64"; "int16"; "uint16"; "float"; "float32"; "float16"; "string"; "char"; "byte"; "sbyte"; "nativeint" ]
                          && (dictTryFind useDefs t.Offset).IsNone
                      | None -> false)
                 | _ -> false) ->
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ head; a ] ->
                     let t = (tokensOf head |> List.head)
                     // the alias spellings name the same conversion
                     let cname = canonTypeName t.Text
                     // no entry means the source is int, which is the kind
                     // OpKinds leaves out
                     let k = match dictTryFind opKinds t.Offset with Some x -> x | None -> ""
                     let arg = lowerExpr (GNode a)
                     // float <-> string go through the PRELUDE's exact
                     // conversion: the backends' own were a digit-at-a-time
                     // scale (several ulps out at the extremes) and a
                     // 15-digit printer that spelled 1e300 and 1e-7
                     // differently from .NET
                     let viaPrelude (nm : string) =
                         match dictTryFind memberIndex nm with
                         | Some d -> Some (EApp (EVar (varIdOf d, schemeOf d), [ arg ]))
                         | None -> None
                     let routed =
                         if cname = "string" && k = "s" then viaPrelude "FloatFmt.ToStrS"
                         elif cname = "float32" && k = "t" then viaPrelude "FloatFmt.OfStrS"
                         elif cname = "string" && (k = "f" || k = "d") then viaPrelude "FloatFmt.ToStr"
                         elif cname = "float" && k = "t" then viaPrelude "FloatFmt.OfStr"
                         else None
                     (match routed, dictTryFind strTypeAt t.Offset with
                      | Some e, _ -> e
                      // `string x` on a record, union, tuple or list: through
                      // the Show class' `str`, the same route `%A` takes to
                      // `show`. The runtime walker answered "?" — it sees
                      // words, not field or case names.
                      // an OVERRIDDEN ToString wins, as it does in F#. `string x`
                      // went straight to the Show class and printed the record
                      // form even for a type that overrides ToString, while
                      // `x.ToString ()` beside it answered correctly
                      // (KNOWN-ISSUES #8). The override is an ordinary member,
                      // so the project-wide member index finds it by owner.
                      | None, Some tn when
                            cname = "string" && (overrideToString tn).IsSome ->
                          (match overrideToString tn with
                           | Some d -> EApp (EVar (varIdOf d, schemeOf d), [ arg; ELit LUnit ])
                           | None -> EApp (EUnknown ("$class:Show:str:" + tn), [ arg ]))
                      | None, Some tn when cname = "string" ->
                          EApp (EUnknown ("$class:Show:str:" + tn), [ arg ])
                      | None, _ -> EApp (EUnknown (cname + "#" + k), [ arg ]))
                 | _ -> note (offsetOf n) "conversion shape")
            | AppExpr when
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | head :: [ _ ] when head.NodeKind = IdentExpr ->
                     (match tokensOf head |> List.tryHead with
                      | Some t ->
                          t.Text = "print"
                          && (dictTryFind opKinds t.Offset).IsSome
                      | None -> false)
                 | _ -> false) ->
                // an unsigned value prints unsigned
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ head; a ] ->
                     let t = (tokensOf head |> List.head)
                     let fn =
                         match dictTryFind opKinds t.Offset with
                         | Some "h" -> "printh"
                         | Some "b" -> "printb"
                         | Some "c" -> "printc"
                         | Some "w" -> "printu"
                         // the rest carry the kind for the backend's
                         // formatter pick ("print#i", "print#f", ...)
                         | Some k -> "print#" + k
                         | None -> "print"
                     EApp (EUnknown fn, [ lowerExpr (GNode a) ])
                 | _ -> note (offsetOf n) "print shape")
            | AppExpr when
                // the printf family, fully applied: flatten the curried
                // spine down to the ident and expand at COMPILE TIME
                (let rec spineHead (m : GreenNode) =
                    match nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) with
                    | h :: _ when h.NodeKind = AppExpr -> spineHead h
                    | h :: _ when h.NodeKind = IdentExpr -> Some h
                    | _ -> None
                 match spineHead n with
                 | Some h ->
                     (match tokensOf h |> List.tryHead with
                      | Some t ->
                          List.contains t.Text [ "sprintf"; "printf"; "printfn"; "failwithf"; "eprintf"; "eprintfn" ]
                          && (dictTryFind useDefs t.Offset).IsNone
                      | None -> false)
                 | None -> false) ->
                // collect the argument spine innermost-first
                let rec collect (m : GreenNode) (acc : GreenNode list) : GreenNode list =
                    match nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) with
                    | h :: rest when h.NodeKind = AppExpr -> collect h (rest @ acc)
                    | _ :: rest -> rest @ acc
                    | [] -> acc
                let allArgs = collect n []
                let headIdent =
                    let rec sh (m : GreenNode) =
                        match nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) with
                        | h :: _ when h.NodeKind = AppExpr -> sh h
                        | h :: _ -> h
                        | [] -> m
                    sh n
                let fn = (tokensOf headIdent |> List.head).Text
                (match allArgs with
                 | fmtArg :: holeArgs ->
                     (match Green.tokens (GNode fmtArg) |> List.tryHead with
                      | Some ft when ft.Kind = StringLit ->
                          let raw = ft.Text.Substring (1, ft.Text.Length - 2)
                          (match Fpp.Analysis.Format.parse raw with
                           | Ok segs ->
                               let holes = Fpp.Analysis.Format.holes segs
                               if List.length holes < List.length holeArgs then
                                   note (offsetOf n) "more arguments than the format has holes"
                               else
                               // PARTIAL application expands to a lambda:
                               // `Seq.map (sprintf "%A")` is ordinary F#
                               let missing = List.length holes - List.length holeArgs
                               let lamBinds =
                                   List.init missing (fun i ->
                                       { Path = path; Offset = offsetOf n + 7000000 + i; Name = "_fmt" + string i },
                                       mono (TCon ("?", [])))
                               let kindAt (i : int) =
                                   match dictTryFind opKinds (ft.Offset + 1 + i) with
                                   | Some k -> k
                                   | None -> ""
                               // the one-character string holding a double
                               // quote: its literal token is "\""
                               let dquote = ELit (LString "\"\\\"\"")
                               let quoted (e : Expr) =
                                   EPrim ("+t", [ EPrim ("+t", [ dquote; e ]); dquote ])
                               let boolWords lower =
                                   if lower then "\"true\"", "\"false\"" else "\"True\"", "\"False\""
                               let viaOps (nm : string) (args : Expr list) (fallback : Expr) : Expr =
                                   match dictTryFind memberIndex nm with
                                   | Some d -> EApp (EVar (varIdOf d, schemeOf d), [ ETuple args ])
                                   | None -> fallback
                               let render (i : int) (c : char) (prec : int) (e : Expr) : Expr =
                                   let k = kindAt i
                                   match c with
                                   | 's' -> e
                                   | 'c' -> EApp (EUnknown "string#c", [ e ])
                                   | 'b' ->
                                       let tw, fw = boolWords true
                                       EIf (e, ELit (LString tw), ELit (LString fw))
                                   | 'x' | 'X' | 'o' ->
                                       // ONE implementation for every
                                       // backend: the prelude's radix
                                       // renderer (each backend had its own
                                       // hand impl — or, on wasm-linear and
                                       // C, silently none)
                                       let b = if c = 'o' then "8" else "16"
                                       let upper = ELit (LBool (c = 'X'))
                                       let wide = (k = "l" || k = "v")
                                       (match dictTryFind memberIndex ("FormatOps." + (if wide then "Radix64" else "Radix")) with
                                        | Some d ->
                                            // THE VALUE IS HANDED OVER AS BITS,
                                            // and `Radix` takes a `uint32`. On
                                            // wasm32 the reinterpret is free —
                                            // an int and a uint32 are the same
                                            // i32 — so it was written as
                                            // nothing at all; at a wider word a
                                            // negative int arrives
                                            // sign-extended and `%x` of -1 got
                                            // an extra digit. Say the
                                            // conversion, which is still free
                                            // where it was free.
                                            let bits =
                                                if wide then e
                                                else EApp (EUnknown ("uint32#" + (if k = "" then "i" else k)), [ e ])
                                            EApp (EVar (varIdOf d, schemeOf d),
                                                  [ ETuple [ bits; ELit (LInt b); upper ] ])
                                        | None ->
                                            // bare inference without the
                                            // prelude: the old backend name
                                            let fn =
                                                (if c = 'x' then "hexlower" elif c = 'X' then "hexupper" else "octal")
                                                + (if k = "l" then "64" else "")
                                            EApp (EUnknown fn, [ e ]))
                                   | 'f' ->
                                       // the prelude's EXACT expansion, so a
                                       // precision rounds .NET's way (half to
                                       // even, on the true binary value)
                                       let p = if prec < 0 then 6 else prec
                                       viaOps "FloatFmt.FixedStr" [ e; ELit (LInt (string p)) ]
                                              (EApp (EUnknown "fixed6", [ e ]))
                                   | 'e' | 'E' ->
                                       let p = if prec < 0 then 6 else prec
                                       // .NET's printf spells the exponent in
                                       // THREE digits here and two inside %g
                                       viaOps "FloatFmt.SciStr"
                                              [ e; ELit (LInt (string p)); ELit (LBool (c = 'E')); ELit (LInt "3") ]
                                              (EApp (EUnknown "fixed6", [ e ]))
                                   | 'g' | 'G' ->
                                       let p = if prec < 0 then 6 else prec
                                       viaOps "FloatFmt.GenStr"
                                              [ e; ELit (LInt (string p)); ELit (LBool (c = 'G')) ]
                                              (EApp (EUnknown "fixed6", [ e ]))
                                   | 'O' ->
                                       // ToString, which for every primitive
                                       // is what `string` already answers
                                       (match k with
                                        | "t" -> e
                                        | "" -> EApp (EUnknown "showv", [ e ])
                                        | _ -> EApp (EUnknown ("string#" + k), [ e ]))
                                   | 'u' ->
                                       (match k with
                                        | "l" | "v" ->
                                            (match dictTryFind memberIndex "FormatOps.UInt64Str" with
                                             | Some d -> EApp (EVar (varIdOf d, schemeOf d), [ e ])
                                             | None -> EApp (EUnknown "string#l", [ e ]))
                                        | _ -> EApp (EUnknown "string#w", [ e ]))
                                   | 'A' when (dictTryFind showTypeAt (ft.Offset + 1 + i)).IsSome ->
                                       // through the Show CLASS: every type
                                       // renders itself, which is the only way
                                       // a record's field names or a union's
                                       // case names can reach the output (the
                                       // runtime walker printed "?")
                                       let tn = (dictTryFind showTypeAt (ft.Offset + 1 + i)).Value
                                       EApp (EUnknown ("$class:Show:show:" + tn), [ e ])
                                   | 'A' ->
                                       (match k with
                                        | "t" -> quoted e
                                        | "b" ->
                                            let tw, fw = boolWords true
                                            EIf (e, ELit (LString tw), ELit (LString fw))
                                        | "c" ->
                                            EPrim ("+t", [ EPrim ("+t", [ ELit (LString "\"'\""); EApp (EUnknown "string#c", [ e ]) ])
                                                           ELit (LString "\"'\"") ])
                                        | "f" | "s" | "l" | "w" | "h" -> EApp (EUnknown ("string#" + k), [ e ])
                                        // a KNOWN int needs no runtime dispatch
                                        // (kindOf now names it), which is what
                                        // lets a backend with no $showv print it
                                        | "i" -> EApp (EUnknown "string#i", [ e ])
                                        // statically unknown: the runtime decides
                                        | _ -> EApp (EUnknown "showv", [ e ]))
                                   | _ ->   // d, i
                                       // int64/uint64 through the prelude's
                                       // renderer: the linear backend's
                                       // string# fallthrough is the 32-bit
                                       // printer, which printed the BOX
                                       // POINTER for every %d of an int64
                                       (match (if k = "l" then dictTryFind memberIndex "FormatOps.Int64Str"
                                               elif k = "v" then dictTryFind memberIndex "FormatOps.UInt64Str"
                                               else None) with
                                        | Some d -> EApp (EVar (varIdOf d, schemeOf d), [ e ])
                                        | None -> EApp (EUnknown ("string#" + k), [ e ]))
                               let mutable hi = 0
                               let pieces =
                                   segs |> List.map (fun seg ->
                                       match seg with
                                       | Fpp.Analysis.Format.Text t2 -> ELit (LString ("\"" + t2 + "\""))
                                       | Fpp.Analysis.Format.Hole (c, width, zero, left, prec, plus) ->
                                           let e =
                                               if hi < List.length holeArgs then
                                                   lowerExpr (GNode (List.item hi holeArgs))
                                               else
                                                   let v, sch = List.item (hi - List.length holeArgs) lamBinds
                                                   EVar (v, sch)
                                           let r0 = render hi c prec e
                                           hi <- hi + 1
                                           let r =
                                               if not plus then r0
                                               else
                                                   match dictTryFind memberIndex "FormatOps.Plus" with
                                                   | Some d -> EApp (EVar (varIdOf d, schemeOf d), [ r0 ])
                                                   | None -> r0
                                           if width = 0 then r
                                           else
                                               // pad to the minimum width,
                                               // through the prelude's ONE
                                               // renderer where available
                                               (match dictTryFind memberIndex "FormatOps.Pad" with
                                                | Some d ->
                                                    EApp (EVar (varIdOf d, schemeOf d),
                                                          [ ETuple [ r; ELit (LInt (string width))
                                                                     ELit (LBool zero); ELit (LBool left) ] ])
                                                | None ->
                                                    let mode =
                                                        if left then "padl"
                                                        elif zero then "pad0"
                                                        else "padr"
                                                    EApp (EUnknown (mode + "#" + string width), [ r ])))
                               let total =
                                   match pieces with
                                   | [] -> ELit (LString "\"\"")
                                   | first :: rest -> List.fold (fun acc p -> EPrim ("+t", [ acc; p ])) first rest
                               let whole =
                                   match fn with
                                   | "sprintf" -> total
                                   | "printf" -> EApp (EUnknown "prints", [ total ])
                                   | "printfn" -> EApp (EUnknown "prints", [ EPrim ("+t", [ total; ELit (LString "\"\\n\"") ]) ])
                                   | "eprintf" -> EApp (EUnknown "eprints", [ total ])
                                   | "eprintfn" -> EApp (EUnknown "eprints", [ EPrim ("+t", [ total; ELit (LString "\"\\n\"") ]) ])
                                   | _ -> EApp (EUnknown "failwith", [ total ])
                               if missing = 0 then whole else ELam (lamBinds, whole)
                           | Error msg -> note ft.Offset msg)
                      | _ -> note (offsetOf n) "a format string must be a literal")
                 | [] -> note (offsetOf n) "format application shape")
            | AppExpr ->
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | head :: args ->
                     // `f<T> x` nests as `(f<T>) x`; the type application is
                     // inference's business and already spent, so the HEAD for
                     // lowering is the plain callee — otherwise the builtin
                     // and member special cases below never see their shape
                     let head =
                         if head.NodeKind = AppExpr
                            && (nodesOf head |> List.exists (fun x -> x.NodeKind = TyParams))
                            && (nodesOf head |> List.filter (fun x -> isExprish x.NodeKind) |> List.length) = 1 then
                             (nodesOf head |> List.filter (fun x -> isExprish x.NodeKind)).Head
                         else head
                     let sizeofMark =
                         match Green.tokens (GNode head) |> List.tryHead with
                         | Some ht when ht.Text = "sizeof" ->
                             (match dictTryFind fieldOwners ht.Offset with
                              | Some m when m.StartsWith "$sizeof:" -> Some m
                              | _ -> None)
                         | Some ht when ht.Text = "typeName" ->
                             (match dictTryFind fieldOwners ht.Offset with
                              | Some m when m.StartsWith "$typename:" -> Some m
                              | _ -> None)
                         | _ -> None
                     // `invalidArg`/`nullArg` carry .NET's message SHAPE —
                     // the parameter name in parentheses after the text. The
                     // backend throws a Failure with whatever string it is
                     // handed, so the shape is built here.
                     let argExn =
                         match Green.tokens (GNode head) |> List.tryHead with
                         | Some ht when (ht.Text = "invalidArg" || ht.Text = "nullArg")
                                        && head.NodeKind = IdentExpr
                                        && (dictTryFind useDefs ht.Offset).IsNone -> Some ht.Text
                         | _ -> None
                     let nameofMark =
                         match Green.tokens (GNode head) |> List.tryHead with
                         | Some ht when ht.Text = "nameof" ->
                             (match dictTryFind fieldOwners ht.Offset with
                              | Some m when m.StartsWith "$nameof:" ->
                                  Some (m.Substring 8)
                              | _ -> None)
                         | _ -> None
                     let cat (a : Expr) (b : Expr) : Expr = EPrim ("+t", [ a; b ])
                     let lit (t : string) : Expr = ELit (LString ("\"" + t + "\""))
                     match argExn with
                     | Some which ->
                         let lowered = args |> List.map (fun a -> lowerExpr (GNode a))
                         let msg =
                             match which, lowered with
                             // `nullArg p` — the text is .NET's own
                             | "nullArg", [ pn ] ->
                                 cat (cat (lit "Value cannot be null. (Parameter '") pn) (lit "')")
                             // `invalidArg p msg`
                             | _, [ pn; m ] -> cat (cat (cat m (lit " (Parameter '")) pn) (lit "')")
                             | _, [ m ] -> m
                             | _ -> lit ""
                         EApp (EUnknown "failwith", [ msg ])
                     | None ->
                     match sizeofMark, nameofMark with
                     // LString carries the RAW literal, quotes included
                     | _, Some nm ->
                         ELit (LString ("\"" + nm.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\""))
                     | Some m, _ -> EUnknown m
                     | None, None ->
                     let f = lowerExpr (GNode head)
                     // an EXISTENTIAL case constructed here: append the
                     // chosen instance's member fns as hidden payload slots
                     let packFns =
                         match f, Green.tokens (GNode head) |> List.tryHead with
                         | ECtor (_, _, []), Some ht ->
                             (match dictTryFind existPack ht.Offset with
                              | Some fns ->
                                  fns |> List.map (fun (mp, mo, mn, inst) ->
                                      let v = { Path = mp; Offset = mo; Name = mn }
                                      if List.isEmpty inst then EVar (v, mono (TCon ("?", [])))
                                      else EVarI (v, mono (TCon ("?", [])), inst))
                              | None -> [])
                         | _ -> []
                     let loweredArgs =
                         let given = (args |> List.map (fun a -> lowerExpr (GNode a))) @ packFns
                         // the call left optional parameters off; inference
                         // counted them, and each one is None
                         let optMarker =
                             // `$call:` is keyed at the ARGUMENT node (see
                             // Infer): the node offset is the head's first
                             // token, which a nested application shares
                             let argKeyOff =
                                 match args |> List.filter (fun a -> isExprish a.NodeKind) |> List.tryHead with
                                 | Some a -> offsetOf a
                                 | None -> offsetOf n
                             match dictTryFind fieldOwners argKeyOff with
                             | Some m when m.StartsWith "$call:" -> Some m
                             | _ ->
                             match dictTryFind fieldOwners (offsetOf n) with
                             | Some m when m.StartsWith "$call:" || m.StartsWith "$optargs:" -> Some m
                             | _ ->
                                 // a DEFERRED member resolution keys the
                                 // marker at the MEMBER token instead
                                 match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                                 | Some mt ->
                                     (match dictTryFind fieldOwners mt.Offset with
                                      | Some m when m.StartsWith "$optargs:" -> Some m
                                      | _ -> None)
                                 | None -> None
                         match optMarker with
                         | Some m when m.StartsWith "$call:" ->
                             // inference put the arguments in DECLARATION
                             // order and said, per slot, which written element
                             // fills it: p/s take it as-is or wrapped in Some,
                             // capitalised means the element is `name = value`
                             // and it is the VALUE that is the argument, n is
                             // an optional the call left off
                             let written =
                                 match nodesOf n |> List.filter (fun x -> isExprish x.NodeKind) with
                                 | _ :: rest ->
                                     (match rest with
                                      | [ one ] when one.NodeKind = ParenExpr ->
                                          (match nodesOf one |> List.filter (fun x -> isExprish x.NodeKind) with
                                           | [ t ] when t.NodeKind = TupleExpr ->
                                               nodesOf t |> List.filter (fun x -> isExprish x.NodeKind)
                                           | xs -> xs)
                                      | xs -> xs)
                                 | [] -> []
                             (if System.Environment.GetEnvironmentVariable "FPP_NAMEDARG" = "1" then
                                 eprintfn "NAMEDARG marker=%s written=%d kinds=[%s] nodeKinds=[%s]"
                                     m (List.length written)
                                     (written |> List.map (fun x -> string x.NodeKind) |> String.concat ",")
                                     (nodesOf n |> List.filter (fun x -> isExprish x.NodeKind)
                                      |> List.map (fun x -> string x.NodeKind) |> String.concat ","))
                             let rhsOf (a : GreenNode) =
                                 match nodesOf a |> List.filter (fun x -> isExprish x.NodeKind) with
                                 | [ _; r ] -> r
                                 | _ -> a
                             let optTy = mono (TCon ("Option", [ TCon ("?", []) ]))
                             let slots =
                                 (m.Substring 6).Split ','
                                 |> Array.toList
                                 |> List.map (fun sp ->
                                     if sp = "n" then ECtor ("None", optTy, [])
                                     else
                                         let tag = sp.[0]
                                         let k = int (sp.Substring 1)
                                         let node = List.item k written
                                         let node = if tag = 'P' || tag = 'S' then rhsOf node else node
                                         let e = lowerExpr (GNode node)
                                         if tag = 's' || tag = 'S' then ECtor ("Some", optTy, [ e ]) else e)
                             // one parameter is the BARE type, not a one-tuple —
                             // the same shape the `$optargs` fill below needs.
                             // A single named argument to a single-parameter
                             // member (`P.Teapot(color = 3)`) reordered
                             // correctly and then handed the callee a TUPLE
                             // object where it reads an Option, and the module
                             // trapped.
                             match slots with
                             | [ one ] -> [ one ]
                             | many -> [ ETuple many ]
                         | Some m when m.StartsWith "$optargs:" ->
                             let parts = (m.Substring 9).Split ':'
                             let k = int parts.[0]
                             let wraps =
                                 if parts.[1] = "" then []
                                 else parts.[1].Split ',' |> Array.toList |> List.map (fun x -> int x)
                             let optTy = mono (TCon ("Option", [ TCon ("?", []) ]))
                             let none = ECtor ("None", optTy, [])
                             // the parameters are a TUPLE, so the Nones join
                             // the tuple — they are not further arguments
                             let nones = List.replicate k none
                             let xs =
                                 match given with
                                 | [ ETuple ys ] -> ys
                                 | other -> other
                             // `Teapot()` hands lowering a unit literal that
                             // stands for NO arguments; the marker carries the
                             // count inference actually saw, so a zero there
                             // drops it rather than passing () as a value
                             let xs =
                                 if parts.Length > 2 && parts.[2] = "0" then [] else xs
                             let xs =
                                 xs |> List.mapi (fun i x ->
                                     if List.contains i wraps then ECtor ("Some", optTy, [ x ]) else x)
                             // one parameter is the bare type, not a one-tuple
                             match xs @ nones with
                             | [ one ] -> [ one ]
                             | many -> [ ETuple many ]
                         | _ -> given
                     // a type with several constructors: inference chose one
                     let overloaded =
                         let ctorHead =
                             if head.NodeKind = IdentExpr then Some head
                             // qualified — `Impl.Node(k, v)`; the overload set
                             // belongs to the LAST segment, and inference
                             // keyed its choice there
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
                                 (match dictTryFind ctorSites ht.Offset with
                                  | Some coff ->
                                      (match dictTryFind defsAt coff with
                                       | Some d -> Some (ht, d)
                                       | None ->
                                           // declared in another file (the
                                           // prelude, typically)
                                           (match dictTryFind foreignCtors coff with
                                            | Some d -> Some (ht, d)
                                            | None -> None))
                                  | None -> None)
                             | None -> None
                     // a BUILTIN member on `string`: no definition to call,
                     // it emits as a $str primitive. The member site names
                     // the owner ("string", or "string#2" for the second
                     // overload), and the ordinal picks the primitive.
                     let stringBuiltin =
                         if head.NodeKind <> DotExpr then None
                         else
                             match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                             // `Unchecked.defaultof<string>` keys the SAME
                             // table, but there the entry is the TARGET type,
                             // not an owner — routing it here built a
                             // `$str.defaultof` primitive that does not exist
                             // and trapped. Its own branch answers null.
                             | Some t when t.Text <> "defaultof" ->
                                 (match dictTryFind memberSites t.Offset with
                                  | Some owner when (owner = "string" || owner.StartsWith "string#")
                                                    // a USER EXTENSION member on string
                                                    // (`type string with member s.Foo`) is in
                                                    // the project member index — route it there,
                                                    // not to a nonexistent `$str.Foo` primitive
                                                    && (dictTryFind memberIndex ("string." + t.Text)).IsNone ->
                                      let ord = if owner = "string" then "" else owner.Substring (owner.IndexOf "#")
                                      (match nodesOf head |> List.tryHead with
                                       | Some recv -> Some ("$str." + t.Text + ord, lowerExpr (GNode recv))
                                       | None -> None)
                                  | _ -> None)
                             | _ -> None
                     // `x.ToString ()` on a PRIMITIVE: .NET answers exactly
                     // what `string x` does, so it lowers to the same
                     // conversion — including the prelude's exact float
                     // printer, which the backend's own is not
                     let primToString =
                         if head.NodeKind <> DotExpr then None
                         else
                             match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                             | Some t when t.Text = "ToString" ->
                                 (match dictTryFind memberSites t.Offset, nodesOf head |> List.tryHead with
                                  | Some owner, Some recv ->
                                      let k =
                                          match owner with
                                          | "float" -> "f"
                                          | "float32" -> "s"
                                          | "float16" -> "h"
                                          | "int64" -> "l"
                                          | "uint32" | "unativeint" -> "w"
                                          | "uint64" -> "v"
                                          | "nativeint" -> "p"
                                          | "string" -> "t"
                                          | "bool" -> "b"
                                          | "char" -> "c"
                                          | "int" | "int32" | "byte" | "sbyte" | "int16" | "uint16" -> "i"
                                          | _ -> "?"
                                      if k = "?" then None else Some (k, lowerExpr (GNode recv))
                                  | _ -> None)
                             | _ -> None
                     let sysString =
                         if head.NodeKind <> DotExpr then None
                         else
                             match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                             | Some t when t.Text = "String" ->
                                 (match dictTryFind fieldOwners t.Offset with
                                  | Some m when m = "$sysstring" -> dictTryFind memberIndex "StringOps.OfArray"
                                  | _ -> None)
                             | _ -> None
                     // `System.String.Join (sep, xs)`
                     let sysJoin =
                         if head.NodeKind <> DotExpr then None
                         else
                             match Green.tokens (GNode head)
                                   |> List.filter (fun t -> t.Kind = Ident)
                                   |> List.map (fun t -> t.Text) with
                             // System-qualified only — see Infer's sysJoinMark
                             | [ "System"; "String"; "Join" ] ->
                                 dictTryFind memberIndex "StringOps.Join"
                             | _ -> None
                     // `System.Environment.GetEnvironmentVariable name`
                     let sysEnv =
                         if head.NodeKind <> DotExpr then None
                         else
                             match Green.tokens (GNode head)
                                   |> List.filter (fun t -> t.Kind = Ident)
                                   |> List.map (fun t -> t.Text) with
                             | [ "System"; "Environment"; "GetEnvironmentVariable" ]
                             | [ "Environment"; "GetEnvironmentVariable" ] ->
                                 dictTryFind memberIndex "EnvOps.Get"
                             | _ -> None
                     // `System.Object ()` IS `obj ()`. The bare spelling has
                     // allocated a real object since `obj ()` stopped being a
                     // call through unit; the qualified one reached the backend
                     // as an unresolved `System` and was stubbed, so a program
                     // that spelled it out built clean and trapped. The
                     // ReferenceEquals/Equals statics beside it were already
                     // routed — only the CONSTRUCTOR was missing.
                     let sysObject =
                         let names =
                             if head.NodeKind = DotExpr then
                                 Green.tokens (GNode head)
                                 |> List.filter (fun t -> t.Kind = Ident)
                                 |> List.map (fun t -> t.Text)
                             else []
                         match names with
                         | [ "System"; "Object" ] -> true
                         | _ -> false
                     if sysObject then EApp (EUnknown "obj", [ ELit LUnit ]) else
                     match sysEnv with
                     | Some d -> EApp (EVar (varIdOf d, schemeOf d), loweredArgs)
                     | None ->
                     match sysJoin with
                     | Some d -> EApp (EVar (varIdOf d, schemeOf d), loweredArgs)
                     | None ->
                     match sysString with
                     | Some d -> EApp (EVar (varIdOf d, schemeOf d), loweredArgs)
                     | None ->
                     match primToString with
                     | Some (k, recv) ->
                         let viaPrelude (nm : string) =
                             match dictTryFind memberIndex nm with
                             | Some d -> Some (EApp (EVar (varIdOf d, schemeOf d), [ recv ]))
                             | None -> None
                         let routed =
                             if k = "s" then viaPrelude "FloatFmt.ToStrS"
                             elif k = "f" then viaPrelude "FloatFmt.ToStr"
                             else None
                         (match routed with
                          | Some e -> e
                          // a string's ToString is the string itself
                          | None -> if k = "t" then recv else EApp (EUnknown ("string#" + k), [ recv ]))
                     | None ->
                     // three .NET string overloads that are not single
                     // instructions: they run in the prelude instead of as a
                     // `$str.` primitive. Keyed by the ORDINAL inference
                     // chose, which is why their registrations sit together.
                     let stringViaPrelude =
                         match stringBuiltin with
                         | Some (prim, recv) ->
                             (match prim with
                              | "$str.Trim#2" -> Some ("StringOps.TrimChars", recv)
                              | "$str.Split#2" -> Some ("StringOps.SplitChars", recv)
                              | "$str.Split#3" -> Some ("StringOps.SplitString", recv)
                              | _ -> None)
                         | None -> None
                     match stringViaPrelude with
                     | Some (fn, recv) ->
                         (match dictTryFind memberIndex fn with
                          | Some d ->
                              let flat =
                                  loweredArgs
                                  |> List.collect (fun a -> match a with ETuple xs -> xs | ELit LUnit -> [] | x -> [ x ])
                              EApp (EVar (varIdOf d, schemeOf d), [ ETuple (recv :: flat) ])
                          | None -> note (offsetOf n) ("missing " + fn))
                     | None ->
                     match stringBuiltin with
                     | Some (prim, recv) ->
                         // a 2-argument .NET call passes a TUPLE; flatten it
                         // so the primitive sees plain operands
                         let flat =
                             loweredArgs
                             |> List.collect (fun a -> match a with ETuple xs -> xs | ELit LUnit -> [] | x -> [ x ])
                         EApp (EUnknown prim, recv :: flat)
                     | None ->
                     match overloaded with
                     | Some (ht, cd) ->
                         // a GENERIC class' ctor is a template: the demanded
                         // instantiation rides the head token (a plain EVar
                         // here called the SHARED body, whose element
                         // representation disagrees with every concrete use)
                         // An UNNAMED slot ("") used to drop the WHOLE
                         // instantiation, and with it every witness the
                         // construction could have forwarded — one type
                         // argument inference could not name cost the call all
                         // of them. `obj` names an unobserved slot honestly,
                         // which is the rule Link applies to a variable the
                         // definition does not quantify.
                         (match dictTryFind instSites ht.Offset with
                          | Some inst when not (List.isEmpty inst) ->
                              EApp (EVarI (varIdOf cd, schemeOf cd,
                                           inst |> List.map (fun i -> if i = "" then "obj" else i)), loweredArgs)
                          | _ -> EApp (EVar (varIdOf cd, schemeOf cd), loweredArgs))
                     | None ->
                     (match f, loweredArgs with
                      // `recv.M args`: the member access already applied the
                      // receiver, so fold the arguments into that same call
                      // instead of building a closure for the receiver
                      | EIfaceCall (iface, mname, recv, []), _ when head.NodeKind = DotExpr ->
                          EIfaceCall (iface, mname, recv, loweredArgs)
                      // The SAME fold for the ETA-EXPANDED form. A member
                      // access of arity > 0 lowers to `fun _eta0 … -> recv.M
                      // _eta0 …` (a method referenced as a VALUE needs that),
                      // and the arm above matched only the zero-arity shape —
                      // so `recv.M a b c` built that closure and immediately
                      // called it. Beta-reduce it here.
                      //
                      // It is not just the allocation and the indirect call
                      // per invocation. An eta parameter is typed `?`, which
                      // the backend's ref-kind classifier reads as a
                      // REFERENCE, so every argument was pushed onto the
                      // SCANNED shadow stack to be rooted across the call —
                      // and an int-stamped scalar rides there RAW. The moving
                      // collector then chased that even word as a pointer:
                      // `HashMap.add` at scale died precisely here, since a
                      // recursive `left.AddWith h k v` went through one of
                      // these closures at every level of the trie.
                      | ELam (ps, EIfaceCall (iface, mname, recv, callArgs)), _ when
                            head.NodeKind = DotExpr
                            && List.length callArgs = List.length ps
                            && List.length loweredArgs >= List.length ps
                            && (List.zip ps callArgs
                                |> List.forall (fun (p, ca) ->
                                    let pv = fst p
                                    match ca with
                                    | EVar (av, _) -> av.Path = pv.Path && av.Offset = pv.Offset
                                    | _ -> false)) ->
                          let n = List.length ps
                          let direct = EIfaceCall (iface, mname, recv, List.truncate n loweredArgs)
                          // OVER-application (the method answers a function)
                          // keeps the remaining arguments as an ordinary apply
                          if List.length loweredArgs = n then direct
                          else EApp (direct, List.skip n loweredArgs)
                      // `T.M args` where the STATIC member access already
                      // applied its synthesized unit: the explicit arguments
                      // REPLACE it — keeping both called M(unit, args...)
                      | EApp ((EVar (mv, _) | EVarI (mv, _, _)) as fnv, [ ELit LUnit ]), _ when
                            head.NodeKind = DotExpr
                            && not (List.isEmpty loweredArgs)
                            && (match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                                | Some t -> (memberAt t |> Option.map (fun (_, d) -> d.Offset = mv.Offset && d.Path = mv.Path)) = Some true
                                | None -> false) ->
                          EApp (fnv, loweredArgs)
                      | EApp (EVarI (mv, msch, minst), [ recv ]), _ when
                            head.NodeKind = DotExpr
                            && (match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                                | Some t -> (memberAt t |> Option.map (fun (_, d) -> d.Offset = mv.Offset && d.Path = mv.Path)) = Some true
                                | None -> false) ->
                          EApp (EVarI (mv, msch, minst), recv :: loweredArgs)
                      | EApp (EVar (mv, msch), [ recv ]), _ when
                            head.NodeKind = DotExpr
                            && (match Green.tokens (GNode head) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                                | Some t -> (memberAt t |> Option.map (fun (_, d) -> d.Offset = mv.Offset && d.Path = mv.Path)) = Some true
                                | None -> false) ->
                          EApp (EVar (mv, msch), recv :: loweredArgs)
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ pa ] when bv.Name = "pin" && bv.Path = "(builtin)" ->
                          let nm = match dictTryFind arrKinds (offsetOf n) with Some x -> x | None -> ""
                          EArrayPin (nm, pa)
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ pa ] when bv.Name = "unpin" && bv.Path = "(builtin)" ->
                          let nm = match dictTryFind arrKinds (offsetOf n) with Some x -> x | None -> ""
                          EArrayUnpin (nm, pa)
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ pa ] when bv.Name = "byteSize" && bv.Path = "(builtin)" ->
                          let nm = match dictTryFind arrKinds (offsetOf n) with Some x -> x | None -> ""
                          EArrayBytes (nm, pa)
                      // box/unbox are type-level: every value is already a
                      // reference, so both are the identity at runtime
                      // by NAME, wherever it resolved: the prelude declares
                      // `extern let unbox` for the .NET surface, and a call
                      // through that binding is the same type-level identity
                      // `box` is NOT the identity for a 32-bit scalar: those
                      // are raw words, and an `obj` holding one has to carry
                      // its own header or a type test cannot read it back.
                      // The BACKEND decides — it knows each expression's
                      // representation kind — so this just marks the site.
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ bx ] when bv.Name = "box" ->
                          EPrim ("$box", [ bx ])
                      // `unbox<int> o` must UNWRAP: the box is a real object
                      // now. The written type argument rides the head's
                      // instantiation, which is the only place the target
                      // type survives to here.
                      | EVarI (bv, _, inst), [ bx ] when
                            bv.Name = "unbox"
                            && (match inst with
                                | [ one ] ->
                                    List.contains one
                                        [ "int"; "bool"; "char"; "byte"; "sbyte"
                                          "int16"; "uint16"; "uint32" ]
                                | _ -> false) ->
                          // a CHECKED cast, like `:?>`: F# throws when the box
                          // holds another type, and an unchecked load handed
                          // back `unbox<int> (box true)` = 1
                          // a CHECKED cast, like `:?>`: F# throws when the box
                          // holds another type, and an unchecked load handed
                          // back `unbox<int> (box true)` = 1
                          (match inst with
                           | [ one ] -> ECast (one, bx, true)
                           | _ -> EPrim ("$unbox", [ bx ]))
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ bx ] when
                            bv.Name = "unbox"
                            || (bv.Name = "float16Bits" && bv.Path = "(builtin)") -> bx
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ bx ] when
                            (bv.Name = "doubleBits" || bv.Name = "singleBits")
                            && bv.Path = "(builtin)" ->
                          // NOT identity: the float is boxed, the bits are an
                          // integer — the emitters reinterpret
                          EApp (EUnknown bv.Name, [ bx ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ sx ] when
                            (bv.Name = "stackDepth" || bv.Name = "stackFrame")
                            && bv.Path = "(builtin)" ->
                          // the shadow stack: a global read, not an import
                          EApp (EUnknown bv.Name, [ sx ])
                      // raw linear memory: single instructions, not imports.
                      // Every one of these is `mem`-prefixed in the prelude
                      // precisely so this rule can claim them as a family.
                      | (EVar (bv, _) | EVarI (bv, _, _)), margs when
                            bv.Path = "(builtin)" && bv.Name.StartsWith "mem"
                            && (bv.Name = "memAlloc" || bv.Name = "memSize" || bv.Name = "memCopy"
                                || bv.Name.StartsWith "memLoad" || bv.Name.StartsWith "memStore") ->
                          EApp (EUnknown bv.Name, margs)
                      // the JavaScript boundary: every prelude `Js` extern is
                      // `js`-prefixed so this rule can claim the family; the
                      // wasm backend emits real "js"-module imports, the C
                      // backend traps them as browser-only
                      | (EVar (bv, _) | EVarI (bv, _, _)), jargs when
                            bv.Path = "(builtin)" && strLen bv.Name > 2
                            && bv.Name.StartsWith "js"
                            && System.Char.IsUpper (charAt bv.Name 2) ->
                          EApp (EUnknown bv.Name, jargs)
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ ma ] when
                            (bv.Name = "monitorEnter" || bv.Name = "monitorExit"
                             || bv.Name = "monitorTryEnter" || bv.Name = "monitorIsEntered")
                            && bv.Path = "(builtin)" ->
                          // spelled out — the self-host seam has no
                          // ToLowerInvariant, and a stringly shortcut here
                          // stubbed the whole of `lower` under stage-1
                          let nm =
                              match bv.Name with
                              | "monitorEnter" -> "monitorenter"
                              | "monitorExit" -> "monitorexit"
                              | "monitorTryEnter" -> "monitortryenter"
                              | _ -> "monitorisentered"
                          EApp (EUnknown nm, [ ma ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ pn; pc; pf ] when bv.Name = "parallelFor" && bv.Path = "(builtin)" ->
                          EApp (EUnknown "parallelfor", [ pn; pc; pf ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ pn; pc; pg; pp; pf ] when bv.Name = "parallelPhased" && bv.Path = "(builtin)" ->
                          EApp (EUnknown "parallelphased", [ pn; pc; pg; pp; pf ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ ga ] when bv.Name = "gcHeapRefs" && bv.Path = "(builtin)" ->
                          EApp (EUnknown "gcheaprefs", [ ga ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ ua ] when bv.Name = "monoMs" && bv.Path = "(builtin)" ->
                          // the monotonic clock: milliseconds since an
                          // arbitrary origin, as float
                          EApp (EUnknown "monoms", [ ua ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ ra ] when bv.Name = "printRaw" && bv.Path = "(builtin)" ->
                          // the BYTE channel: units out as single bytes
                          EApp (EUnknown "printraw", [ ra ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ ss; sst; sln ] when bv.Name = "strsub" && bv.Path = "(builtin)" ->
                          // the string slice: a primitive, not an FFI import
                          EApp (EUnknown "strsub", [ ss; sst; sln ])
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ cn ] when bv.Name = "zeroCreate" && bv.Path = "(builtin)" ->
                          let nm = match dictTryFind arrKinds (offsetOf n) with Some x -> x | None -> ""
                          // a STRUCT element zeroes to an INSTANCE, as .NET
                          // does — a null slot made the first member call on
                          // an element nothing had written a cast failure
                          // (the Myers differ reads positions it never set)
                          let core = if nm.Contains "$<" then nm.Substring (0, nm.IndexOf "$<") else nm
                          if core <> "" && List.contains core (vecToList structNames) then
                              let zeroOf (t : Fpp.Analysis.Types.Type) : Expr =
                                  match Fpp.Analysis.Types.prune t with
                                  | Fpp.Analysis.Types.TCon (("int" | "int16" | "uint16" | "uint32" | "byte" | "sbyte" | "char" | "bool" | "nativeint"), _) -> ELit (LInt "0")
                                  | Fpp.Analysis.Types.TCon (("int64" | "uint64"), _) -> ELit (LInt "0L")
                                  | Fpp.Analysis.Types.TCon ("float", _) -> ELit (LFloat "0.0")
                                  | Fpp.Analysis.Types.TCon (("float32" | "float16"), _) -> ELit (LFloat "0.0f")
                                  | _ -> ELit LNull
                              let zfields =
                                  dictPairs fieldsTable
                                  |> List.choose (fun (k, fi) ->
                                      if fi.TypeName = core && fi.DefKey.IsNone && not fi.IsStatic
                                         && k.StartsWith (core + ".") && not (k.Contains "#") then
                                          Some (k.Substring (core.Length + 1), zeroOf fi.FieldType)
                                      else None)
                              let zfields =
                                  if not (List.isEmpty zfields) then zfields
                                  else
                                      // a class-shaped struct: its storage is
                                      // the constructor's parameters
                                      match dictTryFind structCtorFields core with
                                      | Some fs -> fs |> List.map (fun fn -> fn, ELit LNull)
                                      | None -> []
                              if List.isEmpty zfields then EArrayCreate (nm, cn, EUnknown "$zero")
                              else EArrayCreate (nm, cn, ERecord (nm, zfields))
                          else
                              // the zero value is per-representation, so the
                              // marker survives to the emitter, which knows it
                              EArrayCreate (nm, cn, EUnknown "$zero")
                      | (EVar (bv, _) | EVarI (bv, _, _)), [ cn; cv ] when bv.Name = "create" && bv.Path = "(builtin)" ->
                          let nm =
                              match dictTryFind arrKinds (offsetOf n) with
                              | Some x -> x
                              | None -> ""
                          EArrayCreate (nm, cn, cv)
                      // System.Object.ReferenceEquals(a, b): the identity
                      // primitive, however the namespace is spelled
                      | EField (EField (EUnknown "System", "Object", _), "ReferenceEquals", _), [ ETuple [ ra; rb ] ]
                      | EField (EUnknown "Object", "ReferenceEquals", _), [ ETuple [ ra; rb ] ]
                      | EField (EUnknown "obj", "ReferenceEquals", _), [ ETuple [ ra; rb ] ] ->
                          EApp (EUnknown "refEq", [ ra; rb ])
                      // `obj.Equals (a, b)` is .NET's STRUCTURAL comparison,
                      // which is what `=` already means here — including on
                      // arrays, where both compare by reference
                      | EField (EField (EUnknown "System", "Object", _), "Equals", _), [ ETuple [ ra; rb ] ]
                      | EField (EUnknown "Object", "Equals", _), [ ETuple [ ra; rb ] ]
                      | EField (EUnknown "obj", "Equals", _), [ ETuple [ ra; rb ] ] ->
                          EPrim ("=", [ ra; rb ])
                      | EField (EUnknown "Array", "create", _), [ cn; cv ] ->
                          let nm =
                              match dictTryFind arrKinds (offsetOf n) with
                              | Some x -> x
                              | None -> ""
                          EArrayCreate (nm, cn, cv)
                      | ECtor (cn, cs, []), _ when not (List.isEmpty loweredArgs) -> ECtor (cn, cs, loweredArgs)
                      | _ -> EApp (f, loweredArgs))
                 | [] -> note (offsetOf n) "empty application")
            // `a +++ b` where `+++` is a BINDING, not a builtin: resolution
            // bound the operator token, so this is an ordinary call
            | BinaryExpr when
                    (match tokensOf n with
                     | [ op ] ->
                         // A user's LET-BOUND operator shadows the built-in
                         // one, as it does in F#. The built-ins are themselves
                         // registered as DefLet (from the synthetic
                         // `(builtin)` source) so that `1 +++ 2` and `1 + 2`
                         // resolve alike — binding a use to one of THOSE would
                         // call a definition with no body, which is why this
                         // used to refuse every operator that has a class.
                         // Judge the definition's ORIGIN instead.
                         let userLet =
                             match dictTryFind useDefs op.Offset with
                             | Some d -> d.Path <> Fpp.Analysis.Classes.builtinPath
                             | None -> false
                         userLet
                         || ((dictTryFind memberSites op.Offset).IsSome
                             && (Fpp.Analysis.Classes.operatorClass op.Text).IsNone)
                     | _ -> false) ->
                (match nodesOf n, tokensOf n with
                 | [ l; r ], [ op ] ->
                     (match dictTryFind useDefs op.Offset with
                      | Some d -> EApp (memberFn op d, [ lowerExpr (GNode l); lowerExpr (GNode r) ])
                      | None ->
                          // a CUSTOM OPERATOR MEMBER: inference put the
                          // owning type in memberSites; the member is named
                          // `(op)` and F#'s spelling takes one TUPLE
                          let mt = { op with Text = "(" + op.Text + ")" }
                          (match memberAt mt with
                           | Some (owner, d) ->
                               let tupled =
                                   match dictTryFind fieldsTable (owner + "." + mt.Text) with
                                   | Some fi ->
                                       (match prune fi.FieldType with
                                        | TFun (dm, _) ->
                                            (match prune dm with TTuple [ _; _ ] -> true | _ -> false)
                                        | _ -> false)
                                   | None -> false
                               let args = [ lowerExpr (GNode l); lowerExpr (GNode r) ]
                               if tupled then EApp (memberFn mt d, [ ETuple args ])
                               else EApp (memberFn mt d, args)
                           | None -> note (offsetOf n) "operator"))
                 | _ -> note (offsetOf n) "operator shape")
            | BinaryExpr ->
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind), tokensOf n with
                 // `a.[lo..]` — an OPEN range keeps its lower bound and no
                 // upper one; the index site reads it back and fills the
                 // array's own edge in
                 | [ l ], [ op ] when op.Text = ".." -> EPrim ("..", [ lowerExpr (GNode l) ])
                 | [ l; r ], [ op ] ->
                     (match op.Text with
                      // `:=` is `<-` through a ref CELL: inference already
                      // marked an ident target whose type is ByRefCell (the
                      // byrefTarget path below), so the same lowering serves
                      | "<-" | ":=" ->
                          // `recv.[i] <- v` calls the indexer's setter, bound
                          // at the bracket's synthetic offset. Decided FIRST:
                          // the property path keys on the last identifier in
                          // the target, which for an index target is part of
                          // the index expression
                          let indexSetter =
                              match nodesOf l with
                              | [ recv; ix ] when l.NodeKind = DotExpr && ix.NodeKind = ListExpr ->
                                  (match Green.tokens (GNode ix) |> List.tryHead with
                                   | Some br ->
                                       let t = indexerTok 70000000 "set_Item" br
                                       (match memberAt t, nodesOf ix |> List.filter (fun m -> isExprish m.NodeKind) with
                                        | Some (_, d), [ i ] ->
                                            Some (memberFn t d, lowerExpr (GNode recv), lowerExpr (GNode i))
                                        | _ -> None)
                                   | None -> None)
                              | _ -> None
                          // `recv.P <- v` calls the property's setter
                          let propSetter =
                              if l.NodeKind <> DotExpr || indexSetter.IsSome then None
                              else
                                  match Green.tokens (GNode l) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                                  | Some t ->
                                      (match dictTryFind memberSites t.Offset with
                                       | Some owner ->
                                           // inference's table first, as in memberAt:
                                           // it is keyed by the DECORATED owner, and
                                           // the resolver's index is not
                                           let sd =
                                               match dictTryFind fieldsTable (owner + ".set_" + t.Text) with
                                               | Some fi when fi.DefKey.IsSome ->
                                                   let dp, doff = fi.DefKey.Value
                                                   Some ({ Name = "set_" + t.Text
                                                           Kind = Resolve.DefMember
                                                           Path = dp; Offset = doff
                                                           Length = strLen t.Text
                                                           Access = 0 } : Resolve.Definition)
                                               | _ -> dictTryFind memberIndex (owner + ".set_" + t.Text)
                                           (match sd with
                                            | Some sd ->
                                                (match nodesOf l |> List.tryHead with
                                                 | Some recv -> Some (sd, lowerExpr (GNode recv))
                                                 | None -> None)
                                            | None -> None)
                                       | None -> None)
                                  | None -> None
                          // `p <- v` where p is a BYREF parameter: the store
                          // goes into the cell, which inference marked by
                          // recording the target's owner
                          let byrefTarget =
                              if l.NodeKind <> IdentExpr then None
                              else
                                  match Green.tokens (GNode l) |> List.tryFind (fun t -> t.Kind = Ident) with
                                  | Some t when (dictTryFind fieldOwners t.Offset) = Some "ByRefCell" ->
                                      (match lowerExpr (GNode l) with
                                       | EVar (v, sch) -> Some (EVar (v, sch))
                                       | _ -> None)
                                  | _ -> None
                          (match byrefTarget with
                           | Some cell ->
                               let rv = lowerExpr (GNode r)
                               EIf (ETypeTest ("ByRefView", cell),
                                    EApp (EField (cell, "Set", "ByRefView"), [ rv ]),
                                    EFieldSet (cell, "Value", "ByRefCell", rv))
                           // `:=` on anything else — a field, an element, a
                           // call — is a store INTO the cell the target
                           // evaluates to, never an assignment of the target
                           // itself. Falling through wrote the FIELD:
                           // `x.numCalls := 5` silently replaced the ref.
                           | None when op.Text = ":=" ->
                               EFieldSet (lowerExpr (GNode l), "Value", "ByRefCell", lowerExpr (GNode r))
                           | None ->
                          match indexSetter with
                           | Some (fn, recv, i) -> EApp (fn, [ recv; i; lowerExpr (GNode r) ])
                           | None ->
                          match propSetter with
                           | Some (sd, recv) ->
                               // an interface's settable property has no
                               // body to call — the write dispatches through
                               // the vtable like the read does
                               (match Green.tokens (GNode l) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                                | Some pt when
                                        not (isStaticUse l)
                                        && (match dictTryFind memberSites pt.Offset with
                                            | Some owner ->
                                                (match dictTryFind ifaces owner with
                                                 | Some ms -> ms |> List.exists (fun (mn, _) -> mn = pt.Text)
                                                 | None -> false)
                                            | None -> false) ->
                                    let owner = (dictTryFind memberSites pt.Offset).Value
                                    EIfaceCall (owner, "set_" + pt.Text, recv, [ lowerExpr (GNode r) ])
                                | _ -> EApp (EVar (varIdOf sd, schemeOf sd), [ recv; lowerExpr (GNode r) ]))
                           | None ->
                          // `dst.[lo..hi] <- src` has to be seen BEFORE the
                          // target is lowered: lowering it reads the slice,
                          // and a read is not a place to write to
                          match sliceTargetOf l with
                           | Some (nm, arrNode, lo, hi) ->
                               sliceWrite (offsetOf n) nm (lowerExpr (GNode arrNode))
                                          (lowerExpr (GNode lo)) (lowerExpr (GNode hi))
                                          (lowerExpr (GNode r))
                           | None ->
                          match lowerExpr (GNode l) with
                           // EVarI too: a generic class' `static let` carries
                           // the class' parameters, so its name lowers WITH an
                           // instantiation. The write targets the same binding
                           // — Link redirects it to the stamp from the
                           // enclosing body's substitution, which is the only
                           // sound source for it anyway.
                           | EVar (v, _) | EVarI (v, _, _) -> EAssign (v, lowerExpr (GNode r))
                           | EIndex (nm, a, i) -> EIndexSet (nm, a, i, lowerExpr (GNode r))
                           | EField (recv, fname, owner) -> EFieldSet (recv, fname, owner, lowerExpr (GNode r))
                           // a member writing class `let mutable` state: the
                           // field holds the cell, the write goes INTO it
                           | EApp (EUnknown "$cellget", [ fld ]) ->
                               EApp (EUnknown "$cellset", [ fld; lowerExpr (GNode r) ])
                           | _ -> note (offsetOf n) "assignment target")
                      | "|>" ->
                          // `x |> unbox<T>` pipes into a TYPE-LEVEL identity;
                          // as a value it would import a host function that
                          // does not exist. Checked on the SYNTAX: the
                          // type-applied head lowers to shapes that vary
                          let identityFn =
                              match Green.tokens (GNode r) |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead with
                              | Some t -> t.Text = "box" || t.Text = "unbox"
                              | None -> false
                          if identityFn then lowerExpr (GNode l)
                          else EApp (lowerExpr (GNode r), [ lowerExpr (GNode l) ])
                      | "<|" -> EApp (lowerExpr (GNode l), [ lowerExpr (GNode r) ])
                      | "||>" | "|||>" ->
                          // `(a, b) ||> f` is `f a b`; a non-literal tuple
                          // binds once and its elements are read out
                          let f = lowerExpr (GNode r)
                          (match lowerExpr (GNode l) with
                           | ETuple xs when (op.Text = "||>" && xs.Length = 2) || (op.Text = "|||>" && xs.Length = 3) ->
                               EApp (f, xs)
                           | lv ->
                               let arity = if op.Text = "||>" then 2 else 3
                               let tmp = { Path = synPath; Offset = offsetOf n + 670000; Name = "_pp" }
                               let sch = mono (TCon ("?", []))
                               let binders =
                                   List.init arity (fun i ->
                                       { Path = path; Offset = offsetOf n + 670001 + i; Name = "_p" + string i })
                               ELet (false, tmp, sch, lv,
                                     EMatch (EVar (tmp, sch),
                                             [ PTuple (binders |> List.map (fun b -> PVar (b, sch))), None,
                                               EApp (f, binders |> List.map (fun b -> EVar (b, sch))) ])))
                      | ".." ->
                          // the element rides the op string ("..@int64"), so
                          // the consumers — for-loops, slices, list/value
                          // ranges — can specialize without a token
                          let elem =
                              match dictTryFind instSites op.Offset with
                              | Some [ e ] when e <> "" -> "@" + e
                              | _ -> ""
                          EPrim (".." + elem, [ lowerExpr (GNode l); lowerExpr (GNode r) ])
                      // f >> g  ==  fun x -> g (f x)   (and << the other way)
                      | ">>" | "<<" ->
                          let first, second =
                              if op.Text = ">>" then lowerExpr (GNode l), lowerExpr (GNode r)
                              else lowerExpr (GNode r), lowerExpr (GNode l)
                          let arg = { Path = synPath; Offset = offsetOf n + 660000; Name = "_cx" }
                          let sch = mono (TCon ("?", []))
                          ELam ([ arg, sch ], EApp (second, [ EApp (first, [ EVar (arg, sch) ]) ]))
                      | _ ->
                          // typed prims: inference resolved the operand kind
                          // (equality stays unsuffixed — structural $equal)
                          let suffixable =
                              List.contains op.Text
                                  [ "+"; "-"; "*"; "/"; "%"; "<"; ">"; "<="; ">="
                                    // unsigned shifts/division differ from signed
                                    ">>>"; "&&&"; "|||"; "^^^"; "<<<" ]
                          let suffix =
                              if not suffixable then
                                  // EQUALITY types too, where the operand kind
                                  // resolved: a scalar or string `=` compiles
                                  // to the machine instruction (or a byte
                                  // compare) instead of structural $equal.
                                  // Halves must not fall through either:
                                  // comparing the i31 BIT PATTERN makes
                                  // -0.0h <> 0.0h and nan_h = nan_h
                                  if op.Text = "=" || op.Text = "<>" then
                                      match dictTryFind opKinds op.Offset with
                                      | Some "h" -> "h"
                                      | Some "t" -> "t"
                                      | Some "l" -> "l"
                                      | Some "f" -> "f"
                                      | Some "s" -> "s"
                                      | Some "w" | Some "b" | Some "c" | Some "i" -> "i"
                                      | _ ->
                                          match dictTryFind opTypes op.Offset with
                                          | Some "int" | Some "bool" | Some "char" -> "i"
                                          // a type variable or user type:
                                          // resolved after stamping, exactly
                                          // like the arithmetic suffixes —
                                          // this is what specializes the
                                          // GENERIC dict probe's key compare
                                          | Some t when t <> "" -> "@" + t
                                          | _ -> ""
                                  else ""
                              else
                                  match dictTryFind opKinds op.Offset with
                                  // bool and char exist for conversions and
                                  // print only; as operands they are ints
                                  | Some "b" | Some "c" | Some "i" -> ""
                                  | Some k -> k
                                  | None ->
                                      // no primitive kind: either a type
                                      // variable of the enclosing binding, or
                                      // a type whose instance carries a body.
                                      // Both are named, and resolved after
                                      // monomorphization has made them
                                      // concrete.
                                      match dictTryFind opTypes op.Offset with
                                      | Some t when t <> "" && t <> "int" && t <> "char" && t <> "bool" ->
                                          "@" + t
                                      | _ -> ""
                          // an operator whose instance has a body is an
                          // ordinary call to that body
                          match dictTryFind classUses op.Offset with
                          | Some im ->
                              let call =
                                  // a `static member (+)` body takes ONE
                                  // tuple where class syntax curries
                                  if im.MTupled then
                                      EApp (classRef im, [ ETuple [ lowerExpr (GNode l); lowerExpr (GNode r) ] ])
                                  else
                                      EApp (classRef im, [ lowerExpr (GNode l); lowerExpr (GNode r) ])
                              // ordering has ONE operation: the predicates are
                              // notation for a test on its result
                              // the four ordering operators are a PARTIAL
                              // order (see Link's copy of this rewrite): mark
                              // them so the backend answers false when the
                              // comparison walk met a NaN
                              if im.MName = "compare" || im.MName.StartsWith "$ordD@" then
                                  match op.Text with
                                  | "<" | ">" | "<=" | ">=" -> EApp (EUnknown ("$per:" + op.Text), [ call ])
                                  | _ -> EPrim (op.Text, [ call; ELit (LInt "0") ])
                              else call
                          | None ->
                              narrowWrap op.Text op.Offset
                                  (EPrim (op.Text + suffix, [ lowerExpr (GNode l); lowerExpr (GNode r) ])))
                 | _ -> note (offsetOf n) "operator shape")
            | PrefixExpr when (match tokensOf n |> List.tryHead with
                               | Some t -> t.Kind = Keyword && t.Text = "yield"
                               | None -> false) && compAcc.IsSome ->
                let acc = compAcc.Value
                let bang = tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = "!")
                let value =
                    match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                    | [ e ] -> lowerExpr (GNode e)
                    | _ -> ELit LUnit
                if not bang then
                    // the accumulator is built REVERSED and turned around once
                    EAssign (acc, EPrim ("::", [ value; EVar (acc, anonScheme) ]))
                else
                    // `yield!` splices a list: walk it and push each element,
                    // which keeps the single reversal at the end correct
                    let off = offsetOf n
                    let rv = { Path = path; Offset = off + 16000000; Name = "_yrest" }
                    let hv = { Path = path; Offset = off + 17000000; Name = "_yh" }
                    let tv = { Path = path; Offset = off + 18000000; Name = "_yt" }
                    let notNull (e : Expr) =
                        EIf (EApp (EUnknown "isNull", [ e ]), ELit (LBool false), ELit (LBool true))
                    ELet (false, rv, anonScheme, value,
                      EWhile (notNull (EVar (rv, anonScheme)),
                        EMatch (EVar (rv, anonScheme),
                          [ PCons (PVar (hv, anonScheme), PVar (tv, anonScheme)), None,
                              // REBUILT FROM THE SOURCE CELL, not from a bare
                              // head: `hv` is a synthesized binder with no
                              // type, so a `::` over it classifies its head as
                              // a REFERENCE and a raw int element ends up in a
                              // slot the collector follows. `$conslike` takes
                              // the source cell's own tid, which already
                              // records what its head is.
                              ESeq [ EAssign (acc, EPrim ("$conslike", [ EVar (rv, anonScheme); EVar (acc, anonScheme) ]))
                                     EAssign (rv, EVar (tv, anonScheme)) ]
                            PWild, None, ELit LUnit ])))
            | PrefixExpr ->
                (match tokensOf n |> List.tryHead, nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 // `&x`. Forwarding a byref parameter hands the SAME cell on;
                 // taking the address of a LOCATION leaves a marker that
                 // `fixAddrs` turns into copy-in/copy-out around the call.
                 | Some op, [ a ] when op.Text = "&" ->
                     let lowered = lowerExpr (GNode a)
                     (match dictTryFind fieldOwners op.Offset with
                      | Some "ByRefCell" -> lowered
                      | _ -> EApp (EUnknown "$addr", [ lowered ]))
                 // `!x` dereferences a ref cell (`(!) : 'a ref -> 'a`); the
                 // prefix fell through to the bare operand before, so the
                 // CELL POINTER came out where the value should
                 | Some op, [ a ] when op.Text = "!" ->
                     EField (lowerExpr (GNode a), "Value", "ByRefCell")
                 | Some op, [] when op.Text = "not" ->
                     // the function, not the operation: `f >> not`
                     let bsch = mono (TCon ("bool", []))
                     let v = { Path = path; Offset = 96000000 + op.Offset; Name = "_notArg" }
                     ELam ([ v, bsch ], EPrim ("unot", [ EVar (v, bsch) ]))
                 | Some op, [ a ] when op.Text = "assert" ->
                     EIf (lowerExpr (GNode a), ELit LUnit,
                          EApp (EUnknown "failwith", [ ELit (LString "\"assertion failed\"") ]))
                 | Some op, [ a ] when op.Text = "-" || op.Text = "not" || op.Text = "~~~" ->
                     let suffix =
                         match dictTryFind opKinds op.Offset with
                         | Some "b" | Some "c" | Some "i" -> ""
                         | Some k -> k
                         | None ->
                             // as for a binary operator: a type variable or a
                             // user instance, both resolved after stamping
                             match dictTryFind opTypes op.Offset with
                             | Some t when t <> "" && t <> "int" && t <> "char" && t <> "bool" -> "@" + t
                             | _ -> ""
                     match dictTryFind classUses op.Offset with
                     | Some im ->
                         EApp (classRef im, [ lowerExpr (GNode a) ])
                     | None -> EPrim ("u" + op.Text + suffix, [ lowerExpr (GNode a) ])
                 | Some op, [] when (litOf op).IsSome -> ELit (litOf op).Value
                 | _, [ a ] -> lowerExpr (GNode a)
                 | _ ->
                     // negative literal: [-; lit] as tokens
                     (match tokensOf n with
                      | [ m; l ] when m.Text = "-" && (litOf l).IsSome ->
                          (match litOf l with
                           | Some (LInt s) -> ELit (LInt ("-" + s))
                           | Some (LFloat s) -> ELit (LFloat ("-" + s))
                           | _ -> note (offsetOf n) "prefix")
                      | _ -> note (offsetOf n) "prefix"))
            | QuoteExpr ->
                // The body was type checked in place; what survives to run time
                // is the code AS A TREE. A splice contributes the Code value it
                // denotes — a subtree, not text — so nothing is re-parsed and
                // composition cannot be reinterpreted by precedence.
                let str (t : string) = ELit (LString ("\"" + t.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\""))
                // a case with several payload fields takes them as ONE tuple
                let ctor (name : string) (args : Expr list) =
                    match args with
                    | [] | [ _ ] -> ECtor (name, mono (TCon ("CodeTree", [])), args)
                    | many -> ECtor (name, mono (TCon ("CodeTree", [])), [ ETuple many ])
                // HYGIENE: every binder inside a quotation is renamed to a name
                // unique to this quotation site, and references to it inside
                // the same quotation follow the rename. A spliced tree brings
                // its own free names, which therefore cannot be captured by a
                // binder that happens to share their spelling.
                let renames = dictNew<string, string> ()
                let fresh (nm : string) (off : int) =
                    // `_q` and not `#`: a renamed binder has to stay a legal
                    // identifier, or rendered code would not parse back
                    let unique = nm + "_q" + string off
                    dictSet renames nm unique
                    unique
                let seen (nm : string) =
                    match dictTryFind renames nm with
                    | Some u -> u
                    | None -> nm
                let rec quote (m : GreenNode) : Expr =
                    let kids = nodesOf m |> List.filter (fun x -> isExprish x.NodeKind)
                    match m.NodeKind with
                    | SpliceExpr ->
                        // the spliced value is a typed handle; its TREE goes in
                        (match kids with
                         | inner :: _ -> EField (lowerExpr (GNode inner), "Raw", "Code")
                         | [] -> note (offsetOf m) "empty splice")
                    | ParenExpr ->
                        (match kids with
                         | inner :: _ -> quote inner
                         | [] -> note (offsetOf m) "empty parentheses in a quotation")
                    | LiteralExpr ->
                        (match tokensOf m |> List.tryHead with
                         | Some t when t.Kind = IntLit -> ctor "CInt" [ ELit (LInt t.Text) ]
                         | Some t when t.Kind = StringLit -> ctor "CStr" [ ELit (LString t.Text) ]
                         | Some t when t.Text = "true" -> ctor "CBool" [ ELit (LBool true) ]
                         | Some t when t.Text = "false" -> ctor "CBool" [ ELit (LBool false) ]
                         | _ -> note (offsetOf m) "literal not quotable")
                    | IdentExpr ->
                        (match tokensOf m |> List.tryHead with
                         | Some t -> ctor "CName" [ str (seen t.Text) ]
                         | None -> note (offsetOf m) "name not quotable")
                    | BinaryExpr ->
                        let op = tokensOf m |> List.tryFind (fun t -> t.Kind = Operator)
                        (match op, kids with
                         | Some o, [ l; r ] -> ctor "CBin" [ str o.Text; quote l; quote r ]
                         | _ -> note (offsetOf m) "operator not quotable")
                    | AppExpr ->
                        (match kids with
                         | f :: args -> ctor "CApp" [ quote f; EListLit (List.map quote args) ]
                         | [] -> note (offsetOf m) "empty application")
                    | IfExpr ->
                        (match kids with
                         | [ c; t; e ] -> ctor "CIf" [ quote c; quote t; quote e ]
                         | _ -> note (offsetOf m) "an `if` in a quotation needs an `else`")
                    | MemberDecl ->
                        // `<@ member x.Bla (a : %t) : %r = ... @>`
                        let idents = Green.tokens (GNode m) |> List.filter (fun t -> t.Kind = Ident)
                        let pats =
                            nodesOf m |> List.filter (fun x -> x.NodeKind = IdentPat || x.NodeKind = ParenPat)
                        let value = nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) |> List.tryLast
                        let retTy = nodesOf m |> List.filter (fun x -> isTypeKind x.NodeKind) |> List.tryHead
                        let nameOf (x : GreenNode) =
                            match Green.tokens (GNode x) |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead with
                            | Some t -> t.Text
                            | None -> "_"
                        // `member x.Bla` — the receiver, then the member name
                        (match idents, value with
                         | selfTok :: nameTok :: _, Some v ->
                             let ps =
                                 pats
                                 |> List.map (fun x ->
                                     let ty = nodesOf x |> List.filter (fun y -> isTypeKind y.NodeKind) |> List.tryHead
                                     ETuple [ str (fresh (nameOf x) (offsetOf x)); quoteTy ty ])
                             ctor "CDMember"
                                 [ str selfTok.Text; str nameTok.Text; EListLit ps; quoteTy retTy; quote v ]
                         | _ -> note (offsetOf m) "member quotation needs a receiver, a name and a body")
                    | TypeDecl ->
                        // `<@ type R = { X : %t } @>`
                        let nameTok = Green.tokens (GNode m) |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead
                        let fields =
                            nodesOf m
                            |> List.filter (fun x -> x.NodeKind = RecordRepr)
                            |> List.collect nodesOf
                            |> List.filter (fun x -> x.NodeKind = RecordField)
                            |> List.map (fun f ->
                                let fn =
                                    match tokensOf f |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead with
                                    | Some t -> t.Text
                                    | None -> "_"
                                let ft = nodesOf f |> List.filter (fun y -> isTypeKind y.NodeKind) |> List.tryHead
                                ETuple [ str fn; quoteTy ft ])
                        (match nameTok with
                         | Some nt when not (List.isEmpty fields) ->
                             ctor "CDRecord" [ str nt.Text; EListLit fields ]
                         | _ -> note (offsetOf m) "only a record type can be quoted so far")
                    | LetDecl ->
                        // a quotation whose whole body is a `let` is a
                        // DECLARATION quote: `<@ let f (x : %t) : %r = ... @>`
                        let pats =
                            nodesOf m
                            |> List.filter (fun x -> x.NodeKind = IdentPat || x.NodeKind = ParenPat)
                        let value = nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) |> List.tryLast
                        // a bare type child is the RETURN annotation
                        let retTy =
                            nodesOf m |> List.filter (fun x -> isTypeKind x.NodeKind) |> List.tryHead
                        (match pats, value with
                         | nameNode :: paramNodes, Some v ->
                             let nameOf (x : GreenNode) =
                                 match Green.tokens (GNode x) |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead with
                                 | Some t -> t.Text
                                 | None -> "_"
                             let ps =
                                 paramNodes
                                 |> List.map (fun x ->
                                     let ty =
                                         nodesOf x |> List.filter (fun y -> isTypeKind y.NodeKind) |> List.tryHead
                                     ETuple [ str (fresh (nameOf x) (offsetOf x)); quoteTy ty ])
                             ctor "CDLet" [ str (nameOf nameNode); EListLit ps; quoteTy retTy; quote v ]
                         | _ -> note (offsetOf m) "declaration quotation must bind a name")
                    | BlockExpr ->
                        // `let n = v` then the rest
                        (match nodesOf m with
                         | d :: rest when d.NodeKind = LetDecl && (rest |> List.exists (fun x -> isExprish x.NodeKind)) ->
                             let nameTok =
                                 nodesOf d
                                 |> List.tryFind (fun x -> x.NodeKind = IdentPat)
                                 |> Option.bind (fun x -> tokensOf x |> List.tryHead)
                             let value = nodesOf d |> List.filter (fun x -> isExprish x.NodeKind) |> List.tryLast
                             let body = rest |> List.filter (fun x -> isExprish x.NodeKind) |> List.tryHead
                             (match nameTok, value, body with
                              | Some nt, Some v, Some b ->
                                  // the value cannot see the binder; the body can
                                  let qv = quote v
                                  let unique = fresh nt.Text nt.Offset
                                  ctor "CLet" [ str unique; qv; quote b ]
                              | _ -> note (offsetOf m) "let in a quotation must bind a name to a value")
                         | [ only ] when only.NodeKind = LetDecl -> quote only
                         | inner :: _ when isExprish inner.NodeKind -> quote inner
                         | _ -> note (offsetOf m) "block not quotable")
                    | TupleExpr -> ctor "CTuple" [ EListLit (List.map quote kids) ]
                    | ListExpr ->
                        // items arrive wrapped in a BlockExpr when separated
                        let items =
                            match kids with
                            | [ single ] when single.NodeKind = BlockExpr ->
                                nodesOf single |> List.filter (fun x -> isExprish x.NodeKind)
                            | other -> other
                        ctor "CList" [ EListLit (List.map quote items) ]
                    | LambdaExpr ->
                        let ps =
                            nodesOf m
                            |> List.filter (fun x -> x.NodeKind = IdentPat)
                            |> List.map (fun x ->
                                match tokensOf x |> List.tryHead with
                                | Some t -> str (fresh t.Text t.Offset)
                                | None -> str "_")
                        (match List.tryLast kids with
                         | Some body -> ctor "CLam" [ EListLit ps; quote body ]
                         | None -> note (offsetOf m) "lambda without a body")
                    | DotExpr ->
                        let fieldTok = tokensOf m |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
                        (match kids, fieldTok with
                         | recv :: _, Some ft -> ctor "CField" [ quote recv; str ft.Text ]
                         | _ -> note (offsetOf m) "field access not quotable")
                    | MatchExpr ->
                        let clauses = nodesOf m |> List.filter (fun x -> x.NodeKind = MatchClause)
                        (match kids with
                         | scrut :: _ ->
                             let arms =
                                 clauses
                                 |> List.map (fun cl ->
                                     let pat = nodesOf cl |> List.tryFind (fun x -> isPatKind x.NodeKind)
                                     let body = nodesOf cl |> List.filter (fun x -> isExprish x.NodeKind) |> List.tryLast
                                     match pat, body with
                                     | Some p, Some b -> ETuple [ quotePat p; quote b ]
                                     | _ -> note (offsetOf cl) "match clause not quotable")
                             ctor "CMatch" [ quote scrut; EListLit arms ]
                         | [] -> note (offsetOf m) "match without a scrutinee")
                    | k -> note (offsetOf m) ("not quotable in <@ @>: " + string k)
                and quoteTy (t : GreenNode option) : Expr =
                    let tctor (name : string) (args : Expr list) =
                        match args with
                        | [] | [ _ ] -> ECtor (name, mono (TCon ("QTy", [])), args)
                        | many -> ECtor (name, mono (TCon ("QTy", [])), [ ETuple many ])
                    match t with
                    | None -> tctor "QTyName" [ str "" ]
                    | Some m ->
                        match m.NodeKind with
                        // `%t` — the spliced value IS the type
                        | SpliceType ->
                            (match nodesOf m |> List.tryFind (fun x -> x.NodeKind = IdentExpr) with
                             | Some idn -> lowerExpr (GNode idn)
                             | None -> note (offsetOf m) "empty type splice")
                        | AppType ->
                            let head =
                                nodesOf m
                                |> List.tryHead
                                |> Option.bind (fun h -> Green.tokens (GNode h) |> List.filter (fun tk -> tk.Kind = Ident) |> List.tryLast)
                            let args = nodesOf m |> List.skip (min 1 (List.length (nodesOf m)))
                            (match head with
                             | Some h ->
                                 tctor "QTyApp" [ str h.Text; EListLit (args |> List.map (fun a -> quoteTy (Some a))) ]
                             | None -> note (offsetOf m) "type not quotable")
                        | _ ->
                            (match Green.tokens (GNode m) |> List.filter (fun tk -> tk.Kind = Ident) |> List.tryLast with
                             | Some tk -> tctor "QTyName" [ str tk.Text ]
                             | None -> note (offsetOf m) "type not quotable")

                and quotePat (m : GreenNode) : Expr =
                    let pctor (name : string) (args : Expr list) =
                        match args with
                        | [] | [ _ ] -> ECtor (name, mono (TCon ("QPat", [])), args)
                        | many -> ECtor (name, mono (TCon ("QPat", [])), [ ETuple many ])
                    match m.NodeKind with
                    // `%p` — the spliced value IS the pattern
                    | SplicePat ->
                        (match nodesOf m |> List.tryFind (fun x -> x.NodeKind = IdentExpr) with
                         | Some idn -> lowerExpr (GNode idn)
                         | None -> note (offsetOf m) "empty pattern splice")
                    | WildcardPat -> pctor "QWild" []
                    | ParenPat ->
                        (match nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind) with
                         | inner :: _ -> quotePat inner
                         | [] -> note (offsetOf m) "empty pattern")
                    | LiteralPat ->
                        (match tokensOf m |> List.tryHead with
                         | Some t when t.Kind = IntLit -> pctor "QInt" [ ELit (LInt t.Text) ]
                         | _ -> note (offsetOf m) "literal pattern not quotable")
                    | IdentPat ->
                        (match tokensOf m |> List.tryHead with
                         // upper case names a case, lower case binds
                         | Some t when t.Text.Length > 0 && System.Char.IsUpper t.Text.[0] ->
                             pctor "QCase" [ str t.Text; EListLit [] ]
                         | Some t -> pctor "QVar" [ str (fresh t.Text t.Offset) ]
                         | None -> note (offsetOf m) "pattern not quotable")
                    | AppPat ->
                        (match nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind) with
                         | head :: args ->
                             let name =
                                 match tokensOf head |> List.tryHead with
                                 | Some t -> t.Text
                                 | None -> "?"
                             pctor "QCase" [ str name; EListLit (List.map quotePat args) ]
                         | [] -> note (offsetOf m) "empty constructor pattern")
                    | k -> note (offsetOf m) ("pattern not quotable in <@ @>: " + string k)
                // the quotation itself is the typed handle over that tree
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | body :: _ -> ERecord ("Code", [ "Raw", quote body ])
                 | [] -> note (offsetOf n) "empty quotation")
            | ParenExpr ->
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [] when (Green.tokens (GNode n) |> List.exists (fun t -> t.Kind = Operator && t.Text <> ":")) ->
                     // operator section `(+)`: a lambda over the infix use,
                     // with the same suffix/class resolution an infix
                     // occurrence would get at this offset
                     let op = Green.tokens (GNode n) |> List.find (fun t -> t.Kind = Operator && t.Text <> ":")
                     let va = { Path = synPath; Offset = offsetOf n + 610000; Name = "_opl" }
                     let vb = { Path = synPath; Offset = offsetOf n + 610001; Name = "_opr" }
                     let sch = mono (TCon ("?", []))
                     let la = EVar (va, sch)
                     let lb = EVar (vb, sch)
                     let suffixable =
                         List.contains op.Text
                             [ "+"; "-"; "*"; "/"; "%"; "<"; ">"; "<="; ">="
                               ">>>"; "&&&"; "|||"; "^^^"; "<<<" ]
                     let suffix =
                         if not suffixable then ""
                         else
                             match dictTryFind opKinds op.Offset with
                             | Some "b" | Some "c" | Some "i" -> ""
                             | Some k -> k
                             | None ->
                                 match dictTryFind opTypes op.Offset with
                                 | Some t when t <> "" && t <> "int" && t <> "char" && t <> "bool" -> "@" + t
                                 | _ -> ""
                     let body =
                         // a USER-DEFINED operator is an ordinary binding, and
                         // `(++)` names it — the same resolution an infix use
                         // gets. Without this the section fell through to
                         // EPrim, which has no primitive of that name: `(++) 1
                         // 2` answered 1 while `1 ++ 2` answered correctly.
                         // A BUILT-IN keeps the primitive: it is registered as
                         // a DefLet too, but has no body to call.
                         match dictTryFind useDefs op.Offset with
                         | Some d when d.Path <> Fpp.Analysis.Classes.builtinPath ->
                             EApp (memberFn op d, [ la; lb ])
                         | _ ->
                         match dictTryFind classUses op.Offset with
                         | Some im ->
                             let call = EApp (classRef im, [ la; lb ])
                             if im.MName = "compare" || im.MName.StartsWith "$ordD@" then
                                 match op.Text with
                                 | "<" | ">" | "<=" | ">=" -> EApp (EUnknown ("$per:" + op.Text), [ call ])
                                 | _ -> EPrim (op.Text, [ call; ELit (LInt "0") ])
                             else call
                         | None -> narrowWrap op.Text op.Offset (EPrim (op.Text + suffix, [ la; lb ]))
                     ELam ([ va, sch; vb, sch ], body)
                 | [] -> ELit LUnit
                 | [ one ] -> lowerExpr (GNode one)
                 | many -> ESeq (List.map (fun m -> lowerExpr (GNode m)) many))
            | TupleExpr ->
                // a comma expression the context coerced to a STRUCT tuple:
                // inference marked the instantiated name at the first token,
                // and building the boxed tuple here instead is a WRITE the
                // record-typed readers of the same value cannot survive
                let elems = nodesOf n |> List.filter (fun m -> isExprish m.NodeKind)
                (match Green.tokens (GNode n) |> List.tryHead |> Option.bind (fun t -> dictTryFind fieldOwners t.Offset) with
                 | Some o when o.StartsWith "StructTuple" ->
                     ERecord (o, elems |> List.mapi (fun i m -> "Item" + string (i + 1), lowerExpr (GNode m)))
                 | _ -> ETuple (elems |> List.map (fun m -> lowerExpr (GNode m))))
            | ListExpr ->
                // `[ for x in src -> e ]`: the loop's body is the element.
                // The loop itself lowers by the ordinary rules — range, cons
                // walk, indexed array or enumerator — with the body consing
                // onto an accumulator, which is then reversed.
                let arrowFor =
                    match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                    | [ f ] when f.NodeKind = ForExpr
                                 && (tokensOf f |> List.exists (fun t -> t.Kind = Operator && t.Text = "->")) -> Some f
                    | _ -> None
                // the STATEMENT form: `[ for ... do ... yield e ... ]`, with
                // the yields explicit and anywhere inside. Refused when the
                // body has no yield at all, because an IMPLICIT yield would
                // otherwise lower to a statement and silently produce []
                let hasYield =
                    let rec go (m : GreenNode) =
                        (m.NodeKind = PrefixExpr
                         && (match tokensOf m |> List.tryHead with
                             | Some t -> t.Kind = Keyword && t.Text = "yield"
                             | None -> false))
                        // a nested comprehension owns its own yields
                        || (m.NodeKind <> ListExpr && (nodesOf m |> List.exists go))
                    nodesOf n |> List.exists go
                let stmtFor =
                    // ANY yield-bearing body is the statement form — not
                    // just a single loop: `[ for .. do yield ..; yield x ]`
                    // mixes a loop with trailing yields, and requiring one
                    // ForExpr refused it ("not lowerable")
                    if hasYield && arrowFor.IsNone then
                        match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                        | [] -> None
                        | xs -> Some xs
                    else None
                // plain elements lower ONLY when no comprehension form
                // claimed the body — eager lowering here ran every yield's
                // inner expression a first, discarded time
                let items = vecNew<Expr> ()
                let mutable comprehension = false
                (if arrowFor.IsNone && stmtFor.IsNone then
                    // A BlockExpr under a list literal is the ELEMENT SEQUENCE:
                    // `[ "x"; "y" ]` is one BlockExpr whose children are the
                    // two elements, which is why this descends at all. But a
                    // `let` inside that block is a STATEMENT, not a separator —
                    // and a COMPUTATION EXPRESSION desugars to exactly that: the
                    // rewrite binds the builder to a temp
                    // (`let _ce500000000 = node`) and the block is the one
                    // element. Descending made the temp's `let` look like a
                    // comprehension form nothing can lower, so
                    // `[ node { "child" } ]` was rejected with "not lowerable:
                    // list comprehension" while the same CE standalone, in a
                    // tuple, as an argument, or merely PARENTHESISED all worked.
                    //
                    // `for` and `while` stay comprehension forms: those really
                    // are the shapes this list path does not implement.
                    let blockIsOneElement (m : GreenNode) =
                        nodesOf m |> List.exists (fun c -> c.NodeKind = LetDecl)
                    let rec add (m : GreenNode) =
                        if m.NodeKind = BlockExpr && not (blockIsOneElement m) then
                            nodesOf m |> List.iter add
                        elif m.NodeKind = ForExpr || m.NodeKind = WhileExpr || m.NodeKind = LetDecl then
                            // a `let` DIRECTLY under the brackets (`[ let z = 1
                            // in z ]`) is a different shape and a different gap:
                            // lowering it as an expression loses the binding
                            // ("unbound value 'z'"). It kept the comprehension
                            // error it always had rather than trading one
                            // failure for a worse one.
                            comprehension <- true
                        elif isExprish m.NodeKind then vecAdd items (lowerExpr (GNode m))
                    nodesOf n |> List.iter add)
                // `[ a .. b ]` — a range as a VALUE, not a loop source. Built
                // DOWNWARDS so the conses come out in order and nothing has to
                // be reversed; both ends are bound first, so each is evaluated
                // once.
                // `[ a .. s .. b ]` parses as a NESTED `..` — check it before
                // the two-part shape, whose pattern also matches the outer prim
                let stepItems =
                    match vecToList items with
                    | [ EPrim (rop1, [ EPrim (rop2, [ lo; st ]); hi ]) ] when
                          (rangeElem rop1).IsSome && (rangeElem rop2).IsSome ->
                        Some ((rangeElem rop1).Value, lo, st, hi)
                    | _ -> None
                let rangeItems =
                    match vecToList items with
                    | _ when stepItems.IsSome -> None
                    | [ EPrim (op2, [ lo; hi ]) ] when (rangeElem op2).IsSome -> Some ((rangeElem op2).Value, lo, hi)
                    | _ -> None
                match stepItems with
                | Some (el, lo, st, hi) -> rangeMaterializeStep el lo st hi
                | None ->
                match rangeItems with
                | Some (el, lo, hi) -> rangeMaterialize (offsetOf n) el lo hi
                | None ->
                match arrowFor with
                | Some f ->
                    let off = offsetOf n
                    let acc = { Path = path; Offset = off + 11000000; Name = "_acc" }
                    let restV = { Path = path; Offset = off + 12000000; Name = "_crest" }
                    let outV = { Path = path; Offset = off + 13000000; Name = "_cout" }
                    let hV = { Path = path; Offset = off + 14000000; Name = "_ch" }
                    let tV = { Path = path; Offset = off + 15000000; Name = "_ct" }
                    let anon = anonScheme
                    let saved = yieldInto
                    yieldInto <- Some acc
                    let loop = lowerExpr (GNode f)
                    yieldInto <- saved
                    let notNull (e : Expr) =
                        EIf (EApp (EUnknown "isNull", [ e ]), ELit (LBool false), ELit (LBool true))
                    // built by prepending, so the result is reversed once
                    let reverse =
                        ELet (false, restV, anon, EVar (acc, anon),
                          ELet (false, outV, anon, EListLit [],
                            ESeq [ EWhile (notNull (EVar (restV, anon)),
                                     EMatch (EVar (restV, anon),
                                       [ PCons (PVar (hV, anon), PVar (tV, anon)), None,
                                           // the source cell answers for its own
                                           // head's ref-kind — see `$conslike`
                                           ESeq [ EAssign (outV, EPrim ("$conslike", [ EVar (restV, anon); EVar (outV, anon) ]))
                                                  EAssign (restV, EVar (tV, anon)) ]
                                         PWild, None, ELit LUnit ]))
                                   EVar (outV, anon) ]))
                    ELet (false, acc, anon, EListLit [], ESeq [ loop; reverse ])
                | None ->
                match stmtFor with
                | Some fs ->
                    let off = offsetOf n
                    let acc = { Path = path; Offset = off + 11000000; Name = "_acc" }
                    let restV = { Path = path; Offset = off + 12000000; Name = "_crest" }
                    let outV = { Path = path; Offset = off + 13000000; Name = "_cout" }
                    let hV = { Path = path; Offset = off + 14000000; Name = "_ch" }
                    let tV = { Path = path; Offset = off + 15000000; Name = "_ct" }
                    let anon = anonScheme
                    let savedAcc = compAcc
                    let savedYield = yieldInto
                    compAcc <- Some acc
                    // the body is a STATEMENT sequence here, not the
                    // element: the arrow-form sink must not also fire
                    yieldInto <- None
                    let loop = ESeq (fs |> List.map (fun f -> lowerExpr (GNode f)))
                    compAcc <- savedAcc
                    yieldInto <- savedYield
                    let notNull (e : Expr) =
                        EIf (EApp (EUnknown "isNull", [ e ]), ELit (LBool false), ELit (LBool true))
                    let reverse =
                        ELet (false, restV, anon, EVar (acc, anon),
                          ELet (false, outV, anon, EListLit [],
                            ESeq [ EWhile (notNull (EVar (restV, anon)),
                                     EMatch (EVar (restV, anon),
                                       [ PCons (PVar (hV, anon), PVar (tV, anon)), None,
                                           // the source cell answers for its own
                                           // head's ref-kind — see `$conslike`
                                           ESeq [ EAssign (outV, EPrim ("$conslike", [ EVar (restV, anon); EVar (outV, anon) ]))
                                                  EAssign (restV, EVar (tV, anon)) ]
                                         PWild, None, ELit LUnit ]))
                                   EVar (outV, anon) ]))
                    ELet (false, acc, anon, EListLit [], ESeq [ loop; reverse ])
                | None ->
                    if comprehension then note (offsetOf n) "list comprehension"
                    else EListLit (vecToList items)
            | LambdaExpr ->
                let pats = nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind)
                let body =
                    nodesOf n |> List.filter (fun m -> isExprish m.NodeKind)
                    |> List.map (fun m -> lowerExpr (GNode m))
                let bodyE = match List.tryLast body with Some b -> b | None -> ELit LUnit
                if pats |> List.exists (fun p -> p.NodeKind = StructTuplePat) then
                    // `fun struct(k, v) -> ...`: each struct-tuple parameter
                    // becomes a synthetic argument destructured in the body
                    let mutable bodyW = bodyE
                    let binds =
                        pats |> List.map (fun p ->
                            if p.NodeKind = StructTuplePat then
                                let elems = structElems p
                                let tn =
                                    match dictTryFind fieldOwners (offsetOf p) with
                                    | Some o -> o
                                    | None -> "StructTuple" + string elems.Length
                                let arg = { Path = synPath; Offset = offsetOf p + 650000; Name = "_sarg" }
                                let sch = mono (TCon (tn, []))
                                bodyW <- structLetElems elems tn (EVar (arg, sch)) bodyW
                                arg, sch
                            else
                                match lowerPat p with
                                | PVar (v, s) -> v, s
                                | PLit LUnit -> { Path = path; Offset = offsetOf p; Name = "_unit" }, mono tUnit
                                | _ ->
                                    // a structured sibling: bind and match
                                    let arg = { Path = synPath; Offset = offsetOf p + 650000; Name = "_arg" }
                                    let sch = mono (TCon ("?", []))
                                    bodyW <- EMatch (EVar (arg, sch), [ lowerPat p, None, bodyW ])
                                    arg, sch)
                    ELam (binds, bodyW)
                else
                let binds, bodyW = paramBindsCurried pats bodyE
                ELam (binds, bodyW)
            | IfExpr ->
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | cond :: rest ->
                     let c = lowerExpr (GNode cond)
                     (match rest with
                      | [ t ] -> EIf (c, lowerExpr (GNode t), ELit LUnit)
                      | [ t; f ] -> EIf (c, lowerExpr (GNode t), lowerExpr (GNode f))
                      | _ -> note (offsetOf n) "if shape")
                 | [] -> note (offsetOf n) "if shape")
            | MatchExpr ->
                let scrut =
                    nodesOf n
                    |> List.tryFind (fun m -> m.NodeKind <> MatchClause && isExprish m.NodeKind)
                let cases =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind = MatchClause)
                    |> List.map (fun cl ->
                        let pats = nodesOf cl |> List.filter (fun m -> isPatKind m.NodeKind)
                        let hasWhen = tokensOf cl |> List.exists (fun t -> t.Kind = Keyword && t.Text = "when")
                        let exprs = nodesOf cl |> List.filter (fun m -> isExprish m.NodeKind)
                        let guard, body =
                            match hasWhen, exprs with
                            | true, [ g; b ] -> Some (lowerExpr (GNode g)), lowerExpr (GNode b)
                            | _, es ->
                                (match List.tryLast es with
                                 | Some b -> None, lowerExpr (GNode b)
                                 | None -> None, ELit LUnit)
                        let pat, guard, body =
                            match pats with
                            // `| Case (a, b) ->` where the payload is a
                            // STRUCT tuple. The pattern says nothing about
                            // which kind it is — inference read that from the
                            // scrutinee and marked it — so the case binds the
                            // payload whole and its fields are read out into
                            // the binders, the way `struct(a, b)` is. The
                            // GUARD sees the binders too — a `when` reads them
                            // before the body runs.
                            | [ p ] when hasStructPayload p ->
                                let inner =
                                    match structPayloadOf p with
                                    | Some i -> i
                                    | None -> p
                                let elems = structElems inner
                                let tn =
                                    match dictTryFind fieldOwners (offsetOf inner) with
                                    | Some o -> o
                                    | None -> "StructTuple" + string elems.Length
                                let tmp = { Path = path; Offset = offsetOf inner + 4200000; Name = "_cp" }
                                let sch = mono (TCon (tn, []))
                                let ctorName, ctorSch =
                                    match nodesOf p |> List.tryHead |> Option.bind patHeadToken
                                          |> Option.bind (fun t -> dictTryFind useDefs t.Offset) with
                                    | Some d -> d.Name, schemeOf d
                                    | None -> "?", mono (TCon ("?", []))
                                if (structPayloadOf p).IsSome then
                                    PCtor (ctorName, ctorSch, [ PVar (tmp, sch) ]),
                                    (guard |> Option.map (structLetElems elems tn (EVar (tmp, sch)))),
                                    structLetElems elems tn (EVar (tmp, sch)) body
                                else
                                    // the case sits inside a TUPLE pattern —
                                    // a clause may match a tuple of them —
                                    // so each marked payload binds whole and
                                    // its fields are read out in turn
                                    let wraps = vecNew<GreenNode * VarId * Scheme * string> ()
                                    let rec fix (q : GreenNode) : Pat =
                                        match structPayloadOf q with
                                        | Some inr ->
                                            let tn2 =
                                                match dictTryFind fieldOwners (offsetOf inr) with
                                                | Some o -> o
                                                | None -> "StructTuple" + string (List.length (structElems inr))
                                            let tmp2 = { Path = path; Offset = offsetOf inr + 4200000; Name = "_cp" }
                                            let sch2 = mono (TCon (tn2, []))
                                            vecAdd wraps (inr, tmp2, sch2, tn2)
                                            let cn, cs =
                                                match nodesOf q |> List.tryHead |> Option.bind patHeadToken
                                                      |> Option.bind (fun t -> dictTryFind useDefs t.Offset) with
                                                | Some d -> d.Name, schemeOf d
                                                | None -> "?", mono (TCon ("?", []))
                                            PCtor (cn, cs, [ PVar (tmp2, sch2) ])
                                        | None ->
                                            if q.NodeKind = TuplePat then
                                                PTuple (nodesOf q |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map fix)
                                            else lowerPat q
                                    let pat2 = fix p
                                    let wrap (x : Expr) =
                                        vecToList wraps
                                        |> List.rev
                                        |> List.fold
                                            (fun acc (inr, tmp2, sch2, tn2) ->
                                                structLetElems (structElems inr) tn2 (EVar (tmp2, sch2)) acc)
                                            x
                                    // every struct node bound whole here also has to TEST
                                    // its refutable elements, for the same reason the
                                    // top-level struct-tuple case does
                                    let deepG =
                                        vecToList wraps
                                        |> List.rev
                                        |> List.choose (fun (inr, tmp2, sch2, tn2) ->
                                            structElemGuard (structElems inr) tn2 (EVar (tmp2, sch2)))
                                        |> function
                                           | [] -> None
                                           | t :: rest -> Some (List.fold (fun a b -> EPrim ("&&", [ a; b ])) t rest)
                                    pat2,
                                    (match deepG, Option.map wrap guard with
                                     | Some a, Some b -> Some (EPrim ("&&", [ a; b ]))
                                     | Some a, None -> Some a
                                     | None, b -> b),
                                    wrap body
                            | [ p ] when p.NodeKind = StructTuplePat ->
                                // `| struct(a, b) ->`: bind the whole value,
                                // then read its fields into the binders
                                let elems = structElems p
                                let tn =
                                    match dictTryFind fieldOwners (offsetOf p) with
                                    | Some o -> o
                                    | None -> "StructTuple" + string elems.Length
                                let tmp = { Path = path; Offset = offsetOf p + 4100000; Name = "_sm" }
                                let sch = mono (TCon (tn, []))
                                // …and TEST the elements that are not binders,
                                // as a guard — see `structElemGuard`
                                let userG = guard |> Option.map (structLetElems elems tn (EVar (tmp, sch)))
                                let selfG = structElemGuard elems tn (EVar (tmp, sch))
                                PVar (tmp, sch),
                                (match selfG, userG with
                                 | Some a, Some b -> Some (EPrim ("&&", [ a; b ]))
                                 | Some a, None -> Some a
                                 | None, b -> b),
                                structLetElems elems tn (EVar (tmp, sch)) body
                            // a struct pattern at ANY nesting depth —
                            // `(true, struct(r, cnt))`, a tuple position, a
                            // constructor payload — binds its node whole and
                            // reads the elements out in the BODY and GUARD
                            | [ p ] when
                                (let rec hasStruct (q : GreenNode) =
                                    q.NodeKind = StructTuplePat
                                    || ((q.NodeKind = ParenPat || q.NodeKind = TuplePat)
                                        && (match dictTryFind fieldOwners (offsetOf q) with
                                            | Some o -> o.StartsWith "StructTuple"
                                            | None -> false))
                                    || (nodesOf q |> List.filter (fun m -> isPatKind m.NodeKind) |> List.exists hasStruct)
                                 hasStruct p) ->
                                let wraps = vecNew<GreenNode * VarId * Scheme * string> ()
                                let rec fixDeep (q : GreenNode) : Pat =
                                    let structNode =
                                        if q.NodeKind = StructTuplePat then Some q
                                        elif (q.NodeKind = ParenPat || q.NodeKind = TuplePat)
                                             && (match dictTryFind fieldOwners (offsetOf q) with
                                                 | Some o -> o.StartsWith "StructTuple"
                                                 | None -> false) then Some q
                                        else None
                                    match structNode with
                                    | Some sq ->
                                        let tn =
                                            match dictTryFind fieldOwners (offsetOf sq) with
                                            | Some o -> o
                                            | None -> "StructTuple" + string (List.length (structElems sq))
                                        let tmp = { Path = path; Offset = offsetOf sq + 4200000; Name = "_sp" }
                                        let sch = mono (TCon (tn, []))
                                        vecAdd wraps (sq, tmp, sch, tn)
                                        PVar (tmp, sch)
                                    | None ->
                                        match q.NodeKind with
                                        | ParenPat ->
                                            (match nodesOf q |> List.filter (fun m -> isPatKind m.NodeKind) with
                                             | [ one ] -> fixDeep one
                                             | many -> PTuple (List.map fixDeep many))
                                        | TuplePat ->
                                            PTuple (nodesOf q |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map fixDeep)
                                        | AppPat ->
                                            (match nodesOf q with
                                             | head :: rest ->
                                                 let cn, cs =
                                                     match patHeadToken head |> Option.bind (fun t -> dictTryFind useDefs t.Offset) with
                                                     | Some d -> d.Name, schemeOf d
                                                     | None -> "?", mono (TCon ("?", []))
                                                 PCtor (cn, cs, rest |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map fixDeep)
                                             | [] -> PWild)
                                        // a struct tuple under a LIST shape —
                                        // `| struct (n, m) :: t ->`. Without
                                        // these the whole pattern went to
                                        // `lowerPat`, which has no struct-tuple
                                        // case at all, so no wrap was recorded
                                        // and the element binders were never
                                        // bound: the body read `n` as an
                                        // unresolved variable and the clause
                                        // came out as a trap.
                                        | ConsPat ->
                                            (match nodesOf q |> List.filter (fun m -> isPatKind m.NodeKind) with
                                             | [ h; t ] -> PCons (fixDeep h, fixDeep t)
                                             | _ -> lowerPat q)
                                        | ListPat ->
                                            PListLit (nodesOf q |> List.filter (fun m -> isPatKind m.NodeKind) |> List.map fixDeep)
                                        | _ -> lowerPat q
                                let pat2 = fixDeep p
                                let wrap (x : Expr) =
                                    vecToList wraps
                                    |> List.rev
                                    |> List.fold
                                        (fun acc (sq, tmp2, sch2, tn2) ->
                                            structLetElems (structElems sq) tn2 (EVar (tmp2, sch2)) acc)
                                        x
                                // every struct node bound whole here also has to TEST
                                // its refutable elements, for the same reason the
                                // top-level struct-tuple case does
                                let deepG =
                                    vecToList wraps
                                    |> List.rev
                                    |> List.choose (fun (sq, tmp2, sch2, tn2) ->
                                        structElemGuard (structElems sq) tn2 (EVar (tmp2, sch2)))
                                    |> function
                                       | [] -> None
                                       | t :: rest -> Some (List.fold (fun a b -> EPrim ("&&", [ a; b ])) t rest)
                                pat2,
                                (match deepG, Option.map wrap guard with
                                 | Some a, Some b -> Some (EPrim ("&&", [ a; b ]))
                                 | Some a, None -> Some a
                                 | None, b -> b),
                                wrap body
                            | [ p ] -> lowerPat p, guard, body
                            | [] -> PWild, guard, body
                            | ps -> POr (alignOrBinders (List.map lowerPat ps)), guard, body   // bar-separated alternatives
                        let obs = drainRecPats ()
                        pat, wrapRecPatGuard obs guard, wrapRecPatBody obs body)
                (match scrut with
                 | Some s -> EMatch (lowerExpr (GNode s), cases)
                 // `function | A -> .. | B -> ..` is the lambda whose body
                 // matches on its own argument, and nothing else
                 | None ->
                     let v = { Path = path; Offset = 97000000 + offsetOf n; Name = "_fnArg" }
                     let anon = mono (TCon ("?", []))
                     ELam ([ v, anon ], EMatch (EVar (v, anon), cases)))
            | BlockExpr ->
                lowerBlock (nodesOf n)
            | LetDecl ->
                (match lowerLetParts n with
                 | Some (SimpleLet (isRec, v, sch, rhs, cont)) ->
                     let rhs = if (dictTryFind cellFields (v.Path, v.Offset)).IsSome then EApp (EUnknown "$forcecell", [ rhs ]) else rhs
                     ELet (isRec, v, sch, rhs, (match cont with Some c -> c | None -> ELit LUnit))
                 | Some (DestructureLet (pat, rhs, cont)) ->
                     let obs = drainRecPats ()
                     EMatch (rhs, [ pat, None, wrapRecPatBody obs (match cont with Some c -> c | None -> ELit LUnit) ])
                 | Some (StructLet (bs, tn, rhs, cont)) ->
                     structLetElems bs tn rhs (match cont with Some c -> c | None -> ELit LUnit)
                 | None -> note (offsetOf n) "let shape")
            | RecordExpr ->
                let anonOpt = mono (TCon ("Option", [ TCon ("?", []) ]))
                let fields =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind = RecordExprField)
                    |> List.choose (fun f ->
                        let name = recordFieldLabel f
                        let value = nodesOf f |> List.filter (fun m -> isExprish m.NodeKind) |> List.tryLast
                        match name, value with
                        | Some t, Some v ->
                            let lv = lowerExpr (GNode v)
                            // a bare value for an OPTIONAL field wraps in Some
                            let lv2 =
                                if dictTryFind fieldOwners t.Offset = Some "$somewrap"
                                then ECtor ("Some", anonOpt, [ lv ])
                                else lv
                            Some (t.Text, lv2)
                        | _ -> None)
                let owner =
                    match dictTryFind fieldOwners (offsetOf n) with
                    | Some o -> o
                    | None -> "?"
                // `{ base with f = v }`: the BASE is the first expression
                // child that is not a field. Lowering it as a plain record
                // silently dropped every field the literal did not mention
                let baseExpr =
                    if not (tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "with")) then None
                    else
                        nodesOf n
                        |> List.filter (fun m -> m.NodeKind <> RecordExprField && isExprish m.NodeKind)
                        |> List.tryHead
                // F# evaluates a record literal's fields in WRITTEN order;
                // the backends store by DECLARED slot order. An effectful
                // field expr therefore binds to a temp here, in written
                // order, so `{ B = eff1; A = eff2 }` runs eff1 first however
                // the slots are laid out. Atoms stay in place — the common
                // all-atom literal lowers exactly as before. Temps take the
                // FIELD's declared type (a `?`-typed temp is the backend's
                // type-lost hazard).
                let isAtom (e : Expr) = match e with ELit _ | EVar (_, _) | EVarI (_, _, _) -> true | _ -> false
                let bindWritten (fs : (string * Expr) list) (build : (string * Expr) list -> Expr) : Expr =
                    let off = offsetOf n
                    let bound =
                        fs |> List.mapi (fun i (fn, e) ->
                            if isAtom e then (fn, e, None)
                            else
                                let sch =
                                    match dictTryFind fieldsTable (owner + "." + fn) with
                                    | Some fi -> mono fi.FieldType
                                    | None -> anonScheme
                                let v = { Path = path; Offset = 120000000 + i * 1000000 + off; Name = "_rf" + string i }
                                (fn, EVar (v, sch), Some (v, sch, e)))
                    let inner = build (bound |> List.map (fun (fn, e, _) -> (fn, e)))
                    List.foldBack
                        (fun (_, _, b) acc ->
                            match b with
                            | Some (v, sch, e) -> ELet (false, v, sch, e, acc)
                            | None -> acc)
                        bound inner
                (match baseExpr with
                 | Some b ->
                     let lb = lowerExpr (GNode b)
                     bindWritten fields (fun fs -> ERecordExt (owner, lb, fs))
                 | None ->
                     // an omitted OPTIONAL field IS None — fill it, so the
                     // backends still see every declared field
                     let written = fields |> List.map (fun (fn, _) -> fn)
                     let fills =
                         dictPairs fieldsTable
                         |> List.choose (fun (k, fi) ->
                             if fi.TypeName = owner && k.StartsWith (owner + ".") && k.EndsWith "$opt" then
                                 let fn = k.Substring (owner.Length + 1, k.Length - owner.Length - 1 - 4)
                                 if List.contains fn written then None
                                 else Some (fn, ECtor ("None", anonOpt, []))
                             else None)
                     bindWritten fields (fun fs -> ERecord (owner, fs @ fills)))
            | ArrayExpr ->
                let elemName =
                    match dictTryFind arrKinds (offsetOf n) with
                    | Some nm -> nm
                    | None -> ""
                // `[| for … |]` (and the yield/let statement forms): build
                // the LIST with the ListExpr comprehension machinery — same
                // children, same node offsets — then convert. EArray of the
                // raw loop compiled the loop as one unit-valued ELEMENT.
                let rec hasComp (m : GreenNode) =
                    m.NodeKind = ForExpr || m.NodeKind = WhileExpr || m.NodeKind = LetDecl
                    || (m.NodeKind = BlockExpr && nodesOf m |> List.exists hasComp)
                if nodesOf n |> List.exists hasComp then
                    listToArrayInline (offsetOf n) elemName (lowerExpr (GNode { n with NodeKind = ListExpr }))
                else
                let items = nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) |> List.map (fun m -> lowerExpr (GNode m))
                // `[| a .. b |]`: the range splices, exactly as in a list —
                // materialise the list and convert (EArray of the range expr
                // stored the CONS CELL as the single element)
                match items with
                | [ EPrim (rop1, [ EPrim (rop2, [ lo; st ]); hi ]) ] when
                      (rangeElem rop1).IsSome && (rangeElem rop2).IsSome ->
                    listToArrayInline (offsetOf n) elemName (rangeMaterializeStep (rangeElem rop1).Value lo st hi)
                | [ EPrim (op2, [ lo; hi ]) ] when (rangeElem op2).IsSome ->
                    listToArrayInline (offsetOf n) elemName (rangeMaterialize (offsetOf n) (rangeElem op2).Value lo hi)
                | _ ->
                EArray (elemName, items)
            | DotExpr when (match nodesOf n with [ _; ix ] -> ix.NodeKind = ListExpr | _ -> false) ->
                // index access: a.[i]
                (match nodesOf n with
                 | [ lhs; ix ] ->
                     let idx =
                         nodesOf ix |> List.filter (fun m -> isExprish m.NodeKind)
                         |> List.map (fun m -> lowerExpr (GNode m))
                     let nm =
                         // this index's own bracket group is the key, but a
                         // LATE dot-resolution may have recorded the resolved
                         // element type under the node itself. Prefer a name
                         // that is not still a type variable.
                         let br = Green.tokens (GNode ix) |> List.tryHead
                         let atBracket = br |> Option.bind (fun t -> dictTryFind arrKinds t.Offset)
                         let atNode = dictTryFind arrKinds (offsetOf n)
                         let resolved (x : string option) =
                             match x with
                             | Some v when v <> "" && not (v.StartsWith "#") -> Some v
                             | _ -> None
                         match resolved atBracket with
                         | Some v -> v
                         | None ->
                             match resolved atNode with
                             | Some v -> v
                             | None ->
                                 match atBracket with
                                 | Some v -> v
                                 | None -> (match atNode with Some v -> v | None -> "")
                     // a user-defined indexer takes precedence over the array
                     // read: inference only binds one when the receiver is
                     // NOT an array
                     let indexer =
                         match Green.tokens (GNode ix) |> List.tryHead with
                         | Some br ->
                             let t = indexerTok 60000000 "Item" br
                             (match memberAt t with
                              | Some (_, d) -> Some (memberFn t d)
                              | None -> None)
                         | None -> None
                     let isSlice =
                         match Green.tokens (GNode ix) |> List.tryHead with
                         | Some br -> (dictTryFind fieldOwners br.Offset) = Some "$slice"
                         | None -> false
                     // an OPEN slice: `a.[lo..]` leaves the range node with one
                     // operand, `a.[..hi]` puts the `..` token before a bare
                     // expression, and `a.[*]` has no expression at all
                     let ixToks = Green.tokens (GNode ix)
                     // `..hi` has the range operator FIRST, right after the
                     // bracket — filtering the tokens down to the operators
                     // made `lo..` look the same and sliced 0..lo
                     let leadingDots =
                         match ixToks with
                         | _ :: d :: _ -> d.Kind = Operator && d.Text = ".."
                         | _ -> false
                     let starOnly = Fpp.Syntax.IndexTokens.isStarSlice ixToks
                     // a LIST indexes and slices through the prelude's own
                     // walk: it has no packed elements to address, and the
                     // array path answered 0 for `l.[1]` and faulted on
                     // `l.[1..2]`
                     // the sentinel carries the ELEMENT type (`$list$<int>`),
                     // which the generic helper has to be instantiated at —
                     // the same shape RangeOps.Seq is called with
                     let isList = nm = "$list" || nm.StartsWith "$list$<"
                     let listElem =
                         if nm.Contains "$<" then
                             let i = nm.IndexOf "$<"
                             nm.Substring (i + 2, strLen nm - i - 3)
                         else "?"
                     let preludeFn (nm2 : string) : Expr option =
                         match dictTryFind memberIndex nm2 with
                         | Some d -> Some (EVarI (varIdOf d, schemeOf d, [ listElem ]))
                         | None -> None
                     let listSlice (lo : Expr option) (hi : Expr option) : Expr =
                         let srcV = { Path = path; Offset = offsetOf n + 19900000; Name = "_lsrc" }
                         let anon = mono (TCon ("?", []))
                         let src = EVar (srcV, anon)
                         let loE = match lo with Some e -> e | None -> ELit (LInt "0")
                         let hiE =
                             match hi with
                             | Some e -> e
                             | None ->
                                 match preludeFn "ListOps.Count" with
                                 | Some f -> EPrim ("-", [ EApp (f, [ src ]); ELit (LInt "1") ])
                                 | None -> ELit (LInt "0")
                         match preludeFn "ListOps.Slice" with
                         | Some f -> ELet (false, srcV, anon, lowerExpr (GNode lhs), EApp (f, [ ETuple [ loE; hiE; src ] ]))
                         | None -> note (offsetOf n) "list slice"
                     let slice (lo : Expr option) (hi : Expr option) =
                         if nm = "$str" then strSliceRead (offsetOf n) (lowerExpr (GNode lhs)) lo hi
                         elif isList then listSlice lo hi
                         else sliceRead (offsetOf n) nm (lowerExpr (GNode lhs)) lo hi
                     (match indexer, idx with
                      | _, [ EPrim (rop, [ lo; hi ]) ] when isSlice && (rangeElem rop).IsSome ->
                          // `a.[lo..hi]` — a fresh array of the range, copied
                          slice (Some lo) (Some hi)
                      | _, [] when isSlice && starOnly -> slice None None
                      | _, [ hi ] when isSlice && leadingDots -> slice None (Some hi)
                      | _, [ EPrim (rop, [ lo ]) ] when isSlice && (rangeElem rop).IsSome ->
                          slice (Some lo) None
                      | Some fn, [ i ] -> EApp (fn, [ lowerExpr (GNode lhs); i ])
                      | _, [ i ] when isList ->
                          (match preludeFn "ListOps.Item" with
                           | Some f -> EApp (f, [ ETuple [ i; lowerExpr (GNode lhs) ] ])
                           | None -> note (offsetOf n) "list index")
                      | _, [ i ] -> EIndex (nm, lowerExpr (GNode lhs), i)
                      | _ -> note (offsetOf n) "index shape")
                 | _ -> note (offsetOf n) "index shape")
            | DotExpr when
                (match Green.tokens (GNode n) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                 | Some t -> t.Text = "Length" && (dictTryFind arrKinds t.Offset).IsSome
                 | None -> false) ->
                let mt = Green.tokens (GNode n) |> List.filter (fun t -> t.Kind = Ident) |> List.last
                (match nodesOf n |> List.tryHead with
                 | Some lhs -> EArrayLen ((dictTryFind arrKinds mt.Offset).Value, lowerExpr (GNode lhs))
                 | None -> note (offsetOf n) "length shape")
            | ObjExpr ->
                // An object expression is an anonymous class. Whatever it
                // reads from the enclosing scope becomes instance state, so
                // the closure survives as fields rather than as an env.
                let toks = Green.tokens (GNode n)
                let lo = match toks |> List.tryHead with Some t -> t.Offset | None -> 0
                let hi = match toks |> List.tryLast with Some t -> t.Offset | None -> 0
                let synth = "obj@" + string lo
                let tyNode = nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind)
                let iface = tyNode |> Option.bind ifaceKeyOf
                // `{ new AbstractReader<'d>(args) with ... }` — parenthesised
                // constructor arguments mark a CLASS base, not an interface:
                // the anonymous class inherits its fields and vtable and the
                // members are OVERRIDES
                let ctorParen =
                    nodesOf n |> List.tryFind (fun m -> m.NodeKind = ParenExpr)

                let baseWrittenArity =
                    match tyNode with
                    | Some tn when tn.NodeKind = AppType ->
                        (nodesOf tn |> List.filter (fun m -> isTypeKind m.NodeKind) |> List.length) - 1
                    | _ -> 0
                let classBase =
                    match ctorParen, tyNode with
                    | Some _, Some tn ->
                        // the base NAME is the head of the application —
                        // the last ident is a type ARGUMENT's
                        (match Green.tokens (GNode tn) |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead with
                         | Some bt ->
                             let bn0 = bt.Text
                             let bdef =
                                 match dictTryFind typeDeclDefs (bn0 + "`" + string baseWrittenArity) with
                                 | Some d -> Some d
                                 | None -> dictTryFind useDefs bt.Offset
                             (match bdef with
                              | Some d when d.Kind = Resolve.DefType ->
                                  let bn =
                                      if baseWrittenArity > 0 && not (bn0.Contains "`")
                                         && (dictTryFind tyAliases ("$arity:" + bn0 + ":" + string baseWrittenArity)).IsSome
                                      then bn0 + "`" + string baseWrittenArity
                                      else bn0
                                  Some (bn, d)
                              | _ -> None)
                         | None -> None)
                    | _ -> None
                // captures: uses inside the expression bound to a LOCAL
                // definition outside it (top-level bindings need no capture)
                let captured = vecNew<VarId * Scheme> ()
                let seen = dictNew<string * int, bool> ()
                // names the object expression ASSIGNS: a captured mutable
                // must become a CELL, or the member writes a private copy
                let assigned = dictNew<string, bool> ()
                (let rec mark (ts : Token list) =
                    match ts with
                    | a :: b :: rest ->
                        if a.Kind = Ident && b.Kind = Operator && b.Text = "<-" then dictSet assigned a.Text true
                        mark (b :: rest)
                    | _ -> ()
                 mark toks)
                for t in toks do
                    if t.Kind = Ident then
                        match dictTryFind useDefs t.Offset with
                        | Some d when (d.Kind = Resolve.DefParam || d.Kind = Resolve.DefLet)
                                      // only THIS file's defs can be locals:
                                      // a binding from another file (or the
                                      // prelude's class-member declarations,
                                      // whose path is "(builtin)") is always
                                      // top-level, and capturing one stored a
                                      // bare class-member EVar in the env
                                      && d.Path = path
                                      && not (d.Offset >= lo && d.Offset <= hi)
                                      && not (dictTryFind topLevelDefs d.Offset).IsSome
                                      && not (dictTryFind seen (d.Path, d.Offset)).IsSome ->
                            dictSet seen (d.Path, d.Offset) true
                            if (dictTryFind assigned d.Name).IsSome
                               || (dictTryFind assignedDefs (d.Path, d.Offset)).IsSome then
                                dictSet cellFields (d.Path, d.Offset) true
                            vecAdd captured (varIdOf d, schemeOf d)
                        | _ -> ()
                let caps = vecToList captured
                // a var may be a capture of SEVERAL nested object
                // expressions at once — the enclosing mapping is restored
                // before the construction site is built
                let savedMaps =
                    caps |> List.map (fun (v, _) ->
                        (v.Path, v.Offset), dictTryFind fieldOfVar (v.Path, v.Offset))
                for v, _ in caps do dictSet fieldOfVar (v.Path, v.Offset) (synth, v.Name)
                // Name each capture's field type — NOT "?" — so the backend
                // derives an accurate ref map and lays the closure out as an
                // FK_STRUCT (only real pointers traced) rather than the tagged
                // fallback. A tagged closure SCANS every even word as a
                // pointer; a captured raw scalar read from an ENCLOSING object
                // expression's field (`this.n`) stores UNTAGGED, so an even
                // int landing in the heap range was chased and the collector
                // corrupted itself — the seq-over-seq (`Seq.collect`) GC trap.
                // A type variable, function or non-nominal capture keeps "?"
                // (the tagged form still traces its even pointer correctly).
                let capFieldTy (v : VarId, sch : Scheme) : string * string =
                    let tn =
                        match prune sch.Body with
                        | TCon (n2, []) -> n2
                        | TCon (_, _) ->
                            let r2 = typeConName (prune sch.Body)
                            if r2.Contains "#" then "?" else r2
                        | _ -> "?"
                    let cm = if (dictTryFind cellFields (v.Path, v.Offset)).IsSome then "&" else ""
                    v.Name, cm + tn
                // an object expression closes over the ENCLOSING type params
                // (its interface's `'T`, a generic capture): its members build
                // aggregates in those, so they need the witnesses. Record the
                // free type vars of the captures as the obj@ class' witness
                // params (`#id`), stored as trailing slots and filled at
                // construction from the enclosing context — so a reader over a
                // stamped `int` is precisely traced, not conservatively.
                let objTyVars =
                    let acc = vecNew<int> ()
                    let seenV = dictNew<int, bool> ()
                    let rec go (t : Type) =
                        match prune t with
                        | TVar v -> let id = prunedId v in (if (dictTryFind seenV id).IsNone then (dictSet seenV id true; vecAdd acc id))
                        | TCon (_, args) -> List.iter go args
                        | TApp (h, args) -> go h; List.iter go args
                        | TFun (a, b) -> go a; go b
                        | TTuple ts -> List.iter go ts
                        | _ -> ()
                    for (_, sch) in caps do go sch.Body
                    vecToList acc
                let savedClass = currentClass
                currentClass <- synth
                let bound =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind = MemberDecl)
                    |> List.collect (liftMemberIn synth)
                currentClass <- savedClass
                // THE WITNESS AREA IS SIZED FROM THE LIFTED MEMBERS when the
                // object expression captures nothing. Captured values give the
                // enclosing type variables directly, and that is the case this
                // was written for; an object expression that captures NOTHING
                // recorded none at all, so it got no witness area and its
                // members had no channel for the enclosing `'a`. The prelude's
                // `DefaultEqualityComparer<'a>.Instance` is exactly that — it
                // closes over `'a` only through the interface it implements.
                //
                // What is recorded is the SLOT COUNT, not an identity. Each
                // member's scheme holds its OWN freshened copy of the enclosing
                // variable (`Equals` names `'a` #1421 where `GetHashCode` names
                // it #1422), so the union of those ids is three copies of one
                // parameter and would size the area wrongly. The count every
                // member agrees on is the real one; a member binds its own ids
                // to these slots itself, and the construction fills them
                // positionally from the enclosing scope.
                //
                // Emitted AFTER the members are lifted, which is the only point
                // their schemes exist. Nothing reads the record during lifting.
                let objTyVars =
                    if not (List.isEmpty objTyVars) then objTyVars
                    else
                        let perMember =
                            bound
                            |> List.map (fun (_, mv) ->
                                match dictTryFind schemes (mv.Path + ":" + string mv.Offset) with
                                | Some ms -> Types.freeVars ms.Body |> List.map prunedId |> List.distinct
                                | None -> [])
                        (if System.Environment.GetEnvironmentVariable "FPP_OBJWIT" = "1" then
                            eprintfn "OBJLIFT %s members=%d arity=%d perMember=[%s]" synth (List.length bound)
                                baseWrittenArity
                                (perMember |> List.map (fun l -> string (List.length l)) |> String.concat ","))
                        // THE SLOT COUNT IS THE IMPLEMENTED TYPE'S WRITTEN
                        // ARITY, not something inferred from the members.
                        // Members do not agree: `Equals` has one free variable
                        // where a sibling has two (its own result or constraint
                        // variable rides along), so "the count they agree on"
                        // rejects the very case this exists for. The interface
                        // written at the object expression — `IEqualityComparer
                        // <'a>` — says 1, and says it in the enclosing scope.
                        //
                        // The ids recorded are a member's, purely to size the
                        // area; a member binds its OWN ids to these slots and
                        // the construction fills them positionally.
                        if baseWrittenArity <= 0 then []
                        else
                            match perMember |> List.tryFind (fun vs -> List.length vs = baseWrittenArity) with
                            | Some vs -> vs
                            | None -> []
                let objTyParams = objTyVars |> List.map (fun id -> "#" + string id)
                vecAdd decls (DRecord (synth, objTyParams, caps |> List.map capFieldTy, false))
                for k, prior in savedMaps do
                    match prior with
                    | Some p -> dictSet fieldOfVar k p
                    | None -> dictRemove fieldOfVar k
                vecAdd decls
                    (match classBase with
                     | Some (bn, _) ->
                         // members OVERRIDE the base's: own members, so the
                         // vtable resolves them through the chain
                         DClass (synth, Some bn, bound, [])
                     | None ->
                         DClass (synth, None, [],
                                 match iface with
                                 | Some i -> ifaceRowsFor i bound
                                 | None -> []))
                // the CONSTRUCTION reads each captured var in the enclosing
                // scope — where it may itself be a field of the class being
                // lowered (a nested object expression, or a ctor parameter
                // that became instance state)
                let capInit (v : VarId, sch : Scheme) : Expr =
                    match currentSelf, dictTryFind fieldOfVar (v.Path, v.Offset) with
                    | Some (sv, ssch), Some (owner, fname) when owner = currentClass ->
                        EField (EVar (sv, ssch), fname, currentClass)
                    | _ when (dictTryFind cellFields (v.Path, v.Offset)).IsSome ->
                        // a MUTATED capture shares the CELL, not a snapshot
                        // of its value (the emitter auto-derefs a cell-backed
                        // local, so the raw cell needs asking for)
                        EApp (EUnknown "$cellof", [ EVar (v, sch) ])
                    | _ -> EVar (v, sch)
                let capFields = caps |> List.map (fun (v, sch) -> v.Name, capInit (v, sch))
                (match classBase with
                 | Some (_, bd) ->
                     let args =
                         match ctorParen with
                         | Some pn ->
                             (match nodesOf pn |> List.filter (fun m -> isExprish m.NodeKind) with
                              | [] -> [ ELit LUnit ]
                              | xs -> xs |> List.map (fun m -> lowerExpr (GNode m)))
                         | None -> [ ELit LUnit ]
                     ERecordExt (synth, EApp (EVar (varIdOf bd, schemeOf bd), args), capFields)
                 | None -> ERecord (synth, capFields))
            // `downcast e` / `upcast e`: inference resolved the target from
            // the context and recorded it at the keyword
            | StructTupleExpr ->
                // `struct(a, b)` builds StructTuple2<'a,'b> — an ordinary
                // generic struct, so every struct rule applies unchanged
                let rec unwrap (m : GreenNode) =
                    if m.NodeKind = ParenExpr || m.NodeKind = TupleExpr then
                        nodesOf m |> List.filter (fun x -> isExprish x.NodeKind) |> List.collect unwrap
                    else [ m ]
                let elems =
                    nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) |> List.collect unwrap
                let tn =
                    match dictTryFind fieldOwners (offsetOf n) with
                    | Some o -> o
                    | None -> "StructTuple" + string elems.Length
                ERecord (tn, elems |> List.mapi (fun i m -> "Item" + string (i + 1), lowerExpr (GNode m)))
            | CastExpr when tokensOf n |> List.exists (fun t -> t.Kind = Keyword && (t.Text = "downcast" || t.Text = "upcast")) ->
                let kw = tokensOf n |> List.find (fun t -> t.Kind = Keyword)
                (match nodesOf n |> List.tryFind (fun m -> isExprish m.NodeKind) with
                 | Some o ->
                     let inner = lowerExpr (GNode o)
                     if kw.Text = "upcast" then inner
                     else
                         (match dictTryFind memberSites kw.Offset with
                          | Some tn -> ECast (tn, inner, true)
                          | None -> note (offsetOf n) "downcast without a known target type")
                 | None -> note (offsetOf n) "cast shape")
            | CastExpr ->
                let operand = nodesOf n |> List.tryFind (fun m -> isExprish m.NodeKind)
                let targetNode = nodesOf n |> List.tryFind (fun m -> isTypeKind m.NodeKind)
                let target = targetNode |> Option.bind ifaceKeyOf
                // Use the resolved target rather than the written short name:
                // distinct modules may declare classes with the same spelling.
                // Generic targets retain their symbolic name for stamping.
                // the same rule as the pattern above: the recorded owner is
                // taken for a generic parameter or a module-collision identity,
                // and the written name keeps its interface key otherwise
                let target =
                    match targetNode
                          |> Option.bind (fun m -> Green.tokens (GNode m) |> List.tryHead)
                          |> Option.bind (fun t -> dictTryFind fieldOwners t.Offset) with
                    | Some o when o.StartsWith "#" || o.Contains "@" -> Some o
                    | Some o when target.IsNone -> Some o
                    | _ -> target
                let isDown = tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = ":?>")
                let isTest = tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = ":?")
                (match operand, target with
                 | Some o, Some tn when isTest -> ETypeTest (tn, lowerExpr (GNode o))
                 | Some o, Some tn -> ECast (tn, lowerExpr (GNode o), isDown)
                 | _ -> note (offsetOf n) "cast shape")
            // dispatch through an interface: the receiver's concrete type is
            // unknown here, so the call goes through its vtable. NOT through
            // `base` — naming the base is precisely a request for the
            // implementation the vtable would have overridden, and routing it
            // back through the vtable makes `base.M()` call the override that
            // called it.
            | DotExpr when
                not (isBaseReceiver n)
                && (match Green.tokens (GNode n) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                    | Some t ->
                        (match dictTryFind memberSites t.Offset with
                         | Some owner ->
                             (match dictTryFind ifaces owner with
                              | Some ms -> ms |> List.exists (fun (m, _) -> m = t.Text)
                              | None -> false)
                         | None -> false)
                    | None -> false) ->
                let t = Green.tokens (GNode n) |> List.filter (fun x -> x.Kind = Ident) |> List.last
                let iface = (dictTryFind memberSites t.Offset).Value
                let mname = ifaceMethodName t
                (match nodesOf n |> List.tryHead with
                 | Some lhs ->
                     // a METHOD referenced as a VALUE (`|> x.Apply`) must
                     // eta-expand: the vtable entry takes its arguments, and
                     // a zero-argument dispatch would call it as a getter
                     let arity =
                         match dictTryFind ifaces iface with
                         | Some ms ->
                             (match ms |> List.tryFind (fun (m, _) -> m = t.Text) with
                              | Some (_, k) -> k
                              | None -> 0)
                         | None -> 0
                     if arity > 0 then
                         let recv = lowerExpr (GNode lhs)
                         let sch = mono (TCon ("?", []))
                         // A SYNTHETIC LOCAL MUST NOT LIVE IN THE SOURCE'S PATH.
                         // These were `{ Path = path; Offset = t.Offset + 670000 }`,
                         // and the backend keys its function table by
                         // `path:offset` — so in a source longer than 670,000
                         // characters the parameter collided with a REAL
                         // top-level function at that offset, was taken for a
                         // function of its arity, and got eta-expanded into a
                         // closure with a free variable. It then read a garbage
                         // second argument: the adaptive port's MapExt built an
                         // unordered tree because `cmp.Compare(key, n.Key)` at
                         // offset 223,642 met `YieldFrom` at 893,642. Its own
                         // path cannot be any file's.
                         let ps =
                             List.init arity (fun k ->
                                 { Path = synPath; Offset = t.Offset + 670000 + k; Name = "_eta" + string k })
                         ELam (ps |> List.map (fun v -> v, sch),
                               EIfaceCall (iface, mname, recv, ps |> List.map (fun v -> EVar (v, sch))))
                     else EIfaceCall (iface, mname, lowerExpr (GNode lhs), [])
                 | None -> note (offsetOf n) "interface call without a receiver")
            | DotExpr when
                (match Green.tokens (GNode n) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                 | Some t -> t.Text = "defaultof" && (dictTryFind useDefs t.Offset).IsNone
                 | None -> false) ->
                // the zero of whatever type the context resolved
                let t = Green.tokens (GNode n) |> List.filter (fun x -> x.Kind = Ident) |> List.last
                (match dictTryFind memberSites t.Offset with
                 // a VARIABLE target: the zero is the stamp's to choose —
                 // a null here lands in slots the instantiation unboxes
                 | Some sym when sym.StartsWith "#" -> EUnknown ("$zero:" + sym)
                 | Some "int" | Some "bool" | Some "char" | Some "uint32"
                 | Some "int16" | Some "uint16" | Some "nativeint" -> ELit (LInt "0")
                 | Some "uint64" -> ELit (LInt "0L")
                 | Some "int64" -> ELit (LInt "0L")
                 | Some "float" -> ELit (LFloat "0.0")
                 | Some "float32" -> ELit (LFloat "0.0f")
                 | Some tn when tn.StartsWith "$struct:" ->
                     // the zero of a STRUCT is a zeroed instance, never null:
                     // the first field-set on a null traps. Fields come from
                     // inference's table; ERecord matches them by NAME, so
                     // dictionary order is fine.
                     let sn = tn.Substring 8
                     let zeroOf (t : Fpp.Analysis.Types.Type) : Expr =
                         match Fpp.Analysis.Types.prune t with
                         | Fpp.Analysis.Types.TCon (("int" | "int16" | "uint16" | "uint32" | "byte" | "sbyte" | "char" | "bool" | "nativeint"), _) -> ELit (LInt "0")
                         | Fpp.Analysis.Types.TCon (("int64" | "uint64"), _) -> ELit (LInt "0L")
                         | Fpp.Analysis.Types.TCon ("float", _) -> ELit (LFloat "0.0")
                         | Fpp.Analysis.Types.TCon (("float32" | "float16"), _) -> ELit (LFloat "0.0f")
                         | _ -> ELit LNull
                     let zfields =
                         dictPairs fieldsTable
                         |> List.choose (fun (k, fi) ->
                             if fi.TypeName = sn && fi.DefKey.IsNone && not fi.IsStatic
                                && k.StartsWith (sn + ".") && not (k.Contains "#") then
                                 Some (k.Substring (sn.Length + 1), zeroOf fi.FieldType)
                             else None)
                     if List.isEmpty zfields then ELit LNull else ERecord (sn, zfields)
                 | _ -> ELit LNull)
            | DotExpr when
                (match Green.tokens (GNode n) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                 | Some t -> (memberAt t).IsSome
                 | None -> false) ->
                // member access: inference bound it to one type's member, and
                // that member is a top-level function taking the receiver
                let t = Green.tokens (GNode n) |> List.filter (fun x -> x.Kind = Ident) |> List.last
                let owner, d = (if isBaseReceiver n then baseMemberAt t else memberAt t).Value
                // a member of a generic class is a generic function: carry
                // the instantiation so the linker can stamp it
                let fn =
                    match dictTryFind instSites t.Offset with
                    | Some inst when
                         not (List.isEmpty inst)
                         // cross-file members are exports, hence top-level;
                         // their stamps matter just as much as local ones
                         && (if d.Path = path then (dictTryFind topLevelDefs d.Offset).IsSome else true) ->
                        EVarI (varIdOf d, schemeOf d, inst)
                    | _ -> EVar (varIdOf d, schemeOf d)
                if isStaticUse n then
                    // a static property is a function of one argument nobody
                    // wrote — `()` for a value member, the synthesized self
                    // for an accessor — and the READ applies it. A static
                    // METHOD named as a value keeps being a function; the
                    // fields table knows which is which.
                    let isAccessorProp =
                        match dictTryFind fieldsTable (owner + "." + t.Text) with
                        | Some fi ->
                            fi.DefKey = Some (d.Path, d.Offset)
                            // a VALUE-typed field entry is a property; a
                            // function-typed one is a method in the table
                            && (match prune fi.FieldType with TFun (_, _) -> false | _ -> true)
                        | None -> false
                    (match (schemeOf d).Body with
                     | TFun (u, _) when u = tUnit -> EApp (fn, [ ELit LUnit ])
                     | TFun (_, _) when isAccessorProp -> EApp (fn, [ ELit LUnit ])
                     | TFun (_, _) -> fn
                     | _ -> EApp (fn, [ ELit LUnit ]))
                else
                    (match nodesOf n |> List.tryHead with
                     | Some lhs -> EApp (fn, [ lowerExpr (GNode lhs) ])
                     | None -> note (offsetOf n) "member access without a receiver")
            | DotExpr ->
                (match nodesOf n |> List.tryHead, Green.tokens (GNode n) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                 | Some lhs, Some name ->
                     // a TYPECLASS dot-member first: `xs.Count` applies the
                     // class target to the RECEIVER — before every path
                     // that would read the name as a value
                     let clsDot =
                         match dictTryFind fieldOwners name.Offset with
                         | Some o -> o.StartsWith "$clsdot:"
                         | None -> false
                     if clsDot then
                         let target =
                             match dictTryFind classUses name.Offset with
                             | Some im -> classRef im
                             | None ->
                             match dictTryFind dictUses name.Offset with
                             | Some (po, mi) -> EVar (existSlotVar po mi, anonScheme)
                             | None ->
                             match dictTryFind classPending name.Offset with
                             | Some payload -> EUnknown ("$class:" + payload)
                             | None -> note name.Offset "unresolved class dot-member"
                         EApp (target, [ lowerExpr (GNode lhs) ])
                     else
                     // qualified value (resolver linked it) or field access
                     (match dictTryFind classUses name.Offset with
                      // `Num.Zero` — the class says which member, the
                      // instance says which body
                      | Some im ->
                          let r = classRef im
                          if im.MTakesUnit then EApp (r, [ ELit LUnit ]) else r
                      | None ->
                     match dictTryFind classPending name.Offset with
                      | Some payload -> EUnknown ("$class:" + payload)
                      | None ->
                     match dictTryFind useDefs name.Offset |> Option.filter (fun d -> d.Kind <> Resolve.DefMember) with
                      | Some d when d.Kind = Resolve.DefCase -> ECtor (d.Name, schemeOf d, [])
                      | Some d ->
                          let fn =
                              match dictTryFind instSites name.Offset with
                              | Some inst when
                                   not (List.isEmpty inst)
                                   // a qualified use of another file's binding
                                   // (Module.f) records a demand like any other
                                   && (if d.Path = path then (dictTryFind topLevelDefs d.Offset).IsSome else true) ->
                                  EVarI (varIdOf d, schemeOf d, inst)
                              | _ -> EVar (varIdOf d, schemeOf d)
                          // `T.P` where P is a type's MEMBER with a VALUE
                          // scheme: a static property, lifted as a function of
                          // one dummy argument — read it. A module value is a
                          // global and stays one; a TFun scheme is a static
                          // method used as a value.
                          if (dictTryFind memberDefKeys (d.Path, d.Offset)).IsSome then
                              (match (schemeOf d).Body with
                               | TFun (u, _) when u = tUnit -> EApp (fn, [ ELit LUnit ])
                               | TFun (_, _) -> fn
                               | _ -> EApp (fn, [ ELit LUnit ]))
                          else fn
                      | None ->
                          let owner =
                              match dictTryFind fieldOwners name.Offset with
                              | Some o -> o
                              | None -> (match dictTryFind memberSites name.Offset with Some o -> o | None -> "")
                          // a BUILTIN member on `option`: a property of the
                          // tag, so it lowers to the match it means rather
                          // than to a stamped member (see Infer)
                          let anon = anonScheme
                          let optTag (whenSome : Expr) (whenNone : Expr) =
                              EMatch (lowerExpr (GNode lhs),
                                      [ PCtor ("Some", anon, [ PWild ]), None, whenSome
                                        PWild, None, whenNone ])
                          let voptTag (whenSome : Expr) (whenNone : Expr) =
                              EMatch (lowerExpr (GNode lhs),
                                      [ PCtor ("ValueSome", anon, [ PWild ]), None, whenSome
                                        PWild, None, whenNone ])
                          if owner.StartsWith "$clsdot:" then
                              // a TYPECLASS dot-member (`xs.Count` through
                              // `member 'a.Count`): apply the class target —
                              // instance fn, packed existential slot, or the
                              // stamping marker — to the receiver
                              let target =
                                  match dictTryFind classUses name.Offset with
                                  | Some im ->
                                      let r = classRef im
                                      if im.MTakesUnit then EApp (r, [ ELit LUnit ]) else r
                                  | None ->
                                  match dictTryFind dictUses name.Offset with
                                  | Some (po, mi) -> EVar (existSlotVar po mi, anon)
                                  | None ->
                                  match dictTryFind classPending name.Offset with
                                  | Some payload -> EUnknown ("$class:" + payload)
                                  | None -> note name.Offset "unresolved class dot-member"
                              EApp (target, [ lowerExpr (GNode lhs) ])
                          elif owner = "Option" && name.Text = "IsSome" then
                              optTag (ELit (LBool true)) (ELit (LBool false))
                          elif owner = "Option" && name.Text = "IsNone" then
                              optTag (ELit (LBool false)) (ELit (LBool true))
                          elif owner = "ValueOption" && name.Text = "IsSome" then
                              voptTag (ELit (LBool true)) (ELit (LBool false))
                          elif owner = "ValueOption" && name.Text = "IsNone" then
                              voptTag (ELit (LBool false)) (ELit (LBool true))
                          elif owner = "ValueOption" && name.Text = "Value" then
                              let tmp = { Path = path; Offset = offsetOf n + 22000000; Name = "_voptv" }
                              EMatch (lowerExpr (GNode lhs),
                                      [ PCtor ("ValueSome", anon, [ PVar (tmp, anon) ]), None, EVar (tmp, anon)
                                        PWild, None,
                                          EApp (EUnknown "failwith",
                                                [ ELit (LString "\"the value option was ValueNone\"") ]) ])
                          elif owner = "Option" && name.Text = "Value" then
                              let tmp = { Path = path; Offset = offsetOf n + 21000000; Name = "_optv" }
                              EMatch (lowerExpr (GNode lhs),
                                      [ PCtor ("Some", anon, [ PVar (tmp, anon) ]), None, EVar (tmp, anon)
                                        PWild, None,
                                          EApp (EUnknown "failwith",
                                                [ ELit (LString "\"the option value was None\"") ]) ])
                          // list: cons-cell properties, lowered to the shape
                          // they mean rather than to a stamped member
                          elif owner = "list" && name.Text = "IsEmpty" then
                              EMatch (lowerExpr (GNode lhs),
                                      [ PCons (PWild, PWild), None, ELit (LBool false)
                                        PWild, None, ELit (LBool true) ])
                          elif owner = "list" && name.Text = "Head" then
                              let h = { Path = path; Offset = offsetOf n + 22000000; Name = "_lh" }
                              EMatch (lowerExpr (GNode lhs),
                                      [ PCons (PVar (h, anon), PWild), None, EVar (h, anon)
                                        PWild, None,
                                          EApp (EUnknown "failwith",
                                                [ ELit (LString "\"the list is empty\"") ]) ])
                          elif owner = "list" && name.Text = "Tail" then
                              let t = { Path = path; Offset = offsetOf n + 23000000; Name = "_lt" }
                              EMatch (lowerExpr (GNode lhs),
                                      [ PCons (PWild, PVar (t, anon)), None, EVar (t, anon)
                                        PWild, None,
                                          EApp (EUnknown "failwith",
                                                [ ELit (LString "\"the list is empty\"") ]) ])
                          elif owner = "list" && name.Text = "Length" then
                              EApp (EUnknown "$listLength", [ lowerExpr (GNode lhs) ])
                          // the UNIVERSAL object members: identity hash
                          // from the runtime's __idhash slot (assigned on
                          // first ask), identity equality
                          elif owner = "$hasflag" && name.Text = "HasFlag" then
                              let fl = { Path = path; Offset = offsetOf n + 26000000; Name = "_fl" }
                              let anon2 = mono (TCon ("?", []))
                              ELam ([ fl, anon2 ], EApp (EUnknown "$hasflag", [ lowerExpr (GNode lhs); EVar (fl, anon2) ]))
                          elif owner = "$object" && name.Text = "GetHashCode" then
                              let u = { Path = path; Offset = offsetOf n + 24000000; Name = "_u" }
                              let anon2 = mono (TCon ("?", []))
                              ELam ([ u, anon2 ], EApp (EUnknown "$idhash", [ lowerExpr (GNode lhs) ]))
                          elif owner = "$object" && name.Text = "ToString" then
                              // the DYNAMIC renderer: it reads the object's
                              // own ToString out of its vtable row, which is
                              // what makes `x.ToString ()` through an
                              // interface answer the class' override
                              let u = { Path = path; Offset = offsetOf n + 27000000; Name = "_u" }
                              let anon2 = mono (TCon ("?", []))
                              ELam ([ u, anon2 ], EApp (EUnknown "$strv", [ lowerExpr (GNode lhs) ]))
                          elif owner = "$object" && name.Text = "Equals" then
                              let o2 = { Path = path; Offset = offsetOf n + 25000000; Name = "_o" }
                              let anon2 = mono (TCon ("?", []))
                              ELam ([ o2, anon2 ], EApp (EUnknown "refEq", [ lowerExpr (GNode lhs); EVar (o2, anon2) ]))
                          // F# spells a ref cell's payload `.contents` as
                          // well as `.Value`; one field holds it
                          elif owner = "ByRefCell" && name.Text = "contents" then
                              EField (lowerExpr (GNode lhs), "Value", owner)
                          else EField (lowerExpr (GNode lhs), name.Text, owner))
                 | _ -> note (offsetOf n) "dot shape")
            | ForExpr ->
                // range-for: `for i in a .. b do body` — desugars to a while
                let pats = nodesOf n |> List.filter (fun m -> isPatKind m.NodeKind)
                let exprs = nodesOf n |> List.filter (fun m -> isExprish m.NodeKind)
                (match pats, exprs with
                 | [ ip ], [ range; body ] ->
                     // a STRUCT-TUPLE binder reads its fields out of the
                     // element, the way a struct pattern in a match does —
                     // the plain tuple destructure read a record as a tuple
                     let structBindElem (elem : Expr) (bodyE : Expr) : Expr option =
                         let inner =
                             if ip.NodeKind = StructTuplePat then Some ip
                             else
                                 match nodesOf ip |> List.tryFind (fun m -> m.NodeKind = StructTuplePat) with
                                 | Some i when ip.NodeKind = ParenPat -> Some i
                                 | _ -> None
                         match inner with
                         | Some sp ->
                             let tn =
                                 match dictTryFind fieldOwners (offsetOf sp) with
                                 | Some o -> o
                                 | None -> "StructTuple" + string (List.length (structElems sp))
                             let tmp = { Path = path; Offset = offsetOf sp + 4300000; Name = "_fe" }
                             let sch = mono (TCon (tn, []))
                             Some (ELet (false, tmp, sch, elem, structLetElems (structElems sp) tn (EVar (tmp, sch)) bodyE))
                         | None -> None
                     // A STRUCT-TUPLE ELEMENT PATTERN OVER A CONS WALK.
                     // `lowerPat` has no struct form, so `for struct(k, v) in
                     // xs` lowered its element to PWild — an irrefutable
                     // pattern that binds NOTHING — and the body then named `k`
                     // and `v`, which nothing bound. The array path already
                     // works around this with `structBindElem`; the list and
                     // materialized-range paths did not, and the result was a
                     // body referencing unbound names (only visible once the
                     // function was reachable: `HashMap.OfList` came out
                     // stubbed as soon as anything demanded it).
                     //
                     // Bind the head to a temp and destructure it exactly as
                     // the array path does. Its own path, never the source's —
                     // a synthetic local at a source offset collides with a
                     // real top-level function in a big enough file.
                     let consHead (p : Pat) (bodyE : Expr) : Pat * Expr =
                         let anon = mono (TCon ("?", []))
                         let hv = { Path = synPath; Offset = offsetOf n + 7000000; Name = "_head" }
                         match structBindElem (EVar (hv, anon)) bodyE with
                         | Some destructured -> PVar (hv, anon), destructured
                         | None -> p, bodyE
                     (match lowerPat ip, lowerExpr (GNode range) with
                      // `for _ in 1 .. n do` counts without naming the
                      // counter; the loop still needs one, so a wildcard
                      // binder gets a synthetic variable
                      // stepped range: `for i in a .. s .. b` — the parse
                      // nests the first `..`, and the direction follows the
                      // STEP's sign at run time, as in F#
                      | (PVar _ | PWild), EPrim (rop1, [ EPrim (rop2, [ lo; step ]); hi ]) when
                            (rangeElem rop1).IsSome && (rangeElem rop2).IsSome
                            && rangeInline (rangeElem rop1).Value ->
                          let iv, isch =
                              match lowerPat ip with
                              | PVar (v, sch) -> v, sch
                              | _ ->
                                  { Path = path; Offset = offsetOf n + 19000000; Name = "_i" },
                                  mono (TCon ("int", []))
                          let hiV = { Path = iv.Path; Offset = iv.Offset + 1000000; Name = "_hi" }
                          let stV = { Path = iv.Path; Offset = iv.Offset + 1100000; Name = "_st" }
                          let cond =
                              EIf (EPrim (">=", [ EVar (stV, isch); ELit (LInt "0") ]),
                                   EPrim ("<=", [ EVar (iv, isch); EVar (hiV, isch) ]),
                                   EPrim (">=", [ EVar (iv, isch); EVar (hiV, isch) ]))
                          ELet (false, iv, isch, lo,
                            ELet (false, hiV, isch, hi,
                              ELet (false, stV, isch, step,
                                EWhile (cond,
                                  ESeq [ loopBody body
                                         EAssign (iv, EPrim ("+", [ EVar (iv, isch); EVar (stV, isch) ])) ]))))
                      | (PVar _ | PWild), EPrim (rop1, [ lo; hi ]) when
                            (rangeElem rop1).IsSome && rangeInline (rangeElem rop1).Value ->
                          let iv, isch =
                              match lowerPat ip with
                              | PVar (v, sch) -> v, sch
                              | _ ->
                                  { Path = path; Offset = offsetOf n + 19000000; Name = "_i" },
                                  mono (TCon ("int", []))
                          let hiV = { Path = iv.Path; Offset = iv.Offset + 1000000; Name = "_hi" }
                          // see the counted-loop case below: stepping past the
                          // bound wraps at Int32.MaxValue and never terminates
                          let goV = { Path = iv.Path; Offset = iv.Offset + 1200000; Name = "_go" }
                          let bsch = mono (TCon ("bool", []))
                          ELet (false, iv, isch, lo,
                            ELet (false, hiV, isch, hi,
                              ELet (false, goV, bsch, EPrim ("<=", [ EVar (iv, isch); EVar (hiV, isch) ]),
                                EWhile (EVar (goV, bsch),
                                  ESeq [ loopBody body
                                         EIf (EPrim (">=", [ EVar (iv, isch); EVar (hiV, isch) ]),
                                              EAssign (goV, ELit (LBool false)),
                                              EAssign (iv, EPrim ("+", [ EVar (iv, isch); ELit (LInt "1") ]))) ]))))
                      | pat, EPrim (rop1, [ EPrim (rop2, [ lo; st ]); hi ]) when
                            (rangeElem rop1).IsSome && (rangeElem rop2).IsSome ->
                          // a NON-ordinal STEPPED source (`for x in 3.0 .. -1.0 .. 0.0`):
                          // the inline i32 loop steps the word as an int —
                          // materialize through RangeOps.Step and cons-walk
                          let anon = mono (TCon ("?", []))
                          let restV = { Path = path; Offset = offsetOf n + 5000000; Name = "_rest" }
                          let tailV = { Path = path; Offset = offsetOf n + 6000000; Name = "_tail" }
                          let notNull (e : Expr) =
                              EIf (EApp (EUnknown "isNull", [ e ]), ELit (LBool false), ELit (LBool true))
                          ELet (false, restV, anon, rangeMaterializeStep (rangeElem rop1).Value lo st hi,
                            EWhile (notNull (EVar (restV, anon)),
                              (let hp, hb = consHead pat (loopBody body)
                               EMatch (EVar (restV, anon),
                                 [ PCons (hp, PVar (tailV, anon)), None,
                                     ESeq [ hb
                                            EAssign (restV, EVar (tailV, anon)) ]
                                   PWild, None, ELit LUnit ]))))
                      | pat, EPrim (rop1, [ lo; hi ]) when (rangeElem rop1).IsSome ->
                          // a NON-ordinal range source (`for x in 1.0 .. 10.0`):
                          // the inline i32 count loop stepped a float's word as
                          // an int and HUNG — materialize through RangeOps.Seq
                          // and cons-walk the list instead
                          let elem = (rangeElem rop1).Value
                          let anon = mono (TCon ("?", []))
                          let restV = { Path = path; Offset = offsetOf n + 5000000; Name = "_rest" }
                          let tailV = { Path = path; Offset = offsetOf n + 6000000; Name = "_tail" }
                          let notNull (e : Expr) =
                              EIf (EApp (EUnknown "isNull", [ e ]), ELit (LBool false), ELit (LBool true))
                          ELet (false, restV, anon, rangeMaterialize (offsetOf n) elem lo hi,
                            EWhile (notNull (EVar (restV, anon)),
                              (let hp, hb = consHead pat (loopBody body)
                               EMatch (EVar (restV, anon),
                                 [ PCons (hp, PVar (tailV, anon)), None,
                                     ESeq [ hb
                                            EAssign (restV, EVar (tailV, anon)) ]
                                   PWild, None, ELit LUnit ]))))
                      | pat, coll when (dictTryFind arrKinds (offsetOf range)) = Some "list" ->
                          // for x in xs (a LIST): a cons walk. The binder may
                          // destructure, so the element binds through the
                          // cons pattern itself.
                          let anon = mono (TCon ("?", []))
                          let restV = { Path = path; Offset = offsetOf n + 5000000; Name = "_rest" }
                          let tailV = { Path = path; Offset = offsetOf n + 6000000; Name = "_tail" }
                          let notNull (e : Expr) =
                              EIf (EApp (EUnknown "isNull", [ e ]), ELit (LBool false), ELit (LBool true))
                          ELet (false, restV, anon, coll,
                            EWhile (notNull (EVar (restV, anon)),
                              (let hp, hb = consHead pat (loopBody body)
                               EMatch (EVar (restV, anon),
                                 [ PCons (hp, PVar (tailV, anon)), None,
                                     ESeq [ hb
                                            EAssign (restV, EVar (tailV, anon)) ]
                                   PWild, None, ELit LUnit ]))))
                      | pat, coll when
                            (dictTryFind arrKinds (offsetOf range)).IsSome
                            // arrKinds also holds plain application results,
                            // so the ARRAY path only applies when inference
                            // did NOT bind the protocol's synthetic access
                            && (dictTryFind memberSites (30000000 + offsetOf n)).IsNone ->
                          // for x in arr do body  ==>  indexed while loop;
                          // a destructuring binder matches the element
                          let nm = (dictTryFind arrKinds (offsetOf range)).Value
                          let anon = mono (TCon ("?", []))
                          let av = { Path = path; Offset = offsetOf n + 2000000; Name = "_arr" }
                          let ix = { Path = path; Offset = offsetOf n + 3000000; Name = "_ix" }
                          let ish = mono (TCon ("int", []))
                          let elem = EIndex (nm, EVar (av, anon), EVar (ix, ish))
                          let inner =
                              match structBindElem elem (loopBody body) with
                              | Some e -> e
                              | None ->
                              match pat with
                              | PVar (iv, isch) -> ELet (false, iv, isch, elem, loopBody body)
                              | p -> EMatch (elem, [ p, None, loopBody body ])
                          ELet (false, av, anon, coll,
                            ELet (false, ix, ish, ELit (LInt "0"),
                              EWhile (EPrim ("<", [ EVar (ix, ish); EArrayLen (nm, EVar (av, anon)) ]),
                                ESeq [ inner
                                       EAssign (ix, EPrim ("+", [ EVar (ix, ish); ELit (LInt "1") ])) ])))
                      | pat, coll ->
                          // the enumerator protocol. Inference bound three
                          // member accesses at synthetic offsets derived from
                          // the loop's first token; each is either an
                          // interface method (vtable dispatch) or a concrete
                          // member (a lifted function).
                          let fo = offsetOf n
                          let synth (txt : string) (base_ : int) : Token =
                              { Kind = Ident; Text = txt; Leading = []; Trailing = []; Offset = base_ + fo }
                          let call (t : Token) (recv : Expr) (withUnit : bool) : Expr option =
                              if (memberAt t).IsNone then None
                              else
                                  let owner, d = (memberAt t).Value
                                  let args = if withUnit then [ ELit LUnit ] else []
                                  match dictTryFind ifaces owner with
                                  | Some ms when ms |> List.exists (fun (m, _) -> m = t.Text) ->
                                      Some (EIfaceCall (owner, ifaceMethodName t, recv, args))
                                  // a concrete member of a GENERIC class is
                                  // stamped per instantiation like any other
                                  // generic function; the protocol's call has
                                  // to name the stamp
                                  | _ -> Some (EApp (memberFn t d, recv :: args))
                          let anon = mono (TCon ("?", []))
                          let enV = { Path = path; Offset = fo + 4000000; Name = "_en" }
                          (match call (synth "GetEnumerator" 30000000) (lowerExpr (GNode range)) true,
                                 call (synth "MoveNext" 40000000) (EVar (enV, anon)) true,
                                 call (synth "Current" 50000000) (EVar (enV, anon)) false with
                           | Some g, Some m, Some c ->
                               let inner =
                                   match structBindElem c (loopBody body) with
                                   | Some e -> e
                                   | None ->
                                   match pat with
                                   | PVar (iv, isch) ->
                                       ELet (false, iv, isch, c, loopBody body)
                                   | p ->
                                       // tuple binders destructure the
                                       // current element
                                       EMatch (c, [ p, None, loopBody body ])
                               // dispose the enumerator when the walk ends,
                               // exactly as F# does — but only when inference
                               // bound a Dispose (the enumerator IS
                               // disposable); a bare enumerator is left alone
                               let loop =
                                   match call (synth "Dispose" 60000000) (EVar (enV, anon)) true with
                                   | Some d -> tryFinally (fo + 6000000) (EWhile (m, inner)) d
                                   | None -> EWhile (m, inner)
                               ELet (false, enV, anon, g, loop)
                           | _ -> note (offsetOf n) "for-in (no GetEnumerator on the source)"))
                 // `for i = lo to hi do body` (and `downto`): the classic
                 // counted loop, one bound each side
                 | [ ip ], [ lo; hi; body ] when
                       tokensOf n
                       |> List.exists (fun t -> t.Kind = Keyword && (t.Text = "to" || t.Text = "downto")) ->
                     let down =
                         tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "downto")
                     let iv, isch =
                         match lowerPat ip with
                         | PVar (v, sch) -> v, sch
                         | _ ->
                             { Path = path; Offset = offsetOf n + 19000000; Name = "_i" },
                             mono (TCon ("int", []))
                     let hiV = { Path = iv.Path; Offset = iv.Offset + 1000000; Name = "_hi" }
                     // STOP AT the bound rather than stepping past it: with
                     // hi = Int32.MaxValue the increment wraps to MinValue and
                     // `i <= hi` is true forever (an `i - 1` at MinValue is the
                     // same loop going down). F# guarantees these terminate,
                     // and the fsc integer-loop suite is where it showed.
                     let goV = { Path = iv.Path; Offset = iv.Offset + 1200000; Name = "_go" }
                     let bsch = mono (TCon ("bool", []))
                     let cmp = if down then ">=" else "<="
                     let cmp2 = if down then "<=" else ">="
                     let stepOp = if down then "-" else "+"
                     ELet (false, iv, isch, lowerExpr (GNode lo),
                       ELet (false, hiV, isch, lowerExpr (GNode hi),
                         ELet (false, goV, bsch, EPrim (cmp, [ EVar (iv, isch); EVar (hiV, isch) ]),
                           EWhile (EVar (goV, bsch),
                             ESeq [ loopBody body
                                    // the LAST-iteration test is an ORDERING
                                    // one, not `=`: a synthetic `=` here goes
                                    // through structural equality and
                                    // dispatches on a raw int
                                    EIf (EPrim (cmp2, [ EVar (iv, isch); EVar (hiV, isch) ]),
                                         EAssign (goV, ELit (LBool false)),
                                         EAssign (iv, EPrim (stepOp, [ EVar (iv, isch); ELit (LInt "1") ]))) ]))))
                 | _ -> note (offsetOf n) "for loop shape")
            | WhileExpr ->
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ c; b ] -> EWhile (lowerExpr (GNode c), lowerExpr (GNode b))
                 | _ -> note (offsetOf n) "while shape")
            | TryExpr when
                    n.Children
                    |> List.exists (fun c ->
                        match c with
                        | GToken t -> t.Kind = Keyword && t.Text = "finally"
                        | _ -> false) ->
                (match nodesOf n |> List.filter (fun m -> isExprish m.NodeKind) with
                 | [ b; f ] ->
                     tryFinally (offsetOf n) (lowerExpr (GNode b)) (lowerExpr (GNode f))
                 | [ b ] -> lowerExpr (GNode b)
                 | _ -> note (offsetOf n) "try/finally shape")
            | TryExpr ->
                let body =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind <> MatchClause && isExprish m.NodeKind)
                    |> List.map (fun m -> lowerExpr (GNode m))
                let cases =
                    nodesOf n
                    |> List.filter (fun m -> m.NodeKind = MatchClause)
                    |> List.map (fun cl ->
                        let pats = nodesOf cl |> List.filter (fun m -> isPatKind m.NodeKind)
                        let hasWhen = tokensOf cl |> List.exists (fun t -> t.Kind = Keyword && t.Text = "when")
                        let exprs = nodesOf cl |> List.filter (fun m -> isExprish m.NodeKind)
                        let exSch = mono (TCon ("exn", []))
                        let rrv = { Path = path; Offset = offsetOf cl + 28000000; Name = "_rrexn" }
                        let savedRr = currentReraise
                        currentReraise <- Some (rrv, exSch)
                        let guard, cbody =
                            match hasWhen, exprs with
                            | true, [ g; b ] -> Some (lowerExpr (GNode g)), lowerExpr (GNode b)
                            | _, es ->
                                (match List.tryLast es with
                                 | Some b -> None, lowerExpr (GNode b)
                                 | None -> None, ELit LUnit)
                        currentReraise <- savedRr
                        let pat =
                            match pats with
                            | [ p ] -> lowerPat p
                            | [] -> PWild
                            | ps -> POr (alignOrBinders (List.map lowerPat ps))
                        PAs (pat, rrv, exSch), guard, cbody)
                (match List.tryLast body with
                 | Some b -> ETry (b, cases)
                 | None -> note (offsetOf n) "try shape")
            | BraceExpr -> note (offsetOf n) "computation/sequence body"
            | ErrorNode -> note (offsetOf n) "error node"
            | _ -> note (offsetOf n) ("node " + string n.NodeKind)

    and lowerBlock (items : GreenNode list) : Expr =
        match items with
        | [] -> ELit LUnit
        | [ last ] when last.NodeKind <> LetDecl -> lowerExpr (GNode last)
        | item :: rest ->
            if item.NodeKind = LetDecl then
                // `use x = e` is `let` plus disposal at the end of the scope:
                // the rest of the block becomes the body of a try/finally
                // whose finalizer is the Dispose inference parked at the
                // `use` keyword's synthetic offset
                let disposeOf (v : VarId) (sch : Scheme) (tail : Expr) : Expr =
                    if not (item.Children
                            |> List.exists (fun c ->
                                match c with
                                | GToken t -> t.Kind = Keyword && t.Text = "use"
                                | _ -> false)) then tail
                    else
                        match synthCall 95000000 (offsetOf item) "Dispose" (EVar (v, sch)) true with
                        | Some d -> tryFinally (offsetOf item) tail d
                        // nothing bound: the receiver's type never took
                        // shape. Inference has already said so for a type it
                        // KNOWS; here the binding is just a `let`
                        | None -> tail
                match lowerLetParts item with
                | Some (SimpleLet (isRec, v, sch, rhs, cont)) ->
                    let tail =
                        match cont, rest with
                        | Some c, [] -> c
                        | Some c, _ -> ESeq [ c; lowerBlock rest ]
                        | None, _ -> lowerBlock rest
                    // `use p = fixed x`: pin through Pinnable for the
                    // binding's scope, unpin on every exit path
                    (match rhs with
                     | EApp (EUnknown "fixed", [ EApp (EUnknown "$addr", [ tgt ]) ]) ->
                         // `use p = fixed &target`: address the LOCATION —
                         // heap containers pin in place (live aliasing), a
                         // stack struct bounces via a pinned heap temp with
                         // copy-back at scope exit
                         let tail2 =
                             match cont, rest with
                             | Some c, [] -> c
                             | Some c, _ -> ESeq [ c; lowerBlock rest ]
                             | None, _ -> lowerBlock rest
                         ELet (isRec, v, sch, EApp (EUnknown "$fixaddr", [ tgt ]),
                               tryFinally (offsetOf item) tail2
                                   (EApp (EUnknown "$fixfree", [ tgt; EVar (v, sch) ])))
                     | EApp (EUnknown "fixed", [ xe ]) ->
                         let fixedOff =
                             Green.tokens (GNode item)
                             |> List.tryFind (fun t -> t.Kind = Ident && t.Text = "fixed")
                             |> Option.map (fun t -> t.Offset)
                         (match fixedOff with
                          | Some fo ->
                              let fxv = { Path = path; Offset = 87000000 + fo; Name = "$fx" }
                              let recvE = EVar (fxv, anonScheme)
                              let pinE =
                                  match synthCall 85000000 fo "Pin" recvE false with
                                  | Some e -> e
                                  | None -> note fo "fixed: no Pinnable instance"
                              let unpinE =
                                  match synthCall 86000000 fo "Unpin" recvE false with
                                  | Some e -> e
                                  | None -> ELit LUnit
                              ELet (false, fxv, anonScheme, xe,
                                    ELet (isRec, v, sch, pinE,
                                          tryFinally (offsetOf item) tail unpinE))
                          | None ->
                              let rhs = if (dictTryFind cellFields (v.Path, v.Offset)).IsSome then EApp (EUnknown "$forcecell", [ rhs ]) else rhs
                              ELet (isRec, v, sch, rhs, disposeOf v sch tail))
                     | _ ->
                         let rhs = if (dictTryFind cellFields (v.Path, v.Offset)).IsSome then EApp (EUnknown "$forcecell", [ rhs ]) else rhs
                         ELet (isRec, v, sch, rhs, disposeOf v sch tail))
                | Some (DestructureLet (pat, rhs, cont)) ->
                    let obs = drainRecPats ()
                    let tail =
                        match cont, rest with
                        | Some c, [] -> c
                        | Some c, _ -> ESeq [ c; lowerBlock rest ]
                        | None, _ -> lowerBlock rest
                    EMatch (rhs, [ pat, None, wrapRecPatBody obs tail ])
                | Some (StructLet (bs, tn, rhs, cont)) ->
                    let tail =
                        match cont, rest with
                        | Some c, [] -> c
                        | Some c, _ -> ESeq [ c; lowerBlock rest ]
                        | None, _ -> lowerBlock rest
                    structLetElems bs tn rhs tail
                | None -> ESeq [ note (offsetOf item) "let shape"; lowerBlock rest ]
            else
                match rest with
                | [] -> lowerExpr (GNode item)
                | _ ->
                    match lowerBlock rest with
                    | ESeq tail -> ESeq (lowerExpr (GNode item) :: tail)
                    | other -> ESeq [ lowerExpr (GNode item); other ]

    /// Lift one member of class `name` to a top-level function taking the
    /// receiver first, and return the name it was declared under together
    /// with the function it became.
    and liftMemberIn (name : string) (m : GreenNode) : (string * VarId) list =
        let accessorNodes = nodesOf m |> List.filter (fun a -> a.NodeKind = AccessorDecl)
        if not (List.isEmpty accessorNodes) then liftAccessors name m accessorNodes
        else (match liftPlainMember name m with Some e -> [ e ] | None -> [])

    /// `member x.P with get() = ... and set v = ...` becomes two functions:
    /// the property reader `P` and the writer `set_P`.
    and liftAccessors (name : string) (m : GreenNode) (accessorNodes : GreenNode list) : (string * VarId) list =
        let idents = tokensOf m |> List.filter (fun t -> t.Kind = Ident)
        let selfTok, nameTok =
            match idents with
            | [ slf; nm ] -> Some slf, Some nm
            | [ nm ] -> None, Some nm
            | _ -> None, None
        match nameTok |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
        | None -> []
        | Some propDef ->
            let results = vecNew<string * VarId> ()
            for acc in accessorNodes do
                let kindTok = tokensOf acc |> List.tryFind (fun t -> t.Kind = Ident)
                let isSetter = (kindTok |> Option.map (fun t -> t.Text)) = Some "set"
                let defAt =
                    if isSetter then kindTok |> Option.bind (fun t -> dictTryFind defsAt t.Offset)
                    else Some propDef
                match defAt with
                | None -> ()
                | Some d ->
                    let sch = schemeOf d
                    let selfSch =
                        match sch.Body with
                        | TFun (a, _) -> mono a
                        | _ -> mono (TCon (name, []))
                    let selfBind =
                        match selfTok |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
                        | Some sd -> varIdOf sd, selfSch
                        | None -> { Path = path; Offset = d.Offset + 200000000; Name = "this" }, selfSch
                    let savedSelf = currentSelf
                    currentSelf <- Some selfBind
                    let mutable seenEq = false
                    let bodies = vecNew<GreenNode> ()
                    for c in acc.Children do
                        match c with
                        | GToken t when t.Kind = Operator && t.Text = "=" -> seenEq <- true
                        | GNode b when seenEq && isExprish b.NodeKind -> vecAdd bodies b
                        | _ -> ()
                    let body = lowerBlock (vecToList bodies)
                    currentSelf <- savedSelf
                    // a lone `()` marks a no-argument getter, not a parameter
                    let ps =
                        nodesOf acc
                        |> List.filter (fun p -> isPatKind p.NodeKind)
                        |> List.filter (fun p -> not (List.isEmpty (Green.tokens (GNode p) |> List.filter (fun t -> t.Kind = Ident))))
                    // a TUPLED accessor (`get (i : int, j : int)`, a two-index
                    // indexer) is a structured parameter: destructure it as a
                    // plain member does. Dropping the binders left `i` and `j`
                    // unbound and the accessor a stub
                    let binds, body =
                        match paramBinds ps with
                        | bs, [] -> bs, body
                        | _, _ -> paramBindsFull ps body
                    vecAdd decls (DLet (false, varIdOf d, sch, ELam (selfBind :: binds, body)))
                    // the SETTER surfaces too — as `set_P`, which is the name
                    // an interface's settable property dispatches through
                    if isSetter then vecAdd results ("set_" + propDef.Name, varIdOf d)
                    else vecAdd results (d.Name, varIdOf d)
            vecToList results

    and liftPlainMember (name : string) (m : GreenNode) : (string * VarId) option =
        let mutable seenEq = false
        let idents = vecNew<Token> ()
        let pats = vecNew<GreenNode> ()
        let bodies = vecNew<Green> ()
        for c in m.Children do
            match c with
            | GToken t when t.Kind = Operator && t.Text = "=" && not seenEq -> seenEq <- true
            | GToken t when not seenEq && t.Kind = Ident -> vecAdd idents t
            | GNode pn when not seenEq && isPatKind pn.NodeKind -> vecAdd pats pn
            | GNode b when seenEq && isExprish b.NodeKind -> vecAdd bodies c
            | _ -> ()
        let selfTok, nameTok =
            match vecToList idents with
            | [ slf; nm ] -> Some slf, Some nm
            | [ nm ] -> None, Some nm
            | _ -> None, None
        match nameTok |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
        | Some d ->
            let sch = schemeOf d
            let selfSch =
                match sch.Body with
                | TFun (a, _) -> mono a
                | _ -> mono (TCon (name, []))
            let selfBind =
                match selfTok |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
                | Some sd -> varIdOf sd, selfSch
                | None -> { Path = path; Offset = d.Offset + 200000000; Name = "this" }, selfSch
            let isStaticM = tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static")
            // save, don't clear: a nested object expression's members lift
            // from INSIDE this body, and clearing killed the enclosing self
            // for everything after them
            let savedSelf = currentSelf
            if not isStaticM then currentSelf <- Some selfBind
            let body = lowerBlock (vecToList bodies |> List.choose (fun c -> match c with GNode x -> Some x | _ -> None))
            currentSelf <- savedSelf
            let ps = vecToList pats
            let binds, mbody =
                if List.isEmpty ps then [], body
                else
                    match paramBinds ps with
                    | bs, [] -> bs, body
                    | _ ->
                        // same rule as SimpleLet: curried destructure, so a
                        // struct-pattern parameter keeps its binders
                        let bs, bodyW = paramBindsFull ps body
                        bs, bodyW
            let allBinds =
                if not isStaticM then selfBind :: binds
                elif List.isEmpty binds then
                    // a static property is re-evaluated per access, so it
                    // lifts to a function of unit rather than a value
                    // initializer that every program would have to run
                    [ { Path = synPath; Offset = d.Offset + 500000; Name = "_unit" }, mono tUnit ]
                else binds
            vecAdd decls (DLet (false, varIdOf d, sch, ELam (allBinds, mbody)))
            // `member inline` / `static member inline` — same marker as
            // `let inline`; the token is a direct child of the MemberDecl
            if tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "inline") then
                vecAdd decls (DExport (varIdOf d, "$inline"))
            Some (d.Name, varIdOf d)
        | None -> None

    /// Expand `let struct(a, b) = rhs in body` into a struct binding plus
    /// one field read per binder — the struct itself is an ordinary value.
    /// A loop body. Inside a list comprehension the body IS the yielded
    /// element, so it is consed onto the accumulator instead of being run
    /// for its effect; the sink is consumed here, so a loop NESTED in the
    /// body is an ordinary loop again.
    and loopBody (body : GreenNode) : Expr =
        match yieldInto with
        | None -> lowerExpr (GNode body)
        | Some acc ->
            yieldInto <- None
            let e = lowerExpr (GNode body)
            yieldInto <- Some acc
            EAssign (acc, EPrim ("::", [ e; EVar (acc, anonScheme) ]))

    /// Curried parameters INCLUDING struct-tuple ones: each parameter keeps
    /// its own binder; a struct pattern's fields are read out of a synthetic
    /// argument in the body (lowerPat has no struct form — it lowered to
    /// PWild and the binders surfaced as phantom captures).
    and paramBindsFull (pats : GreenNode list) (body : Expr) : (VarId * Scheme) list * Expr =
        let mutable bodyW = body
        let binds =
            pats
            |> List.map (fun p ->
                let core =
                    if p.NodeKind = ParenPat then
                        match nodesOf p |> List.filter (fun m -> isPatKind m.NodeKind) with
                        | [ one ] when one.NodeKind = StructTuplePat -> one
                        | _ -> p
                    else p
                if core.NodeKind = StructTuplePat then
                    let elems = structElems core
                    let tn =
                        match dictTryFind fieldOwners (offsetOf core) with
                        | Some o -> o
                        | None -> "StructTuple" + string elems.Length
                    let arg = { Path = synPath; Offset = offsetOf core + 650000; Name = "_sarg" }
                    let sch = mono (TCon (tn, []))
                    bodyW <- structLetElems elems tn (EVar (arg, sch)) bodyW
                    arg, sch
                else
                match lowerPat p with
                | PVar (v, s) -> v, s
                | PLit LUnit -> { Path = path; Offset = offsetOf p; Name = "_unit" }, mono tUnit
                | other ->
                    let arg = { Path = synPath; Offset = offsetOf p + 660000; Name = "_arg" }
                    let sch = mono (TCon ("?", []))
                    bodyW <- EMatch (EVar (arg, sch), [ other, None, bodyW ])
                    arg, sch)
        binds, wrapRecPatBody (drainRecPats ()) bodyW

    /// Bind the elements of a struct-tuple pattern from its fields. A simple
    /// binder reads its ItemN directly; a STRUCTURED element (a nested tuple,
    /// a constructor pattern) binds the field whole and matches it — its own
    /// binders are inside the ELEMENT, not extra slots of the struct.
    and structLetElems (elems : GreenNode list) (tn : string) (rhs : Expr) (body : Expr) : Expr =
        let slotOf (m : GreenNode) =
            Green.tokens (GNode m)
            |> List.filter (fun t -> t.Kind = Ident)
            |> List.tryHead
            |> Option.bind (fun t -> dictTryFind defsAt t.Offset)
            |> Option.map (fun d -> varIdOf d, schemeOf d)
        let structured (m : GreenNode) =
            m.NodeKind = AppPat
            || ((m.NodeKind = ParenPat || m.NodeKind = TuplePat)
                && List.length (structElems m) > 1)
        if elems |> List.forall (fun m -> not (structured m) && (slotOf m).IsNone) then body
        else
        let anchor = match elems with e :: _ -> offsetOf e | [] -> 0
        let tmp = { Path = path; Offset = anchor + 4000000; Name = "_st" }
        let tsch = mono (TCon (tn, []))
        let inner =
            List.foldBack
                (fun (i, m : GreenNode) acc ->
                    let field = EField (EVar (tmp, tsch), "Item" + string (i + 1), tn)
                    if structured m then
                        let et = { Path = path; Offset = offsetOf m + 4300000; Name = "_se" }
                        let esch = mono (TCon ("?", []))
                        ELet (false, et, esch, field, EMatch (EVar (et, esch), [ lowerPat m, None, acc ]))
                    else
                        match slotOf m with
                        | Some (v, vsch) -> ELet (false, v, vsch, field, acc)
                        | None -> acc)
                (elems |> List.mapi (fun i b -> i, b))
                body
        ELet (false, tmp, tsch, rhs, inner)

    /// The TEST half of a struct-tuple pattern, as a guard.
    ///
    /// `structLetElems` only ever BINDS: a struct tuple clause lowers to
    /// `PVar tmp` — which matches anything — and reads the elements out into
    /// the binders. That is right for `| struct (a, b) ->`, and silently wrong
    /// the moment an element is a TEST rather than a binder, because nothing
    /// then distinguishes the clause from a wildcard. `match struct (7, "b")
    /// with struct (0, s)` took the FIRST arm and bound s = "b".
    ///
    /// A guard is the exact remedy, not an approximation: a clause whose guard
    /// fails falls through to the next clause, which is precisely what a
    /// refutable element means. Each test is spelled as a match returning a
    /// bool so that ANY sub-pattern works — a literal, a union case, a nested
    /// struct — and the binders inside those elements still reach the body,
    /// since `structLetElems` wraps it for exactly the elements this skips.
    and structElemGuard (elems : GreenNode list) (tn : string) (recv : Expr) : Expr option =
        let rec irrefutable (m : GreenNode) : bool =
            match m.NodeKind with
            | WildcardPat -> true
            | IdentPat ->
                // a NULLARY UNION CASE written as a bare name is a test, not a
                // binder — `| struct (None, x) ->` must not match a Some
                (match Green.tokens (GNode m) |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead with
                 | Some t ->
                     (match dictTryFind useDefs t.Offset with
                      | Some d -> d.Kind <> Resolve.DefCase
                      | None -> true)
                 | None -> true)
            | ParenPat ->
                (match nodesOf m |> List.filter (fun x -> isPatKind x.NodeKind) with
                 | [ one ] -> irrefutable one
                 | _ -> false)
            | _ -> false
        let tests =
            elems
            |> List.mapi (fun i m -> i, m)
            |> List.filter (fun (_, m) -> not (irrefutable m))
            |> List.map (fun (i, m) ->
                let field = EField (recv, "Item" + string (i + 1), tn)
                EMatch (field,
                        [ lowerPat m, None, ELit (LBool true)
                          PWild, None, ELit (LBool false) ]))
        match tests with
        | [] -> None
        | t :: rest -> Some (List.fold (fun a b -> EPrim ("&&", [ a; b ])) t rest)

    /// Classify and lower a LetDecl node.
    and lowerLetParts (n : GreenNode) : LetShape option =
        // `and g ...` continues a `let rec` group: the `rec` sits on the
        // group's FIRST member, but every member of it is recursive
        let isRec =
            tokensOf n
            |> List.exists (fun t -> t.Kind = Keyword && (t.Text = "rec" || t.Text = "and"))
        let hasIn = tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "in")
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
        let isDestructure =
            (vecToList before |> List.exists (fun c -> match c with GToken t -> t.Kind = Comma | _ -> false))
            // `let (x, y) as whole = e` — an as-pattern binds BOTH the parts
            // and the whole, so it is a destructure however simple its inner
            // pattern is. Read as a simple binding it took the first name it
            // saw (`x`) and bound the entire value to it.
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
                        // `let (Some v) = …` (AppPat) and or-alternatives
                        // (`let (This a | That a) = …`, the bar token) are
                        // destructures, not simple bindings
                        | GNode inner -> inner.NodeKind = ConsPat || inner.NodeKind = ListPat || inner.NodeKind = AppPat)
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
                            (match Green.tokens (GNode one) |> List.tryHead with
                             | Some t ->
                                 (match dictTryFind useDefs t.Offset with
                                  | Some d -> d.Kind = Resolve.DefCase
                                  | None -> false)
                             | None -> false)
                        | _ -> false)
                // a BARE list/cons pattern (`let [v] = …`, `let h :: t = …`)
                // is a destructure too: as a "simple" let it bound the name
                // to the WHOLE list
                | [ p ] ->
                    p.NodeKind = WildcardPat || p.NodeKind = LiteralPat
                    || p.NodeKind = StructTuplePat || p.NodeKind = ListPat
                    // ArrayPat belongs with them: `let [| a; b |] = arr`
                    // bound `a` to the WHOLE array, and the next use of it
                    // failed as a type error somewhere else entirely
                    || p.NodeKind = ArrayPat
                    || p.NodeKind = ConsPat || p.NodeKind = RecordPat
                | _ -> false)
        let bodyExprs =
            vecToList after
            |> List.choose (fun c -> match c with GNode m when isExprish m.NodeKind -> Some m | _ -> None)
        // `let x = e in cont`: the last expression is the continuation
        let rhsExprs, cont =
            if hasIn && bodyExprs.Length >= 2 then
                bodyExprs |> List.take (bodyExprs.Length - 1),
                Some (lowerExpr (GNode (List.last bodyExprs)))
            else bodyExprs, None
        // `let struct(a, b) = rhs`
        match pats with
        | [ sp ] when sp.NodeKind = StructTuplePat ->
            if structSlots sp |> List.forall Option.isNone then None
            else
                let elems = structElems sp
                let tn =
                    match dictTryFind fieldOwners (offsetOf sp) with
                    | Some o -> o
                    | None -> "StructTuple" + string elems.Length
                Some (StructLet (elems, tn, lowerBlock rhsExprs, cont))
        | _ ->
        if isDestructure then
            // `let (k, v) = e` carries ONE flat ParenPat; the tuple pattern
            // is its comma-separated inner pats. A BAR in the parens is
            // ALTERNATION, not a tuple — flattening `(This a | That a)` into
            // PTuple matched nothing and the binding trapped; lower the whole
            // ParenPat instead, which builds the POr.
            let parenHasBar =
                match pats with
                | [ p ] when p.NodeKind = ParenPat ->
                    tokensOf p |> List.exists (fun t -> t.Kind = Operator && t.Text = "|")
                | _ -> false
            let flat =
                match pats with
                | [ p ] when p.NodeKind = ParenPat && not parenHasBar ->
                    p.Children |> List.choose (fun c -> match c with GNode m when isPatKind m.NodeKind -> Some m | _ -> None)
                | ps -> ps
            match flat with
            // `let () = ()` — the parens held no sub-pattern; the paren
            // pattern ITSELF is the unit pattern (binds nothing, asserts)
            | [] -> Some (DestructureLet (lowerPat (List.head pats), lowerBlock rhsExprs, cont))
            | [ one ] -> Some (DestructureLet (lowerPat one, lowerBlock rhsExprs, cont))
            | ps -> Some (DestructureLet (PTuple (List.map lowerPat ps), lowerBlock rhsExprs, cont))
        else
        match pats with
        | namePat :: paramPats ->
            (match Green.tokens (GNode namePat) |> List.tryFind (fun t -> t.Kind = Ident) |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
             | Some d ->
                 let body = lowerBlock rhsExprs
                 let rhs =
                     if List.isEmpty paramPats then body
                     else
                         match paramBinds paramPats with
                         | binds, [] -> ELam (binds, body)
                         | _ ->
                             // structured parameters keep their own binders:
                             // the curried path destructures each in the
                             // body (a STRUCT pattern's fields read out, a
                             // tuple matched) — collapsing to one tupled
                             // argument lost struct binders to PWild
                             let binds, bodyW = paramBindsFull paramPats body
                             ELam (binds, bodyW)
                 Some (SimpleLet (isRec, varIdOf d, schemeOf d, rhs, cont))
             | None -> None)
        | [] -> None

    // ---- declarations -----------------------------------------------------

    let lowerTypeDecl (n : GreenNode) : unit =
        let name =
            match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) with
            | Some t ->
                // a multi-arity name was decorated by inference (Name`N, the
                // .NET spelling); the layout must carry the same key
                (match dictTryFind fieldOwners t.Offset with
                 | Some m when m.StartsWith "$tyname:" -> m.Substring 8
                 | _ -> t.Text)
            | None -> "?"
        let tyParams =
            nodesOf n
            |> List.filter (fun m -> m.NodeKind = TyParams)
            // NOT the inline constraint's own identifiers: `'Key : comparison`
            // names a class, not a parameter
            |> List.collect (fun m ->
                    m.Children
                    |> List.collect (fun c ->
                        match c with
                        | GNode w when w.NodeKind = WhenDecl -> []
                        | other -> Green.tokens other))
            |> List.filter (fun t -> t.Kind = Ident && t.Text <> "_")
            |> List.map (fun t -> t.Text)
        let caseNodes = nodesOf n |> List.filter (fun m -> m.NodeKind = UnionCase)
        let cases =
            caseNodes
            |> List.choose (fun c ->
                tokensOf c
                |> List.tryFind (fun t -> t.Kind = Ident)
                |> Option.map (fun t ->
                    let hasPayload = nodesOf c |> List.exists (fun x -> isTypeKind x.NodeKind)
                    t.Text, (if hasPayload then 1 else 0)))
        // the DECLARED payload types of each case, flattened through a tuple
        // payload (`C of string * int64` carries two slots). The backend lays
        // a case out INLINE from these — which is why they have to be the
        // declared types and not the ones a construction site happens to
        // supply: a generic case's `'a` slot stays a uniform word everywhere.
        let casePayloadNodes (c : GreenNode) : GreenNode list =
            let tys = nodesOf c |> List.filter (fun x -> isTypeKind x.NodeKind)
            // A GADT case writes its RESULT through an arrow — `Lit of int ->
            // E<int>` — and the result is NOT a payload. Recording it gave the
            // case a slot the constructor never fills, which kept every GADT
            // off the inline layout (a float payload stayed a pointer to a box)
            // and faulted outright the one time the layout was believed.
            // `tokensOf` reads DIRECT children, so an arrow inside a
            // parenthesised function-typed payload is not seen here.
            let tys =
                if List.length tys >= 2 && tokensOf c |> List.exists (fun t -> t.Text = "->")
                then tys |> List.take (List.length tys - 1)
                else tys
            match tys with
            | [ one ] when one.NodeKind = TupleType ->
                nodesOf one |> List.filter (fun x -> isTypeKind x.NodeKind)
            | many -> many
        // `| Leaf = 0uy` on every case makes this an enum: the cases are
        // integer constants, not constructors
        let enumCases =
            caseNodes
            |> List.choose (fun c ->
                let nameTok = tokensOf c |> List.tryFind (fun t -> t.Kind = Ident)
                let valTok =
                    nodesOf c
                    |> List.filter (fun m -> m.NodeKind = LiteralExpr)
                    |> List.tryPick (fun m -> tokensOf m |> List.tryHead)
                match nameTok, valTok with
                | Some nt, Some vt ->
                    let digits = vt.Text |> String.filter (fun ch -> (ch >= '0' && ch <= '9') || ch = '-')
                    Some (nt.Text, (if digits = "" then 0 else int digits))
                | _ -> None)
        let isEnum = not (List.isEmpty caseNodes) && enumCases.Length = caseNodes.Length
        if isEnum then dictSet enumTypes name true
        // A field records its TYPE, not a representation. Resolving a kind
        // here would freeze a `'a` field as boxed before anyone knows what
        // it is instantiated at; the backend derives the kind once the type
        // is concrete.
        // a type NODE's recorded name — shared by record fields and union case
        // payloads. A field at an instantiated generic renders its FULL name:
        // `Inner : KV<int,'a>` is "KV$<int.'a>". The last-ident shorthand
        // named the field after its final type ARGUMENT, which classified a
        // `KV<int,int>` field as an int
        let fieldTyName (tn0 : GreenNode) : string =
            let rec renderTy (tn : GreenNode) : string =
                let argNodes = nodesOf tn |> List.filter (fun x -> isTypeKind x.NodeKind)
                if tn.NodeKind = VarType then
                    (match Green.tokens (GNode tn) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                     | Some t -> "'" + t.Text
                     | None -> "?")
                elif tn.NodeKind = AppType && not (List.isEmpty argNodes) then
                    // head is the FIRST type child, the rest are arguments
                    (match argNodes with
                     | hd :: args when not (List.isEmpty args) ->
                         (match Green.tokens (GNode hd) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                          | Some t -> t.Text + "$<" + String.concat "." (List.map renderTy args) + ">"
                          | None -> "?")
                     | _ -> "?")
                elif tn.NodeKind = NamedType then
                    (match Green.tokens (GNode tn) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                     | Some t when List.contains t.Text tyParams -> "'" + t.Text
                     | Some t -> t.Text
                     | None -> "?")
                elif tn.NodeKind = FunType then
                    // a function field is a uniform REF ("?"), BUT if it RETURNS
                    // a bare record type param (`Draw : _ -> 'a`), record which
                    // one as "?>N": a call `g.Draw x : 'a` then recovers 'a's
                    // witness through g's instantiation (slotWitness). Keeps the
                    // "?" prefix so kind derivation is unchanged.
                    (match argNodes |> List.tryLast with
                     | Some res when res.NodeKind = VarType ->
                         (match Green.tokens (GNode res) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                          | Some t -> (match List.tryFindIndex (fun p -> p = t.Text) tyParams with Some j -> "?>" + string j | None -> "?")
                          | None -> "?")
                     | _ -> "?")
                else "?"     // tuples, arrays: uniform REFS
            renderTy tn0

        let fieldKind (f : GreenNode) : string =
            match nodesOf f |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
            | Some tn -> fieldTyName tn
            | None -> "?"
        let recordFields =
            nodesOf n
            |> List.filter (fun m -> m.NodeKind = RecordRepr)
            |> List.collect nodesOf
            |> List.filter (fun m -> m.NodeKind = RecordField)
            |> List.choose (fun f ->
                tokensOf f
                |> List.tryFind (fun t -> t.Kind = Ident)
                |> Option.map (fun t ->
                    // `?F : float` holds an OPTION, not a float — the marker
                    // must survive into the field's recorded type or a scalar
                    // inner type classifies the slot as raw packed storage
                    // (the linear backend then stored a None POINTER as f64)
                    let k = fieldKind f
                    let k = if tokensOf f |> List.exists (fun tk -> tk.Text = "?") then "Option$<" + k + ">" else k
                    t.Text, k))
        let allMemberNodes = nodesOf n |> List.filter (fun m -> m.NodeKind = MemberDecl)
        let isVal (m : GreenNode) =
            tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "val")
        let isNewCtor (m : GreenNode) =
            tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "new")
        // `val mutable X : T` declares STORAGE, not a member
        let valFields =
            allMemberNodes
            |> List.filter isVal
            |> List.choose (fun m ->
                match tokensOf m |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                | Some nameTok ->
                    let tyName =
                        match nodesOf m |> List.tryFind (fun x -> isTypeKind x.NodeKind) with
                        | Some tn when tn.NodeKind = VarType ->
                            (match Green.tokens (GNode tn) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                             | Some t -> "'" + t.Text
                             | None -> "?")
                        | Some tn ->
                            (match Green.tokens (GNode tn) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast with
                             | Some t when List.contains t.Text tyParams -> "'" + t.Text
                             | Some t -> t.Text
                             | None -> "?")
                        | None -> "?"
                    Some (nameTok.Text, tyName)
                | None -> None)
        let newCtorNodes = allMemberNodes |> List.filter isNewCtor
        let newCtorNode = List.tryHead newCtorNodes
        let memberNodes = allMemberNodes |> List.filter (fun m -> not (isVal m) && not (isNewCtor m))
        let ctorPat = nodesOf n |> List.tryFind (fun m -> isPatKind m.NodeKind)
        // `inherit Base(args)`: the base contributes the object's prefix
        let inheritNode = nodesOf n |> List.tryFind (fun m -> m.NodeKind = InheritDecl)
        // The base's name is the LAST segment of its dotted path — and the
        // path lives in the NamedType node, NOT in every token of the
        // inherit: `inherit HashNode<'k, 'v>(0)` ends in a type ARGUMENT.
        let rec baseNameTok (g : GreenNode) : Token option =
            if g.NodeKind = NamedType then
                Green.tokens (GNode g) |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
            else
                match nodesOf g |> List.tryFind (fun m -> m.NodeKind = NamedType || m.NodeKind = AppType) with
                | Some inner -> baseNameTok inner
                | None -> Green.tokens (GNode g) |> List.filter (fun t -> t.Kind = Ident) |> List.tryHead
        let baseTok = inheritNode |> Option.bind baseNameTok
        // the WRITTEN argument count of the base type: `inherit Reader<'d>`
        // must reach the one-parameter Reader even when a two-parameter
        // class of the same name was declared later (and the resolver's
        // bare-name binding therefore points at the wrong one — or at the
        // inheriting class ITSELF, which then calls its own constructor)
        let rec baseTypeNode (g : GreenNode) : GreenNode option =
            if g.NodeKind = AppType || g.NodeKind = NamedType then Some g
            else nodesOf g |> List.tryPick (fun m -> baseTypeNode m)
        let baseWrittenArity =
            match inheritNode |> Option.bind baseTypeNode with
            | Some tn when tn.NodeKind = AppType ->
                (nodesOf tn |> List.filter (fun m -> isTypeKind m.NodeKind) |> List.length) - 1
            | _ -> 0
        // the base's DECORATED name, by the same rule inference's arityName
        // applies: the first-declared arity keeps the plain name, later
        // ones carry a backtick suffix — and the emitted STRUCT types are
        // named accordingly, so the field-copy cast must agree
        let baseName =
            baseTok |> Option.map (fun t ->
                if baseWrittenArity > 0 && not (t.Text.Contains "`")
                   && (dictTryFind tyAliases ("$arity:" + t.Text + ":" + string baseWrittenArity)).IsSome
                then t.Text + "`" + string baseWrittenArity
                else t.Text)
        let baseInst =
            inheritNode |> Option.bind baseTypeNode
            |> Option.bind (fun tn -> Green.tokens (GNode tn) |> List.tryHead)
            |> Option.bind (fun t -> dictTryFind fieldOwners t.Offset)
            |> Option.bind (fun o ->
                if o.StartsWith "$baseinst:" then Some ((o.Substring 10).Split '@' |> Array.toList)
                else None)
        let baseCtorCall =
            match inheritNode, baseName with
            | Some i, Some bn ->
                let bt = match baseTok with Some t -> t | None -> Green.tokens (GNode i) |> List.filter (fun t -> t.Kind = Ident) |> List.head
                let bareBn = if bn.Contains "`" then bn.Substring (0, bn.IndexOf "`") else bn
                let bdef =
                    // the CONSTRUCTOR inference chose for these arguments —
                    // a secondary `new` is its own function
                    match dictTryFind ctorSites bt.Offset
                          |> Option.bind (fun coff ->
                              match dictTryFind defsAt coff with
                              | Some d -> Some d
                              | None -> dictTryFind foreignCtors coff) with
                    | Some d -> Some d
                    | None ->
                    match dictTryFind typeDeclDefs (bareBn + "`" + string baseWrittenArity) with
                    | Some d -> Some d
                    | None -> dictTryFind useDefs bt.Offset
                let args =
                    nodesOf i
                    |> List.filter (fun m -> isExprish m.NodeKind)
                    |> List.map (fun m -> lowerExpr (GNode m))
                let bargs = if List.isEmpty args then [ ELit LUnit ] else args
                (match bdef with
                 | Some d ->
                     // the base's WRITTEN type arguments, carried on the call.
                     // The base constructor takes a hidden witness per
                     // quantified variable and a bare `EVar` handed it none.
                     // WITNESS-ONLY. These names say what the base's type
                     // arguments ARE; they are not a request to specialize it.
                     // Asking for the clone builds an `AbstractReader$…` whose
                     // representation disagrees with instances the canonical
                     // constructor built, and a match in `Compute` then falls
                     // through to `unreachable`. Link strips the marker, keeps
                     // the names and classifies Canon.
                     let hd =
                         match baseInst with
                         | Some bi when not (List.isEmpty bi) && bi |> List.forall (fun x -> x <> "") ->
                             EVarI (varIdOf d, schemeOf d, witnessOnly :: bi)
                         | _ -> EVar (varIdOf d, schemeOf d)
                     Some (EApp (hd, bargs))
                 | None -> Some (note (offsetOf i) ("unknown base class " + bn)))
            | _ -> None
        let isStaticLet (m : GreenNode) =
            tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static")
        let staticLets = nodesOf n |> List.filter (fun m -> m.NodeKind = LetDecl && isStaticLet m)
        let classLets = nodesOf n |> List.filter (fun m -> m.NodeKind = LetDecl && not (isStaticLet m))
        for sl in staticLets do
            match lowerLetParts sl with
            | Some (SimpleLet (isRec, v, sch, rhs, _)) ->
                vecAdd decls (DLet (isRec, v, sch, rhs))
                // A GENERIC class' static RUNS SEPARATELY PER INSTANTIATION, as
                // it does in .NET: `Foo<int>` and `Foo<string>` get their own
                // storage AND their own initializer. Lifted to a single
                // top-level binding it is built once at the canonical (obj)
                // instantiation and shared — wrong for state, and unsound when
                // the value CAPTURES the instantiation: CountingHashSet's
                // Traceable holds ComputeDelta$obj closures, so a `cset<int>`
                // ran canonical code over RAW ints and put an untagged key in a
                // tagged cell. The marker tells Link the global is
                // class-parameterized; it is a NOTE, not an export, like
                // `$inline`.
                if not (List.isEmpty tyParams) then
                    vecAdd decls (DExport (v, "$classstatic:" + name))
            | _ -> vecAdd notes (offsetOf sl, "static let shape")
        let doNodes = nodesOf n |> List.filter (fun m -> m.NodeKind = BlockExpr)
        let isAbstract (m : GreenNode) =
            tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "abstract")
        let isStaticM (m : GreenNode) =
            tokensOf m |> List.exists (fun t -> t.Kind = Keyword && t.Text = "static")
        // a type whose members are all abstract declares an interface: no
        // storage, no constructor — dispatch is a separate concern
        // `type X with member ...` — an intrinsic type EXTENSION. It carries
        // no representation (that is the marker: `with` where `=` would be),
        // so it declares no record, no constructor and no vtable slot. Its
        // members are ordinary functions of the receiver, attached to a type
        // declared elsewhere — which is what an extension member IS, in F#
        // as here: static dispatch, resolved by the receiver's type.
        let isExtension =
            tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "with")
            && not (tokensOf n |> List.exists (fun t -> t.Kind = Operator && t.Text = "="))
        let isInterface =
            not isExtension
            && not (List.isEmpty memberNodes) && memberNodes |> List.forall isAbstract
            // a CONSTRUCTOR makes it a class however abstract its members:
            // `[<AbstractClass>] type Shape() = abstract Area : ...` must
            // still emit its ctor — a subclass's `inherit Shape()` calls it,
            // and classifying it as an interface stubbed every subclass ctor
            && ctorPat.IsNone
        // a class is anything with instance storage or a constructor
        let isClass =
            not isExtension
            && not isInterface
            && List.isEmpty cases && List.isEmpty recordFields && List.isEmpty valFields
            && (ctorPat.IsSome || baseName.IsSome || not (List.isEmpty classLets) || not (List.isEmpty memberNodes))

        // ---- instance state --------------------------------------------
        // primary-constructor parameters and class-level `let`s are the
        // fields; both are just names in the body, so members reach them
        // through the receiver
        let ctorParamDefs =
            match ctorPat with
            | Some p ->
                Green.tokens (GNode p)
                |> List.filter (fun t -> t.Kind = Ident)
                |> List.choose (fun t -> dictTryFind defsAt t.Offset)
                |> List.filter (fun d -> d.Kind = Resolve.DefParam)
            | None -> []
        // the NODE rides along: the constructor below replays the class body
        // in SOURCE order, and `let` and `do` interleave there
        let classLetNodes =
            classLets
            |> List.choose (fun l ->
                let isMutable =
                    Green.tokens (GNode l)
                    |> List.exists (fun t -> t.Kind = Keyword && t.Text = "mutable")
                match lowerLetParts l with
                | Some (SimpleLet (isRec, v, sch, rhs, _)) ->
                    if isMutable then dictSet cellFields (v.Path, v.Offset) true
                    Some (l, (isRec, v, sch, rhs))
                | _ -> None)
        let classLetParts = classLetNodes |> List.map snd
        // A class-level `let` may shadow a constructor parameter of the same
        // name (`let mutable key = key`). That is ONE piece of state: keep
        // the shadowing binding, since it is what the members see.
        // A constructor parameter only becomes instance state if a member
        // reads it. One that merely feeds a `let`, a `do` or the base
        // constructor lives and dies inside the constructor.
        let rec memberIdents (m : GreenNode) : Token list =
            if m.NodeKind = MemberDecl then Green.tokens (GNode m) |> List.filter (fun t -> t.Kind = Ident)
            else nodesOf m |> List.collect memberIdents
        let readByMembers =
            nodesOf n
            |> List.collect memberIdents
            |> List.choose (fun t -> dictTryFind useDefs t.Offset)
            |> List.map (fun d -> d.Path, d.Offset)
        let ctorParamDefs =
            ctorParamDefs
            |> List.filter (fun d -> List.contains (d.Path, d.Offset) readByMembers)
        let allFields =
            (ctorParamDefs |> List.map (fun d -> varIdOf d, schemeOf d))
            @ (classLetParts |> List.map (fun (_, v, sch, _) -> v, sch))
        let instanceFields =
            allFields
            |> List.filter (fun (v, _) ->
                not (allFields |> List.exists (fun (w, _) -> w.Name = v.Name && w.Offset > v.Offset)))

        // Mirrors inference: with no primary constructor the FIRST `new` is
        // what the type name denotes; the rest live at their own keyword.
        let ctorDefOf (isFirst : bool) (nc : GreenNode) =
            if isFirst && ctorPat.IsNone then
                tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) |> Option.bind (fun t -> dictTryFind defsAt t.Offset)
            else
                tokensOf nc |> List.tryFind (fun t -> t.Kind = Keyword && t.Text = "new")
                |> Option.bind (fun t -> dictTryFind defsAt t.Offset)
        // `new(...)` constructors: a type may declare several, and each is
        // its own function so a call site can pick between them
        let emitExplicitCtors () =
            newCtorNodes
            |> List.iteri (fun i nc ->
                match ctorDefOf (i = 0) nc with
                | Some cd ->
                    let ps = nodesOf nc |> List.filter (fun m -> isPatKind m.NodeKind)
                    let bodies = nodesOf nc |> List.filter (fun m -> isExprish m.NodeKind)
                    let body =
                        match lowerBlock bodies with
                        | ERecord (rn, fs) when rn = "?" -> ERecord (name, fs)
                        | other -> other
                    let rhs =
                        match paramBinds ps with
                        | binds, [] -> ELam (binds, body)
                        | _, structured ->
                            let arg = { Path = synPath; Offset = cd.Offset + 600000; Name = "_arg" }
                            let asch = mono (TCon ("?", []))
                            (match structured with
                             | [ p ] -> ELam ([ arg, asch ], EMatch (EVar (arg, asch), [ p, None, body ]))
                             | pps -> ELam ([ arg, asch ], EMatch (EVar (arg, asch), [ PTuple pps, None, body ])))
                    vecAdd decls (DLet (false, varIdOf cd, schemeOf cd, rhs))
                    // the FIRST `new` doubles as the type-name constructor,
                    // but a use may still bind to the `new` KEYWORD's own
                    // definition — alias it so neither spelling is unbound
                    if i = 0 && ctorPat.IsNone then
                        (match tokensOf nc |> List.tryFind (fun t -> t.Kind = Keyword && t.Text = "new")
                               |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
                         | Some kd when kd.Offset <> cd.Offset ->
                             vecAdd decls (DLet (false, varIdOf kd, schemeOf kd, EVar (varIdOf cd, schemeOf cd)))
                         | _ -> ())
                | None -> ())

        if not (List.isEmpty valFields) then
            // declared storage: the type IS these fields
            if pendingStruct then vecAdd structNames name
            vecAdd decls (DRecord (name, tyParams, valFields, pendingStruct))
            emitExplicitCtors ()
            // `type E() = val mutable X : int` — a PRIMARY constructor on a
            // type whose storage is declared. F# gives it one that
            // zero-initializes every field; without it `E()` named a
            // constructor nothing emitted, and the type could only be built
            // by an explicit `new`.
            (match ctorPat, tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
             | Some cp, Some tyDef when List.isEmpty newCtorNodes ->
                 let zeroFor (tn : string) : Expr =
                     match tn with
                     | "int" | "int16" | "uint16" | "byte" | "sbyte" | "char" | "bool" | "nativeint" -> ELit (LInt "0")
                     | "uint32" -> ELit (LInt "0")
                     | "int64" | "uint64" -> ELit (LInt "0L")
                     | "float" | "float32" | "float16" -> ELit (LFloat "0.0")
                     | _ -> ELit LNull
                 let build = ERecord (name, valFields |> List.map (fun (f, tn) -> f, zeroFor tn))
                 let anon = mono (TCon ("?", []))
                 let arg = { Path = path; Offset = offsetOf cp + 4400000; Name = "_unit" }
                 vecAdd decls (DLet (false, varIdOf tyDef, schemeOf tyDef, ELam ([ arg, anon ], build)))
             | _ -> ())
        if isClass then
            for v, _ in instanceFields do dictSet fieldOfVar (v.Path, v.Offset) (name, v.Name)
            if pendingStruct then
                vecAdd structNames name
                dictSet structCtorFields name (instanceFields |> List.map (fun (v, _) -> v.Name))
            // field TYPE names travel with the class layout so the C
            // backend can honor struct-field value semantics; a MUTABLE
            // let's slot holds a CELL, marked "&" — the pod value is one
            // dereference in
            let clsFieldTy ((v : VarId), (sch : Scheme)) : string * string =
                let tn =
                    match prune sch.Body with
                    | TCon (n2, []) -> n2
                    // a bare generic field carries its var as a `#id` MARKER (the
                    // spelling instantiations already use), so the stamper can
                    // substitute it in a stamped sub's DFieldSubst layout — and a
                    // CONSTRUCTED type keeps its marker-carrying name rather than
                    // collapsing to "?": `keys : 'a[]` is a POINTER whatever 'a
                    // is, and "?" hid that — the stamped MutableHashSetEnumerator
                    // then fell to the FK_TAGGED fallback while its concrete
                    // `count : int` slot was stored raw, and the collector
                    // chased the raw count as a pointer (the mmc trace_edge
                    // crash the adaptive suite hit).
                    | TVar tv -> "#" + string (prunedId tv)
                    | TCon (_, _) -> typeConName (prune sch.Body)
                    | _ -> "?"
                let cm = if (dictTryFind cellFields (v.Path, v.Offset)).IsSome then "&" else ""
                v.Name, cm + tn
            // a `[<Struct>]` CLASS is a value type: its storage IS the
            // constructor's parameters, and the constructor's body already
            // builds an ERecord of exactly those fields — so marking the
            // record as a struct is what puts them where the by-value ABI
            // looks (KNOWN-ISSUES #11).
            // A `[<Struct>]` CLASS is a value type — `[<Struct>] type V3(x, y,
            // z : float)` is the other spelling F# offers for one, and its
            // storage IS the constructor's parameters. The constructor's body
            // already builds an `ERecord` of exactly those fields, so saying
            // "this record is a struct" is all the by-value ABI needs. Without
            // it every construction allocated: 64 bytes an iteration where the
            // record spelling allocates none (KNOWN-ISSUES #11).
            //
            // On STRICT terms, because this flag also decides shape interning
            // for the type everywhere: no type parameters, no base, no
            // interface implementations, and every field a scalar. A
            // ref-carrying or dispatched struct-class reaches the runtime as an
            // interned shape rather than a class instance, and an interface
            // call on it then finds no vtable row — which is how the adaptive
            // suite failed with "no vtable entry (tid …)".
            let clsFields = instanceFields |> List.map clsFieldTy
            let scalarFieldTys =
                [ "float"; "float32"; "float16"; "int"; "int64"; "uint32"; "uint64"
                  "int16"; "uint16"; "byte"; "sbyte"; "bool"; "char"; "nativeint" ]
            let inlineStruct =
                pendingStruct
                && List.isEmpty tyParams
                && List.length clsFields >= 2
                && not (nodesOf n |> List.exists (fun m ->
                            m.NodeKind = InterfaceImpl || m.NodeKind = InheritDecl))
                && clsFields |> List.forall (fun (_, ty) -> List.contains ty scalarFieldTys)
            vecAdd decls (DRecord (name, tyParams, clsFields, inlineStruct))

            // ---- the constructor ----------------------------------------
            match tokensOf n |> List.tryFind (fun t -> t.Kind = Ident) |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
            | Some tyDef when ctorPat.IsSome ->
                let ownFieldVals =
                    instanceFields
                    |> List.map (fun (v, sch) ->
                        if (dictTryFind cellFields (v.Path, v.Offset)).IsSome then
                            v.Name, EApp (EUnknown "$cellof", [ EVar (v, sch) ])
                        else v.Name, EVar (v, sch))
                let alloc =
                    match baseCtorCall with
                    | Some bc -> ERecordExt (name, bc, ownFieldVals)
                    | None -> ERecord (name, ownFieldVals)
                // `let` and `do` run WHERE THEY ARE WRITTEN. Wrapping all the
                // lets around all the dos ran every let first: `do "a"` then
                // `let y = (log "b")` then `do "c"` logged "bac" where F#
                // logs "abc". `do` bodies still run before the instance
                // exists, so they cannot see `this` — F# allows only side
                // effects there.
                let ctorItems =
                    nodesOf n
                    |> List.filter (fun m ->
                        (m.NodeKind = LetDecl && not (isStaticLet m)) || m.NodeKind = BlockExpr)
                let rec buildCtor (items : GreenNode list) : Expr =
                    match items with
                    | [] -> alloc
                    | m :: rest when m.NodeKind = BlockExpr ->
                        ESeq [ lowerExpr (GNode m); buildCtor rest ]
                    | m :: rest ->
                        (match classLetNodes
                               |> List.tryFind (fun (l, _) -> System.Object.ReferenceEquals (l, m)) with
                         | Some (_, (isRec, v, sch, rhs)) ->
                             let rhs2 =
                                 if (dictTryFind cellFields (v.Path, v.Offset)).IsSome then
                                     EApp (EUnknown "$forcecell", [ rhs ])
                                 else rhs
                             ELet (isRec, v, sch, rhs2, buildCtor rest)
                         | None -> buildCtor rest)
                let body = buildCtor ctorItems
                let rhs =
                    match paramBinds [ ctorPat.Value ] with
                    | binds, [] -> ELam (binds, body)
                    | _, structured ->
                        let arg = { Path = synPath; Offset = tyDef.Offset + 600000; Name = "_arg" }
                        let sch = mono (TCon ("?", []))
                        (match structured with
                         | [ p ] -> ELam ([ arg, sch ], EMatch (EVar (arg, sch), [ p, None, body ]))
                         | ps -> ELam ([ arg, sch ], EMatch (EVar (arg, sch), [ PTuple ps, None, body ])))
                vecAdd decls (DLet (false, varIdOf tyDef, schemeOf tyDef, rhs))
            | _ -> ()
            emitExplicitCtors ()

        // ---- members ----------------------------------------------------
        // every instance member lifts to a top-level function whose first
        // parameter is the receiver; its declared scheme already says so
        let implNodes =
            nodesOf n
            |> List.filter (fun m -> m.NodeKind = InterfaceImpl)
            |> List.map (fun i ->
                let iname =
                    nodesOf i |> List.tryFind (fun x -> isTypeKind x.NodeKind) |> Option.bind ifaceKeyOf
                (match iname with Some x -> x | None -> "?"),
                nodesOf i |> List.filter (fun m -> m.NodeKind = MemberDecl))
        let implemented = vecNew<string * (string * VarId) list> ()
        let ownMembers = vecNew<string * VarId> ()

        let liftMember (m : GreenNode) = liftMemberIn name m
        if not isInterface then
            currentClass <- name
            for m in memberNodes do
                if not (isAbstract m) then
                    for entry in liftMember m do
                        vecAdd ownMembers entry
                        // a STATIC member is called by name and never through
                        // a vtable: its class must not root it (a NOTE, like
                        // `$inline`; see Link's deadCodeEliminate). USER code
                        // only: the prelude's static helper types (FloatFmt,
                        // FormatOps, ShowOps) are called by the BACKENDS during
                        // emission, after DCE — unrooted, the C backend called
                        // functions that no longer existed and segfaulted
                        if isStaticM m && path <> "(builtin)" then vecAdd decls (DExport (snd entry, "$staticmember"))
            // explicit interface implementations: same lifting, but they are
            // reached only through the vtable, never by name on the class
            for iname, ms in implNodes do
                let bound = ms |> List.collect liftMember
                for row in ifaceRowsFor iname bound do vecAdd implemented row
            currentClass <- ""
            (match baseInst with
             | Some inst when isClass -> vecAdd decls (DBaseInst (name, inst))
             | _ -> ())
            if isClass then vecAdd decls (DClass (name, baseName, vecToList ownMembers, vecToList implemented))
            // a DECLARED-STORAGE type (val fields) implementing interfaces
            // needs a vtable too: without the class declaration its impls
            // were computed and dropped, and every dispatch slot stayed null
            elif not (List.isEmpty valFields) && not (List.isEmpty (vecToList implemented)) && not pendingStruct then
                vecAdd decls (DClass (name, baseName, vecToList ownMembers, vecToList implemented))
            // records and DUs are not classes but may still declare members,
            // and an Equals/GetHashCode among them overrides the generated one
            if not (List.isEmpty (vecToList ownMembers)) then
                vecAdd decls (DMembers (name, vecToList ownMembers))

        if isEnum then vecAdd decls (DEnum (name, enumCases |> List.map (fun (c, v) -> name + "." + c, v)))
        elif not (List.isEmpty cases) then
            // an existential case carries its packed members as extra slots
            let cases2 =
                cases |> List.map (fun ((cn : string), ar) ->
                    match dictTryFind existCases cn with
                    | Some nm -> cn, ar + nm
                    | None -> cn, ar)
            vecAdd decls (DUnion (name, tyParams, cases2))
            let payloadTys =
                caseNodes
                |> List.choose (fun c ->
                    tokensOf c
                    |> List.tryFind (fun t -> t.Kind = Ident)
                    |> Option.map (fun t -> t.Text, casePayloadNodes c |> List.map fieldTyName))
            if payloadTys |> List.exists (fun (_, tys) -> not (List.isEmpty tys)) then
                vecAdd decls (DUnionFields (name, payloadTys))
        elif not (List.isEmpty recordFields) then
            if pendingStruct then vecAdd structNames name
            vecAdd decls (DRecord (name, tyParams, recordFields, pendingStruct))
            // Record constructors are ordinary functions returning record values.
            // They need the same selected-constructor definitions as classes.
            emitExplicitCtors ()
        // Abstract members declare dispatch slots whether the type is a pure
        // interface or a base class with overridable methods.
        if isInterface || (memberNodes |> List.exists isAbstract) then
            vecAdd decls
                (DInterface (name,
                    memberNodes
                    |> List.filter isAbstract
                    |> List.choose (fun m ->
                        match tokensOf m |> List.filter (fun t -> t.Kind = Ident) with
                        | [ _; nm ] | [ nm ] ->
                            Some (nm.Text, nodesOf m |> List.filter (fun p -> isPatKind p.NodeKind) |> List.length)
                        | _ -> None)))

    /// Copy-in/copy-out for `&location`. wasm has no address of a local, so
    /// the call gets a CELL built from the location, and the location is
    /// written back from the cell afterwards. Single-threaded that is what a
    /// byref does; what it is NOT is an alias — a callee reaching the same
    /// location another way does not see the write until the call returns.
    let mutable addrSeq = 0
    // `&location` is a TRUE ALIAS: a ByRefView { Get; Set } closure pair
    // over the location. Reads and writes through the byref go to the
    // ORIGINAL location, immediately visible both ways — .NET semantics.
    // The old copy-in/copy-out survives ONLY for targets .NET itself
    // cannot address (property results): there F# also copies.
    let rec fixAddrs (e : Expr) : Expr =
        match e with
        | EApp (EUnknown "$addr", [ target0 ]) ->
            let target = fixAddrs target0
            let anon = mono (TCon ("?", []))
            addrSeq <- addrSeq + 1
            let uv = { Path = path; Offset = 93000000 + addrSeq; Name = "_bru" + string addrSeq }
            let nv = { Path = path; Offset = 94000000 + addrSeq; Name = "_brv" + string addrSeq }
            let view (getBody : Expr) (setBody : Expr) : Expr =
                ERecord ("ByRefView",
                         [ "Get", ELam ([ uv, anon ], getBody)
                           "Set", ELam ([ nv, anon ], setBody) ])
            (match target with
             | EVar (tv, tsch) ->
                 // aliasing a LOCAL: the closures capture the variable; the
                 // backends' capture analysis turns it into a shared cell
                 view (EVar (tv, tsch)) (EAssign (tv, EVar (nv, anon)))
             | EField (recv, fn, owner) ->
                 addrSeq <- addrSeq + 1
                 let rv = { Path = path; Offset = 95000000 + addrSeq; Name = "_brr" + string addrSeq }
                 ELet (false, rv, anon, recv,
                       view (EField (EVar (rv, anon), fn, owner))
                            (EFieldSet (EVar (rv, anon), fn, owner, EVar (nv, anon))))
             | EApp (EUnknown "$cellget", [ fld ]) ->
                 addrSeq <- addrSeq + 1
                 let rv = { Path = path; Offset = 95000000 + addrSeq; Name = "_brr" + string addrSeq }
                 ELet (false, rv, anon, fld,
                       view (EApp (EUnknown "$cellget", [ EVar (rv, anon) ]))
                            (EApp (EUnknown "$cellset", [ EVar (rv, anon); EVar (nv, anon) ])))
             | EIndex (k, arr, ix) ->
                 addrSeq <- addrSeq + 1
                 let av = { Path = path; Offset = 95000000 + addrSeq; Name = "_bra" + string addrSeq }
                 addrSeq <- addrSeq + 1
                 let iv = { Path = path; Offset = 95000000 + addrSeq; Name = "_bri" + string addrSeq }
                 ELet (false, av, anon, arr,
                       ELet (false, iv, anon, ix,
                             view (EIndex (k, EVar (av, anon), EVar (iv, anon)))
                                  (EIndexSet (k, EVar (av, anon), EVar (iv, anon), EVar (nv, anon)))))
             | other ->
                 // not addressable (a property result): copy-in/copy-out,
                 // which is what .NET does here too. The view wraps a
                 // private mutable — writes land in the copy.
                 addrSeq <- addrSeq + 1
                 let cv = { Path = path; Offset = 96500000 + addrSeq; Name = "_brc" + string addrSeq }
                 ELet (false, cv, anon, other,
                       view (EVar (cv, anon)) (EAssign (cv, EVar (nv, anon)))))
        | EApp (f, args) -> EApp (fixAddrs f, List.map fixAddrs args)
        | ELam (ps, b) -> ELam (ps, fixAddrs b)
        // `&x` of THIS binding somewhere below: every view over one local is
        // the same pair of closures around the same captured cell, so it is
        // built ONCE, here at the binding, and every `&x` under it names the
        // shared copy. Built at the use it was 47 bytes a call — a view
        // record and two closures per ITERATION in a loop passing `&acc`.
        // (The alias is unaffected: all copies captured the same cell.)
        | ELet (r, v, sc, rhs, b) when
              (let rec wants (e : Expr) : bool =
                  match e with
                  | EApp (EUnknown "$addr", [ EVar (tv, _) ]) when tv.Path = v.Path && tv.Offset = v.Offset -> true
                  | _ ->
                      let hit = vecNew<bool> ()
                      vecAdd hit false
                      mapChildren (fun c -> (if wants c then vecSet hit 0 true); c) e |> ignore
                      vecGet hit 0
               wants b) ->
            addrSeq <- addrSeq + 1
            let vv = { Path = synPath; Offset = 97000000 + addrSeq; Name = "_brl" + string addrSeq }
            let anon = mono (TCon ("?", []))
            let rec subst (e : Expr) : Expr =
                match e with
                | EApp (EUnknown "$addr", [ EVar (tv, _) ]) when tv.Path = v.Path && tv.Offset = v.Offset ->
                    EVar (vv, anon)
                | ELet (_, iv, _, _, _) when iv.Path = v.Path && iv.Offset = v.Offset ->
                    // an inner REBINDING of the same variable shadows this
                    // one: its own ELet arm builds its own view
                    e
                | other -> mapChildren subst other
            addrSeq <- addrSeq + 1
            let uv = { Path = path; Offset = 93000000 + addrSeq; Name = "_bru" + string addrSeq }
            let nv = { Path = path; Offset = 94000000 + addrSeq; Name = "_brv" + string addrSeq }
            let view =
                ERecord ("ByRefView",
                         [ "Get", ELam ([ uv, anon ], EVar (v, sc))
                           "Set", ELam ([ nv, anon ], EAssign (v, EVar (nv, anon))) ])
            ELet (r, v, sc, fixAddrs rhs,
                  ELet (false, vv, anon, view, fixAddrs (subst b)))
        | ELet (r, v, sc, rhs, b) -> ELet (r, v, sc, fixAddrs rhs, fixAddrs b)
        | EIf (a, b, c) -> EIf (fixAddrs a, fixAddrs b, fixAddrs c)
        | ESeq xs -> ESeq (List.map fixAddrs xs)
        | EMatch (sc, cs) -> EMatch (fixAddrs sc, cs |> List.map (fun (p, g, b) -> p, Option.map fixAddrs g, fixAddrs b))
        | EWhile (c, b) -> EWhile (fixAddrs c, fixAddrs b)
        | EPrim (op, xs) -> EPrim (op, List.map fixAddrs xs)
        | ETuple xs -> ETuple (List.map fixAddrs xs)
        | other -> other

    /// A range that reached emission is one nobody consumed: `[ a .. b ]`
    /// and `for i in a .. b` each take theirs apart, and what is left is a
    /// range used as a VALUE — `f (0 .. n)`, or the source of a computation
    /// expression's `For`. It becomes the list it denotes.
    let mutable rangeSeq = 0
    let rec fixRanges (e : Expr) : Expr =
        let r = fixRanges
        match e with
        | EPrim (rop, [ lo; hi ]) when (rangeElem rop).IsSome ->
            rangeSeq <- rangeSeq + 1
            rangeMaterialize (200000000 + rangeSeq * 100) (rangeElem rop).Value (r lo) (r hi)
        | ELam (ps, b) -> ELam (ps, r b)
        | EApp (f, args) -> EApp (r f, List.map r args)
        | ELet (rc, v, sc, rhs, b) -> ELet (rc, v, sc, r rhs, r b)
        | EIf (a, b, c) -> EIf (r a, r b, r c)
        | EMatch (sc, cs) -> EMatch (r sc, cs |> List.map (fun (p, g, b) -> p, Option.map r g, r b))
        | ETuple xs -> ETuple (List.map r xs)
        | EListLit xs -> EListLit (List.map r xs)
        | ECtor (n, sc, xs) -> ECtor (n, sc, List.map r xs)
        | ERecord (n, fs) -> ERecord (n, fs |> List.map (fun (k, v) -> k, r v))
        | ERecordExt (n, b, fs) -> ERecordExt (n, r b, fs |> List.map (fun (k, v) -> k, r v))
        | EField (recv, f, o) -> EField (r recv, f, o)
        | EFieldSet (recv, f, o, v) -> EFieldSet (r recv, f, o, r v)
        | EPrim (op, xs) -> EPrim (op, List.map r xs)
        | ESeq xs -> ESeq (List.map r xs)
        | EWhile (c, b) -> EWhile (r c, r b)
        | EAssign (v, x) -> EAssign (v, r x)
        | ETry (b, cs) -> ETry (r b, cs |> List.map (fun (p, g, x) -> p, Option.map r g, r x))
        | EArray (k, xs) -> EArray (k, List.map r xs)
        | EIndex (k, a, i) -> EIndex (k, r a, r i)
        | EIndexSet (k, a, i, v) -> EIndexSet (k, r a, r i, r v)
        | EArrayLen (k, a) -> EArrayLen (k, r a)
        | EArrayCreate (k, a, b) -> EArrayCreate (k, r a, r b)
        | EArrayPin (k, a) -> EArrayPin (k, r a)
        | EArrayUnpin (k, a) -> EArrayUnpin (k, r a)
        | EArrayBytes (k, a) -> EArrayBytes (k, r a)
        | EIfaceCall (i, m, recv, args) -> EIfaceCall (i, m, r recv, List.map r args)
        | ECast (t, x, d) -> ECast (t, r x, d)
        | ETypeTest (t, x) -> ETypeTest (t, r x)
        | other -> other

    let rec lowerDecl (g : Green) : unit =
        match g with
        | GToken _ -> ()
        | GNode n ->
            match n.NodeKind with
            | LetDecl when tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "extern") ->
                (match nodesOf n |> List.tryPick (fun m -> if m.NodeKind = IdentPat then tokensOf m |> List.tryFind (fun t -> t.Kind = Ident) else None) with
                 | Some t ->
                     (match dictTryFind defsAt t.Offset with
                      | Some d ->
                          vecAdd decls (DExtern (varIdOf d, schemeOf d))
                          // `[<JsImport>]`: this extern imports from module
                          // "jsx" with a TYPED per-operation ABI — the marker
                          // rides a DExport so the IR needs no new case
                          if pendingJsImport then vecAdd decls (DExport (varIdOf d, "$jsimport"))
                      | None -> vecAdd notes (offsetOf n, "extern name unresolved"))
                 | None -> vecAdd notes (offsetOf n, "extern shape"))
                pendingJsImport <- false
            | LetDecl ->
                (match lowerLetParts n with
                 | Some (SimpleLet (isRec, v, sch, rhs, _)) ->
                     vecAdd decls (DLet (isRec, v, sch, rhs))
                     if pendingExport then vecAdd decls (DExport (v, v.Name))
                     // `let inline` — the marker rides a DExport, like
                     // [<JsImport>], so the IR needs no new case. The
                     // optimizer's inliner reads it and inlines the body at
                     // every call site regardless of its size; without SRTP
                     // (out of scope) that is the whole meaning F# gives the
                     // keyword. Parsed-and-dropped it was a silent lie.
                     if tokensOf n |> List.exists (fun t -> t.Kind = Keyword && t.Text = "inline") then
                         vecAdd decls (DExport (v, "$inline"))
                 | Some (DestructureLet (pat, rhs, _)) ->
                     // a top-level destructure: bind the RHS once (effects run
                     // once, in place), then give every pattern binder its own
                     // global that re-matches the bound value. A binder-free
                     // pattern (`let (1, 2) = e`) keeps just the bound match,
                     // whose failure traps — the assertion F# expresses with
                     // a MatchFailureException. Record-pattern binders live in
                     // the drained obligations, whose field reads wrap each
                     // binder's re-match.
                     let obs = drainRecPats ()
                     let off = offsetOf n
                     let tmp = { Path = path; Offset = 150000000 + off; Name = "_dtor" }
                     let rec patBinders (p : Pat) : (VarId * Scheme) list =
                         match p with
                         | PVar (v2, sch2) -> [ v2, sch2 ]
                         | PArrLit (_, ps2) -> List.collect patBinders ps2
                         | PAnd (a2, b2) -> patBinders a2 @ patBinders b2
                         | PAs (inner, v2, sch2) -> (v2, sch2) :: patBinders inner
                         | PCtor (_, _, ps) | PTuple ps | PListLit ps -> List.collect patBinders ps
                         | POr ps -> (match ps with p0 :: _ -> patBinders p0 | [] -> [])
                         | PCons (h, t) -> patBinders h @ patBinders t
                         | PWild | PLit _ | PTypeTest _ -> []
                     let recBinders =
                         obs |> List.collect (fun (_, _, fps) -> fps |> List.collect (fun (_, sub) -> patBinders sub))
                     let recTmps = obs |> List.map (fun (t2, _, _) -> t2.Path + ":" + string t2.Offset) |> Set.ofList
                     let bs =
                         (patBinders pat @ recBinders)
                         |> List.filter (fun (v2, _) -> not (Set.contains (v2.Path + ":" + string v2.Offset) recTmps))
                     (match bs with
                      | [] ->
                          vecAdd decls
                              (DLet (false, tmp, anonScheme,
                                     EMatch (rhs, [ pat, None, wrapRecPatBody obs (ELit LUnit) ])))
                      | _ ->
                          vecAdd decls (DLet (false, tmp, anonScheme, rhs))
                          for bv, bsch in bs do
                              vecAdd decls
                                  (DLet (false, bv, bsch,
                                         EMatch (EVar (tmp, anonScheme), [ pat, None, wrapRecPatBody obs (EVar (bv, bsch)) ]))))
                 | Some (StructLet (elems, tn, rhs, _)) ->
                     // `let struct (a, b) = e` at TOP LEVEL: bind the struct
                     // once and give each element its own global reading its
                     // field. The nested form wraps a body instead, which a
                     // top-level binding has none of.
                     let off = offsetOf n
                     let tmp = { Path = path; Offset = 152000000 + off; Name = "_stt" }
                     let tsch = mono (TCon (tn, []))
                     vecAdd decls (DLet (false, tmp, tsch, rhs))
                     elems
                     |> List.iteri (fun i m ->
                         let field = EField (EVar (tmp, tsch), "Item" + string (i + 1), tn)
                         match Green.tokens (GNode m)
                               |> List.filter (fun t -> t.Kind = Ident)
                               |> List.tryHead
                               |> Option.bind (fun t -> dictTryFind defsAt t.Offset) with
                         | Some d -> vecAdd decls (DLet (false, varIdOf d, schemeOf d, field))
                         | None ->
                             // a STRUCTURED element (a nested pattern): bind it
                             // whole and re-match for each of its own binders
                             let et = { Path = path; Offset = 153000000 + offsetOf m; Name = "_ste" }
                             let esch = mono (TCon ("?", []))
                             vecAdd decls (DLet (false, et, esch, field))
                             let pat = lowerPat m
                             let rec pb (q : Pat) : (VarId * Scheme) list =
                                 match q with
                                 | PVar (v2, s2) -> [ v2, s2 ]
                                 | PAs (inner, v2, s2) -> (v2, s2) :: pb inner
                                 | PCtor (_, _, ps) | PTuple ps | PListLit ps | PArrLit (_, ps) -> List.collect pb ps
                                 | PAnd (a2, b2) -> pb a2 @ pb b2
                                 | PCons (h, t) -> pb h @ pb t
                                 | POr ps -> (match ps with p0 :: _ -> pb p0 | [] -> [])
                                 | PWild | PLit _ | PTypeTest _ -> []
                             for bv, bsch in pb pat do
                                 vecAdd decls
                                     (DLet (false, bv, bsch,
                                            EMatch (EVar (et, esch), [ pat, None, EVar (bv, bsch) ]))))
                 | _ -> vecAdd notes (offsetOf n, "top-level let shape"))
                pendingExport <- false
            | TypeDecl ->
                lowerTypeDecl n
                pendingStruct <- false
            // a class declares signatures only; an instance's members are
            // ordinary top-level functions, reached through the class
            | ClassDecl -> ()
            | InstanceDecl ->
                for c in nodesOf n do
                    if c.NodeKind = MemberDecl
                       && not (tokensOf c |> List.exists (fun t -> t.Kind = Keyword && t.Text = "type")) then
                        liftPlainMember "instance" c |> ignore
            | ModuleDef -> nodesOf n |> List.iter (fun m -> lowerDecl (GNode m))
            // a module ABBREVIATION declares nothing: the resolver aliased
            // the target's exports, and every use already points at them
            | ModuleAbbrev -> ()
            | AttributeList ->
                if Green.tokens g |> List.exists (fun t -> t.Kind = Ident && t.Text = "Struct") then
                    pendingStruct <- true
                if Green.tokens g |> List.exists (fun t -> t.Kind = Ident && t.Text = "Export") then
                    pendingExport <- true
                if Green.tokens g |> List.exists (fun t -> t.Kind = Ident && t.Text = "JsImport") then
                    pendingJsImport <- true
            | ModuleHeader | OpenDecl -> ()
            | k when isExprish k ->
                vecAdd decls (DLet (false, { Path = path; Offset = offsetOf n; Name = "_it" }, mono tUnit, lowerExpr g))
            | _ -> vecAdd notes (offsetOf n, "declaration " + string n.NodeKind)

    for c in root.Children do lowerDecl c

    // `&location` becomes copy-in/copy-out, in EVERY binding — members and
    // lifted lambdas reach `decls` by their own routes, so the pass runs
    // here rather than at any one of them
    // ---- derived Show bodies -----------------------------------------------
    // `%A` on a record prints `{ A = 1; B = "x" }` and on a union `Case (1,
    // 2)`. The names live in the type, so the renderer is generated per type
    // and each component renders through the COMPONENT's own instance.
    for (key, typeName, off, isUnion, paramIds, entries) in showDerive do
        let av = { Path = path; Offset = off + 3; Name = "_sa" }
        let anon = mono (TCon ("?", []))
        // a Core string literal carries its SOURCE spelling, quotes included
        let str (t : string) : Expr = ELit (LString ("\"" + t + "\""))
        let cat (a : Expr) (b : Expr) : Expr = EPrim ("+t", [ a; b ])
        let showOf (tyName : string) (x : Expr) : Expr =
            EApp (EUnknown ("$class:Show:show:" + tyName), [ x ])
        // a payload that is not atomic takes parentheses, as F# does
        let parens (e : Expr) : Expr =
            match dictTryFind memberIndex "ShowOps.Par" with
            | Some d -> EApp (EVar (varIdOf d, schemeOf d), [ e ])
            | None -> e
        // F# lays a record out one field per LINE, each continuation lined up
        // two columns in from the brace, and a nested value under the column
        // it starts at — `showAppend` is that rule
        let appendOf (acc : Expr) (piece : Expr) : Expr =
            match dictTryFind memberIndex "ShowOps.Append" with
            | Some d -> EApp (EVar (varIdOf d, schemeOf d), [ ETuple [ acc; piece ] ])
            | None -> cat acc piece
        let body =
            if (dictTryFind enumTypes typeName) = Some true then
                // F# prints an enum by its case NAME, and the case is matched
                // by its QUALIFIED name — the key the enum table carries
                EMatch (EVar (av, anon),
                        (entries |> List.map (fun (cn, _) -> PCtor (typeName + "." + cn, anon, []), None, str cn))
                        @ [ PWild, None, str "?" ])
            elif not isUnion then
                let single = List.length entries <= 1
                let step (acc : Expr) (i : int) (fn : string, comps : string list) : Expr =
                    let sep = if i = 0 then "{ " elif single then "; " else "\n  "
                    let head = cat acc (str (sep + fn + " = "))
                    appendOf head (showOf (List.head comps) (EField (EVar (av, anon), fn, typeName)))
                let mutable acc = str ""
                let mutable i = 0
                for e in entries do
                    acc <- step acc i e
                    i <- i + 1
                cat acc (str " }")
            else
                let binder (i : int) (k : int) =
                    { Path = synPath; Offset = off + 1000 + i * 20 + k; Name = "_sv" + string i + "_" + string k }
                let clause (i : int) (cn : string, comps : string list) : Pat * Expr option * Expr =
                    let n = List.length comps
                    let pat =
                        if n = 0 then PCtor (cn, anon, [])
                        elif n = 1 then PCtor (cn, anon, [ PVar (binder i 0, anon) ])
                        else PCtor (cn, anon, [ PTuple (List.init n (fun k -> PVar (binder i k, anon))) ])
                    let rendered =
                        if n = 0 then str cn
                        elif n = 1 then appendOf (str (cn + " ")) (parens (showOf (List.head comps) (EVar (binder i 0, anon))))
                        else
                            let inner =
                                comps
                                |> List.mapi (fun k c ->
                                    let piece = showOf c (EVar (binder i k, anon))
                                    if k = 0 then piece else cat (str ", ") piece)
                                |> List.fold cat (str "")
                            cat (cat (str (cn + " (")) inner) (str ")")
                    pat, None, rendered
                EMatch (EVar (av, anon), entries |> List.mapi clause)
        let quantified =
            paramIds
            |> List.map (fun id ->
                { Id = id; Level = 1; Link = None; Rigid = false } : Fpp.Analysis.Types.Var)
        vecAdd decls
            (DLet (false, { Path = path; Offset = off; Name = "$showD@" + key },
                   { Quantified = quantified; Constraints = []
                     Body = TFun (TCon ("?", []), TCon ("string", [])) },
                   ELam ([ av, anon ], body)))

    // ---- derived Ordered bodies -------------------------------------------
    // One function per derived instance. A record compares its fields in
    // DECLARATION order; a union compares TAGS first and then the payload of
    // the shared case. Each component goes through the COMPONENT's own
    // instance, which is what the runtime walker cannot do: it sees words, so
    // a uint32 payload compared as a signed one and a float payload could not
    // raise the unordered flag.
    for (key, typeName, off, isUnion, paramIds, entries) in ordDerive do
        let av = { Path = path; Offset = off + 3; Name = "_oa" }
        let bv = { Path = path; Offset = off + 4; Name = "_ob" }
        let anon = mono (TCon ("?", []))
        // a payload binder is TYPED by its component: in the stamped copy the
        // type is concrete, so the comparison lowers by SHAPE (a uint32
        // payload unsigned) instead of falling to the word walker
        let compScheme (nm : string) : Scheme =
            if nm = "" then anon
            elif nm.StartsWith "#" then
                let idTxt = nm.Substring 1
                let mutable id = 0
                let mutable ok = idTxt.Length > 0
                for ch in idTxt do
                    if ch >= '0' && ch <= '9' then id <- id * 10 + (int ch - int '0') else ok <- false
                if ok then mono (TVar ({ Id = id; Level = 1; Link = None; Rigid = false } : Fpp.Analysis.Types.Var))
                else anon
            elif nm.Contains "$<" then mono (TCon (nm.Substring (0, nm.IndexOf "$<"), []))
            else mono (TCon (nm, []))
        let ish = mono (TCon ("int", []))
        // a component of KNOWN scalar type compares with the typed operators
        // (which carry signedness) rather than through the class reference —
        // that one resolves to the untyped walker for a builtin instance, and
        // the walker reads every raw word as signed
        let cmpOf (tyName : string) (x : Expr) (y : Expr) : Expr =
            let suffix =
                match tyName with
                | "uint32" | "unativeint" -> Some "w"
                | "uint64" -> Some "v"
                | "int64" -> Some "l"
                | "string" -> Some "t"
                | "int" | "int32" | "nativeint" | "char" | "bool" | "byte" | "sbyte" | "int16" | "uint16" -> Some ""
                | _ -> None
            match tyName, suffix with
            | ("float" | "double"), _ -> EPrim ("$cmpf", [ x; y ])
            | _, Some sfx ->
                EIf (EPrim ("<" + sfx, [ x; y ]), ELit (LInt "-1"),
                     EIf (EPrim (">" + sfx, [ x; y ]), ELit (LInt "1"), ELit (LInt "0")))
            | _ -> EApp (EUnknown ("$class:Ordered:compare:" + tyName), [ x; y ])
        let body =
            if (dictTryFind enumTypes typeName) = Some true then
                // an ENUM is its INTEGER. Matching its cases by bare name
                // missed the enum table (whose keys are qualified) and fell
                // into the union-tag path, where every value read as one.
                EIf (EPrim ("<", [ EVar (av, anon); EVar (bv, anon) ]), ELit (LInt "-1"),
                     EIf (EPrim (">", [ EVar (av, anon); EVar (bv, anon) ]), ELit (LInt "1"),
                          ELit (LInt "0")))
            elif not isUnion then
                // f1 decides unless it ties, then f2, and so on
                let rec fold (fs : (string * string list) list) : Expr =
                    match fs with
                    | [] -> ELit (LInt "0")
                    | (fn, comps) :: rest ->
                        let c = cmpOf (List.head comps)
                                      (EField (EVar (av, anon), fn, typeName))
                                      (EField (EVar (bv, anon), fn, typeName))
                        match rest with
                        | [] -> c
                        | _ ->
                            let cv = { Path = path; Offset = off + 5 + List.length rest; Name = "_oc" }
                            ELet (false, cv, ish, c,
                                  EIf (EPrim ("<>", [ EVar (cv, ish); ELit (LInt "0") ]),
                                       EVar (cv, ish), fold rest))
                fold entries
            else
                // one clause per (case of a, case of b) pair the tags share,
                // plus the tag ordering for the rest
                let binder (side : string) (i : int) (j : int) (k : int) =
                    { Path = synPath; Offset = off + 1000 + i * 400 + j * 20 + k * 2 + (if side = "a" then 0 else 1)
                      Name = "_o" + side + string i + "_" + string j + "_" + string k }
                // a case's payload: one binder per component (a multi-payload
                // case carries them as ONE tuple, taken apart here so each
                // component compares through its OWN instance)
                let payloadPat (side : string) (i : int) (j : int) (cn : string) (comps : string list) : Pat =
                    match List.length comps with
                    | 0 -> PCtor (cn, anon, [])
                    | 1 -> PCtor (cn, anon, [ PVar (binder side i j 0, compScheme (List.head comps)) ])
                    | n ->
                        PCtor (cn, anon,
                               [ PTuple (List.init n (fun k ->
                                    PVar (binder side i j k, compScheme (List.item k comps)))) ])
                let caseClause (i : int) (cn : string, comps : string list) : Pat * Expr option * Expr =
                    let pa = payloadPat "a" i 0 cn comps
                    let inner =
                        let clauses =
                            entries
                            |> List.mapi (fun j (cn2, comps2) ->
                                let pb = payloadPat "b" i j cn2 comps2
                                let res =
                                    if j < i then ELit (LInt "1")
                                    elif j > i then ELit (LInt "-1")
                                    else
                                        // the same case on both sides: compare
                                        // component by component, the first
                                        // difference deciding
                                        let rec fold (k : int) (cs : string list) : Expr =
                                            match cs with
                                            | [] -> ELit (LInt "0")
                                            | c :: rest ->
                                                let one = cmpOf c (EVar (binder "a" i 0 k, compScheme c)) (EVar (binder "b" i j k, compScheme c))
                                                match rest with
                                                | [] -> one
                                                | _ ->
                                                    let cv = { Path = synPath; Offset = off + 50000 + i * 400 + j * 20 + k; Name = "_ou" }
                                                    ELet (false, cv, ish, one,
                                                          EIf (EPrim ("<>", [ EVar (cv, ish); ELit (LInt "0") ]),
                                                               EVar (cv, ish), fold (k + 1) rest))
                                        fold 0 comps
                                pb, None, res)
                        EMatch (EVar (bv, anon), clauses)
                    pa, None, inner
                EMatch (EVar (av, anon), entries |> List.mapi caseClause)
        let quantified =
            paramIds
            |> List.map (fun id ->
                { Id = id; Level = 1; Link = None; Rigid = false } : Fpp.Analysis.Types.Var)
        vecAdd decls
            (DLet (false, { Path = path; Offset = off; Name = "$ordD@" + key },
                   { Quantified = quantified; Constraints = []
                     Body = TFun (TCon ("?", []), TFun (TCon ("?", []), TCon ("int", []))) },
                   ELam ([ av, anon; bv, anon ], body)))

    // ---- derived Arb bodies ----------------------------------------------
    // One function per derived instance: a record generates every field, a
    // union picks a case and generates its payload. The $class references
    // resolve at link time — to written instances for primitives and
    // containers, to other derived ones for nested shapes.
    for (key, recordName, off, isUnion, paramIds, entries) in arbDerive do
        let rv = { Path = path; Offset = off + 1; Name = "_r" }
        let rsch = mono (TCon ("Rand", []))
        let genOf (tyName : string) : Expr =
            EApp (EUnknown ("$class:Arb:arbitrary:" + tyName), [ EVar (rv, rsch) ])
        let body =
            if not isUnion then
                ERecord (recordName, entries |> List.map (fun (fn, comps) -> fn, genOf (List.head comps)))
            else
                let pick =
                    match dictTryFind memberIndex "Rand.Next" with
                    | Some d ->
                        EApp (EVar (varIdOf d, schemeOf d),
                              [ EVar (rv, rsch); ELit (LInt (string (List.length entries))) ])
                    | None -> ELit (LInt "0")
                let kv = { Path = path; Offset = off + 2; Name = "_k" }
                let ksch = mono (TCon ("int", []))
                let caseExpr (cn : string) (comps : string list) : Expr =
                    // a multi-payload case carries ONE tupled payload
                    let args =
                        match comps |> List.map genOf with
                        | [] -> []
                        | [ one ] -> [ one ]
                        | many -> [ ETuple many ]
                    ECtor (cn, mono (TCon ("?", [])), args)
                let rec chain (i : int) (es : (string * string list) list) : Expr =
                    match es with
                    | [] -> ELit LNull
                    | [ (cn, comps) ] -> caseExpr cn comps
                    | (cn, comps) :: rest ->
                        EIf (EPrim ("=", [ EVar (kv, ksch); ELit (LInt (string i)) ]),
                             caseExpr cn comps,
                             chain (i + 1) rest)
                ELet (false, kv, ksch, pick, chain 0 entries)
        // generic shapes quantify the type's OWN parameters, by id: the
        // stamper's zip substitutes the "#id" spellings in the body
        let quantified =
            paramIds
            |> List.map (fun id ->
                { Id = id; Level = 1; Link = None; Rigid = false } : Fpp.Analysis.Types.Var)
        vecAdd decls
            (DLet (false, { Path = path; Offset = off; Name = "$arbD@" + key },
                   { Quantified = quantified; Constraints = []
                     Body = TFun (TCon ("Rand", []), TCon ("?", [])) },
                   ELam ([ rv, rsch ], body)))

    // `let rec a = … and b = …` VALUE members evaluate in DEPENDENCY order
    // in F# (the initialization graph); source order ran `a2 = b2 + 1` before
    // `b2 = 2` and read a zero. A maximal run of recursive DLets is reordered
    // by a STABLE topological sort over value-member references: everything
    // keeps source order except a member forced later by a dependency, so
    // effect order matches F# for acyclic groups. Function members need no
    // init and are ignored as dependencies; a true value CYCLE (F#'s delayed
    // references) stays in source order — unsupported, as before.
    let reorderRecValues (ds : Decl list) : Decl list =
        let rec varRefs (e : Expr) (acc : Vec<string>) : unit =
            match e with
            | EVar (v, _) | EVarI (v, _, _) -> vecAdd acc (v.Path + ":" + string v.Offset)
            | EAssign (v, x) -> vecAdd acc (v.Path + ":" + string v.Offset); varRefs x acc
            | ELet (_, _, _, a, b) | EWhile (a, b) | EIndex (_, a, b) | EArrayCreate (_, a, b) -> varRefs a acc; varRefs b acc
            | ELam (_, b) -> varRefs b acc
            | EApp (f, xs) -> varRefs f acc; for x in xs do varRefs x acc
            | EIf (a, b, c) | EIndexSet (_, a, b, c) -> varRefs a acc; varRefs b acc; varRefs c acc
            | EMatch (sc, cs) | ETry (sc, cs) ->
                varRefs sc acc
                for _, g, b in cs do
                    (match g with Some x -> varRefs x acc | None -> ())
                    varRefs b acc
            | ESeq xs | EPrim (_, xs) | ETuple xs | EListLit xs | ECtor (_, _, xs) | EArray (_, xs) -> for x in xs do varRefs x acc
            | ERecord (_, fs) -> for _, x in fs do varRefs x acc
            | ERecordExt (_, b, fs) -> varRefs b acc; (for _, x in fs do varRefs x acc)
            | EField (r, _, _) | EArrayLen (_, r) | ECast (_, r, _) | ETypeTest (_, r) | EArrayPin (_, r) | EArrayUnpin (_, r) | EArrayBytes (_, r) -> varRefs r acc
            | EFieldSet (r, _, _, x) -> varRefs r acc; varRefs x acc
            | EIfaceCall (_, _, r, xs) -> varRefs r acc; for x in xs do varRefs x acc
            | _ -> ()
        let isValueMember (d : Decl) =
            match d with DLet (true, _, _, ELam (_, _)) -> false | DLet (true, _, _, _) -> true | _ -> false
        let reorderRun (run : Decl list) : Decl list =
            let valueKeys =
                run |> List.choose (fun d ->
                    match d with
                    | DLet (true, v, _, _) when isValueMember d -> Some (v.Path + ":" + string v.Offset)
                    | _ -> None)
            if List.length valueKeys < 2 then run
            else
                let keyOf (d : Decl) = match d with DLet (_, v, _, _) -> v.Path + ":" + string v.Offset | _ -> ""
                let depsOf (d : Decl) =
                    match d with
                    | DLet (true, _, _, rhs) when isValueMember d ->
                        let a = vecNew<string> ()
                        varRefs rhs a
                        vecToList a |> List.filter (fun k -> List.contains k valueKeys && k <> keyOf d) |> List.distinct
                    | _ -> []
                let placed = dictNew<string, bool> ()
                let out = vecNew<Decl> ()
                let mutable remaining = run
                let mutable guard = List.length run * List.length run + 4
                while not (List.isEmpty remaining) && guard > 0 do
                    guard <- guard - 1
                    let ready =
                        remaining |> List.tryFind (fun d ->
                            depsOf d |> List.forall (fun k -> (dictTryFind placed k).IsSome))
                    let pick = match ready with Some d -> d | None -> List.head remaining
                    vecAdd out pick
                    (if isValueMember pick then dictSet placed (keyOf pick) true)
                    remaining <- remaining |> List.filter (fun d -> not (System.Object.ReferenceEquals (d, pick)))
                vecToList out @ remaining
        let out = vecNew<Decl> ()
        let run = vecNew<Decl> ()
        let flush () =
            for d in reorderRun (vecToList run) do vecAdd out d
            vecClear run
        for d in ds do
            match d with
            | DLet (true, _, _, _) -> vecAdd run d
            | _ -> flush (); vecAdd out d
        flush ()
        vecToList out
    { Decls =
        vecToList decls
        |> List.map (fun d ->
            match d with
            | DLet (r, v, sch, body) -> DLet (r, v, sch, fixRanges (fixAddrs body))
            | other -> other)
        |> reorderRecValues
      Notes = vecToList notes }
