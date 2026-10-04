namespace Fpp

open Fpp.Prelude
open Fpp.Syntax
open Fpp.Query

/// Offset -> line/column translation (0-based, LSP convention).
module Lines =

    let starts (text : string) : int[] =
        let v = vecNew<int> ()
        vecAdd v 0
        for i in 0 .. strLen text - 1 do
            if charAt text i = '\n' then vecAdd v (i + 1)
        vecToArray v

    let toLineCol (starts : int[]) (offset : int) : int * int =
        let mutable lo = 0
        let mutable hi = Array.length starts - 1
        while lo < hi do
            let mid = (lo + hi + 1) / 2
            if starts.[mid] <= offset then lo <- mid else hi <- mid - 1
        lo, offset - starts.[lo]

type DiagnosticInfo =
    { Path : string
      Line : int
      Col : int
      EndLine : int
      EndCol : int
      Message : string
      /// 1 error, 2 warning (the LSP's own numbering)
      Severity : int }

type OutlineItem =
    { Name : string
      /// "module" | "type" | "let"
      Detail : string
      StartLine : int
      StartCol : int
      EndLine : int
      EndCol : int
      Children : OutlineItem list }

module private Outline =

    let span (starts : int[]) (n : GreenNode) : (int * int) * (int * int) =
        match Green.tokens (GNode n) with
        | [] -> (0, 0), (0, 0)
        | ts ->
            let first = List.head ts
            let last = List.last ts
            Lines.toLineCol starts first.Offset,
            Lines.toLineCol starts (last.Offset + strLen last.Text)

    let private firstIdentText (g : Green) : string option =
        Green.tokens g
        |> List.tryFind (fun t -> t.Kind = Ident)
        |> Option.map (fun t -> t.Text)

    /// Dotted name after `module` / `open`: leading Ident/"." token run.
    let private dottedName (n : GreenNode) : string =
        let ts =
            Green.tokens (GNode n)
            |> List.filter (fun t -> t.Kind = Ident || (t.Kind = Operator && t.Text = "."))
        match ts with
        | [] -> "?"
        | _ ->
            let rec take acc (rest : Token list) (wantIdent : bool) =
                match rest with
                | t :: tl when wantIdent && t.Kind = Ident -> take (t.Text :: acc) tl false
                | t :: tl when not wantIdent && t.Text = "." -> take ("." :: acc) tl true
                | _ -> List.rev acc
            take [] ts true |> String.concat ""

    let rec items (starts : int[]) (children : Green list) : OutlineItem list =
        children
        |> List.choose (fun c ->
            match c with
            | GNode n ->
                let (sl, sc), (el, ec) = span starts n
                let make name detail kids =
                    Some { Name = name; Detail = detail
                           StartLine = sl; StartCol = sc; EndLine = el; EndCol = ec
                           Children = kids }
                match n.NodeKind with
                | LetDecl ->
                    let name =
                        n.Children
                        |> List.tryPick (fun ch ->
                            match ch with
                            | GNode p when p.NodeKind = IdentPat || p.NodeKind = ParenPat || p.NodeKind = TuplePat ->
                                firstIdentText ch
                            | _ -> None)
                    make (defaultArg name "let") "let" []
                | TypeDecl ->
                    let name =
                        n.Children
                        |> List.tryPick (fun ch ->
                            match ch with
                            | GToken t when t.Kind = Ident -> Some t.Text
                            | _ -> None)
                    make (defaultArg name "type") "type" []
                | ModuleDef | ModuleHeader ->
                    make (dottedName n) "module" (items starts n.Children)
                | _ -> None
            | GToken _ -> None)

/// A foldable line range; Kind is the LSP's "comment" | "imports", or ""
/// for code.
type FoldRange =
    { FoldStart : int
      FoldEnd : int
      FoldKind : string }

module private Folding =

    /// The constructs a reader collapses: declarations, and the expressions
    /// that carry a body of their own.
    let foldable (k : NodeKind) : bool =
        match k with
        | LetDecl | TypeDecl | ModuleDef | MemberDecl | ClassDecl | InstanceDecl
        | InterfaceImpl | RecordRepr | MatchExpr | MatchClause | LambdaExpr | IfExpr
        | ForExpr | WhileExpr | TryExpr | CompExpr | ObjExpr | ListExpr | ArrayExpr
        | RecordExpr | BraceExpr | QuoteExpr -> true
        | _ -> false

    /// A token that stands in the source. Synthesized ones (anonymous
    /// records, desugared constructors) sit past the end of the text and
    /// would stretch a range to the last line.
    let real (textLen : int) (t : Token) : bool =
        t.Kind <> Eof && t.Offset >= 0 && t.Offset < textLen

    let lineOf (starts : int[]) (off : int) : int = fst (Lines.toLineCol starts off)

    let range (sl : int) (el : int) (kind : string) : FoldRange =
        { FoldStart = sl; FoldEnd = el; FoldKind = kind }

    /// The span of `g` as (first offset, end offset), (-1, -1) when it holds
    /// no real token, consing a range for every foldable node spanning lines.
    let rec walk (starts : int[]) (textLen : int) (g : Green) (acc : FoldRange list) : int * int * FoldRange list =
        match g with
        | GToken t ->
            if real textLen t then (t.Offset, t.Offset + strLen t.Text, acc) else (-1, -1, acc)
        | GNode n ->
            let rec kids (cs : Green list) (lo : int) (hi : int) (acc : FoldRange list) : int * int * FoldRange list =
                match cs with
                | [] -> (lo, hi, acc)
                | c :: rest ->
                    let a, b, acc2 = walk starts textLen c acc
                    if a < 0 then kids rest lo hi acc2
                    else kids rest (if lo < 0 then a else lo) (if b > hi then b else hi) acc2
            let lo, hi, acc3 = kids n.Children (-1) (-1) acc
            let acc4 = imports starts textLen n.Children acc3
            if lo >= 0 && foldable n.NodeKind then
                let sl = lineOf starts lo
                let el = lineOf starts (hi - 1)
                if el > sl then (lo, hi, range sl el "" :: acc4) else (lo, hi, acc4)
            else (lo, hi, acc4)

    /// A run of `open` declarations among one node's children is one range.
    and imports (starts : int[]) (textLen : int) (cs : Green list) (acc : FoldRange list) : FoldRange list =
        let lineAt (g : Green) (first : bool) : int =
            let t = if first then Green.firstTokenWhere (real textLen) g else Green.lastTokenWhere (real textLen) g
            match t with
            | Some tk -> lineOf starts tk.Offset
            | None -> -1
        let close (runStart : int) (runEnd : int) (acc : FoldRange list) =
            if runStart >= 0 && runEnd > runStart then range runStart runEnd "imports" :: acc else acc
        let rec go (cs : Green list) (runStart : int) (runEnd : int) (acc : FoldRange list) : FoldRange list =
            match cs with
            | [] -> close runStart runEnd acc
            | (GNode n as g) :: rest when n.NodeKind = OpenDecl ->
                let s = lineAt g true
                let e = lineAt g false
                if s < 0 then go rest runStart runEnd acc
                elif runStart < 0 then go rest s e acc
                else go rest runStart e acc
            | GToken _ :: rest -> go rest runStart runEnd acc
            | _ :: rest -> go rest (-1) (-1) (close runStart runEnd acc)
        go cs (-1) (-1) acc

    /// Comments, from the trivia (a `//` inside a string is no comment): a
    /// multi-line block comment, and a run of lines holding nothing but a
    /// line comment.
    let comments (starts : int[]) (text : string) (toks : Token list) (acc : FoldRange list) : FoldRange list =
        let onlyThing (off : int) =
            let ls = starts.[lineOf starts off]
            let mutable ok = true
            for i in ls .. off - 1 do
                if text.[i] <> ' ' && text.[i] <> '\t' then ok <- false
            ok
        // every comment as (start offset, length, is a line comment)
        let found =
            toks
            |> List.collect (fun t ->
                let leadLen = t.Leading |> List.fold (fun s tr -> s + strLen tr.TriviaText) 0
                let rec at (off : int) (trs : Trivia list) : (int * int * bool) list =
                    match trs with
                    | [] -> []
                    | tr :: rest ->
                        let len = strLen tr.TriviaText
                        let here =
                            match tr.TriviaKind with
                            | LineComment -> [ (off, len, true) ]
                            | BlockComment -> [ (off, len, false) ]
                            | _ -> []
                        here @ at (off + len) rest
                if t.Offset < 0 || t.Offset > strLen text then []
                else at (t.Offset - leadLen) t.Leading @ at (t.Offset + strLen t.Text) t.Trailing)
        let blocks =
            found
            |> List.choose (fun (off, len, isLine) ->
                if isLine then None
                else
                    let sl = lineOf starts off
                    let el = lineOf starts (off + len - 1)
                    if el > sl then Some (range sl el "comment") else None)
        let lineRuns =
            let lines =
                found
                |> List.choose (fun (off, _, isLine) ->
                    if isLine && onlyThing off then Some (lineOf starts off) else None)
            let rec group (ls : int list) (s : int) (e : int) (out : FoldRange list) : FoldRange list =
                let flush (out : FoldRange list) = if s >= 0 && e > s then range s e "comment" :: out else out
                match ls with
                | [] -> flush out
                | l :: rest ->
                    if s >= 0 && l = e + 1 then group rest s l out
                    else group rest l l (flush out)
            group lines (-1) (-1) []
        blocks @ lineRuns @ acc

    /// One range per start line (the editor keys a fold by its first line),
    /// the widest winning, in line order.
    let tidy (rs : FoldRange list) : FoldRange list =
        rs
        |> List.sortWith (fun a b ->
            if a.FoldStart <> b.FoldStart then compare a.FoldStart b.FoldStart
            else compare b.FoldEnd a.FoldEnd)
        |> List.fold (fun (out : FoldRange list) r ->
            match out with
            | p :: _ when p.FoldStart = r.FoldStart -> out
            | _ -> r :: out) []
        |> List.rev

/// The workspace: one query database over a set of files. Both the LSP
/// server and the batch CLI talk to the compiler exclusively through this.
/// The auto-opened builtin prelude (FSharp.Core's role): well-known types
/// every file sees without an `open`. No module header, so its exports live
/// under bare names. `option<'a>` aliases the nominal `Option<'a>` so
/// postfix `'v option` and constructor results unify.
module Builtin =

    /// The prelude LIVES in stdlib/prelude.fpp — a real F++ source file with
    /// editor support. WHERE the text comes from is a host service (see
    /// Prelude.preludeSource): the .NET build reads an embedded resource so
    /// the binary stays self-contained, a wasm host supplies what it
    /// preloaded. Nothing here reaches past the seam.
    let source : string = preludeSource ()

    let path = Analysis.Classes.builtinPath

type ProjectResults =
    { Files : Fpp.Prelude.Dict<string, Analysis.Resolve.BindResult * Analysis.Infer.InferResult>
      Schemes : Fpp.Prelude.Dict<string, Analysis.Types.Scheme>
      /// interface name -> its methods as (name, arity), project-wide
      Interfaces : Fpp.Prelude.Dict<string, (string * int) list>
      /// derived class -> (its own type params, its base type), project-wide
      Bases : Fpp.Prelude.Dict<string, Analysis.Types.Var list * Analysis.Types.Type>
      /// "TypeName.MemberName" -> definition, project-wide
      Members : Fpp.Prelude.Dict<string, Analysis.Resolve.Definition>
      /// inference's member table, keyed by the receiver's DECORATED type
      /// name (Name`N for a multi-arity name) — what Lower consults first
      Fields : Fpp.Prelude.Dict<string, Analysis.Infer.FieldInfo>
      /// classes and their instances, project-wide
      Classes : Analysis.Classes.Tables
      /// the REWRITTEN tree per file: computation expressions are gone from
      /// it, and it is the one resolution, inference and lowering all saw
      Trees : Fpp.Prelude.Dict<string, Parser.ParseResult>
      /// type abbreviations, short name -> (params, target): what lets
      /// lowering resolve `interface aval<'T> with` to the interface it
      /// stands for, so every implementor lands in the same vtable slot
      Aliases : Fpp.Prelude.Dict<string, Analysis.Types.Var list * Analysis.Types.Type>
      /// the prelude's own inference result — it is source like any other
      /// file, and its bodies use the classes it declares
      /// carried so `fpp lib` can ship what the LIBRARY declared: these are
      /// project-wide tables a consumer cannot rediscover from decls alone
      Impls : Fpp.Prelude.Dict<string, string list>
      ImplTys : Fpp.Prelude.Dict<string, (Analysis.Types.Var list * Analysis.Types.Type) list>
      StructTypes : Fpp.Prelude.Dict<string, bool>
      Ctors : Fpp.Prelude.Dict<string, (int * Analysis.Types.Scheme) list>
      BuiltinInfer : Analysis.Infer.InferResult }

/// The prelude is a process-wide CONSTANT: parse, resolve and infer it once,
/// then seed every project with COPIES of its tables. Without this every
/// Workspace re-inferred ~1400 prelude lines, which the test suite (one
/// Workspace per test) paid hundreds of times over.
/// The prelude snapshot, as TEXT. The compiler library neither reads nor
/// writes it — the host hands in whatever it found and takes back whatever
/// was produced.
///
/// File IO does not belong here: `Workspace.fs` is COMPILED BY THIS
/// COMPILER, and a host API the self-hosted build does not implement
/// becomes a stub that takes its whole enclosing function with it. Reading
/// the cache from here trapped the self-host at module init — the fixpoint
/// caught it, nothing else did.
module PreludeCache =
    /// what the host loaded; "" for none
    let mutable input : string = ""
    /// what a MISS produced and the host should store; "" for nothing
    let mutable output : string = ""
    /// whether the host will actually STORE what a miss produces. OFF by
    /// default, and not a micro-optimisation: building a snapshot nobody
    /// reads costs a 2.4 MB string (three times over, for the round-trip
    /// check) and everything it is built from. Under the WASM-HOSTED
    /// compiler, which can store nothing, that ran the self-host out of
    /// memory against wasm32's 2 GB — the fixpoint failed with "we have the
    /// space but mmap didn't work" and no diagnostic anywhere else.
    let mutable wanted : bool = false

    /// FNV-1a over the prelude text, carried INSIDE the snapshot and checked
    /// on the way in. The host keys its file by the compiler binary, which
    /// cannot see a prelude edited underneath it.
    let srcHash (t : string) : string =
        let mutable a = 166136261
        let mutable b = 97
        for i in 0 .. strLen t - 1 do
            let c = int (charAt t i)
            a <- ((a ^^^ c) * 16777619) &&& 0x3FFFFFFF
            b <- ((b * 31) + c) &&& 0x3FFFFFFF
        string a + "x" + string b

module private BuiltinCache =
    type Cached =
        { Parse : Parser.ParseResult
          Bind : Analysis.Resolve.BindResult
          Inferred : Analysis.Infer.InferResult
          Imports : Fpp.Prelude.Dict<string, Analysis.Resolve.Definition>
          Schemes : Fpp.Prelude.Dict<string, Analysis.Types.Scheme>
          Aliases : Fpp.Prelude.Dict<string, Analysis.Types.Var list * Analysis.Types.Type>
          Fields : Fpp.Prelude.Dict<string, Analysis.Infer.FieldInfo>
          Ifaces : Fpp.Prelude.Dict<string, (string * int) list>
          Bases : Fpp.Prelude.Dict<string, Analysis.Types.Var list * Analysis.Types.Type>
          Impls : Fpp.Prelude.Dict<string, string list>
          ImplTys : Fpp.Prelude.Dict<string, (Analysis.Types.Var list * Analysis.Types.Type) list>
          StructTypes : Fpp.Prelude.Dict<string, bool>
          Ctors : Fpp.Prelude.Dict<string, (int * Analysis.Types.Scheme) list>
          Classes : Analysis.Classes.Tables
          Members : Fpp.Prelude.Dict<string, Analysis.Resolve.Definition> }
    let copyDict (src : Fpp.Prelude.Dict<'k, 'v>) : Fpp.Prelude.Dict<'k, 'v> =
        let d = dictNew<'k, 'v> ()
        for k, v in dictPairs src do dictSet d k v
        d

    let copyTables (t : Analysis.Classes.Tables) : Analysis.Classes.Tables =
        // instance VECTORS are mutated when a project adds instances, so
        // each project gets its own vectors, not the cached ones
        let inst = dictNew<string, Fpp.Prelude.Vec<Analysis.Classes.InstanceDef>> ()
        for k, v in dictPairs t.Instances do
            let nv = vecNew<Analysis.Classes.InstanceDef> ()
            for x in vecToList v do vecAdd nv x
            dictSet inst k nv
        // type-path vectors grow as a project declares types — own copies too
        let tps = dictNew<string, Fpp.Prelude.Vec<string>> ()
        for k, v in dictPairs t.TypePaths do
            let nv = vecNew<string> ()
            for x in vecToList v do vecAdd nv x
            dictSet tps k nv
        { Classes = copyDict t.Classes
          Instances = inst
          MemberOwner = copyDict t.MemberOwner
          TypePaths = tps
          LogPicks = dictNew<string, bool> ()
          PickLog = Fpp.Prelude.vecNew<string> ()
          HeadIndex = dictNew<string, int * Fpp.Prelude.Dict<string, Fpp.Prelude.Vec<int * Analysis.Classes.InstanceDef>> * Fpp.Prelude.Vec<int * Analysis.Classes.InstanceDef>> () }

    let compute (defines : string list) =
            let imports = dictNew<string, Analysis.Resolve.Definition> ()
            let schemes = dictNew<string, Analysis.Types.Scheme> ()
            let aliases = dictNew<string, Analysis.Types.Var list * Analysis.Types.Type> ()
            let fields = dictNew<string, Analysis.Infer.FieldInfo> ()
            let ifaces = dictNew<string, (string * int) list> ()
            let bases = dictNew<string, Analysis.Types.Var list * Analysis.Types.Type> ()
            let impls = dictNew<string, string list> ()
            let implTys = dictNew<string, (Analysis.Types.Var list * Analysis.Types.Type) list> ()
            let structTypes = dictNew<string, bool> ()
            let ctors = dictNew<string, (int * Analysis.Types.Scheme) list> ()
            let classes = Analysis.Classes.newTables ()
            let members = dictNew<string, Analysis.Resolve.Definition> ()
            // the prelude preprocesses like any other source: `#if NATIVE`
            // is how it gives the fpprt leg real monitors while the
            // single-threaded oracle keeps the no-op truth
            let src = fst (Fpp.Project.preprocess defines Builtin.source)
            // the tree is always built: it is what LOWERING walks, and
            // lowering is not cached (see below)
            let bp = Parser.parse src
            // the guard is HERE, not inside tryLoad: the self-hosted
            // compiler may stub an unsupported host API, and a stub takes
            // the whole enclosing function with it — so a disabled cache
            // must not CALL into the disk path at all, only skip it
            let wantHash = PreludeCache.srcHash src
            match (if PreludeCache.input = "" then None
                   else
                       match Fpp.Core.Serialize.decodePrelude PreludeCache.input with
                       // the host keys its file by the COMPILER binary, which
                       // cannot notice a prelude edited underneath it — so the
                       // snapshot carries its source's hash and is refused here
                       | Some sn when sn.PSrcHash = wantHash -> Some sn
                       | _ -> None) with
            | Some snap ->
                // the id supply is restored to where the run that wrote this
                // left it, so a project variable minted next gets the id it
                // would have got anyway
                Analysis.Types.reserveIds snap.PIdSupply
                { Parse = bp; Bind = snap.PBind; Inferred = snap.PInferred
                  Imports = snap.PImports; Schemes = snap.PSchemes
                  Aliases = snap.PAliases; Fields = snap.PFields
                  Ifaces = snap.PIfaces; Bases = snap.PBases; Impls = snap.PImpls
                  ImplTys = snap.PImplTys; StructTypes = snap.PStructTypes
                  Ctors = snap.PCtors; Classes = snap.PClasses
                  Members = snap.PMembers }
            | None ->
            let bb = Analysis.Resolve.resolve Builtin.path imports bp.Root
            for full, d in bb.Exports do dictSet imports full d
            for k, d in bb.Members do dictSet members k d
            let binf =
                Analysis.Infer.infer Builtin.path bp.Root bb schemes aliases fields ifaces bases impls implTys structTypes ctors classes
            // AFTER inference, so the mark covers every variable the prelude
            // minted — including ones no table still mentions
            (if not PreludeCache.wanted then () else
             match Fpp.Core.Serialize.encodePrelude
                       { PIdSupply = Analysis.Types.idSupplyMark ()
                         PSrcHash = wantHash
                         PImports = imports; PMembers = members; PSchemes = schemes
                         PAliases = aliases; PFields = fields; PIfaces = ifaces
                         PBases = bases; PImpls = impls; PImplTys = implTys
                         PStructTypes = structTypes; PCtors = ctors; PClasses = classes
                         PInferred = binf; PBind = bb } with
             | Some t -> PreludeCache.output <- t
             | None -> ())
            { Parse = bp; Bind = bb; Inferred = binf; Imports = imports
              Schemes = schemes; Aliases = aliases; Fields = fields
              Ifaces = ifaces; Bases = bases; Impls = impls; ImplTys = implTys
              StructTypes = structTypes; Ctors = ctors; Classes = classes
              Members = members }
    // Memoized by hand rather than with `lazy`: one cell, computed on first
    // use. F#'s `lazy` adds thread safety this single-threaded cache does
    // not need, and it is not part of the subset the compiler compiles.
    // keyed by the DEFINE SET: the prelude preprocesses per target, so a
    // NATIVE workspace and a WASM one see different prelude text in the
    // same process (the test suite makes both)
    let mutable cells : (string * Cached) list = []
    let force (defines : string list) : Cached =
        let key = String.concat ";" (List.sort defines)
        match cells |> List.tryFind (fun (k, _) -> k = key) with
        | Some (_, c) -> c
        | None ->
            let c = compute defines
            cells <- (key, c) :: cells
            c

// serializes wasm-linear emissions: WasmLin's state is module-global
module private WasmLinGate =
    let gate = obj ()

/// THE INCREMENTAL PROJECT CHECK. Files are checked in compile order, each
/// one reading and extending a set of project-wide tables. Each file's
/// CONTRIBUTION to those tables is kept as a delta, so an edit restarts from
/// the first changed file by replaying the deltas before it — and when the
/// changed file's contribution comes out the same as before (a body edit),
/// the files after it are kept as well, their references into it moved by
/// the edit's offset shift.
module private Chain =
    type Snap =
        { SImports : Fpp.Prelude.Dict<string, Analysis.Resolve.Definition>
          SSchemes : Fpp.Prelude.Dict<string, Analysis.Types.Scheme>
          SAliases : Fpp.Prelude.Dict<string, Analysis.Types.Var list * Analysis.Types.Type>
          SFields : Fpp.Prelude.Dict<string, Analysis.Infer.FieldInfo>
          SIfaces : Fpp.Prelude.Dict<string, (string * int) list>
          SBases : Fpp.Prelude.Dict<string, Analysis.Types.Var list * Analysis.Types.Type>
          SImpls : Fpp.Prelude.Dict<string, string list>
          SImplTys : Fpp.Prelude.Dict<string, (Analysis.Types.Var list * Analysis.Types.Type) list>
          SStructTypes : Fpp.Prelude.Dict<string, bool>
          SCtors : Fpp.Prelude.Dict<string, (int * Analysis.Types.Scheme) list>
          SClasses : Analysis.Classes.Tables
          SMembers : Fpp.Prelude.Dict<string, Analysis.Resolve.Definition> }

    /// what one file did to one table: the keys it set (new or replaced)
    /// and the keys it removed
    type TDelta<'v> =
        { Sets : (string * 'v) list
          Removes : string list }

    /// the same for a table of VECTORS, which files extend in place: per
    /// key the appended items, or (flag true) the vector's whole contents
    type VDelta<'a> =
        { VSets : (string * 'a list * bool) list
          VRemoves : string list }

    type Delta =
        { DImports : TDelta<Analysis.Resolve.Definition>
          DSchemes : TDelta<Analysis.Types.Scheme>
          DAliases : TDelta<Analysis.Types.Var list * Analysis.Types.Type>
          DFields : TDelta<Analysis.Infer.FieldInfo>
          DIfaces : TDelta<(string * int) list>
          DBases : TDelta<Analysis.Types.Var list * Analysis.Types.Type>
          DImpls : TDelta<string list>
          DImplTys : TDelta<(Analysis.Types.Var list * Analysis.Types.Type) list>
          DStructTypes : TDelta<bool>
          DCtors : TDelta<(int * Analysis.Types.Scheme) list>
          DClasses : TDelta<Analysis.Classes.ClassDef>
          DInstances : VDelta<Analysis.Classes.InstanceDef>
          DMemberOwner : TDelta<string>
          DTypePaths : VDelta<string>
          DMembers : TDelta<Analysis.Resolve.Definition> }

    /// one checked file: what it contributed, and its outputs
    type Entry =
        { EPath : string
          EText : string
          EDelta : Delta
          ETree : Parser.ParseResult
          EBind : Analysis.Resolve.BindResult
          EInfer : Analysis.Infer.InferResult
          ECe : (int * string) list
          /// every name the file mentions (`namesOf`), for the selective recheck
          ENames : Fpp.Prelude.Dict<string, bool> }

    let copyDict (src : Fpp.Prelude.Dict<'k, 'v>) : Fpp.Prelude.Dict<'k, 'v> =
        let d = dictNew<'k, 'v> ()
        for k, v in dictPairs src do dictSet d k v
        d

    let copyVecDict (src : Fpp.Prelude.Dict<string, Fpp.Prelude.Vec<'a>>) : Fpp.Prelude.Dict<string, Fpp.Prelude.Vec<'a>> =
        let d = dictNew<string, Fpp.Prelude.Vec<'a>> ()
        for k, v in dictPairs src do
            let nv = vecNew<'a> ()
            for x in vecToList v do vecAdd nv x
            dictSet d k nv
        d

    /// the class tables' own copy: instance and type-path VECTORS are mutated
    /// as files register, so a copy owns its vectors
    let copyTables (t : Analysis.Classes.Tables) : Analysis.Classes.Tables =
        { Classes = copyDict t.Classes
          Instances = copyVecDict t.Instances
          MemberOwner = copyDict t.MemberOwner
          TypePaths = copyVecDict t.TypePaths
          LogPicks = copyDict t.LogPicks
          PickLog = Fpp.Prelude.vecNew<string> ()
          HeadIndex = dictNew<string, int * Fpp.Prelude.Dict<string, Fpp.Prelude.Vec<int * Analysis.Classes.InstanceDef>> * Fpp.Prelude.Vec<int * Analysis.Classes.InstanceDef>> () }

    let copySnap (s : Snap) : Snap =
        { SImports = copyDict s.SImports
          SSchemes = copyDict s.SSchemes
          SAliases = copyDict s.SAliases
          SFields = copyDict s.SFields
          SIfaces = copyDict s.SIfaces
          SBases = copyDict s.SBases
          SImpls = copyDict s.SImpls
          SImplTys = copyDict s.SImplTys
          SStructTypes = copyDict s.SStructTypes
          SCtors = copyDict s.SCtors
          SClasses = copyTables s.SClasses
          SMembers = copyDict s.SMembers }

    // A value is "unchanged" when it is the SAME object: tables are only ever
    // written with dictSet, so a key a file did not touch still holds the
    // object it held before. A bool is boxed afresh and always reads as set,
    // which only costs a redundant entry.
    let diff (before : Fpp.Prelude.Dict<string, 'v>) (after : Fpp.Prelude.Dict<string, 'v>) : TDelta<'v> =
        let sets = vecNew<string * 'v> ()
        for k, v in dictPairs after do
            match dictTryFind before k with
            | Some o ->
                if not (System.Object.ReferenceEquals (box o, box v)) then vecAdd sets (k, v)
            | None -> vecAdd sets (k, v)
        let removes = vecNew<string> ()
        for k, _ in dictPairs before do
            if (dictTryFind after k).IsNone then vecAdd removes k
        { Sets = vecToList sets; Removes = vecToList removes }

    let diffVec (before : Fpp.Prelude.Dict<string, Fpp.Prelude.Vec<'a>>) (after : Fpp.Prelude.Dict<string, Fpp.Prelude.Vec<'a>>) : VDelta<'a> =
        let sets = vecNew<string * 'a list * bool> ()
        for k, av in dictPairs after do
            match dictTryFind before k with
            | None -> vecAdd sets (k, vecToList av, true)
            | Some bv ->
                let n = vecLen bv
                let mutable prefix = vecLen av >= n
                let mutable i = 0
                while prefix && i < n do
                    if not (System.Object.ReferenceEquals (box (vecGet bv i), box (vecGet av i))) then prefix <- false
                    i <- i + 1
                if not prefix then vecAdd sets (k, vecToList av, true)
                elif vecLen av > n then
                    let added = vecNew<'a> ()
                    for j in n .. vecLen av - 1 do vecAdd added (vecGet av j)
                    vecAdd sets (k, vecToList added, false)
        let removes = vecNew<string> ()
        for k, _ in dictPairs before do
            if (dictTryFind after k).IsNone then vecAdd removes k
        { VSets = vecToList sets; VRemoves = vecToList removes }

    let diffAll (b : Snap) (a : Snap) : Delta =
        { DImports = diff b.SImports a.SImports
          DSchemes = diff b.SSchemes a.SSchemes
          DAliases = diff b.SAliases a.SAliases
          DFields = diff b.SFields a.SFields
          DIfaces = diff b.SIfaces a.SIfaces
          DBases = diff b.SBases a.SBases
          DImpls = diff b.SImpls a.SImpls
          DImplTys = diff b.SImplTys a.SImplTys
          DStructTypes = diff b.SStructTypes a.SStructTypes
          DCtors = diff b.SCtors a.SCtors
          DClasses = diff b.SClasses.Classes a.SClasses.Classes
          DInstances = diffVec b.SClasses.Instances a.SClasses.Instances
          DMemberOwner = diff b.SClasses.MemberOwner a.SClasses.MemberOwner
          DTypePaths = diffVec b.SClasses.TypePaths a.SClasses.TypePaths
          DMembers = diff b.SMembers a.SMembers }

    let apply (d : Fpp.Prelude.Dict<string, 'v>) (td : TDelta<'v>) : unit =
        for k, v in td.Sets do dictSet d k v
        for k in td.Removes do dictRemove d k

    let applyVec (d : Fpp.Prelude.Dict<string, Fpp.Prelude.Vec<'a>>) (vd : VDelta<'a>) : unit =
        for k, items, whole in vd.VSets do
            let existing = if whole then None else dictTryFind d k
            let v =
                match existing with
                | Some v -> v
                | None ->
                    let nv = vecNew<'a> ()
                    dictSet d k nv
                    nv
            for x in items do vecAdd v x
        for k in vd.VRemoves do dictRemove d k

    /// replay one file's contribution onto the live tables. The class
    /// instance index is keyed by a GLOBAL generation, not by table, so the
    /// caller invalidates it once the replay is done.
    let applyAll (a : Snap) (d : Delta) : unit =
        apply a.SImports d.DImports
        apply a.SSchemes d.DSchemes
        apply a.SAliases d.DAliases
        apply a.SFields d.DFields
        apply a.SIfaces d.DIfaces
        apply a.SBases d.DBases
        apply a.SImpls d.DImpls
        apply a.SImplTys d.DImplTys
        apply a.SStructTypes d.DStructTypes
        apply a.SCtors d.DCtors
        apply a.SClasses.Classes d.DClasses
        applyVec a.SClasses.Instances d.DInstances
        apply a.SClasses.MemberOwner d.DMemberOwner
        applyVec a.SClasses.TypePaths d.DTypePaths
        apply a.SMembers d.DMembers

    // ---- relocation ---------------------------------------------------------

    /// An edit as ONE replaced span of a file: offsets before it stay, offsets
    /// after it move by `RShift`, and an offset inside it has no image — a
    /// declaration that sits in the edited text is not "the same" one.
    type Reloc =
        { RPath : string
          RStart : int
          ROldEnd : int
          RShift : int
          ROldLen : int
          /// an EARLIER edit this one follows: offsets go through it first.
          /// Keystrokes compose — one span each — where diffing the first
          /// text against the last would merge them into one wide span
          RPrev : Reloc option
          mutable RFail : bool
          /// why it failed, for FPP_INC_TIMES
          mutable RWhy : string }

    let noReloc () : Reloc =
        { RPath = "\000"; RStart = 2000000000; ROldEnd = 2000000000; RShift = 0; ROldLen = 2000000000; RPrev = None; RFail = false; RWhy = "" }

    let relocOf (path : string) (oldT : string) (newT : string) : Reloc =
        let lo = strLen oldT
        let ln = strLen newT
        let mutable p = 0
        while p < lo && p < ln && charAt oldT p = charAt newT p do p <- p + 1
        let mutable s = 0
        while s < lo - p && s < ln - p && charAt oldT (lo - 1 - s) = charAt newT (ln - 1 - s) do s <- s + 1
        { RPath = path; RStart = p; ROldEnd = lo - s; RShift = ln - lo; ROldLen = lo; RPrev = None; RFail = false; RWhy = "" }

    /// Offsets at or past 10M are SYNTHETIC — a fixed bias plus a counter
    /// (derived instances at 300M, CE rewrites at 500M, stamps at 800M) —
    /// and name no source position, so no edit moves them. One between the
    /// end of the file and that bias could be EOF-relative (anonymous
    /// record types live past EOF), so it fails rather than guess.
    let rec reloOff (r : Reloc) (o0 : int) : int =
        let o =
            match r.RPrev with
            | Some pr ->
                let x = reloOff pr o0
                (if pr.RFail && not r.RFail then
                    r.RFail <- true
                    r.RWhy <- pr.RWhy)
                pr.RFail <- false
                x
            | None -> o0
        if o < r.RStart then o
        elif o >= 10000000 then o
        elif o >= r.ROldEnd && o < r.ROldLen then o + r.RShift
        else
            (if not r.RFail then r.RWhy <- "offset " + string o)
            r.RFail <- true
            o

    /// `r` after `prev`: offsets of the text `prev` started from, through both
    let compose (prev : Reloc) (r : Reloc) : Reloc =
        { r with RPrev = Some { prev with RFail = false; RWhy = "" } }

    let reloDef (r : Reloc) (d : Analysis.Resolve.Definition) : Analysis.Resolve.Definition =
        if d.Path = r.RPath then { d with Offset = reloOff r d.Offset } else d

    /// Keys embed offsets two ways: `<path>:<offset>` (schemes, alias
    /// declarations) and `@<offset>` (instances, constructors). `withAt`
    /// says whether the `@` ones are the relocated file's — true only for
    /// the keys that file contributed itself.
    let reloKey (r : Reloc) (withAt : bool) (k : string) : string =
        let n = strLen k
        let pl = strLen r.RPath
        let b = sbNew ()
        let mutable i = 0
        while i < n do
            let c = charAt k i
            let atNum = withAt && c = '@' && i + 1 < n && isDigit (charAt k (i + 1))
            let pathNum =
                (not atNum) && pl > 0 && c = charAt r.RPath 0 && i + pl + 1 < n
                && charAt k (i + pl) = ':' && isDigit (charAt k (i + pl + 1)) && substr k i pl = r.RPath
            if atNum || pathNum then
                let head = if atNum then 1 else pl + 1
                sbAdd b (substr k i head)
                let mutable j = i + head
                let mutable v = 0
                while j < n && isDigit (charAt k j) do
                    v <- v * 10 + (int (charAt k j) - int '0')
                    j <- j + 1
                sbAdd b (string (reloOff r v))
                i <- j
            else
                sbAdd b (substr k i 1)
                i <- i + 1
        sbText b

    /// the `@<offset>` numbers in a key
    let atNumbers (k : string) : int list =
        let n = strLen k
        let out = vecNew<int> ()
        let mutable i = 0
        while i < n do
            if charAt k i = '@' && i + 1 < n && isDigit (charAt k (i + 1)) then
                let mutable j = i + 1
                let mutable v = 0
                while j < n && isDigit (charAt k j) do
                    v <- v * 10 + (int (charAt k j) - int '0')
                    j <- j + 1
                vecAdd out v
                i <- j
            else i <- i + 1
        vecToList out

    // ---- the fingerprint of a contribution ----------------------------------

    /// A canonical rendering: keys sorted, type variables numbered by first
    /// appearance (ids differ run to run), the edited file's offsets moved
    /// by `R`. Two contributions with equal fingerprints say the same thing
    /// to every later file.
    type Fp =
        { B : Fpp.Prelude.Builder
          Vars : Fpp.Prelude.Dict<int, int>
          mutable NextVar : int
          R : Reloc
          /// whether `@<offset>` in a key is the relocated file's own
          At : bool }

    let fpS (f : Fp) (s : string) : unit = sbAdd f.B s
    let fpI (f : Fp) (i : int) : unit = sbAdd f.B (string i)
    let fpOff (f : Fp) (path : string) (o : int) : unit =
        fpI f (if path = f.R.RPath then reloOff f.R o else o)

    let fpVar (f : Fp) (id : int) : unit =
        let n =
            match dictTryFind f.Vars id with
            | Some n -> n
            | None ->
                let n = f.NextVar
                f.NextVar <- n + 1
                dictSet f.Vars id n
                n
        fpS f "'"
        fpI f n

    let rec fpType (f : Fp) (t : Analysis.Types.Type) : unit =
        match Analysis.Types.prune t with
        | Analysis.Types.TVar v -> fpVar f v.Id
        | Analysis.Types.TCon (n, args) ->
            // a declaration IDENTITY rides the alias table as a constructor
            // name (`$aritydup` -> TCon "<path>:<offset>"), so a name may
            // carry the edited file's offsets too
            fpS f (reloKey f.R false n)
            if not (List.isEmpty args) then
                fpS f "<"
                for a in args do
                    fpType f a
                    fpS f ","
                fpS f ">"
        | Analysis.Types.TFun (a, b) ->
            fpS f "("
            fpType f a
            fpS f "->"
            fpType f b
            fpS f ")"
        | Analysis.Types.TTuple ts ->
            fpS f "("
            for x in ts do
                fpType f x
                fpS f "*"
            fpS f ")"
        | Analysis.Types.TApp (h, args) ->
            fpS f "@("
            fpType f h
            for a in args do
                fpS f ","
                fpType f a
            fpS f ")"

    let fpVars (f : Fp) (vs : Analysis.Types.Var list) : unit =
        fpS f "["
        for v in vs do fpType f (Analysis.Types.TVar v)
        fpS f "]"

    let fpTypes (f : Fp) (ts : Analysis.Types.Type list) : unit =
        fpS f "["
        for t in ts do
            fpType f t
            fpS f ";"
        fpS f "]"

    let fpStrs (f : Fp) (ss : string list) : unit =
        fpS f "["
        for s in ss do
            fpS f s
            fpS f ";"
        fpS f "]"

    let fpCon (f : Fp) (c : Analysis.Types.Constraint) : unit =
        fpS f c.Class
        fpTypes f c.Args
        for n, t in c.Assoc do
            fpS f n
            fpS f "="
            fpType f t

    let fpCons (f : Fp) (cs : Analysis.Types.Constraint list) : unit =
        fpS f "{"
        for c in cs do
            fpCon f c
            fpS f ";"
        fpS f "}"

    let fpScheme (f : Fp) (s : Analysis.Types.Scheme) : unit =
        fpVars f s.Quantified
        fpCons f s.Constraints
        fpType f s.Body

    let fpDef (f : Fp) (d : Analysis.Resolve.Definition) : unit =
        fpS f d.Name
        fpS f "|"
        fpS f (Analysis.Resolve.kindLabel d.Kind)
        fpS f "|"
        fpS f d.Path
        fpS f "|"
        fpOff f d.Path d.Offset
        fpS f "|"
        fpI f d.Length
        fpS f "|"
        fpI f d.Access

    let fpVarsType (f : Fp) (vt : Analysis.Types.Var list * Analysis.Types.Type) : unit =
        let vs, t = vt
        fpVars f vs
        fpType f t

    let fpField (f : Fp) (fi : Analysis.Infer.FieldInfo) : unit =
        fpS f fi.TypeName
        fpVars f fi.Params
        fpVars f fi.Quantified
        fpType f fi.FieldType
        (match fi.DefKey with
         | Some (p, o) ->
             fpS f p
             fpS f ":"
             fpOff f p o
         | None -> fpS f "-")
        fpS f (if fi.IsStatic then "S" else "I")
        fpI f fi.Optionals
        fpStrs f fi.ParamNames
        fpCons f fi.Constraints
        fpI f fi.Access

    let fpInstMember (f : Fp) (m : Analysis.Classes.InstMember) : unit =
        fpS f m.MPath
        fpS f ":"
        fpOff f m.MPath m.MOffset
        fpS f m.MName
        fpS f (if m.MTakesUnit then "u" else "-")
        fpS f (if m.MTupled then "t" else "-")
        fpStrs f m.MInst

    let fpClass (f : Fp) (c : Analysis.Classes.ClassDef) : unit =
        fpS f c.Name
        fpVars f c.Params
        for k in c.ParamKinds do fpI f k
        fpStrs f c.DotMembers
        fpStrs f c.Assoc
        fpCons f c.Supers
        for n, s in c.Members do
            fpS f n
            fpScheme f s
        fpS f c.Path
        fpOff f c.Path c.Offset

    let fpInstance (f : Fp) (i : Analysis.Classes.InstanceDef) : unit =
        fpS f i.Class
        fpVars f i.Params
        fpTypes f i.Head
        for n, t in i.Assoc do
            fpS f n
            fpType f t
        fpCons f i.Context
        for n, m in i.Members do
            fpS f n
            fpInstMember f m
        fpS f (if i.Builtin then "B" else "-")
        fpS f i.Path
        fpOff f i.Path i.Offset

    let fpCtors (f : Fp) (cs : (int * Analysis.Types.Scheme) list) : unit =
        for o, s in cs do
            // a constructor list names offsets without a path; they are the
            // declaring file's
            fpI f (reloOff f.R o)
            fpScheme f s
            fpS f ";"

    let fpIfaces (f : Fp) (ms : (string * int) list) : unit =
        for n, k in ms do
            fpS f n
            fpI f k
            fpS f ";"

    let fpImplTys (f : Fp) (xs : (Analysis.Types.Var list * Analysis.Types.Type) list) : unit =
        for x in xs do
            fpVarsType f x
            fpS f ";"

    let fpTable (f : Fp) (name : string) (td : TDelta<'v>) (render : Fp -> 'v -> unit) : unit =
        fpS f "\n#"
        fpS f name
        let keyed = td.Sets |> List.map (fun (k, v) -> (reloKey f.R f.At k, v)) |> List.sortBy fst
        for k, v in keyed do
            fpS f "\n"
            fpS f k
            fpS f "="
            render f v
        for k in List.sort (List.map (reloKey f.R f.At) td.Removes) do
            fpS f "\n-"
            fpS f k

    let fpVTable (f : Fp) (name : string) (vd : VDelta<'a>) (render : Fp -> 'a -> unit) : unit =
        fpS f "\n#"
        fpS f name
        let keyed = vd.VSets |> List.map (fun (k, items, whole) -> (reloKey f.R f.At k, (items, whole))) |> List.sortBy fst
        for k, (items, whole) in keyed do
            fpS f "\n"
            fpS f k
            fpS f (if whole then "=" else "+=")
            for x in items do
                render f x
                fpS f ";"
        for k in List.sort (List.map (reloKey f.R f.At) vd.VRemoves) do
            fpS f "\n-"
            fpS f k

    let fpBool (f : Fp) (b : bool) : unit = fpS f (if b then "T" else "F")

    let fingerprint (r : Reloc) (d : Delta) : string =
        let f = { B = sbNew (); Vars = dictNew<int, int> (); NextVar = 0; R = r; At = true }
        fpTable f "imports" d.DImports fpDef
        fpTable f "schemes" d.DSchemes fpScheme
        fpTable f "aliases" d.DAliases fpVarsType
        fpTable f "fields" d.DFields fpField
        fpTable f "ifaces" d.DIfaces fpIfaces
        fpTable f "bases" d.DBases fpVarsType
        fpTable f "impls" d.DImpls fpStrs
        fpTable f "implTys" d.DImplTys fpImplTys
        fpTable f "structTypes" d.DStructTypes fpBool
        fpTable f "ctors" d.DCtors fpCtors
        fpTable f "classes" d.DClasses fpClass
        fpVTable f "instances" d.DInstances fpInstance
        fpTable f "memberOwner" d.DMemberOwner fpS
        fpVTable f "typePaths" d.DTypePaths fpS
        fpTable f "members" d.DMembers fpDef
        sbText f.B

    // ---- moving a later file's references --------------------------------

    /// What a LATER file must have relocated when the edited file's
    /// contribution is unchanged: every (path, offset) naming the edited
    /// file. Two kinds of reference carry no path, and each is matched
    /// against what the edited file declared: a constructor offset, and an
    /// `@<offset>` inside a string. Anything ambiguous sets `RFail`, and
    /// the caller re-checks the file instead.
    type Moves =
        { MR : Reloc
          /// constructor offsets the edited file declared
          MCtors : Fpp.Prelude.Dict<int, bool>
          /// `@<offset>` numbers of the edited file's that MOVE
          MAts : Fpp.Prelude.Dict<int, bool> }

    let movesOf (r : Reloc) (d : Delta) : Moves =
        let ctors = dictNew<int, bool> ()
        for _, cs in d.DCtors.Sets do
            for o, _ in cs do dictSet ctors o true
        let ats = dictNew<int, bool> ()
        let keys =
            (d.DMembers.Sets |> List.map fst) @ (d.DSchemes.Sets |> List.map fst)
            @ (d.DFields.Sets |> List.map fst) @ (d.DImports.Sets |> List.map fst)
        for k in keys do
            for o in atNumbers k do
                if reloOff r o <> o || r.RFail then dictSet ats o true
                r.RFail <- false
        { MR = r; MCtors = ctors; MAts = ats }

    /// a string a later file holds must not NAME the edited file's moving
    /// declarations, or keeping it would keep a stale name
    /// a KEY a later file contributed carries that file's own `@<offset>`s,
    /// so only the path is checked there
    let checkKey (m : Moves) (s : string) : unit =
        if not m.MR.RFail && s.IndexOf m.MR.RPath >= 0 then
            m.MR.RFail <- true
            m.MR.RWhy <- "key names the file: " + s

    let checkStr (m : Moves) (s : string) : unit =
        if not m.MR.RFail then
            if s.IndexOf m.MR.RPath >= 0 then
                m.MR.RFail <- true
                m.MR.RWhy <- "names the file: " + s
            elif s.IndexOf "@" >= 0 then
                for o in atNumbers s do
                    if (dictTryFind m.MAts o).IsSome then
                        m.MR.RFail <- true
                        m.MR.RWhy <- "names a moving @offset: " + s

    let moveCtor (m : Moves) (own : Fpp.Prelude.Dict<int, bool>) (o : int) : int =
        if (dictTryFind m.MCtors o).IsSome then
            // the same offset declared in the later file too: no way to tell
            (if (dictTryFind own o).IsSome then
                m.MR.RFail <- true
                m.MR.RWhy <- "constructor offset declared in both: " + string o)
            reloOff m.MR o
        else o

    let moveInstMember (r : Reloc) (im : Analysis.Classes.InstMember) : Analysis.Classes.InstMember =
        if im.MPath = r.RPath then { im with MOffset = reloOff r im.MOffset } else im

    let moveTable (m : Moves) (td : TDelta<'v>) (mv : 'v -> 'v) : TDelta<'v> =
        let sets = vecNew<string * 'v> ()
        for k, v in td.Sets do
            checkKey m k
            vecAdd sets (k, mv v)
        { Sets = vecToList sets; Removes = td.Removes }

    let moveDelta (m : Moves) (own : Fpp.Prelude.Dict<int, bool>) (d : Delta) : Delta =
        let r = m.MR
        let same (x : 'v) : 'v = x
        let mvField (fi : Analysis.Infer.FieldInfo) : Analysis.Infer.FieldInfo =
            match fi.DefKey with
            | Some (p, o) ->
                if p = r.RPath then { fi with DefKey = Some (p, reloOff r o) } else fi
            | None -> fi
        let mvCtors (cs : (int * Analysis.Types.Scheme) list) : (int * Analysis.Types.Scheme) list =
            cs |> List.map (fun (o, s) -> (moveCtor m own o, s))
        let mvClass (c : Analysis.Classes.ClassDef) : Analysis.Classes.ClassDef =
            if c.Path = r.RPath then { c with Offset = reloOff r c.Offset } else c
        let mvInst (i : Analysis.Classes.InstanceDef) : Analysis.Classes.InstanceDef =
            let ms = i.Members |> List.map (fun (n, im) -> (n, moveInstMember r im))
            let off = if i.Path = r.RPath then reloOff r i.Offset else i.Offset
            { i with Members = ms; Offset = off }
        let insts = vecNew<string * Analysis.Classes.InstanceDef list * bool> ()
        for k, items, whole in d.DInstances.VSets do
            checkKey m k
            vecAdd insts (k, List.map mvInst items, whole)
        { DImports = moveTable m d.DImports (reloDef r)
          DSchemes = moveTable m d.DSchemes same
          DAliases = moveTable m d.DAliases same
          DFields = moveTable m d.DFields mvField
          DIfaces = moveTable m d.DIfaces same
          DBases = moveTable m d.DBases same
          DImpls = moveTable m d.DImpls same
          DImplTys = moveTable m d.DImplTys same
          DStructTypes = moveTable m d.DStructTypes same
          DCtors = moveTable m d.DCtors mvCtors
          DClasses = moveTable m d.DClasses mvClass
          DInstances = { VSets = vecToList insts; VRemoves = d.DInstances.VRemoves }
          DMemberOwner = moveTable m d.DMemberOwner same
          DTypePaths = d.DTypePaths
          DMembers = moveTable m d.DMembers (reloDef r) }

    let moveBind (r : Reloc) (b : Analysis.Resolve.BindResult) : Analysis.Resolve.BindResult =
        let uses = b.Resolutions |> List.map (fun u -> { u with Def = reloDef r u.Def })
        { b with
            Definitions = List.map (reloDef r) b.Definitions
            Resolutions = uses
            Exports = b.Exports |> List.map (fun (k, d) -> (k, reloDef r d))
            Members = b.Members |> List.map (fun (k, d) -> (k, reloDef r d)) }

    let moveInfer (m : Moves) (own : Fpp.Prelude.Dict<int, bool>) (i : Analysis.Infer.InferResult) : Analysis.Infer.InferResult =
        let r = m.MR
        for _, s in i.Diagnostics do checkStr m s
        for _, s in i.Warnings do checkStr m s
        for _, ss in i.InstSites do
            for s in ss do checkStr m s
        for _, s in i.MemberSites do checkStr m s
        for _, s in i.FieldOwners do checkStr m s
        for _, s in i.ClassPending do checkStr m s
        for _, s in i.OpTypes do checkStr m s
        for _, s in i.ShowTypes do checkStr m s
        for _, s in i.StrTypes do checkStr m s
        for _, s in i.CompBuilders do checkStr m s
        for _, _, s in i.ExprTypes do checkStr m s
        for _, _, s in i.DefTypes do checkStr m s
        let ctorSites = i.CtorSites |> List.map (fun (u, o) -> (u, moveCtor m own o))
        let classUses = i.ClassUses |> List.map (fun (u, im) -> (u, moveInstMember r im))
        let mvPack (pk : string * int * string * string list) : string * int * string * string list =
            let (p, o, n, xs) = pk
            (p, (if p = r.RPath then reloOff r o else o), n, xs)
        let packs = i.ExistPack |> List.map (fun (u, ps) -> (u, List.map mvPack ps))
        { i with CtorSites = ctorSites; ClassUses = classUses; ExistPack = packs }

    /// a later file's entry, moved past the edit — or None when something
    /// in it could not be moved with certainty
    let moveEntry (m : Moves) (e : Entry) : Entry option =
        let own = dictNew<int, bool> ()
        for d in e.EBind.Definitions do
            if d.Path = e.EPath then dictSet own d.Offset true
        let b = moveBind m.MR e.EBind
        let inf = moveInfer m own e.EInfer
        let d = moveDelta m own e.EDelta
        if m.MR.RFail then None
        else Some { e with EDelta = d; EBind = b; EInfer = inf }

    // ---- dependency by NAME, for an edit that changed a signature ---------

    /// What the compiler calls on a file's behalf with no token to show for
    /// it: the enumerator and object protocols, indexers, slicing. (Builder
    /// methods of a computation expression are spelled in the DESUGARED
    /// tree, which is what `namesOf` reads.)
    let implicitNames =
        [ "GetEnumerator"; "MoveNext"; "Current"; "Dispose"; "Reset"
          "ToString"; "Equals"; "GetHashCode"; "CompareTo"
          "Item"; "get_Item"; "set_Item"; "GetSlice"; "SetSlice"
          "Invoke"; "Value"; "HasValue"; "Length"; "Count"; "new"
          "Bind"; "Return"; "ReturnFrom"; "Yield"; "YieldFrom"; "Zero"; "Combine"
          "Delay"; "Run"; "For"; "While"; "TryWith"; "TryFinally"; "Using"; "Source" ]

    /// every identifier and operator a file's desugared tree mentions
    let namesOf (tree : Parser.ParseResult) : Fpp.Prelude.Dict<string, bool> =
        let d = dictNew<string, bool> ()
        for tk in Green.tokens (GNode tree.Root) do
            if tk.Kind = Syntax.Ident || tk.Kind = Syntax.Operator then dictSet d tk.Text true
        for n in implicitNames do dictSet d n true
        d

    /// One rendering per table ENTRY ("table|key" -> text), each with its
    /// own variable numbering, so two contributions compare entry by entry.
    let entryFps (r : Reloc) (withAt : bool) (d : Delta) : Fpp.Prelude.Dict<string, string> =
        let out = dictNew<string, string> ()
        let fresh () : Fp = { B = sbNew (); Vars = dictNew<int, int> (); NextVar = 0; R = r; At = withAt }
        let put (table : string) (k : string) (f : Fp) : unit =
            dictSet out (table + "|" + reloKey r withAt k) (sbText f.B)
        let gone (table : string) (k : string) : unit =
            dictSet out (table + "|-" + reloKey r withAt k) "-"
        for k, v in d.DImports.Sets do
            let f = fresh ()
            fpDef f v
            put "imports" k f
        for k, v in d.DSchemes.Sets do
            let f = fresh ()
            fpScheme f v
            put "schemes" k f
        for k, v in d.DAliases.Sets do
            let f = fresh ()
            fpVarsType f v
            put "aliases" k f
        for k, v in d.DFields.Sets do
            let f = fresh ()
            fpField f v
            put "fields" k f
        for k, v in d.DIfaces.Sets do
            let f = fresh ()
            fpIfaces f v
            put "ifaces" k f
        for k, v in d.DBases.Sets do
            let f = fresh ()
            fpVarsType f v
            put "bases" k f
        for k, v in d.DImpls.Sets do
            let f = fresh ()
            fpStrs f v
            put "impls" k f
        for k, v in d.DImplTys.Sets do
            let f = fresh ()
            fpImplTys f v
            put "implTys" k f
        for k, v in d.DStructTypes.Sets do
            let f = fresh ()
            fpBool f v
            put "structTypes" k f
        for k, v in d.DCtors.Sets do
            let f = fresh ()
            fpCtors f v
            put "ctors" k f
        for k, v in d.DClasses.Sets do
            let f = fresh ()
            fpClass f v
            put "classes" k f
        for k, items, whole in d.DInstances.VSets do
            let f = fresh ()
            fpS f (if whole then "=" else "+=")
            for x in items do fpInstance f x
            put "instances" k f
        for k, v in d.DMemberOwner.Sets do
            let f = fresh ()
            fpS f v
            put "memberOwner" k f
        for k, items, whole in d.DTypePaths.VSets do
            let f = fresh ()
            fpS f (if whole then "=" else "+=")
            for x in items do fpS f x
            put "typePaths" k f
        for k, v in d.DMembers.Sets do
            let f = fresh ()
            fpDef f v
            put "members" k f
        for k in d.DImports.Removes do gone "imports" k
        for k in d.DSchemes.Removes do gone "schemes" k
        for k in d.DAliases.Removes do gone "aliases" k
        for k in d.DFields.Removes do gone "fields" k
        for k in d.DIfaces.Removes do gone "ifaces" k
        for k in d.DBases.Removes do gone "bases" k
        for k in d.DImpls.Removes do gone "impls" k
        for k in d.DImplTys.Removes do gone "implTys" k
        for k in d.DStructTypes.Removes do gone "structTypes" k
        for k in d.DCtors.Removes do gone "ctors" k
        for k in d.DClasses.Removes do gone "classes" k
        for k in d.DInstances.VRemoves do gone "instances" k
        for k in d.DMemberOwner.Removes do gone "memberOwner" k
        for k in d.DTypePaths.VRemoves do gone "typePaths" k
        for k in d.DMembers.Removes do gone "members" k
        out

    /// the entries whose rendering differs, or that only one side has
    let changedKeys (olds : Fpp.Prelude.Dict<string, string>) (news : Fpp.Prelude.Dict<string, string>) : string list =
        let out = vecNew<string> ()
        for k, v in dictPairs news do
            match dictTryFind olds k with
            | Some o -> if o <> v then vecAdd out k
            | None -> vecAdd out k
        for k, _ in dictPairs olds do
            if (dictTryFind news k).IsNone then vecAdd out k
        vecToList out

    /// an identifier a file could MENTION (letters, digits, `_`, `'`)
    let isPlainName (s : string) : bool =
        let mutable ok = strLen s > 0 && not (isDigit (charAt s 0))
        for i in 0 .. strLen s - 1 do
            let c = charAt s i
            if not (isAsciiLetter c || isDigit c || c = '_' || c = '\'') then ok <- false
        ok

    /// A change only class selection could notice — an instance, a class —
    /// is read by NO name: every later file depends on it.
    let isGlobalKey (ck : string) : bool =
        ck.StartsWith "classes|" || ck.StartsWith "instances|"

    /// Could a file mentioning `names` have read this changed entry? An
    /// entry is named by its key's LAST segment (`M.f` -> f, `T.M#2` -> M,
    /// `$arity:T:1` -> T); a scheme key (`path:offset`) through the
    /// definition at that position. Anything without a plain name — an
    /// operator member, a `type `/`autoopen ` export, an unknown position —
    /// is read by everyone.
    let relevant (names : Fpp.Prelude.Dict<string, bool>) (defNames : Fpp.Prelude.Dict<string, string>) (ck : string) : bool =
        let bar = ck.IndexOf "|"
        let table = ck.Substring (0, bar)
        let key0 = ck.Substring (bar + 1)
        let key = if key0.StartsWith "-" then key0.Substring 1 else key0
        if isGlobalKey ck then true
        elif key.IndexOf " " >= 0 then true
        elif table = "schemes" then
            match dictTryFind defNames key with
            | Some n -> (dictTryFind names n).IsSome
            | None -> true
        else
            let mutable cut = 0
            for i in 0 .. strLen key - 1 do
                let c = charAt key i
                if c = '.' || c = ':' then cut <- i + 1
            let tail = key.Substring cut
            let h = tail.IndexOf "#"
            let t1 = if h >= 0 then tail.Substring (0, h) else tail
            let b = t1.IndexOf "`"
            let name = if b >= 0 then t1.Substring (0, b) else t1
            if not (isPlainName name) then true
            else (dictTryFind names name).IsSome

    /// The state of a SELECTIVE recheck: the edited file's signature
    /// changed, so later files are re-checked only when they mention what
    /// changed — and what a re-checked file changes joins the set.
    type Selective =
        { SR : Reloc
          SMoves : Moves
          SChanged : Fpp.Prelude.Vec<string>
          /// scheme key (`path:offset`) -> the definition's name
          SDefNames : Fpp.Prelude.Dict<string, string>
          /// the edited file's position, and its entry as it was BEFORE the
          /// edit — what every kept later file was computed against, so a
          /// further keystroke in it compares with this, not with the last
          /// keystroke's check
          SAIdx : int
          SOrigA : Entry
          /// the previous entries of the later files, by position
          SOld : Fpp.Prelude.Dict<int, Entry> }

    let relevantAny (s : Selective) (names : Fpp.Prelude.Dict<string, bool>) : bool =
        let mutable hit = false
        for ck in vecToList s.SChanged do
            if not hit && relevant names s.SDefNames ck then hit <- true
        hit

    /// name the scheme keys of one file's definitions, old (relocated) and new
    let addDefNames (s : Selective) (r : Reloc) (oldB : Analysis.Resolve.BindResult) (newB : Analysis.Resolve.BindResult) : unit =
        for d in oldB.Definitions do
            let o = if d.Path = r.RPath then reloOff r d.Offset else d.Offset
            dictSet s.SDefNames (d.Path + ":" + string o) d.Name
        for d in newB.Definitions do
            dictSet s.SDefNames (d.Path + ":" + string d.Offset) d.Name
        r.RFail <- false

/// The chain as TEXT, for the editor to keep between sessions. Each entry is
/// its file's path and text, its contribution, resolution, inference and CE
/// diagnostics; the tree is not kept — it is re-parsed on load.
module private ChainCodec =
    open Fpp.Core.Serialize

    let tag = "fppchain1"

    let encTD (enc : 'v -> Sx) (td : Chain.TDelta<'v>) : Sx =
        L [ L (td.Sets |> List.map (fun (k, v) -> L [ S k; enc v ])); L (td.Removes |> List.map S) ]

    let decTD (dec : Sx -> 'v) (x : Sx) : Chain.TDelta<'v> =
        match x with
        | L [ sets; rems ] ->
            { Chain.Sets = dL sets |> List.choose (fun e -> match e with L [ k; v ] -> Some (dS k, dec v) | _ -> None)
              Chain.Removes = dL rems |> List.map dS }
        | _ -> { Chain.Sets = []; Chain.Removes = [] }

    let encVD (enc : 'a -> Sx) (vd : Chain.VDelta<'a>) : Sx =
        L [ L (vd.VSets |> List.map (fun (k, items, whole) -> L [ S k; L (List.map enc items); aB whole ]))
            L (vd.VRemoves |> List.map S) ]

    let decVD (dec : Sx -> 'a) (x : Sx) : Chain.VDelta<'a> =
        match x with
        | L [ sets; rems ] ->
            { Chain.VSets =
                dL sets |> List.choose (fun e ->
                    match e with
                    | L [ k; items; whole ] -> Some (dS k, List.map dec (dL items), dB whole)
                    | _ -> None)
              Chain.VRemoves = dL rems |> List.map dS }
        | _ -> { Chain.VSets = []; Chain.VRemoves = [] }

    let encIfaces (ms : (string * int) list) : Sx = L (ms |> List.map (fun (n, a) -> L [ S n; aI a ]))
    let decIfaces (x : Sx) : (string * int) list =
        dL x |> List.choose (fun a -> match a with L [ n; ar ] -> Some (dS n, dI ar) | _ -> None)
    let encStrs (ss : string list) : Sx = L (List.map S ss)
    let decStrs (x : Sx) : string list = dL x |> List.map dS
    let encImplTys (ts : (Analysis.Types.Var list * Analysis.Types.Type) list) : Sx = L (List.map encVarsTy ts)
    let decImplTys (x : Sx) : (Analysis.Types.Var list * Analysis.Types.Type) list = dL x |> List.map decVarsTy
    let encCtors (cs : (int * Analysis.Types.Scheme) list) : Sx = L (cs |> List.map (fun (n, sc) -> L [ aI n; encScheme sc ]))
    let decCtors (x : Sx) : (int * Analysis.Types.Scheme) list =
        dL x |> List.choose (fun a -> match a with L [ n; sc ] -> Some (dI n, decScheme sc) | _ -> None)
    let encStr (s : string) : Sx = S s

    let encDelta (d : Chain.Delta) : Sx =
        L [ encTD encDefP d.DImports; encTD encScheme d.DSchemes; encTD encVarsTy d.DAliases
            encTD encFieldInfo d.DFields; encTD encIfaces d.DIfaces; encTD encVarsTy d.DBases
            encTD encStrs d.DImpls; encTD encImplTys d.DImplTys; encTD aB d.DStructTypes
            encTD encCtors d.DCtors; encTD encClassDef d.DClasses; encVD encInstanceDef d.DInstances
            encTD encStr d.DMemberOwner; encVD encStr d.DTypePaths; encTD encDefP d.DMembers ]

    let decDelta (x : Sx) : Chain.Delta option =
        match x with
        | L [ im; sc; al; fi; ifc; ba; impl; implt; st; ct; cl; ins; mo; tp; mem ] ->
            Some
                { Chain.DImports = decTD decDefP im; Chain.DSchemes = decTD decScheme sc
                  Chain.DAliases = decTD decVarsTy al; Chain.DFields = decTD decFieldInfo fi
                  Chain.DIfaces = decTD decIfaces ifc; Chain.DBases = decTD decVarsTy ba
                  Chain.DImpls = decTD decStrs impl; Chain.DImplTys = decTD decImplTys implt
                  Chain.DStructTypes = decTD dB st; Chain.DCtors = decTD decCtors ct
                  Chain.DClasses = decTD decClassDef cl; Chain.DInstances = decVD decInstanceDef ins
                  Chain.DMemberOwner = decTD dS mo; Chain.DTypePaths = decVD dS tp
                  Chain.DMembers = decTD decDefP mem }
        | _ -> None

    /// one entry as it is kept: everything but the tree and the names, which
    /// are re-derived from the text
    type Kept =
        { KPath : string
          KText : string
          KDelta : Chain.Delta
          KBind : Analysis.Resolve.BindResult
          KInfer : Analysis.Infer.InferResult
          KCe : (int * string) list }

    let encEntry (e : Chain.Entry) : Sx =
        L [ S e.EPath; S e.EText; encDelta e.EDelta; encBindResult e.EBind; encInferResult e.EInfer
            L (e.ECe |> List.map (fun (o, m) -> L [ aI o; S m ])) ]

    let encKept (e : Kept) : Sx =
        L [ S e.KPath; S e.KText; encDelta e.KDelta; encBindResult e.KBind; encInferResult e.KInfer
            L (e.KCe |> List.map (fun (o, m) -> L [ aI o; S m ])) ]

    let decKept (x : Sx) : Kept option =
        match x with
        | L [ p; t; d; b; i; ce ] ->
            match decDelta d with
            | Some delta ->
                Some { KPath = dS p; KText = dS t; KDelta = delta; KBind = decBindResult b
                       KInfer = decInferResult i
                       KCe = dL ce |> List.choose (fun a -> match a with L [ o; m ] -> Some (dI o, dS m) | _ -> None) }
            | None -> None
        | _ -> None

    let encode (key : string) (entries : Chain.Entry list) : string =
        encodeTagged tag (fun () -> [ L [ A "key"; S key ]; L [ A "entries"; L (List.map encEntry entries) ] ])

    let encodeKept (key : string) (entries : Kept list) : string =
        encodeTagged tag (fun () -> [ L [ A "key"; S key ]; L [ A "entries"; L (List.map encKept entries) ] ])

    /// the key, the entries, and the highest variable id the decode handed
    /// out — read inside the decode, while it still holds the serializer
    let decode (text : string) : (string * Kept list * int) option =
        decodeTagged tag text (fun xs ->
            let key = dS (field "key" xs)
            let entries = dL (field "entries" xs) |> List.choose decKept
            (key, entries, decodedMaxVarId ()))

type Workspace() =
    let db = Db()
    /// What a computation expression asked its builder for and did not get,
    /// per file. Collected during the REWRITE — the only pass that knows
    /// which control constructs a CE used — and merged into the file's
    /// diagnostics, because the rewrite's own tokens are synthetic and the
    /// missing-member check deliberately ignores those.
    let ceDiagsByPath = dictNew<string, Fpp.Prelude.Vec<int * string>> ()
    /// the incremental chain (see `Chain`) — kept only when `Incremental` is
    /// on: a one-shot build would pay a snapshot per file for nothing
    let mutable incremental = false
    let mutable chain : Chain.Entry list = []
    /// what every file's check depends on besides the files before it; any
    /// change here invalidates the whole chain
    let mutable chainKey : string list * (string * string) list * Parser.ApDef list * (string * string * string) list =
        ([], [], [], [])
    /// FPP_NO_CUTOFF=1 keeps the restart-from-the-change and drops the early
    /// cutoff — the comparison to make when a kept file is suspected stale
    let noCutoff = System.Environment.GetEnvironmentVariable "FPP_NO_CUTOFF" = "1"
    /// a selective recheck cut short (by `stopAfter` or by new input): where
    /// it stopped, and its state — the next check resumes there, or, when the
    /// same file is edited again, starts over from its pre-edit baseline
    let mutable pending : (int * Chain.Selective) option = None
    /// FPP_NO_SELECTIVE=1 re-checks every file after a signature change
    let noSelective = System.Environment.GetEnvironmentVariable "FPP_NO_SELECTIVE" = "1"
    /// later files the last check KEPT by name, for tests
    let mutable lastKept = 0
    /// bumped whenever the chain gains a re-checked or moved entry, so a
    /// host can tell a chain worth keeping from one it already kept
    let mutable chainVersion = 0
    /// the last check's restart file and cutoff file (-1: none), for tests
    let mutable lastRestart = 0
    let mutable lastCutoff = 0 - 1
    // the ORACLE's view by default — the LSP and the tests see #if WASM
    // code; the CLI overrides per build target
    let mutable defines : string list = [ "WASM" ]
    do db.SetInput "project" "" (box ([] : string list))
    do db.SetInput "libs" "" (box ([] : (string * string) list))
    // the prelude pseudo-file reads like any other: definition jumps and
    // line math land on it (hover already takes the cached-inference path)
    do db.SetInput "text" Builtin.path (box Builtin.source)
    let plugins = vecNew<Fpp.Core.Plugins.Plugin> ()
    let generators = vecNew<Fpp.Core.Plugins.Generator> ()
    /// plugins written in F++ ITSELF: name and sources, compiled and RUN at
    /// compile time
    let fppGenerators = vecNew<string * (string * string) list> ()
    /// external generator COMMANDS (`generator <cmd>` in the project):
    /// (display name, command line, working directory)
    let cmdGenerators = vecNew<string * string * string> ()
    /// generated path -> the generator that wrote it, for blaming diagnostics
    let generatedBy = dictNew<string, string> ()
    /// where each piece of the last emitted module came from
    /// record instance selections for the pick checker (set BEFORE the
    /// first check — the project check is memoized)
    let mutable logPicks = false
    /// the backend warnings of the last emit — a stub here means a
    /// function that will TRAP if reached; `fpp build --strict` fails on
    /// them instead of warning, since a clean check that hands over a
    /// trapping binary was this project's most repeated bug shape
    /// hand-written text, captured before any generator rewrites a file: the
    /// INPUT to generation must stay what the human wrote, or a second compile
    /// would feed a generator its own output
    let originalText = dictNew<string, string> ()
    let pluginErrors = vecNew<string> ()

    /// Register a compiler plugin (project config, never source annotations).
    member _.AddPlugin (p : Fpp.Core.Plugins.Plugin) : unit = vecAdd plugins p

    /// A generator emits SOURCE before analysis, so it can declare types,
    /// classes and instances — see the staging rule in Plugins.fs.
    member _.AddGenerator (g : Fpp.Core.Plugins.Generator) : unit = vecAdd generators g

    member _.AddCommandGenerator (name : string, cmd : string, workDir : string) : unit =
        vecAdd cmdGenerators (name, cmd, workDir)

    /// A generator written in F++ ITSELF. Its sources are compiled and RUN
    /// during this compilation; whatever it prints becomes a generated file.
    /// It reads the program it is generating for from `viewTypes`, which is
    /// handed to it as ordinary F++ data.
    member _.AddFppGenerator (name : string) (sources : (string * string) list) : unit =
        vecAdd fppGenerators (name, sources)
    member _.PluginErrors : string list = vecToList pluginErrors

    /// Run the per-file plugin pipeline, linting after each stage.
    member private _.RunPerFile (decls : Fpp.Core.Ir.Decl list) : Fpp.Core.Ir.Decl list =
        let mutable cur = decls
        for p in vecToList plugins do
            let out = p.PerFile cur
            match Fpp.Core.Lint.lint out with
            | [] -> cur <- out
            | errs ->
                for e in errs |> List.truncate 3 do
                    vecAdd pluginErrors ("plugin '" + p.Name + "' produced invalid core: " + e)
        cur

    member private _.RunWholeProgram (decls : Fpp.Core.Ir.Decl list) : Fpp.Core.Ir.Decl list =
        let mutable cur = decls
        for p in vecToList plugins do
            let out = p.WholeProgram cur
            match Fpp.Core.Lint.lint out with
            | [] -> cur <- out
            | errs ->
                for e in errs |> List.truncate 3 do
                    vecAdd pluginErrors ("plugin '" + p.Name + "' (whole-program) produced invalid core: " + e)
        cur

    /// Register a fat-IR library (.fppir contents) for linking.
    member this.AddLibrary (name : string) (text : string) : unit =
        let libs = unbox<(string * string) list> (db.GetInput "libs" "")
        db.SetInput "libs" "" (box (libs @ [ name, text ]))

    member private _.Libraries : (string * string) list =
        unbox<(string * string) list> (db.GetInput "libs" "")

    member _.Db = db

    /// Set the compile order explicitly (CLI: argument order).
    /// keep the per-file chain so an edit re-checks from the first changed
    /// file onward (the language server); a one-shot build leaves it off
    member _.SetIncremental (on : bool) : unit =
        incremental <- on
        if not on then chain <- []

    /// Drop every cached result: the incremental chain and every derived
    /// query (parses, checks, hovers). Inputs — file texts, the project —
    /// stay, so the next request recomputes from scratch. The escape hatch
    /// for "is this a stale cache?".
    /// (restart file, cutoff file) of the last project check; -1 = no cutoff
    member _.LastIncremental : int * int = (lastRestart, lastCutoff)
    /// how many later files the last check kept because they mention nothing
    /// the edit changed
    member _.LastKept : int = lastKept
    /// changes whenever the chain does (see `ExportChain`)
    member _.ChainVersion : int = chainVersion

    /// what the chain was computed under, as text: the compiler build (the
    /// host's `stamp`), the defines, each library by length and hash, the
    /// parse seeds. A kept chain is only taken back under the same key.
    member private this.ChainKeyText (stamp : string) : string =
        let libs = this.Libraries |> List.map (fun (n, t) -> n + "#" + string (strLen t) + "#" + string (strHash t))
        let aps =
            this.ApSeed () |> List.map (fun a ->
                a.ApCase + "," + a.ApFn + "," + string a.ApIndex + "," + string a.ApCount + ","
                + (if a.ApPartial then "p" else "t") + "," + string a.ApParams)
        let cops = this.CustomOpSeed () |> List.map (fun (a, b, c) -> a + "," + b + "," + c)
        String.concat "\n"
            [ stamp; String.concat ";" defines; String.concat ";" libs
              String.concat ";" aps; String.concat ";" cops ]

    /// The incremental chain as text, for the editor to keep between
    /// sessions: "" unless it covers every project file as it now reads.
    /// Verified the way the prelude snapshot is — decoded, re-encoded, and
    /// refused unless the two texts agree, since a codec gap would otherwise
    /// hand a later session silently different results.
    member this.ExportChain (stamp : string) : string =
        let files = this.ProjectFiles
        let current =
            incremental && List.length chain = List.length files && not (List.isEmpty files)
            && List.forall2 (fun (e : Chain.Entry) (f : string) -> e.EPath = f && e.EText = this.FileText f) chain files
        if not current then ""
        else
            let key = this.ChainKeyText stamp
            let text = ChainCodec.encode key chain
            match ChainCodec.decode text with
            | Some (k2, back, _) -> if ChainCodec.encodeKept k2 back = text then text else ""
            | None -> ""

    /// Take back a chain `ExportChain` wrote, under the same `stamp`: the
    /// next check then re-checks only what changed since. Answers how many
    /// files it took. A file whose tree a computation-expression rewrite
    /// produced ends it — that tree needs the file's inference to rebuild.
    member this.ImportChain (stamp : string) (text : string) : int =
        if not incremental then 0
        else
        match ChainCodec.decode text with
        | Some (key, kept, maxId) when key = this.ChainKeyText stamp ->
            // the decoded variables keep their ids: nothing new may reuse one
            Analysis.Types.reserveIds (maxId + 1)
            let out = vecNew<Chain.Entry> ()
            let mutable ok = true
            for e in kept do
                if ok then
                    let tree =
                        if List.contains e.KPath this.ProjectFiles && this.FileText e.KPath = e.KText then this.ParseRaw e.KPath
                        else Parser.parseSeeded (this.ApSeed ()) e.KText
                    if Desugar.hasComp (GNode tree.Root) then ok <- false
                    else
                        vecAdd out
                            { Chain.EPath = e.KPath; Chain.EText = e.KText; Chain.EDelta = e.KDelta
                              Chain.ETree = tree; Chain.EBind = e.KBind; Chain.EInfer = e.KInfer
                              Chain.ECe = e.KCe; Chain.ENames = Chain.namesOf tree }
            chain <- vecToList out
            chainKey <- (defines, this.Libraries, this.ApSeed (), this.CustomOpSeed ())
            pending <- None
            vecLen out
        | _ -> 0

    member _.ClearCaches () : unit =
        chain <- []
        pending <- None
        chainKey <- ([], [], [], [])
        dictClear ceDiagsByPath
        db.ClearDerived ()

    member _.SetProjectFiles (paths : string list) : unit =
        db.SetInput "project" "" (box paths)

    member _.ProjectFiles : string list =
        unbox<string list> (db.GetInput "project" "")

    /// Load a `*.fppproj`: its sources become the compile order, its
    /// libraries are linked. Files already open in the editor keep the text
    /// the editor has — an unsaved buffer is the truth, not the file on disk.
    /// Returns the project and any errors in the manifest itself.
    member this.LoadProject (projectPath : string) : Project.Project * (int * string) list =
        let r = Project.read projectPath
        // the manifest's `define` symbols join whatever the target already set
        for d in r.Loaded.Defines do
            if not (List.contains d this.Defines) then
                this.Defines <- this.Defines @ [ d ]
        let open_ = this.ProjectFiles |> Set.ofList
        for l in r.Loaded.Libs do
            match hostReadText l with
            | Some text -> this.AddLibrary l text
            | None -> ()
        db.SetInput "project" "" (box r.Loaded.Sources)
        for s in r.Loaded.Sources do
            if not (Set.contains s open_) then
                let text = match hostReadText s with Some t -> t | None -> ""
                let text2, _ = Fpp.Project.preprocess this.Defines text
                db.SetInput "text" s (box text2)
        let projDir =
            let i = r.Loaded.Path.LastIndexOf '/'
            if i > 0 then r.Loaded.Path.Substring (0, i) else "."
        r.Loaded.Generators
        |> List.iteri (fun i cmd ->
            let gname =
                let first = (cmd.Split ' ').[0]
                let j = first.LastIndexOf '/'
                (if j >= 0 then first.Substring (j + 1) else first) + (if i = 0 then "" else string i)
            this.AddCommandGenerator (gname, cmd, projDir))
        r.Loaded, r.Errors

    /// conditional-compilation symbols; the CLI sets WASM or NATIVE from
    /// the build target before feeding sources
    member _.Defines
        with get () : string list = defines
        and set (v : string list) = defines <- v

    member this.SetFileText (path : string) (text : string) : unit =
        // unknown files join the project in arrival order (LSP didOpen)
        let files = this.ProjectFiles
        if not (List.contains path files) then
            db.SetInput "project" "" (box (files @ [ path ]))
        // `#if` regions are resolved HERE, before the lexer: blanked to
        // spaces, so every byte offset survives untouched
        let text2, _ = Fpp.Project.preprocess this.Defines text
        db.SetInput "text" path (box text2)

    member _.FileText (path : string) : string =
        unbox<string> (db.GetInput "text" path)

    /// The parse EXACTLY as written — the tree the round-trip gate and the
    /// editor's view of the text are about.
    /// Every ACTIVE-PATTERN definition in the project (and in linked
    /// libraries, whose exports carry the `$ap$...` names): the parser's
    /// use-site rewrite is PARSE-time and its tables are per-file, so a
    /// cross-file use needs this seed. A memo, not an input — it reads the
    /// file texts, so editing a definer invalidates every parse through it.
    /// Every `[<CustomOperation("op")>] member T.Method` across the project,
    /// as (builder type, op name, method name) — a builder declared in one
    /// file and used in another needs this, exactly as active patterns do.
    /// Scanned from the parse trees (attribute + member are green nodes), so
    /// no inference and no cycle. A memo over the file texts.
    member private this.CustomOpSeed () : (string * string * string) list =
        // PER FILE, then concatenated: an edit rescans one tree, and an edit
        // that declares no custom operation leaves the seed EQUAL, so early
        // cutoff keeps every other file's parse
        db.MemoT "customopseed" "" (fun () ->
            this.ProjectFiles |> List.collect (fun pth -> this.CustomOpsIn pth))

    member private this.CustomOpsIn (pth : string) : (string * string * string) list =
        db.MemoT "customops" pth (fun () ->
            let out = vecNew<string * string * string> ()
            let rec scan (curType : string) (g : Green) : unit =
                match g with
                | GToken _ -> ()
                | GNode n when n.NodeKind = TypeDecl ->
                    let tn =
                        Green.tokens (GNode n)
                        |> List.filter (fun t -> t.Kind = Ident)
                        |> List.tryHead
                        |> Option.map (fun t -> t.Text)
                    let ty = match tn with Some t -> t | None -> curType
                    // a preceding AttributeList applies to the next MemberDecl
                    let mutable pending : string option = None
                    for c in n.Children do
                        match c with
                        | GNode a when a.NodeKind = AttributeList ->
                            let ats = Green.tokens (GNode a)
                            if ats |> List.exists (fun t -> t.Kind = Ident && t.Text = "CustomOperation") then
                                (match ats |> List.tryFind (fun t -> t.Kind = StringLit) with
                                 | Some st ->
                                     let raw = st.Text
                                     pending <-
                                         Some (if strLen raw >= 2 && charAt raw 0 = '"' && charAt raw (strLen raw - 1) = '"'
                                               then substr raw 1 (strLen raw - 2) else raw)
                                 | None -> ())
                        | GNode m when m.NodeKind = MemberDecl ->
                            (match pending with
                             | Some opn ->
                                 // the method name is the last ident BEFORE
                                 // the first `(` — `member x.Texture (s, t)`
                                 // has idents [x; Texture] there; the body's
                                 // idents (a `tryLast` over the whole member)
                                 // grabbed those instead
                                 let toksBeforeParen =
                                     let rec upto acc (ts : Token list) =
                                         match ts with
                                         | t :: _ when t.Kind = LParen -> List.rev acc
                                         | t :: rest -> upto (t :: acc) rest
                                         | [] -> List.rev acc
                                     upto [] (Green.tokens (GNode m))
                                 let mn = toksBeforeParen |> List.filter (fun t -> t.Kind = Ident) |> List.tryLast
                                 (match mn with Some t -> vecAdd out (ty, opn, t.Text) | None -> ())
                             | None -> ())
                            pending <- None
                            scan ty c
                        | GNode _ -> scan ty c
                        | GToken _ -> ()
                | GNode n -> for c in n.Children do scan curType c
            scan "" (GNode (this.ParseRaw pth).Root)
            vecToList out)

    member private this.ApSeed () : Parser.ApDef list =
        // PER FILE, like the custom-operation seed: relexing every file on
        // every keystroke was most of an edit's latency, and an edit that
        // defines no active pattern now leaves the seed equal
        db.MemoT "apseed" "" (fun () ->
            let fromFiles =
                this.ProjectFiles
                |> List.collect (fun p -> this.ActivePatternsIn p)
            fromFiles @ this.LibActivePatterns ())

    member private this.ActivePatternsIn (p : string) : Parser.ApDef list =
        db.MemoT "apdefs" p (fun () -> Parser.scanActivePatterns (this.FileText p))

    member private this.LibActivePatterns () : Parser.ApDef list =
        db.MemoT "apseedlibs" "" (fun () ->
            let fromLibs =
                this.Libraries
                |> List.collect (fun (_, text) ->
                    (Fpp.Core.Serialize.decodeLib text).LExports
                    |> List.collect (fun (full, d) ->
                        if d.Name.StartsWith "$ap$" then
                            let parts = (substr d.Name 4 (strLen d.Name - 4)).Split '$' |> List.ofArray
                            let partial = (match List.tryLast parts with Some "_" -> true | _ -> false)
                            let names = parts |> List.filter (fun c -> c <> "_")
                            ignore full
                            names |> List.mapi (fun ix c ->
                                { Parser.ApCase = c; Parser.ApFn = d.Name; Parser.ApIndex = ix
                                  Parser.ApCount = List.length names; Parser.ApPartial = partial
                                  // extra use-site parameters are not
                                  // recoverable from the export name alone;
                                  // 0 covers every matcher shape
                                  Parser.ApParams = 0 })
                        else []))
            if System.Environment.GetEnvironmentVariable "FPP_APSEED_DBG" = "1" then
                for r in fromLibs do
                    eprintfn "APSEED %s -> %s idx=%d n=%d partial=%b params=%d" r.ApCase r.ApFn r.ApIndex r.ApCount r.ApPartial r.ApParams
            fromLibs)

    member this.ParseRaw (path : string) : Parser.ParseResult =
        db.MemoT "parse" path (fun () ->
            let p = Parser.parseSeeded (this.ApSeed ()) (this.FileText path)
            // `lazy e` -> `Lazy (fun () -> e)`, here so EVERY consumer of a
            // parse sees the rewritten form (the raw parse stays lossless
            // for the round-trip tests, which call the parser directly)
            let p = if Desugar.hasLazy (GNode p.Root) then { p with Root = Desugar.desugarLazy p.Root } else p
            let p = if Desugar.hasMemberVal p.Root then { p with Root = Desugar.desugarMemberVal p.Root } else p
            // `[<Literal>] let N = 10` makes N a PATTERN constant
            if Desugar.hasLiteralDecl p.Root then { p with Root = Desugar.desugarLiteralPats p.Root } else p)

    /// The tree everything semantic runs on: computation expressions are
    /// rewritten into ordinary syntax first, so resolution, inference and
    /// lowering all see ONE shape and cannot disagree about it.
    /// The tree everything semantic runs on: computation expressions have
    /// been rewritten into ordinary syntax, so resolution, inference and
    /// lowering all see ONE shape and cannot disagree about it. Inside a
    /// project that rewrite is type-directed and ProjectCheck did it; a lone
    /// file has no builder types to go on and gets the conservative form.
    member this.ParseFile (path : string) : Parser.ParseResult =
        if List.contains path this.ProjectFiles then
            match dictTryFind (this.ResultsFor path).Trees path with
            | Some t -> t
            | None -> this.ParseStandalone path
        else this.ParseStandalone path

    member private this.ParseStandalone (path : string) : Parser.ParseResult =
        db.MemoT "desugar" path (fun () ->
            let p = this.ParseRaw path
            if Desugar.hasComp (GNode p.Root) then { p with Root = Desugar.desugar p.Root } else p)

    /// Whole-project resolution + inference in compile order. Exports and
    /// generalized schemes of earlier files flow into later ones.
    member this.ProjectCheck () : ProjectResults =
        db.MemoT "projectCheck" "" (fun () -> fst (this.RunCheck "" (fun () -> false)))

    /// The project checked THROUGH one file: everything a per-file answer —
    /// its tree, diagnostics, hovers, completions — can depend on, since a
    /// file never sees the files after it. In the editor this is what those
    /// answers read, so a hover right after a signature edit does not wait
    /// for the dependents.
    member this.CheckThrough (path : string) : ProjectResults =
        db.MemoT "checkThrough" path (fun () -> fst (this.RunCheck path (fun () -> false)))

    /// what a per-file query reads: the check through that file when the
    /// workspace is incremental (the editor), the whole project otherwise —
    /// a one-shot build checks once, and its emission must see ONE set of
    /// results
    member private this.ResultsFor (path : string) : ProjectResults =
        if incremental && List.contains path this.ProjectFiles then this.CheckThrough path
        else this.ProjectCheck ()

    /// The project check itself, RESUMABLE: it stops after the file
    /// `stopAfter` ("" = none) or before any file once `cancel ()` says so,
    /// and the incremental chain keeps whatever it got through — the next
    /// run restarts there. The flag says whether every file was checked.
    /// Outside the memo on purpose: the editor checks the file being typed
    /// in first and publishes it, then the rest, abandoned on new input.
    member private this.RunCheck (stopAfter : string) (cancel : unit -> bool) : ProjectResults * bool =
            // FPP_INC_TIMES=1: where an incremental check spends its time, per phase
            let timing = System.Environment.GetEnvironmentVariable "FPP_INC_TIMES" = "1"
            let tLast = vecNew<float> ()
            vecAdd tLast (if timing then monoMs () else 0.0)
            let phases = vecNew<string * float> ()
            let mark (label : string) : unit =
                if timing then
                    let now = monoMs ()
                    let spent = now - vecGet tLast 0
                    vecSet tLast 0 now
                    let mutable found = false
                    for i in 0 .. vecLen phases - 1 do
                        let l, t = vecGet phases i
                        if l = label then
                            vecSet phases i (l, t + spent)
                            found <- true
                    if not found then vecAdd phases (label, spent)
            // seed from the prelude cache: COPIES, since the project mutates
            let cached = BuiltinCache.force defines
            let imports = BuiltinCache.copyDict cached.Imports
            let schemes = BuiltinCache.copyDict cached.Schemes
            let aliases = BuiltinCache.copyDict cached.Aliases
            let fields = BuiltinCache.copyDict cached.Fields
            let ifaces = BuiltinCache.copyDict cached.Ifaces
            let bases = BuiltinCache.copyDict cached.Bases
            let impls = BuiltinCache.copyDict cached.Impls
            let implTys = BuiltinCache.copyDict cached.ImplTys
            let structTypes = BuiltinCache.copyDict cached.StructTypes
            let ctors = BuiltinCache.copyDict cached.Ctors
            // classes and instances are project-wide: the prelude declares
            // the numeric tower, every later file may extend it
            let classes = BuiltinCache.copyTables cached.Classes
            if logPicks then dictSet classes.LogPicks "on" true
            // members are looked up by "Type.Member" across the whole
            // project, not just the file that declares them
            let members = BuiltinCache.copyDict cached.Members
            let results = dictNew<string, Analysis.Resolve.BindResult * Analysis.Infer.InferResult> ()
            let binf = cached.Inferred
            // linked libraries: exports feed the resolver, schemes feed inference
            for _, text in this.Libraries do
                let lc = Fpp.Core.Serialize.decodeLib text
                let exps = lc.LExports
                let schs = lc.LSchemes
                let lds = lc.LDecls
                for full, d in exps do dictSet imports full d
                for k, sch in schs do dictSet schemes k sch
                // The TABLES a library declares. Without these a class or a
                // type MEMBER declared inside the library is invisible: its
                // instances live nowhere, so `$class:Real:Pi:float` resolves
                // to nothing and the backend stubs whatever mentions it.
                //
                // The project's own entries WIN — these are merged first and
                // only where the key is free, so a project may still declare
                // its own type of the same name, exactly as it could when the
                // library was referenced by source.
                for k, v in dictPairs lc.LFields do
                    if (dictTryFind fields k).IsNone then dictSet fields k v
                for k, v in dictPairs lc.LIfaces do
                    if (dictTryFind ifaces k).IsNone then dictSet ifaces k v
                for k, v in dictPairs lc.LBases do
                    if (dictTryFind bases k).IsNone then dictSet bases k v
                for k, v in dictPairs lc.LImpls do
                    if (dictTryFind impls k).IsNone then dictSet impls k v
                for k, v in dictPairs lc.LImplTys do
                    if (dictTryFind implTys k).IsNone then dictSet implTys k v
                for k, v in dictPairs lc.LStructTypes do
                    if (dictTryFind structTypes k).IsNone then dictSet structTypes k v
                for k, v in dictPairs lc.LCtors do
                    if (dictTryFind ctors k).IsNone then dictSet ctors k v
                for k, v in dictPairs lc.LAliases do
                    if (dictTryFind aliases k).IsNone then dictSet aliases k v
                for k, v in dictPairs lc.LClasses.Classes do
                    if (dictTryFind classes.Classes k).IsNone then dictSet classes.Classes k v
                for k, v in dictPairs lc.LClasses.MemberOwner do
                    if (dictTryFind classes.MemberOwner k).IsNone then dictSet classes.MemberOwner k v
                for k, v in dictPairs lc.LClasses.TypePaths do
                    if (dictTryFind classes.TypePaths k).IsNone then dictSet classes.TypePaths k v
                // instances REGISTER rather than overwrite: a class may be
                // extended by both the library and the project, and selection
                // ranks the whole candidate list
                for _, v in dictPairs lc.LClasses.Instances do
                    for i in vecToList v do Analysis.Classes.addInstance classes i
                // MEMBERS too, and before the per-file resolution below: a
                // library's `DMembers` never reached the project-wide
                // "Type.Member" index, so a STATIC member of a library type
                // did not resolve. `M44d.RotationZ 0.5` against fpp.base left
                // a bare reference to the type, and the backend stubbed the
                // enclosing function, which trapped if reached. Instance
                // members were unaffected — they are found through the
                // receiver — which is why only the statics showed it.
                for d in lds do
                    match d with
                    | Fpp.Core.Ir.DMembers (n, own) ->
                        for m, v in own do
                            dictSet members (n + "." + m)
                                { Analysis.Resolve.Name = m
                                  Analysis.Resolve.Kind = Analysis.Resolve.DefMember
                                  Analysis.Resolve.Path = v.Path
                                  Analysis.Resolve.Offset = v.Offset
                                  Analysis.Resolve.Length = strLen m
                                  Analysis.Resolve.Access = 0 }
                    | _ -> ()
            mark "setup"
            let trees = dictNew<string, Parser.ParseResult> ()
            let mutable tParse = 0
            let mutable tResolve = 0
            let mutable tInfer = 0
            let slowest = vecNew<string * int> ()
            // ---- the incremental restart point ------------------------------
            let files = this.ProjectFiles
            let key = (defines, this.Libraries, this.ApSeed (), this.CustomOpSeed ())
            let usable = if incremental && key = chainKey then chain else []
            // the leading files whose path and text are unchanged
            let rec common (es : Chain.Entry list) (ps : string list) (n : int) : int =
                match es, ps with
                | e :: es2, p :: ps2 when e.EPath = p && e.EText = this.FileText p -> common es2 ps2 (n + 1)
                | _ -> n
            let k0 = common usable files 0
            // replaying the first k deltas IS the tables before file k — with
            // every file unchanged, nothing is re-checked at all
            let k = k0
            // the file to stop after, by position; one BEFORE the restart point
            // is answered by the chain as it stands: replay through it, check
            // nothing, and leave the chain alone
            let mutable stopIdx = 0 - 1
            let mutable si = 0
            for f in files do
                (if f = stopAfter && stopIdx < 0 then stopIdx <- si)
                si <- si + 1
            let early = stopIdx >= 0 && stopIdx < k
            let reused = List.truncate (if early then stopIdx + 1 else k) usable
            // the live tables, as one record (no copy)
            let live =
                { Chain.SImports = imports; Chain.SSchemes = schemes; Chain.SAliases = aliases
                  Chain.SFields = fields; Chain.SIfaces = ifaces; Chain.SBases = bases
                  Chain.SImpls = impls; Chain.SImplTys = implTys; Chain.SStructTypes = structTypes
                  Chain.SCtors = ctors; Chain.SClasses = classes; Chain.SMembers = members }
            // a file kept as it was: its outputs, and its contribution replayed
            let keep (e : Chain.Entry) : unit =
                dictSet trees e.EPath e.ETree
                dictSet results e.EPath (e.EBind, e.EInfer)
                let v = vecNew<int * string> ()
                for d in e.ECe do vecAdd v d
                dictSet ceDiagsByPath e.EPath v
                Chain.applyAll live e.EDelta
            for e in reused do keep e
            mark "replay"
            (if k > 0 then Analysis.Classes.invalidateIndex ())
            let mutable cutAt = 0 - 1
            let fresh = vecNew<Chain.Entry> ()
            let mutable idx = k
            let mutable stopped = early
            let mutable nKept = 0
            // a cut-short SELECTIVE recheck: resumed when this check restarts
            // where it stopped, restarted from its baseline when the edited
            // file is what changed again — in both cases only while the later
            // files are still the texts it was computed against
            let pend = if early then None else pending
            (if not early then pending <- None)
            let tailOk (s : Chain.Selective) (from : int) : bool =
                let mutable ok = true
                let mutable j = 0
                for f in files do
                    (if j >= from then
                        match dictTryFind s.SOld j with
                        | Some e -> (if not (e.EPath = f && e.EText = this.FileText f) then ok <- false)
                        | None -> ok <- false)
                    j <- j + 1
                ok
            let sel = vecNew<Chain.Selective> ()
            let baseline =
                match pend with
                | Some (pFrom, s) ->
                    if pFrom = k && tailOk s k then
                        vecAdd sel s
                        None
                    elif s.SAIdx = k && tailOk s (k + 1) then Some s
                    else None
                | None -> None
            for path in List.skip k files do
              (if cutAt < 0 && not stopped && cancel () then stopped <- true)
              // SELECTIVE: a later file that mentions nothing the edit changed
              // is kept as it was, moved past the edit
              let kept =
                  if cutAt < 0 && not stopped && vecLen sel = 1 then
                      let s = vecGet sel 0
                      match dictTryFind s.SOld idx with
                      | Some old ->
                          if old.EPath = path && not (Chain.relevantAny s old.ENames) then
                              s.SR.RFail <- false
                              match Chain.moveEntry s.SMoves old with
                              | Some e ->
                                  keep e
                                  vecAdd fresh e
                                  true
                              | None -> false
                          else false
                      | None -> false
                  else false
              (if kept then
                  nKept <- nKept + 1
                  idx <- idx + 1
                  (if path = stopAfter then stopped <- true))
              if cutAt < 0 && not stopped && not kept then
                let snap = if incremental then Some (Chain.copySnap live) else None
                mark "snapshot"
                // a CE diagnostic belongs to THIS check of the file: left from
                // an earlier one it stuck after the error was fixed
                dictSet ceDiagsByPath path (vecNew<int * string> ())
                let raw = this.ParseRaw path
                mark "parse"
                // The PROBE. A computation expression's shape depends on what
                // its builder declares — `Run` and `Delay` are there only if
                // the builder has them — so the file is resolved and inferred
                // once BEFORE the rewrite, with every computation expression
                // left alone but its builder typed. Everything the probe
                // touches is a COPY: inference registers instances and
                // schemes as it goes, and doing that twice is not free of
                // consequence. Its diagnostics are dropped — they would be
                // about a body that is one pass away from not existing.
                let p =
                    if not (Desugar.hasComp (GNode raw.Root)) then raw
                    else
                        let b0 = Analysis.Resolve.resolve path imports raw.Root
                        let members0 = BuiltinCache.copyDict members
                        for k, d in b0.Members do dictSet members0 k d
                        // the probe's own copy of the field table: it is
                        // what the probe FILLS with this file's members, and
                        // the builder's `Yield` overloads are read back off
                        // it below (the outer table has not seen this file
                        // yet — the real inference pass comes after)
                        let fields0 = BuiltinCache.copyDict fields
                        let inf0 =
                            Analysis.Infer.infer path raw.Root b0
                                (BuiltinCache.copyDict schemes) (BuiltinCache.copyDict aliases)
                                fields0 (BuiltinCache.copyDict ifaces)
                                (BuiltinCache.copyDict bases) (BuiltinCache.copyDict impls)
                                (BuiltinCache.copyDict implTys)
                                (BuiltinCache.copyDict structTypes) (BuiltinCache.copyDict ctors)
                                (BuiltinCache.copyTables classes)
                        // custom operations, per builder type: op name -> method.
                        // seeded project-wide first (a builder from another
                        // file), then this file's own inference on top.
                        let customOps = dictNew<string, Dict<string, string>> ()
                        for (bt, opName, mName) in this.CustomOpSeed () @ inf0.CustomOps do
                            let d =
                                match dictTryFind customOps bt with
                                | Some d -> d
                                | None -> let d = dictNew<string, string> () in dictSet customOps bt d; d
                            dictSet d opName mName
                        let builders = dictNew<int, Desugar.CeBuilder> ()
                        for off, tyName in inf0.CompBuilders do
                            let has (m : string) = (dictTryFind members0 (tyName + "." + m)).IsSome
                            let copOf (opn : string) : string option =
                                match dictTryFind customOps tyName with
                                | Some d -> dictTryFind d opn
                                | None -> None
                            dictSet builders off
                                { Name = tyName
                                  At = off
                                  Has = has
                                  HasRun = has "Run"
                                  HasDelay = has "Delay"
                                  HasReturn = has "Return"
                                  YieldsUnit =
                                    // any Yield overload declaring a unit
                                    // parameter (the seed a custom-operation
                                    // builder writes as `Yield (u : unit)`)
                                    [ ""; "#2"; "#3"; "#4" ]
                                    |> List.exists (fun ord ->
                                        match dictTryFind fields0 (tyName + ".Yield" + ord) with
                                        | Some fi ->
                                            (match Analysis.Types.prune fi.FieldType with
                                             | Analysis.Types.TFun (d, _) ->
                                                 (match Analysis.Types.prune d with
                                                  | Analysis.Types.TCon ("unit", []) -> true
                                                  | _ -> false)
                                             | _ -> false)
                                        | None -> false)
                                  HasBindReturn = has "BindReturn"
                                  HasBind2 = has "Bind2"
                                  HasBind3 = has "Bind3"
                                  HasBind2Return = has "Bind2Return"
                                  HasBind3Return = has "Bind3Return"
                                  HasMergeSources = has "MergeSources"
                                  HasMergeSources3 = has "MergeSources3"
                                  CustomOp = copOf }
                        let lookup (off : int) =
                            match dictTryFind builders off with
                            | Some b -> b
                            | None -> Desugar.unknownBuilder "?"
                        let stmts = dictNew<int, bool> ()
                        for off in inf0.CompStatements do dictSet stmts off true
                        let isStatement (off : int) = (dictTryFind stmts off).IsSome
                        let vals = dictNew<int, bool> ()
                        for off in inf0.CompValues do dictSet vals off true
                        let isValue (off : int) = (dictTryFind vals off).IsSome
                        let rewritten, ceDiags = Desugar.desugarWithDiags lookup isStatement isValue raw.Root
                        (if not (List.isEmpty ceDiags) then
                            let v = vecNew<int * string> ()
                            for d in ceDiags do vecAdd v d
                            dictSet ceDiagsByPath path v)
                        { raw with Root = rewritten }
                dictSet trees path p
                mark "probe+desugar"
                let b = Analysis.Resolve.resolve path imports p.Root
                for full, d in b.Exports do dictSet imports full d
                // An extension on an ABBREVIATION belongs to what the
                // abbreviation names: `type List<'T> with` adds members to
                // ResizeArray, because that is what `List` IS. Resolution is
                // per file and cannot know that — the abbreviation is
                // usually in another one — so the key is aligned here, where
                // the project's aliases are known.
                for k, d in b.Members do
                    dictSet members k d
                    let dot = k.IndexOf "."
                    if dot > 0 then
                        let owner = k.Substring (0, dot)
                        match dictTryFind aliases owner with
                        | Some (_, body) ->
                            (match body with
                             | Analysis.Types.TCon (target, _) when target <> owner ->
                                 dictSet members (target + k.Substring dot) d
                             | _ -> ())
                        | None -> ()
                mark "resolve"
                let inf = Analysis.Infer.infer path p.Root b schemes aliases fields ifaces bases impls implTys structTypes ctors classes
                mark "infer"
                dictSet results path (b, inf)
                (match snap with
                 | Some sn ->
                     let ce =
                         match dictTryFind ceDiagsByPath path with
                         | Some v -> vecToList v
                         | None -> []
                     let delta = Chain.diffAll sn live
                     mark "diff"
                     vecAdd fresh
                         { Chain.EPath = path; Chain.EText = this.FileText path; Chain.EDelta = delta
                           Chain.ETree = p; Chain.EBind = b; Chain.EInfer = inf; Chain.ECe = ce
                           Chain.ENames = Chain.namesOf p }
                     // a file re-checked DURING a selective recheck: what it
                     // changed joins the set the files after it are tested on
                     (if vecLen sel = 1 then
                         let s = vecGet sel 0
                         match dictTryFind s.SOld idx with
                         | Some old ->
                             s.SR.RFail <- false
                             let olds = Chain.entryFps s.SR false old.EDelta
                             let news = Chain.entryFps (Chain.noReloc ()) false delta
                             let changed = Chain.changedKeys olds news
                             if List.exists Chain.isGlobalKey changed then vecClear sel
                             else
                                 for ck in changed do vecAdd s.SChanged ck
                                 Chain.addDefNames s s.SR old.EBind b
                         | None -> ())
                     // EARLY CUTOFF: this file was checked before, and what it
                     // contributes reads the same once its offsets are moved by
                     // the edit — so every later file would come out as it did.
                     // Keep them, moved past the edit, when nothing in them
                     // resists the move.
                     // ONLY at the first re-checked file: a later one reads the
                     // tables every earlier re-checked file wrote, so its own
                     // contribution coming out the same says nothing once an
                     // earlier one did not
                     (if idx = k && vecLen sel = 0 && (baseline.IsSome || idx < List.length usable) then
                         // the entry this file had BEFORE the edit, and the later
                         // files computed against it
                         let old, rest =
                             match baseline with
                             | Some bs ->
                                 let v = vecNew<Chain.Entry> ()
                                 let mutable j = idx + 1
                                 for _ in List.skip (idx + 1) files do
                                     (match dictTryFind bs.SOld j with
                                      | Some e -> vecAdd v e
                                      | None -> ())
                                     j <- j + 1
                                 bs.SOrigA, vecToList v
                             | None -> List.item idx usable, List.skip (idx + 1) usable
                         let restFiles = List.skip (idx + 1) files
                         let aligned =
                             List.length rest = List.length restFiles
                             && List.forall2 (fun (e : Chain.Entry) (q : string) -> e.EPath = q && e.EText = this.FileText q) rest restFiles
                         if old.EPath = path && aligned && not (List.isEmpty rest) && not noCutoff then
                             let r =
                                 match baseline with
                                 | Some bs when idx < List.length usable ->
                                     // the baseline's edit, then this keystroke
                                     Chain.compose bs.SR (Chain.relocOf path (List.item idx usable).EText (this.FileText path))
                                 | _ -> Chain.relocOf path old.EText (this.FileText path)
                             let before = Chain.fingerprint r old.EDelta
                             let after = Chain.fingerprint (Chain.noReloc ()) delta
                             mark "fingerprint"
                             (if System.Environment.GetEnvironmentVariable "FPP_INC_TIMES" = "1" && before <> after then
                                 let la = before.Split '\n'
                                 let lb = after.Split '\n'
                                 let mutable i = 0
                                 while i < la.Length && i < lb.Length && la.[i] = lb.[i] do i <- i + 1
                                 eprintfn "INC fingerprint differs (fail=%b) at line %d:\n  old: %s\n  new: %s" r.RFail i
                                     (if i < la.Length then la.[i] else "<end>") (if i < lb.Length then lb.[i] else "<end>"))
                             (if System.Environment.GetEnvironmentVariable "FPP_INC_TIMES" = "1" && r.RFail then
                                 eprintfn "INC no cutoff (fingerprint): %s" r.RWhy)
                             if not r.RFail && before = after then
                                 let m = Chain.movesOf r old.EDelta
                                 let moved = rest |> List.map (Chain.moveEntry m)
                                 mark "move"
                                 (if System.Environment.GetEnvironmentVariable "FPP_INC_TIMES" = "1" && r.RFail then
                                     eprintfn "INC no cutoff: %s" r.RWhy)
                                 if List.forall (fun (x : Chain.Entry option) -> x.IsSome) moved then
                                     for x in moved do
                                         match x with
                                         | Some e ->
                                             keep e
                                             vecAdd fresh e
                                         | None -> ()
                                     Analysis.Classes.invalidateIndex ()
                                     cutAt <- idx
                             // the SIGNATURE changed: what exactly did, entry by
                             // entry, decides which later files must be re-checked
                             elif not noSelective then
                                 r.RFail <- false
                                 let olds = Chain.entryFps r true old.EDelta
                                 let news = Chain.entryFps (Chain.noReloc ()) true delta
                                 let changed = Chain.changedKeys olds news
                                 mark "changed"
                                 (if timing then
                                     eprintfn "INC changed: %s" (String.concat ", " (List.truncate 12 changed)))
                                 if not (List.exists Chain.isGlobalKey changed) then
                                     let tail = dictNew<int, Chain.Entry> ()
                                     let mutable j = idx + 1
                                     for e in rest do
                                         dictSet tail j e
                                         j <- j + 1
                                     let s =
                                         { Chain.SR = r; Chain.SMoves = Chain.movesOf r old.EDelta
                                           Chain.SChanged = vecOfList changed
                                           Chain.SDefNames = dictNew<string, string> ()
                                           Chain.SAIdx = idx; Chain.SOrigA = old; Chain.SOld = tail }
                                     Chain.addDefNames s r old.EBind b
                                     vecAdd sel s)
                 | None -> ())
                idx <- idx + 1
                (if path = stopAfter then stopped <- true)
            (if incremental && not early then
                (if vecLen fresh > 0 then chainVersion <- chainVersion + 1)
                chain <- reused @ vecToList fresh
                chainKey <- key
                lastRestart <- k
                lastCutoff <- cutAt
                lastKept <- nKept
                pending <-
                    (if vecLen sel = 1 && cutAt < 0 && idx < List.length files then Some (idx, vecGet sel 0)
                     else None))
            mark "keep"
            if timing then
                eprintfn "INC restart at %d/%d, cutoff after %d, kept %d by name, stop '%s'" k (List.length files) cutAt nKept stopAfter
                eprintfn "INC phases: %s"
                    (String.concat ", " (vecToList phases |> List.map (fun (l, t) -> l + " " + string (int t))))
            // libraries declare their interfaces in their serialized core
            for _, text in this.Libraries do
                let ds = (Fpp.Core.Serialize.decodeLib text).LDecls
                for d in ds do
                    match d with
                    | Fpp.Core.Ir.DInterface (n, ms) -> dictSet ifaces n ms
                    | Fpp.Core.Ir.DClass (n, bse, _, cimpls) ->
                        (match bse with
                         | Some b -> dictSet bases n ([], Analysis.Types.TCon (b, []))
                         | None -> ())
                        dictSet impls n (cimpls |> List.map fst)
                    | _ -> ()
            let complete = files |> List.forall (fun f -> (dictTryFind results f).IsSome)
            ({ Files = results; Schemes = schemes; Interfaces = ifaces; Bases = bases
               Members = members; Fields = fields; Classes = classes; Trees = trees
               Aliases = aliases
               Impls = impls; ImplTys = implTys; StructTypes = structTypes; Ctors = ctors
               BuiltinInfer = binf },
             complete)

    /// The editor's FIRST answer after an edit: check the project only up to
    /// and including `path` and give its diagnostics. A file's results do not
    /// depend on the files after it, so this is exactly what the full check
    /// will say about it — and when the edit kept the file's signature, the
    /// early cutoff finishes the whole chain on the way.
    member this.EarlyDiagnostics (path : string) : DiagnosticInfo list =
        // the per-file queries already read the check THROUGH the file
        this.AllDiagnostics path

    /// Continue the incremental check through the rest of the project,
    /// stopping before any file once `cancel ()` is true. True when every
    /// file is checked, so the full results are one replay away.
    member this.CheckRest (cancel : unit -> bool) : bool =
        snd (this.RunCheck "" cancel)

    /// The LINKED (monomorphized, DCE'd) top-level names for the wasm-linear
    /// target. The stamping tests used to read clone names out of the emitted
    /// module's name section; the linear emitter names functions by hash, so
    /// they assert on the names the stamper actually produced instead.
    member this.LinkedNames () : string list =
        let linked, _ = this.LinkedCoreFor false true
        linked
        |> List.choose (fun d ->
            match d with
            | Fpp.Core.Ir.DLet (_, v, _, _) -> Some v.Name
            | _ -> None)

    /// Turn on selection recording — call before the first check.
    member this.RecordPicks () : unit = logPicks <- true
    /// The backend warnings of the last emit (each stub names its function
    /// and why it could not be compiled).
    member this.EmitWarnings : string list = Fpp.Backend.WasmLin.lastWarnings ()
    /// The recorded selections, one line each (see Classes.select).
    member this.InstancePicks : string list =
        vecToList (this.ProjectCheck ()).Classes.PickLog

    member this.TypeCheck (path : string) : Analysis.Infer.InferResult =
        // the prelude is a PSEUDO-file: its inference result is cached on
        // the project, never recomputed per path. Falling through to the
        // standalone path asked the query store for text nobody ever set,
        // and hover on any prelude-defined name killed the language server.
        if path = Builtin.path then (this.ResultsFor path).BuiltinInfer else
        match dictTryFind (this.ResultsFor path).Files path with
        | Some (_, i) -> i
        | None ->
            Analysis.Infer.infer path (this.ParseFile path).Root (this.Resolve path)
                (dictNew ()) (dictNew ()) (dictNew ()) (dictNew ()) (dictNew ()) (dictNew ()) (dictNew ()) (dictNew ()) (dictNew ())
                (Analysis.Classes.newTables ())

    /// WARNINGS (`Severity = 2`): accepted, probably not meant — an
    /// incomplete match. Kept apart from `Diagnostics`, which every build and
    /// test reads as "the errors".
    member this.Warnings (path : string) : DiagnosticInfo list =
        db.MemoT "warnings" path (fun () -> this.WarningsIn (this.ResultsFor path) path)

    /// a file's type-check result inside one project check's results
    member private this.TypeCheckIn (pr : ProjectResults) (path : string) : Analysis.Infer.InferResult =
        if path = Builtin.path then pr.BuiltinInfer else
        match dictTryFind pr.Files path with
        | Some (_, i) -> i
        | None -> this.TypeCheck path

    member private this.ResolveIn (pr : ProjectResults) (path : string) : Analysis.Resolve.BindResult =
        match dictTryFind pr.Files path with
        | Some (b, _) -> b
        | None -> this.Resolve path

    member private this.ParseIn (pr : ProjectResults) (path : string) : Parser.ParseResult =
        match dictTryFind pr.Trees path with
        | Some t -> t
        | None -> this.ParseFile path

    member private this.WarningsIn (pr : ProjectResults) (path : string) : DiagnosticInfo list =
            let t = this.TypeCheckIn pr path
            let starts = Lines.starts (this.FileText path)
            let tokLen = dictNew<int, int> ()
            for tk in Green.tokens (GNode (this.ParseRaw path).Root) do
                if strLen tk.Text > 0 then dictSet tokLen tk.Offset (strLen tk.Text)
            t.Warnings |> List.map (fun (off, msg) ->
                let line, col = Lines.toLineCol starts off
                let len = match dictTryFind tokLen off with Some n -> n | None -> 1
                let eline, ecol = Lines.toLineCol starts (off + len)
                { Path = path; Line = line; Col = col; EndLine = eline; EndCol = ecol
                  Message = msg; Severity = 2 })

    /// what an EDITOR shows: errors, then warnings
    member this.AllDiagnostics (path : string) : DiagnosticInfo list =
        this.Diagnostics path @ this.Warnings path

    member this.Diagnostics (path : string) : DiagnosticInfo list =
        db.MemoT "diagnostics" path (fun () -> this.DiagnosticsIn (this.ResultsFor path) path)

    member private this.DiagnosticsIn (pr : ProjectResults) (path : string) : DiagnosticInfo list =
            let r = this.ParseIn pr path
            let t = this.TypeCheckIn pr path
            let starts = Lines.starts (this.FileText path)
            // a diagnostic spans the TOKEN it is blamed on: one character was
            // a squiggle under `undefinedThing`'s first letter. Offsets on a
            // synthetic token (a desugared construct) keep the single
            // character — there is no source token to measure.
            let tokLen = dictNew<int, int> ()
            for tk in Green.tokens (GNode (this.ParseRaw path).Root) do
                if strLen tk.Text > 0 then dictSet tokLen tk.Offset (strLen tk.Text)
            let at (offset : int) (msg : string) =
                let line, col = Lines.toLineCol starts offset
                let len = match dictTryFind tokLen offset with Some n -> n | None -> 1
                let eline, ecol = Lines.toLineCol starts (offset + len)
                { Path = path; Line = line; Col = col
                  EndLine = eline; EndCol = ecol; Message = msg; Severity = 1 }
            (r.Diagnostics |> List.map (fun d -> at d.Offset d.Message))
            @ (t.Diagnostics |> List.map (fun (off, msg) -> at off msg))

            @ (match dictTryFind ceDiagsByPath path with
               | Some v -> vecToList v |> List.map (fun (off, msg) -> at off msg)
               | None -> [])
            // resolver misses with a known fix — a value some module
            // exports but this file never opened — CONFIRMED against
            // inference: only a use that really bottomed out at a fresh
            // variable errors, so a name a later stage owns (a builtin, a
            // class member) never false-positives
            @ (let fresh = Set.ofList t.FreshIdents
               (this.ResolveIn pr path).Missing
               |> List.filter (fun (off, _) -> Set.contains off fresh)
               |> List.map (fun (off, msg) -> at off msg))
            // access violations always surface: the use RESOLVED, the
            // definition just forbids it from here
            @ ((this.ResolveIn pr path).AccessErrors
               |> List.map (fun (off, msg) -> at off msg))
            // a name that exists NOWHERE — deleted from its module, or
            // never written — used to slip through to the backend as a
            // stub: Missing only knows names some unopened module still
            // exports. Inference tried every later owner (class members,
            // builtins) before bottoming out at fresh, so what is fresh
            // and not Missing is simply unbound. Guarded on the prelude:
            // the dogfooding gate infers sources with NOTHING resolved,
            // where every name would flood this.
            @ (if (dictTryFind pr.Classes.Classes "Num").IsNone then []
               else
                   // the FORMS the backend owns: no definition anywhere,
                   // typed at their application and emitted directly, so
                   // their head idents legitimately bottom out fresh
                   let builtinForms =
                       [ "print"; "printf"; "printfn"; "eprintf"; "eprintfn"; "sprintf"
                         "failwith"; "failwithf"; "raise"; "reraise"; "ignore"; "exit"
                         "box"; "unbox"; "assert"; "lock"; "nameof"; "sizeof"; "typeof"
                         "int"; "int64"; "uint32"; "uint64"; "int16"; "uint16"; "float"
                         "float32"; "float16"; "string"; "char"; "byte"; "sbyte"
                         "nativeint"; "fixed"; "stackalloc"; "hash"
                         "refEq"; "defaultArg"
                         // the .NET-shaped throw helpers: Lower gives them
                         // their message SHAPE and WasmLin emits them, so they
                         // have no definition to resolve to either. MUST stay
                         // in step with the same-purpose list in Resolve.fs
                         // ("unbound value") — this cross-check only reports a
                         // name that BOTH passes bottomed out on, so a name
                         // listed there and not here fails exactly here, which
                         // is how the merge found these three.
                         "invalidArg"; "invalidOp"; "nullArg"
                         "obj"; "not"; "id"; "fst"; "snd" ]
                   let missingOffs = (this.ResolveIn pr path).Missing |> List.map fst |> Set.ofList
                   let toks = Green.tokens (GNode r.Root)
                   let text = this.FileText path
                   // QUOTED code is data — its binders and uses live when
                   // the quote is spliced, not here
                   let quoteAcc = vecNew<int * int> ()
                   let rec walkQuotes (g : Green) =
                       match g with
                       | GNode n when n.NodeKind = QuoteExpr ->
                           let ts = Green.tokens g
                           (match ts with
                            | first :: _ ->
                                let last = List.last ts
                                vecAdd quoteAcc (first.Offset, last.Offset + strLen last.Text)
                            | [] -> ())
                       | GNode n -> for c in n.Children do walkQuotes c
                       | _ -> ()
                   walkQuotes (GNode r.Root)
                   let quoteSpans = vecToList quoteAcc
                   let quoted (off : int) =
                       quoteSpans |> List.exists (fun (s, e) -> off >= s && off < e)
                   // only a BARE lowercase use: the head of a dotted path
                   // (`System.Object.…`, `Module.f`) is qualification with
                   // its own better-aimed channels, and an unresolved
                   // UPPERCASE name is a host-seam type or constructor
                   // (`JsonObject()` in the LSP), which the .NET build owns
                   let bare (tk : Syntax.Token) =
                       let after = tk.Offset + strLen tk.Text
                       // an ident right before `=` is a NAMED-ARGUMENT
                       // label (`Get(recursive = true)`), which binds to a
                       // parameter at lowering, not to a value here
                       let mutable i = after
                       while i < strLen text && (text.[i] = ' ' || text.[i] = '\t') do i <- i + 1
                       (after >= strLen text || text.[after] <> '.')
                       && (i >= strLen text || text.[i] <> '=')
                       && tk.Text.Length > 0 && tk.Text.[0] >= 'a' && tk.Text.[0] <= 'z'
                   t.FreshIdents
                   |> List.filter (fun off -> not (Set.contains off missingOffs) && not (quoted off))
                   |> List.choose (fun off ->
                       toks
                       |> List.tryFind (fun tk ->
                           tk.Offset = off && tk.Kind = Syntax.Ident
                           && not (List.contains tk.Text builtinForms)
                           && bare tk)
                       |> Option.map (fun tk -> at off ("unbound name " + tk.Text))))
            // by (Line, Col), spelled out: `Ordered` has no instance at a
            // TUPLE type, so a tuple key cannot drive `sortBy` (see PLAN.md)
            |> List.sortWith (fun a b ->
                if a.Line <> b.Line then compare a.Line b.Line else compare a.Col b.Col)

    member this.Outline (path : string) : OutlineItem list =
        db.MemoT "outline" path (fun () ->
            let r = this.ParseFile path
            let starts = Lines.starts (this.FileText path)
            Outline.items starts r.Root.Children)

    /// Folding ranges from the PARSE alone, so they answer before any
    /// checking and survive a file that does not type.
    member this.FoldingRanges (path : string) : FoldRange list =
        let r = this.ParseFile path
        let text = this.FileText path
        let starts = Lines.starts text
        let _, _, code = Folding.walk starts (strLen text) (GNode r.Root) []
        Folding.tidy (Folding.comments starts text (Green.tokens (GNode r.Root)) code)

    member this.Resolve (path : string) : Analysis.Resolve.BindResult =
        match dictTryFind (this.ResultsFor path).Files path with
        | Some (b, _) -> b
        | None -> Analysis.Resolve.resolve path (dictNew ()) (this.ParseFile path).Root

    /// Lower the whole project (builtin first, then files in compile order)
    /// and emit a wasm module. Returns (wat, all errors incl. diagnostics).
    /// Emit with the optimizer OFF. The passes that run before it — stamping,
    /// scalarization — are gated by asserting their symbols appear in the
    /// output, and inlining legitimately removes the very functions those
    /// gates look for. Each pass is checked on its own output rather than
    /// through whatever survives the ones after it.
    /// Marks a file as generated: such files are compiled, but never shown to
    /// a generator (the staging rule) and never regenerated from.
    static member GeneratedPrefix = "(generated)/"

    /// Run the registered generators ONCE over the hand-written declarations
    /// and add their output as project files. Generated files land at the END
    /// of the compile order, so they see every user declaration, and each
    /// generator writes to a stable path, so running twice replaces rather
    /// than accumulates.
    /// External COMMAND generators (`generator <cmd>` in the project):
    /// the command runs once with the project's source paths appended, its
    /// STDOUT becomes a generated file after the last type-declaring source
    /// — the same contract an F++ generator has, over a process boundary.
    /// fpp.shader's reflection tool is the first customer: it linked
    /// Fpp.Compiler as a pre-build step because nothing could run it.
    member private this.RunCommandGenerators () : unit =
        if vecLen cmdGenerators > 0 then
            let srcs =
                this.ProjectFiles
                |> List.filter (fun p -> not (p.StartsWith Workspace.GeneratedPrefix))
            for gname, cmd, workDir in vecToList cmdGenerators do
                try
                    let parts = cmd.Split ' ' |> Array.filter (fun x -> x <> "")
                    let psi =
                        System.Diagnostics.ProcessStartInfo (
                            parts.[0],
                            String.concat " " (List.ofArray parts.[1..] @ (srcs |> List.map (fun p -> "\"" + p + "\""))))
                    psi.WorkingDirectory <- workDir
                    psi.RedirectStandardOutput <- true
                    psi.RedirectStandardError <- true
                    use proc = System.Diagnostics.Process.Start psi
                    let out = proc.StandardOutput.ReadToEnd ()
                    let err = proc.StandardError.ReadToEnd ()
                    if not (proc.WaitForExit 120000) then
                        proc.Kill ()
                        vecAdd pluginErrors ("generator '" + gname + "' did not finish within 120s")
                    elif proc.ExitCode <> 0 then
                        vecAdd pluginErrors
                            ("generator '" + gname + "' failed: "
                             + err.Substring (0, min 300 err.Length))
                    else
                        // Plain source remains the legacy protocol. The versioned
                        // response lets external generators use the same in-memory
                        // replacement semantics as native generators.
                        let prefix = "#!fpp-generator-v1\n"
                        let outputs =
                            if out.StartsWith prefix then
                                use document = System.Text.Json.JsonDocument.Parse(out.Substring prefix.Length)
                                document.RootElement.GetProperty("files").EnumerateArray()
                                |> Seq.map (fun item ->
                                    let name = item.GetProperty("path").GetString()
                                    let source = item.GetProperty("source").GetString()
                                    let mutable anchor = Unchecked.defaultof<System.Text.Json.JsonElement>
                                    let after = if item.TryGetProperty("after", &anchor) then Some(anchor.GetString()) else None
                                    name, source, after)
                                |> Seq.toList
                            else [gname + ".fpp", out, None]
                        let names = outputs |> List.map (fun (name,_,_) -> name)
                        if List.distinct names |> List.length <> names.Length then
                            failwith "duplicate paths in generator response"
                        // Validate the complete response before changing the workspace.
                        for name, _, after in outputs do
                            if System.String.IsNullOrWhiteSpace name then failwith "empty generator output path"
                            if System.IO.Path.IsPathRooted name && not(List.contains name srcs) then
                                failwith ("generator cannot replace a file outside the project: " + name)
                            match after with
                            | Some anchor when not(List.contains anchor this.ProjectFiles) ->
                                failwith ("generator anchor is not a project file: " + anchor)
                            | _ -> ()
                            let path = if List.contains name srcs then name else Workspace.GeneratedPrefix + name
                            match dictTryFind generatedBy path with
                            | Some other when other <> gname -> failwith ("generators '" + other + "' and '" + gname + "' both write " + path)
                            | _ -> ()
                        for name, source, after in outputs do
                            let files = this.ProjectFiles
                            let replacement = List.contains name srcs
                            let path = if replacement then name else Workspace.GeneratedPrefix + name
                            if replacement && not (dictTryFind originalText path).IsSome then
                                dictSet originalText path (this.FileText path)
                            dictSet generatedBy path gname
                            let source, _ = Fpp.Project.preprocess this.Defines source
                            db.SetInput "text" path (box source)
                            if not (List.contains path files) then
                                let anchor =
                                    match after with
                                    | Some wanted -> files |> List.findIndex ((=) wanted)
                                    | None ->
                                        let idxs =
                                            files
                                            |> List.mapi (fun i p -> i, p)
                                            |> List.filter (fun (_, p) ->
                                                not (p.StartsWith Workspace.GeneratedPrefix)
                                                && not (List.isEmpty (Fpp.Core.Plugins.typeDeclsOf p (this.ParseFile p).Root)))
                                            |> List.map fst
                                        if List.isEmpty idxs then 0 else List.max idxs
                                let before = files |> List.truncate (anchor + 1)
                                let after = files |> List.skip (min (List.length files) (anchor + 1))
                                db.SetInput "project" "" (box (before @ [ path ] @ after))
                with ex ->
                    vecAdd pluginErrors ("generator '" + gname + "' could not run: " + ex.Message)

    member private this.RunGenerators () : unit =
        // guarded at the CALL, like RunFppGenerators below: the member spawns
        // processes, so the self-hosted compiler stubs it WHOLE — an
        // unconditional call trapped stage-1 at the first build
        if vecLen generators > 0 || vecLen fppGenerators > 0 then
            for path in this.ProjectFiles do
                if not (path.StartsWith Workspace.GeneratedPrefix)
                   && not (dictTryFind originalText path).IsSome then
                    dictSet originalText path (this.FileText path)
            // parse the ORIGINAL text, never a rewritten file
            for path in this.ProjectFiles do
                match dictTryFind originalText path with
                | Some t when t <> this.FileText path -> db.SetInput "text" path (box t)
                | _ -> ()
            let types = vecNew<Fpp.Core.Plugins.GenTypeDecl> ()
            for path in this.ProjectFiles do
                if not (path.StartsWith Workspace.GeneratedPrefix) then
                    let pr = this.ParseFile path
                    for t in Fpp.Core.Plugins.typeDeclsOf path pr.Root do vecAdd types t
            let values = vecNew<Fpp.Core.Plugins.GenValueDecl> ()
            for path in this.ProjectFiles do
                if not (path.StartsWith Workspace.GeneratedPrefix) then
                    let pr = this.ParseFile path
                    for v in Fpp.Core.Plugins.valueDeclsOf path pr.Root do vecAdd values v
            let instances = vecNew<Fpp.Core.Plugins.GenInstanceDecl> ()
            for path in this.ProjectFiles do
                if not (path.StartsWith Workspace.GeneratedPrefix) then
                    let pr = this.ParseFile path
                    for i in Fpp.Core.Plugins.instanceDeclsOf path pr.Root do vecAdd instances i
            let sources =
                this.ProjectFiles
                |> List.filter (fun p -> not (p.StartsWith Workspace.GeneratedPrefix))
                |> List.map (fun p ->
                    p, (match dictTryFind originalText p with Some t -> t | None -> this.FileText p))
            let checkedFiles = this.ProjectCheck ()
            let genFiles =
                this.ProjectFiles
                |> List.filter (fun p -> not (p.StartsWith Workspace.GeneratedPrefix))
                |> List.map (fun p ->
                    let typeAt (off : int) : string option =
                        match dictTryFind checkedFiles.Schemes (p + ":" + string off) with
                        | Some sch -> Some (Analysis.Types.schemeString sch)
                        | None ->
                            match dictTryFind checkedFiles.Files p with
                            | Some (_, inf) ->
                                inf.DefTypes
                                |> List.tryPick (fun (o, _, ts) -> if o = off then Some ts else None)
                            | None -> None
                    let tree = (this.ParseFile p).Root
                    // one dictionary per file: a linear scan per node would be
                    // quadratic in the size of the file
                    let spanTypes = dictNew<int * int, string> ()
                    (match dictTryFind checkedFiles.Files p with
                     | Some (_, inf) -> for a, b, ts in inf.ExprTypes do dictSet spanTypes (a, b) ts
                     | None -> ())
                    let exprTypeAt (st : int) (en : int) : string option = dictTryFind spanTypes (st, en)
                    // the resolver's QUALIFIED target per use offset: module
                    // path + name, so a TName carries what a bare identifier
                    // actually resolved to (a cross-file value, a case)
                    let resolvedNames = dictNew<int, string> ()
                    (match dictTryFind checkedFiles.Files p with
                     | Some (b, _) ->
                         for r in b.Resolutions do
                             let d = r.Def
                             // Name, and the file it came from when that is
                             // another file — enough for a shader compiler to
                             // tell a cross-file/prelude target from a local
                             let full =
                                 if d.Path <> "" && d.Path <> p then d.Name + " @" + d.Path
                                 else d.Name
                             dictSet resolvedNames r.UseOffset full
                     | None -> ())
                    let resolvedAt (off : int) : string option = dictTryFind resolvedNames off
                    { FPath = p
                      FTree = tree
                      FTypeAt = typeAt
                      // the typed tree: syntax with every node's inferred type
                      FTast = Fpp.Core.Plugins.tastOf exprTypeAt resolvedAt tree } : Fpp.Core.Plugins.GenFile)
            let view : Fpp.Core.Plugins.ProgramView =
                { Types = vecToList types; Values = vecToList values
                  Instances = vecToList instances
                  Sources = sources; Files = genFiles }
            // A file sees only EARLIER files, so generated code goes directly
            // after the last file that declared a type: it can name every type
            // it derives from, and anything in a later file can name it. A
            // consumer therefore has to live in a later file than the types —
            // the same staging F# projects and Template Haskell splices have.
            let declaring =
                vecToList types |> List.map (fun t -> t.TFile) |> List.distinct
            // Generated code must land after what it reads and before what
            // reads IT. The default is after the last file declaring a TYPE;
            // with no types anywhere, after the FIRST file — putting it last
            // would hide it from every consumer.
            let defaultAnchor =
                let files = this.ProjectFiles
                let idxs =
                    files
                    |> List.mapi (fun i p -> i, p)
                    |> List.filter (fun (_, p) -> List.contains p declaring)
                    |> List.map fst
                if List.isEmpty idxs then 0 else List.max idxs
            let anchorFor (g : Fpp.Core.Plugins.Generator) =
                match g.GAfter with
                | Some want ->
                    (match this.ProjectFiles |> List.mapi (fun i p -> i, p) |> List.tryFind (fun (_, p) -> p = want) with
                     | Some (i, _) -> i
                     | None ->
                         vecAdd pluginErrors
                             ("generator '" + g.GName + "' asks to emit after " + want + ", which is not a file here")
                         defaultAnchor)
                | None -> defaultAnchor
            // F++-written plugins live in their own member: a function that
            // cannot be lowered is stubbed WHOLE, so keeping this out of
            // RunGenerators is what lets the self-hosted compiler run at all
            if vecLen fppGenerators > 0 then this.RunFppGenerators view defaultAnchor

            for g in vecToList generators do
                let anchorIndex = anchorFor g
                try
                    for name, output in g.Generate view do
                      match output with
                      | Fpp.Core.Plugins.Diagnostics ds ->
                        // a generator's own errors, against a file the user
                        // wrote: positioned like any other diagnostic
                        for off, msg in ds do
                            let text = match dictTryFind originalText name with
                                       | Some t -> t
                                       | None -> this.FileText name
                            let cut = if off < text.Length then off else text.Length
                            let upto = (text.Substring (0, cut)).Replace ("\r", "")
                            let ls = upto.Split '\n'
                            let line = ls.Length
                            let col = (if ls.Length > 0 then ls.[ls.Length - 1].Length else 0) + 1
                            vecAdd pluginErrors
                                (name + ":" + string line + ":" + string col + ": " + msg
                                 + " (" + g.GName + ")")
                      | _ ->
                        let src =
                            match output with
                            | Fpp.Core.Plugins.Source t -> t
                            | Fpp.Core.Plugins.Tree t -> Syntax.Green.toText (Syntax.GNode t)
                            | Fpp.Core.Plugins.Diagnostics _ -> ""
                            | Fpp.Core.Plugins.Edits es ->
                                // back to front, so earlier spans stay valid
                                let baseText =
                                    match dictTryFind originalText name with
                                    | Some t -> t
                                    | None -> this.FileText name
                                let ordered = es |> List.sortByDescending (fun (st, _, _) -> st)
                                let mutable acc = baseText
                                for st, en, rep in ordered do
                                    if st >= 0 && en <= acc.Length && st <= en then
                                        acc <- acc.Substring (0, st) + rep + acc.Substring en
                                acc
                        let files = this.ProjectFiles
                        if List.contains name files && not (name.StartsWith Workspace.GeneratedPrefix) then
                            // REWRITE: the generator returned a hand-written
                            // path, so it replaces that file wholesale
                            match dictTryFind generatedBy name with
                            | Some other when other <> g.GName ->
                                vecAdd pluginErrors
                                    ("generators '" + other + "' and '" + g.GName + "' both rewrite " + name)
                            | _ ->
                                dictSet generatedBy name g.GName
                                db.SetInput "text" name (box src)
                        else
                            let path = Workspace.GeneratedPrefix + name
                            dictSet generatedBy path g.GName
                            db.SetInput "text" path (box src)
                            if not (List.contains path files) then
                                let before = files |> List.truncate (anchorIndex + 1)
                                let after = files |> List.skip (min (List.length files) (anchorIndex + 1))
                                db.SetInput "project" "" (box (before @ [ path ] @ after))
                with e -> vecAdd pluginErrors ("generator " + g.GName + " failed: " + e.Message)

        // Run after native generators have restored/inspected the original
        // source, so their reset cannot erase external source replacements.
        if vecLen cmdGenerators > 0 then this.RunCommandGenerators ()

    /// The files the generators produced this run: path, generator, source.
    /// A generated file is compiled like any other, so it is worth being able
    /// to read the thing the errors are about.
    member this.GeneratedFiles : (string * string * string) list =
        this.ProjectFiles
        |> List.filter (fun p -> p.StartsWith Workspace.GeneratedPrefix)
        |> List.map (fun p ->
            p, (match dictTryFind generatedBy p with Some g -> g | None -> "?"), this.FileText p)

    /// Compile and RUN the plugins written in F++ itself. Kept separate
    /// because it spawns a process: unlowerable in the self-hosted build, and a
    /// stubbed function traps as a whole, so it must not sit on the common path.
    member private this.RunFppGenerators (view : Fpp.Core.Plugins.ProgramView) (anchorIndex : int) : unit =
        // ---- plugins written in F++, compiled and run right here -------
        if vecLen fppGenerators > 0 then
            let q (t : string) = "\"" + t.Replace("\\", "\\\\").Replace("\"", "\\\"") + "\""
            let typeRows =
                view.Types
                |> List.map (fun t ->
                    let members =
                        if t.TKind = "record" then
                            t.TFields |> List.map (fun f -> "(" + q f.FName + ", " + q f.FType + ")")
                        else
                            t.TCases
                            |> List.map (fun c ->
                                "(" + q c.CName + ", " + q (match c.CArgs with a :: _ -> a | [] -> "") + ")")
                    "      (" + q t.TName + ", " + q t.TKind + ", [ " + String.concat "; " members + " ])")
            let viewSrc =
                "// the program being compiled, as data for an F++ generator\n"
                + "let viewTypes : (string * string * (string * string) list) list =\n"
                + (if List.isEmpty typeRows then "    []\n"
                   else "    [\n" + String.concat "\n" typeRows + " ]\n")
            let userHome = System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile
            let wasmtime =
                match System.Environment.GetEnvironmentVariable "FPP_WASMTIME" with
                | null | "" -> userHome + "/.wasmtime/bin/wasmtime"
                | p -> p
            // a generator is a REACTOR-LINEAR module now: it imports fpprt, so
            // it runs under --preload. Same resolution order as the CLI's.
            let reactor =
                let candidates =
                    [ System.Environment.GetEnvironmentVariable "FPP_REACTOR"
                      System.IO.Path.Combine (System.AppContext.BaseDirectory, "fpprt_reactor_mmc.wasm")
                      userHome + "/projects/fpp-lowir/tests/tooling/gc/fpprt_reactor_mmc.wasm"
                      userHome + "/projects/fpp-lowir/runtime/build/wasm/fpprt_reactor_mmc.wasm" ]
                match candidates |> List.tryFind (fun c -> not (isNull c) && c <> "" && System.IO.File.Exists c) with
                | Some r -> r
                | None -> userHome + "/projects/fpp-lowir/tests/tooling/gc/fpprt_reactor_mmc.wasm"
            for gname, gsources in vecToList fppGenerators do
                let pw = Workspace()
                pw.SetFileText "(view)/view.fpp" viewSrc
                for path, text in gsources do pw.SetFileText path text
                let bytes, perrs = pw.EmitProgramWasmPreload ()
                if not (List.isEmpty perrs) then
                    for e in perrs |> List.truncate 3 do
                        vecAdd pluginErrors ("F++ generator '" + gname + "' does not compile: " + e)
                else
                    let tmp = System.IO.Path.GetTempFileName () + ".wasm"
                    System.IO.File.WriteAllBytes (tmp, bytes)
                    let psi =
                        System.Diagnostics.ProcessStartInfo (
                            wasmtime,
                            "run -W gc=y,exceptions=y --env FPPRT_HEAP_MB=256 --preload fpprt=" + reactor + " " + tmp)
                    psi.RedirectStandardOutput <- true
                    psi.RedirectStandardError <- true
                    use proc = System.Diagnostics.Process.Start psi
                    let out = proc.StandardOutput.ReadToEnd ()
                    let err = proc.StandardError.ReadToEnd ()
                    proc.WaitForExit ()
                    System.IO.File.Delete tmp
                    if proc.ExitCode <> 0 then
                        vecAdd pluginErrors
                            ("F++ generator '" + gname + "' failed at run time: "
                             + err.Substring (0, min 300 err.Length))
                    else
                        let path = Workspace.GeneratedPrefix + gname + ".fpp"
                        dictSet generatedBy path gname
                        db.SetInput "text" path (box out)
                        let files = this.ProjectFiles
                        if not (List.contains path files) then
                            let before = files |> List.truncate (anchorIndex + 1)
                            let after = files |> List.skip (min (List.length files) (anchorIndex + 1))
                            db.SetInput "project" "" (box (before @ [ path ] @ after))


    /// Everything both backends share: generators, check, lower, link,
    /// monomorphize, optimize, DCE. Returns the linked program and any
    /// errors; an erroring program returns an empty decl list.
    member private this.LinkedCore (optimize : bool) : Fpp.Core.Ir.Decl list * string list =
        this.LinkedCoreFor optimize false
    // `forLinear` = the wasm-linear/LowIR target, whose backend unboxes concrete
    // scalars — so monomorphization stamps a specialised clone per boxed-scalar
    // instantiation there, keeping value types out of a box in generics. The
    // wasm-GC and C paths keep the shared body (false).
    member private this.LinkedCoreFor (optimize : bool) (forLinear : bool) : Fpp.Core.Ir.Decl list * string list =
        this.RunGenerators ()
        let r = this.ProjectCheck ()
        let errs = vecNew<string> ()
        let allDecls = vecNew<Fpp.Core.Ir.Decl> ()
        // Nobody WROTE a generated file, so a bare position in one is useless:
        // name the generator and quote the line it produced.
        let blame (path : string) (line : int) (col : int) (msg : string) : string =
            let where =
                if line >= 0 then path + ":" + string (line + 1) + ":" + string (col + 1) + ": "
                else path + ": "
            match dictTryFind generatedBy path with
            | Some who ->
                let lines = (this.FileText path).Replace("\r", "").Split '\n'
                let src = if line >= 0 && line < lines.Length then lines.[line] else ""
                let caret =
                    if src = "" then ""
                    else "\n    " + String.replicate (max 0 col) " " + "^"
                "generator '" + who + "' produced code that does not compile\n  " + where + msg
                + (if src = "" then "" else "\n    " + src + caret)
            | None -> where + msg
        let lineColOf (path : string) (off : int) : int * int =
            let text = this.FileText path
            let cut = if off < text.Length then off else text.Length
            let upto = (text.Substring (0, cut)).Replace ("\r", "")
            let ls = upto.Split '\n'
            ls.Length - 1, (if ls.Length > 0 then ls.[ls.Length - 1].Length else 0)
        let blameAt (path : string) (off : int) (msg : string) : string =
            let line, col = lineColOf path off
            blame path line col msg

        let lowerOne (path : string) (root : Syntax.GreenNode) =
            match dictTryFind r.Files path with
            | Some (b, inf) ->
                let ok = dictNew<int, string> ()
                for off, k in inf.OpKinds do dictSet ok off k
                let ak = dictNew<int, string> ()
                for off, k in inf.ArrKinds do dictSet ak off k
                let ik = dictNew<int, string list> ()
                for off, i in inf.InstSites do dictSet ik off i
                let ms = dictNew<int, string> ()
                for off, o in inf.MemberSites do dictSet ms off o
                let fo = dictNew<int, string> ()
                for off, o in inf.FieldOwners do dictSet fo off o
                let cs = dictNew<int, int> ()
                for off, o in inf.CtorSites do dictSet cs off o
                let cu = dictNew<int, Analysis.Classes.InstMember> ()
                for off, m in inf.ClassUses do dictSet cu off m
                let cp = dictNew<int, string> ()
                for off, t in inf.ClassPending do dictSet cp off t
                let ot = dictNew<int, string> ()
                for off, t in inf.OpTypes do dictSet ot off t
                let ep = dictNew<int, (string * int * string * string list) list> ()
                for off, fns in inf.ExistPack do dictSet ep off fns
                let ecs = dictNew<string, int> ()
                for cn, nm in inf.ExistCases do dictSet ecs cn nm
                let em = dictNew<int, string> ()
                for off, cn in inf.ExistMatch do dictSet em off cn
                let du = dictNew<int, int * int> ()
                for off, pm in inf.DictUses do dictSet du off pm
                let low = Fpp.Core.Lower.lower path root b r.Schemes ok ak ik ms fo cs r.Members r.Fields r.Interfaces r.Bases cu cp ot r.Aliases inf.ArbDerive inf.OrdDerive inf.ShowDerive inf.ShowTypes inf.StrTypes ep ecs em du
                for d in this.RunPerFile low.Decls do vecAdd allDecls d
                for off, why in low.Notes do
                    vecAdd errs (blameAt path off ("not lowerable: " + why))
            | None -> ()
        for path in this.ProjectFiles do
            for d in this.Diagnostics path do
                vecAdd errs (blame path d.Line d.Col d.Message)
        // builtin decls (Option etc.) come first — from the process cache
        let cached = BuiltinCache.force defines
        let bp = cached.Parse
        let bb = cached.Bind
        // the prelude is source like any other file: its own bodies call the
        // class members it declares, so it needs its own tables
        let bi = r.BuiltinInfer
        let bok = dictNew<int, string> ()
        for k, v in bi.OpKinds do dictSet bok k v
        let bak = dictNew<int, string> ()
        for k, v in bi.ArrKinds do dictSet bak k v
        let bik = dictNew<int, string list> ()
        for k, v in bi.InstSites do dictSet bik k v
        let bms = dictNew<int, string> ()
        for k, v in bi.MemberSites do dictSet bms k v
        let bfo = dictNew<int, string> ()
        for k, v in bi.FieldOwners do dictSet bfo k v
        let bcs = dictNew<int, int> ()
        for k, v in bi.CtorSites do dictSet bcs k v
        let bcu = dictNew<int, Analysis.Classes.InstMember> ()
        for k, v in bi.ClassUses do dictSet bcu k v
        let bcp = dictNew<int, string> ()
        for k, v in bi.ClassPending do dictSet bcp k v
        let bot = dictNew<int, string> ()
        for k, v in bi.OpTypes do dictSet bot k v
        let bep = dictNew<int, (string * int * string * string list) list> ()
        for off, fns in bi.ExistPack do dictSet bep off fns
        let becs = dictNew<string, int> ()
        for cn, nm in bi.ExistCases do dictSet becs cn nm
        let bem = dictNew<int, string> ()
        for off, cn in bi.ExistMatch do dictSet bem off cn
        let bdu = dictNew<int, int * int> ()
        for off, pm in bi.DictUses do dictSet bdu off pm
        let blow =
            Fpp.Core.Lower.lower Builtin.path bp.Root bb r.Schemes bok bak bik bms bfo bcs
                r.Members r.Fields r.Interfaces r.Bases bcu bcp bot r.Aliases bi.ArbDerive bi.OrdDerive bi.ShowDerive bi.ShowTypes bi.StrTypes bep becs bem bdu
        for d in blow.Decls do vecAdd allDecls d
        // one function per primitive instance member, so `Add.(+)` denotes
        // something callable even where `a + b` is a machine instruction
        for d in Fpp.Core.Link.builtinInstanceWrappers r.Classes do vecAdd allDecls d
        for path in this.ProjectFiles do
            lowerOne path (this.ParseFile path).Root
        // linked library declarations join the program before emission
        let libDecls = vecNew<Fpp.Core.Ir.Decl> ()
        for _, text in this.Libraries do
            let ds = (Fpp.Core.Serialize.decodeLib text).LDecls
            for d in ds do vecAdd libDecls d
        for pe in this.PluginErrors do vecAdd errs pe
        if vecLen errs > 0 then [], vecToList errs
        else
            let program = this.RunWholeProgram (vecToList libDecls @ vecToList allDecls)
            // tier-1: stamp per struct instantiation, share one body for
            // reference instantiations, error on anything unclassifiable
            let structNames =
                program
                |> List.choose (fun d ->
                    match d with
                    | Fpp.Core.Ir.DRecord (n, _, _, true) -> Some n
                    | _ -> None)
            let isStruct (n : string) = List.contains n structNames
            // an instance member is the operator's implementation once
            // stamping has made the operand type concrete
            let instanceFns = Fpp.Core.Link.instanceFunctions r.Classes
            let mono0, monoErrs = Fpp.Core.Link.monomorphizeWith forLinear isStruct instanceFns program
            Fpp.Core.Link.keyCollisionCheck mono0
            // stamped clones have concrete instantiations, so record layouts
            // can only be settled once monomorphization has run
            let mono = Fpp.Core.Link.stampRecords mono0
            // optimization runs on the MONOMORPHIC ir: every call is
            // concrete here, and dead-code elimination afterwards collects
            // the definitions inlining made unreachable
            let opt = if optimize then Fpp.Core.Optimize.optimize mono else mono
            // FPP_NO_DCE=1 keeps every definition. A diagnostic knob: it is
            // how "the vtable row's function is missing" is told apart from
            // "the row's function was never created" — if a row fills with
            // DCE off, the elimination dropped something a vtable can reach.
            let linked =
                if System.Environment.GetEnvironmentVariable "FPP_NO_DCE" = "1" then opt
                else Fpp.Core.Link.deadCodeEliminate opt
            if not (List.isEmpty monoErrs) then [], monoErrs
            else linked, []

    /// The LowIR the wasm-linear backend lowers this program to — the input
    /// the C backend consumes (PLAN-CBACK.md). Runs a REACTOR emission with
    /// capture on and throws the bytes away: what is wanted is the lowered
    /// tree, and taking it from the gated path is what keeps one lowering.
    member this.CaptureProgramLowIR () : Fpp.Core.LowIR.LModule * string list =
        withLock WasmLinGate.gate (fun () ->
            Fpp.Backend.WasmLin.gc <- true
            Fpp.Backend.WasmLin.intStamped <- Fpp.Core.Link.intStampNarrow
            Fpp.Backend.WasmLin.gcExportMem <- true
            // lower at the NATIVE word. wasm32 pointers are 32-bit so the wasm
            // path always uses 4; C on a 64-bit host needs real 8-byte
            // pointers, which is the whole point of the word being a target
            // property. Same lowering code, different target — a parameter
            // cannot disagree with itself the way two lowerings did.
            Fpp.Backend.WasmLin.setTargetWord 8
            // the bump-pointer fast path is word-agnostic (hp and limit are
            // separate loads, the header one word), and the C side gives each
            // thread its own cache; a collector it does not match (semi)
            // publishes a pair that fails every limit test
            Fpp.Backend.WasmLin.inlineAlloc <- true
            Fpp.Backend.WasmLin.structGlobalLeaves <- false
            try
                Fpp.Backend.WasmLin.captureProgramLowIR (fun () ->
                    this.EmitProgramWasmLinearWith true)
            finally
                Fpp.Backend.WasmLin.setTargetWord 4
                Fpp.Backend.WasmLin.inlineAlloc <- true
                Fpp.Backend.WasmLin.structGlobalLeaves <- true)

    /// The program as ONE C translation unit against the fpprt runtime
    /// (runtime/): gcc for native, emcc for wasm-linear. PLAN-CBACK.md.
    /// The program as a wasm-LINEAR module emitted DIRECTLY — no C
    /// compiler, no emscripten. Slice 1 of the linear backend (see
    /// Backend/WasmLin.fs): the int/string/control-flow subset.
    member this.EmitProgramWasmLinear () : byte[] * string list =
        this.EmitProgramWasmLinearWith false

    /// LowIR wasm-linear in REACTOR mode (the `--gc` flavor: fpprt imports,
    /// Whippet heap). One method so the linear-fixpoint DRIVER and harness
    /// cannot disagree about the flag.
    member this.EmitProgramWasmReactor () : byte[] * string list =
        withLock WasmLinGate.gate (fun () ->
            Fpp.Backend.WasmLin.gc <- true
            Fpp.Backend.WasmLin.intStamped <- Fpp.Core.Link.intStampNarrow
            Fpp.Backend.WasmLin.gcExportMem <- false
            this.EmitProgramWasmLinearWith true)

    /// reactor mode for PRELOAD linking (wasmtime --preload fpprt=reactor):
    /// same module, but the imported memory is re-exported as "memory" so
    /// WASI binds — no wasm-merge in the path. The test harness's emitter.
    member this.EmitProgramWasmPreload () : byte[] * string list =
        withLock WasmLinGate.gate (fun () ->
            Fpp.Backend.WasmLin.gc <- true
            Fpp.Backend.WasmLin.intStamped <- Fpp.Core.Link.intStampNarrow
            Fpp.Backend.WasmLin.gcExportMem <- true
            this.EmitProgramWasmLinearWith true)

    /// `low = true` routes function bodies through the shared LowIR
    /// (Core/LowIR.fs) where the subset covers them, else the hand-lowering.
    member this.EmitProgramWasmLinearWith (low : bool) : byte[] * string list =
      // WasmLin keeps its emission state in module-level mutables (the gc
      // flags, the jslin/jsxl/env registries), so two concurrent emissions
      // interleave into garbage. Monitor is re-entrant, so the flag-setting
      // wrappers above can hold the same gate.
      withLock WasmLinGate.gate (fun () ->
        // the linear backend lowers UNOPTIMIZED core: the wasm-GC optimizer's
        // inlining shares and beta-reduces lambda nodes, which the reference-
        // keyed lambda lift is not built for. Slice work first, speed later.
        // bake the prelude text so a WasmLin-hosted COMPILER (the only thing that
        // references preludeSourceRaw) can load its own prelude; ordinary programs
        // never touch it, so the constant is not emitted for them.
        Fpp.Backend.WasmLin.preludeSrc <- Fpp.Prelude.preludeSource ()
        let linked0, errs = this.LinkedCoreFor false true
        // INLINING, for the by-value struct work. The note on `Optimize.optimize`
        // measured this pass as worthless and said why: on an all-anyref IR the
        // copied body boxed exactly as the call did, so nothing was enabled. A
        // struct now crosses a call in REGISTERS and returns through a
        // destination, so inlining a small struct accessor removes a real
        // memory round trip. Measured on box-extend: a non-inlined struct
        // return costs clang 166 ms in this same engine and costs us 152 — the
        // ABI is not the gap, the call is.
        // ON BY DEFAULT; FPP_INLINE=0 turns it off for a bisection.
        //
        // What it is worth, measured on the fpp.base benchmarks against .NET:
        // rot-transform 1.30x -> 0.90x, rot-compose 1.33x -> 1.00x,
        // transform-trafo 4.25x -> 1.86x, transform-m44 3.27x -> 2.15x,
        // ray-triangle 4.58x -> 4.24x. That is the pass the old note on
        // `Optimize.optimize` said would start paying "with the unboxing
        // work" — the by-value struct ABI is that work, and it does.
        //
        // It was opt-in while two things were open, and both are closed. The
        // first was a lost BOX: an inlined body dropped a box the call
        // boundary used to place, so a large uint32 reached a consumer as a
        // raw even word and was read as a heap pointer — `[ 3u; 1u; 2u;
        // 4000000000u ]` sorted faulted at 0xee6b2800, which is the value
        // itself. That was the inliner RENAMING binders; it keeps the
        // originals now (see `expand`) and the repro prints.
        //
        // The second was the SELF-HOST: stage-1 did not reproduce stage-0.
        // That one was not the inliner at all — `inlineMax` took its default
        // from `System.Int32.MaxValue`, which the self-hosted compiler does
        // not have and read as ZERO, so stage-1 capped itself at "inline no
        // sites" while stage-0 inlined 2277. Same source, same flags, a
        // smaller binary. It reads the flag with `intOr` now and the fixpoint
        // is byte-exact with the pass on.
        let linked =
            if System.Environment.GetEnvironmentVariable "FPP_INLINE" = "0" then linked0
            else
                // fuseTuples AFTER inlining: an inlined tupled call leaves
                // `let t = (a, b) in match t with (x, y) -> ...`, and fusing
                // it back into two lets is what keeps the arguments in
                // registers. Without it inlining is a large REGRESSION.
                Fpp.Core.Optimize.fuseTuples (Fpp.Core.Optimize.inlineCalls linked0)
        // LOOP-INVARIANT CODE MOTION, after inlining because an un-inlined
        // call hides the arithmetic that would move. ON by default;
        // FPP_LICM=0 turns it off for a bisection.
        //
        // Worth, on the fpp.base benchmarks: ray/triangle 98 -> 52 ms and
        // Trafo3d.TransformPos 39 -> 21 (both with repeat inlining, which is
        // what exposes the arithmetic to move). Moeller-Trumbore builds `e1`,
        // `e2`, `pv`, `det` and `inv` from the triangle and the ray direction
        // and none of them move, so all five were recomputed two million
        // times. clang's wasm holds 8 multiplies in that loop where the
        // source writes 15.
        let linked =
            if System.Environment.GetEnvironmentVariable "FPP_LICM" = "0" then linked
            else Fpp.Core.Optimize.hoistInvariants linked
        if System.Environment.GetEnvironmentVariable "FPP_CORE_DUMP" = "1" then
            for d in linked do
                match d with
                | Fpp.Core.Ir.DLet (_, v, _, e) when v.Path <> "(builtin)" ->
                    eprintfn "COREDECL %s:%d %s = %s" v.Path v.Offset v.Name (Fpp.Core.Ir.printExpr e)
                | Fpp.Core.Ir.DLet (_, v, _, e) ->
                    // builtin bodies are dumped only when asked by NAME, so a
                    // whole-prelude dump does not drown the interesting one
                    (match System.Environment.GetEnvironmentVariable "FPP_CORE_FN" with
                     | null | "" -> eprintfn "COREFN %s:%d %s" v.Path v.Offset v.Name
                     | want when v.Name.StartsWith want ->
                         eprintfn "COREFN %s = %s" v.Name (Fpp.Core.Ir.printExpr e)
                     | _ -> ())
                | Fpp.Core.Ir.DClass (n, b, own, impls) ->
                    // no %A: it lowers to showv, which the SELF-HOSTED linear
                    // backend stubs — and one gap stubs the WHOLE enclosing
                    // lambda (here the emit thunk itself)
                    eprintfn "CORECLASS %s base=%s own=[%s] impls=[%s]" n
                        (match b with Some x -> x | None -> "-")
                        (own |> List.map fst |> String.concat ",")
                        (impls |> List.map (fun (i, ms) -> i + ":" + (ms |> List.map fst |> String.concat "/")) |> String.concat ";")
                | _ -> ()
        if not (List.isEmpty errs) then [||], errs
        elif low then Fpp.Backend.WasmLin.emitLinearLow linked
        else Fpp.Backend.WasmLin.emitLinear linked)

    /// The C backend: the same LowIR the wasm backend lowers to, printed as
    /// C against fpprt. Stubs land in EmitWarnings exactly as for wasm.
    member this.EmitProgramC () : string * string list =
        let md, errs = this.CaptureProgramLowIR ()
        // JS INTEROP has no native meaning — there is no host page to call.
        // Said here, at compile time: left to the C compiler it surfaced as an
        // undeclared `fpp_UNMAPPED_$jsi_…`, naming nothing in the source.
        let jsUse = Fpp.Backend.CLow.usesJsInterop md
        if not (List.isEmpty errs) then "", errs
        elif jsUse then "", [ "JS interop ([<JsImport>] / jsCall / js values) is not available in a native build — target .wasm" ]
        else String.concat "\n" (Fpp.Backend.CLow.emitModule md), []

    /// Produce a fat-IR library from the current project files.
    member this.BuildLibrary () : string * string list =
        let r = this.ProjectCheck ()
        let errs = vecNew<string> ()
        let decls = vecNew<Fpp.Core.Ir.Decl> ()
        let exports = vecNew<string * Analysis.Resolve.Definition> ()
        for path in this.ProjectFiles do
            for d in this.Diagnostics path do
                vecAdd errs (path + ": " + d.Message)
            match dictTryFind r.Files path with
            | Some (b, inf) ->
                for e in b.Exports do vecAdd exports e
                let ok = dictNew<int, string> ()
                for off, k in inf.OpKinds do dictSet ok off k
                let ak = dictNew<int, string> ()
                for off, k in inf.ArrKinds do dictSet ak off k
                let ik = dictNew<int, string list> ()
                for off, i in inf.InstSites do dictSet ik off i
                let ms = dictNew<int, string> ()
                for off, o in inf.MemberSites do dictSet ms off o
                let fo = dictNew<int, string> ()
                for off, o in inf.FieldOwners do dictSet fo off o
                let cs = dictNew<int, int> ()
                for off, o in inf.CtorSites do dictSet cs off o
                let cu = dictNew<int, Analysis.Classes.InstMember> ()
                for off, m in inf.ClassUses do dictSet cu off m
                let cp = dictNew<int, string> ()
                for off, t in inf.ClassPending do dictSet cp off t
                let ot = dictNew<int, string> ()
                for off, t in inf.OpTypes do dictSet ot off t
                let ep = dictNew<int, (string * int * string * string list) list> ()
                for off, fns in inf.ExistPack do dictSet ep off fns
                let ecs = dictNew<string, int> ()
                for cn, nm in inf.ExistCases do dictSet ecs cn nm
                let em = dictNew<int, string> ()
                for off, cn in inf.ExistMatch do dictSet em off cn
                let du = dictNew<int, int * int> ()
                for off, pm in inf.DictUses do dictSet du off pm
                let low = Fpp.Core.Lower.lower path (this.ParseFile path).Root b r.Schemes ok ak ik ms fo cs r.Members r.Fields r.Interfaces r.Bases cu cp ot r.Aliases inf.ArbDerive inf.OrdDerive inf.ShowDerive inf.ShowTypes inf.StrTypes ep ecs em du
                for d in low.Decls do vecAdd decls d
            | None -> ()
        let schemes =
            dictPairs r.Schemes
            |> List.filter (fun (k, _) -> not (k.StartsWith "(builtin)"))
        for pe in this.PluginErrors do vecAdd errs pe
        // The library's OWN tables, and only those. `r` is project-wide, so
        // it holds the prelude's entries too — shipping those would have a
        // consumer overwrite its own prelude with re-numbered copies of the
        // same thing. The prelude cache is the exact key set to subtract.
        let cached = BuiltinCache.force defines
        let mine (pre : Fpp.Prelude.Dict<string, 'v>) (src : Fpp.Prelude.Dict<string, 'w>) : Fpp.Prelude.Dict<string, 'w> =
            let d = dictNew<string, 'w> ()
            for k, v in dictPairs src do
                if (dictTryFind pre k).IsNone then dictSet d k v
            d
        let libClasses = Analysis.Classes.newTables ()
        for k, v in dictPairs (mine cached.Classes.Classes r.Classes.Classes) do dictSet libClasses.Classes k v
        for k, v in dictPairs (mine cached.Classes.MemberOwner r.Classes.MemberOwner) do dictSet libClasses.MemberOwner k v
        for k, v in dictPairs (mine cached.Classes.TypePaths r.Classes.TypePaths) do dictSet libClasses.TypePaths k v
        // an instance is filtered by its OWN path, not by its class: a
        // library may add instances to a PRELUDE class, and those are
        // exactly the ones a consumer cannot rediscover
        for cls, v in dictPairs r.Classes.Instances do
            for i in vecToList v do
                if i.Path <> Builtin.path then
                    match dictTryFind libClasses.Instances cls with
                    | Some nv -> vecAdd nv i
                    | None ->
                        let nv = vecNew<Analysis.Classes.InstanceDef> ()
                        vecAdd nv i
                        dictSet libClasses.Instances cls nv
        if vecLen errs > 0 then "", vecToList errs
        else
            Fpp.Core.Serialize.encodeLib
                { LExports = vecToList exports
                  LSchemes = schemes
                  LDecls = vecToList decls
                  LFields = mine cached.Fields r.Fields
                  LClasses = libClasses
                  LIfaces = mine cached.Ifaces r.Interfaces
                  LBases = mine cached.Bases r.Bases
                  LImpls = mine cached.Impls r.Impls
                  LImplTys = mine cached.ImplTys r.ImplTys
                  LStructTypes = mine cached.StructTypes r.StructTypes
                  LCtors = mine cached.Ctors r.Ctors
                  LAliases = mine cached.Aliases r.Aliases }, []

    /// Lower a file to typed core (Stage 3). Runs on top of the project check.
    member this.LowerFile (path : string) : Core.Ir.LowerResult =
        let r = this.ProjectCheck ()
        match dictTryFind r.Files path with
        | Some (b, inf) ->
            let ok = dictNew<int, string> ()
            for off, k in inf.OpKinds do dictSet ok off k
            let ak = dictNew<int, string> ()
            for off, k in inf.ArrKinds do dictSet ak off k
            let ik = dictNew<int, string list> ()
            for off, i in inf.InstSites do dictSet ik off i
            let ms = dictNew<int, string> ()
            for off, o in inf.MemberSites do dictSet ms off o
            let fo = dictNew<int, string> ()
            for off, o in inf.FieldOwners do dictSet fo off o
            let cs = dictNew<int, int> ()
            for off, o in inf.CtorSites do dictSet cs off o
            let cu = dictNew<int, Analysis.Classes.InstMember> ()
            for off, m in inf.ClassUses do dictSet cu off m
            let cp = dictNew<int, string> ()
            for off, t in inf.ClassPending do dictSet cp off t
            let ot = dictNew<int, string> ()
            for off, t in inf.OpTypes do dictSet ot off t
            let ep = dictNew<int, (string * int * string * string list) list> ()
            for off, fns in inf.ExistPack do dictSet ep off fns
            let ecs = dictNew<string, int> ()
            for cn, nm in inf.ExistCases do dictSet ecs cn nm
            let em = dictNew<int, string> ()
            for off, cn in inf.ExistMatch do dictSet em off cn
            let du = dictNew<int, int * int> ()
            for off, pm in inf.DictUses do dictSet du off pm
            Core.Lower.lower path (this.ParseFile path).Root b r.Schemes ok ak ik ms fo cs r.Members r.Fields r.Interfaces r.Bases cu cp ot r.Aliases inf.ArbDerive inf.OrdDerive inf.ShowDerive inf.ShowTypes inf.StrTypes ep ecs em du
        | None -> { Decls = []; Notes = [] }

    /// Definition for the name whose use (or definition) covers the offset.
    member this.DefinitionAt (path : string) (offset : int) : Analysis.Resolve.Definition option =
        let r = this.Resolve path
        let atUse =
            r.Resolutions
            |> List.tryFind (fun u -> offset >= u.UseOffset && offset < u.UseOffset + u.UseLength)
            |> Option.map (fun u -> u.Def)
        match atUse with
        | Some d -> Some d
        | None ->
            r.Definitions
            |> List.tryFind (fun d -> offset >= d.Offset && offset < d.Offset + d.Length)

    /// Completion candidates: everything the project EXPORTS, plus this
    /// file's own definitions. Not scope-aware — a local from another
    /// binding can still appear — but every entry is real and carries its
    /// generalized type, which is the part that makes a list worth reading.
    /// Returns (label, kind, type, qualified name).
    member this.Completions (path : string) : (string * string * string * string) list =
        let r = this.ResultsFor path
        let seen = dictNew<string, bool> ()
        let out = vecNew<string * string * string * string> ()
        let typeOf (d : Analysis.Resolve.Definition) =
            match dictTryFind r.Schemes (d.Path + ":" + string d.Offset) with
            | Some sch -> Analysis.Types.schemeString sch
            | None -> ""
        let offer (label : string) (full : string) (d : Analysis.Resolve.Definition) =
            // a class member is exported twice, bare and as `Class.Member`;
            // one entry per DEFINITION, not per spelling
            let key = label + "/" + d.Path + ":" + string d.Offset
            if (dictTryFind seen key).IsNone then
                dictSet seen key true
                vecAdd out (label, Analysis.Resolve.kindLabel d.Kind, typeOf d, full)
        // the prelude first, so the numeric classes and their members are
        // offered in a project that has not opened anything
        let bb = (BuiltinCache.force defines).Bind
        for full, d in bb.Exports do offer d.Name full d
        for _, (b : Analysis.Resolve.BindResult, _) in dictPairs r.Files do
            for full, d in b.Exports do offer d.Name full d
        match dictTryFind r.Files path with
        | Some (b, _) -> for d in b.Definitions do offer d.Name d.Name d
        | None -> ()
        vecToList out

    /// Receiver-aware candidates for `expr.` completion: the fields and
    /// members of the receiver's TYPE, walked up its base chain — what a
    /// dot actually offers, where the flat export list cannot know the
    /// receiver. (label, rendered type).
    member this.MemberCompletions (path : string) (dotOffset : int) : (string * string) list =
        let r = this.ResultsFor path
        let inf = this.TypeCheck path
        let byExpr =
            inf.ExprTypes
            |> List.filter (fun (_, en, _) -> en = dotOffset)
            |> List.sortBy (fun (st, en, _) -> en - st)
            |> List.tryHead
            |> Option.map (fun (_, _, tys) -> tys)
        // a dangling `a.` mid-edit types its receiver through the
        // qualified route, which records no expression span — the token
        // ending at the dot still names a definition, and the
        // definition's rendered type is the same answer hover gives
        let byToken =
            match byExpr with
            | Some _ -> byExpr
            | None ->
                Green.tokens (GNode (this.ParseFile path).Root)
                |> List.tryFind (fun t ->
                    t.Kind = Syntax.Ident && t.Offset + strLen t.Text = dotOffset)
                |> Option.bind (fun t -> this.DefinitionAt path t.Offset)
                |> Option.bind (fun d ->
                    match dictTryFind r.Schemes (d.Path + ":" + string d.Offset) with
                    | Some sch -> Some (Analysis.Types.typeString sch.Body)
                    | None ->
                        (this.TypeCheck d.Path).DefTypes
                        |> List.tryFind (fun (off, _, _) -> off = d.Offset)
                        |> Option.map (fun (_, _, ts) -> ts))
        match byToken with
        | None -> []
        | Some tys ->
            let head =
                let i = tys.IndexOf "<"
                (if i > 0 then tys.Substring (0, i) else tys).Trim ()
            let out = vecNew<string * string> ()
            let seen = dictNew<string, bool> ()
            let mutable tn = head
            let mutable fuel = 8
            while tn <> "" && fuel > 0 do
                fuel <- fuel - 1
                for k, fi in dictPairs r.Fields do
                    if k.StartsWith (tn + ".") && not ((k.Substring (tn.Length + 1)).Contains ".") then
                        let m = k.Substring (tn.Length + 1)
                        if (dictTryFind seen m).IsNone && not (m.StartsWith "$")
                           && not (m.StartsWith "__") then
                            dictSet seen m true
                            vecAdd out (m, Analysis.Types.typeString fi.FieldType)
                tn <-
                    match dictTryFind r.Bases tn with
                    | Some (_, bt) ->
                        (match Analysis.Types.prune bt with
                         | Analysis.Types.TCon (bn, _) -> bn
                         | _ -> "")
                    | None -> ""
            vecToList out |> List.sortBy fst

    /// Every occurrence of the symbol at `offset`, project-wide: the
    /// definition's own name token plus each use that resolves to it,
    /// as (file, offset, length). Empty when the offset names nothing
    /// renameable — a prelude definition is not the user's to rename,
    /// and renaming what cannot be fully found would silently break code.
    /// Every occurrence a RENAME would edit: the definition and all uses,
    /// project-wide. A prelude definition is not renamable, so it answers
    /// nothing here (see `ReferencesAt`).
    member this.RenameAt (path : string) (offset : int) : (string * int * int) list =
        this.OccurrencesAt path offset false

    /// Find-references: as `RenameAt`, but a PRELUDE definition answers too —
    /// with its uses in the project (the definition itself is not a project
    /// file, so it is left out).
    member this.ReferencesAt (path : string) (offset : int) : (string * int * int) list =
        this.OccurrencesAt path offset true

    /// Semantic tokens for highlighting: (offset, length, kind, is-definition)
    /// for every identifier the resolver or inference bound, kind one of
    /// "namespace" "type" "enumMember" "function" "variable" "parameter"
    /// "property" "method". A definition wins over a use at the same token.
    member this.SemanticTokens (path : string) : (int * int * string * bool) list =
        let r = this.ResultsFor path
        match dictTryFind r.Files path with
        | None -> []
        | Some (b, inf) ->
            let isFunction (d : Analysis.Resolve.Definition) : bool =
                match dictTryFind r.Schemes (d.Path + ":" + string d.Offset) with
                | Some sch ->
                    (match Analysis.Types.prune sch.Body with
                     | Analysis.Types.TFun _ -> true
                     | _ -> false)
                | None -> false
            let kindOf (d : Analysis.Resolve.Definition) : string =
                match d.Kind with
                | Analysis.Resolve.DefModule -> "namespace"
                | Analysis.Resolve.DefType -> "type"
                | Analysis.Resolve.DefCase -> "enumMember"
                | Analysis.Resolve.DefField -> "property"
                | Analysis.Resolve.DefMember -> "method"
                | Analysis.Resolve.DefParam -> "parameter"
                | Analysis.Resolve.DefSelf -> "parameter"
                | Analysis.Resolve.DefLet -> if isFunction d then "function" else "variable"
            let out = dictNew<int, int * string * bool> ()
            for d in b.Definitions do
                if d.Path = path && d.Length > 0 then dictSet out d.Offset (d.Length, kindOf d, true)
            for u in b.Resolutions do
                if (dictTryFind out u.UseOffset).IsNone && u.UseLength > 0 then
                    dictSet out u.UseOffset (u.UseLength, kindOf u.Def, false)
            // a member reached through a DOT is bound by inference, not the
            // resolver: name it from the member table
            let identAt = dictNew<int, string> ()
            for tk in Green.tokens (GNode (this.ParseRaw path).Root) do
                if tk.Kind = Syntax.Ident then dictSet identAt tk.Offset tk.Text
            for off, tn in inf.MemberSites do
                if (dictTryFind out off).IsNone && not (tn.StartsWith "$") && not (tn.StartsWith "#") then
                    match dictTryFind identAt off with
                    | Some name ->
                        let kind =
                            match dictTryFind r.Fields (tn + "." + name) with
                            | Some fi ->
                                (match Analysis.Types.prune fi.FieldType with
                                 | Analysis.Types.TFun _ -> "method"
                                 | _ -> "property")
                            | None -> "method"
                        dictSet out off (strLen name, kind, false)
                    | None -> ()
            dictPairs out
            |> List.map (fun (o, (l, k, isDef)) -> (o, l, k, isDef))
            |> List.sortBy (fun (o, _, _, _) -> o)

    member private this.OccurrencesAt (path : string) (offset : int) (allowBuiltin : bool) : (string * int * int) list =
        let r = this.ProjectCheck ()
        // a member USE (`v.Dot`) never appears in Resolutions — inference
        // binds it through the receiver's type. Map the token to its member
        // definition the same way the compiler does: site -> owner -> member.
        let memberDefAt () : Analysis.Resolve.Definition option =
            match dictTryFind r.Files path with
            | Some (_, inf) ->
                let tok =
                    Green.tokens (GNode (this.ParseFile path).Root)
                    |> List.tryFind (fun t ->
                        t.Kind = Syntax.Ident && offset >= t.Offset && offset < t.Offset + strLen t.Text)
                // a record FIELD is not in the member table: its definition
                // is the DefField of that name inside the owner's declaration
                let fieldDefOf (owner : string) (name : string) : Analysis.Resolve.Definition option =
                    let bare = match owner.IndexOf "$" with i when i > 0 -> owner.Substring (0, i) | _ -> owner
                    dictPairs r.Files
                    |> List.tryPick (fun (_, (b, _)) ->
                        let types = b.Definitions |> List.filter (fun t -> t.Kind = Analysis.Resolve.DefType) |> List.sortBy (fun t -> t.Offset)
                        b.Definitions
                        |> List.tryFind (fun fd ->
                            fd.Kind = Analysis.Resolve.DefField && fd.Name = name
                            && (types |> List.filter (fun t -> t.Offset < fd.Offset) |> List.tryLast
                                |> Option.map (fun t -> t.Name = bare) |> Option.defaultValue false)))
                (match tok with
                 | Some t ->
                     match inf.MemberSites |> List.tryFind (fun (off, _) -> off = t.Offset) with
                     | Some (_, tn) ->
                         (match dictTryFind r.Members (tn + "." + t.Text) with
                          | Some md -> Some md
                          | None -> fieldDefOf tn t.Text)
                     | None ->
                         // a LABEL of a record literal or pattern: its type is
                         // the one inference recorded at the opening brace
                         let rec find (g : Green) : int option =
                             match g with
                             | GNode n when n.NodeKind = Syntax.RecordExpr || n.NodeKind = Syntax.RecordPat ->
                                 let isLabel =
                                     n.Children |> List.exists (fun c ->
                                         match c with
                                         | GNode f when f.NodeKind = Syntax.RecordExprField || f.NodeKind = Syntax.IdentPat ->
                                             f.Children
                                             |> List.takeWhile (fun x ->
                                                 match x with
                                                 | GToken k -> not (k.Kind = Syntax.Operator && k.Text = "=")
                                                 | _ -> false)
                                             |> List.exists (fun x -> match x with GToken k -> k.Offset = t.Offset | _ -> false)
                                         | _ -> false)
                                 if isLabel then
                                     Green.firstTokenWhere (fun _ -> true) g |> Option.map (fun b -> b.Offset)
                                 else n.Children |> List.tryPick find
                             | GNode n -> n.Children |> List.tryPick find
                             | GToken _ -> None
                         match find (GNode (this.ParseRaw path).Root) with
                         | Some brace ->
                             (match inf.FieldOwners |> List.tryFind (fun (off, _) -> off = brace) with
                              | Some (_, owner) -> fieldDefOf owner t.Text
                              | None -> None)
                         | None -> None
                 | None -> None)
            | None -> None
        let def =
            match this.DefinitionAt path offset with
            | Some d -> Some d
            | None -> memberDefAt ()
        match def with
        | Some d when allowBuiltin || d.Path <> Builtin.path ->
            let seen = dictNew<string, bool> ()
            let out = vecNew<string * int * int> ()
            let add (file : string) (off : int) (len : int) =
                let key = file + ":" + string off
                if (dictTryFind seen key).IsNone then
                    dictSet seen key true
                    vecAdd out (file, off, len)
            (if d.Path <> Builtin.path then add d.Path d.Offset d.Length)
            for file, (b, _) in dictPairs r.Files do
                for u in b.Resolutions do
                    if u.Def.Path = d.Path && u.Def.Offset = d.Offset then
                        add file u.UseOffset u.UseLength
            // a MEMBER or a record FIELD is also reached through a dot, a
            // record literal or a record pattern, which inference binds by
            // the owner TYPE. Rename the whole family: an abstract member,
            // its default, every override and every interface implementation
            // are one name — renaming one of them alone breaks the program
            let ownerOfKey (k : string) : string list =
                // "T.m", "T.m#2", or "T.I.m" for an interface implementation
                let segs = k.Split '.'
                if segs.Length >= 3 then [ segs.[0]; segs.[1] ]
                elif segs.Length = 2 then [ segs.[0] ]
                else []
            let memberOfKey (k : string) : string =
                let segs = k.Split '.'
                let last = segs.[segs.Length - 1]
                match last.IndexOf "#" with
                | i when i > 0 -> last.Substring (0, i)
                | _ -> last
            let isMember = d.Kind = Analysis.Resolve.DefMember
            let isField = d.Kind = Analysis.Resolve.DefField
            let owners0 =
                if isMember then
                    dictPairs r.Members
                    |> List.filter (fun (_, md) -> md.Path = d.Path && md.Offset = d.Offset)
                    |> List.collect (fun (k, _) -> ownerOfKey k)
                elif isField then
                    // a field sits inside its type's declaration: the nearest
                    // type defined before it in the same file owns it
                    match dictTryFind r.Files d.Path with
                    | Some (b, _) ->
                        b.Definitions
                        |> List.filter (fun t -> t.Kind = Analysis.Resolve.DefType && t.Offset < d.Offset)
                        |> List.sortBy (fun t -> t.Offset)
                        |> List.tryLast
                        |> Option.map (fun t -> [ t.Name ])
                        |> Option.defaultValue []
                    | None -> []
                else []
            if not (List.isEmpty owners0) then
                // the family: every type joined to the owner through a base,
                // an implemented interface, or an interface-qualified member
                let edges = dictNew<string, Vec<string>> ()
                let link (a : string) (b : string) =
                    for (x, y) in [ (a, b); (b, a) ] do
                        match dictTryFind edges x with
                        | Some v -> vecAdd v y
                        | None ->
                            let v = vecNew<string> ()
                            vecAdd v y
                            dictSet edges x v
                if isMember then
                    for t, (_, bt) in dictPairs r.Bases do
                        match Analysis.Types.prune bt with
                        | Analysis.Types.TCon (bn, _) -> link t bn
                        | _ -> ()
                    for t, ifs in dictPairs r.Impls do
                        for i in ifs do link t i
                    for k, _ in dictPairs r.Members do
                        match ownerOfKey k with
                        | [ t; i ] -> link t i
                        | _ -> ()
                let family = dictNew<string, bool> ()
                let queue = vecNew<string> ()
                for o in owners0 do
                    dictSet family o true
                    vecAdd queue o
                let mutable qi = 0
                while qi < vecLen queue do
                    let t = vecGet queue qi
                    qi <- qi + 1
                    match dictTryFind edges t with
                    | Some v ->
                        for n in vecToList v do
                            if (dictTryFind family n).IsNone then
                                dictSet family n true
                                vecAdd queue n
                    | None -> ()
                let inFamily (tn : string) =
                    let bare = match tn.IndexOf "$" with i when i > 0 -> tn.Substring (0, i) | _ -> tn
                    (dictTryFind family bare).IsSome
                // the member definitions of the family
                if isMember then
                    for k, md in dictPairs r.Members do
                        if memberOfKey k = d.Name && md.Path <> Builtin.path
                           && (ownerOfKey k |> List.exists (fun o -> (dictTryFind family o).IsSome)) then
                            add md.Path md.Offset (strLen d.Name)
                // the uses: a dot bound to a family type AT A TOKEN THAT IS
                // THE NAME (the owner alone matched every member of the type),
                // and the labels of record literals and patterns of the owner
                for file, (_, inf) in dictPairs r.Files do
                    if file <> Builtin.path then
                        let identAt = dictNew<int, string> ()
                        for tk in Green.tokens (GNode (this.ParseRaw file).Root) do
                            if tk.Kind = Syntax.Ident then dictSet identAt tk.Offset tk.Text
                        for off, tn in inf.MemberSites do
                            if inFamily tn && dictTryFind identAt off = Some d.Name then
                                add file off (strLen d.Name)
                        if isField then
                            let braces = dictNew<int, bool> ()
                            for off, tn in inf.FieldOwners do
                                if inFamily tn then dictSet braces off true
                            let rec walk (g : Green) =
                                match g with
                                | GNode n when n.NodeKind = Syntax.RecordExpr || n.NodeKind = Syntax.RecordPat ->
                                    let opens =
                                        match Green.firstTokenWhere (fun _ -> true) g with
                                        | Some t -> (dictTryFind braces t.Offset).IsSome
                                        | None -> false
                                    (if opens then
                                        for c in n.Children do
                                            match c with
                                            | GNode f when f.NodeKind = Syntax.RecordExprField || f.NodeKind = Syntax.IdentPat ->
                                                // the LAST identifier before `=`
                                                // (a label may be qualified)
                                                let labelToks =
                                                    f.Children
                                                    |> List.takeWhile (fun x ->
                                                        match x with
                                                        | GToken t -> not (t.Kind = Syntax.Operator && t.Text = "=")
                                                        | _ -> false)
                                                    |> List.choose (fun x ->
                                                        match x with
                                                        | GToken t when t.Kind = Syntax.Ident -> Some t
                                                        | _ -> None)
                                                (match List.tryLast labelToks with
                                                 | Some t when t.Text = d.Name -> add file t.Offset (strLen t.Text)
                                                 | _ -> ())
                                            | _ -> ())
                                    for c in n.Children do walk c
                                | GNode n -> for c in n.Children do walk c
                                | GToken _ -> ()
                            walk (GNode (this.ParseRaw file).Root)
            vecToList out |> List.sortBy (fun (f, o, _) -> (f, o))
        | _ -> []

    member this.HoverAt (path : string) (offset : int) : string option =
        match this.DefinitionAt path offset with
        | Some d ->
            let basis = Analysis.Resolve.kindLabel d.Kind + " `" + d.Name + "`"
            // the generalized scheme is the better answer where there is one:
            // it carries the class context, which is most of what a reader
            // needs from a signature in this language. It also works when the
            // definition lives in ANOTHER file, where this file's DefTypes
            // has nothing to say.
            let scheme =
                dictTryFind (this.ResultsFor path).Schemes (d.Path + ":" + string d.Offset)
            (match scheme with
             | Some sch -> Some (basis + " : " + Analysis.Types.schemeString sch)
             | None ->
                 match (this.TypeCheck d.Path).DefTypes |> List.tryFind (fun (off, _, _) -> off = d.Offset) with
                 | Some (_, _, ts) -> Some (basis + " : " + ts)
                 | None -> Some basis)
        | None ->
            // no resolved definition — a CLASS MEMBER spelled through the
            // class (`Num<float>.Zero`) binds in the class layer, which
            // the resolver never sees. The member's declared scheme is
            // still the right hover.
            let tok =
                Green.tokens (GNode (this.ParseFile path).Root)
                |> List.tryFind (fun t ->
                    t.Kind = Ident && offset >= t.Offset && offset < t.Offset + strLen t.Text)
            match tok with
            | Some t ->
                let cls = this.ResultsFor path
                (match dictTryFind cls.Classes.MemberOwner t.Text with
                 | Some owner ->
                     (match dictTryFind cls.Classes.Classes owner with
                      | Some cd ->
                          cd.Members
                          |> List.tryFind (fun (mn, _) -> mn = t.Text)
                          |> Option.map (fun (mn, sch) ->
                              "member `" + owner + "." + mn + "` : " + Analysis.Types.schemeString sch)
                      | None -> None)
                 | None -> None)
            | None -> None
