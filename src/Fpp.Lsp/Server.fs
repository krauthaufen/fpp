module Fpp.Lsp.Server

open System.Text.Json.Nodes
open Fpp

// Pure message dispatch: JsonNode in, JsonNodes out. No IO here — the stdio
// loop in Program.fs and the tests are both thin drivers over this.

let private jstr (s : string) : JsonNode = JsonValue.Create s
let private jint (i : int) : JsonNode = JsonValue.Create i
let private jbool (b : bool) : JsonNode = JsonValue.Create b

let private jobj (fields : (string * JsonNode) list) : JsonNode =
    let o = JsonObject()
    for k, v in fields do o.[k] <- v
    o

let private jarr (items : JsonNode list) : JsonNode =
    let a = JsonArray()
    for i in items do a.Add i
    a

/// Field access on a JSON object. Spelled as a call rather than a
/// string-keyed indexer: that is not an array index and must not lower
/// as one — the compiler's own sources stay inside the subset it supports.
let private fld (n : JsonNode) (key : string) : JsonNode = n.Item key

/// the semantic token types this server reports, in legend order
let private semanticKinds =
    [ "namespace"; "type"; "enumMember"; "function"; "variable"; "parameter"; "property"; "method" ]

/// The modules an "unbound value" diagnostic names as exporting the value:
/// "unbound value 'x' — module M exports it (so do A, B); open M or write M.x"
let private exportingModules (msg : string) : (string * string list) option =
    let head = "unbound value '"
    if not (msg.StartsWith head) then None
    else
        let q = msg.IndexOf ("'", head.Length)
        let m = msg.IndexOf " — module "
        let e = msg.IndexOf " exports it"
        if q < 0 || m < 0 || e < m then None
        else
            let name = msg.Substring (head.Length, q - head.Length)
            let first = msg.Substring (m + 10, e - m - 10)
            let more =
                let so = msg.IndexOf "(so do "
                if so < 0 then []
                else
                    let close = msg.IndexOf (")", so)
                    if close < 0 then []
                    else (msg.Substring (so + 7, close - so - 7)).Split ", " |> Array.toList
            Some (name, first :: more)

let private range (sl : int) (sc : int) (el : int) (ec : int) : JsonNode =
    jobj [ "start", jobj [ "line", jint sl; "character", jint sc ]
           "end", jobj [ "line", jint el; "character", jint ec ] ]

/// The workspace is keyed by filesystem path, the protocol by URI. Keeping
/// the workspace on paths is what lets a project manifest — which names
/// files on disk — and an editor buffer refer to the same thing.
module private Uri =

    let toPath (uri : string) : string =
        if uri.StartsWith "file://" then
            let unescaped = System.Uri.UnescapeDataString (uri.Substring 7)
            // file:///c:/... on Windows carries a leading slash
            if unescaped.Length > 2 && unescaped.StartsWith "/" && unescaped.Substring(2, 1) = ":" then
                unescaped.Substring 1
            else unescaped
        else uri

    let ofPath (path : string) : string =
        if path.StartsWith "file://" then path
        elif System.IO.Path.IsPathRooted path then System.Uri(path).AbsoluteUri
        // a path we never resolved to disk (the builtin prelude): pass it
        // back unchanged rather than inventing a location for it
        else path

let private symbolKind (detail : string) : int =
    match detail with
    | "module" -> 2
    | "type" -> 5
    | "let" -> 12
    | _ -> 13

/// Where the incremental chain is kept between editor sessions: the same
/// cache directory `fpp cache` manages, one file per set of loaded projects.
/// File IO lives HERE, in the host — the compiler library only ever sees
/// the chain as text.
module ChainStore =
    let private dir () : string =
        match System.Environment.GetEnvironmentVariable "FPP_CACHE_DIR" with
        | null | "" ->
            let bas =
                match System.Environment.GetEnvironmentVariable "XDG_CACHE_HOME" with
                | null | "" ->
                    System.IO.Path.Combine (
                        System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile, ".cache")
                | x -> x
            System.IO.Path.Combine (bas, "fpp")
        | d -> d

    /// the COMPILER build the chain was computed by: it holds inferred
    /// types, so any change to the compiler makes it worthless
    let stamp : string =
        try
            let asm = typeof<Workspace>.Assembly.Location
            let fi = System.IO.FileInfo asm
            asm + "|" + string fi.Length + "|" + string fi.LastWriteTimeUtc.Ticks
        with _ -> "unknown"

    let fileFor (projects : string list) : string =
        if System.Environment.GetEnvironmentVariable "FPP_NO_CHAIN_CACHE" = "1" then ""
        else
            let key = String.concat ";" (List.sort projects)
            let name =
                match projects with
                | [ p ] -> System.IO.Path.GetFileNameWithoutExtension p
                | _ -> "projects"
            System.IO.Path.Combine (dir (), "chain-" + name + "-" + string (uint32 (Fpp.Prelude.strHash key)) + ".sx")

    let read (file : string) : string option =
        try
            if file <> "" && System.IO.File.Exists file then Some (System.IO.File.ReadAllText file) else None
        with _ -> None

    /// written beside and MOVED into place: a reader never sees half a file
    let write (file : string) (text : string) : unit =
        try
            System.IO.Directory.CreateDirectory (System.IO.Path.GetDirectoryName file) |> ignore
            let tmp = file + ".tmp"
            System.IO.File.WriteAllText (tmp, text)
            System.IO.File.Move (tmp, file, true)
        with e -> eprintfn "fpp-lsp: could not keep the chain: %s" e.Message

    let delete (file : string) : unit =
        try
            if file <> "" && System.IO.File.Exists file then System.IO.File.Delete file
        with _ -> ()

    /// The PRELUDE snapshot, as the CLI keeps one (`prelude-*.sx`): a session
    /// otherwise infers the whole prelude before its first answer. Keyed by
    /// the compiler build; the snapshot carries its prelude's source hash
    /// and is refused on a mismatch (a define set it was not built for).
    let preludeFile : string =
        if System.Environment.GetEnvironmentVariable "FPP_NO_PRELUDE_CACHE" = "1" then ""
        else System.IO.Path.Combine (dir (), "prelude-lsp-" + string (uint32 (Fpp.Prelude.strHash stamp)) + ".sx")

    /// load the snapshot before anything infers, and ask for one to be built
    let beginPrelude () : unit =
        if preludeFile <> "" then
            Fpp.PreludeCache.wanted <- true
            match read preludeFile with
            | Some text -> Fpp.PreludeCache.input <- text
            | None -> ()

    /// store what a miss produced (once)
    let keepPrelude () : unit =
        if preludeFile <> "" && Fpp.PreludeCache.output <> "" then
            write preludeFile Fpp.PreludeCache.output
            Fpp.PreludeCache.output <- ""

type Server(ws : Workspace) =
    let mutable exitRequested = false
    /// project files already loaded, so a second file from the same project
    /// does not reload it
    let loadedProjects = System.Collections.Generic.HashSet<string>()
    /// documents the editor has open: an edit in one file can change another
    /// file's diagnostics, so every open one is republished after a change
    let openDocs = System.Collections.Generic.HashSet<string>()
    /// what was last sent per document, so an unchanged list is not resent
    let lastSent = System.Collections.Generic.Dictionary<string, string>()
    /// set by the stdio loop: edits only MARK diagnostics stale, and the loop
    /// publishes once the input has gone quiet (`FlushDiagnostics`). Off, an
    /// edit answers with its diagnostics at once (the tests' contract).
    let mutable deferDiagnostics = false
    let mutable dirty = false
    /// the document edited most recently: published FIRST, from a check
    /// that stops at it
    let mutable lastEdited = ""
    /// where the incremental chain is kept between sessions ("" = nowhere yet)
    let mutable chainFile = ""
    /// whether a kept chain exists for this project: when not, the first
    /// complete check writes one rather than waiting for shutdown
    let mutable chainSaved = false
    /// the workspace's chain version when it was last kept or taken back
    let mutable savedVersion = 0 - 1
    /// set by `shutdown`: the stdio loop keeps the chain AFTER answering
    let mutable saveAfterReply = false

    member _.ExitRequested = exitRequested
    member _.SetDeferDiagnostics (on : bool) = deferDiagnostics <- on
    /// is a diagnostics publication owed?
    member _.Dirty = dirty

    /// Make sure `path` is checked in its project's compile order. An editor
    /// opens a file, never a project, so the project has to be found from
    /// the file — otherwise a file's exports arrive in the order the user
    /// happened to click, which is not the order it is compiled in.
    member private _.EnsureProject (path : string) : unit =
        if not (path.EndsWith Project.extension) then
            let dir =
                let d = System.IO.Path.GetDirectoryName path
                if System.String.IsNullOrEmpty d then "." else d
            match Project.findFor dir with
            | Some proj when not (loadedProjects.Contains proj) ->
                loadedProjects.Add proj |> ignore
                ws.LoadProject proj |> ignore
                // the chain a previous session kept for these projects
                chainFile <- ChainStore.fileFor (Seq.toList loadedProjects)
                chainSaved <- false
                (match ChainStore.read chainFile with
                 | Some text ->
                     let n = ws.ImportChain ChainStore.stamp text
                     chainSaved <- n > 0
                     savedVersion <- ws.ChainVersion
                     eprintfn "fpp-lsp: kept chain: %d of %d files" n (List.length ws.ProjectFiles)
                 | None -> ())
            | _ -> ()

    /// Keep the chain for the next session. Costs seconds on a large
    /// project (encode, verify, write), so it runs at shutdown and once
    /// after the first complete check when nothing was kept yet.
    member _.SaveChain () : unit =
        if chainFile <> "" && ws.ChainVersion <> savedVersion then
            let text = ws.ExportChain ChainStore.stamp
            if text <> "" then
                ChainStore.write chainFile text
                chainSaved <- true
                savedVersion <- ws.ChainVersion

    /// the stdio loop asks after sending each batch of replies
    member _.TakeSaveRequest () : bool =
        let r = saveAfterReply
        saveAfterReply <- false
        r

    member private this.PublishDiagnostics (path : string) : JsonNode =
        this.PublishDiagnosticsList path (ws.AllDiagnostics path)

    member private _.PublishDiagnosticsList (path : string) (ds : DiagnosticInfo list) : JsonNode =
        let diags =
            ds
            |> List.map (fun d ->
                jobj [ "range", range d.Line d.Col d.EndLine d.EndCol
                       "severity", jint d.Severity
                       "source", jstr "fpp"
                       "message", jstr d.Message ])
        jobj [ "jsonrpc", jstr "2.0"
               "method", jstr "textDocument/publishDiagnostics"
               "params", jobj [ "uri", jstr (Uri.ofPath path); "diagnostics", jarr diags ] ]

    member private _.Symbols (uri : string) : JsonNode =
        let rec conv (it : OutlineItem) : JsonNode =
            jobj [ "name", jstr it.Name
                   "kind", jint (symbolKind it.Detail)
                   "range", range it.StartLine it.StartCol it.EndLine it.EndCol
                   "selectionRange", range it.StartLine it.StartCol it.StartLine it.StartCol
                   "children", jarr (List.map conv it.Children) ]
        jarr (ws.Outline uri |> List.map conv)

    /// The PRELUDE opened as a disk file must be served as the builtin it
    /// already is — treated as an ordinary project file it loads TWICE,
    /// and the second copy has bodiless primitive instances and a
    /// duplicate of every instance ("Ordered<int> and Ordered<int>").
    member private _.MapPath (p : string) : string =
        if p.EndsWith "/stdlib/prelude.fpp" || p.EndsWith "\\stdlib\\prelude.fpp" then
            Fpp.Builtin.path
        else p

    /// a publication for `p`, unless its list is the one already sent
    member private this.PublishIfChanged (p : string) (ds : DiagnosticInfo list) : JsonNode list =
        let key =
            ds |> List.map (fun d -> sprintf "%d:%d:%d:%d:%d:%s" d.Line d.Col d.EndLine d.EndCol d.Severity d.Message)
               |> String.concat "\n"
        match lastSent.TryGetValue p with
        | true, prev when prev = key -> []
        | _ ->
            lastSent.[p] <- key
            [ this.PublishDiagnosticsList p ds ]

    /// Diagnostics for every OPEN document whose list changed since it was
    /// last sent. Called by the stdio loop when the input goes quiet.
    member this.FlushDiagnostics () : JsonNode list =
        dirty <- false
        lastEdited <- ""
        [ for p in Seq.toList openDocs do
            yield! this.PublishIfChanged p (ws.AllDiagnostics p) ]

    /// The FIRST half of a flush: the document just edited, from a check
    /// that stops at it — what it says there is final, later files cannot
    /// change it. On a body edit the early cutoff completes the whole
    /// project on the way, so this is usually everything.
    member this.FlushEarly () : JsonNode list =
        let p = lastEdited
        lastEdited <- ""
        if p = "" || not (openDocs.Contains p) then []
        else this.PublishIfChanged p (ws.EarlyDiagnostics p)

    /// The SECOND half: the rest of the project, abandoned before any file
    /// once `cancel ()` says new input is waiting (the chain keeps what was
    /// done). Finished, it publishes every open document as a full flush.
    member this.FlushRest (cancel : unit -> bool) : JsonNode list =
        if ws.CheckRest cancel then
            let out = this.FlushDiagnostics ()
            (if not chainSaved then this.SaveChain ())
            ChainStore.keepPrelude ()
            out
        else []

    /// Handle one incoming message; returns the messages to send back.
    member this.Handle (msg : JsonNode) : JsonNode list =
        let method = match fld msg "method" with null -> "" | m -> m.GetValue<string>()
        let id = fld msg "id"
        let ps = fld msg "params"
        let respond (result : JsonNode) =
            [ jobj [ "jsonrpc", jstr "2.0"; "id", id.DeepClone(); "result", result ] ]
        match method with
        | "initialize" ->
            respond (jobj [
                "capabilities", jobj [
                    "textDocumentSync", jint 1   // full-document sync
                    "documentSymbolProvider", jbool true
                    "foldingRangeProvider", jbool true
                    "definitionProvider", jbool true
                    "hoverProvider", jbool true
                    "renameProvider", jobj [ "prepareProvider", jbool true ]
                    "completionProvider", jobj [ "triggerCharacters", jarr [ jstr "." ] ]
                    "executeCommandProvider", jobj [ "commands", jarr [ jstr "fpp.clearCaches" ] ]
                    "referencesProvider", jbool true
                    "codeActionProvider", jobj [ "codeActionKinds", jarr [ jstr "quickfix" ] ]
                    "semanticTokensProvider",
                        jobj [ "legend", jobj [ "tokenTypes", jarr (semanticKinds |> List.map jstr)
                                                "tokenModifiers", jarr [ jstr "declaration" ] ]
                               "full", jbool true ] ]
                "serverInfo", jobj [ "name", jstr "fpp-lsp"; "version", jstr "0.1" ] ])
        | "initialized" -> []
        | "textDocument/didOpen" ->
            let doc = fld ps "textDocument"
            let rawPath = Uri.toPath ((fld doc "uri").GetValue<string>())
            if this.MapPath rawPath = Fpp.Builtin.path then
                // the prelude: already loaded as the builtin — read-only
                // view, clean by construction
                [ jobj [ "jsonrpc", jstr "2.0"
                         "method", jstr "textDocument/publishDiagnostics"
                         "params", jobj [ "uri", jstr (Uri.ofPath rawPath); "diagnostics", jarr [] ] ] ]
            else
            let path = rawPath
            // the project first, so the file lands in its declared position
            // in the compile order rather than being appended
            this.EnsureProject path
            ws.SetFileText path ((fld doc "text").GetValue<string>())
            openDocs.Add path |> ignore
            if deferDiagnostics then
                dirty <- true
                lastEdited <- path
                []
            else [ this.PublishDiagnostics path ]
        | "textDocument/didChange" ->
            let rawPath = Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>())
            if this.MapPath rawPath = Fpp.Builtin.path then []
            else
            let path = rawPath
            let changes = (fld ps "contentChanges").AsArray()
            if changes.Count > 0 then
                ws.SetFileText path ((fld changes.[changes.Count - 1] "text").GetValue<string>())
            if deferDiagnostics then
                dirty <- true
                lastEdited <- path
                []
            else [ this.PublishDiagnostics path ]
        | "textDocument/didClose" ->
            // a closed document's markers are cleared, not left stale
            let path = Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>())
            openDocs.Remove path |> ignore
            lastSent.Remove path |> ignore
            [ this.PublishDiagnosticsList path [] ]
        | "textDocument/documentSymbol" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            respond (this.Symbols path)
        | "textDocument/foldingRange" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            this.EnsureProject path
            respond (jarr (ws.FoldingRanges path |> List.map (fun r ->
                if r.FoldKind = "" then jobj [ "startLine", jint r.FoldStart; "endLine", jint r.FoldEnd ]
                else jobj [ "startLine", jint r.FoldStart; "endLine", jint r.FoldEnd; "kind", jstr r.FoldKind ])))
        | "textDocument/definition" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            let line = (fld (fld ps "position") "line").GetValue<int>()
            let ch = (fld (fld ps "position") "character").GetValue<int>()
            let starts = Lines.starts (ws.FileText path)
            let offset = (if line < starts.Length then starts.[line] else 0) + ch
            match ws.DefinitionAt path offset with
            | Some d ->
                // the definition may live in another file of the project
                let defStarts = if d.Path = path then starts else Lines.starts (ws.FileText d.Path)
                let sl, sc = Lines.toLineCol defStarts d.Offset
                let el, ec = Lines.toLineCol defStarts (d.Offset + d.Length)
                // the PRELUDE is a pseudo-file: jump to the real
                // stdlib/prelude.fpp when a checkout is in reach (its text
                // IS the embedded resource, so every offset lines up)
                let target =
                    if d.Path = Fpp.Builtin.path then
                        let candidates =
                            [ System.IO.Path.Combine (System.AppContext.BaseDirectory, "..", "..", "..", "..", "..", "stdlib", "prelude.fpp")
                              System.IO.Path.Combine (System.AppContext.BaseDirectory, "..", "..", "stdlib", "prelude.fpp")
                              System.IO.Path.Combine (System.Environment.CurrentDirectory, "stdlib", "prelude.fpp") ]
                        match candidates |> List.tryFind System.IO.File.Exists with
                        | Some real -> System.IO.Path.GetFullPath real
                        | None -> d.Path
                    else d.Path
                respond (jobj [ "uri", jstr (Uri.ofPath target); "range", range sl sc el ec ])
            | None -> respond null
        | "textDocument/hover" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            let line = (fld (fld ps "position") "line").GetValue<int>()
            let ch = (fld (fld ps "position") "character").GetValue<int>()
            let starts = Lines.starts (ws.FileText path)
            let offset = (if line < starts.Length then starts.[line] else 0) + ch
            match ws.HoverAt path offset with
            | Some text ->
                // a fenced block, so the editor syntax-highlights the
                // signature instead of showing backticks
                let md = "```fpp\n" + text.Replace("`", "") + "\n```"
                respond (jobj [ "contents", jobj [ "kind", jstr "markdown"; "value", jstr md ] ])
            | None -> respond null
        | "textDocument/completion" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            this.EnsureProject path
            // after a DOT, offer the receiver's OWN members — the flat
            // export list cannot know the receiver, and `v.` deserves
            // X and Y, not a thousand globals
            let memberItems =
                let line = (fld (fld ps "position") "line").GetValue<int>()
                let ch = (fld (fld ps "position") "character").GetValue<int>()
                let text = ws.FileText path
                let starts = Lines.starts text
                let offset = (if line < starts.Length then starts.[line] else 0) + ch
                if offset > 0 && offset <= text.Length && text.[offset - 1] = '.' then
                    ws.MemberCompletions path (offset - 1)
                else []
            if not (List.isEmpty memberItems) then
                respond (jarr (memberItems |> List.map (fun (label, ty) ->
                    jobj [ "label", jstr label
                           "kind", jint 5
                           "detail", jstr ty ])))
            else
            let items =
                ws.Completions path
                |> List.map (fun (label, kind, ty, full) ->
                    jobj [ "label", jstr label
                           // LSP CompletionItemKind: 6 Variable, 7 Class,
                           // 22 Struct, 21 Constant, 9 Module, 2 Method
                           "kind", jint (match kind with
                                         | "type" -> 7
                                         | "module" -> 9
                                         | "union case" -> 21
                                         | "member" -> 2
                                         | _ -> 6)
                           "detail", jstr (if ty = "" then full else ty)
                           "documentation", jstr full ])
            respond (jarr items)
        | "textDocument/prepareRename" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            let line = (fld (fld ps "position") "line").GetValue<int>()
            let ch = (fld (fld ps "position") "character").GetValue<int>()
            let text = ws.FileText path
            let starts = Lines.starts text
            let offset = (if line < starts.Length then starts.[line] else 0) + ch
            // answering here is a PROMISE the rename will find every
            // occurrence, so it runs the same search rename does
            let occ =
                ws.RenameAt path offset
                |> List.tryFind (fun (f, o, l) -> f = path && offset >= o && offset < o + l)
            (match occ with
             | Some (_, o, l) ->
                 let sl, sc = Lines.toLineCol starts o
                 let el, ec = Lines.toLineCol starts (o + l)
                 respond (jobj [ "range", range sl sc el ec
                                 "placeholder", jstr (text.Substring (o, l)) ])
             | None -> respond null)
        | "textDocument/rename" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            let line = (fld (fld ps "position") "line").GetValue<int>()
            let ch = (fld (fld ps "position") "character").GetValue<int>()
            let starts = Lines.starts (ws.FileText path)
            let offset = (if line < starts.Length then starts.[line] else 0) + ch
            let newName = (fld ps "newName").GetValue<string>()
            let tick = "'".[0]
            let goodChar (c : char) =
                (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
                || (c >= '0' && c <= '9') || c = '_' || c = tick
            let mutable validIdent =
                newName.Length > 0
                && not (newName.[0] >= '0' && newName.[0] <= '9')
            for i in 0 .. newName.Length - 1 do
                if not (goodChar newName.[i]) then validIdent <- false
            let occs = if validIdent then ws.RenameAt path offset else []
            if List.isEmpty occs then respond null
            else
                let byFile = occs |> List.groupBy (fun (f, _, _) -> f)
                let changes = JsonObject()
                for f, os in byFile do
                    let fStarts = Lines.starts (ws.FileText f)
                    let edits =
                        os |> List.map (fun (_, o, l) ->
                            let sl, sc = Lines.toLineCol fStarts o
                            let el, ec = Lines.toLineCol fStarts (o + l)
                            jobj [ "range", range sl sc el ec; "newText", jstr newName ])
                    changes.[Uri.ofPath f] <- jarr edits
                respond (jobj [ "changes", changes ])
        | "textDocument/references" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            let line = (fld (fld ps "position") "line").GetValue<int>()
            let ch = (fld (fld ps "position") "character").GetValue<int>()
            let starts = Lines.starts (ws.FileText path)
            let offset = (if line < starts.Length then starts.[line] else 0) + ch
            let includeDecl =
                match fld ps "context" with
                | null -> true
                | c -> (match fld c "includeDeclaration" with null -> true | v -> v.GetValue<bool>())
            let occs = ws.ReferencesAt path offset
            let declAt =
                match ws.DefinitionAt path offset with
                | Some d -> Some (d.Path, d.Offset)
                | None -> None
            let locs =
                occs
                |> List.filter (fun (f, o, _) -> includeDecl || Some (f, o) <> declAt)
                |> List.map (fun (f, o, l) ->
                    let fStarts = Lines.starts (ws.FileText f)
                    let sl, sc = Lines.toLineCol fStarts o
                    let el, ec = Lines.toLineCol fStarts (o + l)
                    jobj [ "uri", jstr (Uri.ofPath f); "range", range sl sc el ec ])
            respond (jarr locs)
        | "textDocument/codeAction" ->
            // QUICK FIXES for what the compiler already knows how to fix: a
            // value some module exports but this file never opened
            let uri = (fld (fld ps "textDocument") "uri").GetValue<string>()
            let path = this.MapPath (Uri.toPath uri)
            let text = ws.FileText path
            let lines = text.Split '\n'
            // where an `open` goes: after the last top-level `open`, else
            // after the `module` header, else at the top
            let insertLine =
                let mutable lastOpen = -1
                let mutable header = -1
                for i in 0 .. lines.Length - 1 do
                    if lines.[i].StartsWith "open " then lastOpen <- i
                    elif header < 0 && lines.[i].StartsWith "module " then header <- i
                if lastOpen >= 0 then lastOpen + 1 elif header >= 0 then header + 1 else 0
            let diags =
                match fld ps "context" with
                | null -> []
                | c -> (match fld c "diagnostics" with null -> [] | d -> d.AsArray() |> Seq.toList)
            let actions =
                [ for d in diags do
                    let msg = (fld d "message").GetValue<string>()
                    match exportingModules msg with
                    | Some (name, mods) ->
                        for m in mods do
                            let insert =
                                jobj [ "range", range insertLine 0 insertLine 0; "newText", jstr ("open " + m + "\n") ]
                            let openEdit = JsonObject()
                            openEdit.[uri] <- jarr [ insert ]
                            yield jobj [ "title", jstr ("open " + m)
                                         "kind", jstr "quickfix"
                                         "diagnostics", jarr [ d.DeepClone() ]
                                         "edit", jobj [ "changes", openEdit ] ]
                            let qualify = jobj [ "range", (fld d "range").DeepClone(); "newText", jstr (m + "." + name) ]
                            let qualEdit = JsonObject()
                            qualEdit.[uri] <- jarr [ qualify ]
                            yield jobj [ "title", jstr ("write " + m + "." + name)
                                         "kind", jstr "quickfix"
                                         "diagnostics", jarr [ d.DeepClone() ]
                                         "edit", jobj [ "changes", qualEdit ] ]
                    | None -> () ]
            respond (jarr actions)
        | "textDocument/semanticTokens/full" ->
            let path = this.MapPath (Uri.toPath ((fld (fld ps "textDocument") "uri").GetValue<string>()))
            let starts = Lines.starts (ws.FileText path)
            // the protocol's encoding: per token (deltaLine, deltaStart,
            // length, type index, modifier bits), positions relative to the
            // previous token
            let data = JsonArray()
            let mutable prevLine = 0
            let mutable prevCol = 0
            for o, l, k, isDef in ws.SemanticTokens path do
                let line, col = Lines.toLineCol starts o
                let dl = line - prevLine
                let dc = if dl = 0 then col - prevCol else col
                let kind = match List.tryFindIndex (fun x -> x = k) semanticKinds with Some i -> i | None -> 4
                data.Add (jint dl)
                data.Add (jint dc)
                data.Add (jint l)
                data.Add (jint kind)
                data.Add (jint (if isDef then 1 else 0))
                prevLine <- line
                prevCol <- col
            respond (jobj [ "data", data ])
        | "workspace/executeCommand" ->
            (match (fld ps "command").GetValue<string>() with
             | "fpp.clearCaches" ->
                 // every cached check goes, and every open document is
                 // republished — unchanged lists included, since the point
                 // is to see what a from-scratch check says
                 ws.ClearCaches ()
                 ChainStore.delete chainFile
                 chainSaved <- false
                 lastSent.Clear ()
                 respond null @ this.FlushDiagnostics ()
             | other ->
                 [ jobj [ "jsonrpc", jstr "2.0"; "id", id.DeepClone()
                          "error", jobj [ "code", jint -32601; "message", jstr ("unknown command " + other) ] ] ])
        | "shutdown" ->
            // answered at once; the chain is kept right after the reply goes
            // out, so the editor never waits seconds for a shutdown
            saveAfterReply <- true
            respond null
        | "exit" ->
            exitRequested <- true
            []
        | _ ->
            // politely refuse unknown requests; ignore unknown notifications
            if isNull (box id) || isNull id then []
            else
                [ jobj [ "jsonrpc", jstr "2.0"
                         "id", id.DeepClone()
                         "error", jobj [ "code", jint -32601
                                         "message", jstr ("method not found: " + method) ] ] ]
