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
            | _ -> ()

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
        if ws.CheckRest cancel then this.FlushDiagnostics () else []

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
                    "definitionProvider", jbool true
                    "hoverProvider", jbool true
                    "renameProvider", jobj [ "prepareProvider", jbool true ]
                    "completionProvider", jobj [ "triggerCharacters", jarr [ jstr "." ] ]
                    "executeCommandProvider", jobj [ "commands", jarr [ jstr "fpp.clearCaches" ] ] ]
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
        | "workspace/executeCommand" ->
            (match (fld ps "command").GetValue<string>() with
             | "fpp.clearCaches" ->
                 // every cached check goes, and every open document is
                 // republished — unchanged lists included, since the point
                 // is to see what a from-scratch check says
                 ws.ClearCaches ()
                 lastSent.Clear ()
                 respond null @ this.FlushDiagnostics ()
             | other ->
                 [ jobj [ "jsonrpc", jstr "2.0"; "id", id.DeepClone()
                          "error", jobj [ "code", jint -32601; "message", jstr ("unknown command " + other) ] ] ])
        | "shutdown" -> respond null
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
