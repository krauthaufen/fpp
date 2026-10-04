module Fpp.Tests.WorkspaceTests

open Expecto
open System.Text.Json.Nodes
open Fpp

[<Tests>]
let workspaceTests =
    testList "workspace" [
        test "clean file has no diagnostics" {
            let ws = Workspace()
            ws.SetFileText "a.fpp" "let x = 1\n"
            Expect.isEmpty (ws.Diagnostics "a.fpp") "no diagnostics"
        }
        test "a missing open is an error naming the module" {
            let ws = Workspace()
            ws.SetProjectFiles [ "a.fpp"; "b.fpp" ]
            ws.SetFileText "a.fpp" "module LibA\nlet helper (x : int) : int = x + 1\n"
            ws.SetFileText "b.fpp" "module LibB\nlet v = helper 41\n"
            match ws.Diagnostics "b.fpp" with
            | [ d ] ->
                Expect.stringContains d.Message "unbound value 'helper'" "names the value"
                Expect.stringContains d.Message "open LibA" "offers the fix"
            | ds -> failtestf "expected one diagnostic, got %A" ds
            // with the open, silence
            ws.SetFileText "b.fpp" "module LibB\nopen LibA\nlet v = helper 41\n"
            Expect.isEmpty (ws.Diagnostics "b.fpp") "open fixes it"
        }
        test "diagnostic carries line and column" {
            let ws = Workspace()
            // `1` is a legal parameter pattern, so the missing '=' is
            // detected at end of input (line 2, col 0)
            ws.SetFileText "a.fpp" "let a = 1\nlet x 1\n"
            match ws.Diagnostics "a.fpp" with
            | [ d ] ->
                Expect.equal (d.Line, d.Col) (2, 0) "reported at end of input"
                Expect.stringContains d.Message "'='" "mentions the missing token"
            | ds -> failtestf "expected one diagnostic, got %A" ds
        }
        test "edit updates diagnostics incrementally" {
            let ws = Workspace()
            ws.SetFileText "a.fpp" "let x 1\n"
            Expect.hasLength (ws.Diagnostics "a.fpp") 1 "broken"
            let before = ws.Db.ComputeCount
            ws.SetFileText "a.fpp" "let x = 1\n"
            Expect.isEmpty (ws.Diagnostics "a.fpp") "fixed"
            Expect.isGreaterThan ws.Db.ComputeCount before "reparse happened"
        }
        test "unchanged file is not reparsed" {
            let ws = Workspace()
            ws.SetFileText "a.fpp" "let x = 1\n"
            ws.Diagnostics "a.fpp" |> ignore
            let before = ws.Db.ComputeCount
            ws.Diagnostics "a.fpp" |> ignore
            ws.Outline "a.fpp" |> ignore
            ws.Outline "a.fpp" |> ignore
            Expect.equal ws.Db.ComputeCount (before + 1) "only the outline query ran once more"
        }
        test "outline lists modules, types, lets with nesting" {
            let ws = Workspace()
            ws.SetFileText "a.fpp" "module My.Mod =\n    let inner = 1\n    type Color = Red | Green\nlet outer x = x\n"
            match ws.Outline "a.fpp" with
            | [ m; l ] ->
                Expect.equal m.Name "My.Mod" "module name"
                Expect.equal m.Detail "module" "module detail"
                Expect.equal (m.Children |> List.map (fun c -> c.Name)) [ "inner"; "Color" ] "nested"
                Expect.equal l.Name "outer" "top-level let"
            | items -> failtestf "unexpected outline: %A" items
        }
        test "folding ranges: declarations, bodies, imports, comments" {
            let ws = Workspace()
            let src =
                String.concat "\n"
                    [ "module M"                                  // 0
                      "open A"                                    // 1
                      "open B"                                    // 2
                      "// one"                                    // 3
                      "// two"                                    // 4
                      "type Shape ="                              // 5
                      "    | Circle of float"                     // 6
                      "    | Square of float"                     // 7
                      "let area s ="                              // 8
                      "    match s with"                          // 9
                      "    | Circle r ->"                         // 10
                      "        r * r"                             // 11
                      "    | Square a -> a * a"                   // 12
                      "(* a"                                      // 13
                      "   block *)"                               // 14
                      "let url = \"http://x\" // not a run"       // 15
                      "let one = 1"                               // 16
                      "" ]
            ws.SetFileText "a.fpp" src
            let got = ws.FoldingRanges "a.fpp" |> List.map (fun r -> r.FoldStart, r.FoldEnd, r.FoldKind)
            Expect.equal got
                [ (1, 2, "imports"); (3, 4, "comment"); (5, 7, ""); (8, 12, "")
                  (9, 12, ""); (10, 11, ""); (13, 14, "comment") ]
                "ranges"
        }
        test "private let is invisible outside its module" {
            let ws = Workspace()
            ws.SetFileText "a.fpp"
                "module M\nmodule A =\n    let private secret = 41\n    let visible = secret + 1\nlet bad = A.secret\n"
            match ws.Diagnostics "a.fpp" with
            | [ d ] -> Expect.stringContains d.Message "private to module M.A" "names the module"
            | ds -> failtestf "expected one diagnostic, got %A" ds
        }
        test "private type's constructor is invisible outside its module" {
            let ws = Workspace()
            ws.SetFileText "a.fpp"
                "module M\nmodule A =\n    type private H = | HA of int\n    let mk = HA 1\nlet bad = A.HA 5\n"
            match ws.Diagnostics "a.fpp" with
            | [ d ] -> Expect.stringContains d.Message "private to module M.A" "names the module"
            | ds -> failtestf "expected one diagnostic, got %A" ds
        }
        test "private binding never crosses the file boundary" {
            let ws = Workspace()
            ws.SetProjectFiles [ "a.fpp"; "b.fpp" ]
            ws.SetFileText "a.fpp" "module Lib\nlet private secret = 41\nlet internal sharedv = 2\nlet visible = secret + 1\n"
            ws.SetFileText "b.fpp" "module Use\nlet x = Lib.visible + Lib.sharedv\nlet y = Lib.secret\n"
            match ws.Diagnostics "b.fpp" with
            | [ d ] -> Expect.stringContains d.Message "does not export 'secret'" "module has no such export"
            | ds -> failtestf "expected one diagnostic, got %A" ds
        }
        test "private members bind inside the type and refuse outside" {
            let ws = Workspace()
            ws.SetFileText "a.fpp"
                ("module M\ntype C() =\n    static member private SP = 12\n    static member SPub = C.SP + 1\n"
                 + "    member private x.MP = 5\n    member x.MPub = x.MP + 1\nlet c = C ()\nlet ok = C.SPub + c.MPub\n")
            Expect.isEmpty (ws.Diagnostics "a.fpp") "inside the type is allowed"
            ws.SetFileText "a.fpp"
                ("module M\ntype C() =\n    static member private SP = 12\n    member private x.MP = 5\n"
                 + "let bads = C.SP\nlet c = C ()\nlet badi = c.MP\n")
            match ws.Diagnostics "a.fpp" with
            | [ d1; d2 ] ->
                Expect.stringContains d1.Message "SP of C is private" "static"
                Expect.stringContains d2.Message "MP of C is private" "instance"
            | ds -> failtestf "expected two diagnostics, got %A" ds
        }
        test "module-with-no-such-export names the module" {
            let ws = Workspace()
            ws.SetProjectFiles [ "a.fpp"; "b.fpp" ]
            ws.SetFileText "a.fpp" "module Lib\nlet visible = 1\n"
            ws.SetFileText "b.fpp" "module Use\nlet z = Lib.nonexistent\n"
            match ws.Diagnostics "b.fpp" with
            | [ d ] -> Expect.stringContains d.Message "module Lib does not export 'nonexistent'" "message"
            | ds -> failtestf "expected one diagnostic, got %A" ds
        }
    ]

[<Tests>]
let diagnosticQualityTests =
    testList "diagnostic quality" [
        test "a diagnostic spans its whole token" {
            let ws = Workspace()
            ws.SetFileText "t.fpp" "module T\nlet h = undefinedThing 3\n"
            match ws.Diagnostics "t.fpp" |> List.filter (fun d -> d.Message.Contains "undefinedThing") with
            | d :: _ -> Expect.equal (d.EndCol - d.Col) 14 "the whole identifier"
            | [] -> failtest "no unbound-value diagnostic"
        }
        test "incomplete matches warn, with F#'s example value, and complete ones do not" {
            let ws = Workspace()
            ws.SetFileText "t.fpp" (String.concat "\n" [
                "module T"
                "type Shape = Circle of float | Square of float | Tri"
                "let a (o : int option) = match o with Some x -> x"
                "let b (s : Shape) = match s with Circle r -> r | Square s -> s"
                "let c (s : Shape) = match s with Circle r -> r | Square s -> s | Tri -> 0.0"
                "let g (o : int option option) = match o with Some (Some x) -> x | Some None -> 0 | None -> 1"
                "let h (o : int option option) = match o with Some (Some x) -> x | None -> 1"
                "let k (o : int option) = match o with Some x when x > 0 -> x | None -> 0"
                "let m = function Some x -> x | None -> 0"
                "" ])
            let warns =
                ws.Warnings "t.fpp"
                |> List.map (fun d -> d.Line, d.Message)
            Expect.equal (List.map fst warns) [ 2; 3; 6; 7 ] "exactly the incomplete ones"
            Expect.stringContains (snd warns.[0]) "'None'" "the missing case"
            Expect.stringContains (snd warns.[1]) "'Tri'" "the missing case"
            Expect.stringContains (snd warns.[2]) "'Some (None)'" "a nested missing case"
            Expect.isEmpty (ws.Diagnostics "t.fpp" |> List.filter (fun d -> d.Severity = 1)) "and no errors"
        }
        test "the incremental check answers what a fresh check answers" {
            let texts =
                [ "a.fpp", "module A\ntype R = { V : int }\nlet mk (n : int) : R = { V = n }\n"
                  "b.fpp", "module B\nopen A\nlet twice (r : R) = mk (r.V * 2)\n"
                  "c.fpp", "module C\nopen A\nopen B\nlet z = (twice (mk 21)).V\nlet bad : string = z\n" ]
            let inc = Workspace()
            inc.SetIncremental true
            for p, t in texts do inc.SetFileText p t
            inc.SetProjectFiles (List.map fst texts)
            let render (ws : Workspace) =
                [ for p, _ in texts do
                    for d in ws.Diagnostics p do
                        yield sprintf "%s %d:%d %s" p d.Line d.Col d.Message
                    yield sprintf "%s hover %A" p (ws.HoverAt p 30) ]
            render inc |> ignore
            // edit the LAST file, then the FIRST, comparing each time
            for p, edit in [ "c.fpp", "module C\nopen A\nopen B\nlet z = (twice (mk 21)).V\nlet ok : int = z\n"
                             "a.fpp", "module A\ntype R = { V : int }\nlet mk (n : int) : R = { V = n + 1 }\n" ] do
                inc.SetFileText p edit
                let fresh = Workspace()
                for q, _ in texts do fresh.SetFileText q (inc.FileText q)
                fresh.SetProjectFiles (List.map fst texts)
                Expect.equal (render inc) (render fresh) ("identical after editing " + p)
        }
        test "a body edit keeps the files after it, references moved" {
            let a0 = "module A\ntype R = { V : int }\nlet mk (n : int) : R = { V = n }\nlet other = 3\n"
            let texts =
                [ "a.fpp", a0
                  "b.fpp", "module B\nopen A\nlet twice (r : R) = mk (r.V * 2)\n"
                  "c.fpp", "module C\nopen A\nopen B\nlet z = (twice (mk 21)).V + other\nlet bad : string = z\n" ]
            let inc = Workspace()
            inc.SetIncremental true
            for p, t in texts do inc.SetFileText p t
            inc.SetProjectFiles (List.map fst texts)
            let render (ws : Workspace) =
                [ for p, _ in texts do
                    for d in ws.AllDiagnostics p do
                        yield sprintf "%s %d:%d %s" p d.Line d.Col d.Message
                    for off in 0 .. (ws.FileText p).Length - 1 do
                        yield sprintf "%s %d hover %A" p off (ws.HoverAt p off)
                        match ws.DefinitionAt p off with
                        | Some d -> yield sprintf "%s %d def %s:%d" p off d.Path d.Offset
                        | None -> () ]
            render inc |> ignore
            let check (label : string) (text : string) (cut : bool) =
                inc.SetFileText "a.fpp" text
                let fresh = Workspace()
                for q, _ in texts do fresh.SetFileText q (inc.FileText q)
                fresh.SetProjectFiles (List.map fst texts)
                Expect.equal (render inc) (render fresh) ("identical after " + label)
                Expect.equal (snd inc.LastIncremental) (if cut then 0 else -1) ("cutoff after " + label)
            // a comment ABOVE the declarations: every offset in a.fpp moves,
            // and b/c's references to `mk`, `R`, `other` must move with them
            check "a comment" ("// note\n" + a0) true
            // a body change: the signature is the same
            check "a body" ("// note\n" + a0.Replace ("{ V = n }", "{ V = n + 1 }")) true
            // a signature change: everything after re-checks
            check "a signature" ("// note\n" + a0.Replace ("let other = 3", "let other = \"s\"")) false
            check "back" a0 false
        }
        test "the edited file is answered first, and an interrupted check resumes" {
            let texts =
                [ "a.fpp", "module A\nlet one = 1\n"
                  "b.fpp", "module B\nopen A\nlet two = one + one\nlet badB : string = two\n"
                  "c.fpp", "module C\nopen B\nlet three = two + 1\nlet badC : string = three\n" ]
            let inc = Workspace()
            inc.SetIncremental true
            for p, t in texts do inc.SetFileText p t
            inc.SetProjectFiles (List.map fst texts)
            inc.Diagnostics "c.fpp" |> ignore
            let msgs (ds : DiagnosticInfo list) = ds |> List.map (fun d -> sprintf "%d:%d %s" d.Line d.Col d.Message)
            // a SIGNATURE edit in the first file: its answer comes from a
            // check that stops at it
            inc.SetFileText "a.fpp" "module A\nlet one = 1\nlet extra = 2\n"
            let early = inc.EarlyDiagnostics "a.fpp"
            Expect.equal (fst inc.LastIncremental) 0 "restarted at the edited file"
            // the rest, cut short before the second file, then resumed
            let mutable n = 0
            Expect.isFalse (inc.CheckRest (fun () -> n <- n + 1; n > 1)) "interrupted"
            Expect.isTrue (inc.CheckRest (fun () -> false)) "resumed to the end"
            Expect.equal (msgs early) (msgs (inc.AllDiagnostics "a.fpp")) "the early answer is the final one"
            let fresh = Workspace()
            for q, _ in texts do fresh.SetFileText q (inc.FileText q)
            fresh.SetProjectFiles (List.map fst texts)
            for q, _ in texts do
                Expect.equal (msgs (inc.AllDiagnostics q)) (msgs (fresh.AllDiagnostics q)) ("as a fresh check, " + q)
        }
        test "a signature edit re-checks only the files that mention what changed" {
            let a0 = "module A\nlet one = 1\nlet two = 2\n"
            let texts =
                [ "a.fpp", a0
                  "b.fpp", "module B\nopen A\nlet useOne = one + 1\n"
                  "c.fpp", "module C\nopen A\nlet useTwo = two + 1\n" ]
            let inc = Workspace()
            inc.SetIncremental true
            for p, t in texts do inc.SetFileText p t
            inc.SetProjectFiles (List.map fst texts)
            let render (ws : Workspace) =
                [ for p, _ in texts do
                    for d in ws.AllDiagnostics p do
                        yield sprintf "%s %d:%d %s" p d.Line d.Col d.Message
                    for off in 0 .. (ws.FileText p).Length - 1 do
                        yield sprintf "%s %d hover %A" p off (ws.HoverAt p off)
                        match ws.DefinitionAt p off with
                        | Some d -> yield sprintf "%s %d def %s:%d" p off d.Path d.Offset
                        | None -> () ]
            render inc |> ignore
            let fresh () =
                let ws = Workspace()
                for q, _ in texts do ws.SetFileText q (inc.FileText q)
                ws.SetProjectFiles (List.map fst texts)
                ws
            // `two` becomes a string: c uses it and breaks, b does not mention it
            inc.SetFileText "a.fpp" "module A\nlet one = 1\nlet two = \"2\"\n"
            inc.EarlyDiagnostics "a.fpp" |> ignore
            // a second keystroke before the rest ran: compared with the file
            // as it was BEFORE the first one
            inc.SetFileText "a.fpp" "module A\n// x\nlet one = 1\nlet two = \"2\"\n"
            inc.EarlyDiagnostics "a.fpp" |> ignore
            Expect.isTrue (inc.CheckRest (fun () -> false)) "finished"
            Expect.equal inc.LastKept 1 "b kept, c re-checked"
            Expect.equal (render inc) (render (fresh ())) "identical to a fresh check"
            Expect.isTrue (inc.AllDiagnostics "c.fpp" |> List.exists (fun d -> d.Severity = 1)) "c sees the change"
        }
        test "a kept chain answers what a fresh check answers" {
            let texts =
                [ "a.fpp", "module A\ntype R = { V : int }\nlet mk (n : int) : R = { V = n }\n"
                  "b.fpp", "module B\nopen A\nlet twice (r : R) = mk (r.V * 2)\n"
                  "c.fpp", "module C\nopen A\nopen B\nlet z = (twice (mk 21)).V\nlet bad : string = z\n" ]
            let mk () =
                let ws = Workspace()
                ws.SetIncremental true
                for p, t in texts do ws.SetFileText p t
                ws.SetProjectFiles (List.map fst texts)
                ws
            let render (ws : Workspace) =
                [ for p, _ in texts do
                    for d in ws.AllDiagnostics p do
                        yield sprintf "%s %d:%d %s" p d.Line d.Col d.Message
                    for off in 0 .. (ws.FileText p).Length - 1 do
                        yield sprintf "%s %d hover %A" p off (ws.HoverAt p off) ]
            let first = mk ()
            render first |> ignore
            let kept = first.ExportChain "build-1"
            Expect.isNotEmpty kept "a complete chain exports"
            let second = mk ()
            Expect.equal (second.ImportChain "build-2" kept) 0 "another compiler build takes nothing"
            let third = mk ()
            Expect.equal (third.ImportChain "build-1" kept) 3 "every file taken back"
            Expect.isTrue (third.CheckRest (fun () -> false)) "complete"
            Expect.equal (fst third.LastIncremental) 3 "nothing re-checked"
            Expect.equal (render third) (render (mk ())) "identical to a fresh check"
            third.SetFileText "a.fpp" "module A\n// edited\ntype R = { V : int }\nlet mk (n : int) : R = { V = n }\n"
            let fresh = mk ()
            fresh.SetFileText "a.fpp" (third.FileText "a.fpp")
            Expect.equal (render third) (render fresh) "an edit after taking it back"
        }
        test "a subtype-bound case violation is reported once" {
            let ws = Workspace()
            ws.SetFileText "t.fpp" "type IShow =\n    abstract Show : unit -> string\ntype Plain() =\n    member _.X = 1\ntype Box =\n    | Showable of 'a when 'a :> IShow\nlet b = Showable (Plain ())\n"
            let hits = ws.Diagnostics "t.fpp" |> List.filter (fun d -> d.Message.Contains "does not implement IShow")
            Expect.equal (List.length hits) 1 "one diagnostic for one mistake"
        }
        test "a class use nothing will ever specialize is an error, not a trap" {
            let src (annot : string) =
                "class Sizey<'a>\n    member 'a.Size : int\ninstance Sizey<int>\n    member x.Size = 4\ninstance Sizey<float>\n    member x.Size = 8\nlet v" + annot + " = Zero\nprintfn \"%d\" v.Size\n"
            let ws = Workspace()
            ws.SetFileText "t.fpp" (src "")
            let hits = ws.Diagnostics "t.fpp" |> List.filter (fun d -> d.Message.Contains "cannot be determined")
            Expect.equal (hits |> List.map (fun d -> d.Line)) [ 7 ] "reported at the use (0-based line)"
            let ok = Workspace()
            ok.SetFileText "t.fpp" (src " : int")
            Expect.isEmpty (ok.Diagnostics "t.fpp") "an annotation settles it"
        }
        test "a half-typed declaration does not take the next one with it" {
            let good = "module R\nlet one = 1\nlet addOne (x : int) = x + one\nlet two = addOne one\nlet three = addOne two\nlet four = addOne three\n"
            for broken in [ "let two ="; "let two = addOne (one"; "let two = one."; "let two = addOne one +" ] do
                let text = good.Replace ("let two = addOne one", broken)
                let ws = Workspace()
                ws.SetFileText "/r.fpp" text
                ws.SetProjectFiles [ "/r.fpp" ]
                let ds = ws.AllDiagnostics "/r.fpp"
                Expect.equal (List.length ds) 1 ("one diagnostic for: " + broken)
                Expect.isSome (ws.HoverAt "/r.fpp" (text.IndexOf "let three" + 4)) ("`three` survives: " + broken)
                Expect.isSome (ws.HoverAt "/r.fpp" (text.IndexOf "let four" + 4)) ("`four` survives: " + broken)
        }
        test "clearing the caches answers the same" {
            let ws = Workspace()
            ws.SetIncremental true
            ws.SetFileText "a.fpp" "module A\nlet x : int = \"s\"\n"
            ws.SetProjectFiles [ "a.fpp" ]
            let before = ws.Diagnostics "a.fpp" |> List.map (fun d -> d.Message)
            ws.ClearCaches ()
            Expect.equal (ws.Diagnostics "a.fpp" |> List.map (fun d -> d.Message)) before "same diagnostics"
            Expect.isNonEmpty before "the error is reported"
        }
    ]

[<Tests>]
let lspTests =
    testList "lsp server" [
        test "protocol round-trips a message" {
            use ms = new System.IO.MemoryStream()
            let msg = JsonNode.Parse """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}"""
            Fpp.Lsp.Protocol.writeMessage ms msg
            ms.Position <- 0L
            match Fpp.Lsp.Protocol.readMessage ms with
            | Some m -> Expect.equal (m.["method"].GetValue<string>()) "initialize" "same method"
            | None -> failtest "no message read back"
        }
        test "fpp.clearCaches drops the caches and republishes" {
            let server = Fpp.Lsp.Server.Server(Workspace())
            let opn = JsonNode.Parse """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///tmp/cc.fpp","languageId":"fpp","version":1,"text":"module C\nlet x : int = \"s\"\n"}}}"""
            server.Handle opn |> ignore
            let req = JsonNode.Parse """{"jsonrpc":"2.0","id":7,"method":"workspace/executeCommand","params":{"command":"fpp.clearCaches"}}"""
            let out = server.Handle req
            Expect.isTrue (out |> List.exists (fun m -> not (isNull m.["id"]) && m.["id"].GetValue<int>() = 7)) "answered"
            let pubs = out |> List.filter (fun m -> not (isNull m.["method"]) && m.["method"].GetValue<string>() = "textDocument/publishDiagnostics")
            Expect.equal pubs.Length 1 "the open document is republished"
            Expect.isTrue (pubs.[0].["params"].["diagnostics"].AsArray().Count > 0) "with its error"
        }
        test "references, quick fixes and semantic tokens" {
            let ws = Workspace()
            ws.SetFileText "/a.fpp" "module A\nlet twice (x : int) = x * 2\n"
            ws.SetFileText "/b.fpp" "module B\nopen A\nlet y = twice 4\nlet z = twice y\n"
            ws.SetFileText "/c.fpp" "module C\nlet w = twice 1\n"
            ws.SetProjectFiles [ "/a.fpp"; "/b.fpp"; "/c.fpp" ]
            // every use across files, and the definition
            let refs = ws.ReferencesAt "/a.fpp" 13 |> List.map (fun (f, o, _) -> f, o)
            Expect.equal refs [ ("/a.fpp", 13); ("/b.fpp", 24); ("/b.fpp", 40) ] "definition and both uses"
            // c.fpp never opened A: the diagnostic names the fix, the code
            // action carries it
            let server = Fpp.Lsp.Server.Server(ws)
            let diag = ws.Diagnostics "/c.fpp" |> List.find (fun d -> d.Message.Contains "module A exports it")
            let req =
                JsonNode.Parse (
                    sprintf "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/codeAction\",\"params\":{\"textDocument\":{\"uri\":\"file:///c.fpp\"},\"range\":{\"start\":{\"line\":%d,\"character\":%d},\"end\":{\"line\":%d,\"character\":%d}},\"context\":{\"diagnostics\":[{\"range\":{\"start\":{\"line\":%d,\"character\":%d},\"end\":{\"line\":%d,\"character\":%d}},\"message\":%s}]}}}"
                        diag.Line diag.Col diag.EndLine diag.EndCol diag.Line diag.Col diag.EndLine diag.EndCol
                        (System.Text.Json.JsonSerializer.Serialize diag.Message))
            match server.Handle req with
            | [ resp ] ->
                let titles = resp.["result"].AsArray() |> Seq.map (fun a -> a.["title"].GetValue<string>()) |> Seq.toList
                Expect.equal titles [ "open A"; "write A.twice" ] "both fixes offered"
                let edit = resp.["result"].[0].["edit"].["changes"].["file:///c.fpp"].[0]
                Expect.equal (edit.["newText"].GetValue<string>()) "open A\n" "inserted after the module header"
                Expect.equal (edit.["range"].["start"].["line"].GetValue<int>()) 1 "line after `module C`"
            | _ -> failtest "expected one response"
            // semantic tokens: what each identifier IS
            let toks = ws.SemanticTokens "/a.fpp" |> List.map (fun (o, _, k, d) -> o, k, d)
            Expect.equal toks [ (7, "namespace", true); (13, "function", true); (20, "parameter", true); (31, "parameter", false) ] "classified"
        }
        test "initialize advertises capabilities" {
            let server = Fpp.Lsp.Server.Server(Workspace())
            let req = JsonNode.Parse """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}"""
            match server.Handle req with
            | [ resp ] ->
                let caps = resp.["result"].["capabilities"]
                Expect.equal (caps.["textDocumentSync"].GetValue<int>()) 1 "full sync"
                Expect.isTrue (caps.["documentSymbolProvider"].GetValue<bool>()) "symbols"
            | _ -> failtest "expected exactly one response"
        }
        test "didOpen publishes diagnostics for broken source" {
            let server = Fpp.Lsp.Server.Server(Workspace())
            let didOpen =
                JsonNode.Parse """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///t.fpp","languageId":"fpp","version":1,"text":"let x 1\n"}}}"""
            match server.Handle didOpen with
            | [ note ] ->
                Expect.equal (note.["method"].GetValue<string>()) "textDocument/publishDiagnostics" "publishes"
                Expect.equal (note.["params"].["diagnostics"].AsArray().Count) 1 "one diagnostic"
            | _ -> failtest "expected one notification"
        }
        test "didChange clears diagnostics after a fix" {
            let server = Fpp.Lsp.Server.Server(Workspace())
            server.Handle (JsonNode.Parse """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///t.fpp","languageId":"fpp","version":1,"text":"let x 1\n"}}}""") |> ignore
            let changed =
                JsonNode.Parse """{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"file:///t.fpp","version":2},"contentChanges":[{"text":"let x = 1\n"}]}}"""
            match server.Handle changed with
            | [ note ] -> Expect.equal (note.["params"].["diagnostics"].AsArray().Count) 0 "clean now"
            | _ -> failtest "expected one notification"
        }
        test "deferred diagnostics: edits mark, the flush publishes every open document once" {
            let ws = Workspace()
            ws.SetIncremental true
            let server = Fpp.Lsp.Server.Server(ws)
            server.SetDeferDiagnostics true
            let opened (uri : string) (text : string) =
                JsonNode.Parse ("{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{\"uri\":\"" + uri + "\",\"languageId\":\"fpp\",\"version\":1,\"text\":" + System.Text.Json.JsonSerializer.Serialize text + "}}}")
            Expect.isEmpty (server.Handle (opened "file:///a.fpp" "module A\nlet x = 1\n")) "didOpen defers"
            Expect.isEmpty (server.Handle (opened "file:///b.fpp" "module B\nlet y : int = \"s\"\n")) "didOpen defers"
            Expect.isTrue server.Dirty "a flush is owed"
            let first = server.FlushDiagnostics ()
            Expect.equal (List.length first) 2 "both open documents published"
            Expect.isFalse server.Dirty "flushed"
            Expect.isEmpty (server.FlushDiagnostics ()) "an unchanged list is not resent"
            let closed = JsonNode.Parse """{"jsonrpc":"2.0","method":"textDocument/didClose","params":{"textDocument":{"uri":"file:///b.fpp"}}}"""
            match server.Handle closed with
            | [ note ] -> Expect.equal (note.["params"].["diagnostics"].AsArray().Count) 0 "closing clears its markers"
            | _ -> failtest "expected one notification"
        }
        test "documentSymbol returns the outline" {
            let server = Fpp.Lsp.Server.Server(Workspace())
            server.Handle (JsonNode.Parse """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"file:///t.fpp","languageId":"fpp","version":1,"text":"let foo x = x\ntype Bar = A | B\n"}}}""") |> ignore
            let req = JsonNode.Parse """{"jsonrpc":"2.0","id":7,"method":"textDocument/documentSymbol","params":{"textDocument":{"uri":"file:///t.fpp"}}}"""
            match server.Handle req with
            | [ resp ] ->
                let syms = resp.["result"].AsArray()
                Expect.equal syms.Count 2 "two symbols"
                Expect.equal (syms.[0].["name"].GetValue<string>()) "foo" "let name"
                Expect.equal (syms.[1].["name"].GetValue<string>()) "Bar" "type name"
            | _ -> failtest "expected one response"
        }
    ]
