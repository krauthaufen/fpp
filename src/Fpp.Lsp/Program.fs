module Fpp.Lsp.Program

open Fpp

let private realMain (_argv : string[]) : int =
    let stdin = System.Console.OpenStandardInput()
    let stdout = System.Console.OpenStandardOutput()
    // the prelude snapshot, loaded before the first workspace infers anything
    Server.ChainStore.beginPrelude ()
    let ws = Workspace()
    // an edit re-checks from the first changed file, not from the top
    ws.SetIncremental true
    let server = Server.Server(ws)
    server.SetDeferDiagnostics true
    // THE INPUT IS READ ON ITS OWN THREAD, so the loop can tell "more input is
    // coming" from "the user stopped typing". Edits only mark diagnostics
    // stale; they are computed once the queue has been quiet for a moment,
    // so a burst of keystrokes costs one check, not one check per key.
    let inbox = new System.Collections.Concurrent.BlockingCollection<System.Text.Json.Nodes.JsonNode option>()
    let reader =
        System.Threading.Thread((fun () ->
            let mutable more = true
            while more do
                let m = Protocol.readMessage stdin
                inbox.Add m
                if m.IsNone then more <- false), 1 <<< 26)
    reader.IsBackground <- true
    reader.Start ()
    let quietMs = 150
    let mutable go = true
    while go do
        let mutable item : System.Text.Json.Nodes.JsonNode option = None
        let got = inbox.TryTake (&item, (if server.Dirty then quietMs else -1))
        if not got then
            // quiet: publish what the edits owe — the edited document first,
            // from a check that stops at it, then the rest of the project,
            // given up as soon as new input arrives (the next quiet spell
            // resumes it where it stopped)
            for reply in server.FlushEarly () do
                Protocol.writeMessage stdout reply
            for reply in server.FlushRest (fun () -> inbox.Count > 0) do
                Protocol.writeMessage stdout reply
        else
        match item with
        | None -> go <- false
        | Some msg ->
            // one bad request must not take the server down: answer it
            // with an error and keep serving. Before this guard a single
            // exception SIGABRTed the process, the client restarted it
            // five times, then gave up on the language server entirely.
            let replies =
                try server.Handle msg
                with e ->
                    eprintfn "fpp-lsp: request failed: %s" (string e)
                    match msg.["id"] with
                    | null -> []
                    | id ->
                        let err = System.Text.Json.Nodes.JsonObject ()
                        err.["code"] <- System.Text.Json.Nodes.JsonValue.Create -32603
                        err.["message"] <- System.Text.Json.Nodes.JsonValue.Create ("internal error: " + e.Message)
                        let r = System.Text.Json.Nodes.JsonObject ()
                        r.["jsonrpc"] <- System.Text.Json.Nodes.JsonValue.Create "2.0"
                        r.["id"] <- id.DeepClone ()
                        r.["error"] <- err
                        [ r :> System.Text.Json.Nodes.JsonNode ]
            for reply in replies do
                Protocol.writeMessage stdout reply
            if server.TakeSaveRequest () then server.SaveChain ()
            if server.ExitRequested then go <- false
    0

/// The compiler recurses as deep as the program it compiles: the fpp.dom demo
/// overflowed the default main-thread stack ("Stack overflow", 8 MB on Linux;
/// macOS caps `ulimit -s` at 64 MB) while lowering its baked shader effects.
/// The work runs on a thread with a stack sized for that instead of asking
/// every caller to raise a limit.
[<EntryPoint>]
let main argv =
    let rc = ref 0
    let t = System.Threading.Thread ((fun () -> rc.Value <- realMain argv), 512 * 1024 * 1024)
    t.Start ()
    t.Join ()
    rc.Value
