// Random-edit equivalence fuzz for the incremental project check (see
// CLAUDE.md, "The editor path"). Usage:
//   dotnet fsi tests/tooling/incfuzz.fsx <project.fppproj> <iterations> <seed> <emit-every>
// Every edit is followed by a comparison against a FRESH workspace: all
// diagnostics, sampled hovers and go-to-definition, and (every N-th edit) the
// emitted wasm. FPP_INC_TIMES=1 shows the restart and cutoff per check.
#r "../../src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"
open Fpp
let args = fsi.CommandLineArgs
let proj = args.[1]
let iters = int args.[2]
let seed = int args.[3]
let emitEvery = int args.[4]
let rng = System.Random seed
let fingerprint (ws : Workspace) (emit : bool) =
    let sb = System.Text.StringBuilder ()
    for f in ws.ProjectFiles do
        for d in ws.AllDiagnostics f do sb.AppendLine (sprintf "D %s %d:%d %d %s" f d.Line d.Col d.Severity d.Message) |> ignore
        let n = (ws.FileText f).Length
        for off in 0 .. 211 .. n - 1 do
            (match ws.HoverAt f off with
             | Some h -> sb.Append(f).Append(' ').Append(off).Append(' ').Append(h).Append('\n') |> ignore
             | None -> ())
            (match ws.DefinitionAt f off with
             | Some d -> sb.AppendLine (sprintf "G %s %d -> %s %d %s" f off d.Path d.Offset d.Name) |> ignore
             | None -> ())
    if emit then
        let bytes, errs = ws.EmitProgramWasmLinear ()
        sb.Append(sprintf "emit %d %d %d" bytes.Length (Array.fold (fun a (b : byte) -> (a * 31 + int b) &&& 0x7fffffff) 0 bytes) (List.length errs)) |> ignore
    sb.ToString ()
let lines (t : string) = t.Split '\n'
let edit (fs : string list) (orig : Map<string, string>) (ws : Workspace) : string * string =
    let f = List.item (rng.Next fs.Length) fs
    let t = ws.FileText f
    let ls = lines t
    let pick (pred : string -> bool) =
        let idx = [ 0 .. ls.Length - 1 ] |> List.filter (fun i -> pred ls.[i])
        if List.isEmpty idx then None else Some (List.item (rng.Next idx.Length) idx)
    let setLine i (s : string) = ls.[i] <- s
    let kind = rng.Next 9
    let label =
        match kind with
        | 0 | 1 ->
            // a comment line somewhere: shifts everything after it
            let i = rng.Next ls.Length
            ls.[i] <- "// fuzz\n" + ls.[i]
            "comment-line"
        | 2 ->
            // a body token changed: a digit in an indented line
            match pick (fun l -> l.StartsWith "    " && l |> Seq.exists System.Char.IsDigit && not (l.Contains "\"")) with
            | Some i ->
                let l = ls.[i]
                let j = l |> Seq.findIndex System.Char.IsDigit
                let c = l.[j]
                let d = if c = '9' then '8' else char (int c + 1)
                setLine i (l.Substring (0, j) + string d + l.Substring (j + 1))
                "body-digit"
            | None -> "noop"
        | 3 ->
            // body grows: an extra space after indentation in a body line
            match pick (fun l -> l.StartsWith "        " && l.Trim().StartsWith "let ") with
            | Some i -> setLine i (ls.[i].Replace (" = ", "  = ")); "body-space"
            | None -> "noop"
        | 4 ->
            // a NEW top-level value: the signature changes
            match pick (fun l -> l.StartsWith "let ") with
            | Some i -> setLine i (sprintf "let fuzzValue%d = %d\n" (rng.Next 1000) (rng.Next 100) + ls.[i]); "new-toplevel"
            | None -> "noop"
        | 5 ->
            // an indented `let` gains an annotation-free twin above it
            match pick (fun l -> l.StartsWith "    let " && not (l.Contains "\"")) with
            | Some i -> setLine i ("    let fuzzLocal = 1\n" + ls.[i]); "local-let"
            | None -> "noop"
        | 7 ->
            // a module-level value changes TYPE: dependents that use it break
            match pick (fun l -> System.Text.RegularExpressions.Regex.IsMatch (l, "^    let [A-Za-z_][A-Za-z0-9_]* = [0-9]")) with
            | Some i ->
                let l = ls.[i]
                setLine i (l.Substring (0, l.IndexOf " = " + 3) + "\"retyped\"")
                "value-type"
            | None -> "noop"
        | 8 ->
            // a module-level value is RENAMED: its users lose it
            match pick (fun l -> System.Text.RegularExpressions.Regex.IsMatch (l, "^ {0,4}let [A-Za-z_][A-Za-z0-9_]* ")) with
            | Some i ->
                let l = ls.[i]
                let at = l.IndexOf "let " + 4
                let stop = l.IndexOf (' ', at)
                setLine i (l.Substring (0, stop) + "Renamed" + l.Substring stop)
                "rename"
            | None -> "noop"
        | _ ->
            // revert the file
            ws.SetFileText f (Map.find f orig)
            "revert"
    if label <> "revert" && label <> "noop" then ws.SetFileText f (String.concat "\n" ls)
    label, System.IO.Path.GetFileName f
let run () =
    let inc = Workspace()
    inc.SetIncremental true
    inc.LoadProject proj |> ignore
    let fs = inc.ProjectFiles
    let orig = fs |> List.map (fun f -> f, inc.FileText f) |> Map.ofList
    inc.Diagnostics (List.last fs) |> ignore
    let mutable bad = 0
    for it in 1 .. iters do
        let label, file = edit fs orig inc
        let sw = System.Diagnostics.Stopwatch.StartNew ()
        // the EDITOR's path: the edited file first, then the rest — cut
        // short at a random point and resumed, as new input would
        let ef = fs |> List.find (fun g -> System.IO.Path.GetFileName g = file)
        let early = inc.EarlyDiagnostics ef
        let ms = sw.ElapsedMilliseconds
        let mutable budget = rng.Next 6
        inc.CheckRest (fun () -> budget <- budget - 1; budget < 0) |> ignore
        inc.CheckRest (fun () -> false) |> ignore
        let render (ds : DiagnosticInfo list) = ds |> List.map (fun d -> sprintf "%d:%d %s" d.Line d.Col d.Message)
        if render early <> render (inc.AllDiagnostics ef) then
            bad <- bad + 1
            printfn "%3d early diagnostics of %s differ from the final ones" it file
        let fresh = Workspace()
        fresh.LoadProject proj |> ignore
        for g in fs do fresh.SetFileText g (inc.FileText g)
        let emit = emitEvery > 0 && it % emitEvery = 0
        let a = fingerprint inc emit
        let b = fingerprint fresh emit
        if a <> b then
            bad <- bad + 1
            printfn "%3d %-13s %-22s %6d ms  MISMATCH" it label file ms
            let la = lines a
            let lb = lines b
            let n = min la.Length lb.Length
            match [ 0 .. n - 1 ] |> List.tryFind (fun i -> la.[i] <> lb.[i]) with
            | Some i -> printfn "     inc:   %s\n     fresh: %s" la.[i] lb.[i]
            | None -> printfn "     lengths %d vs %d" la.Length lb.Length
        else printfn "%3d %-13s %-22s %6d ms  ok%s" it label file ms (if emit then " +emit" else "")
    printfn "FUZZ: %d iterations, %d mismatches" iters bad
let th = System.Threading.Thread((fun () -> run ()), 1 <<< 29)
th.Start (); th.Join ()
