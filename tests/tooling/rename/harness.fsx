// RENAME, kind by kind: every target is renamed through the same search the
// language server uses (`Workspace.RenameAt`), from its definition and from
// its uses, and the renamed program must still BUILD and print exactly what
// the original printed. Run by tests/tooling/rename-gate.sh.
//   dotnet fsi harness.fsx <scratch-dir> <wasmtime>
#r "../../../src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"
open Fpp
let src = __SOURCE_DIRECTORY__ + "/"
let dir = fsi.CommandLineArgs.[1] + "/"
let wasmtime = fsi.CommandLineArgs.[2]
for f in [ "geo.fpp"; "main.fpp" ] do System.IO.File.Copy (src + f, dir + f, true)
let files = [ dir + "geo.fpp"; dir + "main.fpp" ]
let orig = files |> List.map (fun f -> f, System.IO.File.ReadAllText f) |> Map.ofList
let fpp = src + "../../../src/Fpp.Cli/bin/Release/net10.0/fpp.dll"
let run (exe : string) (args : string) =
    let psi = System.Diagnostics.ProcessStartInfo (exe, args)
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    use p = System.Diagnostics.Process.Start psi
    let o = p.StandardOutput.ReadToEndAsync ()
    let e = p.StandardError.ReadToEndAsync ()
    p.WaitForExit ()
    p.ExitCode, o.Result + e.Result
let build (fs : (string * string) list) (tag : string) =
    let d = dir + "out-" + tag + "/"
    System.IO.Directory.CreateDirectory d |> ignore
    let paths = fs |> List.map (fun (f, t) -> let p = d + System.IO.Path.GetFileName f in System.IO.File.WriteAllText (p, t); p)
    let rc, out = run "dotnet" (fpp + " build -o " + d + "o.wasm " + String.concat " " paths)
    if rc <> 0 then Error out
    else
        let rc2, out2 = run wasmtime (d + "o.wasm")
        if rc2 <> 0 then Error ("run failed: " + out2) else Ok out2
let baseline = match build (Map.toList orig) "base" with Ok o -> o | Error e -> failwith e
// (label, file, text before the name, name)
let targets =
    [ "record type", "geo.fpp", "type ", "Point"
      "record field", "geo.fpp", "{ ", "X"
      "union type", "geo.fpp", "type ", "Shape"
      "union case", "geo.fpp", "| ", "Circle"
      "interface", "geo.fpp", "type ", "IArea"
      "interface member", "geo.fpp", "abstract ", "Area"
      "class", "geo.fpp", "type ", "Named"
      "ctor parameter", "geo.fpp", "Named(", "name"
      "property", "geo.fpp", "member this.", "Name"
      "abstract+default member", "geo.fpp", "abstract ", "Describe"
      "derived class", "geo.fpp", "type ", "Disk"
      "class property", "geo.fpp", "member this.", "Radius"
      "value", "geo.fpp", "let ", "origin"
      "function", "geo.fpp", "let ", "shift"
      "parameter", "geo.fpp", "shift (", "p"
      "function 2", "geo.fpp", "let ", "area"
      "module", "geo.fpp", "module ", "Helpers"
      "module function", "geo.fpp", "let ", "twice"
      "module function 2", "geo.fpp", "let ", "describe"
      "top-level value", "main.fpp", "let ", "p1"
      "rec function", "main.fpp", "let rec ", "countdown"
      "rec parameter", "main.fpp", "countdown (", "n"
      "field via dot use", "main.fpp", "p1.", "X"
      "field via literal label", "main.fpp", "{ ", "X"
      "member via override", "geo.fpp", "override this.", "Describe"
      "member via iface impl", "geo.fpp", "member this.", "Area"
      "member via use", "main.fpp", "IArea).", "Area"
      "case via use", "main.fpp", "[ ", "Circle"
      "class via ctor call", "main.fpp", "= ", "Disk"
      "function via qualified use", "main.fpp", "Helpers.", "twice" ]
let runOne (label : string, file : string, before : string, name : string) =
    let ws = Workspace()
    for f in files do ws.SetFileText f orig.[f]
    ws.SetProjectFiles files
    let path = dir + file
    let text = orig.[path]
    let at = text.IndexOf (before + name)
    if at < 0 then printfn "%-26s TARGET NOT FOUND" label else
    let offset = at + before.Length
    let occs = ws.RenameAt path offset
    let newName = name + "Zz"
    let edited =
        files |> List.map (fun f ->
            let t = orig.[f]
            let mine = occs |> List.filter (fun (g, _, _) -> g = f) |> List.sortByDescending (fun (_, o, _) -> o)
            let mutable t2 = t
            for (_, o, l) in mine do
                t2 <- t2.Substring (0, o) + newName + t2.Substring (o + l)
            f, t2)
    let leftover =
        edited |> List.sumBy (fun (_, t) ->
            System.Text.RegularExpressions.Regex.Matches(t, "\\b" + name + "\\b").Count)
    match build edited (label.Replace (" ", "_")) with
    | _ when List.isEmpty occs -> printfn "%-26s NOTHING FOUND" label
    | Ok out when out = baseline -> printfn "%-26s ok        (%d occurrences; %d unrenamed spellings left)" label occs.Length leftover
    | Ok out -> printfn "%-26s CHANGED OUTPUT (%d occurrences)\n%s" label occs.Length out
    | Error e -> printfn "%-26s BROKEN    (%d occurrences): %s" label occs.Length ((e.Split '\n' |> Array.truncate 2) |> String.concat " | ")
let main () = for t in targets do runOne t
let th = System.Threading.Thread((fun () -> main ()), 1 <<< 29)
th.Start (); th.Join ()
