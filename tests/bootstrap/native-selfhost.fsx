// THE NATIVE SELF-HOST. The compiler's own sources, lowered at the NATIVE
// word through LowIR -> C, built with cc against fpprt, and then run to
// compile a corpus. Stage-0 (the dotnet build) emits the expected answer; the
// native binary must emit the same bytes.
//
//   dotnet fsi tests/bootstrap/native-selfhost.fsx            # emit + build
//   dotnet fsi tests/bootstrap/native-selfhost.fsx emit       # emit the C only
//
// This is the same list of files `fixpoint.fsx self` uses, under the same
// served names — a file's name reaches the emitted module, so naming them
// differently here would make the two answers differ for no reason.
#r "../../src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"

open Fpp

let root = System.IO.Path.GetFullPath (__SOURCE_DIRECTORY__ + "/../..")
let out =
    let d = System.IO.Path.Combine (System.IO.Path.GetTempPath (), "fpp-native-selfhost")
    System.IO.Directory.CreateDirectory d |> ignore
    d

let compilerFiles =
    let proj = root + "/src/Fpp.Compiler/Fpp.Compiler.fsproj"
    System.IO.File.ReadAllLines proj
    |> Array.choose (fun line ->
        let m = System.Text.RegularExpressions.Regex.Match(line, "Compile Include=\"(.+?)\"")
        if m.Success then Some (root + "/src/Fpp.Compiler/" + m.Groups.[1].Value.Replace('\\', '/'))
        else None)
    |> Array.toList
    |> List.map (fun f -> if f.EndsWith "/Prelude.fs" then root + "/stdlib/bootstrap.fpp" else f)

let servedName (path : string) = System.IO.Path.GetFileName path
/// Source is BYTES — reading it as UTF-8 gives .NET char offsets, and the
/// native build, which sees the same file as bytes, would number every node
/// after the first non-ASCII character differently.
let readSource (path : string) : string =
    System.Text.Encoding.Latin1.GetString (System.IO.File.ReadAllBytes path)

let driverPath = root + "/tests/bootstrap/compiledrive-lin.fpp"
/// What the BUILT compiler will be asked to compile. Its own sources by
/// default — the real self-host — or a named corpus, which is how a native
/// binary that cannot yet compile itself gets bisected down to something it
/// can.
let corpusNames =
    match System.Environment.GetCommandLineArgs () |> Array.tryFind (fun a -> a.StartsWith "corpus=") with
    | Some a -> [ a.Substring 7 ]
    | None -> (compilerFiles |> List.map servedName) @ [ servedName driverPath ]
let driverText =
    let text = readSource driverPath
    let names = corpusNames |> List.map (fun n -> "\"" + n + "\"")
    text.Replace ("let corpus = [ \"corpus.fpp\" ]",
                  "let corpus = [ " + String.concat "; " names + " ]")

let sources =
    (compilerFiles |> List.map (fun f -> servedName f, readSource f))
    @ [ servedName driverPath, driverText ]

printfn "sources: %d files" (List.length sources)

// lowering recurses per expression node and the compiler's own biggest
// functions overflow fsi's default thread stack
let onBigStack (f : unit -> 'a) : 'a =
    let mutable r = Unchecked.defaultof<'a>
    let mutable err : exn option = None
    let t = System.Threading.Thread((fun () -> (try r <- f () with e -> err <- Some e)), 1 <<< 29)
    t.Start ()
    t.Join ()
    match err with Some e -> raise e | None -> r

let sw = System.Diagnostics.Stopwatch.StartNew ()
let ws = Workspace()
for path, text in sources do ws.SetFileText path text
let md, errs = onBigStack (fun () -> ws.CaptureProgramLowIR ())
if not (List.isEmpty errs) then
    printfn "emit errors: %d" (List.length errs)
    errs |> List.truncate 20 |> List.iter (fun e -> printfn "   %s" e)
    exit 1
printfn "captured in %dms: %d funcs, %d globals, %d strconsts, %d tids, %d inits, %d fntab"
    sw.ElapsedMilliseconds (List.length md.MFuncs) (List.length md.MGlobals)
    (List.length md.MStrConsts) (List.length md.MTids) (List.length md.MInits)
    (List.length md.MFnTable)

// SPLIT. One 113 MB translation unit compiles serially and cannot be
// optimised without a memory cliff; N units build in parallel and each is a
// few MB. The header carries the shared state as `extern`, so only the first
// unit defines it.
let units =
    match System.Environment.GetCommandLineArgs () |> Array.tryFind (fun a -> a.StartsWith "units=") with
    | Some a -> int (a.Substring 6)
    | None -> 32
let files = Fpp.Backend.CLow.emitModuleFiles md units
let mutable total = 0
for (name, lines) in files do
    let text = String.concat "\n" lines
    total <- total + text.Length
    System.IO.File.WriteAllText (out + "/" + name, text)
printfn "wrote %d files to %s (%.1f MB total)" (List.length files) out (float total / 1048576.0)
for (name, lines) in files |> List.truncate 3 do
    printfn "   %-16s %d lines" name (List.length lines)
