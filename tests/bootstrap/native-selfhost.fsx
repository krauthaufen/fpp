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
/// ONE FIXED DIRECTORY IS A RACE AND A STALE-FILE TRAP. `build.sh` compiles
/// `ls fppmod_*.c`, so whatever is lying there joins the build — a previous
/// run's units, or another run's, written while this one is half done. Two
/// copies of the self-host gate ran concurrently under the job runner and the
/// link came back with 383 undefined `f__blam…` symbols; it read as a
/// miscompile that came and went with the prelude's length.
///
/// `FPP_SELFHOST_OUT` names the directory (the gate sets it); otherwise the
/// default is used and EMPTIED of any previous `fppmod_*` first, so a build
/// can never inherit units it did not emit.
let out =
    let d =
        match System.Environment.GetEnvironmentVariable "FPP_SELFHOST_OUT" with
        | null | "" -> System.IO.Path.Combine (System.IO.Path.GetTempPath (), "fpp-native-selfhost")
        | v -> v
    System.IO.Directory.CreateDirectory d |> ignore
    for f in System.IO.Directory.GetFiles (d, "fppmod_*") do System.IO.File.Delete f
    for f in System.IO.Directory.GetFiles (d, "fppmod.h") do System.IO.File.Delete f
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
// the configuration `fpp build -o x.c` uses
ws.Defines <- [ "NATIVE" ]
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
// THE BUILD SCRIPT IS PART OF THE EMIT. It used to be a file written by hand
// once and left in the fixed output directory, which meant the gate depended
// on a leftover: on any machine that had never run the self-host
// interactively it would have failed with "./build.sh: No such file or
// directory". Generated here, the unit list and the runtime paths cannot
// drift from what was actually emitted.
//
// `ls fppmod_*.c` is deliberate — the emit decides how many units there are —
// and it is safe only because the directory is emptied above and is this
// run's own.
let buildSh =
    String.concat "\n"
        [ "#!/usr/bin/env bash"
          "set -e"
          "root=" + root
          // -O0 IS A GATE DEFAULT, NOT A PERFORMANCE STATEMENT. `-O2` on 114 MB
          // of generated C costs 400 s of gcc against 62 s, to save ~100 s of
          // run time — the wrong trade for a gate and the right one for a
          // measurement. A compiler built here runs 3.6x slower than the same
          // sources at -O2 (144 s against 39.5 s on its own 64k lines), so do
          // not quote a timing taken from a gate build. `OPT=-O2 ./build.sh`.
          "OPT=\"${OPT:--O0}\""
          "JOBS=\"${JOBS:-8}\""
          // THE COLLECTOR IS PART OF THE MEASUREMENT. semi (the default, for
          // the gate) copies the whole heap at every collection and has no
          // inline allocation; mmc is the product collector. `GC=mmc` for a
          // timing — mmc's tracer needs -O2 to build at all.
          "GC=\"${GC:-semi}\""
          "if [ \"$GC\" = mmc ]; then GCF=\"-DGC_NO_BACKGROUND_THREAD=1 -DGC_PARALLEL=0 -DGC_ATTRS=\\\"$root/runtime/gc/api/mmc-attrs.h\\\"\"; RTOPT=-O2; else GCF=\"-DGC_ATTRS=\\\"$root/runtime/gc/api/semi-attrs.h\\\"\"; RTOPT=\"$OPT\"; fi"
          "CF=\"$OPT -w -I. -I$root/runtime -I$root/runtime/gc/api -I$root/runtime/gc/src"
          + " -DNDEBUG -DGC_PRECISE_ROOTS=1 $GCF"
          + " -DGC_EMBEDDER=\\\"$root/runtime/fpprt-embedder.h\\\"\""
          "RCF=\"$(echo \"$CF\" | sed \"s/^$OPT /$RTOPT /\")\""
          "rm -f build.err"
          "ls fppmod_*.c | xargs -P \"$JOBS\" -I{} sh -c \"gcc $CF -c {} -o {}.o 2>>build.err || echo FAILED {} >> build.err\""
          "if grep -q \"error\\|FAILED\" build.err 2>/dev/null; then head -20 build.err; exit 1; fi"
          "gcc $RCF -c \"$root/runtime/fpprt.c\" -o rt_fpprt.o"
          "gcc $RCF -c \"$root/runtime/fpprt-lang.c\" -o rt_lang.o"
          "for f in gc-platform-gnu-linux gc-stack gc-options gc-tracepoint gc-ephemeron gc-finalizer $GC; do"
          "    gcc $RCF -c \"$root/runtime/gc/src/$f.c\" -o \"rt_$f.o\""
          "done"
          "gcc fppmod_*.o rt_*.o -lm -lpthread -o fppself"
          "echo \"linked: $(ls -la fppself | awk '{print $5}') bytes\"" ]
System.IO.File.WriteAllText (out + "/build.sh", buildSh + "\n")
(try System.IO.File.SetUnixFileMode (out + "/build.sh",
        System.IO.UnixFileMode.UserRead ||| System.IO.UnixFileMode.UserWrite
        ||| System.IO.UnixFileMode.UserExecute ||| System.IO.UnixFileMode.GroupRead
        ||| System.IO.UnixFileMode.GroupExecute ||| System.IO.UnixFileMode.OtherRead
        ||| System.IO.UnixFileMode.OtherExecute)
 with _ -> ())
printfn "wrote %d files to %s (%.1f MB total)" (List.length files) out (float total / 1048576.0)
for (name, lines) in files |> List.truncate 3 do
    printfn "   %-16s %d lines" name (List.length lines)
