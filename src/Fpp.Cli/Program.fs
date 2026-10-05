module Fpp.Cli.Program

open Fpp

/// Source is BYTES: every offset the compiler records is a byte offset, and
/// decoding UTF-8 into .NET chars renumbers everything after the first
/// non-ASCII character. Same reader the compiler's own host services use.
let private readSource (path : string) : string =
    System.Text.Encoding.Latin1.GetString (System.IO.File.ReadAllBytes path)

// `fpp check <files>` — batch diagnostics. Deliberately a second thin client
// of the same Workspace the LSP server uses.

/// The prelude snapshot: read before the build, written after a miss.
///
/// ALL of it lives here, in the CLI, and none in the compiler library —
/// `Workspace.fs` is compiled by this compiler, and a host API the
/// self-hosted build does not implement becomes a stub that takes its whole
/// enclosing function with it. File IO there trapped stage-1 at module
/// init, and only the fixpoint noticed.
///
/// The file is keyed by the COMPILER BINARY that wrote it — its path, size
/// and write time. Nothing weaker is honest: the snapshot carries inferred
/// types, so any change to inference invalidates it, and a key over the
/// prelude source alone would hand a rebuilt compiler the previous one's
/// conclusions. A prelude edited under a fixed binary is caught separately,
/// by the source hash inside the snapshot.
///
/// `FPP_NO_PRELUDE_CACHE=1` turns it off; `FPP_CACHE_DIR` moves it.
let mutable private cacheFilePath = ""

/// Where every on-disk cache lives: the prelude snapshots and the native
/// runtime objects. `fpp cache clear` empties it.
let private fppCacheDir () : string =
    match System.Environment.GetEnvironmentVariable "FPP_CACHE_DIR" with
    | null | "" ->
        let bas =
            match System.Environment.GetEnvironmentVariable "XDG_CACHE_HOME" with
            | null | "" ->
                System.IO.Path.Combine (
                    System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile,
                    ".cache")
            | x -> x
        System.IO.Path.Combine (bas, "fpp")
    | d -> d

/// `fpp cache clear`: delete the prelude snapshots and the native runtime
/// builds. Only what this compiler writes there — `prelude-*.sx` and
/// `native-*` — so a cache dir pointed somewhere shared loses nothing else.
let private clearCache () : int =
    let dir = fppCacheDir ()
    if not (System.IO.Directory.Exists dir) then
        printfn "nothing cached (%s does not exist)" dir
        0
    else
        let files = System.IO.Directory.GetFiles (dir, "prelude-*.sx")
        let dirs = System.IO.Directory.GetDirectories (dir, "native-*")
        // the editor's kept incremental chains (see Fpp.Lsp.ChainStore)
        let chains = System.IO.Directory.GetFiles (dir, "chain-*.sx")
        for f in chains do System.IO.File.Delete f
        for f in files do System.IO.File.Delete f
        for d in dirs do System.IO.Directory.Delete (d, true)
        printfn "cleared %s: %d prelude snapshot(s), %d native runtime build(s), %d editor chain(s)" dir files.Length dirs.Length chains.Length
        0

let private preludeCacheFile (defines : string list) : string =
    try
        if System.Environment.GetEnvironmentVariable "FPP_NO_PRELUDE_CACHE" = "1" then ""
        else
            let asm = System.Reflection.Assembly.GetExecutingAssembly().Location
            if isNull asm || asm = "" || not (System.IO.File.Exists asm) then ""
            else
                let fi = System.IO.FileInfo asm
                let stamp = asm + "|" + string fi.Length + "|" + string fi.LastWriteTimeUtc.Ticks
                let dir = fppCacheDir ()
                // the DEFINE SET is part of the key: the prelude preprocesses
                // per target, so a native project and a wasm one have
                // different preludes from the one binary. The source hash
                // inside the snapshot would catch the mix-up, but the two
                // would then overwrite each other forever and never hit.
                System.IO.Path.Combine (
                    dir,
                    "prelude-" + Fpp.PreludeCache.srcHash stamp
                    + "-" + Fpp.PreludeCache.srcHash (String.concat ";" (List.sort defines)) + ".sx")
    with _ -> ""

let private preludeCacheLoad (file : string) : unit =
    try
        Fpp.PreludeCache.wanted <- file <> ""
        if file <> "" && System.IO.File.Exists file then
            Fpp.PreludeCache.input <- System.IO.File.ReadAllText file
    with _ -> ()

/// Called once the DEFINES are known, which is inside the command rather
/// than at startup.
let private preludeCacheBegin (defines : string list) : unit =
    cacheFilePath <- preludeCacheFile defines
    preludeCacheLoad cacheFilePath

/// Through a temp file and MOVED into place: the gate suite runs eight
/// compilers at once against one cache directory, and a reader must never
/// see half a snapshot.
let private preludeCacheStore (file : string) : unit =
    try
        if file <> "" && Fpp.PreludeCache.output <> "" then
            System.IO.Directory.CreateDirectory (System.IO.Path.GetDirectoryName file) |> ignore
            let tmp = file + "." + string (System.Diagnostics.Process.GetCurrentProcess().Id) + ".tmp"
            System.IO.File.WriteAllText (tmp, Fpp.PreludeCache.output)
            System.IO.File.Move (tmp, file, true)
    with _ -> ()

/// A stub names its function's definition as "<path>:<offset>"; the CLI holds
/// the sources, so it is the one place that can turn that into the line and
/// column every other diagnostic prints.
let private atSource (msg : string) : string =
    let i = msg.IndexOf " at "
    if i < 0 then msg
    else
        let rest = msg.Substring (i + 4)
        let j = rest.IndexOf " ("
        let loc = if j < 0 then rest else rest.Substring (0, j)
        let k = loc.LastIndexOf ':'
        if k <= 0 then msg
        else
            let path = loc.Substring (0, k)
            match System.Int32.TryParse (loc.Substring (k + 1)) with
            | true, off when System.IO.File.Exists path ->
                let starts = Fpp.Lines.starts (readSource path)
                let line, col = Fpp.Lines.toLineCol starts off
                msg.Substring (0, i) + " at " + path + ":" + string (line + 1) + ":" + string (col + 1)
                + (if j < 0 then "" else rest.Substring j)
            | _ -> msg

/// The stubs that could actually TRAP. An unstamped template (`EUnknown
/// $class:...`) cannot: every call of a generic class member goes through
/// a stamped copy, and the template survives only as an artifact — so a
/// generic member the program never USES must not fail a strict build.
let private strictStubs (ws : Workspace) : string list =
    ws.EmitWarnings
    |> List.filter (fun w -> w.StartsWith "stubbed " && not (w.Contains "EUnknown $class:"))

let private check (strict : bool) (defines : string list) (files : string list) : int =
    preludeCacheBegin defines
    let ws = Workspace()
    // `check` sees the ORACLE's view of conditional code
    ws.Defines <- "WASM" :: defines
    // argument order is the compile order — exports flow forward
    for f in files do
        ws.SetFileText f (readSource f)
    let mutable errors = 0
    for f in files do
        for d in ws.Diagnostics f do
            errors <- errors + 1
            printfn "%s:%d:%d: error: %s" d.Path (d.Line + 1) (d.Col + 1) d.Message
        // warnings are shown and never fail the check
        for d in ws.Warnings f do
            printfn "%s:%d:%d: warning: %s" d.Path (d.Line + 1) (d.Col + 1) d.Message
    if errors > 0 then 1
    elif not strict then 0
    else
        // --strict: also emit (to memory) and refuse stubs — a function
        // the backend cannot compile traps if reached, and a clean check
        // that hands over a trapping binary was this project's most
        // repeated bug shape
        let _bytes, eerrs = ws.EmitProgramWasmReactor ()
        for e in eerrs do eprintfn "error: %s" e
        let stubs = strictStubs ws
        for st in stubs do eprintfn "error (strict): %s" (atSource st)
        if List.isEmpty eerrs && List.isEmpty stubs then 0 else 1

let private picks (files : string list) : int =
    // every instance selection over concrete arguments, one line each —
    // input for tests/tooling/verify/check-picks.py, which re-derives the
    // winner independently and diffs
    let ws = Workspace()
    ws.RecordPicks ()
    for f in files do
        ws.SetFileText f (readSource f)
    let mutable errors = 0
    for f in files do
        for d in ws.Diagnostics f do
            errors <- errors + 1
            eprintfn "%s:%d:%d: error: %s" d.Path (d.Line + 1) (d.Col + 1) d.Message
    for line in ws.InstancePicks do
        printfn "%s" line
    if errors = 0 then 0 else 1

let private buildLib (out : string) (files : string list) : int =
    let ws = Workspace()
    for f in files do
        ws.SetFileText f (readSource f)
    let lib, errors = ws.BuildLibrary ()
    if not (List.isEmpty errors) then
        for e in errors do eprintfn "error: %s" e
        1
    else
        System.IO.File.WriteAllText(out, lib)
        0

let mutable private linearBackend = false
let mutable private lowirBackend = false

// GC mode emits a module that IMPORTS fpprt's memory + API; link it with the
// fpprt reactor (wasm-merge) and re-encode the result (wasm-tools) so `out` is a
// single runnable file. Tool + reactor locations are env-overridable.
let private mergeGcModule (moduleBytes : byte[]) (out : string) : int =
    let home = System.Environment.GetEnvironmentVariable "HOME"
    let envOr (name : string) (dflt : string) =
        match System.Environment.GetEnvironmentVariable name with
        | null | "" -> dflt
        | p -> p
    // reactor resolution: env override, then the copy SHIPPED beside the
    // fpp binary (mmc — real pinning, the product collector), then the dev
    // checkouts. Semi (the shakeout collector) is an FPP_REACTOR choice.
    let reactor =
        let candidates =
            [ System.Environment.GetEnvironmentVariable "FPP_REACTOR"
              System.IO.Path.Combine (System.AppContext.BaseDirectory, "fpprt_reactor_mmc.wasm")
              home + "/projects/fpp-lowir/tests/tooling/gc/fpprt_reactor_mmc.wasm"
              home + "/projects/fpp-lowir/runtime/build/wasm/fpprt_reactor_mmc.wasm" ]
        match candidates |> List.tryFind (fun c -> not (isNull c) && c <> "" && System.IO.File.Exists c) with
        | Some r -> r
        | None -> home + "/projects/fpp-lowir/tests/tooling/gc/fpprt_reactor_mmc.wasm"
    // the two wasm tools: env override, then the copies SHIPPED in `tools/`
    // beside the fpp binary (the editor extension bundles them), then the
    // dev locations, then PATH
    let exeName (n : string) = if System.OperatingSystem.IsWindows () then n + ".exe" else n
    let tool (envName : string) (name : string) (devPath : string) =
        match System.Environment.GetEnvironmentVariable envName with
        | null | "" ->
            let shipped = System.IO.Path.Combine (System.AppContext.BaseDirectory, "tools", exeName name)
            if System.IO.File.Exists shipped then shipped
            elif devPath <> "" && System.IO.File.Exists devPath then devPath
            else exeName name
        | p -> p
    let wasmMerge = tool "FPP_WASM_MERGE" "wasm-merge" (home + "/emsdk/upstream/bin/wasm-merge")
    let wasmTools = tool "FPP_WASM_TOOLS" "wasm-tools" ""
    let tmp = System.IO.Path.GetTempPath() + System.IO.Path.GetRandomFileName()
    let modWasm = tmp + ".mod.wasm"
    let wat = tmp + ".merged.wat"
    System.IO.File.WriteAllBytes(modWasm, moduleBytes)
    let run (exe : string) (args : string list) : int =
        let psi = System.Diagnostics.ProcessStartInfo(exe)
        for a in args do psi.ArgumentList.Add a
        psi.UseShellExecute <- false
        // a missing tool is a message, not a .NET stack trace
        try
            use p = System.Diagnostics.Process.Start psi
            p.WaitForExit()
            p.ExitCode
        with :? System.ComponentModel.Win32Exception ->
            eprintfn "error: could not start '%s' — it is part of the build (bundled with the editor extension; or install it and put it on PATH)" exe
            127
    let timing = System.Environment.GetEnvironmentVariable "FPP_TIME" = "1"
    let clk = System.Diagnostics.Stopwatch.StartNew ()
    let r1 = run wasmMerge [ "-all"; reactor; "fpprt"; modWasm; "mutator"; "-S"; "-o"; wat ]
    if timing then eprintfn "TIME %-14s %6d ms" "wasm-merge" clk.ElapsedMilliseconds
    clk.Restart ()
    if r1 <> 0 then (eprintfn "error: wasm-merge failed (is %s present? set FPP_WASM_MERGE / FPP_REACTOR)" wasmMerge; 1)
    else
        let r2 = run wasmTools [ "parse"; wat; "-o"; out ]
        if timing then eprintfn "TIME %-14s %6d ms" "wasm-tools" clk.ElapsedMilliseconds
        (try System.IO.File.Delete modWasm; System.IO.File.Delete wat with _ -> ())
        if r2 <> 0 then (eprintfn "error: wasm-tools parse failed (set FPP_WASM_TOOLS)"; 1) else 0

/// external generator commands from the last `openProject`, registered onto
/// the workspace by `build` — the CLI flattens a project to a file list, so
/// this rides beside it (name, command, working directory)
let mutable private pendingGenerators : (string * string * string) list = []
/// the browser side of the build: `js` modules and assets from the project,
/// its packages and the `--js`/`--asset` flags; `--web` asks for app.mjs
/// even when nothing contributed JavaScript
let mutable private webJs : string list = []
let mutable private webAssets : string list = []
let mutable private webForce = false

let private build (strict : bool) (defines : string list) (out : string) (files : string list) : int =
    preludeCacheBegin defines
    let ws = Workspace()
    // the target IS the configuration: `#if WASM` code exists only in wasm
    // builds, `#if NATIVE` only in C builds — nothing compiles to a trap
    ws.Defines <- (if out.EndsWith ".c" then "NATIVE" else "WASM") :: defines
    for gname, cmd, workDir in pendingGenerators do
        ws.AddCommandGenerator (gname, cmd, workDir)
    let libs = files |> List.filter (fun f -> f.EndsWith ".fppir")
    let srcs = files |> List.filter (fun f -> not (f.EndsWith ".fppir"))
    for l in libs do
        ws.AddLibrary l (readSource l)
    for f in srcs do
        ws.SetFileText f (readSource f)
    // --strict: a stub is a function that TRAPS if reached. Warning and
    // handing over the binary anyway is right for the porting workflow
    // (unreached surface stubs are routine there) and wrong for a program
    // someone intends to ship — this flag draws that line.
    let strictBlocked () : bool =
        let stubs = strictStubs ws
        if strict && not (List.isEmpty stubs) then
            for s in stubs do eprintfn "error (strict): %s" (atSource s)
            eprintfn "error (strict): %d function(s) would trap if reached" (List.length stubs)
            true
        else false
    // an `-o something.c` selects the C backend (fpprt runtime); anything
    // else is the wasm module
    if out.EndsWith ".c" then
        let text, errors = ws.EmitProgramC ()
        if not (List.isEmpty errors) then
            for e in errors |> List.distinct do eprintfn "error: %s" e
            1
        elif strictBlocked () then 1
        else
            System.IO.File.WriteAllText(out, text)
            0
    else
        // the wasm-LINEAR module, no C compiler in the path. `--lowir`
        // additionally routes supported functions through the shared
        // LowIR (Core/LowIR.fs) rather than the hand-lowering.
        let bytes, errors = ws.EmitProgramWasmLinearWith lowirBackend
        if not (List.isEmpty errors) then
            for e in errors |> List.distinct do eprintfn "error: %s" e
            1
        elif strictBlocked () then 1
        elif Fpp.Backend.WasmLin.gc then
            mergeGcModule bytes out
        else
            System.IO.File.WriteAllBytes(out, bytes)
            0

// `fpp exe` — a platform executable. The module is compiled to machine code at
// BUILD time and linked into a launcher that embeds wasmtime, so the result
// runs like any other program: no runtime to install, and nothing to compile
// when it starts.

/// Where the wasmtime C API lives. It is a separate download from the CLI, so
/// the path is configuration rather than a guess.
let private capiRoot () : string option =
    match System.Environment.GetEnvironmentVariable "FPP_WASMTIME_CAPI" with
    | null | "" ->
        let home = System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile
        let guess = System.IO.Path.Combine (home, ".wasmtime", "c-api")
        if System.IO.Directory.Exists (System.IO.Path.Combine (guess, "include")) then Some guess else None
    | p -> Some p

let private run (exe : string) (args : string list) : int * string =
    let psi = System.Diagnostics.ProcessStartInfo (exe)
    for a in args do psi.ArgumentList.Add a
    psi.RedirectStandardError <- true
    psi.RedirectStandardOutput <- true
    use p = System.Diagnostics.Process.Start psi
    let err = p.StandardError.ReadToEnd ()
    let out = p.StandardOutput.ReadToEnd ()
    p.WaitForExit ()
    p.ExitCode, (out + err)

/// the module's bytes as a C array the launcher links against
let private moduleData (bytes : byte[]) : string =
    let sb = System.Text.StringBuilder ()
    sb.Append("const unsigned char FPP_MODULE[] = {\n") |> ignore
    bytes
    |> Array.iteri (fun i b ->
        sb.Append(string (int b)).Append(',') |> ignore
        if i % 20 = 19 then sb.Append('\n') |> ignore)
    sb.Append("};\nconst unsigned int FPP_MODULE_LEN = ") |> ignore
    sb.Append(bytes.Length).Append(";\n") |> ignore
    sb.ToString ()

/// `build`, then the browser output beside a wasm one: app.wasm -> app.mjs
/// when any project, package or flag contributed JavaScript or assets (or
/// `--web`). A C or native build has no browser side.
let private buildWeb (strict : bool) (defines : string list) (out : string) (files : string list) (minify : bool) : int =
    let rc = build strict defines out files
    if rc <> 0 || out.EndsWith ".c" || not (webForce || not (List.isEmpty webJs) || not (List.isEmpty webAssets)) then rc
    elif Web.emitApp out webJs webAssets minify then 0
    else 1

let private buildExe (out : string) (files : string list) : int =
    match capiRoot () with
    | None ->
        eprintfn "error: the wasmtime C API is needed to link an executable."
        eprintfn "  download the `c-api` archive for your platform from"
        eprintfn "  https://github.com/bytecodealliance/wasmtime/releases and either"
        eprintfn "  unpack it to ~/.wasmtime/c-api or set FPP_WASMTIME_CAPI to it."
        1
    | Some capi ->
    let here = System.IO.Path.GetDirectoryName (System.Reflection.Assembly.GetExecutingAssembly().Location)
    let native = System.IO.Path.Combine (here, "native")
    let launcher = System.IO.Path.Combine (native, "launcher.c")
    let aot = System.IO.Path.Combine (native, "aot.c")
    if not (System.IO.File.Exists launcher) then
        eprintfn "error: launcher sources are missing from %s" native
        1
    else
    let ws = Workspace()
    ws.Defines <- [ "WASM" ]
    let libs = files |> List.filter (fun f -> f.EndsWith ".fppir")
    let srcs = files |> List.filter (fun f -> not (f.EndsWith ".fppir"))
    for l in libs do ws.AddLibrary l (readSource l)
    for f in srcs do ws.SetFileText f (readSource f)
    let bytes, errors = ws.EmitProgramWasmReactor ()
    if not (List.isEmpty errors) then
        for e in errors do eprintfn "error: %s" e
        1
    else
    let tmp = System.IO.Path.Combine (System.IO.Path.GetTempPath (), "fpp-exe-" + string (System.Diagnostics.Process.GetCurrentProcess().Id))
    System.IO.Directory.CreateDirectory tmp |> ignore
    let wasmPath = System.IO.Path.Combine (tmp, "module.wasm")
    let cwasmPath = System.IO.Path.Combine (tmp, "module.cwasm")
    let dataPath = System.IO.Path.Combine (tmp, "module_data.c")
    let aotExe = System.IO.Path.Combine (tmp, "fppaot")
    if mergeGcModule bytes wasmPath <> 0 then 1
    else
    let inc = "-I" + System.IO.Path.Combine (capi, "include")
    let lib = System.IO.Path.Combine (capi, "lib", "libwasmtime.a")
    // 1. a helper that compiles the module with the SAME engine settings the
    //    launcher uses — a precompiled module only loads into an engine
    //    configured exactly like the one that produced it
    let rc1, log1 = run "gcc" [ "-O2"; "-o"; aotExe; aot; inc; lib; "-lpthread"; "-ldl"; "-lm" ]
    if rc1 <> 0 then eprintfn "error: building the precompiler failed:\n%s" log1; 1
    else
    let rc2, log2 = run aotExe [ wasmPath; cwasmPath ]
    if rc2 <> 0 then eprintfn "error: precompiling failed:\n%s" log2; 1
    else
    System.IO.File.WriteAllText (dataPath, moduleData (System.IO.File.ReadAllBytes cwasmPath))
    let rc3, log3 =
        run "gcc" [ "-O2"; "-DFPP_PRECOMPILED"; "-o"; out; launcher; dataPath; inc; lib; "-lpthread"; "-ldl"; "-lm" ]
    if rc3 <> 0 then eprintfn "error: linking failed:\n%s" log3; 1
    else
        try System.IO.Directory.Delete (tmp, true) with _ -> ()
        0

/// The fpprt runtime's sources: `FPP_RUNTIME`, or the `runtime/` directory of
/// the checkout this CLI was built in (walking up from the binary).
let private runtimeRoot () : string option =
    let ok (d : string) = System.IO.File.Exists (System.IO.Path.Combine (d, "fpprt.c"))
    match System.Environment.GetEnvironmentVariable "FPP_RUNTIME" with
    | null | "" ->
        let mutable dir = System.IO.Path.GetDirectoryName (System.Reflection.Assembly.GetExecutingAssembly().Location)
        let mutable found : string option = None
        while found.IsNone && not (isNull dir) do
            let cand = System.IO.Path.Combine (dir, "runtime")
            if ok cand then found <- Some cand
            dir <- System.IO.Path.GetDirectoryName dir
        found
    | d -> if ok d then Some d else None

/// `fpp native -o prog <file>...` — the program as a NATIVE executable: the
/// C backend's output compiled and linked against fpprt. The gates assembled
/// this command by hand; a user had to as well, collector flags included.
///
/// The collector is a build choice (`FPP_NATIVE_GC`): mmc by default — real
/// threads, per-object pinning, the inline allocation fast path — or semi, the
/// copying shakeout collector. The runtime's objects are compiled once per
/// (runtime sources, collector, flags) into `~/.cache/fpp/native-<key>`.
let private buildNative (strict : bool) (out : string) (files : string list) : int =
    match runtimeRoot () with
    | None ->
        eprintfn "error: the fpprt runtime sources were not found — set FPP_RUNTIME to the runtime/ directory"
        1
    | Some rt ->
    let tmp = System.IO.Path.Combine (System.IO.Path.GetTempPath (), "fpp-native-" + string (System.Diagnostics.Process.GetCurrentProcess().Id))
    System.IO.Directory.CreateDirectory tmp |> ignore
    let cPath = System.IO.Path.Combine (tmp, "program.c")
    if build strict [] cPath files <> 0 then 1
    else
    let cc = match System.Environment.GetEnvironmentVariable "FPP_CC" with null | "" -> "cc" | v -> v
    let opt = match System.Environment.GetEnvironmentVariable "FPP_NATIVE_OPT" with null | "" -> "-O2" | v -> v
    let gcName = match System.Environment.GetEnvironmentVariable "FPP_NATIVE_GC" with null | "" -> "mmc" | v -> v
    let gcFlags =
        match gcName with
        | "semi" -> Some [ "-DGC_ATTRS=\"" + System.IO.Path.Combine (rt, "gc/api/semi-attrs.h") + "\"" ]
        | "mmc" ->
            // mmc's tracer is always_inline through an indirect callee, which
            // only resolves with optimisation on: never build it below -O2
            Some [ "-DGC_NO_BACKGROUND_THREAD=1"; "-DGC_PARALLEL=0"
                   "-DGC_ATTRS=\"" + System.IO.Path.Combine (rt, "gc/api/mmc-attrs.h") + "\"" ]
        | _ -> None
    match gcFlags with
    | None -> eprintfn "error: FPP_NATIVE_GC must be mmc or semi (got %s)" gcName; 1
    | Some gcFlags ->
    let common =
        [ "-w"; "-I" + rt; "-I" + System.IO.Path.Combine (rt, "gc/api"); "-I" + System.IO.Path.Combine (rt, "gc/src")
          "-DNDEBUG"; "-DGC_PRECISE_ROOTS=1"
          "-DGC_EMBEDDER=\"" + System.IO.Path.Combine (rt, "fpprt-embedder.h") + "\"" ] @ gcFlags
    let rtSrcs =
        [ "fpprt.c"; "fpprt-lang.c"; "gc/src/gc-platform-gnu-linux.c"; "gc/src/gc-stack.c"
          "gc/src/gc-options.c"; "gc/src/gc-tracepoint.c"; "gc/src/gc-ephemeron.c"
          "gc/src/gc-finalizer.c"; "gc/src/" + gcName + ".c" ]
        |> List.map (fun f -> System.IO.Path.Combine (rt, f))
    let rtOpt = if gcName = "mmc" then "-O2" else opt
    // the runtime cache: keyed by every input that changes its objects
    let key =
        let sb = System.Text.StringBuilder ()
        sb.Append(cc).Append(rtOpt).Append(String.concat " " common) |> ignore
        for f in rtSrcs do sb.Append(f).Append(System.IO.File.GetLastWriteTimeUtc(f).Ticks) |> ignore
        for h in System.IO.Directory.GetFiles (rt, "*.h") do sb.Append(h).Append(System.IO.File.GetLastWriteTimeUtc(h).Ticks) |> ignore
        let bytes = System.Security.Cryptography.SHA256.HashData (System.Text.Encoding.UTF8.GetBytes (sb.ToString ()))
        System.Convert.ToHexString(bytes).Substring (0, 16)
    let cache = System.IO.Path.Combine (fppCacheDir (), "native-" + gcName + "-" + key)
    System.IO.Directory.CreateDirectory cache |> ignore
    let objs = rtSrcs |> List.map (fun f -> System.IO.Path.Combine (cache, System.IO.Path.GetFileNameWithoutExtension f + ".o"))
    let failed =
        List.zip rtSrcs objs
        |> List.tryPick (fun (src, o) ->
            if System.IO.File.Exists o then None
            else
                let partial = o + ".tmp"
                let rc, log = run cc ([ rtOpt; "-c"; src; "-o"; partial ] @ common)
                if rc <> 0 then Some log
                else System.IO.File.Move (partial, o, true); None)
    match failed with
    | Some log -> eprintfn "error: compiling the runtime failed:\n%s" log; 1
    | None ->
    let rc, log = run cc ([ opt; cPath; "-o"; out ] @ common @ objs @ [ "-lm"; "-lpthread" ])
    if rc <> 0 then eprintfn "error: compiling the program failed:\n%s" log; 1
    else
        try System.IO.Directory.Delete (tmp, true) with _ -> ()
        0

/// A project names its sources in compile order and its output, so `check`
/// and `build` take one argument instead of a hand-ordered file list.
/// Returns None once it has reported a bad manifest.
// ---- packages -------------------------------------------------------------
// A registry is a directory or a static http(s) base:
//   <base>/<name>/versions              one semver per line
//   <base>/<name>/<name>-<v>.fpkg       the archive (zip: fpkg manifest + fppirs)
// The cache is ~/.fpp/pkg/<name>/<version>/, the archive extracted.
// `fpp restore` solves against the registries and writes fpp.lock next to
// the project; build/check consume the LOCK and the CACHE only — the
// network is touched by restore alone.

let private cacheRoot () : string =
    let home = System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile
    System.IO.Path.Combine (home, ".fpp", "pkg")

let private cacheDir (name : string) (v : string) : string =
    System.IO.Path.Combine (cacheRoot (), name, v)

let private isUrl (s : string) = s.StartsWith "http://" || s.StartsWith "https://"

let private http = lazy (new System.Net.Http.HttpClient ())

/// registry read: None on a miss (a package absent from one registry may
/// live in the next)
let private regFetch (reg : string) (rel : string) : byte[] option =
    if isUrl reg then
        try
            let url = reg.TrimEnd '/' + "/" + rel
            let resp = http.Value.GetAsync(url).Result
            if resp.IsSuccessStatusCode then Some (resp.Content.ReadAsByteArrayAsync().Result)
            else None
        with _ -> None
    else
        let p = System.IO.Path.Combine (reg, rel.Replace ("/", string System.IO.Path.DirectorySeparatorChar))
        if System.IO.File.Exists p then Some (System.IO.File.ReadAllBytes p) else None

let private fpkgFile (name : string) (v : string) = name + "-" + v + ".fpkg"

/// Pull one package version into the cache (idempotent). Returns its
/// manifest, or the error.
let private fetchToCache (regs : string list) (name : string) (v : string) : Result<Pkg.PkgManifest, string> =
    let dir = cacheDir name v
    let manifestPath = System.IO.Path.Combine (dir, "fpkg")
    let fetched =
        if System.IO.File.Exists manifestPath then Ok ()
        else
            match regs |> List.tryPick (fun r -> regFetch r (name + "/" + fpkgFile name v)) with
            | None -> Error ("package " + name + " " + v + " is in no registry")
            | Some bytes ->
                let tmp = System.IO.Path.GetTempFileName ()
                System.IO.File.WriteAllBytes (tmp, bytes)
                System.IO.Directory.CreateDirectory dir |> ignore
                System.IO.Compression.ZipFile.ExtractToDirectory (tmp, dir, true)
                System.IO.File.Delete tmp
                Ok ()
    match fetched with
    | Error e -> Error e
    | Ok () ->
        if System.IO.File.Exists manifestPath then
            Pkg.parseManifest (System.IO.File.ReadAllText manifestPath)
        else Error ("package " + name + " " + v + ": archive carries no fpkg manifest")

/// Build the solver's universe by walking out from the roots: versions
/// list per name, then each candidate version's own requires (read from
/// its cached archive — fetching it is how its edges become known).
let private buildUniverse (regs : string list) (roots : (string * Pkg.Range) list) : Result<Pkg.Universe, string> =
    let u = Pkg.newUniverse ()
    let seen = System.Collections.Generic.HashSet<string> ()
    let queue = System.Collections.Generic.Queue<string> ()
    for n, _ in roots do
        if seen.Add n then queue.Enqueue n
    let mutable err = ""
    while err = "" && queue.Count > 0 do
        let name = queue.Dequeue ()
        match regs |> List.tryPick (fun r -> regFetch r (name + "/versions")) with
        | None -> err <- "no registry knows package " + name
        | Some bytes ->
            let text = System.Text.Encoding.UTF8.GetString bytes
            let versions =
                text.Replace("\r\n", "\n").Split '\n'
                |> Array.toList
                |> List.map (fun l -> l.Trim ())
                |> List.filter (fun l -> l <> "" && not (l.StartsWith "#"))
                |> List.choose Pkg.parseVersion
            Fpp.Prelude.dictSet u.Versions name versions
            for v in versions do
                if err = "" then
                    match fetchToCache regs name (Pkg.versionString v) with
                    | Error e -> err <- e
                    | Ok m ->
                        Fpp.Prelude.dictSet u.Requires (name, Pkg.versionString v) m.Requires
                        for dn, _ in m.Requires do
                            if seen.Add dn then queue.Enqueue dn
    if err = "" then Ok u else Error err

let private lockPath (projPath : string) : string =
    System.IO.Path.Combine (System.IO.Path.GetDirectoryName projPath, "fpp.lock")

let private readLock (path : string) : (string * string) list =
    if System.IO.File.Exists path then
        System.IO.File.ReadAllLines path
        |> Array.toList
        |> List.choose (fun l ->
            match l.Trim().Split ' ' |> Array.toList |> List.filter (fun p -> p <> "") with
            | [ "package"; n; v ] -> Some (n, v)
            | _ -> None)
    else []

/// The lock's picks as flavor-correct fppir paths, dependency order.
/// Errors rather than guessing when the lock is missing, stale against
/// the manifest, or names something not cached.
let private lockedLibs (proj : Project.Project) (flavor : string) : Result<string list, string> =
    if List.isEmpty proj.Packages then Ok []
    else
        let lp = lockPath proj.Path
        let locked = readLock lp
        if List.isEmpty locked then Error ("project uses packages but has no lock — run: fpp restore " + proj.Path)
        else
            let ranges = proj.Packages |> List.map (fun (n, r) -> n, (Pkg.parseRange r).Value)
            let stale =
                ranges |> List.tryPick (fun (n, r) ->
                    match locked |> List.tryFind (fun (ln, _) -> ln = n) with
                    | None -> Some (n + " is not in fpp.lock")
                    | Some (_, lv) ->
                        match Pkg.parseVersion lv with
                        | Some v when Pkg.satisfies r v -> None
                        | _ -> Some (n + " " + lv + " no longer satisfies " + r.String))
            match stale with
            | Some s -> Error ("fpp.lock is stale (" + s + ") — run: fpp restore " + proj.Path)
            | None ->
                let mutable err = ""
                let libs =
                    locked |> List.map (fun (n, v) ->
                        let dir = cacheDir n v
                        let mp = System.IO.Path.Combine (dir, "fpkg")
                        if not (System.IO.File.Exists mp) then
                            err <- "package " + n + " " + v + " is not cached — run: fpp restore " + proj.Path
                            ""
                        else
                            match Pkg.parseManifest (System.IO.File.ReadAllText mp) with
                            | Error e -> err <- n + " " + v + ": " + e; ""
                            | Ok m ->
                                match m.Libs |> List.tryFind (fun (f, _) -> f = flavor) with
                                | Some (_, file) -> System.IO.Path.Combine (dir, file)
                                | None ->
                                    err <- "package " + n + " " + v + " has no " + flavor + " flavor"
                                    ""
                    )
                if err <> "" then Error err else Ok libs

/// The browser side of the locked packages: their `js` entries and assets,
/// absolute in the package cache. Read only for a browser build, after
/// `lockedLibs` has vouched for the lock.
let private lockedWeb (proj : Project.Project) : string list * string list =
    if List.isEmpty proj.Packages then [], []
    else
        let picks =
            readLock (lockPath proj.Path)
            |> List.choose (fun (n, v) ->
                let dir = cacheDir n v
                let mp = System.IO.Path.Combine (dir, "fpkg")
                if not (System.IO.File.Exists mp) then None
                else
                    match Pkg.parseManifest (System.IO.File.ReadAllText mp) with
                    | Ok m -> Some (dir, m)
                    | Error _ -> None)
        (picks |> List.collect (fun (dir, m) -> m.Js |> List.map (fun f -> System.IO.Path.Combine (dir, f)))),
        (picks |> List.collect (fun (dir, m) -> m.Assets |> List.map (fun f -> System.IO.Path.Combine (dir, f))))

let private restore (projPath : string) : int =
    let r = Project.read projPath
    if not (List.isEmpty r.Errors) then
        for line, msg in r.Errors do eprintfn "%s:%d: error: %s" projPath line msg
        1
    elif List.isEmpty r.Loaded.Packages then
        printfn "nothing to restore: project declares no packages"
        0
    elif List.isEmpty r.Loaded.Registries then
        eprintfn "error: project declares packages but no `registry`"
        1
    else
        let roots = r.Loaded.Packages |> List.map (fun (n, rg) -> n, (Pkg.parseRange rg).Value)
        match buildUniverse r.Loaded.Registries roots with
        | Error e -> eprintfn "error: %s" e; 1
        | Ok u ->
            match Pkg.solve u roots with
            | Error e -> eprintfn "error: %s" e; 1
            | Ok sol ->
                let lines =
                    [ "# generated by fpp restore — do not edit" ]
                    @ (sol.Picks |> List.map (fun (n, v) -> "package " + n + " " + Pkg.versionString v))
                System.IO.File.WriteAllText (lockPath projPath, String.concat "\n" lines + "\n")
                for n, v in sol.Picks do printfn "%s %s" n (Pkg.versionString v)
                0

let private pack (projPath : string) (out : string) : int =
    let r = Project.read projPath
    if not (List.isEmpty r.Errors) then
        for line, msg in r.Errors do eprintfn "%s:%d: error: %s" projPath line msg
        1
    elif r.Loaded.Version = "" then
        eprintfn "error: `fpp pack` needs a `version` line in the project"
        1
    else
        let p = r.Loaded
        let tmp = System.IO.Path.Combine (System.IO.Path.GetTempPath (), "fpp-pack-" + string (System.Diagnostics.Process.GetCurrentProcess().Id))
        if System.IO.Directory.Exists tmp then System.IO.Directory.Delete (tmp, true)
        System.IO.Directory.CreateDirectory tmp |> ignore
        let mutable failed = false
        let libLines = Fpp.Prelude.vecNew<string * string> ()
        for flavor, define in [ "wasm", "WASM"; "native", "NATIVE" ] do
            if not failed then
                match lockedLibs p flavor with
                | Error e -> eprintfn "error: %s" e; failed <- true
                | Ok deps ->
                    let ws = Workspace()
                    ws.Defines <- define :: p.Defines
                    for l in deps @ p.Libs do
                        ws.AddLibrary l (readSource l)
                    for f in p.Sources do
                        ws.SetFileText f (readSource f)
                    let lib, errors = ws.BuildLibrary ()
                    if not (List.isEmpty errors) then
                        for e in errors do eprintfn "error (%s): %s" flavor e
                        failed <- true
                    else
                        let file = p.Name + "-" + flavor + ".fppir"
                        System.IO.File.WriteAllText (System.IO.Path.Combine (tmp, file), lib)
                        Fpp.Prelude.vecAdd libLines (flavor, file)
        // the browser side: each `js` entry with every module it imports, and
        // the assets, under web/ at their project-relative paths — a relative
        // import inside the package must still resolve after unpacking
        let projDir = System.IO.Path.GetDirectoryName p.Path
        let inPkg (f : string) = "web/" + (System.IO.Path.GetRelativePath (projDir, f)).Replace ('\\', '/')
        let place (f : string) =
            let rel = System.IO.Path.GetRelativePath (projDir, f)
            if rel.StartsWith ".." || System.IO.Path.IsPathRooted rel then
                eprintfn "error: %s is outside the project directory — a package can only carry its own files" f
                failed <- true
            elif System.IO.File.Exists f then
                let t = System.IO.Path.Combine (tmp, inPkg f)
                System.IO.Directory.CreateDirectory (System.IO.Path.GetDirectoryName t) |> ignore
                System.IO.File.Copy (f, t, true)
            elif System.IO.Directory.Exists f then
                for g in System.IO.Directory.GetFiles (f, "*", System.IO.SearchOption.AllDirectories) do
                    let t = System.IO.Path.Combine (tmp, inPkg g)
                    System.IO.Directory.CreateDirectory (System.IO.Path.GetDirectoryName t) |> ignore
                    System.IO.File.Copy (g, t, true)
            else
                eprintfn "error: %s does not exist" f
                failed <- true
        if not failed then
            for e in p.Js do
                for f in Web.jsClosure e do place f
            for a in p.Assets do place a
        if failed then 1
        else
            let manifest : Pkg.PkgManifest =
                { Name = p.Name
                  Version = (Pkg.parseVersion p.Version).Value
                  Requires = p.Packages |> List.map (fun (n, rg) -> n, (Pkg.parseRange rg).Value)
                  Libs = Fpp.Prelude.vecToList libLines
                  Js = p.Js |> List.map inPkg
                  Assets = p.Assets |> List.map inPkg }
            System.IO.File.WriteAllText (System.IO.Path.Combine (tmp, "fpkg"), Pkg.manifestText manifest)
            if System.IO.File.Exists out then System.IO.File.Delete out
            System.IO.Compression.ZipFile.CreateFromDirectory (tmp, out)
            System.IO.Directory.Delete (tmp, true)
            printfn "packed %s %s -> %s" p.Name p.Version out
            0

/// the manifest out of an archive — name and version live there
let private fpkgManifest (fpkg : string) : Result<Pkg.PkgManifest, string> =
    use z = System.IO.Compression.ZipFile.OpenRead fpkg
    let entry = z.Entries |> Seq.tryFind (fun e -> e.FullName = "fpkg")
    match entry with
    | None -> Error (fpkg + " carries no fpkg manifest")
    | Some e ->
        let rd = new System.IO.StreamReader (e.Open ())
        let text = rd.ReadToEnd ()
        rd.Dispose ()
        Pkg.parseManifest text

let private publish (fpkg : string) (reg : string) : int =
    match fpkgManifest fpkg with
    | Error e -> eprintfn "error: %s" e; 1
    | Ok m ->
            let v = Pkg.versionString m.Version
            if isUrl reg then
                // a writable static host (PUT): the archive, then the
                // refreshed versions file
                let baseUrl = reg.TrimEnd '/' + "/" + m.Name
                let put (rel : string) (bytes : byte[]) : bool =
                    let resp = http.Value.PutAsync(baseUrl + "/" + rel, new System.Net.Http.ByteArrayContent (bytes)).Result
                    resp.IsSuccessStatusCode
                let existing =
                    match regFetch reg (m.Name + "/versions") with
                    | Some b -> System.Text.Encoding.UTF8.GetString b
                    | None -> ""
                let versions =
                    (existing.Replace("\r\n", "\n").Split '\n'
                     |> Array.toList |> List.map (fun l -> l.Trim ()) |> List.filter (fun l -> l <> ""))
                    @ [ v ] |> List.distinct
                if put (fpkgFile m.Name v) (System.IO.File.ReadAllBytes fpkg)
                   && put "versions" (System.Text.Encoding.UTF8.GetBytes (String.concat "\n" versions + "\n")) then
                    printfn "published %s %s -> %s" m.Name v reg
                    0
                else
                    eprintfn "error: the registry refused the upload (PUT %s)" baseUrl
                    1
            else
                let dir = System.IO.Path.Combine (reg, m.Name)
                System.IO.Directory.CreateDirectory dir |> ignore
                System.IO.File.Copy (fpkg, System.IO.Path.Combine (dir, fpkgFile m.Name v), true)
                let vf = System.IO.Path.Combine (dir, "versions")
                let existing = if System.IO.File.Exists vf then System.IO.File.ReadAllLines vf |> Array.toList else []
                let versions = (existing |> List.map (fun l -> l.Trim ()) |> List.filter (fun l -> l <> "")) @ [ v ] |> List.distinct
                System.IO.File.WriteAllLines (vf, Array.ofList versions)
                printfn "published %s %s -> %s" m.Name v reg
                0

let private openProject (proj : string) : (string list * string * string list) option =
    let r = Project.read proj
    if not (List.isEmpty r.Errors) then
        for line, msg in r.Errors do eprintfn "%s:%d: error: %s" proj line msg
        None
    else
        let dir = System.IO.Path.GetDirectoryName r.Loaded.Path
        let out = System.IO.Path.Combine (dir, r.Loaded.Out)
        // package dependencies join ahead of explicit libs, in solved
        // dependency order, at the flavor the OUT selects
        let flavor = if out.EndsWith ".c" then "native" else "wasm"
        match lockedLibs r.Loaded flavor with
        | Error e ->
            eprintfn "error: %s" e
            None
        | Ok pkgLibs ->
            pendingGenerators <-
                r.Loaded.Generators
                |> List.mapi (fun i cmd ->
                    let first = (cmd.Split ' ').[0]
                    let j = first.LastIndexOf '/'
                    let gname = (if j >= 0 then first.Substring (j + 1) else first) + (if i = 0 then "" else string i)
                    gname, cmd, dir)
            let pkgJs, pkgAssets = if flavor = "wasm" then lockedWeb r.Loaded else [], []
            webJs <- webJs @ pkgJs @ r.Loaded.Js
            webAssets <- webAssets @ pkgAssets @ r.Loaded.Assets
            Some (pkgLibs @ r.Loaded.Libs @ r.Loaded.Sources, out, r.Loaded.Defines)

let private isProject (f : string) = f.EndsWith Project.extension

/// The single project in this directory, opened. `dev` and `bundle` take no
/// project argument, so this is where "the project here" is decided.
let private webProject (dir : string) =
    match System.IO.Directory.GetFiles (dir, "*" + Project.extension) |> Array.sortBy id |> Array.tryHead with
    | Some proj ->
        (match openProject proj with
         | Some (files, out, defs) -> Some (proj, files, out, defs)
         | None -> None)
    | None -> None

let private realMain (argv : string[]) : int =
    let argl0 = List.ofArray argv
    let strict = argl0 |> List.exists (fun a -> a = "--strict")
    // BACKEND SELECTION. The DEFAULT is wasm-linear with the fpprt/Whippet
    // reactor as its collector (wasm-merge at link time): the configuration
    // that self-hosts byte-exactly, runs every browser leg, and carries
    // deterministic cleanup. `--linear` is the standalone bump-allocator
    // module (no collector — emitter debugging and short-lived programs
    // only); `--gc` is the default spelled out. (`--wasmgc` named the
    // wasm-GC backend, which is gone.)
    let standalone = argl0 |> List.exists (fun a -> a = "--linear" || a = "--lowir")
    let useGc = not standalone || argl0 |> List.exists (fun a -> a = "--gc")
    Fpp.Backend.WasmLin.gc <- useGc
    lowirBackend <- (argl0 |> List.exists (fun a -> a = "--lowir")) || useGc
    linearBackend <- standalone || useGc
    // `--js <module>` / `--asset <file>` (repeatable) and `--web`: the browser
    // side of a FILE-LIST build, which has no project to declare it
    let rec webFlags (args : string list) : string list =
        match args with
        | "--js" :: f :: rest -> webJs <- webJs @ [ System.IO.Path.GetFullPath f ]; webFlags rest
        | "--asset" :: f :: rest -> webAssets <- webAssets @ [ System.IO.Path.GetFullPath f ]; webFlags rest
        | "--web" :: rest -> webForce <- true; webFlags rest
        | a :: rest -> a :: webFlags rest
        | [] -> []
    let argl1 = webFlags argl0
    let rc =
        match argl1 |> List.filter (fun a -> a <> "--strict" && a <> "--linear" && a <> "--lowir" && a <> "--gc") with
        | [ "check"; proj ] when isProject proj ->
            (match openProject proj with
             | Some (files, _, defs) -> check strict defs files
             | None -> 1)
        | [ "build"; proj ] when isProject proj ->
            (match openProject proj with
             | Some (files, out, defs) -> buildWeb strict defs out files false
             | None -> 1)
        | [ "build"; proj; "-o"; out ] when isProject proj ->
            (match openProject proj with
             | Some (files, _, defs) -> buildWeb strict defs out files false
             | None -> 1)
        | "check" :: files when not (List.isEmpty files) -> check strict [] files
        | "picks" :: files when not (List.isEmpty files) -> picks files
        | "build" :: "-o" :: out :: files when not (List.isEmpty files) -> buildWeb strict [] out files false
        | "lib" :: "-o" :: out :: files when not (List.isEmpty files) -> buildLib out files
        | [ "pack"; proj; "-o"; out ] when isProject proj -> pack proj out
        | [ "restore"; proj ] when isProject proj -> restore proj
        | [ "publish"; fpkg; reg ] when fpkg.EndsWith ".fpkg" -> publish fpkg reg
        | [ "exe"; proj; "-o"; out ] when isProject proj ->
            (match openProject proj with
             | Some (files, _, _) -> buildExe out files
             | None -> 1)
        | "exe" :: "-o" :: out :: files when not (List.isEmpty files) -> buildExe out files
        | [ "native"; proj; "-o"; out ] when isProject proj ->
            (match openProject proj with
             | Some (files, _, _) -> buildNative strict out files
             | None -> 1)
        | "native" :: "-o" :: out :: files when not (List.isEmpty files) -> buildNative strict out files
        // ---- the browser workflow -------------------------------------------
        // `dev` and `bundle` find the project themselves: a web project has one,
        // and typing its name every time is friction the other verbs can afford
        // because they are scripted and these two are not.
        | [ "new"; name ] -> Web.scaffold name
        | "dev" :: rest ->
            let dir = System.IO.Directory.GetCurrentDirectory ()
            let port =
                match rest with
                | [ "--port"; p ] -> (match System.Int32.TryParse p with | true, v -> v | _ -> 8080)
                | _ -> 8080
            (match webProject dir with
             | Some (proj, files, out, defs) ->
                 webForce <- true
                 Web.dev dir port (fun () -> buildWeb false defs out files false = 0)
             | None -> eprintfn "error: no .fppproj here — `fpp new <name>` makes one"; 1)
        | "bundle" :: rest ->
            let dir = System.IO.Directory.GetCurrentDirectory ()
            let outDir =
                match rest with
                | [ "-o"; o ] -> o
                | _ -> System.IO.Path.Combine (dir, "dist")
            (match webProject dir with
             | Some (proj, files, out, defs) ->
                 webForce <- true
                 let own = (Project.read proj).Loaded.Js
                 Web.bundle dir outDir own (fun minify -> buildWeb false defs out files minify = 0)
             | None -> eprintfn "error: no .fppproj here — `fpp new <name>` makes one"; 1)
        | "npm" :: rest -> Web.npm (System.IO.Directory.GetCurrentDirectory ()) rest
        | [ "cache"; "clear" ] -> clearCache ()
        | [ "cache"; "path" ] ->
            printfn "%s" (fppCacheDir ())
            0
        | _ ->
            eprintfn "usage:"
            eprintfn "  fpp check [--strict] <project.fppproj> | fpp check [--strict] <file>..."
            eprintfn "  fpp build [--strict] [--linear] <project.fppproj> [-o out.wasm] | fpp build [--strict] -o out.wasm <file>..."
            eprintfn "      --strict: fail when any function had to be stubbed (would trap if reached)"
            eprintfn "      --js <module.mjs> / --asset <file> / --web: the browser side — writes app.mjs beside app.wasm"
            eprintfn "  fpp lib -o out.fppir <file>..."
            eprintfn "  fpp native [--strict] -o prog <file>... | fpp native <project.fppproj> -o prog"
            eprintfn "      a native executable (C backend + fpprt); FPP_NATIVE_GC=mmc|semi, FPP_CC, FPP_NATIVE_OPT"
            eprintfn "  fpp pack <project.fppproj> -o out.fpkg      (needs a `version` line)"
            eprintfn "  fpp publish <pkg.fpkg> <registry-dir-or-url>"
            eprintfn "  fpp restore <project.fppproj>               (solves `package` lines, writes fpp.lock)"
            eprintfn "  fpp exe -o app <file>... | fpp exe <project.fppproj> -o app"
            eprintfn "  fpp new <name>                              (a browser project: page, glue, wasm)"
            eprintfn "  fpp dev [--port N]                          (build, serve, watch, reload)"
            eprintfn "  fpp bundle [-o dist]                        (a directory any static host can take)"
            eprintfn "  fpp npm <args>...                           (npm, in this project — for JS interop)"
            eprintfn "  fpp cache clear | fpp cache path            (prelude snapshots, native runtime builds, editor chains)"
            eprintfn "      FPP_NO_PRELUDE_CACHE=1 skips the prelude snapshot for one run"
            2
    // written AFTER the build: a miss fills it during the compile
    preludeCacheStore cacheFilePath
    rc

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
