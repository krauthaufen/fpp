module Fpp.Cli.Web

// The BROWSER story: scaffold a project, serve it while you edit it, and
// emit a directory a static host can take.
//
// A browser build is `app.wasm` and ONE `app.mjs` beside it: the F++ runtime,
// the JavaScript every project and package CONTRIBUTED (`js` lines — a
// library implements its own `[<JsImport>]` externs, so its users never see
// that JavaScript), and the code that starts the program. The page is a
// single script tag. esbuild flattens it into one file when it is available
// (shipped beside the compiler, like wasm-merge); without it the modules are
// copied under `app.mjs.d/` and imported from there — more files, the same
// program. See WEB.md for the module protocol.
open System
open System.IO
open System.Net
open System.Text

let private home () =
    Environment.GetFolderPath Environment.SpecialFolder.UserProfile

/// The JS loader that instantiates a module and wires WASI + the jsx
/// imports. Resolved like the reactor is: beside the binary first, then the
/// dev checkout, so a shipped `fpp` and this repo both work.
let jsRuntimePath () : string option =
    [ Path.Combine (AppContext.BaseDirectory, "fpp-js.mjs")
      Path.Combine (AppContext.BaseDirectory, "stdlib", "fpp-js.mjs")
      home () + "/projects/fpp-lowir/stdlib/fpp-js.mjs" ]
    |> List.tryFind File.Exists

// ---- scaffolding ---------------------------------------------------------

// NOT sprintf: a multi-line triple-quoted format silently collapses to its
// first specifier (F# warns it is a partially-applied function), so the
// generated project file was the name alone. Substitution, not formatting.
let private mainFpp = """module Main

// Every JS function this program needs is declared here and implemented by a
// `js` module of the project (web/glue.mjs). The types are the contract: this
// one takes two strings and answers an int, because a JS extern always
// answers something.
//
// [<JsImport>] is what makes it a JAVASCRIPT extern. Without it the import
// is the plain C one (module "env", raw ABI) and the browser refuses the
// module: "env: module is not an object or function".
[<JsImport>]
extern let setText : string -> string -> int

let greet (who : string) : string =
    "hello, " + who + "!"

let mutable clicks = 0

// [<Export>] is what puts it in the module's exports under its own name. A
// top-level function is NOT exported by default — without this the glue gets
// "onClick is not a function", and only after the program has already run.
[<Export>]
let onClick () : int =
    clicks <- clicks + 1
    setText "count" (string clicks) |> ignore
    0

setText "greeting" (greet "world") |> ignore
"""

let private projTemplate = """name $NAME$
out  web/app.wasm
src  src/Main.fpp
js   web/glue.mjs
"""
let private projFile (name : string) = projTemplate.Replace ("$NAME$", name)

let private indexTemplate = """<!doctype html>
<meta charset="utf-8">
<title>$NAME$</title>
<style>
  body { font-family: ui-sans-serif, system-ui, sans-serif; margin: 3rem auto; max-width: 40rem; }
  button { font: inherit; padding: .4rem .9rem; }
  code { background: #f4f4f5; padding: .1rem .3rem; border-radius: 3px; }
</style>
<h1 id="greeting">…</h1>
<p>Clicked <b id="count">0</b> times.</p>
<button id="go">Click me</button>
<p>Edit <code>src/Main.fpp</code> and save — the page reloads itself.</p>
<script type="module" src="app.mjs"></script>
"""
let private indexHtml (name : string) = indexTemplate.Replace ("$NAME$", name)

let private glueMjs = """// The GLUE: this project's JavaScript, declared in app.fppproj (`js
// web/glue.mjs`) and built into app.mjs with the program. It owns the DOM;
// F++ owns the logic.
//
//   fppJsx              implements the [<JsImport>] externs of Main.fpp
//   fppReady(exports)   runs once the program's top level has run
//
// An npm package imported here is bundled in too (`fpp npm install …`).

export const fppJsx = {
  setText: (id, text) => {
    const el = document.getElementById(id);
    if (el) el.textContent = text;
    return 0;
  },
};

export function fppReady(app) {
  document.getElementById("go").addEventListener("click", () => app.onClick());
}
"""

let private gitignore = """web/app.wasm
web/app.mjs
web/app.mjs.d/
dist/
node_modules/
"""

/// `fpp new <name>`: a project that builds to the browser and runs.
let scaffold (name : string) : int =
    if Directory.Exists name then
        eprintfn "error: '%s' already exists" name
        1
    else
        let write (rel : string) (text : string) =
            let p = Path.Combine (name, rel)
            Directory.CreateDirectory (Path.GetDirectoryName p) |> ignore
            File.WriteAllText (p, text)
        Directory.CreateDirectory name |> ignore
        write "app.fppproj" (projFile name)
        write "src/Main.fpp" mainFpp
        write "web/index.html" (indexHtml name)
        write "web/glue.mjs" glueMjs
        write ".gitignore" gitignore
        printfn "created %s" name
        printfn "  cd %s && fpp dev" name
        0

// ---- building ------------------------------------------------------------

/// Where a project's wasm goes, from its `out` line. The scaffold points it
/// into `web/` so the page can fetch it beside itself.
let private outputOf (projPath : string) : string =
    let dir = Path.GetDirectoryName (Path.GetFullPath projPath)
    let line =
        File.ReadAllLines projPath
        |> Array.tryFind (fun l -> l.TrimStart().StartsWith "out ")
    match line with
    | Some l -> Path.Combine (dir, (l.Trim().Substring 4).Trim())
    | None -> Path.Combine (dir, "web", "app.wasm")

let private findProject (dir : string) : string option =
    Directory.GetFiles (dir, "*.fppproj") |> Array.sortBy id |> Array.tryHead

// ---- npm -----------------------------------------------------------------

let private run (exe : string) (args : string list) (cwd : string) : int =
    let psi = Diagnostics.ProcessStartInfo (exe)
    for a in args do psi.ArgumentList.Add a
    psi.WorkingDirectory <- cwd
    psi.UseShellExecute <- false
    try
        use p = Diagnostics.Process.Start psi
        p.WaitForExit ()
        p.ExitCode
    with _ ->
        eprintfn "error: '%s' not found — install Node.js to use npm packages" exe
        127

/// `fpp npm <args...>`: npm, in the project directory. Thin on purpose —
/// npm is a better npm than anything wrapped around it, and the only thing
/// this adds is the working directory and a readable failure when Node is
/// not installed.
let npm (dir : string) (args : string list) : int =
    let code = run "npm" args dir
    if code = 0 && not (List.isEmpty args) then
        printfn "note: import it in a `js` module of the project (web/glue.mjs) — it is bundled into app.mjs"
    code

// ---- the browser output: one app.mjs -------------------------------------

/// a relative module specifier: `from './x'`, `import './x'`, `import('./x')`
let private relImportRx =
    Text.RegularExpressions.Regex (@"(?:\bfrom\s*|\bimport\s*\(?\s*)['""](\.{1,2}/[^'""]+)['""]")
/// a BARE one (an npm package) — only a bundler can resolve it
let private bareImportRx =
    Text.RegularExpressions.Regex (@"(?:\bfrom\s*|\bimport\s*\(?\s*)['""]([^./'""][^'""]*)['""]")

/// A JS module and every module it reaches by a RELATIVE specifier, absolute,
/// first-seen order. What travels with a `js` entry into a package, and what
/// the no-bundler output copies.
let jsClosure (entry : string) : string list =
    let seen = Collections.Generic.HashSet<string> ()
    let order = Collections.Generic.List<string> ()
    let rec go (f : string) =
        let f = Path.GetFullPath f
        if seen.Add f then
            order.Add f
            if File.Exists f then
                for m in relImportRx.Matches (File.ReadAllText f) do
                    go (Path.Combine (Path.GetDirectoryName f, m.Groups.[1].Value))
    go entry
    List.ofSeq order

/// esbuild: `FPP_ESBUILD`, then beside the compiler (`tools/`, where the
/// editor package ships it with wasm-merge), then PATH. `FPP_ESBUILD=none`
/// forces the no-bundler output (the gate builds both).
let findEsbuild () : string option =
    let exe = if OperatingSystem.IsWindows () then "esbuild.exe" else "esbuild"
    match Environment.GetEnvironmentVariable "FPP_ESBUILD" with
    | "none" -> None
    | null | "" ->
        let onPath =
            match Environment.GetEnvironmentVariable "PATH" with
            | null -> []
            | p -> p.Split Path.PathSeparator |> Array.toList |> List.map (fun d -> Path.Combine (d, exe))
        (Path.Combine (AppContext.BaseDirectory, "tools", exe) :: onPath) |> List.tryFind File.Exists
    // absolute now: esbuild runs from the output directory
    | p -> Some (Path.GetFullPath p)

let private jsStr (s : string) = Json.JsonSerializer.Serialize s
let private fwd (p : string) = p.Replace ("\\", "/")

/// the longest directory every path lies under
let private commonDir (paths : string list) : string =
    let parts (p : string) = (Path.GetDirectoryName p).Split ([| '/'; '\\' |]) |> Array.toList
    match paths |> List.map parts with
    | [] -> ""
    | first :: rest ->
        let n =
            rest |> List.fold (fun n ps ->
                let rec same i = if i < n && i < List.length ps && List.item i ps = List.item i first then same (i + 1) else i
                same 0) (List.length first)
        let joined = String.Join ("/", first |> List.truncate n)
        if Path.IsPathRooted joined || joined.Length > 0 && joined.[0] <> '/' && OperatingSystem.IsWindows () then joined
        else "/" + joined.TrimStart '/'

let private copyAsset (src : string) (outDir : string) : bool =
    let dst = Path.Combine (outDir, Path.GetFileName (src.TrimEnd [| '/'; '\\' |]))
    if File.Exists src then
        if Path.GetFullPath src <> Path.GetFullPath dst then File.Copy (src, dst, true)
        true
    elif Directory.Exists src then
        for f in Directory.GetFiles (src, "*", SearchOption.AllDirectories) do
            let t = Path.Combine (dst, Path.GetRelativePath (src, f))
            Directory.CreateDirectory (Path.GetDirectoryName t) |> ignore
            File.Copy (f, t, true)
        true
    else
        eprintfn "error: asset not found: %s" src
        false

/// Write `app.mjs` beside `app.wasm` (named after the wasm): the F++ runtime,
/// every contributed JS module, and the start code, plus the assets. One file
/// through esbuild; without it the modules are copied under `app.mjs.d/`.
let emitApp (wasmPath : string) (jsEntries : string list) (assets : string list) (minify : bool) : bool =
    match jsRuntimePath () with
    | None ->
        eprintfn "error: fpp-js.mjs not found beside the compiler"
        false
    | Some runtime ->
    let wasmPath = Path.GetFullPath wasmPath
    let outDir = Path.GetDirectoryName wasmPath
    let baseName = Path.GetFileNameWithoutExtension wasmPath
    let mjs = Path.Combine (outDir, baseName + ".mjs")
    let side = mjs + ".d"
    let entries = jsEntries |> List.map Path.GetFullPath |> List.distinct
    match entries |> List.tryFind (fun e -> not (File.Exists e)) with
    | Some e ->
        eprintfn "error: js module not found: %s" e
        false
    | None ->
    if not (assets |> List.forall (fun a -> copyAsset a outDir)) then false else
    // the start code, over an import-path mapping
    let entryText (spec : string -> string) =
        let sb = StringBuilder ()
        sb.Append("// GENERATED by `fpp build` — the program's start code (see WEB.md)\n") |> ignore
        sb.Append("import { startApp } from " + jsStr (spec runtime) + ";\n") |> ignore
        entries |> List.iteri (fun i e ->
            sb.Append("import * as m" + string i + " from " + jsStr (spec e) + ";\n") |> ignore)
        let mods = entries |> List.mapi (fun i e -> "{ ...m" + string i + ", fppName: " + jsStr (Path.GetFileName e) + " }")
        sb.Append("export const app = startApp(new URL(" + jsStr (Path.GetFileName wasmPath)
                  + ", import.meta.url), [" + String.Join (", ", mods) + "], globalThis.FPP_OPTIONS ?? {});\n") |> ignore
        sb.ToString ()
    match findEsbuild () with
    | Some esb ->
        let tmp = Directory.CreateTempSubdirectory "fpp-app-"
        try
            let entry = Path.Combine (tmp.FullName, baseName + ".entry.mjs")
            File.WriteAllText (entry, entryText fwd)
            let psi = Diagnostics.ProcessStartInfo esb
            for a in [ entry; "--bundle"; "--format=esm"; "--platform=browser"; "--outfile=" + mjs; "--log-level=warning" ]
                     @ (if minify then [ "--minify" ] else []) do
                psi.ArgumentList.Add a
            psi.WorkingDirectory <- outDir
            psi.UseShellExecute <- false
            let code =
                try
                    use p = Diagnostics.Process.Start psi
                    p.WaitForExit ()
                    p.ExitCode
                with _ -> eprintfn "error: could not start esbuild (%s)" esb; 127
            if code <> 0 then
                eprintfn "error: esbuild failed bundling %s" mjs
                false
            else
                if Directory.Exists side then Directory.Delete (side, true)
                true
        finally tmp.Delete true
    | None ->
        let files = (runtime :: (entries |> List.collect jsClosure)) |> List.distinct
        let bare =
            files |> List.tryPick (fun f ->
                if not (File.Exists f) then None
                else
                    let m = bareImportRx.Match (File.ReadAllText f)
                    if m.Success then Some (f, m.Groups.[1].Value) else None)
        match files |> List.tryFind (fun f -> not (File.Exists f)), bare with
        | Some f, _ ->
            eprintfn "error: a js module imports %s, which does not exist" f
            false
        | None, Some (f, spec) ->
            eprintfn "error: %s imports the package '%s' — that needs esbuild (set FPP_ESBUILD, or put esbuild on PATH)" f spec
            false
        | None, None ->
            // one folder per GROUP of entries whose closures overlap (a module
            // two entries share must be copied once, or it would load twice
            // with two copies of its state), paths relative to the group's
            // common directory: app.mjs.d/0/…, app.mjs.d/1/…, the runtime at
            // app.mjs.d/fpp-js.mjs — no build-machine paths in the output
            let groups =
                entries |> List.fold (fun (gs : (string list * Set<string>) list) e ->
                    let c = Set.ofList (jsClosure e)
                    let touching, rest = gs |> List.partition (fun (_, fs) -> not (Set.isEmpty (Set.intersect fs c)))
                    let es = (touching |> List.collect fst) @ [ e ]
                    let fs = touching |> List.fold (fun acc (_, f) -> Set.union acc f) c
                    rest @ [ es, fs ]) []
            let target = Collections.Generic.Dictionary<string, string> ()
            target.[runtime] <- "fpp-js.mjs"
            groups |> List.iteri (fun k (_, fs) ->
                let fl = Set.toList fs
                let root = commonDir fl
                for f in fl do
                    if not (target.ContainsKey f) then
                        target.[f] <- string k + "/" + fwd (Path.GetRelativePath (root, f)))
            if Directory.Exists side then Directory.Delete (side, true)
            for KeyValue (f, rel) in target do
                let t = Path.Combine (side, rel)
                Directory.CreateDirectory (Path.GetDirectoryName t) |> ignore
                File.Copy (f, t, true)
            File.WriteAllText (mjs, entryText (fun f -> "./" + Path.GetFileName side + "/" + target.[f]))
            printfn "note: esbuild not found — %s imports %d modules from %s/" (Path.GetFileName mjs) target.Count (Path.GetFileName side)
            true

// ---- dev server ----------------------------------------------------------

let private mime (path : string) =
    match Path.GetExtension(path).ToLowerInvariant () with
    | ".html" -> "text/html; charset=utf-8"
    | ".js" | ".mjs" -> "text/javascript; charset=utf-8"
    | ".wasm" -> "application/wasm"
    | ".css" -> "text/css; charset=utf-8"
    | ".json" -> "application/json"
    | ".svg" -> "image/svg+xml"
    | ".png" -> "image/png"
    | _ -> "application/octet-stream"

/// Injected into every served HTML page: one EventSource, and a reload when
/// the build says so. Not hot module replacement — a wasm module has no
/// meaningful partial update, and a reload is honest about that.
let private reloadScript = "\
<script>
new EventSource(\"/__fpp/reload\").onmessage = e => { if (e.data === \"reload\") location.reload(); };
</script>
"

/// The dev server. One build, one listener, one watcher; a change rebuilds
/// and every open page reloads.
///
/// `buildOnce` is passed in rather than called here so this file never
/// depends on the compiler driver — the CLI owns how a project is built,
/// and this owns when.
let dev (projDir : string) (port : int) (buildOnce : unit -> bool) : int =
    let webDir = Path.Combine (projDir, "web")
    let mutable ok = buildOnce ()
    if not ok then eprintfn "(serving anyway — fix the error and save)"

    // every connected page, so a rebuild can wake all of them
    let clients = Collections.Concurrent.ConcurrentDictionary<int, StreamWriter> ()
    let mutable nextId = 0

    let listener = new HttpListener ()
    let prefix = sprintf "http://localhost:%d/" port
    listener.Prefixes.Add prefix
    try listener.Start ()
    with _ ->
        eprintfn "error: cannot listen on %s — is the port taken?" prefix
        exit 1

    let notifyAll () =
        for kv in clients do
            try
                kv.Value.Write "data: reload\n\n"
                kv.Value.Flush ()
            with _ -> clients.TryRemove kv.Key |> ignore

    // debounce: an editor writes a file more than once per save, and a
    // rebuild per write would queue builds behind each other
    let mutable pending = false
    let gate = obj ()
    let rebuild () =
        lock gate (fun () ->
            if not pending then
                pending <- true
                async {
                    do! Async.Sleep 120
                    lock gate (fun () -> pending <- false)
                    printfn "rebuilding…"
                    ok <- buildOnce ()
                    if ok then printfn "ok" else eprintfn "build failed"
                    notifyAll ()
                } |> Async.Start)

    // app.wasm, the app.mjs beside it, and the no-bundler app.mjs.d/
    let isOutput (p : string) =
        p.EndsWith ".wasm" || p.Contains ".mjs.d"
        || (p.EndsWith ".mjs" && File.Exists (Path.ChangeExtension (p, ".wasm")))
    let watchers =
        [ for sub in [ "src"; "web" ] do
            let d = Path.Combine (projDir, sub)
            if Directory.Exists d then
                let w = new FileSystemWatcher (d)
                w.IncludeSubdirectories <- true
                w.NotifyFilter <- NotifyFilters.LastWrite ||| NotifyFilters.FileName
                // the OUTPUT lives under web/: rebuilding on it would loop
                w.Changed.Add (fun e -> if not (isOutput e.FullPath) then rebuild ())
                w.Created.Add (fun e -> if not (isOutput e.FullPath) then rebuild ())
                w.EnableRaisingEvents <- true
                yield w ]

    printfn "serving %s on %s" webDir prefix
    printfn "watching src/ and web/ — Ctrl-C to stop"

    let serve (ctx : HttpListenerContext) =
        let path = Uri.UnescapeDataString (ctx.Request.Url.AbsolutePath)
        if path = "/__fpp/reload" then
            // server-sent events: held open for the life of the page
            ctx.Response.ContentType <- "text/event-stream"
            ctx.Response.Headers.Add ("Cache-Control", "no-cache")
            ctx.Response.SendChunked <- true
            let w = new StreamWriter (ctx.Response.OutputStream)
            let id = Threading.Interlocked.Increment (&nextId)
            w.Write ": hello\n\n"
            w.Flush ()
            clients.[id] <- w
        else
            let rel = if path = "/" then "index.html" else path.TrimStart '/'
            let full = Path.GetFullPath (Path.Combine (webDir, rel))
            // never serve outside the directory, whatever the path says
            if not (full.StartsWith (Path.GetFullPath webDir)) || not (File.Exists full) then
                ctx.Response.StatusCode <- 404
                ctx.Response.Close ()
            else
                ctx.Response.ContentType <- mime full
                ctx.Response.Headers.Add ("Cache-Control", "no-store")
                let bytes =
                    if full.EndsWith ".html" then
                        Encoding.UTF8.GetBytes (File.ReadAllText full + reloadScript)
                    else File.ReadAllBytes full
                ctx.Response.ContentLength64 <- int64 bytes.Length
                ctx.Response.OutputStream.Write (bytes, 0, bytes.Length)
                ctx.Response.Close ()

    while true do
        let ctx = listener.GetContext ()
        // each request on its own thread: the SSE ones never return
        Threading.ThreadPool.QueueUserWorkItem (fun _ ->
            try serve ctx with _ -> ()) |> ignore
    0

/// `fpp bundle`: the directory a static host wants — the page, app.wasm,
/// app.mjs (minified) and the assets. `buildOnce minify` builds the project's
/// browser output into web/; the project's own `js` modules are inside
/// app.mjs and are not copied again.
let bundle (projDir : string) (outDir : string) (ownJs : string list) (buildOnce : bool -> bool) : int =
    let webDir = Path.Combine (projDir, "web")
    if not (buildOnce true) then 1
    else
        Directory.CreateDirectory outDir |> ignore
        let skip = ownJs |> List.collect jsClosure |> List.map Path.GetFullPath |> Set.ofList
        for f in Directory.GetFiles (webDir, "*", SearchOption.AllDirectories) do
            if not (skip.Contains (Path.GetFullPath f)) then
                let t = Path.Combine (outDir, Path.GetRelativePath (webDir, f))
                Directory.CreateDirectory (Path.GetDirectoryName t) |> ignore
                File.Copy (f, t, true)
        let all = Directory.GetFiles (outDir, "*", SearchOption.AllDirectories)
        let total = all |> Array.sumBy (fun f -> (FileInfo f).Length)
        printfn "bundled %s (%d files, %d KB)" outDir all.Length (total / 1024L |> int)
        printfn "  serve it with any static host"
        0
