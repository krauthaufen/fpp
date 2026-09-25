#!/usr/bin/env bash
# THE NATIVE SELF-HOST. The compiler's own sources through LowIR -> C, built
# with cc, then asked to compile a corpus — and its answer must equal the
# .NET-built compiler's BYTE FOR BYTE.
#
# This is the native twin of `fixpoint.fsx`: same sources, same LowIR, two
# emitters, one answer. Without it the native backend is only ever tested on
# programs the conformance suite happens to contain; with it, the largest
# program the compiler has is the test.
#
#   native-selfhost-gate.sh            # corpus = fixcorpus.fpp (~3 min)
#   native-selfhost-gate.sh self       # corpus = the compiler itself (~12 min)
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
mode=${1:-corpus}
out=${NATIVE_SELFHOST_OUT:-$(mktemp -d)}
mkdir -p "$out"
ok=1
trap '[ "$ok" = 1 ] && [ -z "${NATIVE_SELFHOST_OUT:-}" ] && rm -rf "$out" || echo "SELFHOST: kept $out"' EXIT

if [ "$mode" = "self" ]; then corpusArg=""; else corpusArg="corpus=fixcorpus.fpp"; fi

# 1. the compiler as C, at the NATIVE word. ITS OWN DIRECTORY: `build.sh`
# compiles `ls fppmod_*.c`, so a shared one lets a concurrent run — or a
# previous one — contribute translation units to this build.
export FPP_SELFHOST_OUT="$out/src"
dotnet fsi "$root/tests/bootstrap/native-selfhost.fsx" $corpusArg \
    > "$out/emit.log" 2>&1 || { ok=0; echo "SELFHOST EMIT FAILED"; tail -15 "$out/emit.log"; exit 1; }
src=$(sed -n 's/^wrote .* files to \(.*\) (.*/\1/p' "$out/emit.log")
[ -n "$src" ] || src="$FPP_SELFHOST_OUT"

# 2. build it
(cd "$src" && ./build.sh) > "$out/build.log" 2>&1 \
    || { ok=0; echo "SELFHOST BUILD FAILED"; grep -m 10 error "$out/build.log"; exit 1; }

# 3. stage the inputs under the names the driver was given
mkdir -p "$src/run"
python3 - "$root" "$src/run" "$mode" <<'PY'
import re, sys, shutil, os
root, run, mode = sys.argv[1], sys.argv[2], sys.argv[3]
proj = open(root + '/src/Fpp.Compiler/Fpp.Compiler.fsproj').read()
files = [m.replace('\\', '/') for m in re.findall(r'Compile Include="(.+?)"', proj)]
names = []
for f in files:
    s = root + '/stdlib/bootstrap.fpp' if f.endswith('Prelude.fs') else root + '/src/Fpp.Compiler/' + f
    shutil.copy(s, os.path.join(run, os.path.basename(s)))
    names.append(os.path.basename(s))
names.append('compiledrive-lin.fpp')
t = open(root + '/tests/bootstrap/compiledrive-lin.fpp', 'rb').read().decode('latin-1')
sub = t.replace('let corpus = [ "corpus.fpp" ]',
                'let corpus = [ ' + '; '.join('"%s"' % n for n in names) + ' ]')
open(os.path.join(run, 'compiledrive-lin.fpp'), 'wb').write(sub.encode('latin-1'))
if mode != 'self':
    shutil.copy(root + '/tests/bootstrap/fixcorpus.fpp', run)
PY

# 4. run it
(cd "$src/run" && FPPRT_HEAP_MB=${SELFHOST_HEAP_MB:-8192} ../fppself > "$out/native.wasm" 2> "$out/run.err") \
    || { ok=0; echo "SELFHOST RUN FAILED (rc=$?)"; grep -v parallelism "$out/run.err" | head -5; exit 1; }

# 5. the ORACLE: the same corpus through the .NET-built compiler
cat > "$out/stage0.fsx" <<FSX
#r "$root/src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"
open Fpp
let root = "$root"
let readSource (p : string) = System.Text.Encoding.Latin1.GetString (System.IO.File.ReadAllBytes p)
let onBig (f : unit -> 'a) : 'a =
    let mutable r = Unchecked.defaultof<'a>
    let mutable e2 : exn option = None
    let t = System.Threading.Thread((fun () -> (try r <- f () with e -> e2 <- Some e)), 1 <<< 29)
    t.Start (); t.Join ()
    match e2 with Some e -> raise e | None -> r
let compilerFiles =
    System.IO.File.ReadAllLines (root + "/src/Fpp.Compiler/Fpp.Compiler.fsproj")
    |> Array.choose (fun l ->
        let m = System.Text.RegularExpressions.Regex.Match(l, "Compile Include=\"(.+?)\"")
        if m.Success then Some (root + "/src/Fpp.Compiler/" + m.Groups.[1].Value.Replace('\\\\', '/')) else None)
    |> Array.toList
    |> List.map (fun f -> if f.EndsWith "/Prelude.fs" then root + "/stdlib/bootstrap.fpp" else f)
let sn (p : string) = System.IO.Path.GetFileName p
let dp = root + "/tests/bootstrap/compiledrive-lin.fpp"
let names = (compilerFiles |> List.map sn) @ [ sn dp ]
let dt = (readSource dp).Replace("let corpus = [ \"corpus.fpp\" ]",
            "let corpus = [ " + String.concat "; " (names |> List.map (fun n -> "\"" + n + "\"")) + " ]")
let ws = Workspace()
if "$mode" = "self" then
    for p, t in (compilerFiles |> List.map (fun f -> sn f, readSource f)) @ [ sn dp, dt ] do ws.SetFileText p t
else
    ws.SetFileText "fixcorpus.fpp" (readSource (root + "/tests/bootstrap/fixcorpus.fpp"))
let bytes, errs = onBig (fun () -> ws.EmitProgramWasmReactor ())
if not (List.isEmpty errs) then (for e in errs |> List.truncate 5 do eprintfn "err %s" e); exit 1
System.IO.File.WriteAllBytes("$out/stage0.wasm", bytes)
FSX
dotnet fsi "$out/stage0.fsx" > "$out/stage0.log" 2>&1 \
    || { ok=0; echo "SELFHOST ORACLE FAILED"; tail -5 "$out/stage0.log"; exit 1; }

if cmp -s "$out/stage0.wasm" "$out/native.wasm"; then
    echo "NATIVE SELFHOST OK ($mode: $(wc -c < "$out/native.wasm") bytes, identical to stage-0)"
else
    ok=0
    echo "NATIVE SELFHOST DIFFERS ($mode)"
    echo "  stage-0 $(wc -c < "$out/stage0.wasm") bytes, native $(wc -c < "$out/native.wasm") bytes"
    cmp -l "$out/stage0.wasm" "$out/native.wasm" 2>/dev/null | head -3
    exit 1
fi
