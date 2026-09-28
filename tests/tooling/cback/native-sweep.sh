#!/usr/bin/env bash
# The native gate over EVERY conformance suite, in one pass. Emitting the C
# for 120 suites costs one dotnet start-up rather than 120, and the cc/run/diff
# leg is embarrassingly parallel — which is what makes this a debugging loop
# rather than an overnight job.
#
#   tests/tooling/cback/native-sweep.sh            # all suites
#   tests/tooling/cback/native-sweep.sh a b c      # just these
set -u
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
wt="${WASMTIME:-$HOME/.wasmtime/bin/wasmtime}"
out=${NATIVE_SWEEP_OUT:-$(mktemp -d)}
mkdir -p "$out"

if [ $# -gt 0 ]; then
    srcs=""
    for n in "$@"; do srcs="$srcs $root/tests/conformance/suites/$n.fpp"; done
else
    srcs=$(ls "$root"/tests/conformance/suites/*.fpp)
fi

# 1. emit every suite's C in ONE compiler process
for f in $srcs; do echo "$f"; done > "$out/files.txt"
cat > "$out/emit.fsx" <<FSX
#r "$root/src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"
open Fpp
let out = "$out"
for f in System.IO.File.ReadAllLines "$out/files.txt" |> Array.filter (fun s -> s.EndsWith ".fpp") do
    let n = System.IO.Path.GetFileNameWithoutExtension f
    try
        let ws = Workspace()
        ws.Defines <- [ "NATIVE" ]
        ws.SetFileText "t.fpp" (System.IO.File.ReadAllText f)
        let md, errs = ws.CaptureProgramLowIR ()
        if not (List.isEmpty errs) then eprintfn "EMITERR %s: %s" n (List.head errs)
        else
            System.IO.File.WriteAllText (out + "/" + n + ".c",
                String.concat "\n" (Fpp.Backend.CLow.emitModule md))
    with e -> eprintfn "EMITFAIL %s: %s" n e.Message
FSX
dotnet fsi "$out/emit.fsx" 2>&1 | grep -E "EMITERR|EMITFAIL" | tee "$out/emit.log"

# 2. the wasm oracle and the native build/run, in parallel
cat > "$out/one.sh" <<SH2
#!/usr/bin/env bash
n=\$1; out="$out"; root="$root"; wt="$wt"
src="\$root/tests/conformance/suites/\$n.fpp"
[ -f "\$out/\$n.c" ] || { echo "FAIL \$n :: no C emitted"; exit 1; }
"\$root/src/Fpp.Cli/bin/Release/net10.0/fpp" build -o "\$out/\$n.wasm" "\$src" > "\$out/\$n.wb" 2>&1 \
  || { echo "FAIL \$n :: wasm build"; exit 1; }
"\$wt" run -W function-references=y,gc=y,exceptions=y "\$out/\$n.wasm" > "\$out/\$n.wasm.txt" 2>/dev/null \
  || { echo "FAIL \$n :: wasm oracle trapped"; exit 1; }
gcc -O0 -w -I"\$root/runtime" -I"\$root/runtime/gc/api" -I"\$root/runtime/gc/src" \
    -DNDEBUG -DGC_PRECISE_ROOTS=1 \
    -DGC_ATTRS="\\"\$root/runtime/gc/api/semi-attrs.h\\"" \
    -DGC_EMBEDDER="\\"\$root/runtime/fpprt-embedder.h\\"" \
    "\$out/\$n.c" "\$root/runtime/fpprt.c" "\$root/runtime/fpprt-lang.c" \
    "\$root/runtime/gc/src/gc-platform-gnu-linux.c" "\$root/runtime/gc/src/gc-stack.c" \
    "\$root/runtime/gc/src/gc-options.c" "\$root/runtime/gc/src/gc-tracepoint.c" \
    "\$root/runtime/gc/src/gc-ephemeron.c" "\$root/runtime/gc/src/gc-finalizer.c" \
    "\$root/runtime/gc/src/semi.c" -lm -lpthread -o "\$out/\$n.bin" > "\$out/\$n.cc" 2>&1 \
  || { echo "FAIL \$n :: cc :: \$(grep -m1 error "\$out/\$n.cc")"; exit 1; }
"\$out/\$n.bin" > "\$out/\$n.nat.txt" 2> "\$out/\$n.nat.err"
rc=\$?
if [ \$rc -ne 0 ]; then
    echo "FAIL \$n :: rc=\$rc :: \$(grep -v parallelism "\$out/\$n.nat.err" | head -1)"; exit 1
fi
if ! diff -q "\$out/\$n.wasm.txt" "\$out/\$n.nat.txt" > /dev/null; then
    echo "FAIL \$n :: parity :: \$(diff "\$out/\$n.wasm.txt" "\$out/\$n.nat.txt" | head -2 | tail -1 | cut -c1-90)"
    exit 1
fi
echo "OK   \$n"
SH2
chmod +x "$out/one.sh"

for f in $srcs; do basename "$f" .fpp; done \
  | xargs -P 8 -I{} "$out/one.sh" {} > "$out/results.txt" 2>&1

sort "$out/results.txt" > "$out/sorted.txt"
grep "^FAIL" "$out/sorted.txt"
ok=$(grep -c "^OK" "$out/sorted.txt")
bad=$(grep -c "^FAIL" "$out/sorted.txt")
echo "NATIVE SWEEP: $ok ok, $bad failed  (artifacts in $out)"
[ "$bad" = "0" ]
