#!/usr/bin/env bash
# NATIVE THREADS, END TO END. `lock`, `Parallel.*` and `GC.HeapRefs` are
# externs bound only under `#if NATIVE`; the C backend maps them onto the
# runtime's monitors and worker pool. Before that mapping they were STUBS:
# the build warned, the binary segfaulted at the first `lock`.
#
# mmc is the multi-mutator collector, run on a tiny FIXED heap so the
# kernels' allocation forces collections while every worker is mid-chunk;
# semi cannot stop a second mutator, so there the same dispatches run inline.
# Both must print the same schedule-independent answers.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
out=$(mktemp -d)
ok=1
trap '[ "$ok" = 1 ] && rm -rf "$out" || echo "NATIVE-PAR: kept $out"' EXIT

"$fpp" build --strict -o "$out/p.c" "$here/parallel.fpp" > "$out/build.log" 2>&1 || {
    ok=0; echo "NATIVE-PAR BUILD FAILED"; tail -10 "$out/build.log"; exit 1; }

want="acc=20000
bad=0
lock=42
refs=true
phased=11000
nested=48"

src=("$root/runtime/fpprt.c" "$root/runtime/fpprt-lang.c"
     "$root/runtime/gc/src/gc-platform-gnu-linux.c" "$root/runtime/gc/src/gc-stack.c"
     "$root/runtime/gc/src/gc-options.c" "$root/runtime/gc/src/gc-tracepoint.c"
     "$root/runtime/gc/src/gc-ephemeron.c" "$root/runtime/gc/src/gc-finalizer.c")
inc=(-w -I"$root/runtime" -I"$root/runtime/gc/api" -I"$root/runtime/gc/src"
     -DNDEBUG -DGC_PRECISE_ROOTS=1 -DGC_EMBEDDER="\"$root/runtime/fpprt-embedder.h\"")
gcc -O2 "${inc[@]}" -DGC_NO_BACKGROUND_THREAD=1 -DGC_PARALLEL=0 \
    -DGC_ATTRS="\"$root/runtime/gc/api/mmc-attrs.h\"" \
    "$out/p.c" "${src[@]}" "$root/runtime/gc/src/mmc.c" -lm -lpthread -o "$out/p_mmc" \
    > "$out/cc.log" 2>&1 || { ok=0; echo "NATIVE-PAR CC FAILED (mmc)"; grep -m5 error "$out/cc.log"; exit 1; }
gcc -O1 "${inc[@]}" -DGC_ATTRS="\"$root/runtime/gc/api/semi-attrs.h\"" \
    "$out/p.c" "${src[@]}" "$root/runtime/gc/src/semi.c" -lm -lpthread -o "$out/p_semi" \
    > "$out/cc2.log" 2>&1 || { ok=0; echo "NATIVE-PAR CC FAILED (semi)"; grep -m5 error "$out/cc2.log"; exit 1; }

check() {
    local tag=$1; shift
    got=$(timeout 120 "$@" 2> "$out/$tag.err") || {
        ok=0; echo "NATIVE-PAR TRAPPED ($tag)"; tail -5 "$out/$tag.err"; exit 1; }
    [ "$got" = "$want" ] || { ok=0; echo "NATIVE-PAR WRONG ($tag):"; echo "$got"; exit 1; }
}
# several runs: a race shows up as a wrong count on SOME schedule
for i in 1 2 3; do check "mmc$i" env FPPRT_HEAP_MB=2 FPPRT_HEAP_FIXED=1 "$out/p_mmc"; done
check mmc-default "$out/p_mmc"
check semi env FPPRT_HEAP_MB=2 FPPRT_HEAP_FIXED=1 FPPRT_POISON=1 "$out/p_semi"
# and through the CLI's own native driver, which assembles the same build the
# lines above spell out by hand (runtime located, objects cached, mmc default)
"$fpp" native --strict -o "$out/p_cli" "$here/parallel.fpp" > "$out/cli.log" 2>&1 || {
    ok=0; echo "NATIVE-PAR: fpp native FAILED"; tail -5 "$out/cli.log"; exit 1; }
check cli env FPPRT_HEAP_MB=2 FPPRT_HEAP_FIXED=1 "$out/p_cli"
echo "NATIVE-PAR OK (lock, Parallel.iter/phased/nested, HeapRefs; mmc x4 under GC churn, semi inline, fpp native)"
