#!/usr/bin/env bash
# An enum case IS its raw integer, and no kind decision may call it a pointer.
# See tests/tooling/gc/enumref.fpp for the two sites that did.
#
# THE POINT OF THIS GATE IS THE ROOT CHECK, not the answers. A raw scalar in a
# slot the collector follows is invisible until something traces it, so this
# runs a SMALL heap (many collections) under FPPRT_ROOTCHECK=2, which reports
# every such slot instead of aborting on the first — and then fails if any were
# reported, even when the program's own answers came out right.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
wt="${WASMTIME:-$HOME/.wasmtime/bin/wasmtime}"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT

"$fpp" build --gc -o "$out/e.wasm" "$here/enumref.fpp" > "$out/build.log" 2>&1 || {
    echo "ENUMREF BUILD FAILED"; head -20 "$out/build.log"; exit 1; }

for reactor in fpprt_reactor.wasm fpprt_reactor_mmc.wasm; do
    got=$("$wt" run -W function-references=y,gc=y,exceptions=y \
          --env FPPRT_HEAP_MB=4 --env FPPRT_HEAP_FIXED=1 \
          --env FPPRT_ROOTCHECK=2 --env FPP_GC_LOG=1 \
          --preload fpprt="$here/$reactor" "$out/e.wasm" 2>"$out/err-$reactor") || {
        echo "ENUMREF TRAPPED ($reactor)"; tail -5 "$out/err-$reactor"; exit 1; }
    if [ "$(echo "$got" | tail -1)" != "DONE tests=10 failures=0" ]; then
        echo "ENUMREF FAILED ($reactor)"; echo "$got"; exit 1
    fi
    # a raw scalar followed as an edge — the whole reason this file exists
    bad=$(grep -c "BADFIELD\|BADROOT\|EXTERNVISIT" "$out/err-$reactor" || true)
    if [ "$bad" != "0" ]; then
        echo "ENUMREF: $bad invalid edge(s) under $reactor"
        grep -m 3 "BADFIELD\|BADROOT\|EXTERNVISIT" "$out/err-$reactor"; exit 1
    fi
    # ...and a run that never collected has not tested any of this
    cols=$(grep -c "^\[gc " "$out/err-$reactor" || true)
    if [ "$cols" = "0" ]; then
        echo "ENUMREF: no collection under $reactor — the tracer was never run"; exit 1
    fi
    echo "ENUMREF OK ($reactor: 10 cases, $cols collections, 0 invalid edges)"
done
