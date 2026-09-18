#!/usr/bin/env bash
# Arrays compare by REFERENCE through every route, including the generic one
# where the witness is uniform and `=` falls to the runtime's $eqv/$cmpv/$hashv.
#
# A gate rather than a conformance suite because there is no oracle: F#
# compares arrays STRUCTURALLY, so `dotnet fsi` answers the opposite by design
# (DIVERGENCES.md). See tests/tooling/arrayeq.fpp for what broke and why.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/.." && pwd)
root=$(cd "$root/.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
wt="${WASMTIME:-$HOME/.wasmtime/bin/wasmtime}"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT

# the SHAKEOUT collector: these are heap objects compared by address, so a
# moving collection between the two reads is exactly the interesting case
export FPP_REACTOR="${FPP_REACTOR:-$root/tests/tooling/gc/fpprt_reactor.wasm}"

"$fpp" build --gc -o "$out/ae.wasm" "$here/arrayeq.fpp" > "$out/build.log" 2>&1 || {
    echo "ARRAYEQ BUILD FAILED"; head -20 "$out/build.log"; exit 1; }
got=$("$wt" run -W function-references=y,gc=y,exceptions=y "$out/ae.wasm" 2>&1) || {
    echo "ARRAYEQ TRAPPED"; echo "$got" | tail -5; exit 1; }
if [ "$(echo "$got" | tail -1)" != "DONE tests=32 failures=0" ]; then
    echo "ARRAYEQ FAILED"; echo "$got"; exit 1
fi
echo "ARRAYEQ OK (32 cases: ref/pod/scalar arrays by reference through the generic route too)"
