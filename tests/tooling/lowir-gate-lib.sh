#!/usr/bin/env bash
# Shared body for the language gates that used to run through the C backend.
#
# They exist because `dotnet fsi` is the reference: each one's expected output
# is pinned from F#, so what they actually test is that F++ agrees with F# on
# struct semantics, byrefs, pods and GC behaviour. None of that is about C —
# the C backend was just the vehicle, and it was the only thing watching. That
# cost a real bug: generic structs were never passed by value on wasm-linear
# (`let mutable b = a` aliased), and the C gate had been quietly getting it
# right for as long as it existed.
#
# TWO LEGS, the same pair the C gates ran:
#   mmc  — the product collector
#   semi — the shakeout collector, which MOVES EVERYTHING every collection, so
#          a missed root dies here and nowhere else
#
# Usage: lowir_gate <source.fpp> <label> with the expected output on stdin.
lowir_gate () {
    local src="$1" label="$2"
    local here root out want
    root=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
    local fpp="${FPP:-$root/src/Fpp.Cli/bin/Release/net10.0/fpp}"
    local wt="${WASMTIME:-$HOME/.wasmtime/bin/wasmtime}"
    out=$(mktemp -d); trap 'rm -rf "$out"' RETURN
    want="$out/want.txt"; cat > "$want"

    local leg reactor
    for leg in mmc semi; do
        case "$leg" in
            mmc)  reactor="$root/tests/tooling/gc/fpprt_reactor_mmc.wasm" ;;
            semi) reactor="$root/tests/tooling/gc/fpprt_reactor.wasm" ;;
        esac
        if ! FPP_REACTOR="$reactor" "$fpp" build --gc -o "$out/m-$leg.wasm" "$src" \
                > "$out/build-$leg.log" 2>&1; then
            echo "$label BUILD FAILED ($leg)"; sed -n '1,10p' "$out/build-$leg.log"; return 1
        fi
        # the semi leg gets a SMALL heap on purpose: collections have to happen
        # for a shakeout to shake anything out
        local heap=128; [ "$leg" = semi ] && heap=2
        if ! timeout 180 "$wt" run -W gc=y,exceptions=y --env "FPPRT_HEAP_MB=$heap" \
                "$out/m-$leg.wasm" > "$out/got-$leg.txt" 2> "$out/trap-$leg.txt"; then
            echo "$label TRAPPED ($leg)"; tail -4 "$out/trap-$leg.txt"; return 1
        fi
        if ! diff -u "$want" "$out/got-$leg.txt"; then
            echo "$label FAILED ($leg)"; return 1
        fi
        echo "$label OK (fsi-pinned, $leg)"
    done
    return 0
}
