#!/usr/bin/env bash
# NATIVE PARITY: compile each program through LowIR -> C, build it with cc
# against fpprt, run it, and demand byte-identical stdout against the wasm
# oracle. Same LowIR, two emitters — a difference here is an emitter bug.
#
# The word is a TARGET property: wasm lowers at 4, this at 8. That is the
# whole point of the gate — a 64-bit target is what actually type-checks the
# value model, and every bug it has found so far was a place where wasm32
# makes two different things (a value word and an int, a pointer and a
# 4-byte slot, 32-bit and pointer-width arithmetic) look identical.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
wt="${WASMTIME:-$HOME/.wasmtime/bin/wasmtime}"
out=$(mktemp -d)
ok=1
trap '[ "$ok" = 1 ] && rm -rf "$out" || echo "NATIVE: kept $out"' EXIT

# THE COLLECTOR IS A BUILD CHOICE, and one program needs the other one.
# semi is the shakeout collector (it copies every object every collection,
# which is what makes a stale pointer fault); mmc is Immix-style with REAL
# per-object pinning, so `fixed` over an array only works there — semi
# refuses outright rather than silently not pinning. mmc's tracer is
# `always_inline` through an indirect callee, which gcc can only resolve at
# -O2: at -O1 it fails the BUILD with "inlining failed", which reads as a
# source error and is a flag.
case "${NATIVE_GC:-semi}" in
    mmc)  gcsrc=mmc.c;  ccopt=-O2
          ccgc="-DGC_NO_BACKGROUND_THREAD=1 -DGC_PARALLEL=0 -DGC_ATTRS=\"$root/runtime/gc/api/mmc-attrs.h\"" ;;
    semi) gcsrc=semi.c; ccopt=-O1
          ccgc="-DGC_ATTRS=\"$root/runtime/gc/api/semi-attrs.h\"" ;;
    *) echo "NATIVE: unknown NATIVE_GC=$NATIVE_GC (semi|mmc)"; exit 1;;
esac

progs="${*:-m1-fib m2-data m3-classes}"
for p in $progs; do
    src="$here/$p.fpp"
    [ -f "$src" ] || src="$p"
    name=$(basename "$src" .fpp)

    "$fpp" build -o "$out/$name.wasm" "$src" > "$out/$name.wbuild.log" 2>&1 || {
        ok=0; echo "NATIVE BUILD FAILED (wasm): $name"; tail -20 "$out/$name.wbuild.log"; exit 1; }
    "$wt" run -W function-references=y,gc=y,exceptions=y "$out/$name.wasm" \
        > "$out/$name.wasm.txt" 2> "$out/$name.wasm.err" || {
        ok=0; echo "NATIVE ORACLE TRAPPED: $name"; tail -5 "$out/$name.wasm.err"; exit 1; }

    # the LowIR -> C emitter, driven through the capture entry point
    cat > "$out/gen.fsx" <<FSX
#r "$root/src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"
open Fpp
let ws = Workspace()
ws.Defines <- [ "NATIVE" ]
ws.SetFileText "t.fpp" (System.IO.File.ReadAllText "$src")
let md, errs = ws.CaptureProgramLowIR ()
for e in errs do eprintfn "error: %s" e
System.IO.File.WriteAllText ("$out/$name.c", String.concat "\n" (Fpp.Backend.CLow.emitModule md))
FSX
    dotnet fsi "$out/gen.fsx" > "$out/$name.gen.log" 2>&1 || {
        ok=0; echo "NATIVE EMIT FAILED: $name"; tail -20 "$out/$name.gen.log"; exit 1; }

    gcc $ccopt -w -I"$root/runtime" -I"$root/runtime/gc/api" -I"$root/runtime/gc/src" \
        -DNDEBUG -DGC_PRECISE_ROOTS=1 $ccgc \
        -DGC_EMBEDDER="\"$root/runtime/fpprt-embedder.h\"" \
        "$out/$name.c" "$root/runtime/fpprt.c" "$root/runtime/fpprt-lang.c" \
        "$root/runtime/gc/src/gc-platform-gnu-linux.c" "$root/runtime/gc/src/gc-stack.c" \
        "$root/runtime/gc/src/gc-options.c" "$root/runtime/gc/src/gc-tracepoint.c" \
        "$root/runtime/gc/src/gc-ephemeron.c" "$root/runtime/gc/src/gc-finalizer.c" \
        "$root/runtime/gc/src/$gcsrc" \
        -lm -lpthread -o "$out/$name.bin" > "$out/$name.cc.log" 2>&1 || {
        ok=0; echo "NATIVE CC FAILED: $name"; grep -m 10 "error" "$out/$name.cc.log"; exit 1; }

    # the binary must really be a 64-bit native one, or the gate is testing
    # the same word size twice and proves nothing
    case "$(file -b "$out/$name.bin")" in
        *64-bit*) ;;
        *) ok=0; echo "NATIVE: $name is not a 64-bit binary"; exit 1;;
    esac

    "$out/$name.bin" > "$out/$name.nat.txt" 2> "$out/$name.nat.err" || {
        ok=0; echo "NATIVE TRAPPED: $name"; tail -5 "$out/$name.nat.err"; exit 1; }

    if ! diff -u "$out/$name.wasm.txt" "$out/$name.nat.txt" > "$out/$name.diff"; then
        ok=0; echo "NATIVE PARITY FAILED: $name"; head -30 "$out/$name.diff"; exit 1
    fi
    echo "NATIVE OK ($name: $(wc -l < "$out/$name.nat.txt") lines identical to the wasm oracle)"
done
