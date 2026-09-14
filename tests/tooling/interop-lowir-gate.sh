#!/usr/bin/env bash
# REAL C INTEROP ON THE LOWIR BACKEND, through emscripten.
#
# interop.fpp pins blittable-struct arrays and calls `extern` functions
# implemented in interop-native.c, which declares the SAME structs
# independently — the byte layout is the contract, checked from both sides at
# runtime. Identical expected output to the C-backend gate.
#
# THE C SIDE IS COMPILED INTO THE REACTOR. Interop means C reads and writes the
# F++ heap through the pointers it is handed, so both sides must share ONE
# linear memory — which means being the same module. `fpp build --gc` merges
# the reactor in, so a reactor built with the interop C alongside satisfies the
# extern imports and shares its memory by construction. A separate "env" module
# cannot: wasmtime would give it a memory of its own, and every pointer handed
# across would name somebody else's bytes.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
rt="$root/runtime"
fpp="${FPP:-$root/src/Fpp.Cli/bin/Release/net10.0/fpp}"
wt="${WASMTIME:-$HOME/.wasmtime/bin/wasmtime}"

[ -f "$HOME/emsdk/emsdk_env.sh" ] && . "$HOME/emsdk/emsdk_env.sh" >/dev/null 2>&1
[ -f /opt/emsdk/emsdk_env.sh ] && . /opt/emsdk/emsdk_env.sh >/dev/null 2>&1
if ! command -v emcc >/dev/null 2>&1; then
    echo "C INTEROP (lowir): SKIP (no emcc)"; exit 0
fi

out=$(mktemp -d); trap 'rm -rf "$out"' EXIT

# the native leg defines fpp_mem_base in fpprt-lang.c; here a pointer IS a
# linear-memory address, so the base is 0
cat > "$out/membase.c" <<'EOF'
char *fpp_mem_base(void) { return 0; }
EOF

COMMON="$rt/gc-platform-wasm.c $rt/gc/src/gc-stack.c $rt/gc/src/gc-options.c \
        $rt/gc/src/gc-tracepoint.c $rt/gc/src/gc-ephemeron.c \
        $rt/gc/src/gc-finalizer.c $rt/fpprt.c $rt/fpprt-wasm-shim.c"
EXPORTS=$(grep -o "EXPORTS='[^']*'" "$here/gc/build-reactor.sh" | sed "s/EXPORTS='//;s/'$//")

emcc $COMMON "$rt/gc/src/mmc.c" "$here/cback/interop-native.c" "$out/membase.c" \
    -O2 -I"$rt/gc/api" -I"$rt/gc/src" -I"$rt" \
    -DNDEBUG -DGC_PRECISE_ROOTS=1 -DGC_NO_BACKGROUND_THREAD=1 -DGC_PARALLEL=0 \
    -DGC_ATTRS="\"$rt/gc/api/mmc-attrs.h\"" -DGC_EMBEDDER="\"$rt/fpprt-embedder.h\"" \
    --no-entry -s STANDALONE_WASM -s PURE_WASI=1 -s ALLOW_MEMORY_GROWTH=1 \
    -s ERROR_ON_UNDEFINED_SYMBOLS=0 \
    -s EXPORTED_FUNCTIONS="$EXPORTS,_c_check_sizes,_c_sum_v2d,_c_scale_v2d,_c_sum_i32,_c_ray_len" \
    -o "$out/reactor.wasm" 2>"$out/emcc.log" \
    || { echo "C INTEROP (lowir) REACTOR BUILD FAILED"; tail -5 "$out/emcc.log"; exit 1; }

FPP_EXTERN_MODULE=fpprt FPP_REACTOR="$out/reactor.wasm" "$fpp" build --gc -o "$out/iop.wasm" \
    "$here/cback/interop.fpp" > "$out/build.log" 2>&1 \
    || { echo "C INTEROP (lowir) BUILD FAILED"; sed -n '1,10p' "$out/build.log"; exit 1; }

"$wt" run -W gc=y,exceptions=y --env FPPRT_HEAP_MB=64 "$out/iop.wasm" \
    > "$out/got.txt" 2>"$out/trap.txt" \
    || { echo "C INTEROP (lowir) TRAPPED"; tail -4 "$out/trap.txt"; exit 1; }

cat > "$out/want.txt" <<'EOF'
16
12
3
16
32
1
10
10
40
100
5
done
EOF
diff -u "$out/want.txt" "$out/got.txt" || { echo "C INTEROP (lowir) FAILED"; exit 1; }
echo "C INTEROP OK (lowir, emcc reactor: struct layout, pinning, extern calls)"
