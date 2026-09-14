#!/usr/bin/env bash
# REAL PINNABLE ON THE LOWIR BACKEND, through emscripten.
#
# pinnable.fpp pins arrays, strings and STACK STRUCTS with `fixed`, handing the
# addresses to C in pinnable-native.c. Identical expected output to the
# C-backend gate.
#
# `fixed &local` on a by-value struct has no address to give: its fields ARE
# registers here, which is the point of the by-value ABI. So it bounces through
# a pinned heap temp and copies back at scope exit — the C backend hands over
# `&local` because it has a real stack slot to point at. An array element pins
# in place, so C writes land in the array itself.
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
    echo "PINNABLE (lowir): SKIP (no emcc)"; exit 0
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

emcc $COMMON "$rt/gc/src/mmc.c" "$here/cback/pinnable-native.c" "$out/membase.c" \
    -O2 -I"$rt/gc/api" -I"$rt/gc/src" -I"$rt" \
    -DNDEBUG -DGC_PRECISE_ROOTS=1 -DGC_NO_BACKGROUND_THREAD=1 -DGC_PARALLEL=0 \
    -DGC_ATTRS="\"$rt/gc/api/mmc-attrs.h\"" -DGC_EMBEDDER="\"$rt/fpprt-embedder.h\"" \
    --no-entry -s STANDALONE_WASM -s PURE_WASI=1 -s ALLOW_MEMORY_GROWTH=1 \
    -s ERROR_ON_UNDEFINED_SYMBOLS=0 \
    -s EXPORTED_FUNCTIONS="$EXPORTS,_c_sum2,_c_first,_c_bump" \
    -o "$out/reactor.wasm" 2>"$out/emcc.log" \
    || { echo "PINNABLE (lowir) REACTOR BUILD FAILED"; tail -5 "$out/emcc.log"; exit 1; }

FPP_EXTERN_MODULE=fpprt FPP_REACTOR="$out/reactor.wasm" "$fpp" build --gc -o "$out/iop.wasm" \
    "$here/cback/pinnable.fpp" > "$out/build.log" 2>&1 \
    || { echo "PINNABLE (lowir) BUILD FAILED"; sed -n '1,10p' "$out/build.log"; exit 1; }

"$wt" run -W gc=y,exceptions=y --env FPPRT_HEAP_MB=64 "$out/iop.wasm" \
    > "$out/got.txt" 2>"$out/trap.txt" \
    || { echo "PINNABLE (lowir) TRAPPED"; tail -4 "$out/trap.txt"; exit 1; }

cat > "$out/want.txt" <<'EOF'
10
72
11
17
ok
EOF
diff -u "$out/want.txt" "$out/got.txt" || { echo "PINNABLE (lowir) FAILED"; exit 1; }

# THE SEALS, which are a front-end matter and hold on every backend: a ref
# element refuses to pin, and Unmanaged refuses to be claimed by hand
printf 'let a = [| "x" |]\nlet go =\n    use p = fixed a\n    print p\n' > "$out/bad1.fpp"
"$fpp" check "$out/bad1.fpp" 2>&1 | grep -q "no instance Unmanaged<string>" \
    || { echo "PINNABLE (lowir) FAILED: a ref element was allowed to pin"; exit 1; }
printf 'type Foo = { A : int }\ninstance Unmanaged<Foo>\n' > "$out/bad2.fpp"
"$fpp" check "$out/bad2.fpp" 2>&1 | grep -q "solved by the compiler" \
    || { echo "PINNABLE (lowir) FAILED: a hand-written Unmanaged was accepted"; exit 1; }
echo "PINNABLE OK (lowir, emcc reactor: fixed over arrays, strings, stack structs)"
