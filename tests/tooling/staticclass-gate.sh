#!/usr/bin/env bash
# Constrained generic statics reaching DERIVED instances build under --strict
# (see staticclass.fpp), and a plugin sees a nested module's full name. No
# oracle: `class`/`instance` are F++-only, so the answers are written here.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
"$fpp" build --strict -o "$out/sc.wasm" "$here/staticclass.fpp" > "$out/build.log" 2>&1 || {
    echo "STATICCLASS BUILD FAILED"; head -5 "$out/build.log"; exit 1; }
got=$(wasmtime run -W exceptions=y,gc=y "$out/sc.wasm" 2>&1) || {
    echo "STATICCLASS TRAPPED"; echo "$got" | tail -3; exit 1; }
[ "$got" = "2 2 | 1 1 1 | p:7/1 | 2 3 4294967295 | 2 | 0 0" ] || { echo "STATICCLASS FAILED: $got"; exit 1; }
# typeDeclsOf: a nested module's types carry the ENCLOSING module's path
cat > "$out/pm.fsx" <<FSX
#r "$root/src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"
let ws = Fpp.Workspace()
let p = "$out/m.fpp"
ws.SetFileText p "module Fpp.Base\nmodule Nested =\n    type R<'a> = { v : 'a }\n    let f (x : R<int>) = x\n"
for t in Fpp.Core.Plugins.typeDeclsOf p (ws.ParseRaw p).Root do printfn "%s %s" t.TName t.TModule
FSX
pm=$(dotnet fsi "$out/pm.fsx" 2>&1)
[ "$pm" = "R Fpp.Base.Nested" ] || { echo "STATICCLASS plugin module name: $pm"; exit 1; }
echo "STATICCLASS OK (derived-instance statics under --strict, static extension, constructor-let and secondary-ctor dispatch, explicit type args on a static, nested module metadata)"
