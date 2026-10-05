#!/usr/bin/env bash
# LIBRARY-OWNED JAVASCRIPT. A library declares the JS that implements its
# own [<JsImport>] externs (`js` lines) and the files that JS reads (`asset`);
# `fpp pack` carries both, and an app that names only `package shout` gets a
# working browser build — `app.mjs` + `app.wasm` + the asset — without one
# line about the library's JavaScript. Checked both ways the output is made:
# flattened by esbuild (when one is found), and the no-bundler copy under
# app.mjs.d/. The browser legs need the persistent headed Chromium.
#
# What each leg proves:
#   * the package archive carries the entry module, the module it imports
#     relatively, and the asset (a relative import must survive unpacking);
#   * the page's text is "HELLO!!": the library's extern ran (upper-cased),
#     its fppInit ran first and read the asset ("!!");
#   * a second module implementing the same extern is REFUSED at start with a
#     message naming both, never a silent last-wins.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
fix="$here/jsbundle"

out=$(mktemp -d)
srv=""
cleanup() { [ -n "$srv" ] && kill "$srv" 2>/dev/null; rm -rf "$out"; }
trap cleanup EXIT
fail() { echo "FAIL: $1"; exit 1; }

cp -r "$fix/shout" "$fix/app" "$out/"
mkdir -p "$out/reg"
# a registry path is taken as written: make it absolute for this copy
sed -i "s|^registry .*|registry $out/reg|" "$out/app/app.fppproj"
# a private package cache (~/.fpp/pkg), so the gate never sees or leaves a
# real one — HOME for the compiler only: the browser driver lives in the real
# (the dev toolchain is found under the real home: pin it first)
export FPP_WASM_MERGE="${FPP_WASM_MERGE:-$HOME/emsdk/upstream/bin/wasm-merge}"
fpph() { HOME="$out/home" "$fpp" "$@"; }
mkdir -p "$out/home"

fpph pack "$out/shout/shout.fppproj" -o "$out/shout-1.0.0.fpkg" > /dev/null
fpph publish "$out/shout-1.0.0.fpkg" "$out/reg" > /dev/null
entries=$(python3 -c 'import sys,zipfile; print("\n".join(sorted(zipfile.ZipFile(sys.argv[1]).namelist())))' "$out/shout-1.0.0.fpkg")
for want in web/js/shout.mjs web/js/util/upper.mjs web/assets/suffix.txt; do
  echo "$entries" | grep -qx "$want" || fail "the package does not carry $want"
done
manifest=$(python3 -c 'import sys,zipfile; print(zipfile.ZipFile(sys.argv[1]).read("fpkg").decode())' "$out/shout-1.0.0.fpkg")
echo "$manifest" | grep -qx "js web/js/shout.mjs" || fail "manifest lacks the js line: $manifest"
echo "$manifest" | grep -qx "asset web/assets/suffix.txt" || fail "manifest lacks the asset line"

fpph restore "$out/app/app.fppproj" > /dev/null

esb=""
if [ -n "${FPP_ESBUILD:-}" ] && [ "$FPP_ESBUILD" != none ]; then esb=$FPP_ESBUILD
else esb=$(ls "$root"/editors/vscode/.tools-cache/esbuild-*-linux-x64/package/bin/esbuild 2>/dev/null | tail -1 || true)
fi

browser=0
[ -e "$HOME/.headed-chrome/index.js" ] && command -v node > /dev/null && browser=1
port=$((8800 + RANDOM % 100))
serve() {
  [ -n "$srv" ] && kill "$srv" 2>/dev/null
  (cd "$out/app/web" && exec python3 -m http.server "$port" > /dev/null 2>&1) &
  srv=$!
  sleep 1
}
page() { node "$fix/drive.js" "http://localhost:$port/index.html" 0 greeting; }

leg() {   # name, FPP_ESBUILD value
  local name=$1
  rm -rf "$out/app/web/app.mjs" "$out/app/web/app.mjs.d" "$out/app/web/suffix.txt"
  FPP_ESBUILD=$2 fpph build "$out/app/app.fppproj" > "$out/build-$name.log" 2>&1 \
    || { cat "$out/build-$name.log"; fail "$name: build failed"; }
  [ -f "$out/app/web/app.mjs" ] || fail "$name: no app.mjs"
  [ -f "$out/app/web/suffix.txt" ] || fail "$name: the package's asset was not copied beside app.mjs"
  if [ "$name" = esbuild ]; then
    [ ! -e "$out/app/web/app.mjs.d" ] || fail "esbuild: app.mjs is not a single file"
  else
    [ -f "$out/app/web/app.mjs.d/fpp-js.mjs" ] || fail "copy: the runtime is not under app.mjs.d/"
    grep -rq "home/\|/tmp/" "$out/app/web/app.mjs" && fail "copy: build-machine paths leak into app.mjs"
  fi
  if [ $browser = 1 ]; then
    serve
    got=$(page)
    echo "$got" | grep -q '"greeting":"HELLO!!"' || fail "$name: page says $got"
    echo "$got" | grep -q '"errors":\[\]' || fail "$name: page errors: $got"
    echo "ok   $name: HELLO!!"
  else
    echo "ok   $name: built (no headed Chromium — browser leg skipped)"
  fi
}

leg copy none
if [ -n "$esb" ]; then leg esbuild "$esb"; else echo "ok   esbuild leg skipped: no esbuild (FPP_ESBUILD or the editor tools cache)"; fi

# two implementations of one extern: refused, naming both
if [ $browser = 1 ]; then
  echo "js   web/dup.mjs" >> "$out/app/app.fppproj"
  FPP_ESBUILD=none fpph build "$out/app/app.fppproj" > /dev/null 2>&1 || fail "dup: build failed"
  serve
  got=$(page)
  echo "$got" | grep -q "implemented twice (shout.mjs and dup.mjs)" || fail "dup: no collision error: $got"
  echo "ok   a second implementation is refused"
fi
echo "jsbundle-gate: ok"
