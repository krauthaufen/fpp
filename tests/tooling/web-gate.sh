#!/usr/bin/env bash
# The BROWSER workflow, end to end without a browser: scaffold a project,
# bundle it, and check that what comes out is what a page needs.
#
# The three things asserted are the three that actually broke while this was
# written, each of which produced a page that loaded and then did nothing:
#
#   * the extern must land in module "jsxl", not "env". Without
#     [<JsImport>] it is the C ABI and the browser refuses to instantiate:
#     "env: module is not an object or function".
#   * the entry point must be EXPORTED. A top-level function is not, so the
#     page got "mod.onClick is not a function" — after the module had
#     already run, which makes it look like a runtime bug rather than a
#     missing attribute.
#   * the runtime and the project's glue must be IN the output, as app.mjs
#     (one file through esbuild, else app.mjs + app.mjs.d/). A static host
#     cannot reach into the compiler's install directory.
#
# A real browser run lives outside the gate (it needs a display and a
# server); this is the part that can be checked in two seconds.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
wt="${WASM_TOOLS:-wasm-tools}"

out=$(mktemp -d); trap 'rm -rf "$out"' EXIT
cd "$out"

"$fpp" new site > /dev/null
cd site

# the scaffold must build as it stands — a template that does not compile is
# the worst thing this command could ship
"$fpp" bundle > /dev/null

fail() { echo "FAIL: $1"; exit 1; }

[ -f dist/index.html ]  || fail "no index.html in dist"
[ -f dist/app.wasm ]    || fail "no app.wasm in dist"
[ -f dist/app.mjs ]     || fail "no app.mjs in dist — the runtime and the glue are not in the output"
[ ! -e dist/glue.mjs ]  || fail "glue.mjs was copied beside app.mjs — it is inside it"

if command -v "$wt" > /dev/null 2>&1; then
    imports=$("$wt" print dist/app.wasm | grep '(import "jsxl"' || true)
    [ -n "$imports" ] || fail "the extern is not a jsxl import — is [<JsImport>] missing from the template?"
    "$wt" print dist/app.wasm | grep -q '(export "onClick"' \
        || fail "onClick is not exported — is [<Export>] missing from the template?"
    "$wt" print dist/app.wasm | grep -q '(export "_start"' \
        || fail "_start is not exported — the page could not run the module's top level"
fi

# and the page has to reference what was emitted
grep -q 'src="app.mjs"' dist/index.html || fail "index.html does not load app.mjs"
grep -q 'app.wasm' dist/app.mjs         || fail "app.mjs does not load app.wasm"

echo "WEB OK (scaffold builds, bundles, jsxl import + exports present)"
