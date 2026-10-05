#!/usr/bin/env bash
# Build the PLATFORM-SPECIFIC .vsix files: each carries a self-contained
# compiler (fpp) and language server (Fpp.Lsp) for one platform under
# bin/<node-platform>-<arch>/, so installing the extension is all a user does.
#   ./package.sh                 # every target
#   ./package.sh linux-x64       # one: linux-x64 | darwin-arm64 | darwin-x64 | win32-x64
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
cd "$here"
targets=("${@:-linux-x64 darwin-arm64 win32-x64}")
[ $# -eq 0 ] && targets=(linux-x64 darwin-arm64 win32-x64)
# the three wasm tools the compiler and F++: Run use, from their releases,
# cached across runs. binaryen ships ~100 tools; only wasm-merge is taken.
BINARYEN=version_133
WASM_TOOLS=1.261.0
WASMTIME=v49.0.2
ESBUILD=0.28.2
cache="$here/.tools-cache"; mkdir -p "$cache"
fetch() { # url -> cached file
    local f="$cache/$(basename "$1")"
    [ -s "$f" ] || curl -sSfL "$1" -o "$f"
    echo "$f"
}
tools_for() { # target outdir
    local t="$1" dst="$2" bin_arch wt_arch ext="" x
    case "$t" in
        linux-x64) bin_arch=x86_64-linux; wt_arch=x86_64-linux ;;
        darwin-arm64) bin_arch=arm64-macos; wt_arch=aarch64-macos ;;
        darwin-x64) bin_arch=x86_64-macos; wt_arch=x86_64-macos ;;
        win32-x64) bin_arch=x86_64-windows; wt_arch=x86_64-windows; ext=.exe ;;
    esac
    mkdir -p "$dst"; x=$(mktemp -d)
    tar -xzf "$(fetch "https://github.com/WebAssembly/binaryen/releases/download/$BINARYEN/binaryen-$BINARYEN-$bin_arch.tar.gz")" -C "$x"
    cp "$x/binaryen-$BINARYEN/bin/wasm-merge$ext" "$dst/"
    # a dynamically linked build (macOS) loads its library from ../lib; the
    # Windows tarball's lib/ is a static import library, not needed to run
    for so in "$x/binaryen-$BINARYEN"/lib/*.dylib "$x/binaryen-$BINARYEN"/lib/*.so*; do
        [ -e "$so" ] && mkdir -p "$dst/../lib" && cp "$so" "$dst/../lib/"
    done
    if [ "$t" = win32-x64 ]; then
        unzip -q -o "$(fetch "https://github.com/bytecodealliance/wasm-tools/releases/download/v$WASM_TOOLS/wasm-tools-$WASM_TOOLS-$wt_arch.zip")" -d "$x"
        unzip -q -o "$(fetch "https://github.com/bytecodealliance/wasmtime/releases/download/$WASMTIME/wasmtime-$WASMTIME-$wt_arch.zip")" -d "$x"
    else
        tar -xzf "$(fetch "https://github.com/bytecodealliance/wasm-tools/releases/download/v$WASM_TOOLS/wasm-tools-$WASM_TOOLS-$wt_arch.tar.gz")" -C "$x"
        tar -xJf "$(fetch "https://github.com/bytecodealliance/wasmtime/releases/download/$WASMTIME/wasmtime-$WASMTIME-$wt_arch.tar.xz")" -C "$x"
    fi
    # esbuild flattens a browser build into one app.mjs (the CLI finds it in
    # tools/): the platform package npm itself would install, no Node needed
    mkdir -p "$x/esb"
    tar -xzf "$(fetch "https://registry.npmjs.org/@esbuild/$t/-/$t-$ESBUILD.tgz")" -C "$x/esb"
    if [ "$t" = win32-x64 ]; then cp "$x/esb/package/esbuild.exe" "$dst/"; else cp "$x/esb/package/bin/esbuild" "$dst/"; fi
    cp "$x/wasm-tools-$WASM_TOOLS-$wt_arch/wasm-tools$ext" "$dst/"
    cp "$x/wasmtime-$WASMTIME-$wt_arch/wasmtime$ext" "$dst/"
    rm -rf "$x"
}
npm install --silent
npx tsc -p ./
version=$(node -p "require('./package.json').version")
for t in "${targets[@]}"; do
    case "$t" in
        linux-x64) rid=linux-x64 ;;
        darwin-arm64) rid=osx-arm64 ;;
        darwin-x64) rid=osx-x64 ;;
        win32-x64) rid=win-x64 ;;
        *) echo "unknown target $t"; exit 2 ;;
    esac
    rm -rf bin
    out="bin/$t"
    # ONE directory for both: the .NET runtime ships once
    dotnet publish "$root/src/Fpp.Lsp/Fpp.Lsp.fsproj" -c Release -r "$rid" --self-contained -o "$out" -v quiet -nologo
    dotnet publish "$root/src/Fpp.Cli/Fpp.Cli.fsproj" -c Release -r "$rid" --self-contained -o "$out" -v quiet -nologo
    tools_for "$t" "$out/tools"
    npx --yes @vscode/vsce package --target "$t" --allow-missing-repository --skip-license -o "fpp-$t-$version.vsix"
done
rm -rf bin
ls -la *.vsix
