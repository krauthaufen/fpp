#!/usr/bin/env bash
# RENAME across every kind of name — types, records and their fields, unions
# and cases, classes, interfaces, abstract/default/override/interface members,
# properties, modules, functions, values, parameters — started from the
# definition and from uses. Each renamed program must build and print what the
# original printed. A rename that edits a wrong span (a member matched by its
# OWNER alone once turned `this.Describe` into `this.NameZzribe`) or misses one
# spelling (an interface implementation, a record label) breaks the build or
# the output.
set -u
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
wt="$root/.wasmtime/bin/wasmtime"; [ -x "$wt" ] || wt="$HOME/.wasmtime/bin/wasmtime"
out=$(mktemp -d)
dotnet fsi "$here/rename/harness.fsx" "$out" "$wt" > "$out/report.txt" 2>&1
bad=$(grep -cvE "^\S.* ok +\(" "$out/report.txt" | tr -d ' ')
n=$(grep -cE " ok +\(" "$out/report.txt" | tr -d ' ')
if [ "$n" -ge 30 ] && ! grep -qE "BROKEN|CHANGED|NOTHING|NOT FOUND|rror" "$out/report.txt"; then
    echo "RENAME OK ($n renames build and print the original output)"
    rm -rf "$out"
else
    echo "RENAME FAILED (see $out/report.txt)"; grep -vE " ok +\(" "$out/report.txt" | head -20; exit 1
fi
