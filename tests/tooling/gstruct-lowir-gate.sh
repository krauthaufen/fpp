#!/usr/bin/env bash
# Generic-struct semantics ON THE LOWIR BACKEND: per-stamp layouts, copy on
# binding/assignment, array element isolation, static struct fields. The
# reference is `dotnet fsi`; the expected output is pinned.
#
# This subject used to be gated only through the C backend, and that was the
# only thing watching it: ported here, it failed — no generic struct was
# passed by value at all, so `let mutable b = a` aliased where F# copies.
set -e
here=$(cd "$(dirname "$0")" && pwd)
. "$here/lowir-gate-lib.sh"
lowir_gate "$here/cback/gstruct.fpp" "GENERIC STRUCTS (lowir)" <<'WANT'
1
9
three
1
7 70
true
b
6 60
11
11 12 99
WANT
