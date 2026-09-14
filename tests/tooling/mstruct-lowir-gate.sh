#!/usr/bin/env bash
# MUTABLE STRUCTS ON THE LOWIR BACKEND. Expected output pinned from `dotnet fsi`; this
# subject was gated only through the C backend until the by-value defects it
# was the sole witness to were fixed.
set -e
here=$(cd "$(dirname "$0")" && pwd)
. "$here/lowir-gate-lib.sh"
lowir_gate "$here/cback/mstruct.fpp" "MUTABLE STRUCTS (lowir)" <<'WANT'
3
42
3
99
42
7
10
11
13
hello
200001
hello
bye
WANT
