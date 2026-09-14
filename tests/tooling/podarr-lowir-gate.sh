#!/usr/bin/env bash
# POD ARRAYS ON THE LOWIR BACKEND. Expected output pinned from `dotnet fsi`; this
# subject was gated only through the C backend until the by-value defects it
# was the sole witness to were fixed.
set -e
here=$(cd "$(dirname "$0")" && pwd)
. "$here/lowir-gate-lib.sh"
lowir_gate "$here/cback/podarr.fpp" "POD ARRAYS (lowir)" <<'WANT'
7
100
0
5
hi
99
changed
0
124750
true
s123
x9
WANT
