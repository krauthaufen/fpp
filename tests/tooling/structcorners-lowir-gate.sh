#!/usr/bin/env bash
# STRUCT CORNERS ON THE LOWIR BACKEND. Expected output pinned from `dotnet fsi`; this
# subject was gated only through the C backend until the by-value defects it
# was the sole witness to were fixed.
set -e
here=$(cd "$(dirname "$0")" && pwd)
. "$here/lowir-gate-lib.sh"
lowir_gate "$here/cback/structcorners.fpp" "STRUCT CORNERS (lowir)" <<'WANT'
42 2
55 fiftyfive
0
true
v42 x3
v10 changed
42 2
42 77
2 99
2 a
2 a
100
7 z
WANT
