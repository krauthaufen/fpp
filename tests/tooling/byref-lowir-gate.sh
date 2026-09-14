#!/usr/bin/env bash
# Byref aliasing ON THE LOWIR BACKEND: `&x` writes through to the original,
# across locals, fields, array elements and calls. Expected output pinned
# from `dotnet fsi`.
set -e
here=$(cd "$(dirname "$0")" && pwd)
. "$here/lowir-gate-lib.sh"
lowir_gate "$here/cback/byref.fpp" "BYREF ALIASING (lowir)" <<'WANT'
11
13
2
9
110
105
7
103
10
55
55
WANT
