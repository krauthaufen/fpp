#!/usr/bin/env bash
# THE GC PROGRAMS, NATIVELY. The conformance sweep is all pure computation —
# nothing in it registers a cleanup, takes a weak reference or pins. Those
# are exactly the paths where the C emitter talks to the runtime rather than
# emitting arithmetic, so a gap there is invisible to 120 green suites.
#
# It found one: `$fppin`/`$fppunpin` were unmapped, and the emitted C called
# `fpp_UNMAPPED_$fppin…` — a link error for any program using `fixed`.
#
# Each program's stdout must equal the WASM oracle's, which is what makes
# this parity rather than a snapshot.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
gc="$root/tests/tooling/gc"
# semi first (it copies every object, so a stale pointer faults), then the
# one program semi cannot run: pinning is per-object and only mmc has it.
"$here/native-gate.sh" "$gc/cleanup.fpp" "$gc/weak.fpp" "$gc/enumref.fpp"
NATIVE_GC=mmc "$here/native-gate.sh" "$gc/pin.fpp"
echo "NATIVE GC OK (cleanup, weak, enumref under semi; pin under mmc)"
