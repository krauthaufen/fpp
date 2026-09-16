#!/usr/bin/env bash
# A struct carrying REFERENCES survives collection — by value, nested, in a
# mutable global and in an array. The by-value struct ABI writes its result
# through `$ssp`, which the collector never scans, so a reference leaf must
# take the heap path instead; this gate is the property that has to hold
# whichever path it takes. Run at a SMALL heap so it actually collects.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
FPP_REACTOR="$here/fpprt_reactor.wasm" "$fpp" build --gc -o "$out/refstruct.wasm" "$here/refstruct.fpp"
fail=0
for mb in 4 8 16; do
  got=$(wasmtime run -W exceptions=y,gc=y --env FPPRT_HEAP_MB=$mb --env FPP_GC_LOG=1 "$out/refstruct.wasm" 2>"$out/err.$mb" | tail -1)
  gcs=$(grep -c '^\[gc ' "$out/err.$mb" || true)
  case "$got" in
    "REFSTRUCT OK"*) ;;
    *) echo "REFSTRUCT FAILED at ${mb}MB: $got"; fail=1 ;;
  esac
  # a run that did not collect has not tested anything
  if [ "$gcs" -lt 1 ]; then echo "REFSTRUCT: no collection at ${mb}MB"; fail=1; fi
done
if [ "$fail" = 0 ]; then echo "REFSTRUCT OK (ref-carrying struct survives collection: by value, nested, global, array)"; else exit 1; fi
