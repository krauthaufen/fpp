#!/usr/bin/env bash
# A struct carrying REFERENCES rides the by-value ABI and its leaves survive
# collection — in registers across an allocating call, returned by value, read
# back out of the return block, nested, in a global and in an array.
#
# Three things make this gate mean something, and it was vacuous without each:
#
#   * FPPRT_POISON=1. Copying leaves the old object's bytes intact in from-space
#     and overwrites only the header, so a STALE pointer still reads the right
#     value and every shape here passed while the leaves were unrooted. With the
#     evacuated space overwritten the same read faults at 0xdeadbee9.
#   * a FIXED heap. Growable, this program collected 3 times in 400k iterations
#     and the windows were simply never hit.
#   * env passed with --env. wasmtime does NOT give the guest the host
#     environment, so FPPRT_HEAP_MB/POISON set in the shell reach nothing and
#     the run silently uses defaults.
#
# Both collectors: semi moves every object at every collection (the shakeout),
# mmc is the product one.
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
fail=0
for gc in semi mmc; do
  case "$gc" in
    semi) reactor="$here/fpprt_reactor.wasm" ;;
    mmc)  reactor="$here/fpprt_reactor_mmc.wasm" ;;
  esac
  FPP_REACTOR="$reactor" "$fpp" build --gc -o "$out/refstruct.$gc.wasm" "$here/refstruct.fpp"
  for mb in 2 8; do
    got=$(wasmtime run -W exceptions=y,gc=y \
            --env FPPRT_HEAP_MB=$mb --env FPPRT_HEAP_FIXED=1 \
            --env FPPRT_POISON=1 --env FPP_GC_LOG=1 \
            "$out/refstruct.$gc.wasm" 2>"$out/err.$gc.$mb" | tail -1)
    gcs=$(grep -c '^\[gc ' "$out/err.$gc.$mb" || true)
    case "$got" in
      "REFSTRUCT OK"*) ;;
      *) echo "REFSTRUCT FAILED ($gc, ${mb}MB): $got"; fail=1 ;;
    esac
    # a run that did not collect has not tested anything
    if [ "$gcs" -lt 5 ]; then
      echo "REFSTRUCT: only $gcs collections ($gc, ${mb}MB) — not enough to test"; fail=1
    fi
    # and a semi run where the poison never fired proves only that stale reads
    # are readable, which is exactly the false pass this gate was rewritten to
    # stop. (Poison is the copying collector's; mmc does not evacuate.)
    if [ "$gc" = semi ] && ! grep -q '^\[poison\]' "$out/err.$gc.$mb"; then
      echo "REFSTRUCT: poison never fired ($gc, ${mb}MB)"; fail=1
    fi
  done
done
if [ "$fail" = 0 ]; then
  echo "REFSTRUCT OK (ref-carrying struct by value: registers, return, nested, global, array; one-field wide-scalar struct globals — poisoned, both collectors)"
else exit 1; fi
