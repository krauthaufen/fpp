#!/usr/bin/env bash
# Parallel gate driver. Every gate script is hermetic (mktemp sandbox, no
# rebuild, read-only use of the Release fpp binary), so they run
# CONCURRENTLY up to the core count instead of one after another.
#
#   ./run-gates.sh            # all tooling gates + conformance (~fastest)
#   ./run-gates.sh --full     # also fixpoint, fixpoint self, unit suite —
#                             # the three heavyweights, started FIRST so the
#                             # small gates fill in around them
#   ./run-gates.sh name ...   # just the named gates (basename, no .sh)
#
# The compiler is NOT built here: build once, then gate. A failed build
# leaves the old binary in place — check the build's own error count.
set -u
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/.." && pwd)
logs=$(mktemp -d); trap 'rm -rf "$logs"' EXIT
jobs=$(nproc 2>/dev/null || echo 4)

# The unit gates run `dotnet run --no-build`, so they use the TEST project's
# own copy of Fpp.Compiler.dll. Build only src/ and that copy stays behind —
# the unit suite then reports green for the PREVIOUS compiler while every other
# gate tests the new one. Caught for real: a runtime ABI change passed 40 gates
# and the stale copy's artifact failed to instantiate against the new reactor.
tdll="$root/tests/Fpp.Tests/bin/Release/net10.0/Fpp.Compiler.dll"
sdll="$root/src/Fpp.Compiler/bin/Release/net10.0/Fpp.Compiler.dll"
if [ -f "$sdll" ] && [ -f "$tdll" ] && [ "$sdll" -nt "$tdll" ]; then
  echo "STALE: tests/Fpp.Tests has an older Fpp.Compiler.dll than src/." >&2
  echo "  the unit gates would test the previous compiler — build it first:" >&2
  echo "  dotnet build $root/tests/Fpp.Tests/Fpp.Tests.fsproj -c Release" >&2
  exit 2
fi

full=0
only=()
for a in "$@"; do
  case "$a" in
    --full) full=1 ;;
    *) only+=("$a") ;;
  esac
done

# name|command — conformance counts as one gate (its own runner is serial
# but cheap per suite; the heavy oracle side is cached in expected/)
gates=()
# EVERY `*-gate.sh` UNDER tooling/cback IS REGISTERED HERE, by glob. Adding a
# `gates+=` line for one of them registers it TWICE — and two copies of the
# same gate run CONCURRENTLY under the job runner. That is not merely wasted
# work: `native-selfhost-gate` emits into one fixed directory, so the two
# copies clobbered each other's translation units mid-build and the link came
# back with 383 undefined `f__blam…` symbols. It looked like a miscompile that
# came and went with the prelude's length, and it was two jobs in one
# directory. (The emit directory is per-run now as well — belt and braces,
# since a developer running the gate beside a battery would collide the same
# way.) Register a gate here ONLY if it lives somewhere else.
for g in "$here"/tooling/cback/*-gate.sh; do
  gates+=("$(basename "$g" .sh)|$g")
done
# THE LANGUAGE GATES RUN ON LOWIR. They used to run only through the C
# backend, which was the only thing watching by-value struct semantics — and
# porting them found four defects it had been quietly getting right. Same
# sources, same fsi-pinned expectations, both collectors.
#
# The native gates — mobile, parallel, gcuniq — went with the native target.
# gcuniq asserts a uniqueness query its own header calls native-only: the
# conservative answer ("copied") is correct everywhere else.
#
# Two gates still build C, and neither is about native as a TARGET: ifdef
# checks that `#if JS` / `#if NATIVE` keep their code apart (it needs a second
# target to compare), and pkg-gate compiles a restored package natively as one
# of its legs.
# NATIVE PARITY: the LowIR -> C emitter at word 8, against the wasm oracle.
# This is the only gate that runs the value model at a word size other than
# four, which is what makes it worth its minutes — every bug it has found was
# a place where wasm32 makes two different things look identical.
# ...and the SAME gate over every conformance suite. This is the one that
# proves the native backend rather than sampling it: 120 programs, each built
# by cc and diffed against the wasm oracle. It is the long pole of this suite
# and worth it — the wasm side has a fixpoint to hold it honest and the native
# side has only this.
gates+=("native-sweep|$here/tooling/cback/native-sweep.sh")
# THE NATIVE TWIN OF THE FIXPOINT. The compiler's own sources through
# LowIR -> C, built with cc, and its answer must equal the .NET-built
# compiler's byte for byte. The default corpus keeps it to ~3 minutes; run
# `native-selfhost-gate.sh self` by hand for the full compiler-compiles-itself
# leg, which is the same check on the largest program there is.
# the runtime-facing paths the conformance sweep never touches: cleanup,
# weak references, pinning. A gap there is invisible to 120 green suites.
gates+=("gstruct-lowir-gate|$here/tooling/gstruct-lowir-gate.sh")
gates+=("byref-lowir-gate|$here/tooling/byref-lowir-gate.sh")
gates+=("mstruct-lowir-gate|$here/tooling/mstruct-lowir-gate.sh")
gates+=("structcorners-lowir-gate|$here/tooling/structcorners-lowir-gate.sh")
gates+=("podarr-lowir-gate|$here/tooling/podarr-lowir-gate.sh")
gates+=("rename-gate|$here/tooling/rename-gate.sh")
gates+=("interop-lowir-gate|$here/tooling/interop-lowir-gate.sh")
gates+=("pinnable-lowir-gate|$here/tooling/pinnable-lowir-gate.sh")
gates+=("hkt-gate|$here/tooling/hkt-gate.sh")
gates+=("classconst-gate|$here/tooling/classconst-gate.sh")
gates+=("staticclass-gate|$here/tooling/staticclass-gate.sh")
gates+=("typewitness-gate|$here/tooling/typewitness-gate.sh")
# arrays compare by REFERENCE through the generic route too — no fsi oracle
# for this one, F# compares arrays structurally (DIVERGENCES.md)
gates+=("arrayeq-gate|$here/tooling/arrayeq-gate.sh")
# an enum case IS its integer: no kind decision may call it a pointer
gates+=("enumref-gate|$here/tooling/gc/enumref-gate.sh")
gates+=("fnidentity-gate|$here/tooling/fnidentity-gate.sh")
gates+=("builtin-extension-gate|$here/tooling/builtin-extension-gate.sh")
gates+=("crossfile-gate|$here/tooling/crossfile-gate.sh")
gates+=("ce-yieldmix-gate|$here/tooling/ce-yieldmix-gate.sh")
gates+=("pkg-gate|$here/tooling/pkg-gate.sh")
[ -x "$here/tooling/jsinterop/jsinterop-gate.sh" ] && gates+=("jsinterop-gate|$here/tooling/jsinterop/jsinterop-gate.sh")
[ -x "$here/tooling/gc/cleanup-gate.sh" ] && gates+=("cleanup-gate|$here/tooling/gc/cleanup-gate.sh")
[ -x "$here/tooling/gc/weak-gate.sh" ] && gates+=("weak-gate|$here/tooling/gc/weak-gate.sh")
[ -x "$here/tooling/gc/noalloc-gate.sh" ] && gates+=("noalloc-gate|$here/tooling/gc/noalloc-gate.sh")
[ -x "$here/tooling/gc/refstruct-gate.sh" ] && gates+=("refstruct-gate|$here/tooling/gc/refstruct-gate.sh")
gates+=("conformance|$here/conformance/run.sh")
# the benchmarks as a regression check: answers, bounds-check counts, and
# times under a loose ceiling. --full only — it runs every benchmark three
# times and is minutes of wall clock.
[ "$full" = 1 ] && gates+=("perf-regress|$here/tooling/perf/regress.sh")
gates+=("conformance-neg|$here/conformance/neg.sh")
gates+=("web-gate|$here/tooling/web-gate.sh")
gates+=("jsbundle-gate|$here/tooling/jsbundle-gate.sh")
if [ "$full" = 1 ]; then
  # heaviest first, so they overlap the whole small-gate tail. The unit
  # suite's sequenced adaptive test (an 8-minute in-process compile) runs
  # as its OWN job: FPP_GATE_SKIP_ADAPTIVE skips it in the main run and
  # the filtered job runs only it.
  # the two fixpoint modes share GetTempPath()/fpp-fixpoint — give each
  # its own TMPDIR so they can run concurrently
  mkdir -p "$logs/tmp-self" "$logs/tmp-corpus"
  mkdir -p "$logs/tmp-linself"
  gates=("fixpoint-linself|TMPDIR=$logs/tmp-linself dotnet fsi $root/tests/bootstrap/fixpoint.fsx linear self"
         "unit-adaptive|dotnet run -c Release --no-build --project $root/tests/Fpp.Tests -- --filter-test-list 'adaptive suite'"
         "unit-suite|FPP_GATE_SKIP_ADAPTIVE=1 dotnet run -c Release --no-build --project $root/tests/Fpp.Tests"
         "fixpoint-lincorpus|TMPDIR=$logs/tmp-corpus dotnet fsi $root/tests/bootstrap/fixpoint.fsx linear"
         "${gates[@]}")
fi

if [ ${#only[@]} -gt 0 ]; then
  filtered=()
  for g in "${gates[@]}"; do
    n=${g%%|*}
    for o in "${only[@]}"; do [ "$n" = "$o" ] && filtered+=("$g"); done
  done
  gates=("${filtered[@]}")
fi

running=0
pids=()
names=()
start=$(date +%s)
for g in "${gates[@]}"; do
  n=${g%%|*}; cmd=${g#*|}
  while [ "$(jobs -rp | wc -l)" -ge "$jobs" ]; do wait -n || true; done
  ( bash -c "$cmd" >"$logs/$n.log" 2>&1; echo $? > "$logs/$n.rc" ) &
  pids+=($!); names+=("$n")
done
wait

pass=0; fail=0
for n in "${names[@]}"; do
  rc=$(cat "$logs/$n.rc" 2>/dev/null || echo 99)
  if [ "$rc" = 0 ]; then
    printf 'OK      %-22s %s\n' "$n" "$(tail -1 "$logs/$n.log")"
    pass=$((pass+1))
  else
    printf 'FAIL    %-22s (rc=%s)\n' "$n" "$rc"
    tail -5 "$logs/$n.log" | sed 's/^/        /'
    fail=$((fail+1))
  fi
done
echo "GATES: $pass ok, $fail failed in $(( $(date +%s) - start ))s (jobs=$jobs)"
[ "$fail" = 0 ]
