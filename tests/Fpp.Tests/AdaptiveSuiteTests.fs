module Fpp.Tests.AdaptiveSuiteTests

open Expecto
open Fpp

// The fourth gate: the FSharp.Data.Adaptive port RUNS. The library is
// regenerated from its checkout by the port driver, concatenated with the
// hand-ported test suite, compiled, and executed under wasmtime — the
// suite's own "PASSED n FAILED 0" line is the assertion. This is the gate
// that catches what inference and the fixpoints cannot: a representation
// split, a mis-stamped clone, a closure reading the wrong cell — every one
// of those was found by running, not by checking.
//
// The FSharp.Data.Adaptive checkout is an external input; without it the
// gate SKIPS loudly rather than passing silently.

let private adaptiveRoot =
    let home = System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile
    home + "/projects/FSharp.Data.Adaptive/src/FSharp.Data.Adaptive"

/// A child process, BOUNDED. Nothing bounded this before, and a wasmtime
/// running the suite hung and spun a core for 8.6 days before anyone noticed
/// — a test that never finishes is not a test that passes.
///
/// The reads are async on purpose: `ReadToEnd` blocks until the pipe closes,
/// so a child that hangs WITHOUT printing never reaches `WaitForExit` and no
/// timeout on that call can fire. That is the shape the hang actually had.
let private run (exe : string) (args : string) : string * string * int =
    let psi = System.Diagnostics.ProcessStartInfo(exe, args)
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    use p = System.Diagnostics.Process.Start psi
    let ot = p.StandardOutput.ReadToEndAsync()
    let et = p.StandardError.ReadToEndAsync()
    // the suite runs in ~90 s; ten minutes is a hang on any machine
    if not (p.WaitForExit (10 * 60 * 1000)) then
        (try p.Kill true with _ -> ())
        failwithf "%s did not finish within 10 minutes — killed (it normally takes ~90s)" exe
    ot.Result, et.Result, p.ExitCode

[<Tests>]
let adaptiveSuiteTests =
    // sequenced: an eight-minute in-process compile sharing the runner with
    // the parallel batch starves it — three unrelated tests flaked when
    // this ran alongside them
    testSequenced <| testList "adaptive suite" [
        // the parallel gate driver (tests/run-gates.sh --full) runs this
        // eight-minute compile as its OWN concurrent job and skips it here,
        // so the rest of the suite finishes in half the wall clock
        if not (isNull (System.Environment.GetEnvironmentVariable "FPP_GATE_SKIP_ADAPTIVE")) then
            ptest "the ported library's test suite runs green (SKIPPED: FPP_GATE_SKIP_ADAPTIVE, run separately)" { () }
        elif not (System.IO.Directory.Exists adaptiveRoot) then
            ptest "the ported library's test suite runs green (SKIPPED: no FSharp.Data.Adaptive checkout)" { () }
        else
            test "the ported library's test suite runs green" {
                let root = System.IO.Path.GetFullPath (__SOURCE_DIRECTORY__ + "/../..")
                let tmp = System.IO.Path.GetTempPath() + "fpp-adaptive-gate"
                System.IO.Directory.CreateDirectory tmp |> ignore
                let libPath = tmp + "/lib.fpp"
                let o, e, code =
                    run "python3" (root + "/tests/port-adaptive.py " + adaptiveRoot + " " + libPath)
                Expect.equal code 0 ("port driver runs: " + o + e)
                let suiteSrc =
                    System.IO.File.ReadAllText libPath
                    + System.IO.File.ReadAllText (root + "/tests/adaptive-suite/Tests.fpp")
                let ws = Workspace()
                ws.SetFileText "adaptive-suite.fpp" suiteSrc
                let bytes, errs = ws.EmitProgramWasmPreload ()
                Expect.isEmpty errs "the suite compiles with zero errors"
                let wasmPath = tmp + "/suite.wasm"
                System.IO.File.WriteAllBytes(wasmPath, bytes)
                let home = System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile
                // THE HEAP HAS TO BE SMALL ENOUGH THAT IT COLLECTS. At 256 MB
                // this suite ran to completion without a SINGLE collection —
                // 100 tests of the allocator and none of the collector, which
                // is how a GC defect in the ported library sits here unseen.
                //
                // This runs the SEMI shakeout, which moves every object on
                // every collection, so the number of collections is the whole
                // value of this gate. THE NUMBER TRACKS THE DEFECT: the suite
                // used to trap below 112 MB, then below 96, and now runs from
                // 16 MB up — 24 MB collects EIGHT times where 96 MB collected
                // twice, so this is four times the collector exercise the gate
                // used to get. Lower it again when the floor moves again; a
                // gate parked far above the floor sees nothing.
                //
                // EVERY SIZE FROM 16 MB TO 256 MB NOW PASSES. The two defects
                // that made particular sizes trap are fixed (PLAN-PRECISE-GC.md):
                // a shadow stack whose DEPTH depended on a runtime witness, and
                // a cell allocation that no safepoint wrapped. 16 MB collects
                // nine times, so that is where this gate belongs.
                let out, err, rc =
                    run (home + "/.wasmtime/bin/wasmtime")
                        ("run -W function-references=y,gc=y,exceptions=y --env FPPRT_HEAP_MB=16 --env FPP_GC_LOG=1 --preload fpprt="
                         + Fpp.Tests.WasmRun.reactor + " " + wasmPath)
                Expect.equal rc 0 ("the suite runs to exit 0: " + err)
                // ...and a run that did not collect has not tested the
                // collector, so it FAILS rather than passing quietly.
                let collections =
                    err.Split '\n' |> Array.filter (fun l -> l.StartsWith "[gc ") |> Array.length
                Expect.isGreaterThan collections 0
                    "the suite must COLLECT: no collection means the collector was never exercised"
                let last =
                    out.Split '\n'
                    |> Array.filter (fun l -> l.StartsWith "PASSED ")
                    |> Array.tryLast
                match last with
                | Some line ->
                    Expect.stringEnds line "FAILED 0" ("no failures: " + line)
                    let passed =
                        line.Split ' ' |> Array.item 1 |> int
                    Expect.isGreaterThanOrEqual passed 100
                        "the suite has not shrunk below its 100-test baseline"
                | None -> failwithf "no PASSED line in output: %s" out
            }
    ]
