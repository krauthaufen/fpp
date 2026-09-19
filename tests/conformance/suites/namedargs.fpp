// A NAMED ARGUMENT'S MARKER MUST BELONG TO EXACTLY ONE CALL.
//
// Inference reorders `f(x, t = 8)` into declaration order and leaves Lower a
// marker saying, per parameter slot, which written element fills it. That
// marker was keyed at the HEAD'S FIRST TOKEN — and in `C().H(2.0, t = 8)` the
// inner `C()` is an application whose head starts at that same token, so BOTH
// nodes found it. The inner one then looked up slot 1 of its own (empty)
// argument list and CRASHED the compiler with an index-out-of-range.
//
// The argument node belongs to exactly one call, so that is where the marker
// is keyed now. The crash needed a FRESH receiver at the call site — `c.H(…)`
// on a bound receiver was fine, which is why it hid.

type A =
    static member F (x : float, ?t : int) = defaultArg t 32
type C() =
    member c.H (x : float, ?t : int) = defaultArg t 32
    member c.G () = 7
type D =
    static member K (x : float, t : int) = t

let mutable tests = 0
let mutable failures = 0
let check (name : string) (got : int) (want : int) : unit =
    tests <- tests + 1
    if got <> want then
        failures <- failures + 1
        printfn "FAIL %s: got %d want %d" name got want

let c = C()

// ---- a named optional, on every receiver shape --------------------------
check "static, named" (A.F(2.0, t = 8)) 8
check "static, omitted" (A.F 2.0) 32
check "bound receiver, named" (c.H(2.0, t = 8)) 8
check "bound receiver, omitted" (c.H 2.0) 32
// the shape that crashed: the receiver is itself a call, so the two
// applications share a first token
check "fresh receiver, named" (C().H(2.0, t = 8)) 8
check "fresh receiver, omitted" (C().H 2.0) 32

// ---- a named REQUIRED parameter still works ----------------------------
check "required parameter, named" (D.K(2.0, t = 8)) 8

// ---- nested calls, so several markers are live at once ------------------
check "named inside named" (A.F(float (C().H(1.0, t = 3)), t = 9)) 9
check "call as the receiver twice" (C().H(float (C().H 2.0), t = 4)) 4

// ---- a named argument beside an ordinary equality -----------------------
// `t = 8` in argument position is a NAME; `x = y` in value position is a
// comparison, and the two must not be confused
let eq = (1 = 1)
check "equality is still equality" (if eq then 1 else 0) 1
check "named beside a comparison" (A.F(2.0, t = (if eq then 5 else 6))) 5

printfn "DONE tests=%d failures=%d" tests failures
