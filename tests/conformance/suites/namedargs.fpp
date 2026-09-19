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

// OVERLOADS, where the written label is itself the discriminator. Two of
// these declare `tessellation`, and only the last can take a call that omits
// `color` — picking by the label alone chose the other and the reorder then
// refused, leaving the call to reach the backend as a stub.
type S =
    static member Sphere (color : string) = 0
    static member Sphere (radius : float, color : string, ?tessellation : int) = defaultArg tessellation 32
    static member Sphere (radius : float, ?color : int, ?tessellation : int) = defaultArg tessellation 32

// …and when several candidates cover the label AND the argument count, only
// the POSITIONAL TYPES tell them apart. Taking the first that covered chose
// the `string` one and `P.Sphere(2.0, tessellation = 8)` was rejected
// "string vs float".
type P =
    static member Sphere (radius : string, ?color : int, ?tessellation : int) = 100 + defaultArg tessellation 32
    static member Sphere (radius : float, ?color : int, ?tessellation : int) = 200 + defaultArg tessellation 32

// the consumer's shape: a wrapper type, a bare scalar and a record, each with
// the same trailing optional
type Box<'a>(v : 'a) =
    member b.V = v
type Sphere3d = { C : float; R : float }
type W =
    static member Wire (r : Box<float>, ?tess : int) = 1000 + defaultArg tess 1
    static member Wire (r : float, ?tess : int) = 2000 + defaultArg tess 1
    static member Wire (s : Sphere3d, ?tess : int) = 3000 + defaultArg tess 1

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

// ---- an overloaded static with optionals --------------------------------
check "overload, label picks the one that fits" (S.Sphere(2.0, tessellation = 8)) 8
check "overload, label with a positional too" (S.Sphere(2.0, "red", tessellation = 8)) 8
check "overload, no label at all" (S.Sphere "red") 0
check "overload, optionals omitted" (S.Sphere 2.0) 32

// ---- an optional NAMED past one that is skipped -------------------------
type E() =
    member e.J (x : float, ?t : int, ?u : int) = defaultArg t 1 + defaultArg u 2
let e = E()
check "skips an earlier optional" (e.J(2.0, u = 5)) 6
check "names both optionals" (e.J(2.0, t = 7, u = 5)) 12
check "names them out of order" (e.J(2.0, u = 5, t = 7)) 12
check "names only the first" (e.J(2.0, t = 7)) 9

// ---- several candidates fit the label; the positional TYPE decides -------
check "positional type picks float" (P.Sphere(2.0, tessellation = 8)) 208
check "positional type picks string" (P.Sphere("r", tessellation = 9)) 109
check "wrapper argument" (W.Wire(Box<float>(1.0), tess = 5)) 1005
check "bare scalar argument" (W.Wire(2.0, tess = 6)) 2006
check "record argument" (W.Wire({ C = 1.0; R = 2.0 }, tess = 7)) 3007
check "and with the optional omitted" (W.Wire 2.0) 2001

printfn "DONE tests=%d failures=%d" tests failures
