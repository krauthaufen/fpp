// A RECORD IS A REFERENCE TYPE. `[<Struct>]` is the opt-in that makes it a
// value type — it is never inferred from the fields happening to be scalars.
//
// The backend packs a `[<Struct>]` record inline as an array element, which
// makes the array store a COPY. That is right for a value type and wrong for a
// reference: F# stores the reference, so mutating the record afterwards shows
// through the array. The packing test used to be "does this record have an
// inline layout", which is true of plain records too — so a plain ALL-SCALAR
// record was packed and silently copied, and `arr.[0] <- r; r.A <- 99` read 1
// here against 99 in fsi, with nothing reported anywhere.
//
// Both halves are checked: a plain record must ALIAS everywhere, and a
// `[<Struct>]` one must COPY.

type Plain = { mutable PA : int; mutable PB : int }
type PlainRef = { mutable RS : string; mutable RK : int }

[<Struct>]
type Val = { mutable VA : int; mutable VB : int }

let mutable tests = 0
let mutable failures = 0

let check (name : string) (got : bool) (want : bool) : unit =
    tests <- tests + 1
    if got <> want then
        failures <- failures + 1
        printfn "FAIL %s: got %b want %b" name got want

// ---- a plain record ALIASES, whatever it holds -------------------------

// through a let binding
let p1 = { PA = 1; PB = 2 }
let alias1 = p1
p1.PA <- 99
check "plain let-binding aliases" (alias1.PA = 99) true

// through an ARRAY element — the case that was wrong
let arr : Plain[] = Array.zeroCreate 4
let p2 = { PA = 1; PB = 2 }
arr.[0] <- p2
p2.PA <- 99
check "plain array element aliases" (arr.[0].PA = 99) true

// and writing through the array shows on the record
arr.[0].PB <- 77
check "plain array write shows on record" (p2.PB = 77) true

// the same for a record carrying a REFERENCE field
let rarr : PlainRef[] = Array.zeroCreate 4
let p3 = { RS = "a"; RK = 1 }
rarr.[0] <- p3
p3.RK <- 99
p3.RS <- "z"
check "plain ref-record array aliases (int)" (rarr.[0].RK = 99) true
check "plain ref-record array aliases (string)" (rarr.[0].RS = "z") true

// two array slots holding the SAME record are the same object
arr.[1] <- p2
p2.PA <- 55
check "two slots share one record" (arr.[0].PA = 55 && arr.[1].PA = 55) true

// ---- a [<Struct>] record COPIES ---------------------------------------

let mutable v1 = { VA = 1; VB = 2 }
let copy1 = v1
v1.VA <- 99
check "struct let-binding copies" (copy1.VA = 1) true

let varr : Val[] = Array.zeroCreate 4
let mutable v2 = { VA = 1; VB = 2 }
varr.[0] <- v2
v2.VA <- 99
check "struct array element copies" (varr.[0].VA = 1) true

// an in-place element field write does NOT touch the source value
varr.[0].VB <- 77
check "struct element write is in place" (varr.[0].VB = 77) true
check "struct element write leaves source" (v2.VB = 2) true

// two slots given the same struct value are independent
varr.[1] <- v2
varr.[1].VA <- 7
check "struct slots are independent" (varr.[0].VA = 1 && varr.[1].VA = 7) true

printfn "DONE tests=%d failures=%d" tests failures
