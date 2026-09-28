// A STRUCT THAT CARRIES REFERENCES, on the by-value ABI, under real collections.
//
// Such a struct used to be refused the by-value ABI outright and heap-allocated
// on every call and return, because its result is written through a destination
// on `$ssp` — raw memory the collector does not scan — and its leaves ride wasm
// locals, which the collector does not scan either. So the representation was
// decided by the collector's blind spot rather than by the type: two doubles
// rode registers and a string beside an int did not.
//
// It rides registers now, and the reference leaves are rooted on the shadow
// stack for the life of the variable. What this gate pins is the property, in
// every position a leaf can be live across an allocation:
//   * held in the CALLEE's registers across an allocating call, then read
//   * RETURNED by value, with the callee allocating before it returns
//   * read out of the return block after the CALLER has allocated
//   * nested one struct inside another
//   * in a mutable global, and in an array
//
// Run under FPPRT_POISON=1. Without it a stale pointer still reads CORRECTLY —
// copying leaves the old bytes intact in from-space and only overwrites the
// header — so every one of these shapes passed while the leaves were unrooted,
// and the bug only surfaced once the evacuated space was overwritten.
type Payload (tag : int) =
    member val Tag = tag with get, set

[<Struct>]
type Pair =
    { A : Payload
      B : Payload
      N : int }

[<Struct>]
type Nest =
    { P : Pair
      M : Payload }

// The fresh objects go into an array that is READ at the end. A store to a
// scalar, or to a single mutable global, was eliminated along with the
// allocation it fed — and the loop then collected NOTHING while still printing
// OK, which is the failure mode this whole file exists to avoid.
let keeps : Payload[] = Array.zeroCreate 256
let mutable keepAt = 0
let mutable churn = 0

let burn (n : int) : int =
    let mutable acc = 0
    for i in 0 .. n do
        keeps.[keepAt % 256] <- Payload i
        keepAt <- keepAt + 1
        acc <- acc + 1
    acc

// leaves live in REGISTERS across a heavy allocation, then are read
let midAlloc (p : Pair) : Pair =
    churn <- churn + burn 40
    { A = p.A; B = p.B; N = p.N + 1 }

// the callee allocates AFTER computing its result and before returning it
let tailAlloc (p : Pair) : Pair =
    let r = { A = p.B; B = p.A; N = p.N + 1 }
    churn <- churn + burn 40
    { A = r.A; B = r.B; N = r.N }

let nestRound (n : Nest) : Nest =
    churn <- churn + burn 20
    { P = midAlloc n.P; M = n.M }

// an array of a ref-carrying struct is an array of OBJECTS, so storing a
// returned struct into one MATERIALISES it: allocate, then read the leaves
let arr : Pair[] = Array.zeroCreate 64
let nests : Nest[] = Array.zeroCreate 64
let mutable glob : Pair = { A = Payload 0; B = Payload 0; N = 0 }

let mutable bad = 0
let mutable checks = 0

// A ONE-FIELD struct of a WIDE scalar collapses to that scalar — which rides a
// BOX — while its global was stored as a uniform word with no root slot: the
// first collection moved the box and every later read was garbage (the
// MicroTime companion constants, zero = 13511005040541703).
[<Struct>]
type Nanos = { Ns : int64 }
[<Struct>]
type Ratio = { R : float }
[<Struct>]
type Micro =
    val mutable public Total : int64
    new (t : int64) = { Total = t }
module Micro =
    let second = Micro(1000000000L)
let wideZero = { Ns = 0L }
let wideBig = { Ns = 60000000000L }
let wideHalf = { R = 0.5 }

for i in 0 .. 8000 do
    let a = Payload i
    let b = Payload (i + 1)
    let mutable p = { A = a; B = b; N = i }
    p <- midAlloc p
    if p.A.Tag <> i then bad <- bad + 1
    if p.B.Tag <> i + 1 then bad <- bad + 1
    checks <- checks + 2
    let q = tailAlloc p
    if q.A.Tag <> i + 1 then bad <- bad + 1
    if q.B.Tag <> i then bad <- bad + 1
    checks <- checks + 2
    // the CALLER allocates between the call and the read
    let r = midAlloc q
    churn <- churn + burn 10
    if r.A.Tag <> i + 1 then bad <- bad + 1
    if r.B.Tag <> i then bad <- bad + 1
    checks <- checks + 2
    // nested, and through a materialising array store
    let n = nestRound { P = p; M = a }
    if n.P.A.Tag <> i then bad <- bad + 1
    if n.M.Tag <> i then bad <- bad + 1
    checks <- checks + 2
    arr.[i % 64] <- p
    nests.[i % 64] <- n
    glob <- p
    let e = arr.[i % 64]
    if e.B.Tag <> e.A.Tag + 1 then bad <- bad + 1
    checks <- checks + 1

GC.Collect ()
if glob.B.Tag <> glob.A.Tag + 1 then bad <- bad + 1
if wideZero.Ns <> 0L then bad <- bad + 1
if wideBig.Ns <> 60000000000L then bad <- bad + 1
if wideHalf.R <> 0.5 then bad <- bad + 1
if Micro.second.Total <> 1000000000L then bad <- bad + 1
checks <- checks + 4
for k in 0 .. 63 do
    if arr.[k].B.Tag <> arr.[k].A.Tag + 1 then bad <- bad + 1
    if nests.[k].P.B.Tag <> nests.[k].P.A.Tag + 1 then bad <- bad + 1
    checks <- checks + 2
let mutable ksum = 0
for k in 0 .. 255 do
    ksum <- ksum + keeps.[k].Tag

if bad = 0 then printfn "REFSTRUCT OK checks=%d churn=%d ksum=%d" checks churn ksum
else printfn "REFSTRUCT BAD %d of %d" bad checks
