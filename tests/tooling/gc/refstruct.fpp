// A STRUCT THAT CARRIES REFERENCES, under real collections.
//
// A by-value struct's fields ride wasm locals and its result is written
// through a destination on `$ssp` — a region the collector never scans. So a
// struct with a reference leaf must NOT take that ABI; it takes the heap path
// instead. That is enforced in `structAbiOf` now, but the property that
// matters is this one: the references inside survive collection, wherever the
// struct lives. Passed by value, returned by value, held across allocation,
// stored in a mutable global and in an array.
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
      M : int }

// takes one by value, allocates, returns one by value
let bump (p : Pair) : Pair =
    let noise = Payload (p.N + 1000)
    { A = p.A; B = p.B; N = p.N + (noise.Tag - noise.Tag) + 1 }

let mutable glob : Pair = { A = Payload 0; B = Payload 0; N = 0 }

let arr : Pair[] = Array.zeroCreate 64

let mutable bad = 0
let mutable sink = 0

for i in 0 .. 20000 do
    let mutable p = { A = Payload i; B = Payload (i + 1); N = i }
    for _ in 0 .. 3 do p <- bump p
    if p.A.Tag <> i then bad <- bad + 1
    if p.B.Tag <> i + 1 then bad <- bad + 1
    if p.N <> i + 4 then bad <- bad + 1
    // nested struct carrying the same references
    let n = { P = p; M = i }
    if n.P.A.Tag <> i then bad <- bad + 1
    glob <- p
    arr.[i % 64] <- p
    sink <- sink + p.A.Tag

// every array slot must still name a live, correct Payload
for k in 0 .. 63 do
    if arr.[k].B.Tag <> arr.[k].A.Tag + 1 then bad <- bad + 1

GC.Collect ()
if glob.A.Tag <> 20000 then bad <- bad + 1
for k in 0 .. 63 do
    if arr.[k].B.Tag <> arr.[k].A.Tag + 1 then bad <- bad + 1

if bad = 0 then printfn "REFSTRUCT OK sink=%d" sink
else printfn "REFSTRUCT BAD %d" bad
