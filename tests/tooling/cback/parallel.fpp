module T
// The NATIVE externs through the real CLI path (`fpp build -o x.c`): a pool
// dispatch whose kernels allocate (so collections land mid-dispatch), a
// monitor taken from every worker, the heap-edge count, a phased dispatch,
// and a dispatch NESTED in a kernel (the pool has one job slot; the inner one
// runs inline). Every answer is schedule-independent.
let mutable acc = 0
let o = obj ()
// allocating kernel: forces collections while workers run
let results : int[] = Array.zeroCreate 20000
Parallel.iter 20000 (fun i ->
    let xs = [ for k in 0 .. (i % 50) -> k * i ]
    let s = List.sum xs
    results.[i] <- s % 1000
    lock o (fun () -> acc <- acc + 1))
printfn "acc=%d" acc
let mutable check = 0
for i in 0 .. 19999 do
    let s = List.sum [ for k in 0 .. (i % 50) -> k * i ]
    if results.[i] <> s % 1000 then check <- check + 1
printfn "bad=%d" check
let r = lock o (fun () -> 41 + 1)
printfn "lock=%d" r
printfn "refs=%b" (GC.HeapRefs (box [| 1 |]) >= 0)
let arr : int[] = Array.zeroCreate 1000
Parallel.dispatchPhased 1000 4 3 (fun p i -> arr.[i] <- arr.[i] * 2 + p + 1)
printfn "phased=%d" (Array.sum arr)
let mutable total = 0
Parallel.iter 8 (fun i -> Parallel.iter 4 (fun j -> lock o (fun () -> total <- total + j)))
printfn "nested=%d" total
