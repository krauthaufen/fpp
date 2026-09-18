// AN ARITHMETIC INDEX IS AN INDEX, NOT A SLICE.
//
// `a.[*]` is the whole-array slice, and it was recognized by "the only
// operator token between the brackets is `*`". That is also true of
// `a.[2*i]`, whose operands are not operators and so were never looked at —
// so the index site TYPED AS THE WHOLE ARRAY, and `data.[2*i] <- 1.0f` was
// rejected with "array<float32> vs float32": the assignment's target had
// quietly become `data` itself.
//
// It hid well. `2*i+1` escaped (operators `["*"; "+"]`), so did `i/2` and
// `2+i`, and binding `let j = 2*i` first made it go away — which is what
// makes it read like a puzzle rather than a rule. Only a top-level `*`
// tripped it, on the left of an assignment.
//
// A star slice has NO OPERANDS: nothing between the brackets but the star.
// That is what `IndexTokens.isStarSlice` tests now, and Infer and Lower share
// the one definition — they each had their own copy, and a disagreement there
// means the expression types as one thing and lowers as another.

let mutable tests = 0
let mutable failures = 0
let check (name : string) (got : string) (want : string) : unit =
    tests <- tests + 1
    if got <> want then
        failures <- failures + 1
        printfn "FAIL %s: got %s want %s" name got want

// ---- writing through a multiplied index --------------------------------
let d : float32[] = Array.zeroCreate 12
let i = 1
d.[2*i] <- 1.0f
check "write at 2*i" (string d.[2]) "1"
d.[i*2] <- 5.0f
check "write at i*2" (string d.[2]) "5"
d.[2*i+1] <- 3.0f
check "write at 2*i+1" (string d.[3]) "3"
d.[(2*i)] <- 7.0f
check "write at (2*i)" (string d.[2]) "7"

// ---- reading through one, which always worked ---------------------------
check "read at 2*i" (string d.[2*i]) "7"
check "read at i*2" (string d.[i*2]) "7"

// ---- the other operators, none of which ever broke ----------------------
let e : int[] = Array.zeroCreate 8
let k = 2
e.[k+1] <- 11
check "write at k+1" (string e.[3]) "11"
e.[k-1] <- 12
check "write at k-1" (string e.[1]) "12"
e.[k/2] <- 13
check "write at k/2" (string e.[1]) "13"
e.[k*2] <- 14
check "write at k*2" (string e.[4]) "14"
e.[k*k] <- 15
check "write at k*k" (string e.[4]) "15"

// ---- a multiplied index in a loop, which is where this was met ----------
let f : int[] = Array.zeroCreate 8
for n in 0 .. 3 do
    f.[2*n] <- n
check "loop writes evens" (string f.[0] + string f.[2] + string f.[4] + string f.[6]) "0123"
check "loop leaves odds" (string f.[1] + string f.[3]) "00"

// ---- a multiplied index on a NESTED array -------------------------------
let g : int[][] = Array.zeroCreate 3
for n in 0 .. 2 do
    g.[n] <- Array.zeroCreate 4
g.[0].[2*i] <- 9
check "nested multiplied index" (string g.[0].[2]) "9"

// ---- a RANGE slice still slices ----------------------------------------
let h = [| 10; 20; 30; 40 |]
let r = h.[1..2]
check "range slice length" (string r.Length) "2"
check "range slice first" (string r.[0]) "20"

printfn "DONE tests=%d failures=%d" tests failures
