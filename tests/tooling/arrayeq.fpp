// ARRAYS COMPARE BY REFERENCE, THROUGH EVERY ROUTE — including the generic
// one, where the witness is uniform and the comparison falls to the runtime's
// `$eqv`/`$cmpv`/`$hashv`.
//
// The direct spelling was always right; the GENERIC route was not. A generic
// interface method (`IEqualityComparer<'T>.Equals(l, r) = l = r`, reached
// through an object expression, where captures arrive in uniform slots) sent
// `=` to `$eqv`, which walks a shape by its descriptor. An array's length is
// per-object, so the fixed-word descriptor cannot describe one — and only the
// PACKED SCALAR array had a sentinel saying so. A ref array (`string[]`,
// `(int * int)[]`) and a POD array got `nwords = 0`, the walk ran zero
// iterations, and `$eqv` returned its "all fields matched" answer: ANY TWO
// DISTINCT REF ARRAYS COMPARED EQUAL.
//
// The consequence was silent and remote: `DefaultEquality.equals` answered
// true for a one-element array against a two-element one, so `cval`'s setter
// decided nothing had changed and the update never happened.
//
// A GATE rather than a conformance suite because there is no oracle — F#
// compares arrays STRUCTURALLY, so `dotnet fsi` answers the opposite by
// design (DIVERGENCES.md).

type IEqC<'T> =
    abstract member Equals : 'T * 'T -> bool
    abstract member Hash : 'T -> int

type IProv =
    abstract member Get<'T> : unit -> IEqC<'T>

let prov =
    { new IProv with
        member x.Get<'T> () =
            { new IEqC<'T> with
                member __.Equals (l : 'T, r : 'T) = l = r
                member __.Hash (v : 'T) = hash v } }

[<Struct>] type P = { A : int; B : int }
type R = { C : int }
type U = Ca of int | Cb

let mutable tests = 0
let mutable failures = 0
let check (name : string) (got : bool) (want : bool) : unit =
    tests <- tests + 1
    if got <> want then
        failures <- failures + 1
        printfn "FAIL %s: got %b want %b" name got want

// ---- two DISTINCT arrays are never equal, whatever the element ----------
// each pair differs in contents AND length, so a structural comparison would
// also say false — and then the identical-contents pairs below separate the
// two rules properly
let i1 = [| 1 |]
let i2 = [| 1; 2 |]
let s1 = [| "a" |]
let s2 = [| "b"; "c" |]
let t1 = [| (1, 2) |]
let t2 = [| (1, 3); (4, 5) |]
let r1 = [| { C = 1 } |]
let r2 = [| { C = 2 }; { C = 3 } |]
let u1 = [| Ca 1 |]
let u2 = [| Cb; Ca 2 |]
let p1 = [| { A = 1; B = 2 } |]
let p2 = [| { A = 3; B = 4 }; { A = 5; B = 6 } |]

check "int[] direct" (i1 = i2) false
check "int[] generic" ((prov.Get<int[]> ()).Equals (i1, i2)) false
check "string[] direct" (s1 = s2) false
check "string[] generic" ((prov.Get<string[]> ()).Equals (s1, s2)) false
check "tuple[] direct" (t1 = t2) false
check "tuple[] generic" ((prov.Get<(int * int)[]> ()).Equals (t1, t2)) false
check "record[] direct" (r1 = r2) false
check "record[] generic" ((prov.Get<R[]> ()).Equals (r1, r2)) false
check "union[] direct" (u1 = u2) false
check "union[] generic" ((prov.Get<U[]> ()).Equals (u1, u2)) false
check "pod[] direct" (p1 = p2) false
check "pod[] generic" ((prov.Get<P[]> ()).Equals (p1, p2)) false

// ---- IDENTICAL CONTENTS, distinct arrays: still not equal ---------------
// this is the half that separates reference equality from structural
let c1 = [| "x"; "y" |]
let c2 = [| "x"; "y" |]
check "same contents direct" (c1 = c2) false
check "same contents generic" ((prov.Get<string[]> ()).Equals (c1, c2)) false
let cp1 = [| { A = 1; B = 2 } |]
let cp2 = [| { A = 1; B = 2 } |]
check "same contents pod direct" (cp1 = cp2) false
check "same contents pod generic" ((prov.Get<P[]> ()).Equals (cp1, cp2)) false
let ct1 = [| (7, 8) |]
let ct2 = [| (7, 8) |]
check "same contents tuple generic" ((prov.Get<(int * int)[]> ()).Equals (ct1, ct2)) false

// ---- an array IS equal to itself, through both routes -------------------
check "self string[] direct" (s1 = s1) true
check "self string[] generic" ((prov.Get<string[]> ()).Equals (s1, s1)) true
check "self tuple[] generic" ((prov.Get<(int * int)[]> ()).Equals (t1, t1)) true
check "self pod[] generic" ((prov.Get<P[]> ()).Equals (p1, p1)) true
check "self int[] generic" ((prov.Get<int[]> ()).Equals (i1, i1)) true

// ---- the two routes agree, which is the property that actually matters --
check "routes agree, distinct" ((prov.Get<string[]> ()).Equals (s1, s2) = (s1 = s2)) true
check "routes agree, same contents" ((prov.Get<string[]> ()).Equals (c1, c2) = (c1 = c2)) true
check "routes agree, identical" ((prov.Get<string[]> ()).Equals (s1, s1) = (s1 = s1)) true

// ---- hash: equal values hash equal, and an array hashes to its LENGTH ----
check "hash stable" ((prov.Get<string[]> ()).Hash s1 = (prov.Get<string[]> ()).Hash s1) true
check "hash pod stable" ((prov.Get<P[]> ()).Hash p1 = (prov.Get<P[]> ()).Hash p1) true
check "hash is length" ((prov.Get<string[]> ()).Hash c1 = 2) true
check "hash tuple[] is length" ((prov.Get<(int * int)[]> ()).Hash t2 = 2) true

// ---- ordering: distinct arrays order consistently, never 0 --------------
// $cmpv orders by address; the only guarantee is that it is a strict order
check "compare self is zero" (compare s1 s1 = 0) true
check "compare distinct nonzero" (compare s1 s2 <> 0) true
check "compare antisymmetric" (compare s1 s2 = -(compare s2 s1)) true

printfn "DONE tests=%d failures=%d" tests failures
