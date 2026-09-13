// STRUCTURAL `=` AND `hash` SEE A [<Struct>] FIELD.
//
// They did not, whenever a float field sat beside it: two values differing
// only in the struct compared EQUAL and hashed alike, so HashSet and HashMap
// collapsed distinct values. `{ int; V3 }` was correct, which is what made it
// look like a struct problem rather than a float one.
//
// It was neither. A record with a wide scalar field gets a per-class comparer
// (`trioNeeded` — that is the float requirement), and that comparer walked the
// DECLARED fields, switching on each field's type NAME: ref -> $eqv, float ->
// f64, wide -> i64, and everything else -> compare one i32 word. A [<Struct>]
// field is none of the first three, so it compared the first FOUR BYTES of the
// struct — and for a double those are 0x00000000, so distinct values matched.
//
// The comparer now reads TypeInfo.Fields, the one derivation of what a type
// contains, which splices a nested struct's leaves in at their real offsets.
// There is no shape left for a name test to get wrong.
module StructFieldEq

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "FAIL %s: got %s want %s" name got want

[<Struct>]
type V3 = { X : float; Y : float; Z : float }
type FV3 = { Ff : float; Pf : V3 }
type IV3 = { Fi : int; Pi : V3 }

let a = { X = 1.0; Y = 2.0; Z = 3.0 }
let dx = { X = 9.0; Y = 2.0; Z = 3.0 }
let dy = { X = 1.0; Y = 9.0; Z = 3.0 }
let dz = { X = 1.0; Y = 2.0; Z = 9.0 }

eq "a float beside a struct sees the struct" (string ({ Ff = 1.0; Pf = a } = { Ff = 1.0; Pf = dx })) "False"
eq "and every component of it" (string ({ Ff = 1.0; Pf = a } = { Ff = 1.0; Pf = dy })) "False"
eq "including the last" (string ({ Ff = 1.0; Pf = a } = { Ff = 1.0; Pf = dz })) "False"
eq "an int beside a struct still works" (string (({ Fi = 1; Pi = a } : IV3) = ({ Fi = 1; Pi = dx } : IV3))) "False"
eq "equal values stay equal" (string ({ Ff = 1.0; Pf = a } = { Ff = 1.0; Pf = a })) "True"
eq "the float field still decides" (string ({ Ff = 1.0; Pf = a } = { Ff = 2.0; Pf = a })) "False"
eq "the struct alone" (string (a = dx)) "False"
// hash is the wider blast radius: a collapsing hash silently merges map keys
eq "hash separates them" (string (hash { Ff = 1.0; Pf = a } <> hash { Ff = 1.0; Pf = dx })) "True"
eq "hash agrees with equality" (string (hash { Ff = 1.0; Pf = a } = hash { Ff = 1.0; Pf = a })) "True"

printfn "DONE tests=%d failures=%d" ntests failures
