// NAMED ARGUMENTS ON A CONSTRUCTOR. `X(p = v)` reads two ways in F#: a NAMED
// ARGUMENT when `p` is a parameter of some constructor of X, and an object
// initializer assigning a settable property otherwise. Only the initializer
// reading existed here, so every named constructor argument was rejected —
// and the two readings fail differently, which is why this looked like two
// bugs:
//
//  * where the name is NOT a field, "Location has no field value";
//  * where it IS one (a primary constructor's parameters are fields),
//    "int vs bool" — the label had been typed as an equality comparison.
//
// A type with its own `new` is resolved down a DIFFERENT path from one with
// only a primary constructor, because selection there has to record WHICH
// constructor ran. Both needed the reorder, and both emit the same `$call:`
// spec a named METHOD call does, so lowering knows nothing about
// constructors.
//
// The answers below are fsi's.
module Core_namedctorarg

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

type M(a : int, b : int) =
    member x.Value = a * 10 + b
type N internal (data : int[]) =
    member x.Value = data.[0]
    new(value : int) = N([|value|])
type Q(a : int, b : string) =
    member x.V = string a + b
    new(a : int) = Q(a, "!")
type G<'a>(first : 'a, second : 'a) =
    member x.V = sprintf "%A/%A" first second
eq "two"        (string (M(a=1, b=3)).Value) "13"
eq "reordered"  (string (M(b=3, a=1)).Value) "13"
eq "mixed"      (string (M(1, b=3)).Value) "13"
eq "positional" (string (M(1, 3)).Value) "13"
eq "secondary"  (string (N(value=13)).Value) "13"
eq "secpos"     (string (N(13)).Value) "13"
eq "twoctor-a"  (Q(b="z", a=4)).V "4z"
eq "twoctor-b"  (Q(a=9)).V "9!"
eq "generic"    (G<int>(second=2, first=1)).V "1/2"

printfn "DONE tests=%d failures=%d" ntests failures
