// A NAMED ARGUMENT TO AN OPTIONAL PARAMETER NAMES THE INNER TYPE, and it is a
// discriminator among overloads like any other argument. Two gaps, both of
// which rejected programs F# accepts:
//
//  * `let make blocked = D.Before(cb, preventDefault=blocked)` inferred
//    `blocked : Option<bool>`. The wrap test asks "does the value fit the
//    option but not the inner type", and against a type still a VARIABLE both
//    trials succeed — so it answered "do not wrap" and the variable unified
//    with the OPTION. `?name=` is the spelling that passes an option through.
//  * the overload whose LABELS to read was picked without comparing FUNCTION
//    arguments (TFun fell through a catch-all), so `string -> bool` and
//    `string -> unit` were indistinguishable and the lookup's first answer
//    won. The same call WITHOUT a label picked correctly, which is what made
//    it look like an optional-argument bug rather than an overload one.
module Core_namedoptionalarg

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

[<AbstractClass; Sealed>]
type D private () =
    static member Before(callback : string -> bool, ?preventDefault : bool) =
        callback "x", defaultArg preventDefault false
    static member Before(callback : string -> unit, ?preventDefault : bool) =
        callback "x"; true, defaultArg preventDefault false

[<AbstractClass; Sealed>]
type S private () =
    static member Make(radius : float, ?label : string, ?count : int) =
        radius, defaultArg label "-", defaultArg count 0

// ONE parameter is the bare type, not a one-tuple — every path that reasoned
// about the parameter list matched `TTuple` only, so a member with exactly one
// optional was never padded, never reordered and never collapsed back.
[<AbstractClass; Sealed>]
type P private () =
    static member Teapot(color : string) = 1
    static member Teapot(?color : int) = defaultArg color 2

// a record literal resolves by field-name SET, so an ASCRIPTION is the only
// thing telling these apart — and it lives on the paren the element walk used
// to descend through
type Shape = { Radius : float }
type Other = { Radius : float32 }
type Cell<'a> = { Value : 'a }
[<AbstractClass; Sealed>]
type C private () =
    static member Cylinder(shape : Cell<Shape>, ?tessellation : int) = 100 + defaultArg tessellation 64
    static member Cylinder(shape : Shape, ?tessellation : int) = defaultArg tessellation 64

// a LOCAL of the label's own name: `color = 3` reads as a comparison against it
// until the reorder runs, and the comparison used to report first
let color = "red"

// the value's type is a VARIABLE at the call; it must settle to the INNER type
let make blocked = D.Before((fun (_ : string) -> true), preventDefault=blocked)
// two of them, so nothing can be decided by there being only one
let make2 label count = S.Make(1.0, label=label, count=count)
// an option passed THROUGH keeps its option type
let makeOpt (blocked : Option<bool>) = D.Before((fun (_ : string) -> true), ?preventDefault=blocked)

let run () : unit =
    let bt, bp = make true
    eq "inferred-true" (string bt + "," + string bp) "True,True"
    let _, bp2 = make false
    eq "inferred-false" (string bp2) "False"

    let r, l, c = make2 "hi" 7
    eq "two-labels" (string r + "," + l + "," + string c) "1,hi,7"

    // a UNIT-returning callback with a named flag picks the unit overload
    let ut, up = D.Before((fun (_ : string) -> ()), preventDefault=true)
    eq "unit-overload" (string ut + "," + string up) "True,True"
    // and without the flag, as it always did
    let ut2, up2 = D.Before((fun (_ : string) -> ()))
    eq "unit-nonamed" (string ut2 + "," + string up2) "True,False"

    // a BOOL-returning callback still picks the bool overload, both ways
    let ft, fp = D.Before((fun (_ : string) -> false), preventDefault=true)
    eq "bool-overload" (string ft + "," + string fp) "False,True"

    let _, op = makeOpt (Some true)
    eq "passthrough-some" (string op) "True"
    let _, op2 = makeOpt None
    eq "passthrough-none" (string op2) "False"

    // labels out of order, and a label skipping an earlier optional
    let r2, l2, c2 = S.Make(2.0, count=3)
    eq "skip-label" (string r2 + "," + l2 + "," + string c2) "2,-,3"
    let r3, l3, c3 = S.Make(count=4, radius=3.0, label="z")
    eq "reordered" (string r3 + "," + l3 + "," + string c3) "3,z,4"

    // the only overload that can take ZERO arguments is the all-optional one
    eq "zero-arg" (string (P.Teapot())) "2"
    eq "zero-arg-given" (string (P.Teapot(7))) "7"
    eq "zero-arg-other" (string (P.Teapot("red"))) "1"
    // the label picks the int overload, and the same-named local is untouched
    eq "label-vs-local" (string (P.Teapot(color = 3))) "3"
    eq "local-intact" color "red"

    // the ASCRIPTION on the argument picks the overload
    eq "ascribed" (string (C.Cylinder(({ Radius = 1.0 } : Shape), tessellation = 8))) "8"
    eq "ascribed-cell" (string (C.Cylinder(({ Value = { Radius = 1.0 } } : Cell<Shape>), tessellation = 8))) "108"

run ()
printfn "DONE tests=%d failures=%d" ntests failures
