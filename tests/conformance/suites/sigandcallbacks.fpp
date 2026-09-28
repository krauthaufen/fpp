// Three gaps the fpp.dom port hit, each of which compiled clean somewhere else
// and failed only in the exact spelling the donor uses.
//
//  * `System.Object ()` reached the backend as an unresolved `System` and was
//    stubbed, so a program that spelled the constructor out built clean under
//    `--strict` and TRAPPED. The bare `obj ()` has allocated a real object
//    since it stopped being a call through unit, and the
//    ReferenceEquals/Equals statics beside it were already routed — only the
//    CONSTRUCTOR was missing.
//
//  * AN ABSTRACT SIGNATURE MAY LABEL ITS PARAMETERS, exactly as a union case's
//    payload may: `abstract Capture : state : obj * pointerId : int -> unit`.
//    The signature loop met `state`, took it for the whole type, stopped at
//    the `:` and went round again — producing THREE types where the member has
//    one. The member kept the last (`int -> unit`) and every call was rejected
//    "int vs obj * int".
//
//  * A FUNCTION ARGUMENT'S DOMAIN IS CONTRAVARIANT. A lambda whose body calls
//    a helper taking the BASE type is a `Pointer -> unit`, and unification
//    demands equality — so neither `OnTap(Tap -> bool)` nor `OnTap(Tap -> unit)`
//    fitted, both return bool so nothing else could tell them apart, and the
//    first won by declaration order ("bool vs unit"). The callee only ever
//    passes the parameter's own type, so a SUPERTYPE domain fits. The other
//    direction stays refused: a lambda that only accepts strings cannot stand
//    where any obj may be passed.
module Core_sigandcallbacks

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

// ---- System.Object -------------------------------------------------------
let o1 = System.Object()
let o2 = System.Object()

// ---- a labelled abstract signature ---------------------------------------
type IHandler =
    abstract Capture : state : obj * pointerId : int -> unit
    abstract One : only : int -> int
    abstract Plain : int -> int

type Handler() =
    member val Seen = 0 with get, set
    interface IHandler with
        member x.Capture(s, p) = x.Seen <- p
        member x.One(v) = v + 1
        member x.Plain(v) = v + 2

// ---- a callback whose lambda takes the base type --------------------------
type Pointer(value : int) =
    member x.Value = value
type Tap(value : int) =
    inherit Pointer(value)
type Handlers() =
    static member OnTap(callback : Tap -> bool, ?capture : bool) = callback (Tap(3))
    static member OnTap(callback : Tap -> unit, ?capture : bool) = callback (Tap(3)); true

let mutable recorded = 0
let record (event : Pointer) = recorded <- event.Value

let run () : unit =
    eq "obj-distinct" (string (System.Object.ReferenceEquals(o1, o2))) "False"
    eq "obj-same"     (string (System.Object.ReferenceEquals(o1, o1))) "True"

    let h = Handler()
    let i = h :> IHandler
    i.Capture(box 1, 7)
    eq "labelled-two"  (string h.Seen) "7"
    eq "labelled-one"  (string (i.One 4)) "5"
    eq "unlabelled"    (string (i.Plain 4)) "6"

    // the lambda's body takes the BASE type; the unit overload must win
    recorded <- 0
    let r = Handlers.OnTap(fun e -> record e)
    eq "base-helper"   (string r + "/" + string recorded) "True/3"
    // and the forms that always worked still pick correctly
    eq "unit-literal"  (string (Handlers.OnTap(fun e -> ()))) "True"
    eq "bool-lambda"   (string (Handlers.OnTap(fun e -> true))) "True"
    eq "annotated"     (string (Handlers.OnTap(fun (e : Tap) -> record e))) "True"

run ()
printfn "DONE tests=%d failures=%d" ntests failures
