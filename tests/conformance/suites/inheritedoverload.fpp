// AN OVERLOAD IS CHOSEN THROUGH THE INHERITED BASE TYPE.
//
// `CVal<string>` inherits `AVal<string>`, and a builder declares
// `Yield(AVal<seq<Attribute>>)` beside `Yield(AVal<string>)`. Neither fitted:
// plain unification refuses `CVal` against `AVal`, so the candidate set came
// out EMPTY and declaration order took the FIRST. The committing path then
// widened it by NAME and paired the arguments positionally, so `string` —
// which widens to `seq<char>` — met `seq<Attribute>`: "Attribute vs char", at
// a synthetic offset naming nothing in the source.
//
// Widening is COMMITTING-only on purpose (Types.fs records why: letting a seq
// subsume into a HashSet parameter made the wrong overload fit). That is the
// UNSAFE direction — an argument widening into a MORE SPECIFIC parameter.
// This is the other one: the parameter is the SUPERTYPE, and a value of a
// derived class really is a value of its base.
//
// The DECLARED instantiation is what makes it precise rather than positional.
// `subsumeHook` ends with a name-only answer ("the value widens, the arguments
// stay the interface's own business") which unifies the parameter with ITSELF —
// fine when committing, and in a trial it makes EVERY candidate of the right
// constructor fit, which is the same wrong answer by another route. The walk
// used here has no such fallback: it answers `AVal<string>` for a
// `CVal<string>`, so the seq candidate stays correctly REJECTED.
module Core_inheritedoverload

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

[<AbstractClass>]
type AVal<'T>() = class end
type CVal<'T>(value : 'T) =
    inherit AVal<'T>()
    member x.Value = value

type Attribute = Attribute of string

type B() =
    member x.Pick(value : AVal<seq<Attribute>>) = 1
    member x.Pick(value : AVal<string>) = 2
    member x.Pick(value : AVal<int>) = 3

// two levels of inheritance, to prove the walk is a CHAIN
type DVal<'T>(value : 'T) =
    inherit CVal<'T>(value)

// an INTERFACE reached the same way
type IShown =
    abstract Shown : string
type Shower() =
    interface IShown with
        member x.Shown = "shown"
type P() =
    member x.Take(v : int) = "int"
    member x.Take(v : IShown) = "iface"

let run () : unit =
    let b = B()
    eq "derived-string" (string (b.Pick (CVal<string>("hello")))) "2"
    eq "derived-int"    (string (b.Pick (CVal<int>(1)))) "3"
    eq "derived-seq"    (string (b.Pick (CVal<seq<Attribute>>(Seq.empty)))) "1"
    // the base itself still picks directly
    eq "two-levels"     (string (b.Pick (DVal<string>("x")))) "2"
    // an interface implementation picks the interface overload
    eq "interface"      (P().Take(Shower())) "iface"
    eq "exact"          (P().Take(7)) "int"

run ()
printfn "DONE tests=%d failures=%d" ntests failures
