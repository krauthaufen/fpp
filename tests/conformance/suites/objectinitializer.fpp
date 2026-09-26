// `T(Prop = v)` — the OBJECT INITIALIZER, the other reading of `X(p = v)`
// (see suites/namedctorarg.fpp for the named-argument one). It assigns through
// the property's SETTER, which is the whole point of the form: the syntax
// exists for properties, and a property is not a field.
//
// It lowered to a raw field write of the property's name. No such field exists,
// so the module trapped on `unreachable` — built clean under `--strict`, dead
// at run time. `member val` and an explicit `with get, set` were both affected;
// a `val mutable` FIELD is the one case the old shape was right for, and it
// still takes that path.
//
// And the positional PREFIX is the constructor call. F# reads `R(5, Extra = 9)`
// as "construct with 5, then set Extra"; only the all-labels form was
// recognised, so the mixed one went to the constructor path and its label typed
// as an equality comparison ("int vs int * bool"). Lowering passed unit to the
// constructor regardless, which for one taking arguments cannot build at all.
module Core_objectinitializer

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

type P() =
    member val Size = 0 with get, set

type Q() =
    member val A = 0 with get, set
    member val B = "" with get, set

// an EXPLICIT settable property over a private mutable
type S() =
    let mutable n = 0
    member x.N with get() = n and set v = n <- v

// a property BESIDE constructor parameters
type R(seed : int) =
    member val Extra = 0 with get, set
    member x.Seed = seed

type R2(a : int, b : int) =
    member val E = 0 with get, set
    member x.V = a * 10 + b

let run () : unit =
    eq "member-val"      (string (P(Size = 7)).Size) "7"
    eq "default"         (string (P()).Size) "0"
    eq "two-props"       (let q = Q(A = 1, B = "x") in string q.A + q.B) "1x"
    eq "two-props-order" (let q = Q(B = "y", A = 2) in string q.A + q.B) "2y"
    eq "explicit-prop"   (string (S(N = 3)).N) "3"

    // the positional prefix constructs; the label assigns afterwards
    eq "mixed"           (let r = R(5, Extra = 9) in string r.Seed + "/" + string r.Extra) "5/9"
    eq "mixed-default"   (let r = R(5) in string r.Seed + "/" + string r.Extra) "5/0"
    eq "two-positional"  (let r = R2(1, 2, E = 3) in string r.V + "/" + string r.E) "12/3"

    // the initialised and the plain object are independent
    let a = P(Size = 4)
    let b = P()
    eq "independent"     (string a.Size + "/" + string b.Size) "4/0"

    // the setter really is a setter: assigning afterwards still works
    let c = P(Size = 1)
    c.Size <- 2
    eq "set-after"       (string c.Size) "2"

run ()
printfn "DONE tests=%d failures=%d" ntests failures
