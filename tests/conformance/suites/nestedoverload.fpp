// A NESTED OVERLOADED ARGUMENT TO AN OVERLOADED MEMBER.
//
// `sg { Sg.Uniform 1; Sg.Render 3 }` desugars to `b.Yield(...)` calls whose
// ARGUMENT is itself an overloaded static member. Static overloads PARK, so at
// the moment `Yield` was chosen the argument's type was still a variable — and
// every `Yield` candidate fits a variable equally, so the FIRST won by
// declaration order and the nested call then clashed with it
// ("Attribute vs Node" at Sg.Render).
//
// The overload set is judged uninformative now when the demand's DOMAIN is a
// variable AND the candidates agree on both arity and result — which is exactly
// this shape, every Yield taking one argument and returning unit. It parks, the
// inner overload resolves first, and the retry sees a real argument type.
//
// Deliberately narrow: `Box.Pick(a, b)` vs `Box.Pick(a)` also return the same
// type, and stay eager because the written argument count already picks one.
// Parking every variable-domain set instead sent `MapExt.TryRemove(key)` to the
// forced pass, which broke the tie in declaration order and picked the
// three-parameter overload — "the type would contain itself".
//
// ARITY FILTERS, IT DOES NOT VOTE. Counting it as a distinguishing feature
// instead was wrong, and one more overload proved it: a `Yield` taking a TUPLE
// beside the two one-argument ones made the shapes differ, so the set looked
// informative and went eager again — and the ordinary `Sg.Uniform 1` clashed
// exactly as it had before the fix. A candidate whose arity disagrees with what
// was WRITTEN cannot apply, so it is dropped before the set is judged; if the
// count leaves exactly one candidate the set was never blind.

type Attribute = Attr of int
type Node = Node of int

type IMeta = interface end
type Meta = M of int

type Builder() =
    member x.Yield (a : Attribute) : unit = ()
    member x.Yield (n : Node) : unit = ()
    // the overloads that must NOT make the one-argument set look sighted:
    // a tuple taken as two arguments, as one whole tuple, and over a
    // concrete type rather than an interface
    member x.Yield (m : IMeta, n : Node) : unit = ()
    member x.Yield (p : Meta * Node) : unit = ()
    member x.Yield (m : Meta, a : Attribute) : unit = ()
    member x.Combine (a : unit, b : unit) = ()
    member x.Delay (f : unit -> unit) = f ()
    member x.Run (u : unit) = ()

type Sg =
    static member Uniform (n : int) : Attribute = Attr n
    static member Uniform (s : string) : Attribute = Attr 0
    static member Render (n : int) : Node = Node n
    static member Render (n : string) : Node = Node 1

let sg = Builder()

let mutable tests = 0
let mutable failures = 0
let check (name : string) (got : bool) : unit =
    tests <- tests + 1
    if not got then
        failures <- failures + 1
        printfn "FAIL %s" name

// the reported shape, both orders, and with the second Uniform overload present
let a = sg { Sg.Uniform 1; Sg.Render 3 }
check "attribute then node" true
let b = sg { Sg.Render 7; Sg.Uniform "k" }
check "node then attribute" true
let c = sg { Sg.Render "s"; Sg.Uniform 2; Sg.Render 4 }
check "three items, both overloaded" true

// ARITY still discriminates when the results agree: both Pick overloads
// return 'a, so only the argument count tells them apart
type Box<'a>(v : 'a) =
    member x.Value = v
    member x.Pick (p : Box<'a>, q : Box<'a>) = p.Value
    member x.Pick (p : 'a) = p

let outer (z : 'z) (bx : Box<'z>) =
    let one = bx.Pick z
    let two = bx.Pick (Box<'z>(z), Box<'z>(z))
    (one, two)

let p = outer 7 (Box<int>(7))
check "arity discriminates equal results" (fst p = 7 && snd p = 7)

// the same three scenes again, now that inapplicable tuple overloads are in
// the set — this is the variant that regressed when arity was allowed to vote
let d = sg { Sg.Uniform 1; Sg.Render 3 }
check "tuple overloads present, attribute then node" true
let e = sg { Sg.Render 7; Sg.Uniform "k" }
check "tuple overloads present, node then attribute" true
let f = sg { Sg.Render "s"; Sg.Uniform 2; Sg.Render 4 }
check "tuple overloads present, three items" true

// and the tuple overload itself still resolves when it IS what was written
let m : Meta = M 1
let g = sg { yield (m, Node 5) }
check "the tuple overload is still reachable" true

printfn "DONE tests=%d failures=%d" tests failures
