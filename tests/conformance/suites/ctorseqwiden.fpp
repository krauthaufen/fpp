// A CLASS PASSED WHERE AN OVERLOADED CONSTRUCTOR TAKES ONE OF ITS INTERFACES.
// `Target(source)` with `source` implementing IEnumerable<int> and Target
// declaring `(int[])` and `new(seq<int>)` reported "no constructor of Target
// accepts these arguments": the constructor fit test widened a class to a base
// only when the two had the same number of type arguments, and `Source` has
// none to pair with seq<int>'s. A static method with the same two overloads
// already chose the seq one — member selection asks for the DECLARED
// instantiation (`declaredAncestor`), and constructor selection does now too.
//
// The answers below are fsi's.
module Core_ctorseqwiden

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

type Source(values : int[]) =
    interface System.Collections.Generic.IEnumerable<int> with
        member x.GetEnumerator() = (Array.toSeq values).GetEnumerator()
    interface System.Collections.IEnumerable with
        member x.GetEnumerator() = (values :> System.Collections.IEnumerable).GetEnumerator()

type Target(values : int[], how : string) =
    new(values : int[]) = Target(values, "array")
    new(values : seq<int>) = Target(Seq.toArray values, "seq")
    member x.Values = values
    member x.How = how

// a base in between: the interface is declared one level up
type Derived(values : int[]) =
    inherit Source(values)

let show (t : Target) = t.How + ":" + String.concat "," (t.Values |> Array.map string |> List.ofArray)

eq "class" (show (Target(Source([| 17; 23 |])))) "seq:17,23"
eq "upcast" (show (Target(Source([| 1 |]) :> seq<int>))) "seq:1"
eq "derived" (show (Target(Derived([| 4; 5 |])))) "seq:4,5"
eq "array" (show (Target([| 7; 8 |]))) "array:7,8"
eq "list" (show (Target([ 9 ]))) "seq:9"

printfn "DONE tests=%d failures=%d" ntests failures
