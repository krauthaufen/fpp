// A COMPUTATION EXPRESSION INSIDE A LIST OR ARRAY LITERAL.
//
// `[ node { yield "a" } ]` was rejected with "not lowerable: list
// comprehension", while the SAME computation expression standalone, in a
// tuple, as an argument, or merely PARENTHESISED all worked. The literal is
// the only context that failed, and the error named a construct the source
// does not contain.
//
// A BlockExpr under a list literal is the ELEMENT SEQUENCE — `[ "x"; "y" ]` is
// one block whose children are the two elements — which is why the walk
// descends into it. But a `let` inside that block is a STATEMENT, not a
// separator, and a computation expression desugars to exactly that: the
// rewrite binds the builder to a temp (`let _ce500000000 = node`) so it is
// evaluated once, and the block is then the ONE element. Descending made that
// temp's `let` look like a comprehension form nothing can lower.
//
// `for` and `while` stay comprehension forms — those really are the shapes the
// literal path does not implement — and a `let` written DIRECTLY under the
// brackets keeps the error it always had, which is its own separate gap.
//
// EXPLICIT yields throughout, so fsi is an oracle here: F# reads a bare value
// in a CE body as a statement and DISCARDS it (see DIVERGENCES.md), and would
// also demand a `Zero` this builder does not have.
module Core_ceinliteral

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

type Builder() =
    member x.Yield(value : string) = value
    member x.Delay(f : unit -> string) = f
    member x.Run(f : unit -> string) = f()

let node = Builder()

let run () : unit =
    eq "direct"     (node { yield "child" }) "child"
    eq "list-one"   (List.head [ node { yield "a" } ]) "a"
    eq "list-two"   (String.concat "," [ node { yield "a" }; node { yield "b" } ]) "a,b"
    eq "array-one"  ([| node { yield "a" } |]).[0] "a"
    eq "mixed"      (String.concat "," [ "x"; node { yield "a" } ]) "x,a"
    eq "paren"      (List.head [ (node { yield "p" }) ]) "p"
    eq "tuple-elem" (fst (List.head [ node { yield "t" }, 1 ])) "t"
    // the forms the literal path really does implement must still work
    eq "plain"      (String.concat "," [ "x"; "y" ]) "x,y"
    eq "range"      (String.concat "," (List.map string [ 1 .. 3 ])) "1,2,3"
    eq "arrow-for"  (String.concat "," (List.map string [ for i in 1 .. 3 -> i * 2 ])) "2,4,6"
    eq "do-yield"   (String.concat "," (List.map string [ for i in 1 .. 3 do yield i ])) "1,2,3"

run ()
printfn "DONE tests=%d failures=%d" ntests failures
