// IMPERATIVE STATEMENTS BESIDE IMPLICIT YIELDS, inside nested bodies.
//
// With no `yield` anywhere, a bare expression in a CE body is an implicit
// yield unless the PROBE typed it and found it has no value. The probe types
// the body's TOP-LEVEL items, so an item inside a `try`, a `while` or a `for`
// answers false to `statementAt` for want of having been looked at — and
// `final <- final + 10` beside an implicit `"try"` in the same block was
// therefore handed to `Yield`, which takes a string. "string vs unit", at a
// synthesized offset naming nothing in the source. The explicit-yield
// spelling of the same body always worked, which is what made it look like an
// implicit-yield rule rather than a probe gap.
//
// An assignment has no value in any reading, so it needs no probe to say so.
// The answer below — order included — is fsi's.
module Core_ceimperative
type State = { mutable Values : string list }
type Action<'a> = State -> 'a
type Builder() =
    member x.Yield (s : string) : Action<unit> = fun state -> state.Values <- s :: state.Values
    member x.Zero () : Action<unit> = fun _ -> ()
    member x.Delay (f : unit -> Action<'a>) : Action<'a> = fun s -> f () s
    member x.Combine (a : Action<unit>, b : Action<'a>) : Action<'a> = fun s -> a s; b s
    member x.For (xs : seq<'a>, f : 'a -> Action<unit>) : Action<unit> = fun s -> for x in xs do f x s
    member x.While (guard : unit -> bool, action : Action<unit>) : Action<unit> = fun s -> while guard () do action s
    member x.TryFinally (action : Action<'a>, compensation : unit -> unit) : Action<'a> = fun s -> try action s finally compensation ()
    member x.Run (a : Action<unit>) = let s = { Values=[] } in a s; s.Values
let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

let b = Builder()
let mutable final = 0
let result = b {
    for n in [1;2] do
        string n
    let mutable i = 0
    while i < 2 do
        string i
        i <- i + 1
    try
        final <- final + 10
        "try"
    finally final <- final + 1
}
eq "mixed" (sprintf "%A %d" result final) "[\"try\"; \"1\"; \"0\"; \"2\"; \"1\"] 11"

// the EXPLICIT spelling of the same body, which always worked — both
// readings must agree, or one of them is the bug
let mutable final2 = 0
let result2 = b {
    for n in [1;2] do
        yield string n
    let mutable i = 0
    while i < 2 do
        yield string i
        i <- i + 1
    try
        final2 <- final2 + 10
        yield "try"
    finally final2 <- final2 + 1
}
eq "explicit" (sprintf "%A %d" result2 final2) "[\"try\"; \"1\"; \"0\"; \"2\"; \"1\"] 11"

// an assignment as the ONLY item, and as the last one — neither is a yield
let mutable n3 = 0
let result3 = b {
    n3 <- 5
    "a"
    n3 <- n3 + 1
}
eq "trailing-assign" (sprintf "%A %d" result3 n3) "[\"a\"] 6"

printfn "DONE tests=%d failures=%d" ntests failures
