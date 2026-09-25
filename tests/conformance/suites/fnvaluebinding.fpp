// A FUNCTION BOUND TO A NAME IS STILL CALLABLE THROUGH THAT NAME, and a
// MUTABLE one calls whatever it currently holds. Both were silently wrong,
// and neither said anything under `--strict`:
//
//  * `let g = f` then `g ()` ran NOTHING. The dead-code pass decides whether a
//    top-level statement has effects to deliver by following the callee NAME,
//    and a binding whose body is not a lambda read as a pure name-read — so
//    `g` had no effects, the statement was not a root, and f, g and the call
//    were all deleted.
//  * `let mutable action = fun () -> ...` had its INITIAL lambda copied to
//    every call site by the inliner, so a later `action <- ...` wrote a global
//    nothing read. The program ran the code it was written to replace.
//
// The shapes below are every way a function can arrive through a name:
// aliased, reassigned, captured, passed, stored, and recursively replaced.
module Core_fnvaluebinding

let mutable ntests = 0
let mutable failures = 0
let mutable trace = ""
let note (s : string) : unit = trace <- trace + s + ";"

let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

// ---- an alias calls the target -------------------------------------------
let f () = note "f"
let g = f
let h = g

// ---- a mutable function value observes its reassignment ------------------
let mutable action : unit -> unit = fun () -> note "old"
let callAction () = action ()
let retained = fun () -> action ()

// ---- an alias with arguments ---------------------------------------------
let add (a : int) (b : int) : int = a + b
let plus = add

// ---- a function stored in a record field ---------------------------------
type Holder = { mutable Run : unit -> unit }

let run () : unit =
    trace <- ""
    g ()
    h ()
    eq "alias" trace "f;f;"

    trace <- ""
    callAction ()
    retained ()
    eq "mutable-before" trace "old;old;"

    action <- fun () -> note "new"
    trace <- ""
    callAction ()
    retained ()
    action ()
    eq "mutable-after" trace "new;new;new;"

    // reassigned twice: the LAST value answers
    action <- fun () -> note "third"
    trace <- ""
    callAction ()
    eq "mutable-again" trace "third;"

    eq "alias-args" (string (plus 3 4)) "7"

    // an alias taken INSIDE a function, of a mutable global
    let indirect () =
        let local = action
        local ()
    trace <- ""
    indirect ()
    eq "local-alias" trace "third;"

    // a function passed as an argument and called there
    let apply (fn : unit -> unit) = fn ()
    trace <- ""
    apply g
    apply action
    eq "passed" trace "f;third;"

    // a field holding a function, replaced
    let hold = { Run = f }
    trace <- ""
    hold.Run ()
    hold.Run <- fun () -> note "field"
    hold.Run ()
    eq "field" trace "f;field;"

run ()
printfn "DONE tests=%d failures=%d" ntests failures
