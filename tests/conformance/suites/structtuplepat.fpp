// A STRUCT TUPLE IN A MATCH CLAUSE MUST TEST, NOT ONLY BIND.
//
// `struct (a, b)` is by-value, so a clause holding one cannot lower to an
// ordinary `PTuple` (that reads field i at `HDR + 4*i` off a heap object).
// What it did instead was bind the whole value to a temp — a pattern that
// matches ANYTHING — and read the elements out into the binders. Right for
// `| struct (a, b) ->`, and silently wrong for every clause whose elements
// are not all binders: `match struct (7, "b") with struct (0, s)` took the
// FIRST arm and answered "zero:b".
//
// The refutable elements are tested in a GUARD now, which is exact rather
// than approximate — a clause whose guard fails falls through to the next
// clause, which is what a refutable element means. Each test is spelled as a
// match returning a bool, so a literal, a nullary union case and a nested
// pattern all work, and the binders inside them still reach the body.
//
// Separately: a struct tuple under a LIST shape (`struct (n, m) :: t`) was
// not recursed into at all, so its binders were never bound and the clause
// trapped as an unresolved variable.

let mutable tests = 0
let mutable failures = 0
let check (name : string) (got : string) (want : string) : unit =
    tests <- tests + 1
    if got <> want then
        failures <- failures + 1
        printfn "FAIL %s: got %s want %s" name got want

// ---- a LITERAL element is a test ---------------------------------------
let describe (t : struct (int * string)) : string =
    match t with
    | struct (0, s) -> "zero:" + s
    | struct (n, s) -> "n=" + string n + ":" + s

check "literal element does not swallow" (describe (struct (7, "b"))) "n=7:b"
check "literal element still matches" (describe (struct (0, "a"))) "zero:a"

// the same both ways round, so the answer cannot come from clause order
let describe2 (t : struct (int * string)) : string =
    match t with
    | struct (9, s) -> "nine:" + s
    | struct (0, s) -> "zero:" + s
    | struct (n, s) -> "other=" + string n + ":" + s

check "first of three" (describe2 (struct (9, "x"))) "nine:x"
check "second of three" (describe2 (struct (0, "y"))) "zero:y"
check "third of three" (describe2 (struct (4, "z"))) "other=4:z"

// ---- a literal in the SECOND position ----------------------------------
let snd2 (t : struct (int * int)) : string =
    match t with
    | struct (a, 0) -> "b-zero:" + string a
    | struct (a, b) -> string a + "/" + string b

check "second position literal" (snd2 (struct (5, 0))) "b-zero:5"
check "second position general" (snd2 (struct (5, 6))) "5/6"

// ---- BOTH elements are tests -------------------------------------------
let both (t : struct (int * int)) : string =
    match t with
    | struct (1, 2) -> "one-two"
    | struct (1, b) -> "one-" + string b
    | struct (a, b) -> string a + "-" + string b

check "both literals match" (both (struct (1, 2))) "one-two"
check "first matches only" (both (struct (1, 9))) "one-9"
check "neither matches" (both (struct (3, 4))) "3-4"

// ---- an ALL-BINDER clause still works (the case that was already right) --
let plain (t : struct (int * string)) : string =
    match t with
    | struct (n, s) -> string n + ":" + s

check "all binders" (plain (struct (3, "c"))) "3:c"

// ---- a WILDCARD element is irrefutable ----------------------------------
let wild (t : struct (int * int)) : string =
    match t with
    | struct (0, _) -> "zero-any"
    | struct (a, _) -> "any-" + string a

check "wildcard with literal sibling" (wild (struct (0, 77))) "zero-any"
check "wildcard general" (wild (struct (8, 77))) "any-8"

// ---- a `when` guard composes with the element tests ---------------------
let guarded (t : struct (int * int)) : string =
    match t with
    | struct (1, b) when b > 10 -> "one-big-" + string b
    | struct (1, b) -> "one-small-" + string b
    | struct (a, b) -> string a + "+" + string b

check "guard passes" (guarded (struct (1, 20))) "one-big-20"
check "guard fails falls through" (guarded (struct (1, 2))) "one-small-2"
check "guard not reached" (guarded (struct (5, 20))) "5+20"

// ---- a struct tuple under a CONS pattern --------------------------------
let rec total (xs : struct (int * int) list) : int =
    match xs with
    | struct (n, m) :: t -> n + m + total t
    | [] -> 0

check "cons binds both elements" (string (total [ struct (1, 2); struct (3, 4) ])) "10"
check "cons on empty" (string (total [])) "0"

// a literal element under a cons, so the test has to survive the nesting
let rec countZeroFirst (xs : struct (int * int) list) : int =
    match xs with
    | struct (0, _) :: t -> 1 + countZeroFirst t
    | _ :: t -> countZeroFirst t
    | [] -> 0

check "literal under cons" (string (countZeroFirst [ struct (0, 1); struct (2, 3); struct (0, 9) ])) "2"

// ---- a struct tuple inside an ordinary TUPLE pattern --------------------
let mixed (p : bool * struct (int * int)) : string =
    match p with
    | (true, struct (0, b)) -> "t-zero-" + string b
    | (true, struct (a, b)) -> "t-" + string a + "-" + string b
    | (false, struct (a, _)) -> "f-" + string a

check "struct inside tuple, literal" (mixed (true, struct (0, 5))) "t-zero-5"
check "struct inside tuple, general" (mixed (true, struct (4, 5))) "t-4-5"
check "struct inside tuple, other arm" (mixed (false, struct (6, 7))) "f-6"

printfn "DONE tests=%d failures=%d" tests failures
