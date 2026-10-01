// TEN LIBRARY-SESSION GAPS (fpp.dom known-issues, 2026-09-28). Each one
// built and then answered wrongly, trapped, or was rejected where F# accepts:
//
//  * `if x < lo then c else int64 x` became a `select`, which evaluates BOTH
//    arms — the float->int truncation trapped before the guard could stop it
//  * `let inline f (v : ^a) = float v` read the BOX POINTER of a float as an
//    int: the conversion's source kind was empty and the stamp never filled it
//  * `N.second.Value` with a companion module `N` beside type `N` was read
//    as a static of the type ("N has no member second")
//  * `inherit Event(value)` called the primary constructor even when a
//    secondary `new(value : int)` was the one the argument fits
//  * labels in an abstract signature were not parameter names, so a named
//    call through the interface reported its labels as unbound values
//  * `fun o -> o.soCalls` parked until after `sum` generalized, so its
//    receiver and result were quantified; the result defaulted to obj and
//    the Zero provider was a stub
//  * a bare overloaded static of an [<AutoOpen>] type took the resolver's
//    one overload and rejected the other ("string vs int")
//  * inside a module whose own type `Dom` has static `Wrap`, `Dom.Wrap` was
//    taken as a global `module Dom`'s type Wrap ("no constructors")
//  * `uint32 "128"` (and byte/sbyte/int16/uint16 of a string) converted the
//    string's ADDRESS: no string-source arm, so the integer catch-all ran
//  * an overloaded AutoOpen static used as a function VALUE stayed parked
//    until the end of the file, after a later overloaded Yield had fixed its
//    element type — it is now chosen within its binding
//  * `[|-1;2|]` (no space after `[|`) parsed as a list: the lexer read `|-`
//    as one operator
//  * `type Word = int` in module B expanded to module A's `type Word =
//    uint32`: abbreviations were keyed by bare name
//  * `open Child` after `open Outer` (or `open Defs` inside its parent)
//    imported nothing: the path was matched as written
//  * a constructor `let` got a fresh scope for written type variables, so
//    `'a` there was not the class' `'a`
//  * `g.[c.X, c.Y] <- v` reported `c.Y` as an immutable field, and a tupled
//    `get (i, j)` accessor lost its parameters
//  * `GC.Collect(n, GCCollectionMode.Forced, b, c)`: no GCCollectionMode
//  * `new() = T(...)` left the delegated constructor's type arguments free
module Core_libgaps3

let mutable ntests = 0
let mutable failures = 0
let eq (name : string) (got : string) (want : string) : unit =
    ntests <- ntests + 1
    if got <> want then
        failures <- failures + 1
        printfn "NO: %s got %s want %s" name got want

// select must not evaluate a trapping conversion
let convert (ns : float) =
    if ns = (1.0 / 0.0) then 9223372036854775807L
    elif ns <> ns || ns = (-1.0 / 0.0) then -9223372036854775808L
    elif ns >= 9223372036854775808.0 then 9223372036854775807L
    elif ns < -9223372036854775808.0 then -9223372036854775808L
    else int64 ns
let clampLow (ns : float) = if ns < -1.0e19 then 5L else int64 ns
eq "guard-low"  (string (convert -2.3e19)) "-9223372036854775808"
eq "guard-high" (string (convert 2.3e19)) "9223372036854775807"
eq "guard-mid"  (string (convert 12.7)) "12"
eq "guard-one"  (string (clampLow -2.3e19)) "5"

// generic inline conversions
let inline toFloat (v : ^a) = float v
let inline toInt64 (v : ^a) = int64 v
eq "tofloat-int"   (sprintf "%.1f" (toFloat 2)) "2.0"
eq "tofloat-float" (sprintf "%.1f" (toFloat 2.5)) "2.5"
eq "toint64-int"   (string (toInt64 17)) "17"
eq "toint64-long"  (string (toInt64 17L)) "17"
eq "toint64-float" (string (toInt64 17.5)) "17"

// companion module constants
[<Struct>]
type NanoTime =
    val mutable public Value : int64
    new (value : int64) = { Value = value }
    static member Second = NanoTime(1000000000L)
module NanoTime =
    let second : NanoTime = NanoTime.Second
    let direct : NanoTime = NanoTime(1000000000L)
eq "companion-a" (string NanoTime.second.Value) "1000000000"
eq "companion-b" (string NanoTime.direct.Value) "1000000000"

// the base's secondary constructor
type Data = { Value : int; Extra : int }
and [<AbstractClass>] Event(data : Data) =
    member x.Value = data.Value
    member x.Extra = data.Extra
    abstract Copy : int -> Event
    new(value : int) = Event({ Value = value; Extra = 9 })
type Custom(value : int) =
    inherit Event(value)
    override x.Copy other = Custom(other) :> Event
let ev = Custom(12)
eq "base-secondary" (string ev.Value) "12"
eq "base-extra"     (string ev.Extra) "9"
eq "base-copy"      (string (ev.Copy 24).Value) "24"

// labels in an abstract signature name its parameters
type IHandler =
    abstract Capture : state : obj * pointerId : int -> string
let invoke (ctx : IHandler) (self : obj) = ctx.Capture(pointerId = 7, state = self)
let h = { new IHandler with member _.Capture (s, p) = string (unbox<int> s) + ":" + string p }
eq "named-iface" (invoke h (box 5)) "5:7"

// a record label types an unannotated receiver
type Draw = { FaceVertexCount : int; InstanceCount : int }
type Item = { soCalls : Draw[]; Other : int }
let total objects = objects |> List.sumBy (fun o -> o.soCalls.[0].FaceVertexCount)
let item = { soCalls = [| { FaceVertexCount = 3; InstanceCount = 1 } |]; Other = 0 }
eq "label-sum" (string (total [ item; item ])) "6"

// bare overloaded static of an auto-opened type
[<AbstractClass; Sealed; AutoOpen>]
type Picks private () =
    static member Pick(value : string) = "string:" + value
    static member Pick(value : int) = "int:" + string value
eq "autoopen-int"    (Pick 7) "int:7"
eq "autoopen-string" (Pick "text") "string:text"
eq "autoopen-qual"   (Picks.Pick 7) "int:7"

// an in-scope type shadows a same-named module elsewhere
module Dom =
    type Wrap =
        static member Unrelated = 0
module Html =
    type Dom private () =
        static member Wrap(value : string) = "wrapped:" + value
    let wrapped = Dom.Wrap "soft"
eq "shadow-module" Html.wrapped "wrapped:soft"

// narrow integers parse a STRING (they converted the string's address)
eq "parse-uint32"  (string (uint32 "4294967295")) "4294967295"
eq "parse-uint32b" (string (uint32 "128")) "128"
eq "parse-byte"    (string (byte "200")) "200"
eq "parse-sbyte"   (string (sbyte "-5")) "-5"
eq "parse-int16"   (string (int16 "-300")) "-300"
eq "parse-uint16"  (string (uint16 "60000")) "60000"

// an overloaded AutoOpen static used as a FUNCTION VALUE, then consumed by an
// overloaded Yield: chosen from the pipeline's element type, within the binding
type Att = { AK : string; AV : string }
[<AbstractClass; Sealed; AutoOpen>]
type Html private () =
    static member Val(v : string) = { AK = "value"; AV = "s:" + v }
    static member Val(v : int) = { AK = "value"; AV = "i:" + string v }
    static member Cls(c : string) = { AK = "class"; AV = c }
    static member Cls(c : seq<string>) = { AK = "class"; AV = String.concat " " c }
type Bld() =
    member _.Yield(a : list<Att>) = a |> List.map (fun x -> x.AV)
    member _.Yield(a : list<seq<Att>>) = [ "seq" ]
    member _.Run(xs : string list) = String.concat "," xs
let bld = Bld()
let mappedVal = [ 12 ] |> List.map Val
eq "group-bound" (bld { yield mappedVal }) "i:12"
eq "group-inline" (bld { yield ([ [| "a"; "b" |] ] |> List.map Cls) }) "a b"
eq "group-string" (bld { yield ([ "x" ] |> List.map Val) }) "s:x"

// `[|` directly followed by an operator char: `|-` lexed as one operator,
// so the literal parsed as a LIST ("array<int> vs list<int>")
let negArr : int[] = [|-1;2|]
let negVar = 4
let arrPat (a : int[]) = match a with [|-1; y|] -> y | [||] -> 0 | _ -> 99
eq "neg-array"   (string negArr.[0]) "-1"
eq "neg-float"   (string [|-1.5; 2.0|].[0]) "-1.5"
eq "neg-var"     (string [|-negVar|].[0]) "-4"
eq "neg-pattern" (string (arrPat [|-1; 5|])) "5"
eq "empty-array" (string (arrPat [||])) "0"

// same-named ABBREVIATIONS in two modules: each module's uses mean its own
module AliasA =
    type Word = uint32
    let big : Word = 4000000000u
module AliasB =
    type Word = int
    type Holder = { held : Word }
    let h : Holder = { held = -3 }
eq "alias-local"     (string AliasB.h.held) "-3"
eq "alias-first"     (string AliasA.big) "4000000000"

// RELATIVE opens: a module reached through an earlier open, or through the
// enclosing module, was matched as written and imported nothing
module RelOuter =
    type RelValue = { first : uint32 }
    module RelChild =
        type RelValue = { nested : float32 }
module RelParent =
    module Defs =
        type RelValue = { local : int }
    open Defs
    type Host = { value : RelValue }
    let v : Host = { value = { local = 23 } }
open RelOuter
open RelChild
type RelHost = { value : RelValue }
let relV : RelHost = { value = { nested = 0.5f } }
eq "rel-nested" (sprintf "%.1f" relV.value.nested) "0.5"
eq "rel-local"  (string RelParent.v.value.local) "23"

// a CONSTRUCTOR let names the CLASS' type parameter
type Dflt<'a>(x : 'a) =
    let zero = Unchecked.defaultof<'a>
    member _.Both = (x, zero)
eq "ctor-let-tyvar" (sprintf "%A" (Dflt<int>(5)).Both) "(5, 0)"

// a TWO-INDEX indexer written with field arguments: the field check took the
// last identifier of `g.[c.X, c.Y]`, and the accessor dropped its binders
type Grid() =
    let cells = Array.zeroCreate<int> 16
    member x.Item
        with get (i : int, j : int) = cells.[i * 4 + j]
        and set (i : int, j : int) (v : int) = cells.[i * 4 + j] <- v
type Cell = { CX : int; CY : int }
let grid = Grid()
let cell = { CX = 1; CY = 2 }
grid.[cell.CX, cell.CY] <- 9
eq "indexer-fields" (string grid.[1, 2]) "9"

// GC.Collect's four-argument overload: GCCollectionMode did not exist
System.GC.Collect(1, System.GCCollectionMode.Forced, true, true)
eq "gc-collect-mode" "collected" "collected"

// a secondary constructor delegating to the primary builds THIS instantiation
type Holder<'a>(v : 'a) =
    member _.V = v
    new() = Holder(Unchecked.defaultof<'a>)
eq "secondary-delegate" (string (Holder<int>()).V) "0"

printfn "DONE tests=%d failures=%d" ntests failures
