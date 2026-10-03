#!/usr/bin/env bash
# WHAT ONE FILE CAN SEE OF ANOTHER.
#
# Every case here works when the two files are CONCATENATED and failed when
# they were compiled as separate files of one project — which is why the
# ports (fpp.adaptive, fpp.rendering, fpp.dom) all ended up concatenating
# their sources, an undocumented workaround for a compiler bug rather than a
# choice. A conformance suite cannot hold these: it is one file by
# construction, and one file is exactly the case that always worked.
#
#   * a GENERIC CLASS constructed through a type ABBREVIATION declared with
#     it (`type cval<'T> = ChangeableValue<'T>`). A primary constructor is
#     keyed by the type name's own offset and only an explicit `new` reached
#     the project member table, so the construction lowered as a read of the
#     alias NAME: the consumer file's whole init was dropped in silence, and
#     later — once that became loud — "the body is not available for
#     stamping" (~/claude/fpp-base-snags.md #42).
#   * `[<AutoOpen>]` on a type, whose statics must come into scope with the
#     module that declares it (#49).
#   * a cross-file ACTIVE PATTERN returning a tuple (#32) and a cross-file
#     `[<CustomOperation>]` builder (#37) — both fixed earlier, both regression
#     -prone: they ride project-wide SEEDS that a per-file parse cannot have.
#   * a STATIC MEMBER reached through its type (`Tok.Top`). The resolver
#     records a use only for a name its own file's env can answer, so the
#     head of a cross-file `T.Member` carried nothing, the access was never
#     read as a static one, and its type stayed a free VARIABLE: it fitted
#     every annotation and reached the backend as `unsupported unknown T` — a
#     stub, silent without --strict. It is what stopped fpp.rendering's
#     scene.fpp from building as separate files.
#   * facts a type declaration records for ITS OWN FILE only: a `default`
#     implementation inherited by a class in another file read as missing
#     ("does not implement inherited abstract member"), an `[<AbstractClass>]`
#     constructed from another file was accepted, and a bare overloaded static
#     of another file's `[<AutoOpen>]` type was rejected ("string vs int").
#     They ride the project-wide tables now (`$abstract:`/`$concrete:`, and the
#     member table's definition keys).
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
fpp="$root/src/Fpp.Cli/bin/Release/net10.0/fpp"
wt="$root/.wasmtime/bin/wasmtime"; [ -x "$wt" ] || wt="$HOME/.wasmtime/bin/wasmtime"
out=$(mktemp -d); trap 'rm -rf "$out"' EXIT

cat > "$out/lib.fpp" <<'FPP'
module XLib
type ChangeableValue<'T>(value : 'T) =
    let mutable v = value
    member x.Value with get () = v and set (nv : 'T) = v <- nv
// the abbreviation in the SAME `and` group as the class, which is how
// fpp.adaptive writes it — and the shape whose `and` the set accessor ate
and cval<'T> = ChangeableValue<'T>

[<AutoOpen; Sealed>]
type Dom =
    static member Cls (s : string) : string = "class=" + s

type Ex = | EInt of int | EPair of int * Ex
let (|PairP|_|) (e : Ex) =
    match e with
    | EPair (n, b) -> Some (n, b)
    | _ -> None

// a static reached through its TYPE from the other file, and written ABOVE
// the constructor it calls — the shape fpp.adaptive's AdaptiveToken has
type Tok =
    val mutable n : int
    static member Top = Tok(7)
    static member OfInt (v : int) = Tok(v)
    member x.N = x.n
    new (n : int) = { n = n }

type SB() =
    member x.Yield (u : unit) = ("", "")
    [<CustomOperation "texture">]
    member x.Texture ((s, f), t : string) = (t, f)
    [<CustomOperation "filter">]
    member x.Filter ((t, s), f : string) = (t, f)
    member x.Run (p : string * string) = p
let sam = SB()
FPP

cat > "$out/use.fpp" <<'FPP'
module XUse
open XLib
// the class through its abbreviation, at a SCALAR instantiation (the one
// that demands a stamp)
let c = cval 7
let cs = cval "s"
let t1 = printfn "%d %s" c.Value cs.Value
// a static of an auto-opened type, unqualified
let t2 = printfn "%s" (Cls "x")
// a tuple-returning active pattern
let t3 =
    match EPair (5, EInt 1) with
    | PairP (n, _) -> printfn "pair %d" n
    | _ -> printfn "MISS"
// a custom-operation builder
let r = sam { texture "Diffuse"
              filter "Linear" }
let t4 = printfn "ce %s %s" (fst r) (snd r)
// a static property and a static method of ANOTHER file's type. The
// annotation is load-bearing: it is what the free variable used to satisfy
let tok : Tok = Tok.Top
let t5 = printfn "tok %d %d" tok.N (Tok.OfInt 4).N
FPP

# TWO MODULES DECLARING THE SAME TYPE NAME, and an EXTENSION on the second.
# A second declaration at the same arity gets a decorated identity (Event@2),
# and the extension was exempted from that decoration — so `type Event with`
# in Second added its members to FIRST's Event. The use then resolved to
# nothing, reached the backend as a bare field, and the module died on an
# unconditional `unreachable`: clean under --strict, dead at run time.
cat > "$out/first.fpp" <<'FPP'
module XFirst
type Ev(value : int) =
    member x.Value = value
FPP
cat > "$out/second.fpp" <<'FPP'
module XSecond
type Ev(value : int) =
    member x.Value = value
type Ev with
    member x.Extended = x.Value + 1
FPP
cat > "$out/base.fpp" <<'FPP'
module XBase
type Greeter() =
    abstract Greet : unit -> string
    default _.Greet () = "base"
[<AutoOpen>]
type Tools =
    static member Twice (x : int) : int = x * 2
    static member Twice (x : string) : string = x + x
FPP
cat > "$out/derived.fpp" <<'FPP'
module XDerived
open XBase
type Derived() =
    inherit Greeter()
let d1 = printfn "greet %s" ((Derived()).Greet ())
let d2 = printfn "twice %d %s" (Twice 21) (Twice "ab")
FPP
cat > "$out/collide.fpp" <<'FPP'
module XCollide
open XSecond
let ev = XSecond.Ev(12)
let c1 = printfn "own %d" ev.Value
let c2 = printfn "ext %d" ev.Extended
FPP

"$fpp" build --strict -o "$out/x.wasm" "$out/lib.fpp" "$out/use.fpp" \
    "$out/first.fpp" "$out/second.fpp" "$out/base.fpp" "$out/derived.fpp" "$out/collide.fpp"
"$wt" run -W gc=y,exceptions=y "$out/x.wasm" > "$out/got.txt" 2>&1

cat > "$out/want.txt" <<'EXP'
7 s
class=x
pair 5
ce Diffuse Linear
tok 7 4
greet base
twice 42 abab
own 12
ext 13
EXP
if ! diff -u "$out/want.txt" "$out/got.txt"; then
    echo "CROSSFILE MISMATCH"; exit 1
fi

# an abstract class constructed from ANOTHER file must be rejected
cat > "$out/abs.fpp" <<'FPP'
module XAbs
[<AbstractClass>]
type Shape() =
    abstract Area : unit -> float
FPP
cat > "$out/absuse.fpp" <<'FPP'
module XAbsUse
open XAbs
let s = Shape()
FPP
if "$fpp" check "$out/abs.fpp" "$out/absuse.fpp" > "$out/abs.txt" 2>&1; then
    echo "CROSSFILE: constructing another file's abstract class was accepted"; exit 1
fi
grep -q "cannot instantiate 'Shape': it is abstract" "$out/abs.txt" \
    || { echo "CROSSFILE: wrong diagnostic for the abstract class"; cat "$out/abs.txt"; exit 1; }
echo "CROSSFILE OK (alias ctor, autoopen type, active pattern, custom op, static, same-name extension, inherited default, autoopen overload, abstract across files)"
