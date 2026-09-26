module Fpp.Tests.ClassTests

open Expecto
open Fpp

// The class layer, end to end. The oracle cannot arbitrate these: `class`
// and `instance` are not F#, so the expected output is written out here.
// What IS oracle-checked is that the primitive instances did not change any
// arithmetic — that is the rest of the suite still passing.

let private wasmtime =
    System.Environment.GetFolderPath System.Environment.SpecialFolder.UserProfile
    + "/.wasmtime/bin/wasmtime"

let private compile (lines : string list) : byte[] * string list =
    let ws = Workspace()
    ws.SetFileText "prog.fpp" (String.concat "\n" ("module M" :: lines) + "\n")
    ws.EmitProgramWasmPreload ()

let private diagnostics (lines : string list) : string list =
    let ws = Workspace()
    ws.SetFileText "prog.fpp" (String.concat "\n" ("module M" :: lines) + "\n")
    ws.Diagnostics "prog.fpp" |> List.map (fun d -> d.Message)

let private run (lines : string list) : string =
    let bytes, errors = compile lines
    Expect.isEmpty errors "emission errors"
    let code, out, err = Fpp.Tests.WasmRun.run bytes
    Expect.equal code 0 (sprintf "wasmtime failed: %s" err)
    out

let private typeOf (lines : string list) (name : string) : string option =
    let ws = Workspace()
    let src = String.concat "\n" ("module M" :: lines) + "\n"
    ws.SetFileText "prog.fpp" src
    let inf = ws.TypeCheck "prog.fpp"
    let at = src.IndexOf ("let " + name + " ")
    inf.DefTypes
    |> List.tryPick (fun (off, _, ty) -> if off = at + 4 then Some ty else None)

let private v2d =
    [ "[<Struct>]"
      "type V2d = { X : float; Y : float }"
      "instance Add<V2d, V2d>"
      "    type Result = V2d"
      "    static (+) a b = { X = a.X + b.X; Y = a.Y + b.Y }"
      "instance Sub<V2d, V2d>"
      "    type Result = V2d"
      "    static (-) a b = { X = a.X - b.X; Y = a.Y - b.Y }"
      "instance Mul<V2d, V2d>"
      "    type Result = V2d"
      "    static (*) a b = { X = a.X * b.X; Y = a.Y * b.Y }"
      "instance Zero<V2d>"
      "    static Zero = { X = 0.0; Y = 0.0 }"
      "instance One<V2d>"
      "    static One = { X = 1.0; Y = 1.0 }"
      "instance Num<V2d>" ]

[<Tests>]
let primitiveInstanceTests =
    testList "classes: primitive instances" [
        test "every primitive numeric type has the operator zoo" {
            let out =
                run [ "let a = print (7 + 3)"
                      "let b = print (7 - 3)"
                      "let c = print (7 * 3)"
                      "let d = print (7 / 3)"
                      "let e = print (7 % 3)"
                      "let f = print (7.5 + 2.5)"
                      "let g = print (7.5 / 2.5)"
                      "let h = print (7L * 3L)"
                      "let i = print (7u + 3u)"
                      "let j = print (7.5f - 2.5f)"
                      "let k = print (\"ab\" + \"cd\")" ]
            Expect.equal out "10\n4\n21\n2\n1\n10\n3\n21\n10\n5\nabcd\n" "the whole zoo"
        }
        test "Zero and One exist at every numeric type" {
            let out =
                run [ "let a = print (Zero + One)"
                      "let b : float = Zero"
                      "let c = print (b + One)"
                      "let d : int64 = One"
                      "let e = print (d + One)" ]
            // an unconstrained Zero/One defaults to int, as F# does
            Expect.equal out "1\n1\n2\n" "Zero and One resolve by the type they are used at"
        }
        test "an operator with no instance names the missing one" {
            let msgs = diagnostics [ "let a = 1 + \"x\"" ]
            Expect.contains msgs "no instance Add<int, string>" "the operator, its operands, the missing instance"
        }
        test "float remainder works, though wasm has no instruction for it" {
            // the instance supplies a BODY (a - b * truncate (a / b)) where
            // the backend has nothing to emit
            Expect.equal (run [ "let a = print (7.5 % 2.0)"; "let b = print (-7.5 % 2.0)" ])
                "1.5\n-1.5\n" "same sign as the dividend, as in F#"
        }
        test "an operator with no instance at all is still an error" {
            let msgs = diagnostics [ "let a = 1 % \"x\"" ]
            Expect.contains msgs "no instance Rem<int, string>" "named, with both operands"
        }
    ]

[<Tests>]
let genericMathTests =
    testList "classes: generic math" [
        test "an unannotated operator generalizes over its operands" {
            Expect.equal (typeOf [ "let add a b = a + b" ] "add") (Some "'a -> 'b -> 'c")
                "the result is the instance's, not the left operand's"
        }
        test "a known result narrows the operands" {
            // only Add<int,int> has Result = int, so the choice is forced
            Expect.equal (typeOf [ "let add a b = a + b + 1" ] "add") (Some "int -> int -> int")
                "improvement runs backwards from the result too"
        }
        test "a generic operator is stamped per instantiation" {
            // before the class layer this emitted i32.add for every type and
            // trapped on the float call
            let out =
                run [ "let add a b = a + b"
                      "let a = print (add 1 2)"
                      "let b = print (add 1.5 2.5)"
                      "let c = print (add \"x\" \"y\")" ]
            Expect.equal out "3\n4\nxy\n" "one body, three specializations"
        }
        test "comparison and unary minus are class members too" {
            // both used to run the INTEGER instruction at every type once the
            // body was generic, and trap on a float
            let out =
                run [ "let mx a b = if a > b then a else b"
                      "let neg (x : 'a) : 'a when Num<'a> = -x"
                      "let a = print (mx 3 4)"
                      "let b = print (mx 2.5 1.5)"
                      "let c = print (mx \"a\" \"b\")"
                      "let d = print (neg 3)"
                      "let e = print (neg 2.5)" ]
            Expect.equal out "4\n2.5\nb\n-3\n-2.5\n" "Ordered and Neg stamp like the rest"
        }
        test "a generic operator inside a match guard is stamped" {
            // the guard is as much part of the body as the result is; it was
            // not being walked when deciding what to specialize
            let out =
                run [ "let classify t ="
                      "    match t with"
                      "    | a, b when a > b -> \"first\""
                      "    | a, b when a < b -> \"second\""
                      "    | _ -> \"same\""
                      "let a = print (classify (2, 1))"
                      "let b = print (classify (1.5, 2.5))" ]
            Expect.equal out "first\nsecond\n" "guards specialize with their clause"
        }
        test "a closed class carries the genericity" {
            let out =
                run [ "let sum3 (a : 'a) (b : 'a) (c : 'a) : 'a when Num<'a> = a + b + c"
                      "let a = print (sum3 1 2 3)"
                      "let b = print (sum3 1.5 2.5 3.5)" ]
            Expect.equal out "6\n7.5\n" "Num<'a> discharges the operator constraints"
        }
    ]

/// Run and parse one float per line, then compare to what F# computes.
/// The transcendentals are OUR implementation, not a binding to libm, so
/// they are checked to a tolerance rather than byte-exactly.
let private floats (lines : string list) : float list =
    run lines |> fun out ->
        out.Split '\n'
        |> Array.filter (fun l -> l.Trim() <> "")
        |> Array.map (fun l ->
            // the printer emits .NET's own glyphs for the special values
            match l.Trim() with
            | "\u221e" -> System.Double.PositiveInfinity
            | "-\u221e" -> System.Double.NegativeInfinity
            | "NaN" -> nan
            | t -> System.Double.Parse (t, System.Globalization.CultureInfo.InvariantCulture))
        |> Array.toList

let private closeTo (name : string) (got : float) (want : float) =
    // print gives 15 decimal places, so tiny values are limited by the
    // FORMAT rather than the computation; compare relative where possible
    let rel = if want = 0.0 then abs got else abs ((got - want) / want)
    Expect.isLessThan rel 1e-11 (name + ": got " + string got + ", want " + string want)

[<Tests>]
let mathSurfaceTests =
    testList "classes: the math surface" [
        test "sqrt, abs, truncate and min/max are machine instructions" {
            let out =
                run [ "let a = print (sqrt 16.0)"
                      "let b = print (truncate 3.7)"
                      "let c = print (truncate (0.0 - 3.7))"
                      "let d = print (abs (0 - 7))"
                      "let e = print (abs (0.0 - 2.5))"
                      "let f = print (min 3 4)"
                      "let g = print (max 2.5 1.5)"
                      "let h = print (min \"b\" \"a\")" ]
            Expect.equal out "4\n3\n-3\n7\n2.5\n3\n2.5\na\n" "the exact ones"
        }
        test "exp, log and the trigonometric functions match F#" {
            let got =
                floats [ "let a = print (exp 1.0)"
                         "let b = print (exp 10.0)"
                         "let c = print (log 100.0)"
                         "let d = print (log 0.5)"
                         "let e = print (sin 0.5)"
                         "let f = print (cos 0.5)"
                         "let g = print (tan 0.5)"
                         "let h = print (sin 10.0)"
                         "let i = print (cos 10.0)" ]
            let want =
                [ exp 1.0; exp 10.0; log 100.0; log 0.5
                  sin 0.5; cos 0.5; tan 0.5; sin 10.0; cos 10.0 ]
            List.iteri (fun i (g, w) -> closeTo ("term " + string i) g w) (List.zip got want)
        }
        test "hyperbolic and inverse trigonometric functions match F#" {
            let got =
                floats [ "let a = print (sinh 0.5)"
                         "let b = print (cosh 0.5)"
                         "let c = print (tanh 0.5)"
                         "let d = print (sinh 3.0)"
                         "let e = print (cosh 3.0)"
                         "let f = print (tanh 3.0)"
                         "let g = print (asin 0.5)"
                         "let h = print (acos 0.5)"
                         "let i = print (atan 0.5)"
                         "let j = print (atan 2.0)"
                         "let k = print (atan2 1.0 2.0)"
                         "let l = print (atan2 (0.0 - 1.0) (0.0 - 2.0))" ]
            let want =
                [ sinh 0.5; cosh 0.5; tanh 0.5; sinh 3.0; cosh 3.0; tanh 3.0
                  asin 0.5; acos 0.5; atan 0.5; atan 2.0
                  atan2 1.0 2.0; atan2 -1.0 -2.0 ]
            List.iteri (fun i (g, w) -> closeTo ("term " + string i) g w) (List.zip got want)
        }
        test "an integer exponent is exact, not exp (b log a)" {
            let out =
                run [ "let a = print (2.0 ** 10.0)"
                      "let b = print ((0.0 - 2.0) ** 3.0)"
                      "let c = print (2.0 ** (0.0 - 2.0))" ]
            Expect.equal out "1024\n-8\n0.25\n" "repeated squaring, so the answer is exact"
        }
        test "a fractional exponent goes through exp and log" {
            let got = floats [ "let a = print (2.0 ** 0.5)"; "let b = print (10.0 ** 1.5)" ]
            List.iteri (fun i (g, w) -> closeTo ("term " + string i) g w)
                (List.zip got [ 2.0 ** 0.5; 10.0 ** 1.5 ])
        }
        test "float32 has the surface too" {
            let out = run [ "let a = print (sqrt 16.0f)"; "let b = print (abs (0.0f - 2.5f))" ]
            Expect.equal out "4\n2.5\n" "same classes, narrower instances"
        }
        test "the surface is generic over the float width" {
            // one body, both widths — what the class layer is for
            let out =
                run [ "let hyp (a : 'a) (b : 'a) : 'a when Floating<'a> = sqrt (a * a + b * b)"
                      "let a = print (hyp 3.0 4.0)"
                      "let b = print (hyp 3.0f 4.0f)" ]
            Expect.equal out "5\n5\n" "stamped per width"
        }
    ]

[<Tests>]
let float16Tests =
    testList "float16" [
        test "halves round exactly as System.Half does" {
            // normals, subnormals, exact ties, and the 65520 overflow edge
            let vals =
                [ "0.0"; "1.0"; "1.5"; "2.25"; "3.75"; "-1.0"; "-0.5"
                  "65504.0"; "65519.0"
                  "6.103515625e-05"; "6.0e-05"; "5.96046448e-08"
                  // just above the tie between zero and the smallest
                  // subnormal — it disagrees if the conversion rounds twice
                  "2.98023224e-08"; "2.9802322387695312e-08"
                  "1.5e-08"; "1.0009765625"; "1.00048828125"
                  "0.1"; "0.2"; "0.3"; "12345.0"; "-12345.0" ]
            let got =
                floats (vals |> List.mapi (fun i v -> "let v" + string i + " = print (float32 (float16 (" + v + ")))"))
            let want =
                vals |> List.map (fun v ->
                    let d = System.Double.Parse (v, System.Globalization.CultureInfo.InvariantCulture)
                    float (float32 (System.Half.op_Explicit d : System.Half)))
            // `print` emits 15 decimal places, so a subnormal half is
            // limited by the FORMAT, not by the conversion. Adjacent halves
            // are 6e-8 apart at their closest, so this still pins the
            // rounding to the correct neighbour.
            List.iteri
                (fun i (g, w : float) ->
                    Expect.isLessThan (abs (g - w)) (1e-15 + 1e-9 * abs w)
                        ("value " + string i + ": got " + string g + ", want " + string w))
                (List.zip got want)
        }
        test "overflow saturates to infinity, and printing it does not trap" {
            // 65520 is exactly halfway between the largest half and 65536,
            // so ties-to-even rounds it UP and out of range
            Expect.equal (run [ "let a = print (float32 (float16 65520.0))"
                                "let b = print (float32 (float16 70000.0))"
                                "let c = print (float32 (float16 (0.0 - 70000.0)))" ])
                "\u221e\n\u221e\n-\u221e\n" "saturates, and prints as .NET does"
        }
        test "arithmetic is the correctly-rounded half, not an approximation" {
            // f32 carries 24 significand bits and a half needs 11; double
            // rounding is innocuous at 2p+2, so computing in f32 and rounding
            // ONCE gives exactly what native f16 hardware would
            let pairs = [ 1.0, 3.0; 1.5, 2.25; 0.1, 0.2; 1000.0, 0.001; 65504.0, 65504.0; -3.5, 1.25 ]
            let ops = [ "+"; "-"; "*"; "/" ]
            let lit (v : float) =
                let s = v.ToString ("R", System.Globalization.CultureInfo.InvariantCulture)
                if s.Contains "." || s.Contains "E" then s else s + ".0"
            let lines =
                [ for i, (a, b) in List.indexed pairs do
                    for j, op in List.indexed ops do
                      yield "let v" + string i + "_" + string j
                            + " = print (float32 (" + lit a + "h " + op + " " + lit b + "h))" ]
            let got = floats lines
            let half (v : float) : System.Half = System.Half.op_Explicit v
            let want =
                [ for a, b in pairs do
                    for op in ops do
                      let x, y = half a, half b
                      let r = match op with
                              | "+" -> x + y
                              | "-" -> x - y
                              | "*" -> x * y
                              | _ -> x / y
                      yield float (float32 r) ]
            Expect.equal got want "every operation matches System.Half"
        }
        test "halves get the whole class surface" {
            let out =
                run [ "let a = print (float32 (sqrt 16.0h))"
                      "let b = print (float32 (abs (0.0h - 3.5h)))"
                      "let c = print (float32 (min 1.5h 2.5h))"
                      "let d = print (float32 (max 1.5h 2.5h))"
                      "let e = print (if 1.5h < 2.5h then 1 else 0)"
                      "let f = print (compare 2.5h 1.5h)"
                      "let g = print (float32 (Zero + One : float16))" ]
            Expect.equal out "4\n3.5\n1.5\n2.5\n1\n1\n1\n" "same classes, an f32-backed instance"
        }
        test "generic code runs at the half width too" {
            let out =
                run [ "let hyp (a : 'a) (b : 'a) : 'a when Floating<'a> = sqrt (a * a + b * b)"
                      "let a = print (hyp 3.0 4.0)"
                      "let b = print (hyp 3.0f 4.0f)"
                      "let c = print (float32 (hyp 3.0h 4.0h))" ]
            Expect.equal out "5\n5\n5\n" "one body, three widths"
        }
        test "packed half arrays read, write and fold correctly" {
            let out =
                run [ "let xs = [| 1.5h; 2.25h; 3.0h |]"
                      "let a = print (float32 xs.[1])"
                      "let b ="
                      "    xs.[2] <- 0.5h"
                      "    print (float32 xs.[2])"
                      "let big = Array.create 1000 1.0h"
                      "let sum (a : 'a[]) (z : 'a) : 'a when Num<'a> ="
                      "    let mutable acc = z"
                      "    let mutable i = 0"
                      "    while i < a.Length do"
                      "        acc <- acc + a.[i]"
                      "        i <- i + 1"
                      "    acc"
                      "let c = print (float32 (sum big Zero))"
                      "let d = print (float32 (sum xs Zero))" ]
            // 1000 ones: integers are exact in f16 up to 2048
            Expect.equal out "2.25\n0.5\n1000\n4.25\n" "packed storage behaves like storage"
        }
        test "an E-exponent literal survives emission" {
            // the emitter dropped `E` and `+` from float literals, turning
            // 1.0E5 into 1.05
            Expect.equal (run [ "let a = print 1.0E5"; "let b = print 2.0e+3" ]) "100000\n2000\n" "exponent kept"
        }
    ]

[<Tests>]
let qualificationTests =
    testList "classes: qualified members" [
        test "a member can always be named through its class" {
            let out =
                run [ "let a = print (Zero.Zero + One.One)"
                      "let b = print (Add.(+) 3 4)"
                      "let c = print (Mul.(*) 2.5 4.0)" ]
            // the qualification says which CLASS; the instance is still
            // whatever the operand types select
            Expect.equal out "1\n7\n10\n" "class-qualified names resolve like bare ones"
        }
        test "qualification survives at a user instance" {
            let out =
                run (v2d @
                     [ "let z : V2d = One.One"
                       "let a = print (Add.(+) z z).X" ])
            Expect.equal out "2\n" "the operator member is the instance's body"
        }
        test "a qualified member still picks the instance by type" {
            let out = run (v2d @ [ "let z : V2d = Zero.Zero"; "let a = print z.Y" ])
            Expect.equal out "0\n" "Zero.Zero at V2d is the user instance's Zero"
        }
    ]

[<Tests>]
let userInstanceTests =
    testList "classes: user instances" [
        test "a type gains the operators by declaring instances" {
            let out =
                run (v2d @
                     [ "let p = { X = 1.0; Y = 2.0 } + { X = 3.0; Y = 4.0 }"
                       "let a = print p.X"
                       "let b = print p.Y" ])
            Expect.equal out "4\n6\n" "the instance body is what runs"
        }
        test "an operator may leave its operand type" {
            // the shape Num cannot express: scalar * vector = vector
            let out =
                run (v2d @
                     [ "instance Mul<float, V2d>"
                       "    type Result = V2d"
                       "    static (*) s v = { X = s * v.X; Y = s * v.Y }"
                       "let q = 2.0 * { X = 1.0; Y = 2.5 }"
                       "let a = print q.X"
                       "let b = print q.Y" ])
            Expect.equal out "2\n5\n" "Mul<float, V2d> resolves heterogeneously"
        }
        test "generic code runs at a user type" {
            let out =
                run (v2d @
                     [ "let sum3 (a : 'a) (b : 'a) (c : 'a) : 'a when Num<'a> = a + b + c"
                       "let x = sum3 { X = 1.0; Y = 2.0 } { X = 3.0; Y = 4.0 } { X = 5.0; Y = 6.0 }"
                       "let a = print x.X"
                       "let b = print x.Y"
                       "let c = print (sum3 1 2 3)" ])
            Expect.equal out "9\n12\n6\n" "one generic body, a user instance and a builtin one"
        }
        test "Zero comes from the user instance" {
            let out = run (v2d @ [ "let z : V2d = Zero"; "let a = print z.X"; "let b = print (z + One).X" ])
            Expect.equal out "0\n1\n" "a class member is a name for what the instance provides"
        }
        test "min and max are componentwise on a vector, with no total order" {
            // the point of keeping MinMax off Ordered: a vector has a
            // componentwise minimum but no `compare`, and asking for one
            // would have been a lie
            let out =
                run (v2d @
                     [ "instance MinMax<V2d>"
                       "    static min a b = { X = min a.X b.X; Y = min a.Y b.Y }"
                       "    static max a b = { X = max a.X b.X; Y = max a.Y b.Y }"
                       "let p = { X = 1.0; Y = 5.0 }"
                       "let q = { X = 4.0; Y = 2.0 }"
                       "let a = print (min p q).X"
                       "let b = print (min p q).Y"
                       "let c = print (max p q).X"
                       "let d = print (max p q).Y" ])
            Expect.equal out "1\n2\n4\n5\n" "each component taken separately"
        }
        test "generic code over MinMax alone runs at both a scalar and a vector" {
            let out =
                run (v2d @
                     [ "instance MinMax<V2d>"
                       "    static min a b = { X = min a.X b.X; Y = min a.Y b.Y }"
                       "    static max a b = { X = max a.X b.X; Y = max a.Y b.Y }"
                       "let clamp (lo : 'a) (hi : 'a) (v : 'a) : 'a when MinMax<'a> = max lo (min hi v)"
                       "let a = print (clamp 0 10 42)"
                       "let b = print (clamp { X = 1.0; Y = 5.0 } { X = 4.0; Y = 2.0 } { X = 9.0; Y = 9.0 }).X" ])
            Expect.equal out "10\n4\n" "one body, a scalar instance and a vector one"
        }
        test "an instance must implement its class" {
            let msgs =
                diagnostics
                    [ "[<Struct>]"
                      "type P = { A : int }"
                      "instance Add<P, P>"
                      "    type Result = P" ]
            Expect.contains msgs "instance Add must implement (+)" "an empty instance is not a primitive one"
        }
    ]

[<Tests>]
let overloadTests =
    testList "member overloading" [
        test "overloads select by arity" {
            let out =
                run [ "type Calc(bias : int) ="
                      "    member x.Add(a : int) = a + bias"
                      "    member x.Add(a : int, b : int) = a + b + bias"
                      "let c = Calc(100)"
                      "let p = print (c.Add 5)"
                      "let q = print (c.Add(5, 6))" ]
            Expect.equal out "105\n111\n" "one and two arguments reach different bodies"
        }
        test "overloads select by argument type" {
            let out =
                run [ "type Printer() ="
                      "    member x.Show(v : int) = print v"
                      "    member x.Show(v : string) = print v"
                      "let p = Printer()"
                      "let a = p.Show 42"
                      "let b = p.Show \"hi\"" ]
            Expect.equal out "42\nhi\n" "the argument's type picks the body"
        }
        test "overloads distinguish tuple flavours — the acceptance-file case" {
            let out =
                run [ "type Sink() ="
                      "    member x.CopyTo(dst : (int * int)[], i : int) = print 1"
                      "    member x.CopyTo(dst : struct(int * int)[], i : int) = print 2"
                      "let s = Sink()"
                      "let refArr : (int * int)[] = [| (1, 2) |]"
                      "let a = s.CopyTo(refArr, 0)"
                      "let structArr = Array.zeroCreate<struct(int * int)> 1"
                      "let b = s.CopyTo(structArr, 0)" ]
            Expect.equal out "1\n2\n" "a ref tuple array and a struct tuple array are different overloads"
        }
        test "an exact overload beats one that fits by widening" {
            // Equals(obj) fits EVERY call once obj widens; without ranking it
            // always won and Equals(Box) was unreachable
            let out =
                run [ "type Box(v : int) ="
                      "    member x.V = v"
                      "    member x.Same(o : obj) = print 0"
                      "    member x.Same(o : Box) = print o.V"
                      "let b = Box(7)"
                      "let a = b.Same (Box 42)" ]
            Expect.equal out "42\n" "the specific overload wins"
        }
        test "STATIC overloads select too" {
            let out =
                run [ "type Make() ="
                      "    static member Of(v : int) = v + 1"
                      "    static member Of(v : string, k : int) = k"
                      "let a = print (Make.Of 41)"
                      "let b = print (Make.Of(\"x\", 9))" ]
            Expect.equal out "42\n9\n" "statics park and select like instance members"
        }
        test ".Length works where the element type is not statically known" {
            // the generic length helper was CALLED but never DEFINED, so any
            // module reaching it failed validation
            let out =
                run [ "let xs : (int * int)[] = [| (1, 2); (3, 4) |]"
                      "let a = print xs.Length" ]
            Expect.equal out "2\n" "ref-element arrays answer Length"
        }
    ]

[<Tests>]
let enumeratorTests =
    testList "the enumerator protocol" [
        test "for-in is structural: any GetEnumerator/MoveNext/Current shape" {
            let out =
                run [ "type Counter(n : int) ="
                      "    let mutable i = 0"
                      "    member x.MoveNext() ="
                      "        i <- i + 1"
                      "        i <= n"
                      "    member x.Current = i * 10"
                      "type Counting(n : int) ="
                      "    member x.GetEnumerator() = Counter(n)"
                      "let go ="
                      "    for v in Counting(3) do"
                      "        print v" ]
            Expect.equal out "10\n20\n30\n" "no interface required, as in F#"
        }
        test "a seq parameter enumerates through the vtable" {
            let out =
                run [ "type RngEn(n : int) ="
                      "    let mutable i = 0"
                      "    interface IEnumerator<int> with"
                      "        member e.MoveNext() ="
                      "            i <- i + 1"
                      "            i <= n"
                      "        member e.Current = i * 7"
                      "        member e.Dispose() = ()"
                      "type Rng(n : int) ="
                      "    interface IEnumerable<int> with"
                      "        member x.GetEnumerator() = RngEn(n) :> IEnumerator<int>"
                      "let total (xs : seq<int>) ="
                      "    let mutable s = 0"
                      "    for v in xs do"
                      "        s <- s + v"
                      "    s"
                      "let a = print (total (Rng 3 :> IEnumerable<int>))" ]
            Expect.equal out "42\n" "the concrete type is unknown at the loop"
        }
        test "for-in walks lists, destructuring included" {
            let out =
                run [ "let xs = [ 3; 4; 5 ]"
                      "let go ="
                      "    for x in xs do print x"
                      "let pairs = [ (1, 10); (2, 20) ]"
                      "let go2 ="
                      "    for (a, b) in pairs do print (a * b)" ]
            Expect.equal out "3\n4\n5\n10\n40\n" "a cons walk, and the binder may destructure"
        }
        test "for-in destructures tuple-element arrays" {
            let out =
                run [ "let xs : (int * int)[] = [| (2, 30); (4, 50) |]"
                      "let go ="
                      "    for (a, b) in xs do print (a + b)" ]
            Expect.equal out "32\n54\n" "a uniform-reference element array indexes plainly"
        }
        test "new-expressions have the type they construct" {
            // `new X<T>(args)` typed as a fresh variable, which left every
            // new-built enumerator opaque to the protocol
            let out =
                run [ "type Box<'a>(v : 'a) ="
                      "    member x.V = v"
                      "let b = new Box<int>(41)"
                      "let a = print (b.V + 1)" ]
            Expect.equal out "42\n" "new X(...) IS X(...)"
        }
        test "a member declared LATER in the class binds from an earlier body" {
            let out =
                run [ "type T() ="
                      "    member x.UseIt() = x.Later() + 1"
                      "    member x.Later() = 41"
                      "let t = T()"
                      "let a = print (t.UseIt())" ]
            Expect.equal out "42\n" "resolution waits for the fields table to be complete"
        }
    ]

[<Tests>]
let stdlibCoreTests =
    testList "stdlib as core" [
        test "lazy Seq combinators over a user enumerable" {
            let out =
                run [ "type RngEn(n : int) ="
                      "    let mutable i = 0"
                      "    interface IEnumerator<int> with"
                      "        member e.MoveNext() ="
                      "            i <- i + 1"
                      "            i <= n"
                      "        member e.Current = i"
                      "        member e.Dispose() = ()"
                      "type Rng(n : int) ="
                      "    interface IEnumerable<int> with"
                      "        member x.GetEnumerator() = RngEn(n) :> IEnumerator<int>"
                      "let src = Rng 6 :> seq<int>"
                      "let a = printfn \"%d\" (Seq.length src)"
                      "let b = printfn \"%d\" (src |> Seq.map (fun v -> v * 10) |> Seq.fold (fun s v -> s + v) 0)"
                      "let c = printfn \"%d\" (src |> Seq.filter (fun v -> v % 2 = 0) |> Seq.length)"
                      "let d = printfn \"%d\" (src |> Seq.truncate 3 |> Seq.length)"
                      "let e = printfn \"%b\" (src |> Seq.exists (fun v -> v = 5))"
                      "let f = printfn \"%b\" (src |> Seq.forall (fun v -> v < 5))" ]
            Expect.equal out "6\n210\n3\n3\ntrue\nfalse\n" "the pipeline is lazy and correct"
        }
        test "a partially applied format flows through a lazy map" {
            // the acceptance file does exactly this to render its elements
            let out =
                run [ "let s = [ 1; 2; 3 ] |> Seq.map (sprintf \"%A\") |> String.concat \"; \""
                      "let a = printfn \"[%s]\" s" ]
            Expect.equal out "[1; 2; 3]\n" "sprintf with missing arguments is a function"
        }
        test "the String module" {
            let out =
                run [ "let a = printfn \"%s\" (String.concat \"-\" [ \"x\"; \"y\"; \"z\" ])"
                      "let b = printfn \"%s\" (String.replicate 3 \"ab\")"
                      "let c = printfn \"%s\" (String.map (fun ch -> if ch = 'a' then 'A' else ch) \"banana\")"
                      "let d = printfn \"%d\" (String.length \"hello\")"
                      "let e = printfn \"%b\" (String.exists (fun ch -> ch = 'n') \"banana\")"
                      "let f = printfn \"%b\" (String.forall (fun ch -> ch = 'n') \"banana\")" ]
            Expect.equal out "x-y-z\nababab\nbAnAnA\n5\ntrue\nfalse\n" "the module surface"
        }
        test "KeyValuePair is a struct with Key and Value" {
            Expect.equal (run [ "let kv = KeyValuePair(1, \"one\")"
                                "let a = printfn \"%d=%s\" kv.Key kv.Value" ])
                "1=one\n" "constructs and reads"
        }
        test "Object.ReferenceEquals is the identity primitive" {
            let out =
                run [ "type Box(v : int) ="
                      "    member x.V = v"
                      "let b1 = Box(1)"
                      "let b2 = Box(1)"
                      "let a = printfn \"%b\" (System.Object.ReferenceEquals(b1, b1))"
                      "let b = printfn \"%b\" (System.Object.ReferenceEquals(b1, b2))" ]
            Expect.equal out "true\nfalse\n" "identity, not structure"
        }
        test "raising the collections exception carries its message" {
            let out =
                run [ "let f () ="
                      "    try"
                      "        raise (KeyNotFoundException \"missing!\")"
                      "    with"
                      "    | KeyNotFoundException m -> printfn \"caught %s\" m"
                      "let a = f ()" ]
            Expect.equal out "caught missing!\n" "throw and catch"
        }
    ]

[<Tests>]
let userClassTests =
    testList "user-defined typeclasses" [
        test "a declared class folds three types from one body" {
            // the playground's Monoid, end to end: mempty is a value-like
            // member (unit-lifted, applied at the name), combine a function,
            // and the generic body stamps per instance
            let out =
                run [ "[<AutoOpen>]\nclass Monoid<'a>"
                      "    static mempty : 'a"
                      "    static combine : 'a -> 'a -> 'a"
                      "instance Monoid<int>"
                      "    static mempty = 0"
                      "    static combine a b = a + b"
                      "instance Monoid<string>"
                      "    static mempty = \"\""
                      "    static combine a b = a + b"
                      "let mconcat (xs : 'a list) : 'a when Monoid<'a> ="
                      "    let mutable acc = mempty"
                      "    for x in xs do"
                      "        acc <- combine acc x"
                      "    acc"
                      "let a = print (mconcat [ 1; 2; 3 ])"
                      "let b = print (mconcat [ \"x\"; \"y\" ])" ]
            Expect.equal out "6\nxy\n" "one fold, two instances"
        }
        test "an associated type decides the result at the instance" {
            let out =
                run [ "[<AutoOpen>]\nclass Norm<'v>"
                      "    type Scalar"
                      "    static norm : 'v -> Scalar"
                      "instance Norm<float>"
                      "    type Scalar = float"
                      "    static norm v = abs v"
                      "instance Norm<int>"
                      "    type Scalar = int"
                      "    static norm v = abs v"
                      "let a = print (norm (0.0 - 2.5))"
                      "let b = print (norm (0 - 7))" ]
            Expect.equal out "2.5\n7\n" "Scalar comes from the instance"
        }
        test "a mutable binding does not generalize" {
            // the value restriction: quantifying a cell hands every read a
            // fresh variable the writes can no longer reach — `let mutable
            // acc = mempty` silently went int-only this way
            let ws = Fpp.Workspace()
            ws.SetFileText "t.fpp" (String.concat "\n" [
                "module M"
                "[<AutoOpen>]\nclass Monoid<'a>"
                "    static mempty : 'a"
                "    static combine : 'a -> 'a -> 'a"
                "instance Monoid<int>"
                "    static mempty = 0"
                "    static combine a b = a + b"
                "let mconcat (xs : 'a list) : 'a when Monoid<'a> ="
                "    let mutable acc = mempty"
                "    for x in xs do"
                "        acc <- combine acc x"
                "    acc"
                "" ])
            let inf = ws.TypeCheck "t.fpp"
            let src = System.String.Join ("\n", [| "module M" |])
            ignore src
            let hover = ws.HoverAt "t.fpp" ((ws.FileText "t.fpp").IndexOf "mconcat" + 1)
            match hover with
            | Some h -> Expect.stringContains h "Monoid<'a>" "stays generic under its class"
            | None -> failtest "no hover"
            ignore inf
        }
    ]

[<Tests>]
let typeTestTests =
    testList "type tests against builtins and interfaces" [
        test "qualified class tests and casts retain module identity" {
            let out =
                run [ "module Browser"
                      ""
                      "type Event(value : int) ="
                      "    member x.Value = value"
                      "and KeyboardEvent(value : int) ="
                      "    inherit Event(value)"
                      ""
                      "module Port"
                      ""
                      "type Event(value : int) ="
                      "    member x.Value = value"
                      "type KeyboardEvent(value : int) ="
                      "    inherit Event(value)"
                      ""
                      "module Test"
                      "let key = Port.KeyboardEvent(1)"
                      "let other = Browser.KeyboardEvent(2)"
                      "printfn \"%b\" ((key :> Port.Event) :? Port.KeyboardEvent)"
                      "printfn \"%b\" ((other :> Browser.Event) :? Browser.KeyboardEvent)"
                      "printfn \"%d %d\" key.Value other.Value"
                      "let portBox = key :> obj"
                      "let browserBox = other :> obj"
                      "printfn \"%d\" (portBox :?> Port.KeyboardEvent).Value"
                      "printfn \"%d\" (browserBox :?> Browser.KeyboardEvent).Value"
                      "let classify (value : obj) ="
                      "    match value with"
                      "    | :? Port.KeyboardEvent as e -> e.Value + 10"
                      "    | :? Browser.KeyboardEvent as e -> e.Value + 20"
                      "    | _ -> -1"
                      "printfn \"%d %d\" (classify portBox) (classify browserBox)"
                      "printfn \"%b %b\" (portBox :? Browser.KeyboardEvent) (browserBox :? Port.KeyboardEvent)" ]
            Expect.equal out "true\ntrue\n1 2\n1\n2\n11 22\nfalse false\n" "resolved target for tests, casts and patterns"
        }
        test "builtin collections answer :? by representation" {
            let out =
                run [ "let show (o : obj) ="
                      "    if o :? list<int> then \"list\""
                      "    elif o :? array<int> then \"array\""
                      "    elif o :? string then \"string\""
                      "    else \"other\""
                      "let a = print (show ([ 1; 2 ] :> obj))"
                      "let b = print (show ([| 1 |] :> obj))"
                      "let c = print (show (\"s\" :> obj))"
                      "let d = print (show (42 :> obj))"
                      "let e = print (show (([] : int list) :> obj))" ]
            // nil is a null reference, so the empty list still answers list
            Expect.equal out "list\narray\nstring\nother\nlist\n" "representation tests"
        }
        test "a class test on a non-object answers false, not a trap" {
            let out =
                run [ "type Box(v : int) ="
                      "    member x.V = v"
                      "let test (o : obj) = if o :? Box then 1 else 0"
                      "let a = print (test (Box 1 :> obj))"
                      "let b = print (test (5 :> obj))"
                      "let c = print (test (\"s\" :> obj))" ]
            Expect.equal out "1\n0\n0\n" "a question, not a crash"
        }
        test "an interface test checks the implementors" {
            let out =
                run [ "type IShape ="
                      "    abstract member Area : float"
                      "type Circle(r : float) ="
                      "    interface IShape with"
                      "        member x.Area = 3.0 * r * r"
                      "type Other() ="
                      "    member x.Nope = 1"
                      "let test (o : obj) = if o :? IShape then 1 else 0"
                      "let a = print (test (Circle 1.0 :> obj))"
                      "let b = print (test (Other() :> obj))"
                      "let c = print (test (7 :> obj))" ]
            Expect.equal out "1\n0\n0\n" "classes implementing it, and nothing else"
        }
        test "pattern-position tests match the expression form" {
            let out =
                run [ "let classify (o : obj) ="
                      "    match o with"
                      "    | :? list<int> -> \"list\""
                      "    | :? string as s -> s"
                      "    | :? array<int> -> \"array\""
                      "    | _ -> \"other\""
                      "let a = print (classify ([ 1 ] :> obj))"
                      "let b = print (classify (\"hi\" :> obj))"
                      "let c = print (classify ([| 2 |] :> obj))"
                      "let d = print (classify (9 :> obj))" ]
            Expect.equal out "list\nhi\narray\nother\n" "same answers in a match"
        }
        test "a parenthesized destructure binds ALL its names" {
            // `let (k, v) = e` parses as one FLAT ParenPat — no TuplePat,
            // just a comma — and every phase treated it as a simple binding
            // named k: v was never bound, and the mistyping silently
            // corrupted enclosing type variables
            let out =
                run [ "let f () ="
                      "    let (k, v) = (1, \"a\")"
                      "    v + string k"
                      "let a = print (f ())" ]
            Expect.equal out "a1\n" "both names, correctly typed"
        }
        test "destructuring an indexed tuple element" {
            // the index site records the ELEMENT type; tuples are uniform refs
            let out =
                run [ "let f (elements : (int * string)[]) ="
                      "    let (k, v) = elements.[0]"
                      "    v"
                      "let a = print (f [| (1, \"won\") |])" ]
            Expect.equal out "won\n" "$ref element indexing"
        }
    ]

[<Tests>]
let interopSurfaceTests =
    testList "read contracts and chained calls" [
        test "high-precedence application: C(1).Get() chains" {
            let out =
                run [ "type C(v : int) ="
                      "    member x.Get() = v + 1"
                      "    member x.Plus(k : int) = v + k"
                      "let a = print (C(1).Get())"
                      "let b = print (C(1).Plus 5)"
                      "let c = print (C(9).Get() + C(1).Get())" ]
            Expect.equal out "2\n6\n12\n" "the dot chains onto the call"
        }
        test "a static member is usable above its declaration" {
            let out =
                run [ "type HS(v : int) ="
                      "    member x.UseIt(o : seq<int>) = (HS.Build o).V"
                      "    member x.V = v"
                      "    static member Build(o : seq<int>) ="
                      "        let mutable n = 0"
                      "        for e in o do n <- n + e"
                      "        HS(n)"
                      "let h = HS(0)"
                      "let a = print (h.UseIt [ 1; 2; 3 ])" ]
            Expect.equal out "6\n" "forward references park until the class is complete"
        }
        test "ISet is a read contract the type test can find" {
            let out =
                run [ "type Tiny(v : int) ="
                      "    member x.Has(k : int) = k = v"
                      "    interface ISet<int> with"
                      "        member x.Count = 1"
                      "        member x.Contains(item) = x.Has item"
                      "        member x.Overlaps(o : seq<int>) = false"
                      "        member x.SetEquals(o : seq<int>) = false"
                      "        member x.IsSubsetOf(o : seq<int>) = false"
                      "        member x.IsProperSubsetOf(o : seq<int>) = false"
                      "        member x.IsSupersetOf(o : seq<int>) = false"
                      "        member x.IsProperSupersetOf(o : seq<int>) = false"
                      "let probe (o : obj) ="
                      "    match o with"
                      "    | :? ISet<int> as s -> if s.Contains 7 then 1 else 0"
                      "    | _ -> -1"
                      "let a = print (probe (Tiny 7 :> obj))"
                      "let b = print (probe (Tiny 8 :> obj))"
                      "let c = print (probe (5 :> obj))" ]
            Expect.equal out "1\n0\n-1\n" "dispatches Contains through the interface"
        }
    ]

[<Tests>]
let genericArrayTests =
    testList "generic arrays and the value restriction" [
        test "a generic module function can build and fill arrays at any element type" {
            // `let a = Array.zeroCreate n` is an APPLICATION: the value
            // restriction keeps it monomorphic, tied to the enclosing 'a, so
            // the stamper knows every array op's element type per copy
            let out =
                run [ "module A ="
                      "    let ofList (xs : 'a list) : 'a[] ="
                      "        let mutable n = 0"
                      "        for _ in xs do n <- n + 1"
                      "        let a = Array.zeroCreate n"
                      "        let mutable i = 0"
                      "        for x in xs do"
                      "            a.[i] <- x"
                      "            i <- i + 1"
                      "        a"
                      "let a = A.ofList [ 1; 2; 3 ]"
                      "let p = print a.[2]"
                      "let b = A.ofList [ \"x\"; \"y\" ]"
                      "let q = print b.[1]"
                      "let c = A.ofList [ 1.5; 2.5 ]"
                      "let r = print c.[0]" ]
            Expect.equal out "3\ny\n1.5\n" "int, string and float element stamps all run"
        }
        test "string arrays and string char access do not collide" {
            // `b.[i]` on string[] reads an ELEMENT; `s.[i]` on string reads
            // a CHAR — the marker for the receiver-is-string case is a
            // sentinel precisely so these two stay apart
            let out =
                run [ "let b = [| \"hello\"; \"world\" |]"
                      "let s = b.[1]"
                      "let p = print s"
                      "let q = print s.[0]"
                      "let r = print b.Length"
                      "let t = print s.Length" ]
            Expect.equal out "world\nw\n2\n5\n" "element read, char read, both lengths"
        }
        test "local non-values stay monomorphic, local values still generalize" {
            let out =
                run [ "let go () ="
                      "    let empty = []"          // a VALUE: generalizes
                      "    let one = 1 :: empty"
                      "    let s = \"a\" :: empty"  // same empty, other type
                      "    print (Seq.length one + Seq.length s)"
                      "let a = go ()" ]
            Expect.equal out "2\n" "the [] literal is still polymorphic locally"
        }
    ]

[<Tests>]
let stdlibModuleTests =
    testList "stdlib: List, Array and Seq as real modules" [
        test "List: sort, fold with an operator section, sum, contains" {
            let out =
                run [ "let a = print (List.head (List.sort [ 3; 1; 2 ]))"
                      "let b = print (List.fold (+) 0 [ 1; 2; 3 ])"
                      "let c = print (List.sum [ 1.5; 2.5 ])"
                      "let d = print (if List.contains \"x\" [ \"y\"; \"x\" ] then 1 else 0)"
                      "let e = print (List.last (List.sortBy (fun x -> -x) [ 3; 1; 2 ]))"
                      "let f = print (List.item 2 (List.append [ 1 ] [ 2; 3 ]))" ]
            Expect.equal out "1\n6\n4\n1\n1\n3\n" "list surface"
        }
        test "Array: sort, map, unzip round-trips at multiple element types" {
            let out =
                run [ "let a = print ((Array.sort [| 3; 1; 2 |]).[0])"
                      "let b = print (Array.sum (Array.map (fun x -> x * x) [| 1; 2; 3 |]))"
                      "let c = print ((Array.rev [| \"x\"; \"y\" |]).[0])"
                      "let d = print ((Array.sortBy (fun s -> String.length s) [| \"ccc\"; \"a\"; \"bb\" |]).[0])"
                      "let e ="
                      "    let x, y = Array.unzip (Array.zip [| 1; 2 |] [| \"a\"; \"b\" |])"
                      "    print (x.[1] + String.length y.[1])" ]
            Expect.equal out "1\n14\ny\na\n3\n" "array surface"
        }
        test "Seq: lazy combinators compose and materialize" {
            let out =
                run [ "let a = print (Seq.length (Seq.append [ 1; 2 ] [| 3 |]))"
                      "let b = print (Seq.head (Seq.skip 2 [ 1; 2; 3; 4 ]))"
                      "let c = print (Seq.length (Seq.collect (fun x -> Seq.replicate x x) [ 1; 2; 3 ]))"
                      "let d = print (Seq.head (Seq.sort [ \"b\"; \"a\" ]))"
                      "let e = print (Seq.reduce (+) (Seq.mapi (fun i x -> i * x) [ 1; 2; 3 ]))"
                      "let f = print ((Seq.toArray (Seq.singleton 5)).[0])"
                      "let g = print (Seq.last (Seq.rev [ 3; 1; 2 ]))" ]
            Expect.equal out "3\n3\n6\na\n8\n5\n3\n" "seq surface"
        }
        test "an operator section is the operator as a function" {
            let out =
                run [ "let f = (+)"
                      "let a = print (f 1 2)"
                      "let b = print ((*) 3 4)"
                      "let c = print (List.fold (+) 0.5 [ 1.0; 2.0 ])"
                      "let d = print (if (<) 1 2 then 1 else 0)" ]
            Expect.equal out "3\n12\n3.5\n1\n" "sections at int, float and comparison"
        }
        test "assignment constrains the target: an option cell learns its payload" {
            let out =
                run [ "let f (xs : seq<int>) (b : bool) ="
                      "    let mutable inner = None"
                      "    if b then inner <- Some (xs.GetEnumerator())"
                      "    match inner with"
                      "    | Some en ->"
                      "        en.MoveNext() |> ignore"
                      "        en.Current"
                      "    | None -> -1"
                      "let a = print (f [ 7; 8 ] true)"
                      "let b = print (f [ 7; 8 ] false)" ]
            Expect.equal out "7\n-1\n" "the enumerator dispatches through the learned interface"
        }
        test "a property setter does not corrupt the constructor's generality" {
            // the class-level value variable and the setter parameter unify;
            // the representative must stay the one the ctor scheme quantifies,
            // or every ctor use shares one raw variable and the first
            // concrete use grounds them ALL (map became int-only)
            let out =
                run [ "[<AllowNullLiteral>]"
                      "type Linked<'K, 'V>(key : 'K, value : 'V, next : Linked<'K, 'V>) ="
                      "    let mutable value = value"
                      "    member x.Key = key"
                      "    member x.Next = next"
                      "    member x.Value"
                      "        with get() = value"
                      "        and set v = value <- v"
                      "let rec map (mapping : ('K -> 'V -> 'T)) (node : Linked<'K, 'V>) ="
                      "    if isNull node then null"
                      "    else Linked(node.Key, (mapping (node.Key) (node.Value)), map mapping node.Next)"
                      "let one = Linked(1, 2, Linked(3, 4, null))"
                      "let r = map (fun k v -> string (k + v)) one"
                      "let p = print r.Value"
                      "let q = print r.Next.Value" ]
            Expect.equal out "3\n7\n" "map stays generic in its result type"
        }
    ]

[<Tests>]
let halfEqualityTests =
    testList "float16 equality is IEEE, not the bit pattern" [
        test "negative zero equals zero; NaN equals nothing" {
            let out =
                run [ "let nz = -0.0h"
                      "let z = 0.0h"
                      "let a = print (if nz = z then 1 else 0)"
                      "let nan = 0.0h / 0.0h"
                      "let b = print (if nan = nan then 1 else 0)"
                      "let c = print (if nan <> nan then 1 else 0)"
                      "let d = print (if 1.5h = 1.5h then 1 else 0)"
                      "let e = print (if 1.5h <> 2.5h then 1 else 0)" ]
            Expect.equal out "1\n0\n1\n1\n1\n" "IEEE semantics at half width"
        }
    ]

[<Tests>]
let preludeFamilyTests =
    testList "prelude: the families are complete and consistent" [
        test "the two-collection family agrees across List, Array and Seq" {
            let out =
                run [ "let a = print (if List.forall2 (fun x y -> x < y) [ 1; 2 ] [ 3; 4 ] then 1 else 0)"
                      "let b = print (if Array.exists2 (fun x y -> x = y) [| 1; 2 |] [| 9; 2 |] then 1 else 0)"
                      "let c = print (List.fold2 (fun s x y -> s + x * y) 0 [ 1; 2 ] [ 3; 4 ])"
                      "let d = print (Seq.fold2 (fun s x y -> s + x + y) 0 [ 1; 2 ] [ 10; 20 ])"
                      "let mutable n = 0"
                      "let e = Array.iter2 (fun x y -> n <- n + x * y) [| 2; 3 |] [| 4; 5 |]"
                      "let f = print n" ]
            Expect.equal out "1\n1\n11\n33\n23\n" "two-collection family"
        }
        test "position-aware combinators: indexed, scan, pairwise" {
            let out =
                run [ "let a = print (List.length (List.indexed [ 1; 2; 3 ]))"
                      "let b = print ((Array.scan (fun s x -> s + x) 0 [| 1; 2; 3 |]).[3])"
                      "let c = print (List.length (List.pairwise [ 1; 2; 3 ]))"
                      "let d = print (Seq.length (Seq.indexed [ 5; 6 ]))" ]
            Expect.equal out "3\n6\n2\n2\n" "position-aware combinators"
        }
        test "unfold, windowed, chunkBySize, except, sortDescending" {
            let out =
                run [ "let a = print (List.length (List.unfold (fun s -> if s > 3 then None else Some (s, s + 1)) 1))"
                      "let b = print (List.length (List.windowed 2 [ 1; 2; 3 ]))"
                      "let c = print ((Array.chunkBySize 2 [| 1; 2; 3 |]).Length)"
                      "let d = print (List.length (List.except [ 2 ] [ 1; 2; 3 ]))"
                      "let e = print (List.head (List.sortDescending [ 1; 5; 3 ]))"
                      "let f = print (List.head (List.sortByDescending (fun x -> -x) [ 1; 5; 3 ]))" ]
            Expect.equal out "3\n2\n2\n2\n5\n1\n" "shape-changing combinators"
        }
        test "copy-and-update keeps every field the literal omits" {
            let out =
                run [ "type V = { Path : string; Offset : int; Name : string }"
                      "let bump (v : V) = { v with Offset = v.Offset + 1 }"
                      "let a = { Path = \"p\"; Offset = 5; Name = \"n\" }"
                      "let b = bump a"
                      "let p = print b.Offset"
                      "let q = print b.Name"
                      "let r = print b.Path"
                      "let s = print a.Offset" ]
            Expect.equal out "6\nn\np\n5\n" "only the named field changes, and the source is untouched"
        }
        test "arrays of arrays: build, index, and length at both levels" {
            let out =
                run [ "let a = [| [| 1 |]; [| 2; 3 |] |]"
                      "let p = print a.Length"
                      "let q = print a.[1].Length"
                      "let r = print a.[1].[0]"
                      "let b = Array.init 2 (fun i -> Array.create (i + 1) i)"
                      "let s = print b.[1].Length"
                      "let t = print (Array.length (Array.map (fun (row : int[]) -> row.Length) b))" ]
            Expect.equal out "2\n2\n2\n2\n2\n" "nested arrays are reference elements"
        }
    ]

[<Tests>]
let indexerTests =
    testList "the Item indexer" [
        test "a type declaring Item is indexed with .[ ], read and write" {
            let out =
                run [ "type Box(cap : int) ="
                      "    let mutable items : int[] = Array.zeroCreate cap"
                      "    member x.Item"
                      "        with get (i : int) = items.[i]"
                      "        and set (i : int) (v : int) = items.[i] <- v"
                      "let b = Box(8)"
                      "let a ="
                      "    b.[2] <- 41"
                      "    print b.[2]"
                      "let c = print b.[0]" ]
            Expect.equal out "41\n0\n" "get and set go through the members"
        }
        test "the indexer of a GENERIC class is stamped per element type" {
            // the setter is a separate function, named by the `set` keyword;
            // it has to carry the same specialization demand the getter does,
            // or the call names a template the stamper removed
            let out =
                run [ "type Box<'a>(cap : int) ="
                      "    let mutable items : 'a[] = Array.zeroCreate cap"
                      "    member x.Item"
                      "        with get (i : int) = items.[i]"
                      "        and set (i : int) (v : 'a) = items.[i] <- v"
                      "let bi = Box<int>(4)"
                      "let bs = Box<string>(4)"
                      "let a ="
                      "    bi.[1] <- 7"
                      "    bs.[1] <- \"x\""
                      "    print bi.[1]"
                      "let c = print bs.[1]" ]
            Expect.equal out "7\nx\n" "int and string instantiations coexist"
        }
        test "indexing a type without an Item member is an ERROR, not a trap" {
            // it used to compile to an unnamed array read and fail the cast
            // at run time, with no diagnostic anywhere
            let ds =
                diagnostics [ "type Box(n : int) ="
                              "    member x.N = n"
                              "let b = Box(3)"
                              "let a = print b.[0]" ]
            Expect.isNonEmpty ds "the index is rejected"
            Expect.isTrue
                (ds |> List.exists (fun d -> d.Contains "cannot be indexed"))
                "and says why"
        }
        test "a member of another file's generic class is stamped too" {
            // the prelude's own ResizeArray is reached this way: the demand
            // used to be recorded for same-file members only
            let out =
                run [ "let xs = ResizeArray<int>()"
                      "let a ="
                      "    xs.Add 3"
                      "    xs.Add 4"
                      "    xs.[0] <- 9"
                      "    print xs.Count"
                      "let b = print xs.[0]"
                      "let c ="
                      "    let mutable s = 0"
                      "    for v in xs do"
                      "        s <- s + v"
                      "    print s" ]
            Expect.equal out "2\n9\n13\n" "ResizeArray<int> holds a packed array"
        }
    ]

[<Tests>]
let mutableHashSetTests =
    testList "MutableHashSet" [
        // the oracle cannot arbitrate this one: the type is called HashSet
        // in .NET, and that name is taken here (see DIVERGENCES.md), so the
        // expected output is written out
        test "Add answers whether the element was new, and Remove whether it was there" {
            let out =
                run [ "let s = MutableHashSet<string>()"
                      "let a = print (if s.Add \"x\" then 1 else 0)"
                      "let b = print (if s.Add \"x\" then 1 else 0)"
                      "let c = print s.Count"
                      "let d ="
                      "    s.UnionWith [ \"y\"; \"z\"; \"x\" ]"
                      "    print s.Count"
                      "let e = print (if s.Contains \"y\" then 1 else 0)"
                      "let f = print (if s.Remove \"y\" then 1 else 0)"
                      "let g = print (if s.Remove \"y\" then 1 else 0)"
                      "let h = print s.Count" ]
            Expect.equal out "1\n0\n1\n3\n1\n1\n0\n2\n" ".NET's answers exactly"
        }
        test "int elements go in a packed array, and the table rehashes" {
            let out =
                run [ "let seen = MutableHashSet<int>()"
                      "let a ="
                      "    for i in 1 .. 200 do"
                      "        seen.Add (i % 37) |> ignore"
                      "    print seen.Count"
                      "let b = print (Array.sum (seen.ToArray ()))"
                      "let c ="
                      "    let mutable n = 0"
                      "    for v in seen do"
                      "        n <- n + 1"
                      "    print n" ]
            Expect.equal out "37\n666\n37\n" "37 residues, summing to 0+1+...+36"
        }
        test "elements stay insertion-ordered across a removal" {
            let out =
                run [ "let s = MutableHashSet<int>()"
                      "let a ="
                      "    s.Add 5 |> ignore"
                      "    s.Add 3 |> ignore"
                      "    s.Add 9 |> ignore"
                      "    s.Remove 3 |> ignore"
                      "    s.Add 1 |> ignore"
                      "    for v in s do print v" ]
            Expect.equal out "5\n9\n1\n" "the survivors shift down"
        }
        test "ExceptWith, IsSubsetOf and Overlaps" {
            let out =
                run [ "let s = MutableHashSet<int>()"
                      "let a ="
                      "    s.UnionWith [ 1; 2; 3; 4 ]"
                      "    s.ExceptWith [ 2; 4; 99 ]"
                      "    print s.Count"
                      "let b = print (if s.IsSubsetOf [ 1; 2; 3 ] then 1 else 0)"
                      "let c = print (if s.IsSubsetOf [ 1 ] then 1 else 0)"
                      "let d = print (if s.Overlaps [ 3; 7 ] then 1 else 0)"
                      "let e = print (if s.Overlaps [ 7; 8 ] then 1 else 0)" ]
            Expect.equal out "2\n1\n0\n1\n0\n" "the set-relation surface"
        }
    ]

[<Tests>]
let perInstantiationVtableTests =
    testList "per-instantiation vtables" [
        test "an interface method reads a PACKED field through the vtable" {
            // the member keeps the canonical all-anyref signature, so it used
            // to read `items` at the uniform representation and fail the cast
            // — but only at packed element types, and with no diagnostic
            let out =
                run [ "type Arr<'a>(items : 'a[]) ="
                      "    member x.First = items.[0]"
                      "    interface IEnumerator<'a> with"
                      "        member _.MoveNext () = false"
                      "        member _.Current = items.[0]"
                      "        member _.Dispose () = ()"
                      "let a = Arr<int>([| 5; 6 |])"
                      "let d = print a.First"
                      "let e = a :> IEnumerator<int>"
                      "let f = print e.Current" ]
            Expect.equal out "5\n5\n" "direct and vtable agree"
        }
        test "two instantiations get two vtables" {
            let out =
                run [ "type Cell<'a>(v : 'a[]) ="
                      "    interface IEnumerator<'a> with"
                      "        member _.MoveNext () = false"
                      "        member _.Current = v.[0]"
                      "        member _.Dispose () = ()"
                      "let i = (Cell<int>([| 7 |]) :> IEnumerator<int>)"
                      "let s = (Cell<string>([| \"q\" |]) :> IEnumerator<string>)"
                      "let a = print i.Current"
                      "let b = print s.Current" ]
            Expect.equal out "7\nq\n" "int and string dispatch to their own stamps"
        }
        test "the instantiation is still the class for a type test" {
            let out =
                run [ "type Holder<'a>(v : 'a[]) ="
                      "    member x.Head = v.[0]"
                      "    interface IEnumerator<'a> with"
                      "        member _.MoveNext () = false"
                      "        member _.Current = v.[0]"
                      "        member _.Dispose () = ()"
                      "let h = Holder<int>([| 3 |])"
                      "let o : obj = box h"
                      "let a = print (match o with :? Holder<int> as k -> k.Head | _ -> 0 - 1)" ]
            Expect.equal out "3\n" "the subclass answers to its base"
        }
        test "the prelude collections are seqs" {
            let out =
                run [ "let ra = ResizeArray<int>()"
                      "let a ="
                      "    ra.Add 3"
                      "    ra.Add 4"
                      "    print (Seq.sum (ra :> seq<int>))"
                      "let b = print (List.length (List.ofSeq (ra :> seq<int>)))"
                      "let hs = MutableHashSet<int>()"
                      "let c ="
                      "    hs.UnionWith [ 5; 6 ]"
                      "    print (Seq.sum (hs :> seq<int>))" ]
            Expect.equal out "7\n2\n11\n" "packed elements, and still a seq"
        }
    ]

[<Tests>]
let typeExtensionTests =
    testList "intrinsic type extensions" [
        test "members added to a type declared earlier" {
            let out =
                run [ "type Pair(a : int, b : int) ="
                      "    member x.A = a"
                      "    member x.B = b"
                      "type Pair with"
                      "    member x.Sum = x.A + x.B"
                      "    static member Make (n : int) = Pair(n, n)"
                      "let p = Pair(3, 4)"
                      "let a = print p.Sum"
                      "let b = print (Pair.Make 5).Sum" ]
            Expect.equal out "7\n10\n" "instance and static, and the ctor still resolves"
        }
        test "an extension does not shadow the type it extends" {
            // it used to define the NAME again, which hid the real
            // declaration and with it the constructor
            let out =
                run [ "type Box(n : int) ="
                      "    member x.N = n"
                      "type Box with"
                      "    member x.Twice = x.N * 2"
                      "let b = Box 21"
                      "let a = print b.N"
                      "let c = print b.Twice" ]
            Expect.equal out "21\n42\n" "Box(21) still calls the constructor"
        }
        test "a GENERIC type gains members per instantiation" {
            let out =
                run [ "type Op<'T>(value : 'T, cnt : int) ="
                      "    member x.Value = value"
                      "    member x.Count = cnt"
                      "type Op<'T> with"
                      "    static member Add (v : 'T) = Op<'T>(v, 1)"
                      "    member x.Inverse = Op<'T>(x.Value, 0 - x.Count)"
                      "let o = Op<int>.Add 5"
                      "let a = print o.Value"
                      "let b = print o.Count"
                      "let c = print o.Inverse.Count" ]
            Expect.equal out "5\n1\n-1\n" "static and instance, at int"
        }
        test "a DOTTED name extends the type its last segment names" {
            // `type System.Threading.Interlocked with ...` — the spine is
            // namespaces, the last segment is the type
            let out =
                run [ "type Counter(n : int) ="
                      "    member x.N = n"
                      "type Some.Deep.Counter with"
                      "    member x.Twice = x.N * 2"
                      "let c = Counter 21"
                      "let a = print c.N"
                      "let b = print c.Twice" ]
            Expect.equal out "21\n42\n" "the namespace spine is not the name"
        }
        test "a type-level constraint is ENFORCED at construction" {
            let ds =
                diagnostics [ "type Opaque(n : int) ="
                              "    member x.N = n"
                              "type Box<'a>(x : 'a) when Ordered<'a> ="
                              "    member p.X = x"
                              "let bad = Box<Opaque>(Opaque 1)" ]
            Expect.isTrue
                (ds |> List.exists (fun d -> d.Contains "Ordered<Opaque>"))
                "the constraint travels on the constructor"
        }
        test "F#'s own constraint spellings are the same classes" {
            // `'a : comparison` IS `Ordered<'a>`, and `'a : unmanaged` is the
            // blittable property the layout machinery already computes
            let cmp =
                diagnostics [ "type Opaque(n : int) ="
                              "    member x.N = n"
                              "type Sorted<'a when 'a : comparison>(x : 'a) ="
                              "    member p.X = x"
                              "let bad = Sorted<Opaque>(Opaque 1)" ]
            Expect.isTrue
                (cmp |> List.exists (fun d -> d.Contains "Ordered<Opaque>"))
                "comparison is Ordered"
            let unm =
                diagnostics [ "type Opaque(n : int) ="
                              "    member x.N = n"
                              "type Blit<'a when 'a : unmanaged>(x : 'a) ="
                              "    member p.X = x"
                              "let bad = Blit<Opaque>(Opaque 1)" ]
            Expect.isTrue
                (unm |> List.exists (fun d -> d.Contains "Unmanaged<Opaque>"))
                "unmanaged is Unmanaged"
        }
        test "a satisfied constraint compiles and runs" {
            let out =
                run [ "type Sorted<'a when 'a : comparison>(x : 'a) ="
                      "    member p.X = x"
                      "    member p.Bigger (o : 'a) = if compare x o > 0 then x else o"
                      "type Blit<'a when 'a : unmanaged>(x : 'a) ="
                      "    member p.X = x"
                      "let s = Sorted<int>(3)"
                      "let b = Blit<int>(5)"
                      "let a = print s.X"
                      "let c = print (s.Bigger 7)"
                      "let d = print b.X" ]
            Expect.equal out "3\n7\n5\n" "int satisfies both"
        }
        test "a type declaration carries class constraints" {
            let out =
                run [ "type Box<'a>(x : 'a) when Ordered<'a> ="
                      "    member p.X = x"
                      "    member p.Bigger (other : 'a) ="
                      "        if compare x other > 0 then x else other"
                      "let b = Box<int>(3)"
                      "let a = print b.X"
                      "let c = print (b.Bigger 7)" ]
            Expect.equal out "3\n7\n" "the constraint is available to the members"
        }
        test "an INTERFACE gains members, dispatched statically" {
            // the shape FSharp.Data.Adaptive uses most: an interface with a
            // fluent API hung off it. An extension is not a vtable slot —
            // it is a function of the receiver, resolved by its type
            let out =
                run [ "type IShape ="
                      "    abstract member Area : unit -> int"
                      "type IShape with"
                      "    member x.Doubled = x.Area () * 2"
                      "    member x.Describe (label : string) = label + \":\" + string (x.Area ())"
                      "type Sq(s : int) ="
                      "    interface IShape with"
                      "        member x.Area () = s * s"
                      "let sh = Sq 3 :> IShape"
                      "let a = print sh.Doubled"
                      "let b = print (sh.Describe \"sq\")" ]
            Expect.equal out "18\nsq:9\n" "through an interface value"
        }
    ]

[<Tests>]
let activePatternTests =
    testList "multi-case active patterns" [
        test "the pattern's cases construct in its body and match at its uses" {
            let out =
                run [ "type Op(v : int, c : int) ="
                      "    member x.V = v"
                      "    member x.C = c"
                      "let (|Add|Rem|) (d : Op) ="
                      "    if d.C > 0 then Add(d.C, d.V)"
                      "    else Rem(0 - d.C, d.V)"
                      "let describe (d : Op) ="
                      "    match d with"
                      "    | Add(n, v) -> \"add \" + string n + \" \" + string v"
                      "    | Rem(n, v) -> \"rem \" + string n + \" \" + string v"
                      "let a = print (describe (Op(7, 1)))"
                      "let b = print (describe (Op(9, 0 - 2)))" ]
            Expect.equal out "add 1 7\nrem 2 9\n" "the scrutinee goes through the function"
        }
        test "literal payloads and a wildcard clause" {
            // the shape FSharp.Data.Adaptive matches on: `| Add(1, v) ->`
            let out =
                run [ "type Op(v : int, c : int) ="
                      "    member x.V = v"
                      "    member x.C = c"
                      "let (|Add|Rem|) (d : Op) ="
                      "    if d.C > 0 then Add(d.C, d.V)"
                      "    else Rem(0 - d.C, d.V)"
                      "let classify (d : Op) ="
                      "    match d with"
                      "    | Add(1, v) -> \"one add \" + string v"
                      "    | Add(n, v) -> \"many add \" + string n"
                      "    | Rem(1, v) -> \"one rem \" + string v"
                      "    | _ -> \"other\""
                      "let a = print (classify (Op(7, 1)))"
                      "let b = print (classify (Op(7, 3)))"
                      "let c = print (classify (Op(5, 0 - 1)))"
                      "let d = print (classify (Op(5, 0 - 4)))" ]
            Expect.equal out "one add 7\nmany add 3\none rem 5\nother\n" "all four clauses"
        }
        test "a union case that merely SHARES a name is not rewritten" {
            // the rewrite fires only when every clause head belongs to one
            // active pattern, so an ordinary union keeps its meaning
            let out =
                run [ "type Thing ="
                      "    | Add of int"
                      "    | Other"
                      "let name (t : Thing) ="
                      "    match t with"
                      "    | Add n -> \"union \" + string n"
                      "    | Other -> \"other\""
                      "let a = print (name (Add 3))"
                      "let b = print (name Other)" ]
            Expect.equal out "union 3\nother\n" "no active pattern in sight"
        }
    ]

[<Tests>]
let verboseClassTests =
    testList "the verbose class syntax" [
        test "type X = class ... end, with val fields" {
            let out =
                run [ "type Node ="
                      "    class"
                      "        val mutable public Value : int"
                      "        new(v : int) = { Value = v }"
                      "        member x.Doubled = x.Value * 2"
                      "    end"
                      "let n = Node(21)"
                      "let a = print n.Value"
                      "let b = print n.Doubled" ]
            Expect.equal out "21\n42\n" "the delimiters are delimiters"
        }
    ]

[<Tests>]
let byrefTests =
    testList "byref parameters" [
        test "a byref out-parameter is written through" {
            let out =
                run [ "type Store(n : int) ="
                      "    let mutable v = n"
                      "    member x.TryGet (key : int, value : byref<int>) : bool ="
                      "        if key = 0 then"
                      "            value <- v"
                      "            true"
                      "        else false"
                      "let s = Store 42"
                      "let mutable cell = 0"
                      "let a = print (if s.TryGet (0, &cell) then 1 else 0)"
                      "let b = print cell"
                      "let c = print (if s.TryGet (1, &cell) then 1 else 0)" ]
            Expect.equal out "1\n42\n0\n" "the write lands in the cell"
        }
        test "&x forwards a byref parameter to another byref parameter" {
            let out =
                run [ "type Store(n : int) ="
                      "    let mutable v = n"
                      "    member x.TryGet (key : int, value : byref<int>) : bool ="
                      "        if key = 0 then"
                      "            value <- v"
                      "            true"
                      "        else false"
                      "    member x.Forward (key : int, value : byref<int>) : bool ="
                      "        x.TryGet (key, &value)"
                      "let s = Store 42"
                      "let mutable cell = 0"
                      "let a = print (if s.Forward (0, &cell) then 1 else 0)"
                      "let b = print cell" ]
            Expect.equal out "1\n42\n" "the same cell is handed on"
        }
        test "&x on a mutable LOCAL copies in and out around the call" {
            let out =
                run [ "type Store(n : int) ="
                      "    let mutable v = n"
                      "    member x.TryGet (key : int, value : byref<int>) : bool ="
                      "        if key = 0 then"
                      "            value <- v"
                      "            true"
                      "        else false"
                      "let s = Store 42"
                      "let go ="
                      "    let mutable got = 0"
                      "    let ok = s.TryGet (0, &got)"
                      "    print (if ok then 1 else 0)"
                      "    print got"
                      "    let mutable other = 7"
                      "    let no = s.TryGet (1, &other)"
                      "    print (if no then 1 else 0)"
                      "    print other" ]
            Expect.equal out "1\n42\n0\n7\n" "written back on a hit, unchanged on a miss"
        }
        test "&x on a mutable FIELD, as a curried argument" {
            // `Interlocked.Increment(&currentId)` is this shape
            let out =
                run [ "let bump (cell : byref<int>) : int ="
                      // reading a byref IS reading what it holds, as in F#
                      "    cell <- cell + 1"
                      "    cell"
                      "type Counter() ="
                      "    let mutable current = 0"
                      "    member x.Next () = bump &current"
                      "    member x.Value = current"
                      "let c = Counter()"
                      "let a = print (c.Next ())"
                      "let b = print (c.Next ())"
                      "let d = print c.Value" ]
            Expect.equal out "1\n2\n2\n" "the field carries the write back"
        }
        test "an inline type-parameter constraint is not a type parameter" {
            // `type MapExt<'Key, 'Value when 'Key : comparison>` — every
            // identifier in the constraint used to count as another
            // parameter, so the type had four and its own constructor did
            // not match its annotations
            let out =
                run [ "type Box<'a, 'b when 'a : comparison>(x : 'a, y : 'b) ="
                      "    member p.X = x"
                      "    member p.Y = y"
                      "let b = Box<int, string>(3, \"a\")"
                      "let a = print b.X"
                      "let c = print b.Y" ]
            Expect.equal out "3\na\n" "two parameters, not four"
        }
    ]

[<Tests>]
let qualifiedCtorTests =
    testList "qualified construction" [
        test "a QUALIFIED constructor call picks the same overload as a bare one" {
            // `Impl.Node(k, v)` never reached overload selection: the search
            // took the FIRST identifier of the head, which for a dotted name
            // is the module. It took the primary constructor whatever its
            // arity, and the mismatch surfaced far from the call.
            let out =
                run [ "module Impl ="
                      "    type Node<'K, 'V>(key : 'K, value : 'V, height : byte) ="
                      "        member x.Key = key"
                      "        member x.Height = height"
                      "        new(k, v) = Node<'K, 'V>(k, v, 1uy)"
                      "let a = Impl.Node<int, string>(1, \"x\", 3uy)"
                      "let b = Impl.Node<int, string>(2, \"y\")"
                      "let p = print (int a.Height)"
                      "let q = print (int b.Height)" ]
            Expect.equal out "3\n1\n" "the qualified call takes the two-argument one"
        }
        test "a static member resolves through a QUALIFIED type" {
            // `Inner.Box.Make` is module, type, member — and the type is the
            // LAST segment of the head. Infer and Lower have to agree on
            // that, or inference binds the static member and emission builds
            // a closure over it instead of calling it.
            let out =
                run [ "module Inner ="
                      "    type Box<'a>(v : 'a) ="
                      "        member x.V = v"
                      "        static member Make (n : int) = Box<int>(n)"
                      "let ok = Inner.Box<int>(7)"
                      "let made = Inner.Box.Make 3"
                      "let a = print ok.V"
                      "let b = print made.V" ]
            Expect.equal out "7\n3\n" "constructor and static member both qualify"
        }
        test "a QUALIFIED base class" {
            // `inherit Inner.Base(s)`. The spine has to stay in the tree —
            // the resolver binds the qualified path through it — and the
            // name is the last segment of the NamedType, NOT the last token
            // of the inherit: `inherit HashNode<'k, 'v>(0)` ends in a type
            // ARGUMENT.
            let out =
                run [ "module Inner ="
                      "    type Base(n : int) ="
                      "        member x.N = n"
                      "type Sq(s : int) ="
                      "    inherit Inner.Base(s)"
                      "    member x.S = s"
                      "let a = Sq 4"
                      "let p = print a.N"
                      "let q = print a.S" ]
            Expect.equal out "4\n4\n" "the base is found through its path"
        }
        test "a qualified INTERFACE, and a generic base, still work" {
            let out =
                run [ "module Inner ="
                      "    type IShape ="
                      "        abstract member Area : unit -> int"
                      "    type Holder<'a>(v : 'a) ="
                      "        member x.V = v"
                      "    type Sub<'a>(v : 'a) ="
                      "        inherit Inner.Holder<'a>(v)"
                      "        member x.Twice = v"
                      "type Sq(s : int) ="
                      "    interface Inner.IShape with"
                      "        member x.Area () = s * s"
                      "let a = print ((Sq 4 :> Inner.IShape).Area ())"
                      "let b = print (Inner.Sub<int>(9)).V" ]
            Expect.equal out "16\n9\n" "generic qualified base, qualified interface"
        }
        test "a union case named through its module AND its type" {
            // `Inner.Colour.Green` — three segments, and no value carries
            // that whole path. The TYPE is the second-to-last segment, and
            // the case table is keyed by the type's own name whatever module
            // holds it. Expression and PATTERN position resolve separately.
            let out =
                run [ "module Inner ="
                      "    type Colour ="
                      "        | Red"
                      "        | Green of int"
                      "let a = Inner.Colour.Green 7"
                      "let b = Inner.Colour.Red"
                      "let c = match a with Inner.Colour.Green n -> n | _ -> 0"
                      "let d = match b with Inner.Colour.Red -> 1 | _ -> 0"
                      "let p = print c"
                      "let q = print d" ]
            Expect.equal out "7\n1\n" "built and matched through the full path"
        }
        test "everything else qualifies too" {
            let out =
                run [ "module Inner ="
                      "    type Colour ="
                      "        | Red"
                      "        | Green of int"
                      "    type Rec = { Width : int; Tag : string }"
                      "    let double (n : int) = n * 2"
                      "    let answer = 42"
                      "let a = print (Inner.double 21)"
                      "let b = print Inner.answer"
                      "let e = Inner.Green 5"
                      "let g = { Inner.Width = 4; Inner.Tag = \"t\" }"
                      "let c = print g.Width"
                      "let d ="
                      "    print (match e with"
                      "           | Inner.Green n -> n"
                      "           | Inner.Red -> 0)"
                      "let f (x : Inner.Colour) = match x with Inner.Green n -> n | _ -> 0"
                      "let h = print (f e)" ]
            Expect.equal out "42\n42\n4\n5\n5\n" "values, cases, patterns, record labels, annotations"
        }
    ]

[<Tests>]
let threadingTests =
    testList "System.Threading, single-threaded" [
        test "Interlocked returns what .NET returns" {
            // Increment the NEW value, Exchange and CompareExchange the OLD
            // one — and the compare-exchange declines when the comparand
            // does not match
            let out =
                run [ "type Counter() ="
                      "    let mutable current = 0"
                      "    member x.Next () = Interlocked.Increment (&current)"
                      "    member x.Back () = Interlocked.Decrement (&current)"
                      "    member x.Swap (v : int) = Interlocked.Exchange (&current, v)"
                      "    member x.Cas (v : int, c : int) = Interlocked.CompareExchange (&current, v, c)"
                      "    member x.Value = current"
                      "let c = Counter()"
                      "let a = print (c.Next ())"
                      "let b = print (c.Next ())"
                      "let d = print (c.Back ())"
                      "let e = print (c.Swap 10)"
                      "let f = print c.Value"
                      "let g = print (c.Cas (99, 10))"
                      "let h = print c.Value"
                      "let i = print (c.Cas (5, 0))"
                      "let j = print c.Value" ]
            Expect.equal out "1\n2\n1\n1\n10\n10\n99\n99\n99\n" "the .NET answers"
        }
        test "lock runs the body, and Monitor is entered" {
            let out =
                run [ "type Gate() ="
                      "    member x.Id = 1"
                      "let gate = Gate()"
                      "let a = print (lock gate (fun () -> 7))"
                      "let b ="
                      "    Monitor.Enter gate"
                      "    print (if Monitor.IsEntered gate then 1 else 0)"
                      "    Monitor.Exit gate" ]
            Expect.equal out "7\n1\n" "one thread enters every lock it asks for"
        }
    ]

// The resolution rules (DESIGN.md "Typeclasses: the rules"). Each test is
// the smallest program that VIOLATES one rule and expects the diagnostic —
// every one of these compiled cleanly and misbehaved at runtime before the
// rule was enforced.
[<Tests>]
let resolutionRuleTests =
    let diagnosticsMulti (files : (string * string list) list) : string list =
        let ws = Workspace()
        for path, lines in files do ws.SetFileText path (String.concat "\n" lines + "\n")
        files |> List.collect (fun (path, _) ->
            ws.Diagnostics path |> List.map (fun d -> d.Message))
    testList "classes: resolution rules" [
        test "a member name may belong to only one class" {
            // the second registration used to WIN silently: Alpha's `tag`
            // became unreachable and the use errored `no instance Beta<int>`
            // — a class the program never asked about
            let errs =
                diagnostics
                    [ "class Alpha<'a>"
                      "    static tag : 'a -> int"
                      "class Beta<'a>"
                      "    static tag : 'a -> int"
                      "instance Alpha<int>"
                      "    static tag x = 11"
                      "let a = Alpha.tag 5" ]
            Expect.exists errs (fun e -> e.Contains "already declared by class Alpha")
                "the collision is reported at Beta, naming Alpha"
        }
        test "a constraint on an applied type variable resolves at each use" {
            // `when Shows<'f<int>>`: the requirement's argument starts with
            // a type VARIABLE, so nothing can be picked at the definition —
            // it travels to each use, where 'f is known. The marker spells
            // the argument `#7$<int>`, and the stamp substitutes the head
            // (`list$<int>`) into the grammar the resolver already speaks.
            // Before that spelling existed the member was silently left
            // unbound and a CLEAN check trapped at run.
            let out =
                run [ "class Shows<'a>"
                      "    static shw : 'a -> string"
                      "instance Shows<list<int>>"
                      "    static shw xs = \"ints\""
                      "instance Shows<option<int>>"
                      "    static shw x = \"maybe\""
                      "let describe (xs : 'f<int>) : string when Shows<'f<int>> ="
                      "    Shows.shw xs"
                      "let describe2 (xs : 'f<int>) : string when Shows<'f<int>> ="
                      "    describe xs"
                      "let a = print (describe2 [ 1; 2; 3 ])"
                      "let b = print (describe2 (Some 1))" ]
            Expect.equal out "ints\nmaybe\n" "one generic body, two containers, chained"
        }
        test "a missing instance for an applied-variable constraint still errors" {
            let errs =
                diagnostics
                    [ "class Shows<'a>"
                      "    static shw : 'a -> string"
                      "instance Shows<list<int>>"
                      "    static shw xs = \"ints\""
                      "let describe (xs : 'f<int>) : string when Shows<'f<int>> ="
                      "    Shows.shw xs"
                      "let a = print (describe (Some 1))" ]
            Expect.exists errs (fun e -> e.Contains "no instance Shows<Option<int>>")
                "the use site reports the missing instance"
        }
        test "an orphan instance is rejected" {
            // legal-looking split: the class in a.fpp, a MORE SPECIFIC
            // instance in b.fpp owning neither the class nor list. Before
            // the rule, which instance a use saw depended on file order —
            // A.useA answered 100 and B.useB answered 999 in one program
            let errs =
                diagnosticsMulti
                    [ "a.fpp",
                      [ "module A"
                        "class Sized<'a>"
                        "    static size : 'a -> int"
                        "instance Sized<list<'a>>"
                        "    static size xs = 100"
                        "let useA (xs : list<int>) = Sized.size xs" ]
                      "b.fpp",
                      [ "module B"
                        "open A"
                        "instance Sized<list<int>>"
                        "    static size xs = 999"
                        "let useB (xs : list<int>) = Sized.size xs" ] ]
            Expect.exists errs (fun e -> e.Contains "orphan instance Sized")
                "the b.fpp instance owns neither Sized nor list"
        }
        test "an instance may live with its head type instead of its class" {
            // the allowed direction of the same split: b.fpp declares the
            // TYPE the head mentions, so the instance is not an orphan
            let errs =
                diagnosticsMulti
                    [ "a.fpp",
                      [ "module A"
                        "class Sized<'a>"
                        "    static size : 'a -> int"
                        "instance Sized<list<'a>>"
                        "    static size xs = 100" ]
                      "b.fpp",
                      [ "module B"
                        "open A"
                        "type Mine = { X : int }"
                        "instance Sized<Mine>"
                        "    static size m = 999"
                        "let useB (m : Mine) = Sized.size m" ] ]
            Expect.isEmpty (errs |> List.filter (fun e -> e.Contains "orphan")) "not an orphan"
        }
        test "identical heads that differ only in context name both contexts" {
            // a `when` context is discharged AFTER selection, never used to
            // select — without the contexts in the message, this printed the
            // same instance twice and read as a compiler bug
            let errs =
                diagnostics
                    [ "class Tiny<'a>"
                      "    static tiny : 'a -> int"
                      "class Big<'a>"
                      "    static big : 'a -> int"
                      "class Show2<'a>"
                      "    static s2 : 'a -> int"
                      "instance Tiny<int>"
                      "    static tiny x = 0"
                      "instance Big<string>"
                      "    static big s = 0"
                      "instance Show2<list<'a>> when Tiny<'a>"
                      "    static s2 xs = 1"
                      "instance Show2<list<'a>> when Big<'a>"
                      "    static s2 xs = 2"
                      "let a = Show2.s2 [ 1; 2 ]" ]
            Expect.exists errs (fun e ->
                e.Contains "when Tiny<'a>" && e.Contains "when Big<'a>"
                && e.Contains "does not select")
                "both contexts are printed"
        }
        test "a later file's more specific instance wins at the stamp" {
            // rule 5: useB calls A's GENERIC constrained binding at Mine,
            // whose Sized instance lives legally in b.fpp with its type.
            // The open match in useA's body must defer to the stamp — an
            // eager commit answered 1 here while the same program in one
            // file answered 999
            let ws = Workspace()
            ws.SetFileText "a.fpp" (String.concat "\n" [
                "module A"
                "class Sized<'a>"
                "    static size : 'a -> int"
                "instance Sized<'a>"
                "    static size x = 1"
                "let useA (x : 'a) : int when Sized<'a> = Sized.size x"
                "" ])
            ws.SetFileText "b.fpp" (String.concat "\n" [
                "module B"
                "open A"
                "type Mine = { X : int }"
                "instance Sized<Mine>"
                "    static size m = 999"
                "let useB (m : Mine) = A.useA m"
                "print (string (useB { X = 1 }))"
                "" ])
            let bytes, errors = ws.EmitProgramWasmPreload ()
            Expect.isEmpty errors "emission errors"
            let _, out, _ = Fpp.Tests.WasmRun.run bytes
            Expect.equal out "999\n" "the specific instance is ranked at the stamp"
        }
        test "a repeated variable in a head only matches equal arguments" {
            // `P2<'a,'a>` says "both arguments the same type". The
            // could-still-apply check used to look at each slot on its
            // own, so at (int, string) the equal-args instance was
            // forever "still possible", the catch-all was never
            // committed, and the use died in the backend as a stub
            let out =
                run [ "class P2<'a, 'b>"
                      "    static tag : 'a -> 'b -> int"
                      "instance P2<'a, 'b>"
                      "    static tag x y = 1"
                      "instance P2<'a, 'a>"
                      "    static tag x y = 2"
                      "let a = print (string (P2.tag 5 6))"
                      "let b = print (string (P2.tag 5 \"s\"))" ]
            Expect.equal out "2\n1\n" "equal-args instance at (int,int), catch-all at (int,string)"
        }
        test "a class member body also sees a later file's instance" {
            // the member-body sibling of the stamp test above: Box<Mine>
            // is copied per instantiation, and the copy — not the file
            // that declared Box — decides which SE runs. Freezing the pick
            // at declaration answered 1 here
            let ws = Workspace()
            ws.SetFileText "a.fpp" (String.concat "\n" [
                "module A"
                "class SE<'a>"
                "    static eq : 'a -> 'a -> int"
                "instance SE<'a>"
                "    static eq a b = 1"
                "type Box<'t>(v : 't) ="
                "    member x.Same (o : 't) : int = SE.eq v o"
                "" ])
            ws.SetFileText "b.fpp" (String.concat "\n" [
                "module B"
                "open A"
                "type Mine = { X : int }"
                "instance SE<Mine>"
                "    static eq a b = 999"
                "let b = Box { X = 1 }"
                "print (string (b.Same { X = 2 }))"
                "" ])
            let bytes, errors = ws.EmitProgramWasmPreload ()
            Expect.isEmpty errors "emission errors"
            let _, out, _ = Fpp.Tests.WasmRun.run bytes
            Expect.equal out "999\n" "the copy at Mine runs Mine's instance"
        }
        test "a context-bound variable is fresh at every use" {
            // 'c lives only in the `when`, never in the head — the head
            // match cannot bind it, and unfreshened it was ONE variable
            // shared by every use: the first use's element type leaked
            // into the second ("type mismatch: float32 vs int")
            let out =
                run [ "type V2<'a when Num<'a>> = { X : 'a; Y : 'a }"
                      "instance Add<V2<'a>, V2<'b>> when Add<'a, 'b> = 'c"
                      "    type Result = V2<'c>"
                      "    static (+) a b = { X = a.X + b.X; Y = a.Y + b.Y }"
                      "let t1 = { X = 1; Y = 2 } + { X = 3; Y = 4 }"
                      "let t2 = { X = 10; Y = 20 } + { X = 30; Y = 40 }"
                      "let a = print (string t1.X)"
                      "let b = print (string t2.Y)" ]
            Expect.equal out "4\n60\n" "two uses, independent element types"
        }
        test "a static member carries its own when-constraints" {
            // `static member Identity when Num<'a> = ...` — no type
            // ascription needed before the `when`; the constraints are
            // givens for the body and demanded at every use, per stamp
            let out =
                run [ "[<Struct>]"
                      "type V2<'a> = { X : 'a; Y : 'a }"
                      "    static member Identity when Num<'a> ="
                      "        { X = One; Y = Zero }"
                      "let a : V2<float> = V2.Identity"
                      "let b : V2<int> = V2.Identity"
                      "let r1 = print (string a.X)"
                      "let r2 = print (string (b.X + b.Y))" ]
            Expect.equal out "1\n1\n" "one member, two instantiations"
        }
        test "when-constraints join with and" {
            // `when Num<'a> and Ordered<'a>` — one `when`, several heads;
            // members, lets and instance contexts all read the same shape
            let out =
                run [ "type P<'a, 'b> = { A : 'a; B : 'b }"
                      "class Sz<'x>"
                      "    static sz : 'x -> int"
                      "instance Sz<int>"
                      "    static sz x = 1"
                      "instance Sz<float>"
                      "    static sz x = 2"
                      "instance Sz<P<'a, 'b>> when Sz<'a> and Sz<'b>"
                      "    static sz p = Sz.sz p.A + 10"
                      "let both (x : 'a) (y : 'b) : int when Sz<'a> and Sz<'b> ="
                      "    Sz.sz x + Sz.sz y"
                      "let r1 = print (string (Sz.sz { A = 1; B = 2.5 }))"
                      "let r2 = print (string (both 7 1.5))" ]
            Expect.equal out "11\n3\n" "and-joined constraints parse and discharge"
        }
        test "generic instance bodies compute at every numeric kind" {
            // the arc that closed two known issues: +,-,* on the
            // instance's own variable, at f64, f32, int and int64 — each
            // dispatches on its box at run time
            let out =
                run [ "type W<'a> = { V : 'a }"
                      "instance Mul<W<'a>, W<'a>> when Num<'a>"
                      "    type Result = W<'a>"
                      "    static (*) a b = { V = a.V * b.V }"
                      "instance Sub<W<'a>, W<'a>> when Num<'a>"
                      "    type Result = W<'a>"
                      "    static (-) a b = { V = a.V - b.V }"
                      "instance Add<W<'a>, W<'a>> when Num<'a>"
                      "    type Result = W<'a>"
                      "    static (+) a b = { V = a.V + b.V }"
                      "let pr (x : W<'a>) = print (string x.V)"
                      "let a = pr ({ V = 1.5 } * { V = 2.0 })"
                      "let b = pr ({ V = 1.5f } * { V = 4.0f })"
                      "let c = pr ({ V = 3 } * { V = 4 })"
                      "let d = pr ({ V = 10L } * { V = 5L })"
                      "let e = pr ({ V = 8.5 } - { V = 2.25 })"
                      "let g = pr ({ V = 2.5f } + { V = 0.25f })"
                      "let h = pr ({ V = 100L } - { V = 58L })" ]
            Expect.equal out "3\n6\n12\n50\n6.25\n2.75\n42\n" "every kind, every operator"
        }
        test "a constrained identity matrix multiplies a vector, generically" {
            // the playground program that drove the arc: one [<Struct>]
            // generic matrix, a constrained static member, a generic Mul
            // instance whose body chains * and + — at float AND int
            let out =
                run [ "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "[<Struct>]"
                      "type M33<'a> ="
                      "    { M00 : 'a; M01 : 'a; M02 : 'a"
                      "      M10 : 'a; M11 : 'a; M12 : 'a"
                      "      M20 : 'a; M21 : 'a; M22 : 'a }"
                      "    static member Identity when Num<'a> ="
                      "        { M00 = One; M01 = Zero; M02 = Zero"
                      "          M10 = Zero; M11 = One; M12 = Zero"
                      "          M20 = Zero; M21 = Zero; M22 = One }"
                      "instance Mul<M33<'a>, V3<'a>> when Num<'a>"
                      "    type Result = V3<'a>"
                      "    static (*) m v ="
                      "        { X = m.M00 * v.X + m.M01 * v.Y + m.M02 * v.Z"
                      "          Y = m.M10 * v.X + m.M11 * v.Y + m.M12 * v.Z"
                      "          Z = m.M20 * v.X + m.M21 * v.Y + m.M22 * v.Z }"
                      "let r = M33.Identity * { X = 3.0; Y = 4.0; Z = 7.0 }"
                      "let a = print (string r.Y)"
                      "let ri = M33.Identity * { X = 3; Y = 4; Z = 7 }"
                      "let b = print (string (ri.X + ri.Z))" ]
            Expect.equal out "4\n10\n" "identity at float and at int"
        }
        test "overlap with a unique most-specific instance still selects it" {
            // rule 2 kept as decided: overlap is fine as long as one
            // instance is strictly most specific at the use
            let out =
                run [ "class Sized<'a>"
                      "    static size : 'a -> int"
                      "instance Sized<list<'a>>"
                      "    static size xs = 100"
                      "instance Sized<list<int>>"
                      "    static size xs = 999"
                      "let a = print (Sized.size [ 1; 2; 3 ])"
                      "let b = print (Sized.size [ \"x\" ])" ]
            Expect.equal out "999\n100\n" "specific at int, general at string"
        }
    ]

// Typical typeclass programs, the shapes a user actually writes — each
// verified by running before its output was frozen here.
[<Tests>]
let typeclassPracticeTests =
    testList "typeclasses in practice" [
        test "a member-level `when C = 'c and D` keeps its body" {
            // `when Mul<'a,'b> = 'c and Add<'c,'c> = <body>`: the first `=`
            // binds the associated type — it cannot open the body, since no
            // expression is a lone type variable. It used to be read as the
            // body's `=`, which type-checked by accident (the body became
            // `'c`) and trapped in the backend as an unported unknown.
            let out =
                run [ "type V2<'a>(x : 'a, y : 'a) ="
                      "    member this.X = x"
                      "    member this.Y = y"
                      "    member v.Dot(o : V2<'b>) when Mul<'a, 'b> = 'c and Add<'c, 'c> ="
                      "        v.X * o.X + v.Y * o.Y"
                      "let a = V2(1, 2)"
                      "let r = print (string (a.Dot (V2(3, 4))))" ]
            Expect.equal out "11\n" "the dot product, not the mis-parsed remnant"
        }
        test "lerp composes vector add, sub and scalar mul" {
            let out =
                run [ "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "instance Add<V3<'a>, V3<'a>> when Num<'a>"
                      "    type Result = V3<'a>"
                      "    static (+) a b = { X = a.X + b.X; Y = a.Y + b.Y; Z = a.Z + b.Z }"
                      "instance Sub<V3<'a>, V3<'a>> when Num<'a>"
                      "    type Result = V3<'a>"
                      "    static (-) a b = { X = a.X - b.X; Y = a.Y - b.Y; Z = a.Z - b.Z }"
                      "instance Mul<V3<'a>, 'a> when Num<'a>"
                      "    type Result = V3<'a>"
                      "    static (*) v k = { X = v.X * k; Y = v.Y * k; Z = v.Z * k }"
                      "let lerp (t : float) (a : V3<float>) (b : V3<float>) = a + (b - a) * t"
                      "let p = lerp 0.25 { X = 0.0; Y = 0.0; Z = 0.0 } { X = 4.0; Y = 8.0; Z = 12.0 }"
                      "let r1 = print (string p.Y)"
                      "let q = { X = 1; Y = 2; Z = 3 } * 10"
                      "let r2 = print (string (q.X + q.Y + q.Z))" ]
            Expect.equal out "2\n60\n" "vector-scalar Mul at float and int"
        }
        test "generic dot product and squared length over Num" {
            let out =
                run [ "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "let dot (a : V3<'a>) (b : V3<'a>) : 'a when Num<'a> ="
                      "    a.X * b.X + a.Y * b.Y + a.Z * b.Z"
                      "let lengthSq (v : V3<'a>) : 'a when Num<'a> = dot v v"
                      "let r1 = print (string (dot { X = 1.0; Y = 2.0; Z = 3.0 } { X = 4.0; Y = 5.0; Z = 6.0 }))"
                      "let r2 = print (string (lengthSq { X = 3; Y = 4; Z = 12 }))" ]
            Expect.equal out "32\n169\n" "one generic body, both element kinds"
        }
        test "a matrix pipeline: identity, composition, rotation" {
            // rot90 twice is -I, so (3,4) lands on (-3,-4); the identity
            // member stamps at the use exactly as the user's M33 did
            let out =
                run [ "[<Struct>]"
                      "type V2<'a> = { X : 'a; Y : 'a }"
                      "[<Struct>]"
                      "type M22<'a> ="
                      "    { M00 : 'a; M01 : 'a"
                      "      M10 : 'a; M11 : 'a }"
                      "    static member Identity when Num<'a> ="
                      "        { M00 = One; M01 = Zero"
                      "          M10 = Zero; M11 = One }"
                      "instance Mul<M22<'a>, M22<'a>> when Num<'a>"
                      "    type Result = M22<'a>"
                      "    static (*) a b ="
                      "        { M00 = a.M00 * b.M00 + a.M01 * b.M10; M01 = a.M00 * b.M01 + a.M01 * b.M11"
                      "          M10 = a.M10 * b.M00 + a.M11 * b.M10; M11 = a.M10 * b.M01 + a.M11 * b.M11 }"
                      "instance Mul<M22<'a>, V2<'a>> when Num<'a>"
                      "    type Result = V2<'a>"
                      "    static (*) m v ="
                      "        { X = m.M00 * v.X + m.M01 * v.Y"
                      "          Y = m.M10 * v.X + m.M11 * v.Y }"
                      "let rot90 = { M00 = 0.0; M01 = 0.0 - 1.0; M10 = 1.0; M11 = 0.0 }"
                      "let v = rot90 * rot90 * { X = 3.0; Y = 4.0 }"
                      "let r1 = print (string v.X + \" \" + string v.Y)"
                      "let w = M22.Identity * { X = 7.0; Y = 9.0 }"
                      "let r2 = print (string w.X + \" \" + string w.Y)" ]
            Expect.equal out "-3 -4\n7 9\n" "two multiplies chain through Result"
        }
        test "an associated type projects as a TYPE in annotations" {
            // `Mul<'a,'b>.Result` in type position desugars to a fresh
            // variable bound by the constraint at that spot — first-order
            // unification throughout, concrete arguments solve on sight
            let out =
                run [ "let a : Mul<float, float>.Result = 1.5 * 2.0"
                      "let r1 = print (string a)"
                      "let b : Add<int, int>.Result = 40 + 2"
                      "let r2 = print (string b)" ]
            Expect.equal out "3\n42\n" "ground projections resolve on the spot"
        }
        // PENDING: an instance body whose internal types are PROJECTIONS its
        // own head does not determine. The second addition of `x*a + y*b + z*c`
        // takes the first addition's result, whose type is
        // `Add<Mul<'a,'b>.Result, Mul<'a,'b>.Result>.Result` — knowable only
        // once 'a and 'b are, which is to say only in the CLONE, and nothing
        // re-solves an instance body's constraints per stamp. It is REJECTED
        // now rather than compiled as the int-arithmetic default, which is why
        // these are pending and not wrong answers. See
        // tests/known-issues/instance-body-projection.fpp.
        ptest "a heterogeneous instance names its result through a projection" {
            // the user's matrix: independent element types, the result
            // element projected from Mul — note the ANNOTATED matrices:
            // with 'a and 'b independent, nothing else determines the
            // matrix's element type
            let out =
                run [ "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "[<Struct>]"
                      "type M33<'a> ="
                      "    { M00 : 'a; M01 : 'a; M02 : 'a"
                      "      M10 : 'a; M11 : 'a; M12 : 'a"
                      "      M20 : 'a; M21 : 'a; M22 : 'a }"
                      "    static member Identity when Num<'a> ="
                      "        { M00 = One; M01 = Zero; M02 = Zero"
                      "          M10 = Zero; M11 = One; M12 = Zero"
                      "          M20 = Zero; M21 = Zero; M22 = One }"
                      "instance Mul<M33<'a>, V3<'b>>"
                      "    type Result = V3<Mul<'a, 'b>.Result>"
                      "    static (*) a b ="
                      "        { X = a.M00 * b.X + a.M01 * b.Y + a.M02 * b.Z"
                      "          Y = a.M10 * b.X + a.M11 * b.Y + a.M12 * b.Z"
                      "          Z = a.M20 * b.X + a.M21 * b.Y + a.M22 * b.Z }"
                      "let m : M33<float> = M33.Identity"
                      "let r = m * { X = 3.0; Y = 4.0; Z = 7.0 }"
                      "let p1 = print (string r.Y)"
                      "let mi : M33<int> = M33.Identity"
                      "let ri = mi * { X = 3; Y = 4; Z = 7 }"
                      "let p2 = print (string (ri.X + ri.Z))" ]
            Expect.equal out "4\n10\n" "the projection carries the element through"
        }
        // PENDING: an instance body whose internal types are PROJECTIONS its
        // own head does not determine. The second addition of `x*a + y*b + z*c`
        // takes the first addition's result, whose type is
        // `Add<Mul<'a,'b>.Result, Mul<'a,'b>.Result>.Result` — knowable only
        // once 'a and 'b are, which is to say only in the CLONE, and nothing
        // re-solves an instance body's constraints per stamp. It is REJECTED
        // now rather than compiled as the int-arithmetic default, which is why
        // these are pending and not wrong answers. See
        // tests/known-issues/instance-body-projection.fpp.
        ptest "a projected result chains into the next operator" {
            // (m * v) + w: the projection constraint rides the INSTANCE's
            // context, so every use re-poses it — posed only once at the
            // declaration, each use got a fresh result variable with no
            // constraint, and the chain died as "cannot be determined"
            let out =
                run [ "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "[<Struct>]"
                      "type M33<'a> ="
                      "    { M00 : 'a; M01 : 'a; M02 : 'a"
                      "      M10 : 'a; M11 : 'a; M12 : 'a"
                      "      M20 : 'a; M21 : 'a; M22 : 'a }"
                      "    static member Identity when Num<'a> ="
                      "        { M00 = One; M01 = Zero; M02 = Zero"
                      "          M10 = Zero; M11 = One; M12 = Zero"
                      "          M20 = Zero; M21 = Zero; M22 = One }"
                      "instance Add<V3<'a>, V3<'b>> when Add<'a, 'b> = 'c"
                      "    type Result = V3<'c>"
                      "    static (+) a b = { X = a.X + b.X; Y = a.Y + b.Y; Z = a.Z + b.Z }"
                      "instance Mul<M33<'a>, V3<'b>>"
                      "    type Result = V3<Mul<'a, 'b>.Result>"
                      "    static (*) a b ="
                      "        { X = a.M00 * b.X + a.M01 * b.Y + a.M02 * b.Z"
                      "          Y = a.M10 * b.X + a.M11 * b.Y + a.M12 * b.Z"
                      "          Z = a.M20 * b.X + a.M21 * b.Y + a.M22 * b.Z }"
                      "let m : M33<float> = M33.Identity"
                      "let t = m * { X = 1.0; Y = 2.0; Z = 3.0 } + { X = 3.0; Y = 4.0; Z = 7.0 }"
                      "let p = print (string t.X + \" \" + string t.Z)" ]
            Expect.equal out "4 10\n" "identity times v plus w, componentwise"
        }
        // PENDING: an instance body whose internal types are PROJECTIONS its
        // own head does not determine. The second addition of `x*a + y*b + z*c`
        // takes the first addition's result, whose type is
        // `Add<Mul<'a,'b>.Result, Mul<'a,'b>.Result>.Result` — knowable only
        // once 'a and 'b are, which is to say only in the CLONE, and nothing
        // re-solves an instance body's constraints per stamp. It is REJECTED
        // now rather than compiled as the int-arithmetic default, which is why
        // these are pending and not wrong answers. See
        // tests/known-issues/instance-body-projection.fpp.
        ptest "an open match still improves: one fitting scalar instance pins the element" {
            // M33.Identity * v with independent 'a/'b: the vector fixes 'b
            // = float, the instance context re-poses Mul<'a, float>, and
            // exactly ONE scalar instance fits a float second argument —
            // improvement pins 'a, no annotation anywhere. The open-match
            // deferral used to withhold the context and call it ambiguous;
            // now types commit while the CODE still waits for the stamp
            let out =
                run [ "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "[<Struct>]"
                      "type M33<'a> ="
                      "    { M00 : 'a; M01 : 'a; M02 : 'a"
                      "      M10 : 'a; M11 : 'a; M12 : 'a"
                      "      M20 : 'a; M21 : 'a; M22 : 'a }"
                      "    static member Identity when Num<'a> ="
                      "        { M00 = One; M01 = Zero; M02 = Zero"
                      "          M10 = Zero; M11 = One; M12 = Zero"
                      "          M20 = Zero; M21 = Zero; M22 = One }"
                      "instance Add<V3<'a>, V3<'b>> when Add<'a, 'b> = 'c"
                      "    type Result = V3<'c>"
                      "    static (+) a b = { X = a.X + b.X; Y = a.Y + b.Y; Z = a.Z + b.Z }"
                      "instance Mul<M33<'a>, V3<'b>>"
                      "    type Result = V3<Mul<'a, 'b>.Result>"
                      "    static (*) a b ="
                      "        { X = a.M00 * b.X + a.M01 * b.Y + a.M02 * b.Z"
                      "          Y = a.M10 * b.X + a.M11 * b.Y + a.M12 * b.Z"
                      "          Z = a.M20 * b.X + a.M21 * b.Y + a.M22 * b.Z }"
                      "let test2 = M33.Identity * { X = 1.0; Y = 2.0; Z = 3.0 } + { X = 3.0; Y = 4.0; Z = 7.0 }"
                      "let p = print (string test2.X + \" \" + string test2.Y + \" \" + string test2.Z)" ]
            Expect.equal out "4 6 10\n" "no annotation needed anywhere"
        }
        test "an undetermined operand says so instead of mumbling about int" {
            // TWO scalar instances fit Mul<'a, float> here, so improvement
            // rightly refuses to guess — and the error says what to do
            let errs =
                diagnostics
                    [ "[<Struct>]"
                      "type Ratio = { N : int }"
                      "instance Mul<Ratio, float>"
                      "    type Result = float"
                      "    static (*) r x = x"
                      "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "[<Struct>]"
                      "type M33<'a> = { M00 : 'a }"
                      "    static member Identity when Num<'a> = { M00 = One }"
                      "instance Mul<M33<'a>, V3<'b>>"
                      "    type Result = V3<Mul<'a, 'b>.Result>"
                      "    static (*) a b = { X = a.M00 * b.X; Y = a.M00 * b.Y; Z = a.M00 * b.Z }"
                      "let t = M33.Identity * { X = 1.0; Y = 2.0; Z = 3.0 }" ]
            Expect.exists errs (fun e ->
                e.Contains "cannot be determined" && e.Contains "annotate")
                "two candidates, no guess — the remedy is named"
        }
        test "a projection on a missing associated type says so" {
            let errs =
                diagnostics [ "let x : Mul<int, int>.Bogus = 1" ]
            Expect.exists errs (fun e -> e.Contains "class Mul has no associated type Bogus")
                "reported at the annotation, naming the class"
        }
        // PENDING: an instance body whose internal types are PROJECTIONS its
        // own head does not determine. The second addition of `x*a + y*b + z*c`
        // takes the first addition's result, whose type is
        // `Add<Mul<'a,'b>.Result, Mul<'a,'b>.Result>.Result` — knowable only
        // once 'a and 'b are, which is to say only in the CLONE, and nothing
        // re-solves an instance body's constraints per stamp. It is REJECTED
        // now rather than compiled as the int-arithmetic default, which is why
        // these are pending and not wrong answers. See
        // tests/known-issues/instance-body-projection.fpp.
        ptest "an associated-type class of one's own dispatches by dimension" {
            // ascription-free `let ... when VecSpace<'v> =` parses since the
            // let-when hoist — the member form's twin
            let out =
                run [ "[<Struct>]"
                      "type V2<'a> = { X : 'a; Y : 'a }"
                      "[<Struct>]"
                      "type V3<'a> = { X : 'a; Y : 'a; Z : 'a }"
                      "class VecSpace<'v>"
                      "    type Scalar"
                      "    static dot : 'v -> 'v -> Scalar"
                      "instance VecSpace<V2<float>>"
                      "    type Scalar = float"
                      "    static dot a b = a.X * b.X + a.Y * b.Y"
                      "instance VecSpace<V3<float>>"
                      "    type Scalar = float"
                      "    static dot a b = a.X * b.X + a.Y * b.Y + a.Z * b.Z"
                      "let lengthSq (v : 'v) when VecSpace<'v> = VecSpace.dot v v"
                      "let r1 = print (string (lengthSq { X = 3.0; Y = 4.0 }))"
                      "let r2 = print (string (lengthSq { X = 1.0; Y = 2.0; Z = 2.0 }))" ]
            Expect.equal out "25\n9\n" "Scalar rides the instance; the head picks by shape"
        }
    ]

// Diagnostics that stop a clean check from handing over a broken binary —
// each of these compiled silently and misbehaved before its check existed.
[<Tests>]
let declarationCheckTests =
    testList "declaration checks" [
        test "a leftover deferred wanted cannot starve a later instance's check" {
            // the solver dedup was keyed on typeString, which prints two
            // DIFFERENT variables alike: V3.Dot's undischargeable Add
            // wanted collapsed with the Add instance body's live one, the
            // live one never reached its givens, and the occurs error —
            // Result declared 'c while the body returns V2<'c> — vanished.
            // The instance was accepted clean and trapped in the backend.
            let errs =
                diagnostics
                    [ "[<Struct>]"
                      "type V2<'a>(x : 'a, y : 'a) ="
                      "    member this.X = x"
                      "    member this.Y = y"
                      "[<Struct>]"
                      "type V3<'a>(x : 'a, y : 'a, z : 'a) ="
                      "    member this.X = x"
                      "    member this.Y = y"
                      "    member this.Z = z"
                      "    member x.Dot(y : V3<'b>) when Mul<'a, 'b> = 'c and Add<'c, 'c> ="
                      "        x.X * y.X + x.Y * y.Y + x.Z * y.Z"
                      "instance Add<V2<'a>, V2<'b>> when Add<'a, 'b> = 'c"
                      "    type Result = 'c"
                      "    static (+) x y = V2(x.X + y.X, x.Y + y.Y)" ]
            Expect.exists errs (fun e -> e.Contains "would contain itself")
                "the contradictory Result declaration is reported"
        }
        test "an operator in the wrong instance names its owner class" {
            let errs =
                diagnostics
                    [ "type P = { V : int }"
                      "instance Zero<P>"
                      "    static Zero = { V = 0 }"
                      "    static One = { V = 1 }" ]
            Expect.exists errs (fun e ->
                e.Contains "class Zero has no member One"
                && e.Contains "One is a member of class One")
                "the hint points at the owning class"
        }
        test "an unused constrained generic member does not break the build" {
            // M33.Identity written but never used at a ground type: its
            // template keeps the `$class:` stamp marker forever. That is a
            // library's normal state, not a trap — the template is
            // unreachable (every real call goes through a stamped copy)
            let out =
                run [ "[<Struct>]"
                      "type M2<'a> = { A : 'a; B : 'a }"
                      "    static member Identity : M2<'a> when One<'a> ="
                      "        { A = One; B = One }"
                      "let r = print (string 7)" ]
            Expect.equal out "7\n" "the program runs; the dead template stays dead"
        }
        test "an instance must honor its class' when-promise" {
            // `class Aa when Bb<'a>` says every Aa is a Bb; an Aa<int>
            // without Bb<int> compiled clean and trapped at the first use
            // of Bb through the promise
            let errs =
                diagnostics
                    [ "class Bb<'a>"
                      "    static fb : 'a -> int"
                      "class Aa<'a>"
                      "    when Bb<'a>"
                      "    static fa : 'a -> int"
                      "instance Aa<int>"
                      "    static fa x = 10" ]
            Expect.exists errs (fun e -> e.Contains "promises Bb<int>")
                "the missing superclass instance is reported at the instance"
        }
        test "a when-promise satisfied in the same file is quiet" {
            let out =
                run [ "class Bb<'a>"
                      "    static fb : 'a -> int"
                      "class Aa<'a>"
                      "    when Bb<'a>"
                      "    static fa : 'a -> int"
                      "instance Bb<int>"
                      "    static fb x = 1"
                      "instance Aa<int>"
                      "    static fa x = 10"
                      "let f (x : 'a) : int when Aa<'a> = Aa.fa x + Bb.fb x"
                      "let a = print (string (f 5))" ]
            Expect.equal out "11\n" "the promise resolves through the superclass"
        }
        test "a stub is visible on the workspace, for --strict to refuse" {
            // the one clean-check shape still standing: a qualified class
            // member used without its `open` resolves to nothing, the
            // function is stubbed, and the binary traps if it is reached.
            // check stays silent by design (resolution skips unresolved
            // names so the empty-prelude dogfooding gate can demand zero
            // diagnostics); the emit warnings are what `fpp build
            // --strict` turns into a refusal
            let ws = Workspace()
            ws.SetFileText "a.fpp" (String.concat "\n" [
                "module A"
                "class Sized<'a>"
                "    static size : 'a -> int"
                "instance Sized<list<'a>>"
                "    static size xs = 100"
                "" ])
            ws.SetFileText "b.fpp" (String.concat "\n" [
                "module B"
                "let useB (xs : list<int>) = Sized.size xs"
                "print (string (useB [ 1 ]))"
                "" ])
            let _bytes, errors = ws.EmitProgramWasmPreload ()
            Expect.isEmpty errors "no hard errors — that is the point"
            Expect.exists ws.EmitWarnings (fun w -> w.StartsWith "stubbed ")
                "the stub is on record for --strict"
        }
        test "written type arguments pin a class member" {
            // Num<float>.One and One<float> both mean float's one — the
            // pin is only VISIBLE where int and float differ, so divide
            let out =
                run [ "let a = print (string (One<float>.One / 2.0))"
                      "let b = print (string (One<float> / 4.0))"
                      "let c = print (string (One<int>.One + 1))" ]
            Expect.equal out "0.5\n0.25\n2\n" "the written argument decides"
        }
        test "a class-applied member that does not exist says so" {
            let errs =
                diagnostics [ "let a = Num<float>.Bogus" ]
            Expect.exists errs (fun e -> e.Contains "class Num has no member Bogus")
                "reported at check, naming the class"
        }
        test "a member that does not exist on a known type says so" {
            // the forced dot pass used to concede success on ANY known
            // receiver with no candidate — binding nothing — so every
            // misspelled member sailed through check and stubbed. Records,
            // structs, unions and the primitives all say so now.
            let errs =
                diagnostics
                    [ "type R = { A : int }"
                      "let r = { A = 1 }"
                      "let a = r.Bogus"
                      "let b = (1.5).Bogus" ]
            Expect.exists errs (fun e -> e.Contains "R has no member Bogus") "record receiver"
            Expect.exists errs (fun e -> e.Contains "float has no member Bogus") "literal receiver"
            // Zero<float>.Zero stays SILENT for now: "Zero" is a known
            // class-member name, and known-somewhere names are left to the
            // by-name binder (the arity-split sibling shape in the port
            // legitimately resolves that way)
        }
        test "a when-clause naming a class MEMBER points at its class" {
            // `when compare<'a>` looks plausible and is wrong — compare
            // is Ordered's member. The clause itself names the class
            let errs =
                diagnostics [ "let f (x : 'a) : 'a when compare<'a> = x" ]
            Expect.exists errs (fun e ->
                e.Contains "compare is a member of class Ordered" && e.Contains "when Ordered<...>")
                "the remedy is spelled out at the clause"
        }
        test "Zero and One are their own classes; Num requires them" {
            // the day-one spelling works, Num still entails both, and the
            // string monoid gets the identity its concat deserves — with
            // no One in sight
            let out =
                run [ "[<Struct>]"
                      "type M22<'a> = { M00 : 'a; M11 : 'a }"
                      "    static member Identity when Zero<'a> and One<'a> ="
                      "        { M00 = One; M11 = One }"
                      "let m : M22<float> = M22.Identity"
                      "let r1 = print (string (m.M00 + m.M11))"
                      "let viaNum (x : 'a) : 'a when Num<'a> = x * One + Zero"
                      "let r2 = print (string (viaNum 21))"
                      "let r3 = print (Zero + \"monoid\" + Zero)"
                      "let r4 = print (List.fold (fun a b -> a + b) Zero [ \"a\"; \"b\"; \"c\" ])" ]
            Expect.equal out "2\n21\nmonoid\nabc\n" "split classes, entailment, string zero"
        }
        test "a when-clause naming nothing known says so at the clause" {
            let errs =
                diagnostics [ "let zz (x : 'a) : 'a when Bogus<'a> = x" ]
            Expect.exists errs (fun e -> e.Contains "unknown class Bogus in constraint")
                "reported at the declaration, not the use"
        }
        test "an abbreviation applied at the wrong argument count says so" {
            // it used to fall through and invent a type named after the
            // abbreviation; the error then blamed code far away
            let errs =
                diagnostics
                    [ "type Pair<'k, 'v> = { Key : 'k; Val : 'v }"
                      "type MyMap<'k, 'v> = list<Pair<'k, 'v>>"
                      "let f (m : MyMap<int>) = List.length m" ]
            Expect.exists errs (fun e -> e.Contains "abbreviation MyMap takes 2 type arguments, not 1")
                "reported at the annotation, naming the counts"
        }
    ]
