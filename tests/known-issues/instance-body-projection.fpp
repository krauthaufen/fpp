// KNOWN ISSUE: an instance body whose internal types are PROJECTIONS that its
// own head does not determine.
//
// `instance Mul<M33<'a>, V3<'b>>` is fine; `type Result = V3<Mul<'a,'b>.Result>`
// is fine. What is not is the body's SECOND addition:
//
//     a.M00 * b.X + a.M01 * b.Y + a.M02 * b.Z
//
// its left operand is the FIRST addition's result, whose type is
// `Add<Mul<'a,'b>.Result, Mul<'a,'b>.Result>.Result`. That is knowable once 'a
// and 'b are — which is to say only in the CLONE — and nothing re-solves an
// instance body's constraints per stamp. The stamp's substitution is
// positional over what the head names, so the operator marker stays symbolic.
//
// It is REJECTED rather than compiled: an unresolved arithmetic marker falls
// through to the INT default, so a float addition became an integer add over
// the bit pattern and printed a number no one could recognise, silently. This
// file must fail to compile with "cannot specialize the operator '+'", and the
// fix is per-stamp constraint solving for instance bodies, not a patch here.
//
// What IS fixed and must stay fixed: the projection variables the member's
// SIGNATURE determines. `{V3$<#N>|...}` is now `{V3$<float>|...}` and the inner
// addition resolves to `+f` — see the extraArgs/extraSub pair in Infer/Link.

[<Struct>]
type V3<'a> = { X : 'a; Y : 'a; Z : 'a }
[<Struct>]
type M33<'a> =
    { M00 : 'a; M01 : 'a; M02 : 'a
      M10 : 'a; M11 : 'a; M12 : 'a
      M20 : 'a; M21 : 'a; M22 : 'a }
    static member Identity when Num<'a> =
        { M00 = One; M01 = Zero; M02 = Zero
          M10 = Zero; M11 = One; M12 = Zero
          M20 = Zero; M21 = Zero; M22 = One }
instance Mul<M33<'a>, V3<'b>>
    type Result = V3<Mul<'a, 'b>.Result>
    static (*) a b =
        { X = a.M00 * b.X + a.M01 * b.Y + a.M02 * b.Z
          Y = a.M10 * b.X + a.M11 * b.Y + a.M12 * b.Z
          Z = a.M20 * b.X + a.M21 * b.Y + a.M22 * b.Z }
let m : M33<float> = M33.Identity
let r = m * { X = 3.0; Y = 4.0; Z = 7.0 }
let p1 = print (string r.Y)
let mi : M33<int> = M33.Identity
let ri = mi * { X = 3; Y = 4; Z = 7 }
let p2 = print (string (ri.X + ri.Z))
