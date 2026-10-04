// the widening must pair the DECLARED element type: an IEnumerable<string>
// is no seq<int>, so no constructor fits
module Neg_ctor_seq_wrong_element
type Words(values : string[]) =
    interface System.Collections.Generic.IEnumerable<string> with
        member x.GetEnumerator() = (Array.toSeq values).GetEnumerator()
    interface System.Collections.IEnumerable with
        member x.GetEnumerator() = (values :> System.Collections.IEnumerable).GetEnumerator()
type Target(values : int[]) =
    member x.Values = values
    new(values : seq<int>) = Target(Seq.toArray values)
let t = Target(Words([| "a" |]))
//! 12 no constructor of Target
