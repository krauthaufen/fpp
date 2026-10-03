// an immutable field written through a receiver typed only LATER: the label
// rule places the dot at the end of the file, after the `<-` check had run
module Neg_field_assign_late_receiver
type R = { X : int }
//! 6 is not mutable
let setIt r = r.X <- 5
let r0 = { X = 1 }
setIt r0
printfn "%d" r0.X
