// A PRELUDE TYPE REPORTS A MISSING MEMBER TOO. The four registers the check
// consulted are filled while walking THIS file's declarations, so every
// prelude type fell straight through: `m.Nonsense` on a Map, a list, a string
// or a HashSet compiled clean under `--strict` and TRAPPED, where the same
// misspelling on a user record is reported. The member table is the evidence.
//
// It found two more of them the moment it was switched on: the adaptive port
// calls `GC.WaitForFullGCComplete` and `GC.GetTotalMemory`, neither of which
// existed here. Both are implemented now rather than left to trap.
module Neg_prelude_type_missing_member
//! 13 Map has no member
let m = Map.ofList [ (1, "a") ]
printfn "%d" m.Nonsense
