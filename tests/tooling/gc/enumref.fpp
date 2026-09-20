// AN ENUM CASE IS ITS RAW INTEGER, AND EVERY KIND DECISION HAS TO SAY SO.
//
// `ECtor` for an enum case lowers to a plain `LConstW` — no heap object. Two
// places called such a value a REFERENCE anyway, and both put a raw integer
// into a slot the collector was told to follow:
//
//   * `refKindOfExpr` has no `St`, so it sends every `ECtor` to its RKRef
//     catch-all. A list literal of enum cases
//     (`[CVecComponent.Z; CVecComponent.W]`) built a cons cell whose HEAD slot
//     was declared a pointer over the raw value 2.
//   * a record field read asked `rawScalarName`, which knows primitives by
//     name and not enums, so a concrete enum-typed field fell to the "concrete
//     non-scalar is a ref" arm. `Some record.EnumField` then built an Option
//     whose PAYLOAD slot was declared a pointer over a raw enum value.
//
// Both are the same rule: a kind follows the REPRESENTATION, which is what
// `rawReprName` exists to answer (enums and collapsed one-field structs).
//
// The failure needed COLLECTIONS, not just construction: the bad edge is only
// followed when something traces the object. It showed up as
// `BADFIELD … kind=struct refslot=0 val=0x00000002` under FPPRT_ROOTCHECK and,
// once the value was dereferenced, `EXTERNVISIT ref=0x00000004 hdr=0x00000000`
// — the collector handed an edge that is in no space at all.
//
// A THIRD site: a CALL whose stamped result is an enum. `List.head` over a
// list of enums returns the integer, and the shape analysis has no case for a
// call, so it fell to the same RKRef catch-all. Its answer comes from the
// call's INSTANTIATION. Correcting every RKRef answer that way instead was
// measured and rejected — see the note in `refKindOfExprC`.
//
// A gate rather than a conformance suite: the answers are ordinary F# ones,
// but what is under test is that the heap survives tracing them, which needs a
// small heap and a moving collector — neither of which `dotnet fsi` has.

type Stage =
    | Vertex = 0
    | Fragment = 1
    | Compute = 2
    | Mesh = 4

type Holder =
    { Name : string
      Stage : Stage
      Next : Stage }

let mutable tests = 0
let mutable failures = 0
let check (name : string) (got : int) (want : int) : unit =
    tests <- tests + 1
    if got <> want then
        failures <- failures + 1
        printfn "FAIL %s: got %d want %d" name got want

let stageInt (s : Stage) : int = int s

// ---- a list LITERAL of enum cases, the cons-head case -------------------
let pair = [ Stage.Compute; Stage.Mesh ]
let single = [ Stage.Fragment ]

// ---- an enum-typed FIELD into an Option payload, the union-case case ----
let mkHolder (i : int) : Holder =
    { Name = "h" + string i
      Stage = (if i % 2 = 0 then Stage.Compute else Stage.Mesh)
      Next = Stage.Vertex }

let wrap (h : Holder) : Stage option = Some h.Stage

// ---- churn, so the collector actually traces these shapes ---------------
let mutable keep : Stage list = []
let mutable opts : Stage option list = []
let mutable acc = 0
let mutable last = Stage.Vertex
for i in 0 .. 60000 do
    let h = mkHolder i
    // a fresh literal list of enum cases per iteration
    let l = [ h.Stage; Stage.Fragment; Stage.Vertex ]
    acc <- acc + stageInt (List.head l)
    // an Option over an enum-typed field
    (match wrap h with
     | Some s -> acc <- acc + stageInt s
     | None -> ())
    if i % 997 = 0 then
        keep <- h.Stage :: keep
        opts <- wrap h :: opts
        last <- h.Stage
    // truncate THROUGH A GENERIC CALL: `List.head` returns the enum's
    // integer, and a list literal wrapping that call is the third site that
    // declared its head slot a pointer over it
    if List.length keep > 24 then
        keep <- [ List.head keep ]
        opts <- [ List.head opts ]

check "list literal head survives" (stageInt (List.head pair)) 2
check "list literal second" (stageInt (List.head (List.tail pair))) 4
check "single element list" (stageInt (List.head single)) 1
check "enum field through Option" (match wrap (mkHolder 0) with Some s -> stageInt s | None -> -1) 2
check "enum field through Option, odd" (match wrap (mkHolder 1) with Some s -> stageInt s | None -> -1) 4
// the last retained push is i = 59820 (the largest multiple of 997 below the
// bound), which is EVEN, so Compute — whether or not a reset has emptied the
// lists since, `last` holds it
check "last retained stage" (stageInt last) 2
check "lists agree in length" (if List.length keep = List.length opts then 1 else 0) 1
// the truncation keeps the most recent push, which is `last`
check "head survives truncation through a call" (stageInt (List.head keep)) 2
check "option survives truncation" (match List.head opts with Some s -> stageInt s | None -> -1) 2
// the accumulator is only there to keep the loop's values live and used
check "accumulated" (if acc > 0 then 1 else 0) 1

printfn "DONE tests=%d failures=%d" tests failures
