// A LIST LITERAL WHOSE ELEMENT IS A GENERIC CALL RETURNING AN ENUM still gets
// a REFERENCE head slot, and the collector then follows the raw enum integer.
//
//   FPPRT_ROOTCHECK=2, small heap:
//   BADFIELD tid=… kind=struct refslot=0 off=4 val=0x00000002 hdr=0x00000000
//
// This is the residue of the enum-representation family fixed in
// tests/tooling/gc/enumref-gate.sh. Two of the three sites are fixed: an enum
// CONSTRUCTOR (`[Stage.Compute; …]`) and an enum-typed FIELD READ
// (`Some h.Stage`) both answer RKRaw now. What is left is the CALL: `List.head`
// is generic, and `printConOf` cannot name its stamped result, so the element
// falls to the "concrete non-scalar is a reference" arm.
//
// WHY THE OBVIOUS FIX IS WRONG, measured — do not retry it as written:
// correcting every RKRef answer whose `printConOf` names a raw representation
// fixes this case and introduces 68 invalid edges in fpp.shader's authoring
// build (which is otherwise clean). It narrows slots that really do hold
// pointers. The fix has to come from the call's STAMPED result type, not from
// a name lookup over the expression.
//
// Run: FPPRT_HEAP_MB=4 FPPRT_HEAP_FIXED=1 FPPRT_ROOTCHECK=2, semi reactor.

type Stage = | Vertex = 0 | Fragment = 1 | Compute = 2 | Mesh = 4

let mutable keep : Stage list = [ Stage.Compute ]
let mutable n = 0
for i in 0 .. 40000 do
    let h = "x" + string i
    n <- n + h.Length
    // the element is a generic CALL, and its result is an enum
    if List.length keep > 0 then keep <- [ List.head keep ]
printfn "%d %d" (int (List.head keep)) n
