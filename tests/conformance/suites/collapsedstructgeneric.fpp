// A COLLAPSED SINGLE-FIELD STRUCT THROUGH A GENERIC CONTAINER.
//
// `[<Struct>] type Mask = { maskValue : uint32 }` has ONE field, so it collapses
// (newtype): a Mask IS its uint32. Put one in a generic container and the
// container's uniform slot holds a RAW scalar — 0xFFFFFFFF, an even word that is
// not a pointer.
//
// Two witness-recovery paths read the runtime type DESCRIPTOR off a value's
// header (`ld[v + 0]`) to find its type arguments, and both did so
// unconditionally. Handed the collapsed value they dereferenced 0xFFFFFFFF and
// the program faulted out of bounds, with no collector involved. A receiver is
// not always an object: it can be null, an ODD tagged scalar, or a small even
// word — a raw scalar riding the uniform slot, which is what a collapsed struct
// is. Both sites now check before reading, with the floor taken from the
// runtime (`$roots` is the reactor's static root array and the heap is
// allocated after every static, so anything below it is not an object).
//
// Removing `[<Struct>]` made the original probe pass, which is why this suite
// keeps it: the value must survive the round trip AS a value type.

[<Struct>]
type Mask = { maskValue : uint32 }

[<Struct>]
type Small = { smallValue : int }

type Aval<'a> = { avalValue : 'a }

let constant (value : 'a) : Aval<'a> = { avalValue = value }
let force (value : Aval<'a>) : 'a = value.avalValue

let mutable tests = 0
let mutable failures = 0
let check (name : string) (got : bool) : unit =
    tests <- tests + 1
    if not got then
        failures <- failures + 1
        printfn "FAIL %s" name

// the reported case: every bit set, so the raw word is 0xFFFFFFFF
let all : Mask = { maskValue = 4294967295u }
let va = constant all
check "all bits through a generic container" ((force va).maskValue = 4294967295u)

// a small even word, which is equally not a pointer
let low : Mask = { maskValue = 4660u }
let vl = constant low
check "small even value" ((force vl).maskValue = 4660u)

// bound first, then read
let m = force va
check "bound before reading" (m.maskValue = 4294967295u)

// read straight off the field, without the generic function
check "read off the container field" (va.avalValue.maskValue = 4294967295u)

// a collapsed int struct takes the same path
let s : Small = { smallValue = 0 - 1 }
let vs = constant s
check "collapsed int struct" ((force vs).smallValue = (0 - 1))

printfn "DONE tests=%d failures=%d" tests failures
