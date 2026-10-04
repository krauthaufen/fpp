/// LowIR — a small machine-level IR shared by the linear/tagged backends
/// (the C backend over fpprt and the direct wasm-linear backend). It sits
/// below Core: lambda-lifted, match-compiled, with data layout made
/// explicit. There are NO tag/box/unbox primitives — Core lowers those to
/// shifts, allocations and loads, so LowIR is honest machine work and the
/// representation-aware optimisations (box elimination, alloc sinking, not
/// materialising a struct for a POD) finally have one place to live.
///
/// A value in LowIR is a machine word `W` (a tagged value or a raw pointer:
/// i32 on wasm-linear, intptr_t in C) or a wide payload (`I64`/`F64`) that a
/// box holds. A backend is instruction selection over this tree: the C
/// backend needs no register allocation (C locals are virtual registers), the
/// wasm-linear backend colours locals by liveness, and an eventual x64/arm64
/// backend slots in as one more selector with real register allocation.
module Fpp.Core.LowIR

/// Machine types. `W` is the tagged value / pointer word. `I64`/`F64` are the
/// wide payloads a box stores; `I8`/`I16` name narrow loads and stores.
type LTy =
    | W
    | I64
    | F64
    /// a SINGLE. float32 is its own primitive type, so it is its own machine
    /// type too: f32 locals, f32 arithmetic, and a 4-byte slot in memory.
    | F32
    | I8
    | I16
    /// a 4-byte SIGNED integer slot. Distinct from `W` on purpose: on wasm32 a
    /// value word and an `int` are both i32, so one type served both — and at
    /// word 8 that overload writes eight bytes into a four-byte field and
    /// clobbers its neighbour. `W` is the POINTER word; `I32` is an int that is
    /// four bytes on every target. A load of one SIGN-EXTENDS into the value
    /// word, which is free on wasm32 (the word IS the i32) and is what keeps a
    /// negative `int` negative once read back out of an array at word 8.
    | I32
    /// the UNSIGNED four-byte slot (`uint32`), which zero-extends instead.
    /// Same wasm instruction; only a wider target can tell them apart.
    | U32

/// A local in a lowered function: a dense index plus its machine type. On
/// wasm these become local slots after liveness colouring; in C they are
/// plain declared locals.
type LReg =
    { Id : int
      RTy : LTy }

/// The ALU. Each op is named by its operation AND operand type, so a backend
/// maps one op to exactly one instruction (wasm) or one C operator with no
/// type inference of its own. `S`/`U` suffixes are signed/unsigned.
type LOp =
    /// branchless choose: operands are (then, else, condition) in the order
    /// wasm's `select` pops them. A conditional whose arms are both cheap and
    /// side-effect-free is this, not a branch — `Box3d.ExtendedBy` is six of
    /// them, and clang's wasm emits six `select` where we emitted sixteen
    /// branches.
    | SelV
    // word (i32 / intptr) integer ops
    | AddW | SubW | MulW | DivSW | RemSW
    | AndW | OrW  | XorW | ShlW  | ShrSW | ShrUW
    | EqW  | NeW  | LtSW | GtSW  | LeSW  | GeSW | LtUW | GeUW | GtUW | LeUW
    | DivUW | RemUW
    // 64-bit integer ops
    | AddL | SubL | MulL | DivSL | RemSL | DivUL | RemUL
    | AndL | OrL  | XorL | ShlL  | ShrSL | ShrUL
    | EqL  | NeL  | LtSL | GtSL  | LeSL  | GeSL
    | LtUL | GtUL | LeUL | GeUL
    // double ops
    | AddF | SubF | MulF | DivF | NegF | AbsF | SqrtF | TruncF
    | EqF  | NeF  | LtF  | GtF   | LeF | GeF
    // single ops — the same ALU one width down
    | AddS | SubS | MulS | DivS | NegS | AbsS | SqrtS
    | EqS  | NeS  | LtS  | GtS   | LeS | GeS
    // conversions between machine types
    | WToL | LToW | WToF | FToW | LToF | FToL
    // the UNSIGNED widenings. Without them `float 4000000000u` came out
    // negative and `int64 4000000000u` sign-extended — the signed op is not
    // a conversion for a value whose type says the top bit is a magnitude.
    | WUToL | WUToF | LUToF
    // float32 packing: an f32 never lives in a local (no F32 LTy) — it appears
    // only transiently on the operand stack. PromF widens a loaded f32 to the
    // f64 a float value rides in; DemF narrows for a 4-byte store. Bits2F/F2Bits
    // reinterpret an i32 slot as the f32 and back, so `float32` storage is a
    // plain 4-byte word with no new machine type.
    | PromF | DemF | Bits2F | F2Bits
    // the 64-bit pair: an i64 bit pattern as an f64, which is how a parsed
    // float is finally assembled
    | Bits2D
    /// the other direction: an f64's bit pattern as an i64. Without it
    /// `DoubleToInt64Bits` had to ALLOCATE a box, store the double and read
    /// the payload back as an integer — a heap allocation per float printed.
    | D2Bits
    /// AN `int` IS THIRTY-TWO BITS ON EVERY TARGET. `W` is the pointer word,
    /// so on wasm32 the two coincide and every integer operation wraps at 32
    /// for free; at word 8 it does not, and `Int32.MaxValue + 1` answered
    /// 2147483648 instead of the minimum. These say "take the low 32 bits of
    /// this word and put them back as a value word" — SIGN-extended for the
    /// signed kinds, ZERO-extended for `uint32`, which is what makes a later
    /// 64-bit signed or unsigned compare agree with the 32-bit one.
    ///
    /// They are the IDENTITY on wasm32 and emit no instruction there, which
    /// is what lets the value model change without moving a single byte.
    | WrapI32S
    | WrapI32U
    /// A 32-BIT SHIFT TAKES ITS COUNT MOD 32. wasm's `i32.shl` masks the count
    /// to five bits, so `1 <<< 32` is `1 <<< 0` and answers 1; a 64-bit shift
    /// by 32 answers something else entirely. Same instructions on wasm32,
    /// where these ARE the word shifts.
    | ShlI32 | ShrSI32 | ShrUI32

type LExpr =
    | LConstW of int
    | LConstL of int64
    | LConstF of float
    /// read a local's current value
    | LGet of LReg
    /// read a module global's current value
    | LGetGlobal of string
    /// load a value of the given type at (addr + byteOffset)
    | LLoad of LTy * LExpr * int
    /// a machine ALU op over its operands
    | LPrim of LOp * LExpr list
    /// bump-allocate n bytes, yield the pointer
    | LAlloc of LExpr
    /// direct call of a known function symbol
    | LCall of string * LExpr list
    /// indirect call: parameter types (for the wasm type index), the function
    /// pointer/closure, and the arguments
    | LCallIndirect of LTy list * LExpr * LExpr list
    /// call through the function table by index: the parameter count (which
    /// picks the call signature), the table-index expression, and the full
    /// argument list. Interface dispatch reads the index from a vtable.
    | LCallIdx of int * LExpr * LExpr list
    /// a sequence of statements evaluated for effect, then a result value —
    /// LowIR's let-region; binders are just LSet statements before the value
    | LDo of LStmt list * LExpr
    /// a SELF call in tail position: evaluates the arguments, then transfers
    /// to the named function via the wasm tail-call instruction. Never
    /// returns to the caller; under GC the emitter restores the shadow-stack
    /// pointer to the function's entry value first.
    | LTailCall of string * LExpr list

and LStmt =
    | LStore of LTy * LExpr * int * LExpr
    | LSet of LReg * LExpr
    /// evaluate a MULTI-VALUE call and store its results into these
    /// registers, in order. A struct returns its fields this way: the value
    /// never takes a heap slot on the way back.
    | LSetMany of LReg list * LExpr
    | LSetGlobal of string * LExpr
    /// evaluate an expression for its effect, discard the result
    | LEval of LExpr
    /// call a function that returns nothing (a void runtime routine); unlike
    /// LEval of LCall there is no result to discard
    | LCallVoidS of string * LExpr list
    /// fill `len` bytes at `dst` with a byte value — one bulk instruction in
    /// place of a per-element store loop. `Array.zeroCreate` of a million
    /// structs wrote every field of every element by hand before this.
    | LMemFill of LExpr * LExpr * LExpr
    | LIf of LExpr * LStmt list * LStmt list
    | LWhile of LExpr * LStmt list
    /// a labelled block; `LBreak` on the same label exits it. Match compiles
    /// to nested blocks that break out on a failed arm; C emits goto/labels,
    /// wasm emits `block`/`br`.
    | LBlock of string * LStmt list
    /// branch to the end of the named block when the condition is non-zero
    | LBreakIf of string * LExpr
    | LBreak of string
    /// unreachable — an exhausted match, a trap after failwith
    | LTrap
    | LReturn of LExpr
    /// throw an exception value (the operand) via the module's one tag
    | LThrow of LExpr
    /// exception handling: evaluate the body expression into the result
    /// register; if it throws, bind the caught value to the exn register and
    /// run the handler statements (which either assign the result and break to
    /// the done label, or fall through to a re-throw). Fields: body, result
    /// register, exn register, handler statements.
    | LTryStmt of LExpr * LReg * LReg * LStmt list

/// A lowered function ready for instruction selection.
type LFunc =
    { LName : string
      LParams : LReg list
      LResult : LTy
      /// EVERY register the body names, by dense index — parameters first.
      /// The wasm backend colours these into local slots; C declares them.
      /// Carried on the function because a body is not self-contained
      /// without it: the emitter cannot declare a local whose type it does
      /// not know, and inferring one back out of the tree is guesswork.
      LRegs : LTy list
      LBody : LStmt list }

/// A whole lowered module — everything a backend needs BESIDES the function
/// bodies. The wasm emitter builds each of these into its module directly;
/// captured here so a second emitter (the C backend) can build the same
/// things its own way without re-deriving any of them.
/// Where an initialiser's result goes. See `MInitStore`.
type MStore =
    | MSSlot of int option
    /// (target global, its root slot if it holds a reference, byte offset in
    /// the materialised object, slot width)
    | MSLeaves of (string * int option * int * LTy) list

type LModule =
    { MFuncs : LFunc list
      /// module-level mutable slots, by name
      MGlobals : string list
      /// (root slot, UTF-16 bytes) — string constants, materialised at
      /// startup as real heap strings, since a collected heap has no data
      /// segment to point into
      MStrConsts : (int * byte[]) list
      /// (tid, size, kind, start/nrefs, ref offsets) — the shapes to register
      /// with the runtime before anything allocates
      MTids : (int * int * int * int * int list) list
      /// initialiser function names, in module order
      MInits : string list
      /// how many root-table slots the module claims: the fixed slots for
      /// constants and globals, then the shadow stack above them
      MRootSlots : int
      /// the closure code table: index -> function name. `LCallIdx` indexes
      /// it, so C needs it as an array of function pointers
      MFnTable : string list
      /// the tid the COMPILER assigned to a string, and to a byte array. Not
      /// the runtime's own `FPP_TID_STR`: the compiler registers its own
      /// shapes (str came out 144, the runtime reserves 3), so building a
      /// constant with the runtime's constant makes an object of the wrong
      /// shape and everything downstream reads the wrong bytes.
      MStrTid : int
      MByteTid : int
      /// bytes of scratch the startup allocates for print and format staging,
      /// reachable from root slot 0 and pointed at by `$sbuf`
      MScratchBytes : int
      /// the TYPE DESCRIPTOR POOL: one word per entry, `true` meaning the
      /// word is an INDEX into the pool itself and becomes its address at
      /// startup. Witnesses point into this, so it must exist before any
      /// generic code runs.
      MTiData : (bool * int) list
      /// tid -> descriptor index, the table `$tiidx` holds
      MTiIdx : (int * int) list
      /// the TARGET WORD this module was lowered for, in bytes. An emitter
      /// needs it for the layouts it builds itself — an array's payload
      /// starts two words in, not eight bytes in.
      MWord : int
      /// where an initialiser's RESULT goes. The wasm emitter stores it from
      /// a callback outside the body, so a backend reading only the body sees
      /// a value computed and dropped — which is exactly what left a record
      /// global read but never assigned.
      ///   `MSSlot (Some s)` — into that root-table slot (it holds a reference)
      ///   `MSSlot None`      — into the plain global of the same name
      ///   `MSLeaves …`       — a BY-VALUE STRUCT global, which is one global
      ///                        per leaf: the initialiser hands back a
      ///                        materialised object and each leaf is read out
      ///                        of it at its own offset and width.
      /// An initialiser that is a STATEMENT stores nothing and is absent.
      MInitStore : (string * MStore) list
      /// globals that live in the TRACED ROOT TABLE rather than in a plain
      /// module slot — anything holding a reference, so a collection can find
      /// and update it. `LGetGlobal`/`LSetGlobal` name them the same way
      /// either way; the indirection is the EMITTER's job, which is why it is
      /// not visible in the IR.
      MGlobalSlots : (string * int) list
      /// (root slot, tid, code index) — the CAPTURE-FREE CLOSURE SINGLETONS.
      /// A closure over nothing is one object per function, built at startup
      /// and read from its slot at every reification, which is what gives such
      /// a value stable identity (CLAUDE.md). Startup data like the string
      /// constants, and invisible in the IR for the same reason: the body just
      /// reads the slot, so a backend that builds no singletons reads a NULL
      /// and calls through it.
      MCloData : (int * int * int) list
      /// (root slot, values) — the STARTUP INT ARRAYS. The shape-info table
      /// the structural trio walks, the cid-equivalence table, and the per-cid
      /// witness offsets. All three are fpprt int arrays parked in root slots,
      /// built by the startup and never by a function body.
      MIntArrays : (int * int list) list
      /// the tid of an int array, of a boxed float and of a boxed int64. The
      /// first builds the tables above; the other two are the shapes the
      /// structural trio must compare by VALUE rather than by words.
      MIntTid : int
      MFloatTid : int
      MInt64Tid : int
      /// the REF-array tid, which `String.Split` hands back
      MArrTid : int
      /// the tid of a CHAR array. Its element is a uniform WORD — `char` has
      /// no inline storage form, so every reader indexes one by the word —
      /// which on wasm32 makes it the int array and at word 8 does not.
      MCharArrTid : int
      /// the two built-in iterator shapes: `[array][index]` and
      /// `[remaining][current]`. A list has no IEnumerable vtable row, so the
      /// enumerator protocol over one lands on these.
      MArrIterTid : int
      /// the PACKED array types, as (array tid, kind, element stride, box or
      /// object tid, struct bytes): how the array iterator turns an element
      /// into a uniform word. Kinds: 1 float, 2 float32, 3 int64 (each boxed),
      /// 4/5 byte/sbyte, 6/7 uint16/int16, 8 a struct copied into an object.
      MPackedArrs : (int * int * int * int * int) list
      MIterTid : int
      /// every tid a CONS CELL can carry — the raw-headed one, the
      /// ref-headed one and the uniform tagged fallback. A list is not one
      /// shape: the head's ref-ness picks the tid, so "is this a list?" is a
      /// membership test rather than an equality.
      MListTids : int list
      /// (box kind, tid) for the 32-bit scalar boxes. Each scalar type gets
      /// its OWN box shape, which is what makes `box true` a bool rather than
      /// an integer — and what lets the generic renderers say so.
      MBoxwTids : (int * int) list
      /// the root slots the trio reads its two tables from
      MCmpTblSlot : int
      MCidEqSlot : int
      /// the first class id a USER type may take — below it are the builtins,
      /// which never dispatch an Equals of their own
      MFirstUserCid : int
      /// how many slots a vtable row has, and the descriptor word the row
      /// hangs off. A class answers Equals/CompareTo/GetHashCode for itself
      /// through its own row, which is why the trio needs both.
      MVtSlots : int
      /// the descriptor WORD INDICES the structural trio reads: a class id, a
      /// vtable row, and the inline-layout run (`[off, fieldDesc]` pairs plus
      /// each field's load kind). Named rather than positional so adding one
      /// breaks the build instead of silently shifting the rest.
      MTiCid : int
      MTiVtable : int
      MTiInline : int
      MTiNFields : int
      MTiFields : int
      MTiLoadKind : int
      /// the CALLBACK SLOT AREA inside the root table: where a closure handed
      /// to the host (`jsCallback`, a cleanup watch) is parked so a collection
      /// can find and update it. Base slot index and capacity.
      MCbBase : int
      MCbSlots : int }
